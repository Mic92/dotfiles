//! Kitten TTS 2 mini: phonemes to 24 kHz audio with onnxruntime, following
//! kittenml's `KittenTTS2Tiny`.

use std::collections::HashMap;
use std::fs;
use std::path::Path;

use ort::session::Session;
use tinyjson::JsonValue;

use super::g2p::read_json;
use crate::onnx;

pub const SAMPLE_RATE: u32 = 24000;
/// "…", which closes every utterance in the training data.
const END_TOKEN: i64 = 10;
const STYLE_DIM: usize = 256;
/// About 5 ms.
const FADE: usize = 120;

pub type Vocab = HashMap<char, i64>;

pub fn read_vocab(path: &Path) -> Result<Vocab, String> {
    read_json(path)?
        .into_iter()
        .map(|(symbol, id)| {
            let mut chars = symbol.chars();
            match (chars.next(), chars.next(), id) {
                #[allow(clippy::cast_possible_truncation)]
                (Some(c), None, JsonValue::Number(id)) if id >= 0.0 => Ok((c, id as i64)),
                _ => Err(format!("{}: bad entry {symbol:?}", path.display())),
            }
        })
        .collect()
}

/// A NumPy `.npy` holding little-endian `f32` rows of `STYLE_DIM`.
fn read_styles(path: &Path) -> Result<Vec<f32>, String> {
    let err = |e: &dyn std::fmt::Display| format!("{}: {e}", path.display());
    let bytes = fs::read(path).map_err(|e| err(&e))?;
    let body = bytes
        .strip_prefix(b"\x93NUMPY\x01\x00")
        .ok_or_else(|| err(&"no version 1 npy file"))?;
    let (len, body) = body
        .split_first_chunk::<2>()
        .ok_or_else(|| err(&"truncated"))?;
    let (header, data) = body
        .split_at_checked(usize::from(u16::from_le_bytes(*len)))
        .ok_or_else(|| err(&"truncated"))?;
    let header = String::from_utf8_lossy(header);
    if !header.contains("'descr': '<f4'") || !header.contains("'fortran_order': False") {
        return Err(err(&format!("unsupported layout {header}")));
    }
    let (rows, tail) = data.as_chunks::<4>();
    if !tail.is_empty() || rows.is_empty() || rows.len() % STYLE_DIM != 0 {
        return Err(err(&"no rows of 256 floats"));
    }
    Ok(rows.iter().map(|b| f32::from_le_bytes(*b)).collect())
}

pub struct Kitten {
    session: Session,
    vocab: Vocab,
    /// One style vector per input length.
    styles: Vec<f32>,
}

impl Kitten {
    /// `dir` is the Hugging Face repository, its `voices_en.npz` unpacked
    /// into `voices_en/`.
    pub fn load(dir: &Path, voice: &str, threads: usize) -> Result<Self, String> {
        let voice = voice.to_lowercase();
        // The name becomes a file name.
        if voice.is_empty() || !voice.chars().all(char::is_alphanumeric) {
            return Err(format!("no voice {voice:?}"));
        }
        Ok(Kitten {
            // The weights are stored as int8 and computed with as floats;
            // this lets them be converted once at load, not on every run.
            session: onnx::session_with(
                &dir.join("kitten_tts_2_mini.onnx"),
                threads,
                &[("session.disable_quant_qdq", "1")],
            )?,
            vocab: read_vocab(&dir.join("vocab.json"))?,
            styles: read_styles(&dir.join("voices_en").join(format!("{voice}.npy")))?,
        })
    }

    pub fn tokens(&self, phonemes: &str) -> Vec<i64> {
        let ids = phonemes.chars().filter_map(|c| self.vocab.get(&c).copied());
        [0].into_iter().chain(ids).chain([END_TOKEN, 0]).collect()
    }

    /// One utterance. The pause the model opens with is cut unless
    /// `keep_start`, the frames of the end token always.
    pub fn speak(
        &mut self,
        phonemes: &str,
        speed: f32,
        keep_start: bool,
    ) -> Result<Vec<f32>, String> {
        let tokens = self.tokens(phonemes);
        let n = tokens.len();
        let row = (n - 1).min(self.styles.len() / STYLE_DIM - 1);
        let style = self.styles[row * STYLE_DIM..][..STYLE_DIM].to_vec();
        let out = self
            .session
            .run(ort::inputs![
                "input_ids" => onnx::tensor(&[1, n], tokens)?,
                "style" => onnx::tensor(&[1, STYLE_DIM], style)?,
                "speed" => onnx::tensor(&[1], vec![speed])?,
            ])
            .map_err(|e| format!("Kitten TTS: {e}"))?;
        let (_, wave) = onnx::output(&out, "waveform")?;
        let (_, durations) = out["durations"]
            .try_extract_tensor::<i64>()
            .map_err(|e| format!("output durations: {e}"))?;
        let frames = |d: Option<&i64>| usize::try_from(d.copied().unwrap_or(0)).unwrap_or(0);
        let total: usize = durations.iter().map(|d| frames(Some(d))).sum();
        Ok(trim(
            wave,
            total,
            if keep_start {
                0
            } else {
                frames(durations.first())
            },
            frames(durations.last()),
        ))
    }
}

/// `wave` clipped, without all but one of its `lead` and `trail` frames
/// (of `total`), faded in and out.
fn trim(wave: &[f32], total: usize, lead: usize, trail: usize) -> Vec<f32> {
    // Rounded samples per duration frame.
    let per_frame = ((wave.len() + total / 2) / total.max(1)).max(1);
    let lead = lead.saturating_sub(1) * per_frame;
    let trail = trail.saturating_sub(1) * per_frame;
    let kept = if lead + trail + per_frame < wave.len() {
        &wave[lead..wave.len() - trail]
    } else {
        wave
    };
    let mut wave: Vec<f32> = kept.iter().map(|s| s.clamp(-1.0, 1.0)).collect();
    let fade = FADE.min(wave.len() / 8);
    if fade > 1 {
        #[allow(clippy::cast_precision_loss)]
        let gain = |i: usize| i as f32 / (fade - 1) as f32;
        let end = wave.len() - 1;
        for i in 0..fade {
            wave[i] *= gain(i);
            wave[end - i] *= gain(i);
        }
    }
    wave
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn trims_pauses_and_fades() {
        let wave = vec![2.0; 1000];
        // 10 frames of 100 samples: two of the three lead frames go, and
        // one of the two trailing ones.
        let out = trim(&wave, 10, 3, 2);
        assert_eq!(out.len(), 700);
        assert_eq!((out[0], out[350], out[699]), (0.0, 1.0, 0.0));
        assert!(out[40] > 0.0 && out[40] < 1.0);
        // Too short to cut.
        assert_eq!(trim(&wave, 10, 6, 5).len(), 1000);
        assert!(trim(&[], 0, 0, 0).is_empty());
    }

    /// What kittenml's ONNX backend produces for the same phonemes.
    #[test]
    fn speaks_as_long_as_kittenml() -> Result<(), String> {
        let Some(dir) = option_env!("VA_TTS_MODEL") else {
            return Ok(());
        };
        let mut kitten = Kitten::load(Path::new(dir), "Iris", 2)?;
        let phonemes = "tˈIməɹ sˈɛt fɔɹ fˈIv mˈɪnəts.";
        assert_eq!(kitten.tokens(phonemes).len(), 32);
        let wave = kitten.speak(phonemes, 1.0, true)?;
        // 48000 there; quantised kernels differ a little between CPUs.
        assert!((43000..53000).contains(&wave.len()), "{}", wave.len());
        let loudest = wave.iter().fold(0f32, |m, s| m.max(s.abs()));
        assert!(loudest > 0.1 && loudest <= 1.0, "{loudest}");
        assert!(Kitten::load(Path::new(dir), "../iris", 2).is_err());
        Ok(())
    }
}
