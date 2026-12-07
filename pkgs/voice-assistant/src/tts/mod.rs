//! Kitten TTS 2 with a reply cache, streamed sentence by sentence into
//! pw-play from background threads.

mod bart;
mod g2p;
mod kitten;
mod norm;
mod num;

use std::env;
use std::fs;
use std::io::Write;
use std::iter;
use std::path::{Path, PathBuf};
use std::process;
use std::process::{Command, Stdio};
use std::sync::mpsc::{self, Receiver, Sender};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::thread;
use std::time::{Duration, Instant};

use g2p::English;
use kitten::{Kitten, SAMPLE_RATE};

use crate::trace::Trace;

/// Longest phoneme string the model saw much of in training.
const MAX_PHONEMES: usize = 350;
/// Silence between sentences.
const GAP: Duration = Duration::from_millis(150);
/// More do not make the model faster.
const THREADS: usize = 4;

struct Engine {
    english: English,
    kitten: Kitten,
}

/// Queued or playing utterances, and when the last one ended.
struct Playback {
    pending: usize,
    ended: Instant,
}

type Shared = Arc<Mutex<Playback>>;

fn lock(s: &Shared) -> MutexGuard<'_, Playback> {
    s.lock().unwrap_or_else(PoisonError::into_inner)
}

struct Job {
    text: String,
    cache: bool,
}

struct Utterance {
    rate: u32,
    chunks: Receiver<Vec<f32>>,
}

pub struct Tts {
    jobs: Sender<Job>,
    playback: Shared,
}

struct Synth {
    model_dir: PathBuf,
    voice: String,
    speed: f32,
    engine: Option<Engine>,
    trace: Trace,
}

/// English voices read German loan words the English way ("mate" as in
/// "buddy").
fn respell(text: &str) -> String {
    text.replace("Club-Mate", "Club Mahteh")
        .replace("Mate", "Mahteh")
}

impl Tts {
    pub fn new(model_dir: PathBuf, voice: &str, speed: f32, trace: Trace) -> Self {
        let synth = Synth {
            model_dir,
            voice: voice.to_owned(),
            speed: if speed.is_finite() && speed > 0.0 {
                speed
            } else {
                1.0
            },
            engine: None,
            trace,
        };
        let playback: Shared = Arc::new(Mutex::new(Playback {
            pending: 0,
            ended: Instant::now(),
        }));
        let (jobs, job_rx) = mpsc::channel::<Job>();
        let (utter_tx, utter_rx) = mpsc::channel::<Utterance>();
        let shared = Arc::clone(&playback);
        thread::spawn(move || player(&utter_rx, &shared, trace));
        let shared = Arc::clone(&playback);
        thread::spawn(move || synth.serve(&job_rx, &utter_tx, &shared));
        Tts { jobs, playback }
    }

    /// Queued after anything still being said; returns at once.
    pub fn say(&self, text: &str, cache: bool) {
        lock(&self.playback).pending += 1;
        let job = Job {
            text: respell(text),
            cache,
        };
        if self.jobs.send(job).is_err() {
            eprintln!("voice-assistant: TTS thread is gone");
            lock(&self.playback).pending -= 1;
        }
    }

    pub fn speaking(&self, echo: Duration) -> bool {
        let p = lock(&self.playback);
        p.pending > 0 || p.ended.elapsed() < echo
    }
}

impl Synth {
    fn serve(mut self, jobs: &Receiver<Job>, player: &Sender<Utterance>, shared: &Shared) {
        for job in jobs {
            if let Err(e) = self.speak(&job, player) {
                eprintln!("voice-assistant: {e}");
                lock(shared).pending -= 1;
            }
        }
    }

    /// Errors are returned only while the player doesn't own the job yet.
    fn speak(&mut self, job: &Job, player: &Sender<Utterance>) -> Result<(), String> {
        let cache = job.cache.then(|| self.cache_path(&job.text)).flatten();
        let hit = cache.as_deref().and_then(load_cached);
        let rate = match &hit {
            Some((_, rate)) => *rate,
            None => {
                self.engine()?;
                SAMPLE_RATE
            }
        };
        let (tx, chunks) = mpsc::channel();
        player
            .send(Utterance { rate, chunks })
            .map_err(|_| "TTS player thread is gone")?;
        if let Some((samples, _)) = hit {
            self.trace.log("reply read from the cache");
            let _ = tx.send(samples);
            return Ok(());
        }
        let mut all = Vec::new();
        let trace = self.trace;
        let res = self.synthesize(&job.text, &mut |piece: &[f32]| {
            if all.is_empty() {
                trace.log("first sentence synthesized");
            }
            all.extend_from_slice(piece);
            let _ = tx.send(piece.to_vec());
        });
        drop(tx);
        match res {
            Err(e) => eprintln!("voice-assistant: {e}"),
            Ok(()) if all.is_empty() => eprintln!("voice-assistant: TTS returned no audio"),
            Ok(()) => {
                if let Some(p) = &cache {
                    store_cached(p, &all, rate);
                }
            }
        }
        Ok(())
    }

    fn engine(&mut self) -> Result<&mut Engine, String> {
        if self.engine.is_none() {
            self.engine = Some(Engine {
                english: English::load(&self.model_dir.join("g2p"))?,
                kitten: Kitten::load(&self.model_dir, &self.voice, THREADS)?,
            });
        }
        self.engine
            .as_mut()
            .ok_or_else(|| "TTS engine missing".into())
    }

    /// Content address of a reply; the model path is a Nix store path, so a
    /// model update yields new keys.
    fn cache_path(&self, text: &str) -> Option<PathBuf> {
        let base = env::var_os("XDG_CACHE_HOME")
            .map(PathBuf::from)
            .or_else(|| env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))?;
        let key = format!(
            "{}\0{}\0{}\0{}",
            self.model_dir.display(),
            self.voice,
            self.speed,
            text
        );
        // FNV-1a: stable across builds, unlike std's DefaultHasher.
        let hash = key.bytes().fold(0xcbf2_9ce4_8422_2325u64, |h, b| {
            (h ^ u64::from(b)).wrapping_mul(0x0100_0000_01b3)
        });
        Some(
            base.join("voice-assistant/tts")
                .join(format!("{hash:016x}.f32")),
        )
    }

    fn synthesize(&mut self, text: &str, piece: &mut dyn FnMut(&[f32])) -> Result<(), String> {
        let speed = self.speed;
        let Engine { english, kitten } = self.engine()?;
        let text = english.normalize(text);
        let mut first = true;
        for sentence in g2p::sentences(&text) {
            for phonemes in wrap(&english.phonemes(sentence)?) {
                if !first {
                    piece(&silence(GAP));
                }
                piece(&kitten.speak(phonemes, speed, first)?);
                first = false;
            }
        }
        Ok(())
    }
}

fn silence(d: Duration) -> Vec<f32> {
    let samples = d.as_millis() * u128::from(SAMPLE_RATE) / 1000;
    vec![0.0; usize::try_from(samples).unwrap_or(0)]
}

/// An over-long phoneme string cut at spaces.
fn wrap(mut phonemes: &str) -> Vec<&str> {
    let mut out = Vec::new();
    while let Some((limit, _)) = phonemes.char_indices().nth(MAX_PHONEMES) {
        let cut = match phonemes[..limit].rfind(' ') {
            Some(i) if i > 0 => i,
            _ => limit,
        };
        out.push(&phonemes[..cut]);
        phonemes = phonemes[cut..].trim();
    }
    if !phonemes.is_empty() {
        out.push(phonemes);
    }
    out
}

/// Cache format: little-endian u32 sample rate followed by f32 samples.
/// Anything malformed counts as a miss.
fn load_cached(path: &Path) -> Option<(Vec<f32>, u32)> {
    let bytes = fs::read(path).ok()?;
    let (head, body) = bytes.split_at_checked(4)?;
    let rate = u32::from_le_bytes(head.try_into().ok()?);
    let (chunks, rest) = body.as_chunks::<4>();
    if rate == 0 || !rest.is_empty() || chunks.is_empty() {
        return None;
    }
    Some((
        chunks.iter().map(|b| f32::from_le_bytes(*b)).collect(),
        rate,
    ))
}

fn store_cached(path: &Path, samples: &[f32], rate: u32) {
    let mut bytes = rate.to_le_bytes().to_vec();
    bytes.extend(samples.iter().flat_map(|s| s.to_le_bytes()));
    // Write-then-rename so a crash never leaves a truncated entry.
    let tmp = path.with_extension(format!("tmp{}", process::id()));
    let res = path
        .parent()
        .map_or(Ok(()), fs::create_dir_all)
        .and_then(|()| fs::write(&tmp, &bytes))
        .and_then(|()| fs::rename(&tmp, path));
    if let Err(e) = res {
        let _ = fs::remove_file(&tmp);
        eprintln!("voice-assistant: caching TTS reply: {e}");
    }
}

fn player(utterances: &Receiver<Utterance>, shared: &Shared, trace: Trace) {
    for u in utterances {
        if let Err(e) = play(&u, trace) {
            eprintln!("voice-assistant: pw-play: {e}");
        }
        let mut p = lock(shared);
        p.pending = p.pending.saturating_sub(1);
        p.ended = Instant::now();
    }
}

fn play(u: &Utterance, trace: Trace) -> Result<(), String> {
    let Ok(first) = u.chunks.recv() else {
        return Ok(());
    };
    let mut child = Command::new("pw-play")
        .args([
            "--raw",
            "--rate",
            &u.rate.to_string(),
            "--channels",
            "1",
            "--format",
            "f32",
            "-",
        ])
        .stdin(Stdio::piped())
        .spawn()
        .map_err(|e| e.to_string())?;
    let res = match child.stdin.take() {
        Some(mut stdin) => iter::once(first)
            .chain(u.chunks.iter())
            .enumerate()
            .try_for_each(|(i, chunk)| {
                let bytes: Vec<u8> = chunk.iter().flat_map(|s| s.to_le_bytes()).collect();
                stdin.write_all(&bytes).map_err(|e| e.to_string())?;
                if i == 0 {
                    trace.log("reply handed to pw-play");
                }
                Ok(())
            }),
        None => Err("no stdin".into()),
    };
    // pw-play exits once the audio has drained.
    let _ = child.wait();
    res
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wraps_long_phoneme_strings_at_spaces() {
        assert_eq!(wrap("ˈa bˈɛ"), ["ˈa bˈɛ"]);
        assert!(wrap("").is_empty());
        let long = "ˈabɛ ".repeat(100);
        let chunks = wrap(long.trim());
        assert_eq!(chunks.len(), 2);
        assert_eq!(chunks[0].chars().count(), 349);
        assert!(
            chunks
                .iter()
                .all(|c| c.starts_with('ˈ') && c.ends_with('ɛ'))
        );
        assert_eq!(wrap(&"a".repeat(400))[0].chars().count(), MAX_PHONEMES);
    }

    #[test]
    fn respells_club_mate() {
        assert_eq!(respell("Grab a Club-Mate."), "Grab a Club Mahteh.");
        assert_eq!(respell("Mate first."), "Mahteh first.");
        assert_eq!(respell("checkmate, my mate"), "checkmate, my mate");
    }
}
