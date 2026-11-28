//! Spelling to phonemes for words no dictionary has: a one-layer
//! character BART (PeterReid/graphemes_to_phonemes_en_us, 0.75 M
//! parameters), small enough to run without onnxruntime.

use std::collections::HashMap;
use std::fs;
use std::path::Path;

use tinyjson::JsonValue;

const BOS: usize = 1;
const EOS: usize = 2;
/// Ids below this are pad, bos, eos and unk.
const FIRST_CHAR: usize = 4;
/// BART's learned positions start two rows in.
const POSITION_OFFSET: usize = 2;

const DIM: usize = 128;

type Tensors = HashMap<String, (Vec<usize>, Vec<f32>)>;

/// Row-major `[out][in]` weights.
struct Linear {
    weight: Vec<f32>,
    bias: Vec<f32>,
}

impl Linear {
    fn apply(&self, x: &[f32]) -> Vec<f32> {
        self.weight
            .chunks_exact(x.len())
            .zip(&self.bias)
            .map(|(row, b)| dot(row, x) + b)
            .collect()
    }
}

struct LayerNorm {
    weight: Vec<f32>,
    bias: Vec<f32>,
}

impl LayerNorm {
    #[allow(clippy::cast_precision_loss)]
    fn apply(&self, x: &[f32]) -> Vec<f32> {
        let n = x.len() as f32;
        let mean = x.iter().sum::<f32>() / n;
        let var = x.iter().map(|v| (v - mean).powi(2)).sum::<f32>() / n;
        let scale = (var + 1e-5).sqrt().recip();
        x.iter()
            .zip(self.weight.iter().zip(&self.bias))
            .map(|(v, (w, b))| (v - mean) * scale * w + b)
            .collect()
    }

    /// Post-norm residual: `norm(x + y)`.
    fn add(&self, x: &[f32], y: &[f32]) -> Vec<f32> {
        let sum: Vec<f32> = x.iter().zip(y).map(|(a, b)| a + b).collect();
        self.apply(&sum)
    }
}

/// Single-head attention.
struct Attention {
    q: Linear,
    k: Linear,
    v: Linear,
    out: Linear,
}

impl Attention {
    #[allow(clippy::cast_precision_loss)]
    fn apply(&self, x: &[f32], memory: &[Vec<f32>]) -> Vec<f32> {
        let q = self.q.apply(x);
        let scale = (q.len() as f32).sqrt().recip();
        let scores: Vec<f32> = memory
            .iter()
            .map(|m| dot(&q, &self.k.apply(m)) * scale)
            .collect();
        let max = scores.iter().copied().fold(f32::NEG_INFINITY, f32::max);
        let weights: Vec<f32> = scores.iter().map(|s| (s - max).exp()).collect();
        let total: f32 = weights.iter().sum();
        let mut mix = vec![0.0; q.len()];
        for (m, w) in memory.iter().zip(&weights) {
            for (acc, v) in mix.iter_mut().zip(self.v.apply(m)) {
                *acc += v * w / total;
            }
        }
        self.out.apply(&mix)
    }
}

struct FeedForward {
    fc1: Linear,
    fc2: Linear,
}

impl FeedForward {
    fn apply(&self, x: &[f32]) -> Vec<f32> {
        let hidden: Vec<f32> = self.fc1.apply(x).into_iter().map(gelu).collect();
        self.fc2.apply(&hidden)
    }
}

struct Embedding {
    positions: Vec<f32>,
    norm: LayerNorm,
}

pub struct Bart {
    graphemes: HashMap<char, usize>,
    phonemes: Vec<char>,
    max_len: usize,
    /// Token embeddings, shared with the output projection.
    shared: Vec<f32>,
    logits_bias: Vec<f32>,
    enc_embed: Embedding,
    enc_attn: Attention,
    enc_attn_norm: LayerNorm,
    enc_ff: FeedForward,
    enc_ff_norm: LayerNorm,
    dec_embed: Embedding,
    dec_attn: Attention,
    dec_attn_norm: LayerNorm,
    cross_attn: Attention,
    cross_attn_norm: LayerNorm,
    dec_ff: FeedForward,
    dec_ff_norm: LayerNorm,
}

fn dot(a: &[f32], b: &[f32]) -> f32 {
    a.iter().zip(b).map(|(x, y)| x * y).sum()
}

// SAFETY: libm's erff, a pure function of its argument.
unsafe extern "C" {
    safe fn erff(x: f32) -> f32;
}

fn gelu(x: f32) -> f32 {
    0.5 * x * (1.0 + erff(x * std::f32::consts::FRAC_1_SQRT_2))
}

fn field<'a>(v: &'a JsonValue, key: &str) -> Option<&'a JsonValue> {
    match v {
        JsonValue::Object(o) => o.get(key),
        _ => None,
    }
}

fn read_safetensors(path: &Path) -> Result<Tensors, String> {
    let err = |e: &dyn std::fmt::Display| format!("{}: {e}", path.display());
    let bytes = fs::read(path).map_err(|e| err(&e))?;
    let (len, rest) = bytes
        .split_first_chunk::<8>()
        .ok_or_else(|| err(&"truncated"))?;
    let len = usize::try_from(u64::from_le_bytes(*len)).map_err(|e| err(&e))?;
    let (header, data) = rest
        .split_at_checked(len)
        .ok_or_else(|| err(&"truncated header"))?;
    let header: JsonValue = str::from_utf8(header)
        .map_err(|e| err(&e))?
        .parse()
        .map_err(|e: tinyjson::JsonParseError| err(&e))?;
    let JsonValue::Object(header) = header else {
        return Err(err(&"header is no object"));
    };
    let mut tensors = Tensors::new();
    for (name, info) in header {
        if name == "__metadata__" {
            continue;
        }
        let numbers = |key: &str| -> Option<Vec<usize>> {
            let JsonValue::Array(a) = field(&info, key)? else {
                return None;
            };
            a.iter()
                .map(|v| match v {
                    #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
                    JsonValue::Number(n) if *n >= 0.0 => Some(*n as usize),
                    _ => None,
                })
                .collect()
        };
        let bad = || err(&format!("tensor {name} is malformed"));
        if field(&info, "dtype") != Some(&JsonValue::String("F32".into())) {
            return Err(bad());
        }
        let shape = numbers("shape").ok_or_else(bad)?;
        let [start, end] = numbers("data_offsets").ok_or_else(bad)?[..] else {
            return Err(bad());
        };
        let (values, tail) = data.get(start..end).ok_or_else(bad)?.as_chunks::<4>();
        if !tail.is_empty() || values.len() != shape.iter().product::<usize>() {
            return Err(bad());
        }
        let values = values.iter().map(|b| f32::from_le_bytes(*b)).collect();
        tensors.insert(name, (shape, values));
    }
    Ok(tensors)
}

/// `config.json`'s `key`: one character per token id.
fn alphabet(config: &JsonValue, key: &str) -> Result<Vec<char>, String> {
    match field(config, key) {
        Some(JsonValue::String(s)) => Ok(s.chars().collect()),
        _ => Err(format!("BART config has no {key}")),
    }
}

impl Bart {
    /// `dir` holds the Hugging Face `config.json` and `model.safetensors`.
    pub fn load(dir: &Path) -> Result<Self, String> {
        let path = dir.join("config.json");
        let config: JsonValue = fs::read_to_string(&path)
            .map_err(|e| format!("{}: {e}", path.display()))?
            .parse()
            .map_err(|e| format!("{}: {e}", path.display()))?;
        let graphemes = alphabet(&config, "grapheme_chars")?;
        let phonemes = alphabet(&config, "phoneme_chars")?;

        let mut tensors = read_safetensors(&dir.join("model.safetensors"))?;
        // A zero stands for any size.
        let mut take = |name: &str, shape: &[usize]| match tensors.remove(name) {
            Some((s, values))
                if s.len() == shape.len()
                    && s.iter().zip(shape).all(|(a, b)| a == b || *b == 0) =>
            {
                Ok(values)
            }
            Some((s, _)) => Err(format!("BART {name}: shape {s:?}, expected {shape:?}")),
            None => Err(format!("BART has no {name}")),
        };
        let (dim, hidden) = (DIM, 1024);
        let shared = take("model.shared.weight", &[0, dim])?;
        let logits_bias = take("final_logits_bias", &[1, shared.len() / dim])?;
        let enc_positions = take("model.encoder.embed_positions.weight", &[0, dim])?;
        let dec_positions = take("model.decoder.embed_positions.weight", &[0, dim])?;
        let mut linear = |name: &str, out: usize, inp: usize| -> Result<Linear, String> {
            Ok(Linear {
                weight: take(&format!("{name}.weight"), &[out, inp])?,
                bias: take(&format!("{name}.bias"), &[out])?,
            })
        };
        let mut attention = |name: &str| -> Result<Attention, String> {
            Ok(Attention {
                q: linear(&format!("{name}.q_proj"), dim, dim)?,
                k: linear(&format!("{name}.k_proj"), dim, dim)?,
                v: linear(&format!("{name}.v_proj"), dim, dim)?,
                out: linear(&format!("{name}.out_proj"), dim, dim)?,
            })
        };
        let enc_attn = attention("model.encoder.layers.0.self_attn")?;
        let dec_attn = attention("model.decoder.layers.0.self_attn")?;
        let cross_attn = attention("model.decoder.layers.0.encoder_attn")?;
        let mut feed_forward = |name: &str| -> Result<FeedForward, String> {
            Ok(FeedForward {
                fc1: linear(&format!("{name}.fc1"), hidden, dim)?,
                fc2: linear(&format!("{name}.fc2"), dim, hidden)?,
            })
        };
        let enc_ff = feed_forward("model.encoder.layers.0")?;
        let dec_ff = feed_forward("model.decoder.layers.0")?;
        let mut norm = |name: &str| -> Result<LayerNorm, String> {
            Ok(LayerNorm {
                weight: take(&format!("{name}.weight"), &[dim])?,
                bias: take(&format!("{name}.bias"), &[dim])?,
            })
        };
        let enc_norm = norm("model.encoder.layernorm_embedding")?;
        let dec_norm = norm("model.decoder.layernorm_embedding")?;
        let enc_attn_norm = norm("model.encoder.layers.0.self_attn_layer_norm")?;
        let enc_ff_norm = norm("model.encoder.layers.0.final_layer_norm")?;
        let dec_attn_norm = norm("model.decoder.layers.0.self_attn_layer_norm")?;
        let cross_attn_norm = norm("model.decoder.layers.0.encoder_attn_layer_norm")?;
        let dec_ff_norm = norm("model.decoder.layers.0.final_layer_norm")?;
        if graphemes.len().max(phonemes.len()) > shared.len() / dim {
            return Err("BART has more characters than embeddings".into());
        }
        let max_len = (enc_positions.len().min(dec_positions.len()) / dim)
            .checked_sub(POSITION_OFFSET)
            .filter(|n| *n > 2)
            .ok_or("BART has no positions")?;
        Ok(Bart {
            graphemes: graphemes
                .into_iter()
                .enumerate()
                .skip(FIRST_CHAR)
                .map(|(i, c)| (c, i))
                .collect(),
            phonemes,
            max_len,
            shared,
            logits_bias,
            enc_embed: Embedding {
                positions: enc_positions,
                norm: enc_norm,
            },
            enc_attn,
            enc_attn_norm,
            enc_ff,
            enc_ff_norm,
            dec_embed: Embedding {
                positions: dec_positions,
                norm: dec_norm,
            },
            dec_attn,
            dec_attn_norm,
            cross_attn,
            cross_attn_norm,
            dec_ff,
            dec_ff_norm,
        })
    }

    /// Whether the model has a token for `c`.
    pub fn spells(&self, c: char) -> bool {
        self.graphemes.contains_key(&c)
    }

    /// Greedy decoding, as `generate(num_beams=1, do_sample=False)`.
    /// Characters the model has no token for are left out.
    pub fn phonemize(&self, word: &str) -> String {
        let ids: Vec<usize> = word
            .chars()
            .filter_map(|c| self.graphemes.get(&c).copied())
            .collect();
        // Room for bos and eos.
        ids.chunks(self.max_len - 2)
            .flat_map(|piece| self.generate(piece))
            .filter_map(|id| self.phonemes.get(id).filter(|_| id >= FIRST_CHAR))
            .collect()
    }

    fn embed(&self, e: &Embedding, id: usize, position: usize) -> Vec<f32> {
        let position = position + POSITION_OFFSET;
        e.norm.add(
            &self.shared[id * DIM..][..DIM],
            &e.positions[position * DIM..][..DIM],
        )
    }

    fn generate(&self, piece: &[usize]) -> Vec<usize> {
        let input: Vec<usize> = [BOS].iter().chain(piece).chain(&[EOS]).copied().collect();
        let embedded: Vec<Vec<f32>> = input
            .iter()
            .enumerate()
            .map(|(i, id)| self.embed(&self.enc_embed, *id, i))
            .collect();
        let encoded: Vec<Vec<f32>> = embedded
            .iter()
            .map(|x| {
                let x = self
                    .enc_attn_norm
                    .add(x, &self.enc_attn.apply(x, &embedded));
                self.enc_ff_norm.add(&x, &self.enc_ff.apply(&x))
            })
            .collect();

        let mut output = vec![BOS];
        // With one decoder layer, self-attention only ever sees embeddings.
        let mut seen: Vec<Vec<f32>> = Vec::new();
        // The last place belongs to eos.
        while output.len() < self.max_len - 1 {
            let last = output.len() - 1;
            seen.push(self.embed(&self.dec_embed, output[last], last));
            let x = &seen[last];
            let x = self.dec_attn_norm.add(x, &self.dec_attn.apply(x, &seen));
            let x = self
                .cross_attn_norm
                .add(&x, &self.cross_attn.apply(&x, &encoded));
            let x = self.dec_ff_norm.add(&x, &self.dec_ff.apply(&x));
            let next = self
                .shared
                .as_chunks::<DIM>()
                .0
                .iter()
                .zip(&self.logits_bias)
                .map(|(row, b)| dot(row, &x) + b)
                .enumerate()
                .max_by(|a, b| a.1.total_cmp(&b.1))
                .map_or(EOS, |(i, _)| i);
            if next == EOS {
                break;
            }
            output.push(next);
        }
        output
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Columns: word, what kittenml's BART fallback makes of it: greedy
    /// decoding with transformers, then misaki's two substitutions.
    #[test]
    fn decodes_like_transformers() -> Result<(), String> {
        let Some(dir) = option_env!("VA_TTS_MODEL") else {
            return Ok(());
        };
        let bart = Bart::load(&Path::new(dir).join("g2p/g2p_bart_en_us"))?;
        let mut n = 0;
        for line in include_str!("bart.tsv").lines() {
            let (word, want) = line.split_once('\t').unwrap();
            let got = bart.phonemize(word).replace('ɾ', "T").replace('ʔ', "t");
            assert_eq!(got, want, "{word}");
            n += 1;
        }
        assert!(n > 100);
        Ok(())
    }
}
