//! English text to the phoneme string Kitten TTS 2 was trained on
//! (kittenml's `EnglishG2P`): text normalisation, then misaki's lexicon,
//! then CMUdict, then a small BART for words neither knows.

use std::collections::HashMap;
use std::fs;
use std::path::Path;

use misaki_rs::fallback::FallbackError;
use misaki_rs::{Fallback, G2P, Language};
use tinyjson::JsonValue;
use unicode_normalization::UnicodeNormalization;
use unicode_normalization::char::canonical_combining_class;

use super::bart::Bart;
use super::norm::Norm;

const DIGITS: [&str; 10] = [
    "zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine",
];

pub fn read_json(path: &Path) -> Result<HashMap<String, JsonValue>, String> {
    let err = |e: &dyn std::fmt::Display| format!("{}: {e}", path.display());
    let json: JsonValue = fs::read_to_string(path)
        .map_err(|e| err(&e))?
        .parse()
        .map_err(|e: tinyjson::JsonParseError| err(&e))?;
    match json {
        JsonValue::Object(o) => Ok(o),
        _ => Err(err(&"no object")),
    }
}

/// Latin letters NFKD leaves whole.
fn transliterate(c: char) -> &'static str {
    match c {
        'ø' => "o",
        'Ø' => "O",
        'ß' => "ss",
        'æ' => "ae",
        'Æ' => "AE",
        'œ' => "oe",
        'Œ' => "OE",
        'ł' => "l",
        'Ł' => "L",
        'đ' => "d",
        'Đ' => "D",
        '’' => "'",
        _ => "",
    }
}

/// Says what misaki's lexicon cannot.
struct Unknown {
    /// CMUdict in misaki's alphabet, keyed by the lowercase word.
    cmu: HashMap<String, String>,
    bart: Bart,
}

impl Unknown {
    fn load(dir: &Path) -> Result<Self, String> {
        let cmu = read_json(&dir.join("cmu_misaki_us.json"))?
            .into_iter()
            .filter_map(|(word, ps)| match ps {
                JsonValue::String(ps) => Some((word, ps)),
                _ => None,
            })
            .collect();
        Ok(Unknown {
            cmu,
            bart: Bart::load(&dir.join("g2p_bart_en_us"))?,
        })
    }

    fn cmu(&self, word: &str) -> Option<String> {
        let word = word.to_lowercase();
        if let Some(ps) = self.cmu.get(&word) {
            return Some(ps.clone());
        }
        // The possessive, by misaki's -s rule.
        let stem = self.cmu.get(word.strip_suffix("'s")?)?;
        let s = match stem.chars().last()? {
            'p' | 't' | 'k' | 'f' | 'θ' => "s",
            's' | 'z' | 'ʃ' | 'ʒ' | 'ʧ' | 'ʤ' => "ᵻz",
            _ => "z",
        };
        Some(format!("{stem}{s}"))
    }

    fn word(&self, word: &str) -> String {
        if let Some(ps) = self.cmu(word) {
            return ps;
        }
        if word.contains('-') {
            let parts: Vec<String> = word
                .split('-')
                .filter(|p| !p.is_empty())
                .map(|p| self.word(p))
                .collect();
            return parts.join(" ");
        }
        // The substitution misaki applies to its own lexicon's output.
        self.bart
            .phonemize(word)
            .replace('ɾ', "T")
            .replace('ʔ', "t")
    }

    /// Accents are folded so that "café" stays sayable, digits are spelled,
    /// anything else that is no letter is left out.
    fn say(&self, text: &str) -> String {
        let folded: String = text
            .chars()
            .flat_map(|c| match transliterate(c) {
                "" => vec![c],
                t => t.chars().collect(),
            })
            .nfkd()
            .filter(|c| canonical_combining_class(*c) == 0)
            .collect();
        let mut out: Vec<String> = Vec::new();
        let mut rest = folded.as_str();
        while let Some(c) = rest.chars().next() {
            let run = |keep: &dyn Fn(char) -> bool| rest.find(|c| !keep(c)).unwrap_or(rest.len());
            let len = if c.is_ascii_digit() {
                let len = run(&|c| c.is_ascii_digit());
                out.extend(rest[..len].chars().filter_map(|d| {
                    let name = DIGITS.get(usize::try_from(d.to_digit(10)?).ok()?)?;
                    Some(self.word(name))
                }));
                len
            } else if self.bart.spells(c) {
                let len = run(&|c| self.bart.spells(c));
                let letters = rest[..len].trim_matches(['\'', '-', '.']);
                if !letters.is_empty() {
                    out.push(self.word(letters));
                }
                len
            } else {
                c.len_utf8()
            };
            rest = &rest[len..];
        }
        out.retain(|ps| !ps.is_empty());
        out.join(" ")
    }
}

impl Fallback for Unknown {
    fn phonemize(&self, word: &str) -> Result<String, FallbackError> {
        match self.say(word) {
            ps if ps.is_empty() => Err(FallbackError::NoPhonemes {
                word: word.to_owned(),
            }),
            ps => Ok(ps),
        }
    }
}

pub struct English {
    norm: Norm,
    g2p: G2P,
}

impl English {
    /// `dir` holds `cmu_misaki_us.json` and `g2p_bart_en_us/`.
    pub fn load(dir: &Path) -> Result<Self, String> {
        let mut g2p = G2P::with_fallback(Language::EnglishUS, Some(Box::new(Unknown::load(dir)?)));
        // What nothing can say is left out, not marked.
        g2p.unk = String::new();
        Ok(English {
            norm: Norm::new()?,
            g2p,
        })
    }

    pub fn normalize(&self, text: &str) -> String {
        self.norm.normalize(text)
    }

    /// Phonemes of already normalised text, unfiltered.
    pub fn phonemes(&self, text: &str) -> Result<String, String> {
        let (ps, _) = self.g2p.g2p(text).map_err(|e| e.to_string())?;
        Ok(ps.trim().to_owned())
    }
}

/// Sentences of normalised text, each with its closing punctuation.
pub fn sentences(text: &str) -> Vec<&str> {
    let mut out = Vec::new();
    let mut start = 0;
    let mut closed = false;
    for (i, c) in text.char_indices() {
        if !c.is_whitespace() {
            closed = matches!(c, '.' | '!' | '?' | '…');
        } else if closed {
            out.push(&text[start..i]);
            start = i;
            closed = false;
        }
    }
    out.push(&text[start..]);
    out.into_iter()
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn splits_at_sentence_ends() {
        assert_eq!(
            sentences("What?! No... really? Yes - really.  Fine"),
            ["What?!", "No...", "really?", "Yes - really.", "Fine"]
        );
        assert_eq!(sentences("One point five, two."), ["One point five, two."]);
        assert!(sentences("  ").is_empty());
    }

    /// Columns: text, the phonemes kittenml's frontend gives the mini.
    #[test]
    fn phonemizes_like_kittenml() -> Result<(), String> {
        let Some(dir) = option_env!("VA_TTS_MODEL") else {
            return Ok(());
        };
        let dir = Path::new(dir);
        let english = English::load(&dir.join("g2p"))?;
        let vocab = super::super::kitten::read_vocab(&dir.join("vocab.json"))?;
        let mut n = 0;
        let mut wrong = Vec::new();
        for line in include_str!("phonemes.tsv").lines() {
            let (text, want) = line.split_once('\t').unwrap();
            let ps = english.phonemes(&english.normalize(text))?;
            let got: String = ps.chars().filter(|c| vocab.contains_key(c)).collect();
            if got != want {
                wrong.push(format!("{text}\n  want {want}\n  got  {got}"));
            }
            n += 1;
        }
        assert!(
            wrong.is_empty(),
            "{} of {n}:\n{}",
            wrong.len(),
            wrong.join("\n")
        );
        assert!(n > 100);
        Ok(())
    }
}
