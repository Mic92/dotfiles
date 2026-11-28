//! English number words, spelled as Python's num2words does: the text
//! normaliser Kitten TTS was trained with reads numbers through it.

const ONES: [&str; 20] = [
    "zero",
    "one",
    "two",
    "three",
    "four",
    "five",
    "six",
    "seven",
    "eight",
    "nine",
    "ten",
    "eleven",
    "twelve",
    "thirteen",
    "fourteen",
    "fifteen",
    "sixteen",
    "seventeen",
    "eighteen",
    "nineteen",
];
const TENS: [&str; 10] = [
    "", "", "twenty", "thirty", "forty", "fifty", "sixty", "seventy", "eighty", "ninety",
];
const SCALES: [(u64, &str); 6] = [
    (1_000_000_000_000_000_000, "quintillion"),
    (1_000_000_000_000_000, "quadrillion"),
    (1_000_000_000_000, "trillion"),
    (1_000_000_000, "billion"),
    (1_000_000, "million"),
    (1_000, "thousand"),
];
const ORDINALS: [(&str, &str); 12] = [
    ("one", "first"),
    ("two", "second"),
    ("three", "third"),
    ("four", "fourth"),
    ("five", "fifth"),
    ("six", "sixth"),
    ("seven", "seventh"),
    ("eight", "eighth"),
    ("nine", "ninth"),
    ("ten", "tenth"),
    ("eleven", "eleventh"),
    ("twelve", "twelfth"),
];

fn small(n: u64) -> &'static str {
    usize::try_from(n)
        .ok()
        .and_then(|i| ONES.get(i))
        .copied()
        .unwrap_or_default()
}

pub fn cardinal(n: u64) -> String {
    if n < 20 {
        return small(n).to_owned();
    }
    if n < 100 {
        let tens = usize::try_from(n / 10)
            .ok()
            .and_then(|i| TENS.get(i))
            .copied()
            .unwrap_or_default();
        return match n % 10 {
            0 => tens.to_owned(),
            r => format!("{tens}-{}", small(r)),
        };
    }
    let (scale, name) = SCALES
        .iter()
        .copied()
        .find(|(s, _)| n >= *s)
        .unwrap_or((100, "hundred"));
    let head = format!("{} {name}", cardinal(n / scale));
    match n % scale {
        0 => head,
        r if r < 100 => format!("{head} and {}", cardinal(r)),
        r if scale == 100 => format!("{head} and {}", cardinal(r)),
        r => format!("{head}, {}", cardinal(r)),
    }
}

pub fn ordinal(n: u64) -> String {
    let words = cardinal(n);
    let cut = words.rfind([' ', '-']).map_or(0, |i| i + 1);
    let (head, last) = words.split_at(cut);
    let last = match ORDINALS.iter().find(|(c, _)| *c == last) {
        Some((_, o)) => (*o).to_owned(),
        None => match last.strip_suffix('y') {
            Some(stem) => format!("{stem}ieth"),
            None => format!("{last}th"),
        },
    };
    format!("{head}{last}")
}

/// "nineteen ninety-nine", "nineteen oh-five", "two thousand and five".
pub fn year(n: u64) -> String {
    let (high, low) = (n / 100, n % 100);
    if high == 0 || (high % 10 == 0 && low < 10) || high >= 100 {
        return cardinal(n);
    }
    let low = match low {
        0 => "hundred".to_owned(),
        1..10 => format!("oh-{}", cardinal(low)),
        _ => cardinal(low),
    };
    format!("{} {low}", cardinal(high))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Columns: number, cardinal, ordinal, year; written by num2words 0.5.
    #[test]
    fn spells_like_num2words() {
        let mut n = 0;
        for line in include_str!("num.tsv").lines() {
            let f: Vec<&str> = line.split('\t').collect();
            let v: u64 = f[0].parse().unwrap();
            assert_eq!(cardinal(v), f[1], "cardinal {v}");
            assert_eq!(ordinal(v), f[2], "ordinal {v}");
            assert_eq!(year(v), f[3], "year {v}");
            n += 1;
        }
        assert!(n > 50);
    }
}
