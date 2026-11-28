//! Text to its spoken form, as Kitten TTS 2's training did it (kittenml's
//! `tts_norm.py`): dates, times, money, units and abbreviations are spelled
//! out before G2P. Sentence punctuation stays, the model uses it for prosody.

use fancy_regex::{Captures, Regex};
use unicode_normalization::UnicodeNormalization;

use super::num::{cardinal, ordinal, year};

const MONTHS: [&str; 12] = [
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
];
const UNITS: &[(&str, &str)] = &[
    ("km", "kilometres"),
    ("mi", "miles"),
    ("cm", "centimetres"),
    ("mm", "millimetres"),
    ("kg", "kilograms"),
    ("lb", "pounds"),
    ("lbs", "pounds"),
    ("oz", "ounces"),
    ("ml", "millilitres"),
    ("l", "litres"),
    ("ft", "feet"),
    ("in", "inches"),
    ("hr", "hours"),
    ("hrs", "hours"),
    ("min", "minutes"),
    ("mins", "minutes"),
    ("sec", "seconds"),
    ("secs", "seconds"),
    ("ms", "milliseconds"),
    ("gb", "gigabytes"),
    ("mb", "megabytes"),
    ("kb", "kilobytes"),
    ("tb", "terabytes"),
    ("hz", "hertz"),
    ("khz", "kilohertz"),
    ("mhz", "megahertz"),
    ("ghz", "gigahertz"),
    ("kw", "kilowatts"),
    ("mph", "miles per hour"),
    ("kph", "kilometres per hour"),
];
const FRACTIONS: &[((u64, u64), &str)] = &[
    ((1, 2), "a half"),
    ((1, 3), "a third"),
    ((2, 3), "two thirds"),
    ((1, 4), "a quarter"),
    ((3, 4), "three quarters"),
    ((1, 8), "an eighth"),
];
const ABBREV: &[(&str, &str)] = &[
    ("mr", "Mister"),
    ("mrs", "Missus"),
    ("ms", "Miss"),
    ("dr", "Doctor"),
    ("prof", "Professor"),
    ("rev", "Reverend"),
    ("hon", "Honourable"),
    ("ext", "extension"),
    ("approx", "approximately"),
    ("vs", "versus"),
    ("est", "estimated"),
    ("dept", "department"),
    ("univ", "university"),
    ("fig", "figure"),
    ("eq", "equation"),
    ("ref", "reference"),
    ("vol", "volume"),
    ("incl", "including"),
    ("excl", "excluding"),
    ("min", "minimum"),
    ("max", "maximum"),
    ("avg", "average"),
    ("mt", "mount"),
    ("ft", "fort"),
    ("appt", "appointment"),
    ("pp", "pages"),
    ("jr", "Junior"),
    ("sr", "Senior"),
    ("inc", "Incorporated"),
    ("ltd", "Limited"),
    ("corp", "Corporation"),
    ("mins", "minutes"),
    ("hrs", "hours"),
    ("wks", "weeks"),
    ("yrs", "years"),
];
/// Case-sensitive: "sat." and "mar." are words.
const CALENDAR: &[(&str, &str)] = &[
    ("Mon", "Monday"),
    ("Tue", "Tuesday"),
    ("Tues", "Tuesday"),
    ("Wed", "Wednesday"),
    ("Weds", "Wednesday"),
    ("Thu", "Thursday"),
    ("Thur", "Thursday"),
    ("Thurs", "Thursday"),
    ("Fri", "Friday"),
    ("Sat", "Saturday"),
    ("Sun", "Sunday"),
    ("Jan", "January"),
    ("Feb", "February"),
    ("Mar", "March"),
    ("Apr", "April"),
    ("Jun", "June"),
    ("Jul", "July"),
    ("Aug", "August"),
    ("Sep", "September"),
    ("Sept", "September"),
    ("Oct", "October"),
    ("Nov", "November"),
    ("Dec", "December"),
];
const SYMBOLS: &[(&str, &str)] = &[
    ("%", " percent "),
    ("&", " and "),
    ("@", " at "),
    ("+", " plus "),
    ("=", " equals "),
    ("×", " times "),
    ("÷", " divided by "),
    ("<", " less than "),
    (">", " greater than "),
    ("~", " about "),
    ("°", " degrees "),
    ("€", " euros "),
    ("£", " pounds "),
    ("¥", " yen "),
    ("©", " copyright "),
    ("™", " trademark "),
    ("§", " section "),
];
const ROMAN: [&str; 12] = [
    "i", "ii", "iii", "iv", "v", "vi", "vii", "viii", "ix", "x", "xi", "xii",
];
const ROMAN_CTX: &str = "chapter|section|part|volume|book|act|phase|appendix|world war|type|class|figure|table|step|stage";
const NUMBER: &str = r"\d[\d,]*(?:\.\d+)?";

fn lookup<'a>(table: &[(&str, &'a str)], key: &str) -> Option<&'a str> {
    table.iter().find(|(k, _)| *k == key).map(|(_, v)| *v)
}

fn group<'a>(c: &Captures<'a>, i: usize) -> &'a str {
    c.get(i).map_or("", |m| m.as_str())
}

fn end(c: &Captures) -> usize {
    c.get(0).map_or(0, |m| m.end())
}

/// A match that cannot be read keeps its text, as does everything when the
/// regex engine gives up.
fn sub(re: &Regex, s: &str, mut f: impl FnMut(&Captures) -> Option<String>) -> String {
    re.try_replacen(s, 0, |c: &Captures| {
        f(c).unwrap_or_else(|| group(c, 0).to_owned())
    })
    .map_or_else(|_| s.to_owned(), |c| c.into_owned())
}

fn int(s: &str) -> Option<u64> {
    s.parse().ok()
}

fn card(digits: &str) -> String {
    int(digits).map_or_else(|| digits.to_owned(), cardinal)
}

fn spell_digits(digits: &str) -> String {
    let words: Vec<String> = digits
        .chars()
        .filter_map(|d| d.to_digit(10))
        .map(|d| cardinal(u64::from(d)))
        .collect();
    words.join(" ")
}

fn spoken_year(y: u64) -> String {
    if (1100..=2099).contains(&y) {
        year(y)
    } else {
        cardinal(y)
    }
}

/// "1,234.50" -> "one thousand, two hundred and thirty-four point five zero".
fn decimal(tok: &str) -> String {
    let tok = tok.replace(',', "");
    if !tok.contains(|c: char| c.is_ascii_digit()) {
        return tok;
    }
    match tok.split_once('.') {
        Some((a, b)) => format!(
            "{} point {}",
            card(if a.is_empty() { "0" } else { a }),
            spell_digits(b)
        ),
        None => card(&tok),
    }
}

/// The am/pm patterns end in an optional "." and so swallow a sentence's
/// full stop, which the model needs for its final intonation.
fn keep_final_dot(text: &str, c: &Captures, out: String) -> String {
    if !group(c, 0).ends_with('.') {
        return out;
    }
    let rest = &text[end(c)..];
    let ends_sentence = rest.trim().is_empty()
        || (rest.starts_with(char::is_whitespace) && rest.trim().starts_with(char::is_uppercase));
    if ends_sentence { out + "." } else { out }
}

fn plural(n: u64) -> &'static str {
    if n == 1 { "" } else { "s" }
}

pub struct Norm {
    /// Applied in order, each match replaced by the literal.
    early: Vec<(Regex, &'static str)>,
    iso_date: Regex,
    slash_date: Regex,
    month_date: Regex,
    time: Regex,
    bare_hour: Regex,
    phone: Regex,
    money: Regex,
    version: Regex,
    fraction: Regex,
    magnitude: Regex,
    unit: Regex,
    degrees: Regex,
    abbrev: Vec<(Regex, &'static str)>,
    calendar: Regex,
    titles: Regex,
    roman: Regex,
    ordinal: Regex,
    range: Regex,
    minus: Regex,
    number: Regex,
    junk: Regex,
    space_before_mark: Regex,
    mark_without_space: Regex,
}

impl Norm {
    pub fn new() -> Result<Self, String> {
        // ASCII digits only: the matches are parsed and sliced as such.
        let re = |p: &str| Regex::new(&p.replace(r"\d", "[0-9]")).map_err(|e| format!("{p}: {e}"));
        let literal = |rules: &[(&str, &'static str)]| {
            rules
                .iter()
                .map(|(p, to)| Ok((re(p)?, *to)))
                .collect::<Result<Vec<_>, String>>()
        };
        Ok(Norm {
            early: literal(&[
                (r"https?://\S+|www\.\S+", " link "),
                (r"\b[\w.+-]+@[\w-]+\.[\w.]+\b", " email address "),
                (r"(?i)\be\.\s?g\.", "for example,"),
                (r"(?i)\bi\.\s?e\.", "that is,"),
                (r"(?i)\betc\.", "etcetera"),
                (r"(?i)\bvs\.?\b", "versus"),
            ])?,
            iso_date: re(r"\b(\d{4})-(\d{1,2})-(\d{1,2})\b")?,
            slash_date: re(r"\b(\d{1,2})/(\d{1,2})/(\d{2,4})\b")?,
            month_date: re(&format!(
                r"(?i)\b({})\s+(\d{{1,2}}),?\s+(\d{{4}})\b",
                MONTHS.join("|")
            ))?,
            // \s* sits inside the am/pm group so that a bare H:MM leaves
            // the following space alone.
            time: re(r"(?i)\b(\d{1,2}):(\d{2})(?:\s*([ap]\.?m\.?))?")?,
            bare_hour: re(r"(?i)\b(\d{1,2})\s*([ap])\.?m\.?(?![a-z])")?,
            phone: re(r"\b(?:\+?1[-.\s]?)?(?:\(\d{3}\)|\d{3})[-.\s]\d{3}[-.\s]?\d{0,4}\b")?,
            money: re(&format!(r"\$\s?({NUMBER})(?:\s?([KkMmBbTt])\b)?"))?,
            version: re(r"\b(\d+)\.(\d+)\.(\d+)\b")?,
            fraction: re(r"\b(\d{1,3})/(\d{1,3})\b")?,
            magnitude: re(&format!(r"\b({NUMBER})\s*([KMBT])\b"))?,
            unit: re(&format!(r"(?i)\b({NUMBER})(\s?)({})\b", keys(UNITS)))?,
            degrees: re(r"([-−]?[\d.]+)\s?°\s?([CF])\b")?,
            abbrev: literal(&[
                // "St. Paul" is a saint, "Paul St." a street.
                (r"\bSt\.\s+(?=[A-Z])", "Saint "),
                (r"\bSt\.(?=\s*$)", "Street."),
                (r#"\bSt\.(?=\s*["'\)])"#, "Street."),
                (r"\bSt\.(?!\s+[A-Z])", "Street"),
                (r"\bAve\.", "Avenue"),
                (r"\bRd\.", "Road"),
                (r"\bBlvd\.", "Boulevard"),
                (r"\bNo\.\s*(?=\d)", "number "),
                (r"\bNos\.\s*(?=\d)", "numbers "),
            ])?,
            calendar: re(&format!(r"\b({})\.", keys(CALENDAR)))?,
            titles: re(&format!(r"(?i)\b({})\.", keys(ABBREV)))?,
            roman: re(&format!(r"\b((?i:{ROMAN_CTX}))\s+([IVXivx]{{1,4}})\b"))?,
            ordinal: re(r"(?i)\b(\d+)(?:st|nd|rd|th)\b")?,
            range: re(r"\b(\d+)\s?[-–—]\s?(\d+)\b")?,
            minus: re(r"(?<![\w.])[-−](?=\d)")?,
            number: re(&format!(r"\b{NUMBER}\b"))?,
            junk: re(r"[_*`^|\\/\[\]{}<>]")?,
            space_before_mark: re(r"\s+([.,!?;])")?,
            mark_without_space: re(r#"([.,!?;])(?=[^\s"',.!?;])"#)?,
        })
    }

    pub fn normalize(&self, text: &str) -> String {
        let mut s: String = text.nfkc().collect();
        for (from, to) in [
            ("’", "'"),
            ("‘", "'"),
            ("“", "\""),
            ("”", "\""),
            ("—", " - "),
            ("–", "-"),
            ("…", "..."),
        ] {
            s = s.replace(from, to);
        }
        s = Self::literals(&self.early, s);
        s = self.dates(&s);
        s = self.times(&s);
        s = self.phones(&s);
        s = self.money(&s);
        s = sub(&self.version, &s, |c| {
            Some([1, 2, 3].map(|i| card(group(c, i))).join(" point "))
        });
        s = self.fractions(&s);
        s = sub(&self.magnitude, &s, |c| {
            Some(format!(
                "{} {}",
                decimal(group(c, 1)),
                magnitude(group(c, 2))?
            ))
        });
        s = self.units(&s);
        s = Self::literals(&self.abbrev, s);
        s = sub(&self.calendar, &s, |c| {
            lookup(CALENDAR, group(c, 1)).map(str::to_owned)
        });
        s = sub(&self.titles, &s, |c| {
            lookup(ABBREV, &group(c, 1).to_lowercase()).map(str::to_owned)
        });
        s = self.romans(&s);
        s = sub(&self.ordinal, &s, |c| int(group(c, 1)).map(ordinal));
        s = sub(&self.range, &s, |c| {
            Some(format!("{} to {}", card(group(c, 1)), card(group(c, 2))))
        });
        for (from, to) in SYMBOLS {
            s = s.replace(from, to);
        }
        s = sub(&self.minus, &s, |_| Some("minus ".to_owned()));
        s = sub(&self.number, &s, |c| {
            let tok = group(c, 0);
            // A bare four-digit number in prose is usually a year.
            match int(tok) {
                Some(y) if tok.len() == 4 && (1100..=2099).contains(&y) => Some(year(y)),
                _ => Some(decimal(tok)),
            }
        });
        // A colon the time rule left is a pause.
        s = s.replace(':', ",");
        s = sub(&self.junk, &s, |_| Some(" ".to_owned()));
        s = sub(&self.space_before_mark, &s, |c| {
            Some(group(c, 1).to_owned())
        });
        s = sub(&self.mark_without_space, &s, |c| {
            Some(format!("{} ", group(c, 1)))
        });
        s.split_whitespace().collect::<Vec<_>>().join(" ")
    }

    fn literals(rules: &[(Regex, &'static str)], mut s: String) -> String {
        for (re, to) in rules {
            s = sub(re, &s, |_| Some((*to).to_owned()));
        }
        s
    }

    fn dates(&self, s: &str) -> String {
        let spoken = |month: u64, day: u64, y: u64| {
            let name = usize::try_from(month.checked_sub(1)?)
                .ok()
                .and_then(|i| MONTHS.get(i))?;
            (1..=31)
                .contains(&day)
                .then(|| format!("{name} {}, {}", ordinal(day), spoken_year(y)))
        };
        let s = sub(&self.iso_date, s, |c| {
            spoken(int(group(c, 2))?, int(group(c, 3))?, int(group(c, 1))?)
        });
        let s = sub(&self.slash_date, &s, |c| {
            let y = match int(group(c, 3))? {
                y @ 0..50 => y + 2000,
                y @ 50..100 => y + 1900,
                y => y,
            };
            spoken(int(group(c, 1))?, int(group(c, 2))?, y)
        });
        sub(&self.month_date, &s, |c| {
            Some(format!(
                "{} {}, {}",
                group(c, 1),
                ordinal(int(group(c, 2))?),
                spoken_year(int(group(c, 3))?)
            ))
        })
    }

    fn times(&self, s: &str) -> String {
        let s = sub(&self.time, s, |c| {
            let (mut h, mi) = (int(group(c, 1))?, int(group(c, 2))?);
            if h > 23 || mi > 59 {
                return None;
            }
            let suffix = match group(c, 3).chars().next() {
                Some('a' | 'A') => " AM",
                Some(_) => " PM",
                None if h == 0 => {
                    h = 12;
                    " AM"
                }
                None => "",
            };
            let twelve = if suffix.is_empty() || h <= 12 {
                h
            } else {
                h - 12
            };
            let spoken = match mi {
                0 if suffix.is_empty() => format!("{} o'clock", cardinal(h)),
                0 => cardinal(twelve),
                1..10 => format!("{} oh {}", cardinal(twelve), cardinal(mi)),
                _ => format!("{} {}", cardinal(twelve), cardinal(mi)),
            };
            Some(keep_final_dot(s, c, spoken + suffix))
        });
        sub(&self.bare_hour, &s, |c| {
            let h = int(group(c, 1))?;
            let half = if group(c, 2).eq_ignore_ascii_case("a") {
                "AM"
            } else {
                "PM"
            };
            (1..=12)
                .contains(&h)
                .then(|| keep_final_dot(&s, c, format!("{} {half}", cardinal(h))))
        })
    }

    fn phones(&self, s: &str) -> String {
        sub(&self.phone, s, |c| {
            let digits: String = group(c, 0).chars().filter(char::is_ascii_digit).collect();
            if !(7..=11).contains(&digits.len()) {
                return None;
            }
            let mut groups = Vec::new();
            let country = usize::from(digits.len() == 11 && digits.starts_with('1'));
            if country == 1 {
                groups.push("one".to_owned());
            }
            for (a, b) in [(0, 3), (3, 6), (6, usize::MAX)] {
                let (a, b) = (country + a, b.saturating_add(country).min(digits.len()));
                if a < b {
                    groups.push(spell_digits(&digits[a..b]));
                }
            }
            Some(groups.join(", "))
        })
    }

    fn money(&self, s: &str) -> String {
        sub(&self.money, s, |c| {
            let amount = group(c, 1).replace(',', "");
            let (whole, cents) = amount.split_once('.').unwrap_or((&amount, ""));
            let dollars = int(whole)?;
            if let Some(scale) = magnitude(group(c, 2)) {
                let fraction = if cents.chars().all(|d| d == '0') {
                    String::new()
                } else {
                    format!(" point {}", spell_digits(cents))
                };
                return Some(format!("{}{fraction} {scale} dollars", cardinal(dollars)));
            }
            let spoken = format!("{} dollar{}", cardinal(dollars), plural(dollars));
            match int(&format!("{cents}00")[..2])? {
                0 => Some(spoken),
                n => Some(format!("{spoken} and {} cent{}", cardinal(n), plural(n))),
            }
        })
    }

    fn fractions(&self, s: &str) -> String {
        sub(&self.fraction, s, |c| {
            let (a, b) = (int(group(c, 1))?, int(group(c, 2))?);
            if let Some((_, name)) = FRACTIONS.iter().find(|(f, _)| *f == (a, b)) {
                return Some((*name).to_owned());
            }
            (b != 0).then(|| {
                let s = if a == 1 { "" } else { "s" };
                format!("{} {}{s}", cardinal(a), ordinal(b))
            })
        })
    }

    fn units(&self, s: &str) -> String {
        let s = sub(&self.unit, s, |c| {
            let (n, unit) = (group(c, 1), group(c, 3).to_lowercase());
            // "3 in a row" is not a length.
            if unit == "in" && !group(c, 2).is_empty() {
                return None;
            }
            let word = lookup(UNITS, &unit)?;
            let one = matches!(n.replace(',', "").as_str(), "1" | "1.0");
            let word = match word {
                "inches" if one => "inch",
                "feet" if one => "foot",
                _ if one => word.trim_end_matches('s'),
                _ => word,
            };
            Some(format!("{} {word}", decimal(n)))
        });
        sub(&self.degrees, &s, |c| {
            let raw = group(c, 1);
            let (minus, value) = match raw.strip_prefix(['-', '−']) {
                Some(v) => ("minus ", v),
                None => ("", raw),
            };
            let scale = if group(c, 2) == "C" {
                "Celsius"
            } else {
                "Fahrenheit"
            };
            Some(format!("{minus}{} degrees {scale}", decimal(value)))
        })
    }

    fn romans(&self, s: &str) -> String {
        sub(&self.roman, s, |c| {
            let (ctx, numeral) = (group(c, 1), group(c, 2));
            // "the part I like" is not part one.
            if numeral.eq_ignore_ascii_case("i") && !ctx.starts_with(char::is_uppercase) {
                return None;
            }
            let n = ROMAN.iter().position(|r| *r == numeral.to_lowercase())?;
            Some(format!("{ctx} {}", cardinal(u64::try_from(n + 1).ok()?)))
        })
    }
}

/// Longest first, so that "mins" is not read as "min".
fn keys(table: &[(&str, &str)]) -> String {
    let mut keys: Vec<&str> = table.iter().map(|(k, _)| *k).collect();
    keys.sort_by_key(|k| std::cmp::Reverse(k.len()));
    keys.join("|")
}

fn magnitude(suffix: &str) -> Option<&'static str> {
    match suffix.to_ascii_lowercase().as_str() {
        "k" => Some("thousand"),
        "m" => Some("million"),
        "b" => Some("billion"),
        "t" => Some("trillion"),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Columns: text, what kittenml's `tts_norm.normalize` makes of it.
    #[test]
    fn normalises_like_kittenml() {
        let norm = Norm::new().unwrap();
        let mut n = 0;
        for line in include_str!("norm.tsv").lines() {
            let (text, want) = line.split_once('\t').unwrap();
            assert_eq!(norm.normalize(text), want, "{text}");
            n += 1;
        }
        assert!(n > 100);
    }

    #[test]
    fn keeps_words_that_look_like_units_or_numerals() {
        let norm = Norm::new().unwrap();
        assert_eq!(
            norm.normalize("That's 3 in a row, 2in wide."),
            "That's three in a row, two inches wide."
        );
        assert_eq!(
            norm.normalize("It is 1in and 1ft."),
            "It is one inch and one foot."
        );
        assert_eq!(
            norm.normalize("That's the part I like in Part I."),
            "That's the part I like in Part one."
        );
    }
}
