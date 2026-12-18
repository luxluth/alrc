//! LRC and Advanced LRC (`.lrc` / `.alrc`) parser and serializer.

use crate::LyricText;
#[cfg(feature = "serde")]
use serde::{Deserialize, Serialize};
use std::{collections::HashMap, fmt, time::Duration};

/// HashMap that stores key-value pairs of metadata attributes.
pub type Metadata = HashMap<String, String>;

/// Error returned when parsing LRC/ALRC input fails.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    /// 1-based line number where the error occurred.
    pub line: usize,
    /// Specific reason the parse failed.
    pub kind: ParseErrorKind,
}

impl ParseError {
    fn new(line: usize, kind: ParseErrorKind) -> Self {
        Self { line, kind }
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "line {}: {}", self.line, self.kind)
    }
}

impl std::error::Error for ParseError {}

/// Specific category of a [`ParseError`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParseErrorKind {
    /// A timestamp could not be parsed or has out-of-range fields.
    InvalidTimestamp(String),
    /// A metadata or marker tag is malformed.
    InvalidTag(String),
    /// A non-empty lyric line is missing a leading `[mm:ss]` timestamp.
    MissingTimestamp,
    /// A `{#vocal:...}` tag is unclosed or malformed.
    InvalidVocal(String),
    /// An `[offset:...]` metadata value is not a valid signed integer.
    InvalidOffset(String),
}

impl fmt::Display for ParseErrorKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ParseErrorKind::InvalidTimestamp(s) => write!(f, "invalid timestamp: {s}"),
            ParseErrorKind::InvalidTag(s) => write!(f, "invalid tag: {s}"),
            ParseErrorKind::MissingTimestamp => write!(f, "missing leading timestamp"),
            ParseErrorKind::InvalidVocal(s) => write!(f, "invalid vocal tag: {s}"),
            ParseErrorKind::InvalidOffset(s) => write!(f, "invalid offset value: {s}"),
        }
    }
}

/// Marker used to denote context for subsequent lyric lines.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Marker {
    /// Named marker (`{@key:value}`).
    Named(String, String),
    /// No active marker.
    Empty,
}

impl fmt::Display for Marker {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Marker::Named(key, value) => write!(f, "[MARKER:Named({key})] {value}"),
            Marker::Empty => write!(f, "[MARKER:Empty]"),
        }
    }
}

/// A chunk of lyric text that starts at a specific timestamp.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Syllable {
    /// Syllable text.
    pub text: String,
    /// Time at which the syllable is pronounced.
    pub start: RawTimestamp,
}

impl Syllable {
    fn parse_many(input: &str, start_time: RawTimestamp) -> Vec<Self> {
        let mut syllables = Vec::new();
        let mut current_text = String::new();
        let mut current_time = start_time;
        let mut rest = input;

        while !rest.is_empty() {
            if let Some(lt_idx) = rest.find('<') {
                current_text.push_str(&rest[..lt_idx]);
                let after_lt = &rest[lt_idx + 1..];
                if let Some(gt_idx) = after_lt.find('>') {
                    let candidate = &after_lt[..gt_idx];
                    if let Ok(ts) = RawTimestamp::parse_inner(candidate) {
                        if !current_text.is_empty() {
                            syllables.push(Syllable {
                                text: std::mem::take(&mut current_text),
                                start: current_time,
                            });
                        }
                        current_time = ts;
                        rest = &after_lt[gt_idx + 1..];
                        continue;
                    }
                }
                // Not a valid inline timestamp; keep `<` as literal text.
                current_text.push('<');
                rest = after_lt;
            } else {
                current_text.push_str(rest);
                break;
            }
        }

        if !current_text.is_empty() {
            syllables.push(Syllable {
                text: current_text,
                start: current_time,
            });
        }

        syllables
    }
}

fn join_syllables(syllables: &[Syllable]) -> String {
    let mut out = String::new();
    for s in syllables {
        out.push_str(&s.text);
    }
    out
}

fn format_syllables(syllables: &[Syllable], line_time: RawTimestamp) -> String {
    let mut out = String::new();
    for (idx, s) in syllables.iter().enumerate() {
        if idx > 0 || s.start != line_time {
            out.push('<');
            out.push_str(&s.start.to_string());
            out.push('>');
        }
        out.push_str(&s.text);
    }
    out
}

/// Background vocal container.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Vocal {
    /// Global vocal text.
    pub text: String,
    /// Time at which the vocal starts.
    pub time: RawTimestamp,
    /// Timed syllables within the vocal.
    pub syllables: Vec<Syllable>,
}

impl Vocal {
    fn parse(input: &str, start_time: RawTimestamp) -> Self {
        let syllables = Syllable::parse_many(input, start_time);
        let text = join_syllables(&syllables);
        let time = syllables.first().map(|s| s.start).unwrap_or(start_time);
        Self {
            text,
            time,
            syllables,
        }
    }
}

/// A single timed lyric line.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Line {
    /// Active [`Marker`] for this line.
    pub marker: Marker,
    /// Timed [`Syllable`]s for this line.
    pub syllables: Vec<Syllable>,
    /// Plain text of the line (with `{#vocal:...}` and `<...>` tags stripped).
    pub text: String,
    /// Lyric line start timestamp.
    pub time: RawTimestamp,
    /// Background [`Vocal`]s on this line.
    pub vocals: Vec<Vocal>,
    /// Line translations (`{#tr:...}`).
    pub translations: Vec<LyricText>,
    /// Line transliterations / romanizations (`{#tl:...}`).
    pub transliterations: Vec<LyricText>,
    /// 1-based source line number.
    pub ln: usize,
    /// Whether this line is an `#INSTRUMENTAL` pause marker.
    pub is_instrumental: bool,
}

/// Parsed LRC/ALRC document container.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AdvancedLrc {
    /// Lyrics [`Metadata`] tags.
    pub metadata: Metadata,
    /// Parsed [`Line`]s.
    pub lines: Vec<Line>,
}

impl AdvancedLrc {
    /// Parse an LRC or ALRC formatted string.
    pub fn parse(input: &str) -> Result<Self, ParseError> {
        let mut metadata = Metadata::new();
        let mut parsed_lines = Vec::new();
        let mut current_marker = Marker::Empty;

        for (idx, raw_line) in input.lines().enumerate() {
            let ln = idx + 1;
            let line = raw_line.trim();
            if line.is_empty() || line.starts_with('#') {
                continue;
            }

            if line.starts_with('{') && line.ends_with('}') {
                let inner = &line[1..line.len() - 1];
                let (key, value) = inner.split_once(':').ok_or_else(|| {
                    ParseError::new(ln, ParseErrorKind::InvalidTag(line.to_string()))
                })?;
                if let Some(marker_name) = key.strip_prefix('@') {
                    if marker_name.is_empty() {
                        return Err(ParseError::new(
                            ln,
                            ParseErrorKind::InvalidTag(line.to_string()),
                        ));
                    }
                    current_marker = Marker::Named(marker_name.to_string(), value.to_string());
                } else {
                    return Err(ParseError::new(
                        ln,
                        ParseErrorKind::InvalidTag(line.to_string()),
                    ));
                }
                continue;
            }

            if line.starts_with('[') && !starts_with_timestamp(line) {
                if !line.ends_with(']') {
                    return Err(ParseError::new(
                        ln,
                        ParseErrorKind::InvalidTag(line.to_string()),
                    ));
                }
                let inner = &line[1..line.len() - 1];
                let (key, value) = inner.split_once(':').ok_or_else(|| {
                    ParseError::new(ln, ParseErrorKind::InvalidTag(line.to_string()))
                })?;
                if key.is_empty() {
                    return Err(ParseError::new(
                        ln,
                        ParseErrorKind::InvalidTag(line.to_string()),
                    ));
                }
                metadata.insert(key.to_string(), value.to_string());
                continue;
            }

            parsed_lines.extend(Self::parse_line(line, &current_marker, ln)?);
        }

        Ok(Self {
            metadata,
            lines: parsed_lines,
        })
    }

    fn parse_line(line: &str, current_marker: &Marker, ln: usize) -> Result<Vec<Line>, ParseError> {
        let (times, remaining) = RawTimestamp::parse_many(line, ln)?;
        if times.is_empty() {
            return Err(ParseError::new(ln, ParseErrorKind::MissingTimestamp));
        }

        let extracted = extract_inline_tags(remaining, ln)?;
        let is_instrumental = extracted.text == "#INSTRUMENTAL";

        let mut lines = Vec::with_capacity(times.len());
        for time in times {
            let vocals = extracted
                .vocals
                .iter()
                .map(|v| Vocal::parse(v, time))
                .collect();
            let syllables = Syllable::parse_many(&extracted.text, time);
            let plain_text = join_syllables(&syllables);

            lines.push(Line {
                marker: current_marker.clone(),
                syllables,
                text: plain_text,
                time,
                vocals,
                translations: extracted.translations.clone(),
                transliterations: extracted.transliterations.clone(),
                ln,
                is_instrumental,
            });
        }

        Ok(lines)
    }

    /// Sort all lyric lines chronologically by their start timestamp.
    pub fn sort_lines(&mut self) {
        self.lines.sort_by_key(|line| line.time);
    }

    /// Shift all line, syllable, and vocal timestamps by `offset_ms` milliseconds.
    ///
    /// Positive values delay timestamps; negative values advance them (clamped at `00:00.000`).
    pub fn shift_timestamps(&mut self, offset_ms: i64) {
        for line in &mut self.lines {
            line.time = line.time.shifted_ms(offset_ms);
            for syl in &mut line.syllables {
                syl.start = syl.start.shifted_ms(offset_ms);
            }
            for vocal in &mut line.vocals {
                vocal.time = vocal.time.shifted_ms(offset_ms);
                for syl in &mut vocal.syllables {
                    syl.start = syl.start.shifted_ms(offset_ms);
                }
            }
        }
    }

    /// Apply the `[offset:+/-ms]` metadata tag if present, then remove it from `metadata`.
    ///
    /// Per the LRC specification, a positive offset shifts lyrics earlier (subtracts `offset` ms),
    /// and a negative offset shifts lyrics later (adds `|offset|` ms).
    pub fn apply_offset(&mut self) -> Result<(), ParseError> {
        if let Some(raw_offset) = self.metadata.get("offset").cloned() {
            let offset_ms: i64 = raw_offset
                .trim()
                .parse()
                .map_err(|_| ParseError::new(0, ParseErrorKind::InvalidOffset(raw_offset)))?;
            self.shift_timestamps(-offset_ms);
            self.metadata.remove("offset");
        }
        Ok(())
    }

    /// Serialize this document back into LRC/ALRC format.
    pub fn to_lrc(&self) -> String {
        let mut out = String::new();

        let mut meta_keys: Vec<&String> = self.metadata.keys().collect();
        meta_keys.sort();
        for key in meta_keys {
            if let Some(val) = self.metadata.get(key) {
                out.push('[');
                out.push_str(key);
                out.push(':');
                out.push_str(val);
                out.push_str("]\n");
            }
        }

        if !self.metadata.is_empty() && !self.lines.is_empty() {
            out.push('\n');
        }

        let mut last_marker = Marker::Empty;
        for line in &self.lines {
            if line.marker != last_marker {
                if let Marker::Named(k, v) = &line.marker {
                    out.push_str("{@");
                    out.push_str(k);
                    out.push(':');
                    out.push_str(v);
                    out.push_str("}\n");
                }
                last_marker = line.marker.clone();
            }

            out.push('[');
            out.push_str(&line.time.to_string());
            out.push(']');

            let body = if line.syllables.is_empty() {
                line.text.clone()
            } else {
                format_syllables(&line.syllables, line.time)
            };

            if !body.is_empty() {
                out.push(' ');
                out.push_str(&body);
            }

            for vocal in &line.vocals {
                out.push_str(" {#vocal:");
                let vocal_body = if vocal.syllables.is_empty() {
                    vocal.text.clone()
                } else {
                    format_syllables(&vocal.syllables, line.time)
                };
                out.push_str(&vocal_body);
                out.push('}');
            }

            for tr in &line.translations {
                write_annotated_tag(&mut out, "tr", tr);
            }
            for tl in &line.transliterations {
                write_annotated_tag(&mut out, "tl", tl);
            }

            out.push('\n');
        }

        out
    }
}

impl fmt::Display for AdvancedLrc {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.to_lrc())
    }
}

fn starts_with_timestamp(line: &str) -> bool {
    let trimmed = line.trim_start();
    if !trimmed.starts_with('[') {
        return false;
    }
    if let Some(close) = trimmed.find(']') {
        let inner = &trimmed[1..close];
        if let Some((mins, _)) = inner.split_once(':') {
            return !mins.is_empty() && mins.bytes().all(|b| b.is_ascii_digit());
        }
    }
    false
}

struct ExtractedTags {
    text: String,
    vocals: Vec<String>,
    translations: Vec<LyricText>,
    transliterations: Vec<LyricText>,
}

fn write_annotated_tag(out: &mut String, tag: &str, item: &LyricText) {
    out.push_str(" {#");
    out.push_str(tag);
    out.push(':');
    if let Some(ref lang) = item.lang {
        out.push_str(lang);
        out.push(':');
    }
    out.push_str(&item.text);
    out.push('}');
}

fn parse_lang_and_text(raw: &str) -> LyricText {
    if let Some((candidate, rest)) = raw.split_once(':') {
        let is_lang_code = !candidate.is_empty()
            && candidate.len() <= 12
            && candidate
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'-')
            && (candidate.contains('-')
                || ((candidate.len() == 2 || candidate.len() == 3)
                    && candidate.bytes().all(|b| b.is_ascii_lowercase())));
        if is_lang_code {
            return LyricText {
                lang: Some(candidate.to_string()),
                text: rest.trim_start().to_string(),
            };
        }
    }
    LyricText {
        lang: None,
        text: raw.to_string(),
    }
}

fn extract_inline_tags(input: &str, ln: usize) -> Result<ExtractedTags, ParseError> {
    const TAGS: &[(&str, usize)] = &[("{#vocal:", 0), ("{#tr:", 1), ("{#tl:", 2)];

    let mut text = String::new();
    let mut vocals = Vec::new();
    let mut translations = Vec::new();
    let mut transliterations = Vec::new();
    let mut rest = input.trim();

    while let Some((start, prefix_len, kind)) = TAGS
        .iter()
        .filter_map(|&(prefix, kind)| rest.find(prefix).map(|idx| (idx, prefix.len(), kind)))
        .min_by_key(|&(idx, _, _)| idx)
    {
        let before = rest[..start].trim_end();
        if !before.is_empty() {
            if !text.is_empty() {
                text.push(' ');
            }
            text.push_str(before);
        }

        let after_prefix = &rest[start + prefix_len..];
        let end = after_prefix.find('}').ok_or_else(|| {
            ParseError::new(ln, ParseErrorKind::InvalidVocal(after_prefix.to_string()))
        })?;
        let payload = &after_prefix[..end];
        match kind {
            0 => vocals.push(payload.to_string()),
            1 => translations.push(parse_lang_and_text(payload)),
            2 => transliterations.push(parse_lang_and_text(payload)),
            _ => unreachable!(),
        }
        rest = after_prefix[end + 1..].trim_start();
    }

    if !rest.is_empty() {
        if !text.is_empty() {
            text.push(' ');
        }
        text.push_str(rest);
    }

    Ok(ExtractedTags {
        text,
        vocals,
        translations,
        transliterations,
    })
}

/// LRC timestamp (`mm:ss` or `mm:ss.xx` / `mm:ss.xxx`).
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct RawTimestamp {
    /// Timestamp minutes.
    pub minutes: u32,
    /// Timestamp seconds (`0..=59`).
    pub seconds: u8,
    /// Normalized milliseconds (`0..=999`).
    pub millis: Option<u16>,
}

impl Ord for RawTimestamp {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.to_duration().cmp(&other.to_duration())
    }
}

impl PartialOrd for RawTimestamp {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl RawTimestamp {
    /// Construct a [`RawTimestamp`] from a [`Duration`].
    pub fn from_duration(duration: Duration) -> Self {
        let total_ms = duration.as_millis() as u64;
        let minutes = (total_ms / 60_000) as u32;
        let seconds = ((total_ms % 60_000) / 1_000) as u8;
        let ms = (total_ms % 1_000) as u16;
        Self {
            minutes,
            seconds,
            millis: Some(ms),
        }
    }

    /// Convert timestamp to [`Duration`].
    pub fn to_duration(&self) -> Duration {
        let total_ms = (self.minutes as u64 * 60 + self.seconds as u64) * 1_000
            + self.millis.unwrap_or(0) as u64;
        Duration::from_millis(total_ms)
    }

    /// Return a new timestamp shifted by `offset_ms` milliseconds, clamped at zero.
    pub fn shifted_ms(&self, offset_ms: i64) -> Self {
        let current = self.to_duration().as_millis() as i128;
        let shifted = (current + offset_ms as i128).max(0) as u64;
        Self::from_duration(Duration::from_millis(shifted))
    }

    fn parse_inner(inner: &str) -> Result<Self, String> {
        let (min_str, sec_part) = inner
            .split_once(':')
            .ok_or_else(|| format!("expected 'mm:ss' in '{inner}'"))?;

        if min_str.is_empty() || !min_str.bytes().all(|b| b.is_ascii_digit()) {
            return Err(format!("invalid minutes in '{inner}'"));
        }
        let minutes: u32 = min_str
            .parse()
            .map_err(|_| format!("minutes overflow in '{inner}'"))?;

        let (sec_str, millis) = match sec_part.split_once('.') {
            Some((s, ms_str)) => {
                if ms_str.is_empty()
                    || ms_str.len() > 3
                    || !ms_str.bytes().all(|b| b.is_ascii_digit())
                {
                    return Err(format!("invalid fractional seconds in '{inner}'"));
                }
                let raw: u16 = ms_str
                    .parse()
                    .map_err(|_| format!("invalid milliseconds in '{inner}'"))?;
                let normalized = match ms_str.len() {
                    1 => raw * 100,
                    2 => raw * 10,
                    3 => raw,
                    _ => unreachable!(),
                };
                (s, Some(normalized))
            }
            None => (sec_part, None),
        };

        if sec_str.is_empty() || !sec_str.bytes().all(|b| b.is_ascii_digit()) {
            return Err(format!("invalid seconds in '{inner}'"));
        }
        let seconds: u8 = sec_str
            .parse()
            .map_err(|_| format!("seconds overflow in '{inner}'"))?;
        if seconds >= 60 {
            return Err(format!("seconds must be < 60 in '{inner}'"));
        }

        Ok(Self {
            minutes,
            seconds,
            millis,
        })
    }

    fn parse_many(input: &str, ln: usize) -> Result<(Vec<Self>, &str), ParseError> {
        let mut remaining = input.trim_start();
        let mut timestamps = Vec::new();

        while remaining.starts_with('[') {
            let close = remaining.find(']').ok_or_else(|| {
                ParseError::new(ln, ParseErrorKind::InvalidTimestamp(remaining.to_string()))
            })?;
            let inner = &remaining[1..close];
            let ts = Self::parse_inner(inner)
                .map_err(|e| ParseError::new(ln, ParseErrorKind::InvalidTimestamp(e)))?;
            timestamps.push(ts);
            remaining = remaining[close + 1..].trim_start();
        }

        Ok((timestamps, remaining))
    }
}

impl fmt::Display for RawTimestamp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.millis {
            Some(ms) => write!(f, "{:02}:{:02}.{:03}", self.minutes, self.seconds, ms),
            None => write!(f, "{:02}:{:02}", self.minutes, self.seconds),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_centiseconds_and_milliseconds_accurately() {
        let lrc = AdvancedLrc::parse("[01:02.5]\n[01:02.56]\n[01:02.567]\n[01:02]").unwrap();
        assert_eq!(lrc.lines.len(), 4);
        assert_eq!(
            lrc.lines[0].time.to_duration(),
            Duration::from_millis(62_500)
        );
        assert_eq!(
            lrc.lines[1].time.to_duration(),
            Duration::from_millis(62_560)
        );
        assert_eq!(
            lrc.lines[2].time.to_duration(),
            Duration::from_millis(62_567)
        );
        assert_eq!(
            lrc.lines[3].time.to_duration(),
            Duration::from_millis(62_000)
        );
    }

    #[test]
    fn rejects_invalid_timestamps_without_panicking() {
        let err = AdvancedLrc::parse("[00:60.00] bad seconds").unwrap_err();
        assert_eq!(err.line, 1);
        assert!(matches!(err.kind, ParseErrorKind::InvalidTimestamp(_)));

        let err = AdvancedLrc::parse("[00:10.] empty frac").unwrap_err();
        assert!(matches!(err.kind, ParseErrorKind::InvalidTimestamp(_)));

        let err = AdvancedLrc::parse("[00:10.1234] too many digits").unwrap_err();
        assert!(matches!(err.kind, ParseErrorKind::InvalidTimestamp(_)));
    }

    #[test]
    fn rejects_malformed_tags_and_missing_timestamps() {
        let err = AdvancedLrc::parse("[Chorus]").unwrap_err();
        assert_eq!(err.line, 1);
        assert!(matches!(err.kind, ParseErrorKind::InvalidTag(_)));

        let err = AdvancedLrc::parse("[:empty_key]").unwrap_err();
        assert!(matches!(err.kind, ParseErrorKind::InvalidTag(_)));

        let err = AdvancedLrc::parse("{@}").unwrap_err();
        assert!(matches!(err.kind, ParseErrorKind::InvalidTag(_)));

        let err = AdvancedLrc::parse("plain untimed line").unwrap_err();
        assert_eq!(err.kind, ParseErrorKind::MissingTimestamp);

        let err = AdvancedLrc::parse("[00:01.00] {#vocal:unclosed").unwrap_err();
        assert!(matches!(err.kind, ParseErrorKind::InvalidVocal(_)));
    }

    #[test]
    fn parses_chained_timestamps_with_spaces() {
        let lrc = AdvancedLrc::parse("[00:10.00] [00:20.50] Chorus line").unwrap();
        assert_eq!(lrc.lines.len(), 2);
        assert_eq!(
            lrc.lines[0].time.to_duration(),
            Duration::from_millis(10_000)
        );
        assert_eq!(
            lrc.lines[1].time.to_duration(),
            Duration::from_millis(20_500)
        );
        assert_eq!(lrc.lines[0].text, "Chorus line");
        assert_eq!(lrc.lines[1].text, "Chorus line");
    }

    #[test]
    fn preserves_non_timestamp_angle_brackets_in_lyrics() {
        let lrc = AdvancedLrc::parse("[00:05.00] I <3 rust and <00:06.00>A2").unwrap();
        assert_eq!(lrc.lines[0].text, "I <3 rust and A2");
        assert_eq!(lrc.lines[0].syllables.len(), 2);
        assert_eq!(lrc.lines[0].syllables[0].text, "I <3 rust and ");
        assert_eq!(
            lrc.lines[0].syllables[0].start.to_duration(),
            Duration::from_millis(5_000)
        );
        assert_eq!(lrc.lines[0].syllables[1].text, "A2");
        assert_eq!(
            lrc.lines[0].syllables[1].start.to_duration(),
            Duration::from_millis(6_000)
        );
    }

    #[test]
    fn parses_vocals_and_collapses_whitespace() {
        let lrc = AdvancedLrc::parse(
            "[00:52.71] {#vocal:No <00:53.00>one} nobody gives {#vocal:yeah} a fuck",
        )
        .unwrap();
        let line = &lrc.lines[0];
        assert_eq!(line.text, "nobody gives a fuck");
        assert_eq!(line.vocals.len(), 2);
        assert_eq!(line.vocals[0].text, "No one");
        assert_eq!(line.vocals[0].syllables.len(), 2);
        assert_eq!(
            line.vocals[0].syllables[1].start.to_duration(),
            Duration::from_millis(53_000)
        );
        assert_eq!(line.vocals[1].text, "yeah");
    }

    #[test]
    fn handles_markers_comments_and_instrumental() {
        let input = "\
# comment
[ti:Test Song]
{@singer:Alice}
[00:10.00] Hello
[00:20.00] #INSTRUMENTAL
";
        let lrc = AdvancedLrc::parse(input).unwrap();
        assert_eq!(
            lrc.metadata.get("ti").map(String::as_str),
            Some("Test Song")
        );
        assert_eq!(lrc.lines.len(), 2);
        assert_eq!(
            lrc.lines[0].marker,
            Marker::Named("singer".to_string(), "Alice".to_string())
        );
        assert!(!lrc.lines[0].is_instrumental);
        assert!(lrc.lines[1].is_instrumental);
    }

    #[test]
    fn sorts_lines_and_applies_offset() {
        let input = "\
[offset:+500]
[00:10.00] Second
[00:00.20] Clamped
[00:05.00] First
";
        let mut lrc = AdvancedLrc::parse(input).unwrap();
        lrc.sort_lines();
        assert_eq!(lrc.lines[0].text, "Clamped");
        assert_eq!(lrc.lines[1].text, "First");
        assert_eq!(lrc.lines[2].text, "Second");

        lrc.apply_offset().unwrap();
        assert!(!lrc.metadata.contains_key("offset"));
        assert_eq!(lrc.lines[0].time.to_duration(), Duration::from_millis(0));
        assert_eq!(
            lrc.lines[1].time.to_duration(),
            Duration::from_millis(4_500)
        );
        assert_eq!(
            lrc.lines[2].time.to_duration(),
            Duration::from_millis(9_500)
        );
    }

    #[test]
    fn round_trips_to_lrc() {
        let sample = include_str!("../examples/sample.lrc");
        let parsed = AdvancedLrc::parse(sample).unwrap();
        let serialized = parsed.to_lrc();
        let reparsed = AdvancedLrc::parse(&serialized).unwrap();
        assert_eq!(parsed.metadata, reparsed.metadata);
        assert_eq!(parsed.lines.len(), reparsed.lines.len());
        for (a, b) in parsed.lines.iter().zip(reparsed.lines.iter()) {
            assert_eq!(a.time, b.time);
            assert_eq!(a.text, b.text);
            assert_eq!(a.marker, b.marker);
            assert_eq!(a.vocals, b.vocals);
            assert_eq!(a.syllables, b.syllables);
            assert_eq!(a.is_instrumental, b.is_instrumental);
        }
    }

    #[test]
    fn parses_and_round_trips_translations_and_transliterations() {
        let input =
            "[00:10.00] こんにちは {#tl:ja-Latn:konnichiwa} {#tr:en:hello} {#tr:Note: greeting}\n";
        let parsed = AdvancedLrc::parse(input).unwrap();
        let line = &parsed.lines[0];
        assert_eq!(line.text, "こんにちは");
        assert_eq!(
            line.transliterations,
            vec![LyricText {
                lang: Some("ja-Latn".to_string()),
                text: "konnichiwa".to_string(),
            }]
        );
        assert_eq!(
            line.translations,
            vec![
                LyricText {
                    lang: Some("en".to_string()),
                    text: "hello".to_string(),
                },
                LyricText {
                    lang: None,
                    text: "Note: greeting".to_string(),
                },
            ]
        );

        let reparsed = AdvancedLrc::parse(&parsed.to_lrc()).unwrap();
        assert_eq!(reparsed.lines[0].translations, line.translations);
        assert_eq!(reparsed.lines[0].transliterations, line.transliterations);
    }
}
