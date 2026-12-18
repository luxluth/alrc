//! TTML (Timed Text Markup Language) lyrics parser and serializer.
//!
//! Supports Apple Music / BetterLyrics / lrc.red TTML lyric files, including:
//! - `<head><metadata>` (`ttm:title`, `composer:meta`, `ttm:agent`, `songwriters`)
//! - `<body dur="...">` and `<div begin="..." end="..." lrc:songPart="...">`
//! - `<p begin="..." end="..." ttm:agent="...">` lines
//! - Word/syllable-level `<span>` elements with inter-span whitespace preservation
//! - Background vocals via `<span ttm:role="x-bg">`

use crate::{AdvancedLrc, Line, LyricText, Marker, Metadata, RawTimestamp, Syllable, Vocal};
use quick_xml::events::{BytesDecl, BytesEnd, BytesStart, BytesText, Event};
use quick_xml::{Reader, Writer};
#[cfg(feature = "serde")]
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::fmt;
use std::io::Cursor;
use std::time::Duration;

/// Error returned when parsing a TTML document fails.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlError {
    /// Human-readable description of the error.
    pub message: String,
}

impl TtmlError {
    fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
        }
    }
}

impl fmt::Display for TtmlError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for TtmlError {}

/// A `<ttm:agent>` entry in TTML metadata.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlAgent {
    /// Agent identifier (`xml:id`), e.g. `"v1"`.
    pub id: String,
    /// Agent type (`type`), e.g. `"person"` or `"other"`.
    pub kind: String,
    /// Optional human-readable name (`<ttm:name>`).
    pub name: Option<String>,
}

/// A translated or transliterated line entry (`<text for="L1">`).
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlTranslatedText {
    /// Main translated or transliterated text (excluding `x-bg` spans).
    pub text: String,
    /// Timed spans if the `<text>` element uses word/syllable timing.
    pub spans: Vec<TtmlSpan>,
    /// Background vocal translations (`<span ttm:role="x-bg">`), if any.
    pub background_vocals: Vec<String>,
}

/// A `<translation>` or `<transliteration>` block in TTML metadata.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TtmlTranslationGroup {
    /// Language/script tag (`xml:lang`), e.g. `"es"` or `"ja-Latn"`.
    pub lang: Option<String>,
    /// Optional `type` attribute (e.g. `"subtitle"`).
    pub kind: Option<String>,
    /// Map from line key (`for="L1"`) to translated/transliterated text.
    pub texts: HashMap<String, TtmlTranslatedText>,
}

/// Metadata extracted from `<head><metadata>`.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TtmlMetadata {
    /// Track title (`<ttm:title>`).
    pub title: Option<String>,
    /// Key-value entries from `<composer:meta key="..." value="..."/>`.
    pub composer_meta: Vec<(String, String)>,
    /// Agents (`<ttm:agent>`).
    pub agents: Vec<TtmlAgent>,
    /// Songwriters (`<sourceMetadata><songwriters><songwriter>`).
    pub songwriters: Vec<String>,
    /// Translation blocks (`<translations><translation>`).
    pub translations: Vec<TtmlTranslationGroup>,
    /// Transliteration blocks (`<transliterations><transliteration>`).
    pub transliterations: Vec<TtmlTranslationGroup>,
}

/// A timed word or syllable `<span>` inside a TTML `<p>` or background vocal.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlSpan {
    /// Span start time.
    pub begin: Duration,
    /// Span end time.
    pub end: Duration,
    /// Text content of this span.
    pub text: String,
    /// Whitespace following this span before the next sibling span.
    pub trailing_space: bool,
}

/// Background vocal (`<span ttm:role="x-bg">`) inside a TTML `<p>`.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlVocal {
    /// Timed spans inside the background vocal.
    pub spans: Vec<TtmlSpan>,
    /// Plain text fallback if no timed spans are present.
    pub text: String,
}

impl TtmlVocal {
    /// Reconstruct the full text of this background vocal.
    pub fn full_text(&self) -> String {
        if self.spans.is_empty() {
            return self.text.clone();
        }
        join_spans(&self.spans)
    }

    /// Start time of the first span, if any.
    pub fn begin(&self) -> Option<Duration> {
        self.spans.first().map(|s| s.begin)
    }

    /// End time of the last span, if any.
    pub fn end(&self) -> Option<Duration> {
        self.spans.last().map(|s| s.end)
    }
}

/// A `<p>` lyric line in TTML.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TtmlLine {
    /// Line start time.
    pub begin: Duration,
    /// Line end time.
    pub end: Duration,
    /// Optional agent ID (`ttm:agent`).
    pub agent: Option<String>,
    /// Optional line key (`itunes:key` or `lrc:key`).
    pub key: Option<String>,
    /// Main timed spans inside this line.
    pub spans: Vec<TtmlSpan>,
    /// Background vocals (`ttm:role="x-bg"`) inside this line.
    pub background_vocals: Vec<TtmlVocal>,
    /// Plain text if the `<p>` has no timed `<span>` children.
    pub text: String,
}

impl TtmlLine {
    /// Reconstruct the main lyric text of this line (excluding background vocals).
    pub fn full_text(&self) -> String {
        if self.spans.is_empty() {
            return self.text.clone();
        }
        join_spans(&self.spans)
    }
}

/// A `<div>` section in TTML `<body>` (e.g. Verse, Chorus).
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TtmlDiv {
    /// Optional section start time.
    pub begin: Option<Duration>,
    /// Optional section end time.
    pub end: Option<Duration>,
    /// Optional song part label (`lrc:songPart`).
    pub song_part: Option<String>,
    /// Optional default agent ID (`ttm:agent`).
    pub agent: Option<String>,
    /// Lyric lines in this section.
    pub lines: Vec<TtmlLine>,
}

/// Parsed TTML lyrics document.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TtmlLyrics {
    /// Document language (`xml:lang`).
    pub language: Option<String>,
    /// Timing mode (`itunes:timing`, `lrc:timing`, or `composer:timing`).
    pub timing: Option<String>,
    /// Track duration (`<body dur="...">`).
    pub duration: Option<Duration>,
    /// Document metadata.
    pub metadata: TtmlMetadata,
    /// Song sections (`<div>`).
    pub divs: Vec<TtmlDiv>,
}

fn join_spans(spans: &[TtmlSpan]) -> String {
    let mut out = String::new();
    for (idx, span) in spans.iter().enumerate() {
        out.push_str(&span.text);
        if span.trailing_space && idx + 1 < spans.len() {
            out.push(' ');
        }
    }
    out
}

/// Parse a TTML timestamp (`ss.fff`, `m:ss.fff`, `h:mm:ss.fff`, or `123ms`/`1.5s`).
pub fn parse_ttml_time(raw: &str) -> Result<Duration, TtmlError> {
    let s = raw.trim();
    if s.is_empty() {
        return Err(TtmlError::new("empty timestamp"));
    }

    if let Some(ms_str) = s.strip_suffix("ms") {
        let ms: f64 = ms_str
            .trim()
            .parse()
            .map_err(|_| TtmlError::new(format!("invalid ms timestamp: {s}")))?;
        if ms < 0.0 {
            return Err(TtmlError::new(format!("negative timestamp: {s}")));
        }
        return Ok(Duration::from_millis(ms.round() as u64));
    }

    if let Some(sec_str) = s.strip_suffix('s') {
        let secs: f64 = sec_str
            .trim()
            .parse()
            .map_err(|_| TtmlError::new(format!("invalid seconds timestamp: {s}")))?;
        if secs < 0.0 {
            return Err(TtmlError::new(format!("negative timestamp: {s}")));
        }
        return Ok(Duration::from_millis((secs * 1_000.0).round() as u64));
    }

    let parts: Vec<&str> = s.split(':').collect();
    let (hours, minutes, sec_part) = match parts.as_slice() {
        [sec] => (0u64, 0u64, *sec),
        [min, sec] => (
            0u64,
            min.parse::<u64>()
                .map_err(|_| TtmlError::new(format!("invalid minutes in '{s}'")))?,
            *sec,
        ),
        [hr, min, sec] => (
            hr.parse::<u64>()
                .map_err(|_| TtmlError::new(format!("invalid hours in '{s}'")))?,
            min.parse::<u64>()
                .map_err(|_| TtmlError::new(format!("invalid minutes in '{s}'")))?,
            *sec,
        ),
        _ => return Err(TtmlError::new(format!("invalid TTML timestamp: {s}"))),
    };

    let (whole_secs, millis) = match sec_part.split_once('.') {
        Some((w, frac)) => {
            let secs: u64 = w
                .parse()
                .map_err(|_| TtmlError::new(format!("invalid seconds in '{s}'")))?;
            if frac.is_empty() || !frac.bytes().all(|b| b.is_ascii_digit()) {
                return Err(TtmlError::new(format!(
                    "invalid fractional seconds in '{s}'"
                )));
            }
            let ms = match frac.len() {
                1 => frac.parse::<u64>().unwrap() * 100,
                2 => frac.parse::<u64>().unwrap() * 10,
                _ => frac[..3]
                    .parse::<u64>()
                    .map_err(|_| TtmlError::new(format!("invalid fraction in '{s}'")))?,
            };
            (secs, ms)
        }
        None => {
            let secs: u64 = sec_part
                .parse()
                .map_err(|_| TtmlError::new(format!("invalid seconds in '{s}'")))?;
            (secs, 0)
        }
    };

    let total_ms = ((hours * 3600 + minutes * 60 + whole_secs) * 1000) + millis;
    Ok(Duration::from_millis(total_ms))
}

/// Format a [`Duration`] as a TTML timestamp (`m:ss.fff` or `ss.fff`).
pub fn format_ttml_time(dur: Duration) -> String {
    let total_ms = dur.as_millis() as u64;
    let hours = total_ms / 3_600_000;
    let minutes = (total_ms % 3_600_000) / 60_000;
    let seconds = (total_ms % 60_000) / 1_000;
    let millis = total_ms % 1_000;

    if hours > 0 {
        format!("{hours}:{minutes:02}:{seconds:02}.{millis:03}")
    } else if minutes > 0 {
        format!("{minutes}:{seconds:02}.{millis:03}")
    } else {
        format!("{seconds}.{millis:03}")
    }
}

fn attr_value(e: &BytesStart<'_>, name: &str) -> Result<Option<String>, TtmlError> {
    for attr in e.attributes() {
        let attr = attr.map_err(|err| TtmlError::new(format!("invalid XML attribute: {err}")))?;
        let key: &str = attr.key.as_ref();
        if key == name {
            let val = attr
                .normalized_value(quick_xml::XmlVersion::Implicit1_0)
                .map_err(|err| TtmlError::new(format!("invalid attribute value: {err}")))?;
            return Ok(Some(val.into_owned()));
        }
    }
    Ok(None)
}

fn attr_any(e: &BytesStart<'_>, names: &[&str]) -> Result<Option<String>, TtmlError> {
    for name in names {
        if let Some(val) = attr_value(e, name)? {
            return Ok(Some(val));
        }
    }
    Ok(None)
}

fn local_name(qname: &str) -> &str {
    match qname.rsplit_once(':') {
        Some((_, local)) => local,
        None => qname,
    }
}

impl TtmlLyrics {
    /// Parse a TTML XML document.
    pub fn parse(input: &str) -> Result<Self, TtmlError> {
        let mut reader = Reader::from_str(input);
        reader.config_mut().trim_text(false);

        let mut doc = TtmlLyrics::default();
        let mut buf = Vec::new();

        // State flags
        let mut in_title = false;
        let mut in_songwriter = false;
        let mut in_agent = false;
        let mut in_agent_name = false;
        let mut current_tr_group: Option<(bool, TtmlTranslationGroup)> = None;
        let mut current_tr_text: Option<(String, String, Vec<TtmlSpan>, Vec<String>)> = None;
        let mut in_tr_bg = false;
        let mut current_tr_bg = String::new();
        let mut current_div: Option<TtmlDiv> = None;
        let mut current_p: Option<TtmlLine> = None;
        let mut in_bg_span = false;
        let mut current_bg_spans: Vec<TtmlSpan> = Vec::new();
        let mut current_bg_text = String::new();
        let mut active_span: Option<(Duration, Duration, String)> = None;

        loop {
            match reader.read_event_into(&mut buf) {
                Ok(Event::Start(e)) => {
                    let qname = e.name();
                    let local = local_name(qname.as_ref());
                    match local {
                        "tt" => {
                            doc.language = attr_value(&e, "xml:lang")?;
                            doc.timing =
                                attr_any(&e, &["itunes:timing", "lrc:timing", "composer:timing"])?;
                        }
                        "title" => in_title = true,
                        "songwriter" => in_songwriter = true,
                        "agent" => {
                            if let Some(id) = attr_value(&e, "xml:id")? {
                                let kind = attr_value(&e, "type")?.unwrap_or_default();
                                doc.metadata.agents.push(TtmlAgent {
                                    id,
                                    kind,
                                    name: None,
                                });
                                in_agent = true;
                            }
                        }
                        "name" if in_agent => in_agent_name = true,
                        "translation" | "transliteration" => {
                            let is_translit = local == "transliteration";
                            let group = TtmlTranslationGroup {
                                lang: attr_value(&e, "xml:lang")?,
                                kind: attr_value(&e, "type")?,
                                texts: HashMap::new(),
                            };
                            current_tr_group = Some((is_translit, group));
                        }
                        "text" if current_tr_group.is_some() => {
                            if let Some(for_key) = attr_value(&e, "for")? {
                                current_tr_text =
                                    Some((for_key, String::new(), Vec::new(), Vec::new()));
                            }
                        }
                        "meta" => {
                            if let (Some(k), Some(v)) =
                                (attr_value(&e, "key")?, attr_value(&e, "value")?)
                            {
                                doc.metadata.composer_meta.push((k, v));
                            }
                        }
                        "body" => {
                            if let Some(dur) = attr_value(&e, "dur")? {
                                doc.duration = Some(parse_ttml_time(&dur)?);
                            }
                        }
                        "div" => {
                            let begin = match attr_value(&e, "begin")? {
                                Some(b) => Some(parse_ttml_time(&b)?),
                                None => None,
                            };
                            let end = match attr_value(&e, "end")? {
                                Some(en) => Some(parse_ttml_time(&en)?),
                                None => None,
                            };
                            current_div = Some(TtmlDiv {
                                begin,
                                end,
                                song_part: attr_value(&e, "lrc:songPart")?,
                                agent: attr_value(&e, "ttm:agent")?,
                                lines: Vec::new(),
                            });
                        }
                        "p" => {
                            let begin = attr_value(&e, "begin")?
                                .ok_or_else(|| TtmlError::new("<p> missing begin attribute"))?;
                            let end = attr_value(&e, "end")?
                                .ok_or_else(|| TtmlError::new("<p> missing end attribute"))?;
                            let div_agent = current_div.as_ref().and_then(|d| d.agent.clone());
                            let agent = attr_value(&e, "ttm:agent")?.or(div_agent);
                            let key = attr_any(&e, &["itunes:key", "lrc:key"])?;
                            current_p = Some(TtmlLine {
                                begin: parse_ttml_time(&begin)?,
                                end: parse_ttml_time(&end)?,
                                agent,
                                key,
                                spans: Vec::new(),
                                background_vocals: Vec::new(),
                                text: String::new(),
                            });
                        }
                        "span" if current_p.is_some() || current_tr_text.is_some() => {
                            let role = attr_value(&e, "ttm:role")?;
                            if current_tr_text.is_some() && role.as_deref() == Some("x-bg") {
                                in_tr_bg = true;
                                current_tr_bg.clear();
                            } else if role.as_deref() == Some("x-bg") {
                                in_bg_span = true;
                                current_bg_spans.clear();
                                current_bg_text.clear();
                            } else if let (Some(b), Some(en)) =
                                (attr_value(&e, "begin")?, attr_value(&e, "end")?)
                            {
                                active_span = Some((
                                    parse_ttml_time(&b)?,
                                    parse_ttml_time(&en)?,
                                    String::new(),
                                ));
                            }
                        }
                        _ => {}
                    }
                }
                Ok(Event::Empty(e)) => {
                    let qname = e.name();
                    let local = local_name(qname.as_ref());
                    match local {
                        "agent" => {
                            if let Some(id) = attr_value(&e, "xml:id")? {
                                let kind = attr_value(&e, "type")?.unwrap_or_default();
                                doc.metadata.agents.push(TtmlAgent {
                                    id,
                                    kind,
                                    name: None,
                                });
                            }
                        }
                        "meta" => {
                            if let (Some(k), Some(v)) =
                                (attr_value(&e, "key")?, attr_value(&e, "value")?)
                            {
                                doc.metadata.composer_meta.push((k, v));
                            }
                        }
                        _ => {}
                    }
                }
                Ok(Event::Text(e)) => {
                    let text: &str = e.as_ref();
                    if in_title {
                        doc.metadata.title = Some(text.to_string());
                    } else if in_songwriter {
                        doc.metadata.songwriters.push(text.to_string());
                    } else if in_agent_name {
                        if let Some(last) = doc.metadata.agents.last_mut() {
                            last.name = Some(text.to_string());
                        }
                    } else if in_tr_bg {
                        current_tr_bg.push_str(text);
                    } else if let Some((_, _, ref mut span_text)) = active_span {
                        span_text.push_str(text);
                    } else if let Some((_, ref mut tr_text, ref mut tr_spans, _)) = current_tr_text
                    {
                        if !text.is_empty() && text.chars().all(|c| c.is_whitespace()) {
                            if let Some(last) = tr_spans.last_mut() {
                                last.trailing_space = true;
                            }
                        } else if !text.is_empty() {
                            tr_text.push_str(text);
                        }
                    } else if in_bg_span {
                        if !text.is_empty() && text.chars().all(|c| c.is_whitespace()) {
                            if let Some(last) = current_bg_spans.last_mut() {
                                last.trailing_space = true;
                            }
                        } else if !text.is_empty() {
                            current_bg_text.push_str(text);
                        }
                    } else if let Some(ref mut p) = current_p {
                        if !text.is_empty() && text.chars().all(|c| c.is_whitespace()) {
                            if let Some(last) = p.spans.last_mut() {
                                last.trailing_space = true;
                            }
                        } else if !text.is_empty() {
                            p.text.push_str(text);
                        }
                    }
                }
                Ok(Event::GeneralRef(e)) => {
                    let unescaped = e
                        .resolve_char_ref()
                        .map_err(|err| TtmlError::new(format!("invalid char ref: {err}")))?;
                    let ch = match unescaped {
                        Some(c) => c.to_string(),
                        None => match e.as_ref() {
                            "amp" => "&".to_string(),
                            "lt" => "<".to_string(),
                            "gt" => ">".to_string(),
                            "quot" => "\"".to_string(),
                            "apos" => "'".to_string(),
                            _ => String::new(),
                        },
                    };
                    if in_tr_bg {
                        current_tr_bg.push_str(&ch);
                    } else if let Some((_, _, ref mut span_text)) = active_span {
                        span_text.push_str(&ch);
                    } else if let Some((_, ref mut tr_text, _, _)) = current_tr_text {
                        tr_text.push_str(&ch);
                    } else if in_bg_span {
                        current_bg_text.push_str(&ch);
                    } else if let Some(ref mut p) = current_p {
                        p.text.push_str(&ch);
                    } else if in_title {
                        let t = doc.metadata.title.get_or_insert_with(String::new);
                        t.push_str(&ch);
                    } else if let Some(last) = in_songwriter
                        .then(|| doc.metadata.songwriters.last_mut())
                        .flatten()
                    {
                        last.push_str(&ch);
                    }
                }
                Ok(Event::End(e)) => {
                    let qname = e.name();
                    let local = local_name(qname.as_ref());
                    match local {
                        "title" => in_title = false,
                        "songwriter" => in_songwriter = false,
                        "name" => in_agent_name = false,
                        "agent" => in_agent = false,
                        "text" => {
                            if let (Some((for_key, text, spans, bg)), Some((_, group))) =
                                (current_tr_text.take(), current_tr_group.as_mut())
                            {
                                let final_text = if spans.is_empty() {
                                    text.trim().to_string()
                                } else {
                                    join_spans(&spans)
                                };
                                group.texts.insert(
                                    for_key,
                                    TtmlTranslatedText {
                                        text: final_text,
                                        spans,
                                        background_vocals: bg,
                                    },
                                );
                            }
                        }
                        "translation" | "transliteration" => {
                            if let Some((is_translit, group)) = current_tr_group.take() {
                                if is_translit {
                                    doc.metadata.transliterations.push(group);
                                } else {
                                    doc.metadata.translations.push(group);
                                }
                            }
                        }
                        "span" => {
                            if in_tr_bg {
                                in_tr_bg = false;
                                if let Some((_, _, _, ref mut bg)) = current_tr_text {
                                    let trimmed = current_tr_bg.trim().to_string();
                                    if !trimmed.is_empty() {
                                        bg.push(trimmed);
                                    }
                                }
                                current_tr_bg.clear();
                            } else if let Some((begin, end, text)) = active_span.take() {
                                let span = TtmlSpan {
                                    begin,
                                    end,
                                    text,
                                    trailing_space: false,
                                };
                                if let Some((_, _, ref mut tr_spans, _)) = current_tr_text {
                                    tr_spans.push(span);
                                } else if in_bg_span {
                                    current_bg_spans.push(span);
                                } else if let Some(ref mut p) = current_p {
                                    p.spans.push(span);
                                }
                            } else if in_bg_span {
                                in_bg_span = false;
                                if let Some(ref mut p) = current_p {
                                    // Any whitespace before x-bg should not be treated as trailing space on the last main span.
                                    if let Some(last) = p.spans.last_mut() {
                                        last.trailing_space = false;
                                    }
                                    p.background_vocals.push(TtmlVocal {
                                        spans: std::mem::take(&mut current_bg_spans),
                                        text: std::mem::take(&mut current_bg_text),
                                    });
                                }
                            }
                        }
                        "p" => {
                            if let Some(p) = current_p.take() {
                                if let Some(ref mut div) = current_div {
                                    div.lines.push(p);
                                } else {
                                    doc.divs.push(TtmlDiv {
                                        lines: vec![p],
                                        ..Default::default()
                                    });
                                }
                            }
                        }
                        "div" => {
                            if let Some(div) = current_div.take() {
                                doc.divs.push(div);
                            }
                        }
                        _ => {}
                    }
                }
                Ok(Event::Eof) => break,
                Err(err) => {
                    return Err(TtmlError::new(format!(
                        "XML parse error at position {}: {err}",
                        reader.error_position()
                    )));
                }
                _ => {}
            }
            buf.clear();
        }

        Ok(doc)
    }

    /// Serialize this TTML document to an XML string.
    pub fn to_ttml(&self) -> Result<String, TtmlError> {
        let mut writer = Writer::new(Cursor::new(Vec::new()));
        writer
            .write_event(Event::Decl(BytesDecl::new("1.0", Some("UTF-8"), None)))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        let mut tt = BytesStart::new("tt");
        tt.push_attribute(("xmlns", "http://www.w3.org/ns/ttml"));
        tt.push_attribute(("xmlns:ttm", "http://www.w3.org/ns/ttml#metadata"));
        tt.push_attribute(("xmlns:ttp", "http://www.w3.org/ns/ttml#parameter"));
        tt.push_attribute(("xmlns:lrc", "http://lrc.red/lyric-ttml-internal"));
        tt.push_attribute(("ttp:timeBase", "media"));
        if let Some(ref lang) = self.language {
            tt.push_attribute(("xml:lang", lang.as_str()));
        }
        if let Some(ref timing) = self.timing {
            tt.push_attribute(("lrc:timing", timing.as_str()));
        }
        writer
            .write_event(Event::Start(tt))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        // <head><metadata>
        writer
            .write_event(Event::Start(BytesStart::new("head")))
            .and_then(|_| writer.write_event(Event::Start(BytesStart::new("metadata"))))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        if let Some(ref title) = self.metadata.title {
            writer
                .write_event(Event::Start(BytesStart::new("ttm:title")))
                .and_then(|_| writer.write_event(Event::Text(BytesText::new(title))))
                .and_then(|_| writer.write_event(Event::End(BytesEnd::new("ttm:title"))))
                .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
        }

        for agent in &self.metadata.agents {
            let mut el = BytesStart::new("ttm:agent");
            el.push_attribute(("xml:id", agent.id.as_str()));
            if !agent.kind.is_empty() {
                el.push_attribute(("type", agent.kind.as_str()));
            }
            writer
                .write_event(Event::Empty(el))
                .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
        }

        writer
            .write_event(Event::End(BytesEnd::new("metadata")))
            .and_then(|_| writer.write_event(Event::End(BytesEnd::new("head"))))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        // <body>
        let mut body = BytesStart::new("body");
        if let Some(dur) = self.duration {
            body.push_attribute(("dur", format_ttml_time(dur).as_str()));
        }
        writer
            .write_event(Event::Start(body))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        for div in &self.divs {
            let mut div_el = BytesStart::new("div");
            if let Some(b) = div.begin {
                div_el.push_attribute(("begin", format_ttml_time(b).as_str()));
            }
            if let Some(e) = div.end {
                div_el.push_attribute(("end", format_ttml_time(e).as_str()));
            }
            if let Some(ref part) = div.song_part {
                div_el.push_attribute(("lrc:songPart", part.as_str()));
            }
            if let Some(ref agent) = div.agent {
                div_el.push_attribute(("ttm:agent", agent.as_str()));
            }
            writer
                .write_event(Event::Start(div_el))
                .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

            for line in &div.lines {
                let mut p_el = BytesStart::new("p");
                p_el.push_attribute(("begin", format_ttml_time(line.begin).as_str()));
                p_el.push_attribute(("end", format_ttml_time(line.end).as_str()));
                if let Some(ref agent) = line.agent {
                    p_el.push_attribute(("ttm:agent", agent.as_str()));
                }
                if let Some(ref key) = line.key {
                    p_el.push_attribute(("lrc:key", key.as_str()));
                }
                writer
                    .write_event(Event::Start(p_el))
                    .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

                if line.spans.is_empty() && !line.text.is_empty() {
                    writer
                        .write_event(Event::Text(BytesText::new(&line.text)))
                        .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
                } else {
                    write_spans(&mut writer, &line.spans)?;
                }

                for vocal in &line.background_vocals {
                    let mut bg = BytesStart::new("span");
                    bg.push_attribute(("ttm:role", "x-bg"));
                    writer
                        .write_event(Event::Start(bg))
                        .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
                    if vocal.spans.is_empty() && !vocal.text.is_empty() {
                        writer
                            .write_event(Event::Text(BytesText::new(&vocal.text)))
                            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
                    } else {
                        write_spans(&mut writer, &vocal.spans)?;
                    }
                    writer
                        .write_event(Event::End(BytesEnd::new("span")))
                        .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
                }

                writer
                    .write_event(Event::End(BytesEnd::new("p")))
                    .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
            }

            writer
                .write_event(Event::End(BytesEnd::new("div")))
                .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
        }

        writer
            .write_event(Event::End(BytesEnd::new("body")))
            .and_then(|_| writer.write_event(Event::End(BytesEnd::new("tt"))))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        let bytes = writer.into_inner().into_inner();
        String::from_utf8(bytes).map_err(|e| TtmlError::new(format!("UTF-8 error: {e}")))
    }

    /// Convert this TTML document into an [`AdvancedLrc`].
    pub fn to_alrc(&self) -> AdvancedLrc {
        let mut metadata = Metadata::new();
        if let Some(ref title) = self.metadata.title {
            metadata.insert("ti".to_string(), title.clone());
        }
        if let Some(ref lang) = self.language {
            metadata.insert("lang".to_string(), lang.clone());
        }
        if let Some(dur) = self.duration {
            let ts = RawTimestamp::from_duration(dur);
            metadata.insert(
                "length".to_string(),
                format!("{:02}:{:02}", ts.minutes, ts.seconds),
            );
        }
        for (k, v) in &self.metadata.composer_meta {
            match k.as_str() {
                "artists" => {
                    metadata.insert("ar".to_string(), v.clone());
                }
                "album" => {
                    metadata.insert("al".to_string(), v.clone());
                }
                _ => {}
            }
        }

        let mut lines = Vec::new();
        let mut ln = 1usize;

        for div in &self.divs {
            for p in &div.lines {
                let time = RawTimestamp::from_duration(p.begin);
                let marker = match p.agent.as_ref().or(div.agent.as_ref()) {
                    Some(agent) => Marker::Named("singer".to_string(), agent.clone()),
                    None => Marker::Empty,
                };

                let syllables = spans_to_syllables(&p.spans, &p.text, time);
                let text = p.full_text();
                let vocals = p
                    .background_vocals
                    .iter()
                    .map(|bv| {
                        let v_time = bv.begin().map(RawTimestamp::from_duration).unwrap_or(time);
                        let v_syllables = spans_to_syllables(&bv.spans, &bv.text, v_time);
                        Vocal {
                            text: bv.full_text(),
                            time: v_time,
                            syllables: v_syllables,
                        }
                    })
                    .collect();

                let translations =
                    collect_annotations(&self.metadata.translations, p.key.as_deref());
                let transliterations =
                    collect_annotations(&self.metadata.transliterations, p.key.as_deref());

                lines.push(Line {
                    marker,
                    syllables,
                    text,
                    time,
                    vocals,
                    translations,
                    transliterations,
                    ln,
                    is_instrumental: false,
                });
                ln += 1;
            }
        }

        AdvancedLrc { metadata, lines }
    }
}

pub(crate) fn collect_annotations(
    groups: &[TtmlTranslationGroup],
    key: Option<&str>,
) -> Vec<LyricText> {
    let key = match key {
        Some(k) => k,
        None => return Vec::new(),
    };
    let mut out = Vec::new();
    for group in groups {
        if let Some(entry) = group.texts.get(key).filter(|e| !e.text.is_empty()) {
            out.push(LyricText {
                lang: group.lang.clone(),
                text: entry.text.clone(),
            });
        }
    }
    out
}

fn write_spans(writer: &mut Writer<Cursor<Vec<u8>>>, spans: &[TtmlSpan]) -> Result<(), TtmlError> {
    for (idx, span) in spans.iter().enumerate() {
        let mut s_el = BytesStart::new("span");
        s_el.push_attribute(("begin", format_ttml_time(span.begin).as_str()));
        s_el.push_attribute(("end", format_ttml_time(span.end).as_str()));
        writer
            .write_event(Event::Start(s_el))
            .and_then(|_| writer.write_event(Event::Text(BytesText::new(&span.text))))
            .and_then(|_| writer.write_event(Event::End(BytesEnd::new("span"))))
            .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;

        if span.trailing_space && idx + 1 < spans.len() {
            writer
                .write_event(Event::Text(BytesText::new(" ")))
                .map_err(|e| TtmlError::new(format!("XML write error: {e}")))?;
        }
    }
    Ok(())
}

fn spans_to_syllables(
    spans: &[TtmlSpan],
    fallback: &str,
    default_time: RawTimestamp,
) -> Vec<Syllable> {
    if spans.is_empty() {
        if fallback.is_empty() {
            return Vec::new();
        }
        return vec![Syllable {
            text: fallback.to_string(),
            start: default_time,
        }];
    }

    spans
        .iter()
        .enumerate()
        .map(|(idx, s)| {
            let mut text = s.text.clone();
            if s.trailing_space && idx + 1 < spans.len() {
                text.push(' ');
            }
            Syllable {
                text,
                start: RawTimestamp::from_duration(s.begin),
            }
        })
        .collect()
}

impl From<&TtmlLyrics> for AdvancedLrc {
    fn from(ttml: &TtmlLyrics) -> Self {
        ttml.to_alrc()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_ttml_time_formats() {
        assert_eq!(
            parse_ttml_time("2.903").unwrap(),
            Duration::from_millis(2_903)
        );
        assert_eq!(
            parse_ttml_time("1:14.582").unwrap(),
            Duration::from_millis(74_582)
        );
        assert_eq!(
            parse_ttml_time("1:02:03.45").unwrap(),
            Duration::from_millis(3_723_450)
        );
        assert_eq!(
            parse_ttml_time("1500ms").unwrap(),
            Duration::from_millis(1_500)
        );
        assert_eq!(
            parse_ttml_time("2.5s").unwrap(),
            Duration::from_millis(2_500)
        );
    }

    #[test]
    fn parses_fatigues_ttml_example() {
        let input = include_str!("../examples/FATIGUES - Yel.ttml");
        let ttml = TtmlLyrics::parse(input).unwrap();
        assert_eq!(ttml.language.as_deref(), Some("en"));
        assert_eq!(ttml.metadata.title.as_deref(), Some("FATIGUES"));
        assert_eq!(ttml.duration, Some(Duration::from_millis(213_578)));
        assert!(!ttml.divs.is_empty());

        let first_line = &ttml.divs[0].lines[0];
        assert_eq!(
            first_line.full_text(),
            "Morning and night, gotta think this through"
        );
        assert_eq!(first_line.agent.as_deref(), Some("v1"));

        let line_with_bg = &ttml.divs[0].lines[3];
        assert_eq!(line_with_bg.background_vocals.len(), 1);
        assert_eq!(
            line_with_bg.background_vocals[0].full_text(),
            "(Gotta think this through)"
        );
    }

    #[test]
    fn parses_king_kunta_and_poetic_justice_ttml_examples() {
        let kunta = TtmlLyrics::parse(include_str!("../examples/Kendrick Lamar - King Kunta.ttml"))
            .unwrap();
        assert_eq!(kunta.metadata.agents.len(), 2);
        assert_eq!(kunta.divs[0].lines[2].full_text(), "I'm mad");
        assert_eq!(
            kunta.divs[0].lines[2].background_vocals[0].full_text(),
            "(He mad)"
        );

        let poetic = TtmlLyrics::parse(include_str!(
            "../examples/Kendrick Lamar - Poetic Justice (feat. Drake).ttml"
        ))
        .unwrap();
        assert_eq!(poetic.metadata.agents.len(), 3);
        assert!(poetic.divs.iter().any(|d| d.agent.as_deref() == Some("v2")));
    }

    #[test]
    fn round_trips_ttml_and_converts_to_alrc() {
        let input = include_str!("../examples/FATIGUES - Yel.ttml");
        let parsed = TtmlLyrics::parse(input).unwrap();
        let xml = parsed.to_ttml().unwrap();
        let reparsed = TtmlLyrics::parse(&xml).unwrap();
        assert_eq!(parsed.divs.len(), reparsed.divs.len());
        assert_eq!(
            parsed.divs[0].lines[0].full_text(),
            reparsed.divs[0].lines[0].full_text()
        );

        let alrc = parsed.to_alrc();
        assert_eq!(
            alrc.metadata.get("ti").map(String::as_str),
            Some("FATIGUES")
        );
        assert_eq!(alrc.metadata.get("ar").map(String::as_str), Some("Yel"));
        assert_eq!(
            alrc.lines[0].text,
            "Morning and night, gotta think this through"
        );
        assert_eq!(alrc.lines[3].vocals.len(), 1);
    }

    #[test]
    fn parses_ttml_translations_and_agent_names_in_sicko_mode() {
        let input = include_str!("../examples/SICKO MODE - Travis Scott.ttml");
        let ttml = TtmlLyrics::parse(input).unwrap();
        assert_eq!(ttml.metadata.title.as_deref(), Some("SICKO MODE"));
        assert_eq!(ttml.metadata.agents.len(), 3);
        assert_eq!(
            ttml.metadata.agents[0].name.as_deref(),
            Some("Travis Scott")
        );
        assert_eq!(ttml.metadata.agents[1].name.as_deref(), Some("Drake"));

        assert_eq!(ttml.metadata.translations.len(), 1);
        let es = &ttml.metadata.translations[0];
        assert_eq!(es.lang.as_deref(), Some("es"));
        assert_eq!(
            es.texts.get("L1").map(|t| t.text.as_str()),
            Some("Astro, sí")
        );
        let l6 = es.texts.get("L6").unwrap();
        assert_eq!(l6.text, "Traté de enseñarles");
        assert_eq!(l6.background_vocals, vec!["(Sí)"]);

        let lyrics = crate::Lyrics::from(ttml);
        assert_eq!(lyrics.lines[0].singer.as_deref(), Some("Drake"));
        assert_eq!(
            lyrics.lines[0].translations,
            vec![LyricText {
                lang: Some("es".to_string()),
                text: "Astro, sí".to_string(),
            }]
        );
    }

    #[test]
    fn parses_ttml_transliterations_in_ugoku_ugoku() {
        let input = include_str!("../examples/transliteration.ttml");
        let ttml = TtmlLyrics::parse(input).unwrap();
        assert_eq!(ttml.language.as_deref(), Some("ja"));
        assert_eq!(ttml.metadata.title.as_deref(), Some("動く、動く"));
        assert_eq!(ttml.metadata.translations.len(), 1);
        assert_eq!(ttml.metadata.transliterations.len(), 1);

        let ja_latn = &ttml.metadata.transliterations[0];
        assert_eq!(ja_latn.lang.as_deref(), Some("ja-Latn"));
        let l1 = ja_latn.texts.get("L1").unwrap();
        assert_eq!(l1.text, "Kyō wa mō hikikaesō kana");
        assert!(!l1.spans.is_empty());

        let lyrics = crate::Lyrics::from(ttml);
        assert_eq!(
            lyrics.lines[0].translations,
            vec![LyricText {
                lang: Some("en".to_string()),
                text: "Maybe we should turn back for today".to_string(),
            }]
        );
        assert_eq!(
            lyrics.lines[0].transliterations,
            vec![LyricText {
                lang: Some("ja-Latn".to_string()),
                text: "Kyō wa mō hikikaesō kana".to_string(),
            }]
        );
    }
}
