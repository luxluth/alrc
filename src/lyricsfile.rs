//! Lyricsfile 1.0 (`.lyricsfile.yaml`) parser, validator, and serializer.
//!
//! Implements the Lyricsfile 1.0 Draft Specification:
//! - Strict single-document YAML subset (mappings, sequences, strings, integers, booleans, null)
//! - Rejects duplicate keys, custom tags, and unsupported YAML constructs
//! - Validates `version == "1.0"`, non-negative timings, `end_ms >= start_ms`, and `instrumental` rules

use crate::{AdvancedLrc, Line, Marker, Metadata, RawTimestamp, Syllable};
#[cfg(feature = "serde")]
use serde::{Deserialize, Serialize};
use std::collections::HashSet;
use std::fmt;
use std::time::Duration;
use yaml_rust2::parser::{Event, MarkedEventReceiver, Parser};
use yaml_rust2::scanner::{Marker as YamlMarker, TScalarStyle};

const MAX_DEPTH: usize = 32;

/// Error returned when parsing or validating a Lyricsfile 1.0 document fails.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricsFileError {
    /// Human-readable error message.
    pub message: String,
}

impl LyricsFileError {
    fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
        }
    }
}

impl fmt::Display for LyricsFileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for LyricsFileError {}

/// Metadata section of a Lyricsfile 1.0 document.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricsMetadata {
    /// Track title (required).
    pub title: String,
    /// Primary artist name (required).
    pub artist: String,
    /// Album name.
    pub album: Option<String>,
    /// Track duration in milliseconds.
    pub duration_ms: Option<u64>,
    /// Global timing offset in milliseconds.
    pub offset_ms: Option<i64>,
    /// Primary lyrics language (ISO 639-1 code).
    pub language: Option<String>,
    /// Whether the track has no vocal lyrics (defaults to `false`).
    pub instrumental: bool,
}

/// A word- or segment-level synchronized item in a Lyricsfile line.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricsWord {
    /// Text of the word or segment, including relevant whitespace.
    pub text: String,
    /// Start time in milliseconds.
    pub start_ms: u64,
    /// Optional end time in milliseconds (`>= start_ms`).
    pub end_ms: Option<u64>,
}

/// A synchronized lyric line in a Lyricsfile 1.0 document.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricsLine {
    /// Complete text of the line.
    pub text: String,
    /// Start time in milliseconds.
    pub start_ms: u64,
    /// Optional end time in milliseconds (`>= start_ms`).
    pub end_ms: Option<u64>,
    /// Optional word- or segment-level synchronization.
    pub words: Vec<LyricsWord>,
}

/// Parsed Lyricsfile 1.0 document.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricsFile {
    /// Format version (must be `"1.0"`).
    pub version: String,
    /// Track and lyrics metadata.
    pub metadata: LyricsMetadata,
    /// Synchronized lyric lines.
    pub lines: Vec<LyricsLine>,
    /// Unsynchronized lyrics with preserved line breaks.
    pub plain: Option<String>,
}

#[derive(Debug, Clone)]
enum YamlNode {
    Null,
    Bool(bool),
    Int(i64),
    Str(String),
    Seq(Vec<YamlNode>),
    Map(Vec<(String, YamlNode)>),
}

enum Frame {
    Seq(Vec<YamlNode>),
    Map {
        entries: Vec<(String, YamlNode)>,
        seen: HashSet<String>,
        pending_key: Option<String>,
    },
}

struct StrictYamlBuilder {
    stack: Vec<Frame>,
    root: Option<YamlNode>,
    doc_count: usize,
    in_doc: bool,
    error: Option<String>,
}

impl StrictYamlBuilder {
    fn new() -> Self {
        Self {
            stack: Vec::new(),
            root: None,
            doc_count: 0,
            in_doc: false,
            error: None,
        }
    }

    fn fail(&mut self, msg: impl Into<String>) {
        if self.error.is_none() {
            self.error = Some(msg.into());
        }
    }

    fn push_value(&mut self, val: YamlNode) {
        if self.error.is_some() {
            return;
        }
        match self.stack.last_mut() {
            Some(Frame::Seq(items)) => items.push(val),
            Some(Frame::Map {
                entries,
                seen,
                pending_key,
            }) => {
                if let Some(key) = pending_key.take() {
                    if !seen.insert(key.clone()) {
                        self.fail(format!("duplicate key '{key}'"));
                        return;
                    }
                    entries.push((key, val));
                } else {
                    match val {
                        YamlNode::Str(s) => *pending_key = Some(s),
                        _ => self.fail("mapping keys must be strings"),
                    }
                }
            }
            None => {
                if self.root.is_some() {
                    self.fail("unexpected extra root value");
                } else {
                    self.root = Some(val);
                }
            }
        }
    }
}

impl MarkedEventReceiver for StrictYamlBuilder {
    fn on_event(&mut self, ev: Event, mark: YamlMarker) {
        if self.error.is_some() {
            return;
        }
        match ev {
            Event::StreamStart | Event::StreamEnd => {}
            Event::DocumentStart => {
                self.doc_count += 1;
                if self.doc_count > 1 {
                    self.fail("multiple YAML documents are not allowed");
                    return;
                }
                self.in_doc = true;
            }
            Event::DocumentEnd => {
                self.in_doc = false;
            }
            Event::Alias(_) => {
                self.fail(format!(
                    "line {}: YAML aliases are not allowed",
                    mark.line()
                ));
            }
            Event::SequenceStart(_aid, tag) => {
                if tag.is_some() {
                    self.fail(format!(
                        "line {}: custom YAML tags are not allowed",
                        mark.line()
                    ));
                    return;
                }
                if self.stack.len() >= MAX_DEPTH {
                    self.fail("YAML nesting depth limit exceeded");
                    return;
                }
                self.stack.push(Frame::Seq(Vec::new()));
            }
            Event::SequenceEnd => {
                if let Some(Frame::Seq(items)) = self.stack.pop() {
                    self.push_value(YamlNode::Seq(items));
                } else {
                    self.fail("unexpected sequence end");
                }
            }
            Event::MappingStart(_aid, tag) => {
                if tag.is_some() {
                    self.fail(format!(
                        "line {}: custom YAML tags are not allowed",
                        mark.line()
                    ));
                    return;
                }
                if self.stack.len() >= MAX_DEPTH {
                    self.fail("YAML nesting depth limit exceeded");
                    return;
                }
                self.stack.push(Frame::Map {
                    entries: Vec::new(),
                    seen: HashSet::new(),
                    pending_key: None,
                });
            }
            Event::MappingEnd => {
                if let Some(Frame::Map {
                    entries,
                    pending_key,
                    ..
                }) = self.stack.pop()
                {
                    if pending_key.is_some() {
                        self.fail("mapping key without value");
                        return;
                    }
                    self.push_value(YamlNode::Map(entries));
                } else {
                    self.fail("unexpected mapping end");
                }
            }
            Event::Scalar(val, style, _aid, tag) => {
                if tag.is_some() {
                    self.fail(format!(
                        "line {}: custom YAML tags are not allowed",
                        mark.line()
                    ));
                    return;
                }
                let node = match style {
                    TScalarStyle::SingleQuoted
                    | TScalarStyle::DoubleQuoted
                    | TScalarStyle::Literal
                    | TScalarStyle::Folded => YamlNode::Str(val),
                    TScalarStyle::Plain => {
                        if val.is_empty()
                            || val == "null"
                            || val == "~"
                            || val == "Null"
                            || val == "NULL"
                        {
                            YamlNode::Null
                        } else if val == "true" || val == "True" || val == "TRUE" {
                            YamlNode::Bool(true)
                        } else if val == "false" || val == "False" || val == "FALSE" {
                            YamlNode::Bool(false)
                        } else if let Ok(i) = val.parse::<i64>() {
                            YamlNode::Int(i)
                        } else if val.parse::<f64>().is_ok() {
                            self.fail(format!(
                                "line {}: floating-point numbers are not allowed ('{val}')",
                                mark.line()
                            ));
                            return;
                        } else {
                            YamlNode::Str(val)
                        }
                    }
                };
                self.push_value(node);
            }
            Event::Nothing => {}
        }
    }
}

fn parse_strict_yaml(input: &str) -> Result<YamlNode, LyricsFileError> {
    let mut parser = Parser::new_from_str(input);
    let mut builder = StrictYamlBuilder::new();
    parser
        .load(&mut builder, false)
        .map_err(|e| LyricsFileError::new(format!("YAML parse error: {e}")))?;

    if let Some(err) = builder.error {
        return Err(LyricsFileError::new(err));
    }

    builder
        .root
        .ok_or_else(|| LyricsFileError::new("empty YAML document"))
}

fn as_map<'a>(node: &'a YamlNode, ctx: &str) -> Result<&'a [(String, YamlNode)], LyricsFileError> {
    match node {
        YamlNode::Map(entries) => Ok(entries),
        _ => Err(LyricsFileError::new(format!("{ctx} must be a mapping"))),
    }
}

fn as_str<'a>(node: &'a YamlNode, ctx: &str) -> Result<&'a str, LyricsFileError> {
    match node {
        YamlNode::Str(s) => Ok(s.as_str()),
        _ => Err(LyricsFileError::new(format!("{ctx} must be a string"))),
    }
}

fn as_u64(node: &YamlNode, ctx: &str) -> Result<u64, LyricsFileError> {
    match node {
        YamlNode::Int(i) if *i >= 0 => Ok(*i as u64),
        YamlNode::Int(_) => Err(LyricsFileError::new(format!("{ctx} must not be negative"))),
        _ => Err(LyricsFileError::new(format!("{ctx} must be an integer"))),
    }
}

fn as_i64(node: &YamlNode, ctx: &str) -> Result<i64, LyricsFileError> {
    match node {
        YamlNode::Int(i) => Ok(*i),
        _ => Err(LyricsFileError::new(format!("{ctx} must be an integer"))),
    }
}

fn as_bool(node: &YamlNode, ctx: &str) -> Result<bool, LyricsFileError> {
    match node {
        YamlNode::Bool(b) => Ok(*b),
        _ => Err(LyricsFileError::new(format!("{ctx} must be a boolean"))),
    }
}

fn as_seq<'a>(node: &'a YamlNode, ctx: &str) -> Result<&'a [YamlNode], LyricsFileError> {
    match node {
        YamlNode::Seq(items) => Ok(items),
        _ => Err(LyricsFileError::new(format!("{ctx} must be a sequence"))),
    }
}

impl LyricsFile {
    /// Parse and validate a Lyricsfile 1.0 YAML document.
    pub fn parse(input: &str) -> Result<Self, LyricsFileError> {
        let root = parse_strict_yaml(input)?;
        let top = as_map(&root, "root")?;

        let mut version: Option<String> = None;
        let mut metadata: Option<LyricsMetadata> = None;
        let mut lines: Vec<LyricsLine> = Vec::new();
        let mut plain: Option<String> = None;

        for (key, val) in top {
            match key.as_str() {
                "version" => {
                    let v = as_str(val, "version")?;
                    if v != "1.0" {
                        return Err(LyricsFileError::new(format!(
                            "unsupported version '{v}'; expected '1.0'"
                        )));
                    }
                    version = Some(v.to_string());
                }
                "metadata" => {
                    metadata = Some(parse_metadata(val)?);
                }
                "lines" => {
                    if !matches!(val, YamlNode::Null) {
                        lines = parse_lines(val)?;
                    }
                }
                "plain" => {
                    if !matches!(val, YamlNode::Null) {
                        plain = Some(as_str(val, "plain")?.to_string());
                    }
                }
                other => {
                    return Err(LyricsFileError::new(format!(
                        "unknown top-level field '{other}'"
                    )));
                }
            }
        }

        let version = version.ok_or_else(|| LyricsFileError::new("missing required 'version'"))?;
        let metadata =
            metadata.ok_or_else(|| LyricsFileError::new("missing required 'metadata'"))?;

        if metadata.instrumental {
            let has_lines = !lines.is_empty();
            let has_plain = plain.as_ref().map(|p| !p.is_empty()).unwrap_or(false);
            if has_lines || has_plain {
                return Err(LyricsFileError::new(
                    "instrumental tracks must omit or leave 'lines' and 'plain' empty",
                ));
            }
        }

        Ok(Self {
            version,
            metadata,
            lines,
            plain,
        })
    }

    /// Serialize this document to Lyricsfile 1.0 YAML.
    pub fn to_yaml(&self) -> String {
        let mut out = String::new();
        out.push_str(&format!("version: {}\n\n", yaml_quote(&self.version)));
        out.push_str("metadata:\n");
        out.push_str(&format!("  title: {}\n", yaml_quote(&self.metadata.title)));
        out.push_str(&format!(
            "  artist: {}\n",
            yaml_quote(&self.metadata.artist)
        ));
        if let Some(ref album) = self.metadata.album {
            out.push_str(&format!("  album: {}\n", yaml_quote(album)));
        }
        if let Some(dur) = self.metadata.duration_ms {
            out.push_str(&format!("  duration_ms: {dur}\n"));
        }
        if let Some(offset) = self.metadata.offset_ms {
            out.push_str(&format!("  offset_ms: {offset}\n"));
        }
        if let Some(ref lang) = self.metadata.language {
            out.push_str(&format!("  language: {}\n", yaml_quote(lang)));
        }
        out.push_str(&format!("  instrumental: {}\n", self.metadata.instrumental));

        if !self.lines.is_empty() {
            out.push_str("\nlines:\n");
            for line in &self.lines {
                out.push_str(&format!("  - text: {}\n", yaml_quote(&line.text)));
                out.push_str(&format!("    start_ms: {}\n", line.start_ms));
                if let Some(end_ms) = line.end_ms {
                    out.push_str(&format!("    end_ms: {end_ms}\n"));
                }
                if !line.words.is_empty() {
                    out.push_str("    words:\n");
                    for word in &line.words {
                        out.push_str(&format!("      - text: {}\n", yaml_quote(&word.text)));
                        out.push_str(&format!("        start_ms: {}\n", word.start_ms));
                        if let Some(end_ms) = word.end_ms {
                            out.push_str(&format!("        end_ms: {end_ms}\n"));
                        }
                    }
                }
            }
        }

        if let Some(ref plain) = self.plain {
            if plain.contains('\n') {
                out.push_str("\nplain: |\n");
                for l in plain.lines() {
                    out.push_str("  ");
                    out.push_str(l);
                    out.push('\n');
                }
            } else {
                out.push_str(&format!("\nplain: {}\n", yaml_quote(plain)));
            }
        }

        out
    }

    /// Convert this Lyricsfile document into an [`AdvancedLrc`].
    pub fn to_alrc(&self) -> AdvancedLrc {
        let mut metadata = Metadata::new();
        metadata.insert("ti".to_string(), self.metadata.title.clone());
        metadata.insert("ar".to_string(), self.metadata.artist.clone());
        if let Some(ref album) = self.metadata.album {
            metadata.insert("al".to_string(), album.clone());
        }
        if let Some(dur) = self.metadata.duration_ms {
            let ts = RawTimestamp::from_duration(Duration::from_millis(dur));
            metadata.insert(
                "length".to_string(),
                format!("{:02}:{:02}", ts.minutes, ts.seconds),
            );
        }
        if let Some(offset) = self.metadata.offset_ms {
            metadata.insert("offset".to_string(), offset.to_string());
        }
        if let Some(ref lang) = self.metadata.language {
            metadata.insert("lang".to_string(), lang.clone());
        }

        let lines = self
            .lines
            .iter()
            .enumerate()
            .map(|(idx, line)| {
                let time = RawTimestamp::from_duration(Duration::from_millis(line.start_ms));
                let syllables = if line.words.is_empty() {
                    vec![Syllable {
                        text: line.text.clone(),
                        start: time,
                    }]
                } else {
                    line.words
                        .iter()
                        .map(|w| Syllable {
                            text: w.text.clone(),
                            start: RawTimestamp::from_duration(Duration::from_millis(w.start_ms)),
                        })
                        .collect()
                };

                Line {
                    marker: Marker::Empty,
                    syllables,
                    text: line.text.clone(),
                    time,
                    vocals: Vec::new(),
                    translations: Vec::new(),
                    transliterations: Vec::new(),
                    ln: idx + 1,
                    is_instrumental: false,
                }
            })
            .collect();

        AdvancedLrc { metadata, lines }
    }
}

impl fmt::Display for LyricsFile {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.to_yaml())
    }
}

impl From<&LyricsFile> for AdvancedLrc {
    fn from(lf: &LyricsFile) -> Self {
        lf.to_alrc()
    }
}

impl AdvancedLrc {
    /// Convert this [`AdvancedLrc`] document into a [`LyricsFile`].
    pub fn to_lyricsfile(&self) -> LyricsFile {
        let title = self
            .metadata
            .get("ti")
            .cloned()
            .unwrap_or_else(|| "Unknown".to_string());
        let artist = self
            .metadata
            .get("ar")
            .cloned()
            .unwrap_or_else(|| "Unknown".to_string());
        let album = self.metadata.get("al").cloned();
        let language = self.metadata.get("lang").cloned();
        let offset_ms = self
            .metadata
            .get("offset")
            .and_then(|s| s.trim().parse::<i64>().ok());

        let instrumental = !self.lines.is_empty() && self.lines.iter().all(|l| l.is_instrumental);

        let lines = if instrumental {
            Vec::new()
        } else {
            self.lines
                .iter()
                .map(|line| {
                    let start_ms = line.time.to_duration().as_millis() as u64;
                    let words = line
                        .syllables
                        .iter()
                        .map(|s| LyricsWord {
                            text: s.text.clone(),
                            start_ms: s.start.to_duration().as_millis() as u64,
                            end_ms: None,
                        })
                        .collect();
                    LyricsLine {
                        text: line.text.clone(),
                        start_ms,
                        end_ms: None,
                        words,
                    }
                })
                .collect()
        };

        let plain = if instrumental || self.lines.is_empty() {
            None
        } else {
            Some(
                self.lines
                    .iter()
                    .map(|l| l.text.as_str())
                    .collect::<Vec<_>>()
                    .join("\n"),
            )
        };

        LyricsFile {
            version: "1.0".to_string(),
            metadata: LyricsMetadata {
                title,
                artist,
                album,
                duration_ms: None,
                offset_ms,
                language,
                instrumental,
            },
            lines,
            plain,
        }
    }
}

fn parse_metadata(node: &YamlNode) -> Result<LyricsMetadata, LyricsFileError> {
    let entries = as_map(node, "metadata")?;
    let mut title: Option<String> = None;
    let mut artist: Option<String> = None;
    let mut album: Option<String> = None;
    let mut duration_ms: Option<u64> = None;
    let mut offset_ms: Option<i64> = None;
    let mut language: Option<String> = None;
    let mut instrumental = false;

    for (key, val) in entries {
        match key.as_str() {
            "title" => title = Some(as_str(val, "metadata.title")?.to_string()),
            "artist" => artist = Some(as_str(val, "metadata.artist")?.to_string()),
            "album" => {
                if !matches!(val, YamlNode::Null) {
                    album = Some(as_str(val, "metadata.album")?.to_string());
                }
            }
            "duration_ms" => {
                if !matches!(val, YamlNode::Null) {
                    duration_ms = Some(as_u64(val, "metadata.duration_ms")?);
                }
            }
            "offset_ms" => {
                if !matches!(val, YamlNode::Null) {
                    offset_ms = Some(as_i64(val, "metadata.offset_ms")?);
                }
            }
            "language" => {
                if !matches!(val, YamlNode::Null) {
                    language = Some(as_str(val, "metadata.language")?.to_string());
                }
            }
            "instrumental" => {
                if !matches!(val, YamlNode::Null) {
                    instrumental = as_bool(val, "metadata.instrumental")?;
                }
            }
            other => {
                return Err(LyricsFileError::new(format!(
                    "unknown metadata field '{other}'"
                )));
            }
        }
    }

    Ok(LyricsMetadata {
        title: title.ok_or_else(|| LyricsFileError::new("missing required 'metadata.title'"))?,
        artist: artist.ok_or_else(|| LyricsFileError::new("missing required 'metadata.artist'"))?,
        album,
        duration_ms,
        offset_ms,
        language,
        instrumental,
    })
}

fn parse_lines(node: &YamlNode) -> Result<Vec<LyricsLine>, LyricsFileError> {
    let items = as_seq(node, "lines")?;
    let mut lines = Vec::with_capacity(items.len());

    for (idx, item) in items.iter().enumerate() {
        let ctx = format!("lines[{idx}]");
        let entries = as_map(item, &ctx)?;
        let mut text: Option<String> = None;
        let mut start_ms: Option<u64> = None;
        let mut end_ms: Option<u64> = None;
        let mut words: Vec<LyricsWord> = Vec::new();

        for (key, val) in entries {
            match key.as_str() {
                "text" => text = Some(as_str(val, &format!("{ctx}.text"))?.to_string()),
                "start_ms" => start_ms = Some(as_u64(val, &format!("{ctx}.start_ms"))?),
                "end_ms" => {
                    if !matches!(val, YamlNode::Null) {
                        end_ms = Some(as_u64(val, &format!("{ctx}.end_ms"))?);
                    }
                }
                "words" => {
                    if !matches!(val, YamlNode::Null) {
                        words = parse_words(val, &ctx)?;
                    }
                }
                other => {
                    return Err(LyricsFileError::new(format!(
                        "unknown field '{other}' in {ctx}"
                    )));
                }
            }
        }

        let text = text.ok_or_else(|| LyricsFileError::new(format!("missing '{ctx}.text'")))?;
        let start_ms =
            start_ms.ok_or_else(|| LyricsFileError::new(format!("missing '{ctx}.start_ms'")))?;

        if let Some(end) = end_ms.filter(|&end| end < start_ms) {
            return Err(LyricsFileError::new(format!(
                "{ctx}.end_ms ({end}) must be >= start_ms ({start_ms})"
            )));
        }

        lines.push(LyricsLine {
            text,
            start_ms,
            end_ms,
            words,
        });
    }

    Ok(lines)
}

fn parse_words(node: &YamlNode, parent_ctx: &str) -> Result<Vec<LyricsWord>, LyricsFileError> {
    let items = as_seq(node, &format!("{parent_ctx}.words"))?;
    let mut words = Vec::with_capacity(items.len());

    for (idx, item) in items.iter().enumerate() {
        let ctx = format!("{parent_ctx}.words[{idx}]");
        let entries = as_map(item, &ctx)?;
        let mut text: Option<String> = None;
        let mut start_ms: Option<u64> = None;
        let mut end_ms: Option<u64> = None;

        for (key, val) in entries {
            match key.as_str() {
                "text" => text = Some(as_str(val, &format!("{ctx}.text"))?.to_string()),
                "start_ms" => start_ms = Some(as_u64(val, &format!("{ctx}.start_ms"))?),
                "end_ms" => {
                    if !matches!(val, YamlNode::Null) {
                        end_ms = Some(as_u64(val, &format!("{ctx}.end_ms"))?);
                    }
                }
                other => {
                    return Err(LyricsFileError::new(format!(
                        "unknown field '{other}' in {ctx}"
                    )));
                }
            }
        }

        let text = text.ok_or_else(|| LyricsFileError::new(format!("missing '{ctx}.text'")))?;
        let start_ms =
            start_ms.ok_or_else(|| LyricsFileError::new(format!("missing '{ctx}.start_ms'")))?;

        if let Some(end) = end_ms.filter(|&end| end < start_ms) {
            return Err(LyricsFileError::new(format!(
                "{ctx}.end_ms ({end}) must be >= start_ms ({start_ms})"
            )));
        }

        words.push(LyricsWord {
            text,
            start_ms,
            end_ms,
        });
    }

    Ok(words)
}

fn yaml_quote(s: &str) -> String {
    let escaped = s.replace('\'', "''");
    format!("'{escaped}'")
}

#[cfg(test)]
mod tests {
    use super::*;

    const SPEC_EXAMPLE: &str = r#"version: '1.0'

metadata:
  title: 'Example Song'
  artist: 'Example Artist'
  language: 'en'
  instrumental: false

lines:
  - text: 'Hello world'
    start_ms: 1200
    end_ms: 2800
    words:
      - text: 'Hello '
        start_ms: 1200
        end_ms: 1900
      - text: 'world'
        start_ms: 1900
        end_ms: 2800

plain: |
  Hello world
"#;

    #[test]
    fn parses_spec_example_and_round_trips() {
        let lf = LyricsFile::parse(SPEC_EXAMPLE).unwrap();
        assert_eq!(lf.version, "1.0");
        assert_eq!(lf.metadata.title, "Example Song");
        assert_eq!(lf.metadata.artist, "Example Artist");
        assert_eq!(lf.lines.len(), 1);
        assert_eq!(lf.lines[0].words.len(), 2);
        assert_eq!(lf.plain.as_deref(), Some("Hello world\n"));

        let yaml = lf.to_yaml();
        let reparsed = LyricsFile::parse(&yaml).unwrap();
        assert_eq!(lf, reparsed);
    }

    #[test]
    fn rejects_duplicate_keys_and_unsupported_versions() {
        let dup = "version: '1.0'\nmetadata:\n  title: 'A'\n  title: 'B'\n  artist: 'C'\n";
        assert!(LyricsFile::parse(dup).is_err());

        let bad_ver = "version: '2.0'\nmetadata:\n  title: 'A'\n  artist: 'C'\n";
        assert!(LyricsFile::parse(bad_ver).is_err());

        let float_ver = "version: 1.0\nmetadata:\n  title: 'A'\n  artist: 'C'\n";
        assert!(LyricsFile::parse(float_ver).is_err());
    }

    #[test]
    fn validates_timings_and_instrumental_rules() {
        let neg_start = "version: '1.0'\nmetadata:\n  title: 'A'\n  artist: 'B'\nlines:\n  - text: 'x'\n    start_ms: -1\n";
        assert!(LyricsFile::parse(neg_start).is_err());

        let end_before_start = "version: '1.0'\nmetadata:\n  title: 'A'\n  artist: 'B'\nlines:\n  - text: 'x'\n    start_ms: 500\n    end_ms: 400\n";
        assert!(LyricsFile::parse(end_before_start).is_err());

        let inst_with_lines = "version: '1.0'\nmetadata:\n  title: 'A'\n  artist: 'B'\n  instrumental: true\nlines:\n  - text: 'x'\n    start_ms: 100\n";
        assert!(LyricsFile::parse(inst_with_lines).is_err());

        let valid_inst =
            "version: '1.0'\nmetadata:\n  title: 'A'\n  artist: 'B'\n  instrumental: true\n";
        assert!(LyricsFile::parse(valid_inst).unwrap().metadata.instrumental);
    }

    #[test]
    fn converts_between_lyricsfile_and_alrc() {
        let lf = LyricsFile::parse(SPEC_EXAMPLE).unwrap();
        let alrc = lf.to_alrc();
        assert_eq!(
            alrc.metadata.get("ti").map(String::as_str),
            Some("Example Song")
        );
        assert_eq!(alrc.lines.len(), 1);
        assert_eq!(alrc.lines[0].syllables.len(), 2);

        let back = alrc.to_lyricsfile();
        assert_eq!(back.metadata.title, "Example Song");
        assert_eq!(back.lines[0].start_ms, 1200);
        assert_eq!(back.lines[0].words.len(), 2);
    }
}
