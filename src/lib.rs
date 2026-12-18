#![warn(missing_docs)]
#![doc = include_str!("../README.md")]
#![doc(issue_tracker_base_url = "https://github.com/luxluth/alrc/issues/")]

pub mod alrc;
pub mod lyricsfile;
pub mod ttml;

pub use alrc::{
    AdvancedLrc, Line, Marker, Metadata, ParseError, ParseErrorKind, RawTimestamp, Syllable, Vocal,
};

use crate::lyricsfile::{LyricsFile, LyricsFileError, LyricsLine, LyricsMetadata, LyricsWord};
use crate::ttml::{
    TtmlAgent, TtmlDiv, TtmlError, TtmlLine, TtmlLyrics, TtmlMetadata, TtmlSpan, TtmlVocal,
};
#[cfg(feature = "serde")]
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::fmt;
use std::time::Duration;

/// Detected or requested lyrics file format.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LyricsFormat {
    /// Standard LRC or Advanced LRC (`.lrc` / `.alrc`).
    Lrc,
    /// Timed Text Markup Language (`.ttml`).
    Ttml,
    /// Lyricsfile 1.0 YAML (`.lyricsfile.yaml`).
    LyricsFile,
}

/// Unified error returned by [`Lyrics::parse`] and [`Lyrics::parse_as`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LyricsError {
    /// Error from the LRC/ALRC parser.
    Lrc(ParseError),
    /// Error from the TTML parser.
    Ttml(TtmlError),
    /// Error from the Lyricsfile YAML parser.
    LyricsFile(LyricsFileError),
}

impl fmt::Display for LyricsError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LyricsError::Lrc(e) => write!(f, "LRC parse error: {e}"),
            LyricsError::Ttml(e) => write!(f, "TTML parse error: {e}"),
            LyricsError::LyricsFile(e) => write!(f, "Lyricsfile parse error: {e}"),
        }
    }
}

impl std::error::Error for LyricsError {}

impl From<ParseError> for LyricsError {
    fn from(e: ParseError) -> Self {
        Self::Lrc(e)
    }
}

impl From<TtmlError> for LyricsError {
    fn from(e: TtmlError) -> Self {
        Self::Ttml(e)
    }
}

impl From<LyricsFileError> for LyricsError {
    fn from(e: LyricsFileError) -> Self {
        Self::LyricsFile(e)
    }
}

/// Unified metadata across LRC, TTML, and Lyricsfile formats.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LyricsInfo {
    /// Track title.
    pub title: Option<String>,
    /// Primary artist(s).
    pub artist: Option<String>,
    /// Album name.
    pub album: Option<String>,
    /// Primary language (ISO 639-1 or BCP 47).
    pub language: Option<String>,
    /// Track duration.
    pub duration: Option<Duration>,
    /// Global timing offset in milliseconds.
    pub offset_ms: Option<i64>,
    /// Whether the track is purely instrumental.
    pub instrumental: bool,
    /// Songwriters (from TTML).
    pub songwriters: Vec<String>,
    /// Vocalist/agent definitions (`id -> kind`, from TTML).
    pub agents: HashMap<String, String>,
    /// Additional format-specific metadata tags.
    pub extra: HashMap<String, String>,
}

/// A timed word or syllable segment within a [`LyricLine`] or [`LyricVocal`].
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricWord {
    /// Segment text (including relevant whitespace).
    pub text: String,
    /// Segment start time.
    pub start: Duration,
    /// Optional segment end time.
    pub end: Option<Duration>,
}

/// A background vocal attached to a [`LyricLine`].
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricVocal {
    /// Full vocal text.
    pub text: String,
    /// Vocal start time.
    pub start: Duration,
    /// Optional vocal end time.
    pub end: Option<Duration>,
    /// Timed words or syllables within the vocal.
    pub words: Vec<LyricWord>,
}

/// A translated or transliterated text variant with an optional language/script tag.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricText {
    /// Optional BCP 47 / ISO 639 language or script tag (e.g. `"fr"`, `"ja-Latn"`).
    pub lang: Option<String>,
    /// The translated or transliterated text.
    pub text: String,
}

/// A unified synchronized lyric line.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LyricLine {
    /// Line start time.
    pub start: Duration,
    /// Optional line end time (present in TTML and Lyricsfile).
    pub end: Option<Duration>,
    /// Complete plain text of the line.
    pub text: String,
    /// Word- or syllable-level timed segments.
    pub words: Vec<LyricWord>,
    /// Background vocals on this line.
    pub vocals: Vec<LyricVocal>,
    /// Translations of this line.
    pub translations: Vec<LyricText>,
    /// Transliterations / romanizations of this line.
    pub transliterations: Vec<LyricText>,
    /// Singer or agent identifier (e.g. `"Future"` or `"v1"`).
    pub singer: Option<String>,
    /// Song section label (e.g. `"Verse"`, `"Chorus"`).
    pub section: Option<String>,
    /// Additional named marker `(key, value)` from ALRC `{@key:value}`.
    pub marker: Option<(String, String)>,
    /// Whether this line represents an instrumental pause.
    pub is_instrumental: bool,
}

/// Format-agnostic lyrics container supporting LRC/ALRC, TTML, and Lyricsfile 1.0.
#[cfg_attr(feature = "serde", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Lyrics {
    /// Source format this document was parsed from.
    pub format: LyricsFormat,
    /// Unified track and lyrics metadata.
    pub metadata: LyricsInfo,
    /// Synchronized lyric lines.
    pub lines: Vec<LyricLine>,
    /// Unsynchronized plain lyrics (if provided by the format).
    pub plain: Option<String>,
}

impl Lyrics {
    /// Auto-detect the format of `input` and parse it into [`Lyrics`].
    pub fn parse(input: &str) -> Result<Self, LyricsError> {
        let format = detect_format(input);
        Self::parse_as(input, format)
    }

    /// Parse `input` using an explicit [`LyricsFormat`].
    pub fn parse_as(input: &str, format: LyricsFormat) -> Result<Self, LyricsError> {
        match format {
            LyricsFormat::Lrc => Ok(AdvancedLrc::parse(input)?.into()),
            LyricsFormat::Ttml => Ok(TtmlLyrics::parse(input)?.into()),
            LyricsFormat::LyricsFile => Ok(LyricsFile::parse(input)?.into()),
        }
    }

    /// Fold consecutive lines that share the exact same `start` timestamp into
    /// the first line's `translations` list.
    ///
    /// This is useful for bilingual `.lrc` files that represent translations by
    /// repeating the timestamp on the following line. It is not applied
    /// automatically during parsing because duplicate timestamps can also
    /// represent overlapping vocals.
    pub fn fold_duplicate_timestamps_as_translations(&mut self, lang: Option<&str>) {
        let mut folded: Vec<LyricLine> = Vec::with_capacity(self.lines.len());
        for line in self.lines.drain(..) {
            if let Some(prev) = folded.last_mut().filter(|p| p.start == line.start) {
                if !line.text.is_empty() {
                    prev.translations.push(LyricText {
                        lang: lang.map(str::to_string),
                        text: line.text,
                    });
                }
                prev.translations.extend(line.translations);
                prev.transliterations.extend(line.transliterations);
            } else {
                folded.push(line);
            }
        }
        self.lines = folded;
    }

    /// Return all lines active at `position`.
    ///
    /// Lines with an explicit `end` are active while `start <= position < end`.
    /// Lines without `end` are active from `start` until the next line's `start`.
    pub fn active_lines_at(&self, position: Duration) -> Vec<&LyricLine> {
        let mut active = Vec::new();
        for (idx, line) in self.lines.iter().enumerate() {
            if position < line.start {
                continue;
            }
            let is_active = match line.end {
                Some(end) => position < end,
                None => self
                    .lines
                    .get(idx + 1)
                    .map(|next| position < next.start)
                    .unwrap_or(true),
            };
            if is_active {
                active.push(line);
            }
        }
        active
    }

    /// Convert to [`AdvancedLrc`].
    pub fn to_alrc(&self) -> AdvancedLrc {
        let mut metadata = Metadata::new();
        if let Some(ref title) = self.metadata.title {
            metadata.insert("ti".to_string(), title.clone());
        }
        if let Some(ref artist) = self.metadata.artist {
            metadata.insert("ar".to_string(), artist.clone());
        }
        if let Some(ref album) = self.metadata.album {
            metadata.insert("al".to_string(), album.clone());
        }
        if let Some(ref lang) = self.metadata.language {
            metadata.insert("lang".to_string(), lang.clone());
        }
        if let Some(dur) = self.metadata.duration {
            let ts = RawTimestamp::from_duration(dur);
            metadata.insert(
                "length".to_string(),
                format!("{:02}:{:02}", ts.minutes, ts.seconds),
            );
        }
        if let Some(offset) = self.metadata.offset_ms {
            metadata.insert("offset".to_string(), offset.to_string());
        }
        for (k, v) in &self.metadata.extra {
            metadata.entry(k.clone()).or_insert_with(|| v.clone());
        }

        let lines = self
            .lines
            .iter()
            .enumerate()
            .map(|(idx, line)| {
                let time = RawTimestamp::from_duration(line.start);
                let marker = if let Some(ref singer) = line.singer {
                    Marker::Named("singer".to_string(), singer.clone())
                } else if let Some((ref k, ref v)) = line.marker {
                    Marker::Named(k.clone(), v.clone())
                } else {
                    Marker::Empty
                };

                let syllables = if line.words.is_empty() {
                    if line.text.is_empty() {
                        Vec::new()
                    } else {
                        vec![Syllable {
                            text: line.text.clone(),
                            start: time,
                        }]
                    }
                } else {
                    line.words
                        .iter()
                        .map(|w| Syllable {
                            text: w.text.clone(),
                            start: RawTimestamp::from_duration(w.start),
                        })
                        .collect()
                };

                let vocals = line
                    .vocals
                    .iter()
                    .map(|v| {
                        let v_time = RawTimestamp::from_duration(v.start);
                        let v_syls = if v.words.is_empty() {
                            vec![Syllable {
                                text: v.text.clone(),
                                start: v_time,
                            }]
                        } else {
                            v.words
                                .iter()
                                .map(|w| Syllable {
                                    text: w.text.clone(),
                                    start: RawTimestamp::from_duration(w.start),
                                })
                                .collect()
                        };
                        Vocal {
                            text: v.text.clone(),
                            time: v_time,
                            syllables: v_syls,
                        }
                    })
                    .collect();

                Line {
                    marker,
                    syllables,
                    text: line.text.clone(),
                    time,
                    vocals,
                    translations: line.translations.clone(),
                    transliterations: line.transliterations.clone(),
                    ln: idx + 1,
                    is_instrumental: line.is_instrumental,
                }
            })
            .collect();

        AdvancedLrc { metadata, lines }
    }

    /// Convert to [`LyricsFile`].
    pub fn to_lyricsfile(&self) -> LyricsFile {
        let lines = if self.metadata.instrumental {
            Vec::new()
        } else {
            self.lines
                .iter()
                .map(|line| LyricsLine {
                    text: line.text.clone(),
                    start_ms: line.start.as_millis() as u64,
                    end_ms: line.end.map(|d| d.as_millis() as u64),
                    words: line
                        .words
                        .iter()
                        .map(|w| LyricsWord {
                            text: w.text.clone(),
                            start_ms: w.start.as_millis() as u64,
                            end_ms: w.end.map(|d| d.as_millis() as u64),
                        })
                        .collect(),
                })
                .collect()
        };

        let plain = if self.metadata.instrumental {
            None
        } else {
            self.plain.clone().or_else(|| {
                if self.lines.is_empty() {
                    None
                } else {
                    Some(
                        self.lines
                            .iter()
                            .map(|l| l.text.as_str())
                            .collect::<Vec<_>>()
                            .join("\n"),
                    )
                }
            })
        };

        LyricsFile {
            version: "1.0".to_string(),
            metadata: LyricsMetadata {
                title: self
                    .metadata
                    .title
                    .clone()
                    .unwrap_or_else(|| "Unknown".to_string()),
                artist: self
                    .metadata
                    .artist
                    .clone()
                    .unwrap_or_else(|| "Unknown".to_string()),
                album: self.metadata.album.clone(),
                duration_ms: self.metadata.duration.map(|d| d.as_millis() as u64),
                offset_ms: self.metadata.offset_ms,
                language: self.metadata.language.clone(),
                instrumental: self.metadata.instrumental,
            },
            lines,
            plain,
        }
    }

    /// Convert to [`TtmlLyrics`].
    pub fn to_ttml(&self) -> TtmlLyrics {
        let mut composer_meta = Vec::new();
        if let Some(ref artist) = self.metadata.artist {
            composer_meta.push(("artists".to_string(), artist.clone()));
        }
        if let Some(ref album) = self.metadata.album {
            composer_meta.push(("album".to_string(), album.clone()));
        }

        let agents = self
            .metadata
            .agents
            .iter()
            .map(|(id, kind)| TtmlAgent {
                id: id.clone(),
                kind: kind.clone(),
                name: None,
            })
            .collect();

        let ttml_lines: Vec<TtmlLine> = self
            .lines
            .iter()
            .enumerate()
            .map(|(idx, line)| {
                let line_end = line.end.unwrap_or_else(|| {
                    self.lines
                        .get(idx + 1)
                        .map(|n| n.start.max(line.start))
                        .unwrap_or(line.start)
                });
                let spans = words_to_ttml_spans(&line.words, line_end);
                let background_vocals = line
                    .vocals
                    .iter()
                    .map(|v| {
                        let v_end = v.end.unwrap_or(line_end);
                        TtmlVocal {
                            spans: words_to_ttml_spans(&v.words, v_end),
                            text: v.text.clone(),
                        }
                    })
                    .collect();

                TtmlLine {
                    begin: line.start,
                    end: line_end,
                    agent: line.singer.clone(),
                    key: Some(format!("L{}", idx + 1)),
                    spans,
                    background_vocals,
                    text: line.text.clone(),
                }
            })
            .collect();

        let divs = if ttml_lines.is_empty() {
            Vec::new()
        } else {
            vec![TtmlDiv {
                begin: ttml_lines.first().map(|l| l.begin),
                end: ttml_lines.last().map(|l| l.end),
                song_part: None,
                agent: None,
                lines: ttml_lines,
            }]
        };

        TtmlLyrics {
            language: self.metadata.language.clone(),
            timing: Some("Word".to_string()),
            duration: self.metadata.duration,
            metadata: TtmlMetadata {
                title: self.metadata.title.clone(),
                composer_meta,
                agents,
                songwriters: self.metadata.songwriters.clone(),
                translations: Vec::new(),
                transliterations: Vec::new(),
            },
            divs,
        }
    }
}

fn words_to_ttml_spans(words: &[LyricWord], fallback_end: Duration) -> Vec<TtmlSpan> {
    words
        .iter()
        .enumerate()
        .map(|(idx, w)| {
            let end = w.end.unwrap_or_else(|| {
                words
                    .get(idx + 1)
                    .map(|next| next.start.max(w.start))
                    .unwrap_or(fallback_end.max(w.start))
            });
            let trailing_space = w.text.ends_with(' ');
            let text = if trailing_space {
                w.text.trim_end_matches(' ').to_string()
            } else {
                w.text.clone()
            };
            TtmlSpan {
                begin: w.start,
                end,
                text,
                trailing_space,
            }
        })
        .collect()
}

fn detect_format(input: &str) -> LyricsFormat {
    let trimmed = input.trim_start_matches('\u{feff}').trim_start();
    if trimmed.starts_with('<') {
        return LyricsFormat::Ttml;
    }

    for line in trimmed.lines() {
        let l = line.trim();
        if l.is_empty() || l.starts_with('#') {
            continue;
        }
        if l == "---" || l.starts_with("version:") || l.starts_with("metadata:") {
            return LyricsFormat::LyricsFile;
        }
        break;
    }

    LyricsFormat::Lrc
}

impl From<AdvancedLrc> for Lyrics {
    fn from(mut lrc: AdvancedLrc) -> Self {
        let title = lrc.metadata.remove("ti");
        let artist = lrc.metadata.remove("ar");
        let album = lrc.metadata.remove("al");
        let language = lrc.metadata.remove("lang");
        let offset_ms = lrc
            .metadata
            .remove("offset")
            .and_then(|s| s.trim().parse::<i64>().ok());
        let instrumental =
            !lrc.lines.is_empty() && lrc.lines.iter().all(|line| line.is_instrumental);

        let lines = lrc
            .lines
            .into_iter()
            .map(|line| {
                let (singer, marker) = match line.marker {
                    Marker::Named(k, v) if k == "singer" => (Some(v), None),
                    Marker::Named(k, v) => (None, Some((k, v))),
                    Marker::Empty => (None, None),
                };

                let words = line
                    .syllables
                    .into_iter()
                    .map(|s| LyricWord {
                        text: s.text,
                        start: s.start.to_duration(),
                        end: None,
                    })
                    .collect();

                let vocals = line
                    .vocals
                    .into_iter()
                    .map(|v| LyricVocal {
                        text: v.text,
                        start: v.time.to_duration(),
                        end: None,
                        words: v
                            .syllables
                            .into_iter()
                            .map(|s| LyricWord {
                                text: s.text,
                                start: s.start.to_duration(),
                                end: None,
                            })
                            .collect(),
                    })
                    .collect();

                LyricLine {
                    start: line.time.to_duration(),
                    end: None,
                    text: line.text,
                    words,
                    vocals,
                    translations: line.translations,
                    transliterations: line.transliterations,
                    singer,
                    section: None,
                    marker,
                    is_instrumental: line.is_instrumental,
                }
            })
            .collect();

        Self {
            format: LyricsFormat::Lrc,
            metadata: LyricsInfo {
                title,
                artist,
                album,
                language,
                duration: None,
                offset_ms,
                instrumental,
                songwriters: Vec::new(),
                agents: HashMap::new(),
                extra: lrc.metadata,
            },
            lines,
            plain: None,
        }
    }
}

impl From<TtmlLyrics> for Lyrics {
    fn from(ttml: TtmlLyrics) -> Self {
        let mut artist = None;
        let mut album = None;
        let mut extra = HashMap::new();

        for (k, v) in ttml.metadata.composer_meta {
            match k.as_str() {
                "artists" => artist = Some(v),
                "album" => album = Some(v),
                _ => {
                    extra.insert(k, v);
                }
            }
        }

        let mut agent_names: HashMap<String, String> = HashMap::new();
        let mut agents: HashMap<String, String> = HashMap::new();
        for a in ttml.metadata.agents {
            if let Some(name) = a.name {
                agent_names.insert(a.id.clone(), name);
            }
            agents.insert(a.id, a.kind);
        }

        let mut lines = Vec::new();
        for div in ttml.divs {
            let section = div.song_part;
            let div_agent = div.agent;

            for p in div.lines {
                let text = p.full_text();
                let singer = p
                    .agent
                    .or_else(|| div_agent.clone())
                    .map(|id| agent_names.get(&id).cloned().unwrap_or(id));
                let translations =
                    crate::ttml::collect_annotations(&ttml.metadata.translations, p.key.as_deref());
                let transliterations = crate::ttml::collect_annotations(
                    &ttml.metadata.transliterations,
                    p.key.as_deref(),
                );
                let words = if p.spans.is_empty() {
                    if text.is_empty() {
                        Vec::new()
                    } else {
                        vec![LyricWord {
                            text: text.clone(),
                            start: p.begin,
                            end: Some(p.end),
                        }]
                    }
                } else {
                    p.spans
                        .iter()
                        .enumerate()
                        .map(|(idx, s)| {
                            let mut w_text = s.text.clone();
                            if s.trailing_space && idx + 1 < p.spans.len() {
                                w_text.push(' ');
                            }
                            LyricWord {
                                text: w_text,
                                start: s.begin,
                                end: Some(s.end),
                            }
                        })
                        .collect()
                };

                let vocals = p
                    .background_vocals
                    .into_iter()
                    .map(|bv| {
                        let v_text = bv.full_text();
                        let v_start = bv.begin().unwrap_or(p.begin);
                        let v_end = bv.end();
                        let v_words = bv
                            .spans
                            .iter()
                            .enumerate()
                            .map(|(idx, s)| {
                                let mut w_text = s.text.clone();
                                if s.trailing_space && idx + 1 < bv.spans.len() {
                                    w_text.push(' ');
                                }
                                LyricWord {
                                    text: w_text,
                                    start: s.begin,
                                    end: Some(s.end),
                                }
                            })
                            .collect();
                        LyricVocal {
                            text: v_text,
                            start: v_start,
                            end: v_end,
                            words: v_words,
                        }
                    })
                    .collect();

                lines.push(LyricLine {
                    start: p.begin,
                    end: Some(p.end),
                    text,
                    words,
                    vocals,
                    translations,
                    transliterations,
                    singer,
                    section: section.clone(),
                    marker: None,
                    is_instrumental: false,
                });
            }
        }

        Self {
            format: LyricsFormat::Ttml,
            metadata: LyricsInfo {
                title: ttml.metadata.title,
                artist,
                album,
                language: ttml.language,
                duration: ttml.duration,
                offset_ms: None,
                instrumental: false,
                songwriters: ttml.metadata.songwriters,
                agents,
                extra,
            },
            lines,
            plain: None,
        }
    }
}

impl From<LyricsFile> for Lyrics {
    fn from(lf: LyricsFile) -> Self {
        let lines = lf
            .lines
            .into_iter()
            .map(|l| LyricLine {
                start: Duration::from_millis(l.start_ms),
                end: l.end_ms.map(Duration::from_millis),
                text: l.text,
                words: l
                    .words
                    .into_iter()
                    .map(|w| LyricWord {
                        text: w.text,
                        start: Duration::from_millis(w.start_ms),
                        end: w.end_ms.map(Duration::from_millis),
                    })
                    .collect(),
                vocals: Vec::new(),
                translations: Vec::new(),
                transliterations: Vec::new(),
                singer: None,
                section: None,
                marker: None,
                is_instrumental: false,
            })
            .collect();

        Self {
            format: LyricsFormat::LyricsFile,
            metadata: LyricsInfo {
                title: Some(lf.metadata.title),
                artist: Some(lf.metadata.artist),
                album: lf.metadata.album,
                language: lf.metadata.language,
                duration: lf.metadata.duration_ms.map(Duration::from_millis),
                offset_ms: lf.metadata.offset_ms,
                instrumental: lf.metadata.instrumental,
                songwriters: Vec::new(),
                agents: HashMap::new(),
                extra: HashMap::new(),
            },
            lines,
            plain: lf.plain,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn auto_detects_and_parses_all_formats() {
        let lrc = Lyrics::parse(include_str!("../examples/sample.lrc")).unwrap();
        assert_eq!(lrc.format, LyricsFormat::Lrc);
        assert_eq!(lrc.metadata.title.as_deref(), Some("Like That"));
        assert!(!lrc.lines.is_empty());

        let ttml = Lyrics::parse(include_str!("../examples/FATIGUES - Yel.ttml")).unwrap();
        assert_eq!(ttml.format, LyricsFormat::Ttml);
        assert_eq!(ttml.metadata.title.as_deref(), Some("FATIGUES"));
        assert_eq!(ttml.lines[0].section.as_deref(), Some("Verse"));
        assert!(ttml.lines[0].end.is_some());
        assert_eq!(ttml.lines[3].vocals.len(), 1);

        let lf_yaml = "\
version: '1.0'
metadata:
  title: 'Test'
  artist: 'Artist'
lines:
  - text: 'Hi there'
    start_ms: 1000
    end_ms: 2500
plain: |
  Hi there
";
        let lf = Lyrics::parse(lf_yaml).unwrap();
        assert_eq!(lf.format, LyricsFormat::LyricsFile);
        assert_eq!(lf.lines[0].end, Some(Duration::from_millis(2500)));
        assert_eq!(lf.plain.as_deref(), Some("Hi there\n"));
    }

    #[test]
    fn active_lines_at_respects_end_times_and_overlaps() {
        let ttml =
            Lyrics::parse(include_str!("../examples/Kendrick Lamar - King Kunta.ttml")).unwrap();
        let active = ttml.active_lines_at(Duration::from_millis(3_000));
        assert_eq!(active.len(), 1);
        assert_eq!(active[0].text, "I got a bone to pick");
    }

    #[test]
    fn cross_converts_via_unified_lyrics() {
        let ttml = Lyrics::parse(include_str!("../examples/FATIGUES - Yel.ttml")).unwrap();
        let lf = ttml.to_lyricsfile();
        assert_eq!(lf.metadata.title, "FATIGUES");
        assert!(lf.lines[0].end_ms.is_some());

        let reparsed_ttml = ttml.to_ttml();
        assert_eq!(reparsed_ttml.metadata.title.as_deref(), Some("FATIGUES"));
    }

    #[test]
    fn folds_duplicate_timestamps_as_translations() {
        let input = "\
[00:52.71] {#vocal:No one} nobody gives a fuck
[00:52.71] {#vocal:Personne} Personne n'en a rien à foutre
[00:55.00] Next line
";
        let mut lyrics = Lyrics::parse(input).unwrap();
        assert_eq!(lyrics.lines.len(), 3);

        lyrics.fold_duplicate_timestamps_as_translations(Some("fr"));
        assert_eq!(lyrics.lines.len(), 2);
        assert_eq!(lyrics.lines[0].text, "nobody gives a fuck");
        assert_eq!(
            lyrics.lines[0].translations,
            vec![LyricText {
                lang: Some("fr".to_string()),
                text: "Personne n'en a rien à foutre".to_string(),
            }]
        );
        assert_eq!(lyrics.lines[1].text, "Next line");
    }
}
