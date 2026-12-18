# `alrc` — Unified Lyrics and Advanced LRC Parser

A Rust library for parsing, validating, converting, and serializing synchronized lyrics across multiple formats:

- **LRC / ALRC** (`.lrc`, `.alrc`) — Standard LRC, A2 syllable/word extensions, chained timestamps, Named Markers, Vocals, Instrumental checks, and Custom Tags.
- **TTML** (`.ttml`) — Timed Text Markup Language (Apple Music / BetterLyrics / `lrc.red` style) with `<div>` sections, `<p>` lines, word/syllable `<span>`s, and `<span ttm:role="x-bg">` background vocals.
- **Lyricsfile 1.0** (`.lyricsfile.yaml`) — Strict YAML 1.2 subset validation (rejects duplicate keys, aliases, custom tags, and invalid timings), word-level sync, and plain lyrics.

## Installation

```bash
cargo add alrc
```

> Enable the `serde` feature to add `Serialize` and `Deserialize` support to all types:
> `cargo add alrc --features serde`

## Quick Start (`Lyrics::parse`)

Use `Lyrics::parse` to auto-detect the format (LRC/ALRC, TTML, or Lyricsfile) and parse into a unified `Lyrics` structure that preserves end times, background vocals, singers, sections, and plain lyrics:

```rust
use alrc::{Lyrics, LyricsFormat};
use std::time::Duration;

let input = "[00:10.00] Hello world\n[00:15.50] Goodbye";
let lyrics = Lyrics::parse(input).unwrap();

assert_eq!(lyrics.format, LyricsFormat::Lrc);
let active = lyrics.active_lines_at(Duration::from_secs(12));
assert_eq!(active[0].text, "Hello world");
```

You can also use the format-specific modules directly:

- `alrc::alrc::AdvancedLrc` (re-exported as `alrc::AdvancedLrc`)
- `alrc::ttml::TtmlLyrics`
- `alrc::lyricsfile::LyricsFile`

---

## ALRC Format Additions

What does `alrc` add to the `lrc` base format?

- Named Markers
- Vocals
- Instrumental Line Check
- Custom Tags

Those additions do not break the base LRC specification. Compatibility with the `A2` extension is preserved and supported in vocals, and chained timestamps are supported.

### Named Markers

Named markers provide context for subsequent lyric lines (e.g. the active singer).

```lrc
{@singer:The Name Of The Singer}
```

The marker is represented with key `singer` and value `The Name Of The Singer`. Each time a new marker is encountered, the active marker changes:

```lrc
{@singer:Childish Gambino}

[00:15.84] Cody LaRae
[00:19.30] He had a break

{@singer:VOCALS}

[00:45.54] (No one, no one)
```

### Vocals

Vocals are background voices other than the main artist voice:

```lrc
[00:52.71] {#vocal:No one} nobody gives a fuck
```

A single line can have multiple vocals, and vocals also support `A2` inline timestamps.

### Instrumental Line Check

Any line containing only `#INSTRUMENTAL` is marked as an instrumental pause (`is_instrumental = true`):

```lrc
[00:50.07] #INSTRUMENTAL
```

### Custom Tags

Any `[key:value]` metadata tag is accepted and stored in `metadata`.
