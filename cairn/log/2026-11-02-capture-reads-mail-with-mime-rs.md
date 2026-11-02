---
cairn: log
change: capture-reads-mail-with-mime-rs
landed: 2026-11-02
---

# Capture reads mail with mime-rs

`gtd capture` reads a piped message's header block with mime-rs (lib `mime`, git rev d7ea03296a197647a6effeb593a8528b47bdb0ed, the pin himalaya builds, features `parser`, `base64` and `encoding`) instead of Stalwart's mail-parser, which leaves Cargo.toml and Cargo.lock: io-pimdir pulls it only behind its `search` feature, which unfog does not enable. `message` (src/gtd/capture.rs) parses with `structure_depth: Some(0)`, so the body stays unread, and reads the last `Subject` as text and the last id of the last `Message-ID`, the occurrences mail-parser's accessors returned (mime-rs's typed `header::<M>()` returns the first).

Checked against mail-parser 0.11.9 (`full_encoding`) on the same inputs: folds, blanks inside a line, encoded words split across a character, Q and B words, ISO-8859-1, ISO-2022-JP, Shift_JIS, KOI8-R, windows-1251, an unknown charset label, a malformed word, raw UTF-8, comments and folds around a `Message-ID`, `<>`, a bare id and lowercase field names read the same. What differs:

- Charset labels mail-parser decodes and mime-rs reads as UTF-8 (encoding_rs knows only the WHATWG labels): UTF-7 (`utf-7`, `csutf7`, the loss mime-rs's D3 accepts), IBM 850 (`850`, `cp850`, `ibm850`, `cspc850multilingual`), and aliases of charsets it does decode: `cp936`, `ms936`, `windows-936`, `csgbk`, `csgb18030`, `csiso885913`, `latin-9`, `csiso885915`, `l8`, `latin8`, `iso-ir-199`, `iso-celtic`, `iso_8859-14:1998`, `l10`, `latin10`, `iso-ir-226`, `csiso885916`, `iso_8859-16:2001`, `iso_8859-10:1992`, `cskoi8u`, `cstis620`, `cswindows874`, `cswindows1250` to `cswindows1258`, `csutf16`, `csutf16be`, `csutf16le`, `extended_unix_code_packed_format_for_japanese`.
- Bytes outside the printable range of a charset: ISO-8859-9 and ISO-8859-7 read C1 bytes as windows-1254 and the 2003 table, a UTF-16 word with an odd byte count ends in U+FFFD.
- An encoded word glued to the text after it (`=?utf-8?B?w6k=?=glued`) reads without the space mail-parser inserted.
- A `Message-ID` holding two bare words reads as the last word, where mail-parser kept both with the blank, and blanks inside angle brackets are dropped.

Test: `a_message_reads_its_last_fields_unfolded_in_their_charset` pins the last-occurrence reads, a blank run kept inside a line, a fold read as one space and two ISO-8859-1 words joined; mail-parser gave the same answers on its inputs.

Capabilities moved: none, the gtd spec names no parser.
