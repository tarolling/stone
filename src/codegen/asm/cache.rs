//! Machine code a build assembled, kept in the build cache ([`crate::codegen::cache`]) so a later
//! build assembles only the code that changed.
//!
//! The assembly is cut into chunks, one for each function and runtime routine: a chunk starts at
//! each label that does not start with `.L`, such as `fn.area:`. A chunk's labels starting with
//! `.L` are numbered by the build, as `.Lfail_812`, so the same function gets other names when
//! another changes. Before a chunk is looked up, each such name is renamed by its first
//! appearance in the chunk, as `.L0`, `.L1`, and so on. The cache keeps what assembling that
//! text gives, under a key of the text, the architecture, and the section the chunk starts in.
//! Then the build's own names go back in. The assembler lays out the chunks' code together, as
//! if it had assembled the whole text: jumps between chunks, alignment, and the checks that a
//! label is defined once and every `.globl` is defined run over everything.

use super::{Assembler, Encoder, FixupKind, Item, LocalFixup, Section, encoder, is_symbol};
use crate::codegen::Architecture;
use crate::codegen::cache::{Cache, key};
use crate::codegen::ir::codec::{Reader, Spans, Writer};

/// The fewest lines a chunk has, so a run of short routines is looked up as one.
const MIN_LINES: usize = 16;

/// What assembling one chunk adds to the assembler.
#[derive(Debug, PartialEq)]
struct Chunk {
    /// What the chunk puts in each section, in [`Section::ALL`] order.
    items: [Vec<Item>; 4],
    /// The names `.globl` makes global.
    globals: Vec<String>,
    /// The section the chunk ends in, which the next starts in.
    end: Option<Section>,
}

/// Assembles `text` as [`super::assemble`] does, taking each chunk's machine code from `cache`
/// when an earlier build assembled the same chunk, and keeping the ones it assembles there.
///
/// For example, a build whose only change is in `fn.main` takes every other function's code
/// from the cache, even though the `.L` labels the build numbers all shift.
pub fn assemble(text: &str, arch: Architecture, cache: &Cache) -> Result<Object, String> {
    let encoder = encoder(arch);
    let lines: Vec<&str> = text.lines().collect();
    let mut assembler = Assembler::default();
    let (mut hits, mut misses) = (0, 0);
    for range in chunks(&lines, encoder.comment()) {
        let start = assembler.section;
        let (canonical, names) = canonical(&lines[range]);
        let key = key(
            "asm",
            &[
                arch_name(arch).as_bytes(),
                &[section_byte(start)],
                canonical.as_bytes(),
            ],
        );
        let cached = cache.get(&key).and_then(|bytes| decode(&bytes));
        let chunk = match cached {
            Some(chunk) => {
                hits += 1;
                if cache.verify {
                    let fresh = assemble_chunk(&canonical, start, encoder.as_ref());
                    if fresh.as_ref() != Ok(&chunk) {
                        return Err(
                            "compiler bug: the assembler's cache kept other code".to_string()
                        );
                    }
                }
                chunk
            }
            None => {
                misses += 1;
                // the whole text's error names the line in it
                let Ok(chunk) = assemble_chunk(&canonical, start, encoder.as_ref()) else {
                    return super::assemble(text, arch);
                };
                cache.put(key, encode(&chunk));
                chunk
            }
        };
        if assembler.take(chunk, &names).is_err() {
            return super::assemble(text, arch);
        }
    }
    if hits > 0 {
        crate::timing::count("asm cache hits", hits);
    }
    if misses > 0 {
        crate::timing::count("asm cache misses", misses);
    }
    assembler.finish(encoder.as_ref())
}

use super::Object;

/// Returns the ranges of `lines` each chunk covers: a chunk starts at a line that defines a
/// label not starting with `.L`, once the chunk before has [`MIN_LINES`] lines.
fn chunks(lines: &[&str], comment: &str) -> Vec<std::ops::Range<usize>> {
    let mut ranges = vec![];
    let mut start = 0;
    for (i, raw) in lines.iter().enumerate() {
        if i - start < MIN_LINES {
            continue;
        }
        let line = super::strip_comment(raw, comment).trim();
        if let Some(name) = line.strip_suffix(':')
            && is_symbol(name)
            && !name.starts_with(".L")
        {
            ranges.push(start..i);
            start = i;
        }
    }
    if start < lines.len() {
        ranges.push(start..lines.len());
    }
    ranges
}

/// Returns `lines` joined with each name starting with `.L` outside a string renamed by its
/// first appearance, as `.L0`, `.L1`, and so on, and the names in that order.
///
/// For example, `jmp .Lret_7` then `.Lret_7:` gives `jmp .L0` then `.L0:`, and `[".Lret_7"]`.
fn canonical(lines: &[&str]) -> (String, Vec<String>) {
    let mut text = String::with_capacity(lines.iter().map(|l| l.len() + 1).sum());
    let mut names: Vec<String> = vec![];
    let symbol = |c: char| c.is_alphanumeric() || c == '_' || c == '.';
    for line in lines {
        let mut quoted = false;
        let mut escaped = false;
        let mut rest = *line;
        while let Some(c) = rest.chars().next() {
            if quoted {
                if escaped {
                    escaped = false;
                } else if c == '\\' {
                    escaped = true;
                } else if c == '"' {
                    quoted = false;
                }
                text.push(c);
                rest = &rest[c.len_utf8()..];
                continue;
            }
            if c == '"' {
                quoted = true;
            }
            let previous = text.chars().next_back();
            if rest.starts_with(".L") && !previous.is_some_and(symbol) {
                let end = rest.find(|c: char| !symbol(c)).unwrap_or(rest.len());
                let name = &rest[..end];
                let index = match names.iter().position(|n| n == name) {
                    Some(index) => index,
                    None => {
                        names.push(name.to_string());
                        names.len() - 1
                    }
                };
                text.push_str(&format!(".L{index}"));
                rest = &rest[end..];
                continue;
            }
            // a name is copied whole, so `.L` inside one, as in `fn.Lx`, stays
            if symbol(c) {
                let end = rest.find(|c: char| !symbol(c)).unwrap_or(rest.len());
                text.push_str(&rest[..end]);
                rest = &rest[end..];
                continue;
            }
            text.push(c);
            rest = &rest[c.len_utf8()..];
        }
        text.push('\n');
    }
    (text, names)
}

/// Assembles one chunk's text, starting in the section `start`.
fn assemble_chunk(
    text: &str,
    start: Option<Section>,
    encoder: &dyn Encoder,
) -> Result<Chunk, String> {
    let mut assembler = Assembler {
        section: start,
        ..Assembler::default()
    };
    for raw in text.lines() {
        assembler.line(raw, encoder)?;
    }
    let mut globals: Vec<String> = assembler.globals.into_iter().collect();
    globals.sort();
    Ok(Chunk {
        items: assembler.items,
        globals,
        end: assembler.section,
    })
}

impl Assembler {
    /// Adds what a chunk assembled to, giving each name `.L<n>` in it the `n`th of `names`, or
    /// fails if it defines a label already defined.
    fn take(&mut self, chunk: Chunk, names: &[String]) -> Result<(), String> {
        let rename = |name: String| -> String {
            match name
                .strip_prefix(".L")
                .and_then(|n| n.parse::<usize>().ok())
            {
                Some(n) if n < names.len() => names[n].clone(),
                _ => name,
            }
        };
        for (section, items) in chunk.items.into_iter().enumerate() {
            for item in items {
                let item = match item {
                    Item::Bytes(bytes, fixups) => Item::Bytes(
                        bytes,
                        fixups
                            .into_iter()
                            .map(|fixup| LocalFixup {
                                symbol: rename(fixup.symbol),
                                ..fixup
                            })
                            .collect(),
                    ),
                    Item::Branch {
                        short,
                        long,
                        target,
                        grown,
                    } => Item::Branch {
                        short,
                        long,
                        target: rename(target),
                        grown,
                    },
                    Item::Label(name) => {
                        let name = rename(name);
                        if !self.labels.insert(name.clone()) {
                            return Err(format!("label '{name}' is defined twice"));
                        }
                        Item::Label(name)
                    }
                    item => item,
                };
                self.items[section].push(item);
            }
        }
        self.globals.extend(chunk.globals.into_iter().map(rename));
        self.section = chunk.end;
        Ok(())
    }
}

fn arch_name(arch: Architecture) -> &'static str {
    match arch {
        Architecture::X64 => "x86-64",
        Architecture::Arm64 => "arm64",
    }
}

fn section_byte(section: Option<Section>) -> u8 {
    section.map_or(4, |s| s.index() as u8)
}

fn section_of(byte: u8) -> Option<Option<Section>> {
    match byte {
        4 => Some(None),
        n => Section::ALL.get(n as usize).copied().map(Some),
    }
}

fn kind_byte(kind: FixupKind) -> (u8, u8) {
    match kind {
        FixupKind::X64Rel32 => (0, 0),
        FixupKind::Arm64Branch26 => (1, 0),
        FixupKind::Arm64Branch19 => (2, 0),
        FixupKind::Arm64Branch14 => (3, 0),
        FixupKind::Arm64AdrpPage21 => (4, 0),
        FixupKind::Arm64AddLo12 => (5, 0),
        FixupKind::Arm64LdStLo12(size) => (6, size),
    }
}

fn kind_of(tag: u8, size: u8) -> Option<FixupKind> {
    Some(match tag {
        0 => FixupKind::X64Rel32,
        1 => FixupKind::Arm64Branch26,
        2 => FixupKind::Arm64Branch19,
        3 => FixupKind::Arm64Branch14,
        4 => FixupKind::Arm64AdrpPage21,
        5 => FixupKind::Arm64AddLo12,
        6 => FixupKind::Arm64LdStLo12(size),
        _ => return None,
    })
}

fn encode(chunk: &Chunk) -> Vec<u8> {
    let mut spans = Spans::growing();
    let mut w = Writer::new(&mut spans);
    for items in &chunk.items {
        w.usize(items.len());
        for item in items {
            match item {
                Item::Bytes(bytes, fixups) => {
                    w.byte(0);
                    w.bytes(bytes);
                    w.usize(fixups.len());
                    for fixup in fixups {
                        let (tag, size) = kind_byte(fixup.kind);
                        w.usize(fixup.offset);
                        w.byte(tag);
                        w.byte(size);
                        w.text(&fixup.symbol);
                        w.signed(fixup.addend);
                    }
                }
                Item::Branch {
                    short,
                    long,
                    target,
                    grown,
                } => {
                    w.byte(1);
                    w.byte(*short);
                    w.bytes(long);
                    w.text(target);
                    w.bool(*grown);
                }
                Item::Align(align) => {
                    w.byte(2);
                    w.unsigned(*align);
                }
                Item::Zero(size) => {
                    w.byte(3);
                    w.unsigned(*size);
                }
                Item::Label(name) => {
                    w.byte(4);
                    w.text(name);
                }
            }
        }
    }
    w.usize(chunk.globals.len());
    for name in &chunk.globals {
        w.text(name);
    }
    w.byte(section_byte(chunk.end));
    w.finish()
}

fn decode(bytes: &[u8]) -> Option<Chunk> {
    let mut r = Reader::new(bytes, &[])?;
    let mut items: [Vec<Item>; 4] = Default::default();
    for section in &mut items {
        let count = r.usize()?;
        for _ in 0..count {
            let item = match r.byte()? {
                0 => {
                    let bytes = r.bytes()?;
                    let count = r.usize()?;
                    let mut fixups = Vec::with_capacity(count.min(bytes.len()));
                    for _ in 0..count {
                        let offset = r.usize()?;
                        let tag = r.byte()?;
                        let size = r.byte()?;
                        fixups.push(LocalFixup {
                            offset,
                            kind: kind_of(tag, size)?,
                            symbol: r.string()?,
                            addend: r.signed()?,
                        });
                    }
                    Item::Bytes(bytes, fixups)
                }
                1 => Item::Branch {
                    short: r.byte()?,
                    long: r.bytes()?,
                    target: r.string()?,
                    grown: r.bool()?,
                },
                2 => Item::Align(r.unsigned()?),
                3 => Item::Zero(r.unsigned()?),
                4 => Item::Label(r.string()?),
                _ => return None,
            };
            section.push(item);
        }
    }
    let count = r.usize()?;
    let mut globals = Vec::with_capacity(count.min(bytes.len()));
    for _ in 0..count {
        globals.push(r.string()?);
    }
    let end = section_of(r.byte()?)?;
    r.done().then_some(Chunk {
        items,
        globals,
        end,
    })
}

#[cfg(test)]
mod tests;
