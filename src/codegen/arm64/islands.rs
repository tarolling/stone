//! Branch islands: conditional branches whose target is out of their reach jump instead to a
//! nearby `b` to it, as linkers do for calls.
//!
//! `b.cond`, `cbz`, and `cbnz` reach 1 MiB either way, and `tbz` and `tbnz` 32 KiB, but every
//! runtime error's label sits after all of a program's functions (see `emit_failures`), so in a
//! program with more than 1 MiB of code a check near its start cannot reach its label. GNU as
//! gives up on such a branch rather than changing it, as the built-in assembler does, so this
//! pass rewrites the assembly first. For example, a `cbz x0, .Lfail_3` too far from `.Lfail_3`
//! becomes `cbz x0, .Lfar_9`, and a little further on, between two instructions, it adds
//!
//! ```text
//!     b       .Lisland_8
//! .Lfar_9:
//!     b       .Lfail_3
//! .Lisland_8:
//! ```
//!
//! An island never goes right after a call, whose return address may be a label a runtime error
//! looks up, nor next to a label. A program with no branch out of reach comes back unchanged.

use std::collections::HashMap;

use crate::codegen::asm::{parse_string, strip_comment};

/// The bytes a conditional branch reaches either way, and how far apart its islands may be.
fn reach(mnemonic: &str) -> Option<i64> {
    match mnemonic {
        "cbz" | "cbnz" => Some(1 << 20),
        "tbz" | "tbnz" => Some(1 << 15),
        _ if mnemonic.starts_with("b.") => Some(1 << 20),
        _ => None,
    }
}

/// What one line of assembly is, for laying out `.text`.
enum Line<'a> {
    /// A line outside `.text`, or one that takes no room, such as a comment or `.globl`.
    Other,
    Label,
    /// An instruction with its mnemonic and operands.
    Instruction(&'a str, &'a str),
    /// Data or alignment in `.text`.
    Directive,
}

/// Each line's kind and its offset in `.text`, with the offset of every label in `.text`.
struct Layout<'a> {
    lines: Vec<Line<'a>>,
    offsets: Vec<i64>,
    labels: HashMap<&'a str, i64>,
}

fn layout<'a>(text: &[&'a str]) -> Layout<'a> {
    let mut lines = Vec::with_capacity(text.len());
    let mut offsets = Vec::with_capacity(text.len());
    let mut labels = HashMap::new();
    let mut in_text = false;
    let mut offset = 0i64;
    for raw in text {
        let line = strip_comment(raw, "//").trim();
        offsets.push(offset);
        let (head, rest) = match line.find(char::is_whitespace) {
            Some(end) => (&line[..end], line[end..].trim()),
            None => (line, ""),
        };
        let kind = if head.starts_with('.') && !head.ends_with(':') {
            match head {
                ".text" => in_text = true,
                ".data" | ".bss" => in_text = false,
                ".section" => in_text = rest.split(',').next().unwrap_or("").trim() == ".text",
                _ => {}
            }
            let size = match head {
                ".p2align" => rest
                    .parse::<u32>()
                    .map_or(0, |power| padding(offset, 1 << power)),
                ".balign" => rest
                    .parse::<i64>()
                    .ok()
                    .filter(|align| *align > 0)
                    .map_or(0, |align| padding(offset, align)),
                ".zero" => rest.parse().unwrap_or(0),
                ".quad" => 8,
                ".long" => 4,
                ".string" => parse_string(rest).map_or(0, |bytes| bytes.len() as i64 + 1),
                _ => 0,
            };
            if in_text && size > 0 {
                offset += size;
                Line::Directive
            } else {
                Line::Other
            }
        } else if !in_text || line.is_empty() {
            Line::Other
        } else if let Some(name) = line.strip_suffix(':') {
            labels.insert(name, offset);
            Line::Label
        } else {
            offset += 4;
            Line::Instruction(head, rest)
        };
        lines.push(kind);
    }
    Layout {
        lines,
        offsets,
        labels,
    }
}

/// The bytes from `offset` to the next multiple of `align`.
fn padding(offset: i64, align: i64) -> i64 {
    (align - offset % align) % align
}

/// The last operand of a branch, its target.
fn target(operands: &str) -> &str {
    operands.rsplit(',').next().unwrap_or("").trim()
}

/// Rewrites `text` so every conditional branch reaches its target, naming new labels with
/// `new_label`, or returns it unchanged if each already does.
pub fn islands(text: String, mut new_label: impl FnMut(&str) -> String) -> String {
    let mut text = text;
    // each round moves code by a few instructions, so a second round rarely finds more
    for _ in 0..8 {
        match round(&text, &mut new_label) {
            Some(rewritten) => text = rewritten,
            None => break,
        }
    }
    text
}

/// Sends every branch out of reach through an island, or returns `None` if there is none.
fn round(text: &str, new_label: &mut impl FnMut(&str) -> String) -> Option<String> {
    let raw: Vec<&str> = text.lines().collect();
    let layout = layout(&raw);

    // an island may go before an instruction that follows an instruction other than a call
    let mut safe = Vec::new();
    let mut previous_call = None;
    for (i, line) in layout.lines.iter().enumerate() {
        match line {
            Line::Instruction(mnemonic, _) => {
                if previous_call == Some(false) {
                    safe.push(i);
                }
                previous_call = Some(matches!(*mnemonic, "bl" | "blr"));
            }
            Line::Other => {}
            Line::Label | Line::Directive => previous_call = None,
        }
    }

    // the island of each far branch: the first safe place past the next multiple of a quarter
    // of its reach, so far branches share islands, or else the last safe place before it
    let mut far: HashMap<usize, (usize, &str)> = HashMap::new();
    for (i, line) in layout.lines.iter().enumerate() {
        let Line::Instruction(mnemonic, operands) = line else {
            continue;
        };
        let Some(reach) = reach(mnemonic) else {
            continue;
        };
        let target = target(operands);
        let Some(&to) = layout.labels.get(target) else {
            continue;
        };
        let at = layout.offsets[i];
        let limit = reach - reach / 8;
        if (-limit..limit).contains(&(to - at)) {
            continue;
        }
        let grid = reach / 4;
        let from = (at / grid + 1) * grid;
        let after = safe.partition_point(|&s| layout.offsets[s] < from);
        let before = safe.partition_point(|&s| s <= i);
        let island = safe
            .get(after)
            .filter(|&&s| layout.offsets[s] - at < limit)
            .or_else(|| {
                before
                    .checked_sub(1)
                    .map(|b| &safe[b])
                    .filter(|&&s| at - layout.offsets[s] < limit)
            });
        if let Some(&island) = island {
            far.insert(i, (island, target));
        }
    }
    if far.is_empty() {
        return None;
    }

    // one trampoline per target in each island
    let mut trampolines: HashMap<usize, Vec<(&str, String)>> = HashMap::new();
    let mut renamed: HashMap<usize, String> = HashMap::new();
    let mut branches: Vec<_> = far.into_iter().collect();
    branches.sort();
    for (i, (island, target)) in branches {
        let jumps = trampolines.entry(island).or_default();
        let label = match jumps.iter().find(|(t, _)| *t == target) {
            Some((_, label)) => label.clone(),
            None => {
                let label = new_label("far");
                jumps.push((target, label.clone()));
                label
            }
        };
        renamed.insert(i, label);
    }

    let mut out = String::with_capacity(text.len() + 64 * trampolines.len());
    for (i, line) in raw.iter().enumerate() {
        if let Some(jumps) = trampolines.get(&i) {
            let skip = new_label("island");
            out.push_str(&format!("\tb\t{skip}\n"));
            for (target, label) in jumps {
                out.push_str(&format!("{label}:\n\tb\t{target}\n"));
            }
            out.push_str(&format!("{skip}:\n"));
        }
        match renamed.get(&i) {
            Some(label) => {
                let Line::Instruction(_, operands) = layout.lines[i] else {
                    unreachable!("only instructions branch");
                };
                let target = target(operands);
                let code = strip_comment(line, "//");
                let end = code.rfind(target).expect("the line names its target");
                out.push_str(&line[..end]);
                out.push_str(label);
                out.push_str(&line[end + target.len()..]);
            }
            None => out.push_str(line),
        }
        out.push('\n');
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::Architecture;
    use crate::codegen::asm::{Section, apply_fixup, assemble};

    /// Assembles `text` and resolves each branch to a label in `.text`, as linking does.
    fn resolve(text: &str) -> Result<(), String> {
        let object = assemble(text, Architecture::Arm64)?;
        let labels: HashMap<&str, u64> = object
            .symbols
            .iter()
            .filter(|s| s.section == Section::Text)
            .map(|s| (s.name.as_str(), s.offset))
            .collect();
        let mut code = object.text.clone();
        for fixup in &object.fixups {
            if let Some(&target) = labels.get(fixup.symbol.as_str()) {
                let at = fixup.offset as usize;
                apply_fixup(&mut code[at..], fixup, fixup.offset, target)?;
            }
        }
        Ok(())
    }

    fn rewrite(text: &str) -> String {
        let mut count = 0;
        islands(text.to_string(), |name| {
            count += 1;
            format!(".L{name}_{count}")
        })
    }

    /// `count` instructions that are not calls.
    fn filler(count: usize) -> String {
        "\tadd\tx0, x0, #1\n".repeat(count)
    }

    #[test]
    fn a_program_whose_branches_all_reach_comes_back_unchanged() {
        let text = format!(
            "\t.text\nmain:\n\tcbz\tx0, .Lfail_1\n{}\tret\n.Lfail_1:\n\tret\n",
            filler(1000)
        );
        assert_eq!(rewrite(&text), text);
    }

    #[test]
    fn a_branch_more_than_a_mebibyte_from_its_target_jumps_through_an_island() {
        // 300,000 instructions are about 1.2 MiB
        let text = format!(
            "\t.text\nmain:\n\tcbz\tx0, .Lfail_1 // check\n\tb.ne\t.Lfail_1\n{}\tret\n.Lfail_1:\n\tret\n",
            filler(300_000)
        );
        assert!(resolve(&text).unwrap_err().contains("too far away"));
        let rewritten = rewrite(&text);
        resolve(&rewritten).unwrap();
        // both branches share one island, and the comment stays
        assert!(rewritten.contains("\tcbz\tx0, .Lfar_1 // check\n\tb.ne\t.Lfar_1\n"));
        assert_eq!(rewritten.matches("\tb\t.Lfail_1\n").count(), 1);
        assert_eq!(rewritten.lines().count(), text.lines().count() + 4);
    }

    #[test]
    fn branches_back_and_short_tests_of_a_bit_reach_too() {
        let text = format!(
            "\t.text\nmain:\n.Ltop_1:\n{}\tcbnz\tx0, .Ltop_1\n\ttbz\tx1, #3, .Lend_1\n{}.Lend_1:\n\tret\n",
            filler(300_000),
            filler(10_000),
        );
        assert!(resolve(&text).is_err());
        resolve(&rewrite(&text)).unwrap();
    }

    #[test]
    fn no_island_goes_right_after_a_call_or_next_to_a_label() {
        let mut body = String::new();
        for i in 0..150_000 {
            body.push_str(&format!("\tbl\tf\n.Lsite_{i}:\n\tadd\tx0, x0, #1\n"));
        }
        let text =
            format!("\t.text\nmain:\n\tcbz\tx0, .Lfail_1\n{body}\tret\nf:\n.Lfail_1:\n\tret\n");
        let rewritten = rewrite(&text);
        resolve(&rewritten).unwrap();
        let lines: Vec<&str> = rewritten.lines().collect();
        let island = lines
            .iter()
            .position(|l| l.starts_with("\tb\t.Lisland_"))
            .unwrap();
        assert_eq!(lines[island - 1], "\tadd\tx0, x0, #1");
        assert!(lines[island - 2].starts_with(".Lsite_"));
        assert!(lines[island + 4].starts_with("\tbl\t"));
    }
}
