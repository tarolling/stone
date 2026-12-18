//! Encodes the x86-64 instructions the backend emits, in GNU as's Intel syntax.
//!
//! Where an instruction has several encodings, this picks the one GNU as picks without `-O`,
//! so the two produce the same bytes: `mov rax, rbx` is `48 89 d8` (the store form), an
//! immediate that fits in a signed byte uses the `83` form, and so on.

use super::{Encoded, Encoder, FixupKind, LocalFixup, is_symbol, parse_int, parse_sum};

/// The x86-64 [`Encoder`].
pub struct X64Encoder;

impl Encoder for X64Encoder {
    fn comment(&self) -> &'static str {
        "#"
    }

    fn padding(&self, size: u64) -> Option<Vec<u8>> {
        // GNU as's no-ops for 64-bit code, by length, the longest repeated for a wider gap
        const NOPS: [&[u8]; 11] = [
            &[0x90],
            &[0x66, 0x90],
            &[0x0f, 0x1f, 0x00],
            &[0x0f, 0x1f, 0x40, 0x00],
            &[0x0f, 0x1f, 0x44, 0x00, 0x00],
            &[0x66, 0x0f, 0x1f, 0x44, 0x00, 0x00],
            &[0x0f, 0x1f, 0x80, 0x00, 0x00, 0x00, 0x00],
            &[0x0f, 0x1f, 0x84, 0x00, 0x00, 0x00, 0x00, 0x00],
            &[0x66, 0x0f, 0x1f, 0x84, 0x00, 0x00, 0x00, 0x00, 0x00],
            &[0x66, 0x2e, 0x0f, 0x1f, 0x84, 0x00, 0x00, 0x00, 0x00, 0x00],
            &[
                0x66, 0x66, 0x2e, 0x0f, 0x1f, 0x84, 0x00, 0x00, 0x00, 0x00, 0x00,
            ],
        ];
        let mut bytes = Vec::with_capacity(size as usize);
        let mut left = size as usize;
        while left > 0 {
            let nop = NOPS[left.min(NOPS.len()) - 1];
            bytes.extend_from_slice(nop);
            left -= nop.len();
        }
        Some(bytes)
    }

    fn instruction(&self, mnemonic: &str, operands: &[&str]) -> Result<Encoded, String> {
        // `lock inc QWORD PTR [rax - 8]` is the instruction after the prefix, made atomic
        if mnemonic == "lock" {
            let (inner, first) = operands
                .first()
                .and_then(|text| text.trim().split_once(char::is_whitespace))
                .ok_or("'lock' needs an instruction")?;
            if !LOCKABLE.contains(&inner) {
                return Err(format!("'{inner}' cannot be locked"));
            }
            let mut rest = vec![first.trim()];
            rest.extend_from_slice(&operands[1..]);
            let Encoded::Fixed(bytes, fixups) = self.instruction(inner, &rest)? else {
                return Err(format!("'{inner}' cannot be locked"));
            };
            let mut locked = vec![0xf0];
            locked.extend(bytes);
            let fixups = fixups
                .into_iter()
                .map(|fixup| LocalFixup {
                    offset: fixup.offset + 1,
                    ..fixup
                })
                .collect();
            return Ok(Encoded::Fixed(locked, fixups));
        }
        let mut decorations = Decorations::default();
        let operands = operands
            .iter()
            .enumerate()
            .map(|(i, text)| {
                let before = decorations;
                let text = strip_decorations(text, &mut decorations)?;
                if i > 0 && decorations != before {
                    return Err(format!(
                        "only the first operand may be masked in '{mnemonic}'"
                    ));
                }
                parse_operand(text)
            })
            .collect::<Result<Vec<_>, _>>()?;
        if decorations.zero && decorations.mask == 0 {
            return Err(format!("'{mnemonic}' cannot zero without a mask"));
        }
        if decorations != Decorations::default() && !mnemonic.starts_with('v') {
            return Err(format!("'{mnemonic}' cannot be masked"));
        }
        encode(mnemonic, &operands, decorations)
    }
}

/// The opmask and zeroing written after an AVX-512 instruction's first operand, as in
/// `vmovupd zmm3{k1}{z}, ...` or `vmovupd ZMMWORD PTR [rax]{k1}, zmm3`: `{k1}` selects the
/// elements written, and `{z}` zeroes the others rather than leaving them.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Decorations {
    /// The opmask register, 1 to 7, or 0 for none.
    mask: u8,
    zero: bool,
}

/// Removes the decorations at the end of an operand, adding them to `decorations`, and returns
/// the operand without them.
///
/// For example, `zmm3{k1}{z}` gives `zmm3` and sets `mask` to 1 and `zero`.
fn strip_decorations<'t>(text: &'t str, decorations: &mut Decorations) -> Result<&'t str, String> {
    let mut rest = text.trim_end();
    while let Some(inner) = rest.strip_suffix('}') {
        let open = inner
            .rfind('{')
            .ok_or_else(|| format!("bad operand '{text}'"))?;
        let decoration = &inner[open + 1..];
        match decoration.strip_prefix('k').map(str::parse::<u8>) {
            _ if decoration == "z" && !decorations.zero => decorations.zero = true,
            Some(Ok(mask @ 1..=7)) if decorations.mask == 0 => decorations.mask = mask,
            _ => return Err(format!("bad decoration '{{{decoration}}}' in '{text}'")),
        }
        rest = inner[..open].trim_end();
    }
    Ok(rest)
}

/// Which register file a register belongs to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    General,
    /// `ah`, `ch`, `dh`, or `bh`, which no instruction with a REX prefix can name.
    HighByte,
    /// A vector register: `xmm0`-`xmm15`, `ymm0`-`ymm15` with a size of 32, or `zmm0`-`zmm15`
    /// with a size of 64.
    Xmm,
    /// An AVX-512 opmask register, `k0`-`k7`, which selects the elements an instruction writes.
    Mask,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Reg {
    num: u8,
    /// The size in bytes: 16 for `xmm` registers, 32 for `ymm`, and 64 for `zmm`.
    size: u8,
    kind: Kind,
}

impl Reg {
    /// Whether the register is a general one, including `ah` and the like.
    fn is_general(self) -> bool {
        matches!(self.kind, Kind::General | Kind::HighByte)
    }

    /// Whether naming the register needs a REX prefix even when no REX bit is set, as `sil`
    /// does.
    fn needs_rex(self) -> bool {
        self.kind == Kind::General && self.size == 1 && (4..8).contains(&self.num)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Mem {
    /// The size from `QWORD PTR` and the like, if written.
    size: Option<u8>,
    base: Option<u8>,
    /// The index register and its scale.
    index: Option<(u8, u8)>,
    disp: i64,
    /// The label of a `[rip + label]` operand.
    rip: Option<String>,
    /// The segment override prefix of a `gs:[...]` or `fs:[...]` operand, which reaches the
    /// running thread's own block, such as Windows' thread environment block.
    segment: Option<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Operand {
    Reg(Reg),
    Imm(i64),
    Mem(Mem),
    Label(String),
    /// An x87 stack register, `st(i)`.
    St(u8),
}

/// Returns the register `name` names, such as a 64-bit general register 0 for `rax`.
fn register(name: &str) -> Option<Reg> {
    const R64: [&str; 8] = ["rax", "rcx", "rdx", "rbx", "rsp", "rbp", "rsi", "rdi"];
    const R32: [&str; 8] = ["eax", "ecx", "edx", "ebx", "esp", "ebp", "esi", "edi"];
    const R16: [&str; 8] = ["ax", "cx", "dx", "bx", "sp", "bp", "si", "di"];
    const R8: [&str; 8] = ["al", "cl", "dl", "bl", "spl", "bpl", "sil", "dil"];
    const HIGH: [&str; 4] = ["ah", "ch", "dh", "bh"];
    let general = |num: usize, size| {
        Some(Reg {
            num: num as u8,
            size,
            kind: Kind::General,
        })
    };
    for (names, size) in [(R64, 8), (R32, 4), (R16, 2), (R8, 1)] {
        if let Some(num) = names.iter().position(|n| *n == name) {
            return general(num, size);
        }
    }
    if let Some(num) = HIGH.iter().position(|n| *n == name) {
        return Some(Reg {
            num: num as u8 + 4,
            size: 1,
            kind: Kind::HighByte,
        });
    }
    if let Some(num) = name.strip_prefix('k') {
        let num: u8 = num.parse().ok().filter(|n| *n < 8)?;
        return Some(Reg {
            num,
            size: 8,
            kind: Kind::Mask,
        });
    }
    for (prefix, size) in [("xmm", 16), ("ymm", 32), ("zmm", 64)] {
        if let Some(num) = name.strip_prefix(prefix) {
            let num: u8 = num.parse().ok().filter(|n| *n < 16)?;
            return Some(Reg {
                num,
                size,
                kind: Kind::Xmm,
            });
        }
    }
    let rest = name.strip_prefix('r')?;
    let digits = rest.trim_end_matches(['d', 'w', 'b']);
    let num: u8 = digits.parse().ok().filter(|n| (8..16).contains(n))?;
    let size = match &rest[digits.len()..] {
        "" => 8,
        "d" => 4,
        "w" => 2,
        "b" => 1,
        _ => return None,
    };
    general(num as usize, size)
}

fn parse_operand(text: &str) -> Result<Operand, String> {
    if let Some(reg) = register(text) {
        return Ok(Operand::Reg(reg));
    }
    if text == "st" {
        return Ok(Operand::St(0));
    }
    if let Some(inner) = text
        .strip_prefix("st(")
        .and_then(|rest| rest.strip_suffix(')'))
    {
        let i: u8 = inner
            .parse()
            .ok()
            .filter(|i| *i < 8)
            .ok_or_else(|| format!("bad register '{text}'"))?;
        return Ok(Operand::St(i));
    }
    if let Some(value) = parse_sum(text) {
        return Ok(Operand::Imm(value));
    }
    if text.contains('[') {
        return parse_memory(text).map(Operand::Mem);
    }
    if is_symbol(text) {
        return Ok(Operand::Label(text.to_string()));
    }
    Err(format!("bad operand '{text}'"))
}

/// Parses an operand such as `QWORD PTR [rbp - 8 + rcx * 8]` or `[rip + stone.live]`.
fn parse_memory(text: &str) -> Result<Mem, String> {
    let bad = || format!("bad memory operand '{text}'");
    let open = text.find('[').ok_or_else(bad)?;
    let inner = text[open + 1..].strip_suffix(']').ok_or_else(bad)?;
    let before = text[..open].trim().to_ascii_lowercase();
    let (before, segment) = match before.strip_suffix("gs:") {
        Some(rest) => (rest.trim().to_string(), Some(0x65)),
        None => match before.strip_suffix("fs:") {
            Some(rest) => (rest.trim().to_string(), Some(0x64)),
            None => (before, None),
        },
    };
    let size = match before.as_str() {
        "" => None,
        "byte ptr" => Some(1),
        "word ptr" => Some(2),
        "dword ptr" => Some(4),
        "qword ptr" => Some(8),
        "xmmword ptr" => Some(16),
        "ymmword ptr" => Some(32),
        "zmmword ptr" => Some(64),
        _ => return Err(bad()),
    };
    let mut mem = Mem {
        size,
        base: None,
        index: None,
        disp: 0,
        rip: None,
        segment,
    };
    let mut rip = false;
    // split into signed terms, such as `rbp`, `-8`, and `rcx * 8`
    let mut terms = Vec::new();
    let mut negative = false;
    let mut start = 0;
    for (i, c) in inner.char_indices() {
        if c == '+' || c == '-' {
            terms.push((negative, inner[start..i].trim()));
            negative = c == '-';
            start = i + 1;
        }
    }
    terms.push((negative, inner[start..].trim()));
    for (i, (negative, term)) in terms.into_iter().enumerate() {
        if term.is_empty() {
            if i == 0 && !negative {
                continue;
            }
            return Err(bad());
        }
        if let Some((reg, scale)) = term.split_once('*') {
            let reg = register(reg.trim()).filter(|r| r.size == 8 && r.kind == Kind::General);
            let scale = parse_int(scale.trim()).filter(|s| [1, 2, 4, 8].contains(s));
            match (reg, scale, negative, mem.index) {
                (Some(reg), Some(scale), false, None) => {
                    mem.index = Some((reg.num, scale as u8));
                }
                _ => return Err(bad()),
            }
        } else if term == "rip" && !negative {
            rip = true;
        } else if let Some(reg) = register(term) {
            if reg.size != 8 || reg.kind != Kind::General || negative {
                return Err(bad());
            }
            if mem.base.is_none() {
                mem.base = Some(reg.num);
            } else if mem.index.is_none() {
                mem.index = Some((reg.num, 1));
            } else {
                return Err(bad());
            }
        } else if let Some(value) = parse_int(term) {
            mem.disp = if negative {
                mem.disp.wrapping_sub(value)
            } else {
                mem.disp.wrapping_add(value)
            };
        } else if is_symbol(term) && !negative && mem.rip.is_none() {
            mem.rip = Some(term.to_string());
        } else {
            return Err(bad());
        }
    }
    if mem.index.is_some_and(|(index, _)| index == 4) {
        return Err(format!("rsp cannot be an index in '{text}'"));
    }
    match (rip, &mem.rip) {
        (true, Some(_)) if mem.base.is_none() && mem.index.is_none() => {}
        (false, None) => {}
        _ => return Err(bad()),
    }
    if i32::try_from(mem.disp).is_err() {
        return Err(bad());
    }
    Ok(mem)
}

/// The register or memory operand of a ModRM byte.
enum Rm<'a> {
    Reg(Reg),
    Mem(&'a Mem),
}

/// The fields of a VEX prefix besides the REX bits it carries.
#[derive(Clone, Copy)]
struct Vex {
    /// The implied mandatory prefix: 0 for none, 1 for `66`, 2 for `f3`, 3 for `f2`.
    pp: u8,
    /// The implied opcode map: 1 for `0f`, 2 for `0f 38`, 3 for `0f 3a`.
    map: u8,
    /// Whether the instruction works on 256 bits (`ymm`) rather than 128.
    long: bool,
    /// The extra source register, or 0 when there is none.
    vvvv: u8,
}

/// The fields of an EVEX prefix besides the REX bits and W it carries. Every EVEX instruction
/// here works on 512 bits (`zmm`), on registers numbered below 16, and broadcasts nothing.
#[derive(Clone, Copy)]
struct Evex {
    /// The implied mandatory prefix, as in [`Vex`].
    pp: u8,
    /// The implied opcode map, as in [`Vex`].
    map: u8,
    /// The extra source register, or 0 when there is none.
    vvvv: u8,
    decorations: Decorations,
}

/// The bytes one unit of an EVEX instruction's displacement stands for, which is the size of
/// the memory it reads or writes: a whole `zmm` register for every form here. A displacement
/// that is a multiple of it shrinks to one byte, the multiple, as in `[rax + 128]`'s `02`.
const EVEX_DISP_UNIT: i64 = 64;

/// An instruction under construction: prefixes, REX bits, opcode, ModRM operands, and an
/// immediate, assembled in that order by [`Inst::finish`]. With a [`Vex`] or an [`Evex`], a VEX
/// or EVEX prefix takes the place of the prefixes and the REX prefix.
#[derive(Default)]
struct Inst<'a> {
    /// Mandatory and operand-size prefixes, which go before any REX prefix.
    prefixes: Vec<u8>,
    vex: Option<Vex>,
    evex: Option<Evex>,
    w: bool,
    /// The REX.B bit for an opcode that holds its register in its low three bits.
    opcode_b: bool,
    /// Whether a byte register such as `sil` needs a REX prefix.
    force_rex: bool,
    /// Whether a register such as `ah` rules out a REX prefix.
    forbid_rex: bool,
    opcode: Vec<u8>,
    modrm: Option<(u8, Rm<'a>)>,
    imm: Vec<u8>,
}

impl<'a> Inst<'a> {
    fn new(opcode: &[u8]) -> Self {
        Inst {
            opcode: opcode.to_vec(),
            ..Default::default()
        }
    }

    /// Sets the operand size: `0x66` for 2 bytes, REX.W for 8.
    fn size(mut self, size: u8) -> Self {
        match size {
            2 => self.prefixes.push(0x66),
            8 => self.w = true,
            _ => {}
        }
        self
    }

    fn prefix(mut self, prefix: u8) -> Self {
        self.prefixes.push(prefix);
        self
    }

    fn w(mut self, w: bool) -> Self {
        self.w = w;
        self
    }

    /// Makes the instruction a VEX one.
    fn vex(mut self, vex: Vex) -> Self {
        self.vex = Some(vex);
        self
    }

    /// Makes the instruction an EVEX one.
    fn evex(mut self, evex: Evex) -> Self {
        self.evex = Some(evex);
        self
    }

    fn note(&mut self, reg: Reg) {
        self.force_rex |= reg.needs_rex();
        self.forbid_rex |= reg.kind == Kind::HighByte;
    }

    /// Sets the ModRM byte's `reg` field to a register.
    fn reg(mut self, reg: Reg, rm: Rm<'a>) -> Self {
        self.note(reg);
        if let Rm::Reg(r) = rm {
            self.note(r);
        }
        self.modrm = Some((reg.num, rm));
        self
    }

    /// Sets the ModRM byte's `reg` field to an opcode extension, as in `83 /0`.
    fn ext(mut self, ext: u8, rm: Rm<'a>) -> Self {
        if let Rm::Reg(r) = rm {
            self.note(r);
        }
        self.modrm = Some((ext, rm));
        self
    }

    /// Adds a register to the opcode's low three bits, as in `50+r`.
    fn plus(mut self, reg: Reg) -> Self {
        self.note(reg);
        *self.opcode.last_mut().unwrap() += reg.num & 7;
        self.opcode_b = reg.num >= 8;
        self
    }

    fn imm(mut self, value: i64, size: usize) -> Self {
        self.imm = value.to_le_bytes()[..size].to_vec();
        self
    }

    fn finish(self) -> Result<Encoded, String> {
        let mut bytes = Vec::new();
        // a segment override comes first, as GNU as writes it
        if let Some((
            _,
            Rm::Mem(Mem {
                segment: Some(segment),
                ..
            }),
        )) = &self.modrm
        {
            bytes.push(*segment);
        }
        bytes.extend_from_slice(&self.prefixes);
        let mut rex = 0x40 | if self.w { 8 } else { 0 };
        if self.opcode_b {
            rex |= 1;
        }
        let mut fixups = Vec::new();
        let mut modrm = Vec::new();
        if let Some((reg, rm)) = &self.modrm {
            rex |= (reg >> 3 & 1) << 2;
            match rm {
                Rm::Reg(r) => {
                    rex |= r.num >> 3 & 1;
                    modrm.push(0xc0 | (reg & 7) << 3 | (r.num & 7));
                }
                Rm::Mem(mem) => {
                    if let Some(base) = mem.base {
                        rex |= base >> 3 & 1;
                    }
                    if let Some((index, _)) = mem.index {
                        rex |= (index >> 3 & 1) << 1;
                    }
                    if let Some(label) = &mem.rip {
                        modrm.push((reg & 7) << 3 | 0b101);
                        fixups.push((modrm.len(), label.clone(), mem.disp));
                        modrm.extend_from_slice(&[0; 4]);
                    } else {
                        let unit = if self.evex.is_some() {
                            EVEX_DISP_UNIT
                        } else {
                            1
                        };
                        encode_memory(*reg, mem, unit, &mut modrm);
                    }
                }
            }
        }
        if let Some(evex) = self.evex {
            // R, X, B, R', V', and vvvv are stored inverted; R' and V' extend registers past 15,
            // which nothing here names, and the last byte holds zeroing, the length (512 bits),
            // and the opmask
            let (r, x, b) = (rex >> 2 & 1, rex >> 1 & 1, rex & 1);
            let Decorations { mask, zero } = evex.decorations;
            bytes.extend_from_slice(&[
                0x62,
                (r ^ 1) << 7 | (x ^ 1) << 6 | (b ^ 1) << 5 | 1 << 4 | evex.map,
                u8::from(self.w) << 7 | (!evex.vvvv & 15) << 3 | 1 << 2 | evex.pp,
                u8::from(zero) << 7 | 0b10 << 5 | 1 << 3 | mask,
            ]);
        } else if let Some(vex) = self.vex {
            // R, X, and B are stored inverted, as is vvvv; GNU as takes the short form whenever
            // it can say everything
            let (r, x, b) = (rex >> 2 & 1, rex >> 1 & 1, rex & 1);
            let tail = (!vex.vvvv & 15) << 3 | u8::from(vex.long) << 2 | vex.pp;
            if x == 0 && b == 0 && !self.w && vex.map == 1 {
                bytes.extend_from_slice(&[0xc5, (r ^ 1) << 7 | tail]);
            } else {
                bytes.extend_from_slice(&[
                    0xc4,
                    (r ^ 1) << 7 | (x ^ 1) << 6 | (b ^ 1) << 5 | vex.map,
                    u8::from(self.w) << 7 | tail,
                ]);
            }
        } else if rex != 0x40 || self.force_rex {
            if self.forbid_rex {
                return Err("ah, bh, ch, and dh cannot be used here".to_string());
            }
            bytes.push(rex);
        }
        bytes.extend_from_slice(&self.opcode);
        let start = bytes.len();
        bytes.extend_from_slice(&modrm);
        let fixups = fixups
            .into_iter()
            .map(|(offset, symbol, disp)| LocalFixup {
                offset: start + offset,
                kind: FixupKind::X64Rel32,
                symbol,
                // the displacement counts from the end of the instruction
                addend: disp - 4 - self.imm.len() as i64,
            })
            .collect();
        bytes.extend_from_slice(&self.imm);
        Ok(Encoded::Fixed(bytes, fixups))
    }
}

/// Writes the ModRM byte, any SIB byte, and any displacement for a memory operand that is not
/// `rip`-relative, with a one-byte displacement counting in `unit`s (1, or [`EVEX_DISP_UNIT`]
/// for an EVEX instruction).
fn encode_memory(reg: u8, mem: &Mem, unit: i64, out: &mut Vec<u8>) {
    let reg = (reg & 7) << 3;
    let scale = |s: u8| match s {
        1 => 0,
        2 => 1,
        4 => 2,
        _ => 3,
    };
    let disp = mem.disp;
    let Some(base) = mem.base else {
        // no base: a 32-bit displacement stands in for it
        let sib = match mem.index {
            Some((index, s)) => scale(s) << 6 | (index & 7) << 3 | 0b101,
            None => 0x25,
        };
        out.extend_from_slice(&[reg | 0b100, sib]);
        out.extend_from_slice(&(disp as i32).to_le_bytes());
        return;
    };
    // rbp and r13 have no form without a displacement
    let short = (disp % unit == 0)
        .then(|| i8::try_from(disp / unit).ok())
        .flatten();
    let mode = if disp == 0 && base & 7 != 5 {
        0b00
    } else if short.is_some() {
        0b01
    } else {
        0b10
    };
    match mem.index {
        Some((index, s)) => {
            out.push(mode << 6 | reg | 0b100);
            out.push(scale(s) << 6 | (index & 7) << 3 | (base & 7));
        }
        None if base & 7 == 4 => {
            out.push(mode << 6 | reg | 0b100);
            out.push(0x24);
        }
        None => out.push(mode << 6 | reg | (base & 7)),
    }
    match (mode, short) {
        (0b01, Some(short)) => out.push(short as u8),
        (0b10, _) => out.extend_from_slice(&(disp as i32).to_le_bytes()),
        _ => {}
    }
}

/// Returns the condition code of a `jcc`, `setcc`, or `cmovcc` suffix, such as 4 for `e`.
fn condition(suffix: &str) -> Option<u8> {
    Some(match suffix {
        "o" => 0,
        "no" => 1,
        "b" | "c" | "nae" => 2,
        "ae" | "nb" | "nc" => 3,
        "e" | "z" => 4,
        "ne" | "nz" => 5,
        "be" | "na" => 6,
        "a" | "nbe" => 7,
        "s" => 8,
        "ns" => 9,
        "p" | "pe" => 10,
        "np" | "po" => 11,
        "l" | "nge" => 12,
        "ge" | "nl" => 13,
        "le" | "ng" => 14,
        "g" | "nle" => 15,
        _ => return None,
    })
}

/// Returns the size of an operand the instruction applies to, from a register or a memory
/// operand's `PTR`.
fn size_of(operand: &Operand) -> Option<u8> {
    match operand {
        Operand::Reg(reg) => Some(reg.size),
        Operand::Mem(mem) => mem.size,
        _ => None,
    }
}

/// Returns an operand as the ModRM `rm` field, if it can be one.
fn rm(operand: &Operand) -> Option<Rm<'_>> {
    match operand {
        Operand::Reg(reg) if reg.is_general() => Some(Rm::Reg(*reg)),
        Operand::Mem(mem) => Some(Rm::Mem(mem)),
        _ => None,
    }
}

/// Like [`rm`], but also accepts an `xmm` register.
fn xmm_rm(operand: &Operand) -> Option<Rm<'_>> {
    match operand {
        Operand::Reg(reg) => Some(Rm::Reg(*reg)),
        Operand::Mem(mem) => Some(Rm::Mem(mem)),
        _ => None,
    }
}

fn gpr(operand: &Operand) -> Option<Reg> {
    match operand {
        Operand::Reg(reg) if reg.is_general() => Some(*reg),
        _ => None,
    }
}

fn xmm(operand: &Operand) -> Option<Reg> {
    match operand {
        Operand::Reg(reg) if reg.kind == Kind::Xmm => Some(*reg),
        _ => None,
    }
}

/// Truncates an immediate to the operand size the way GNU as reads it, so `0xffffffff` in a
/// 32-bit instruction is -1 and fits in a signed byte. Returns `None` if it does not fit.
fn immediate(value: i64, size: u8) -> Option<i64> {
    match size {
        1 => (-128..=255).contains(&value).then_some(value as i8 as i64),
        2 => (-32768..=65535)
            .contains(&value)
            .then_some(value as i16 as i64),
        4 => (i32::MIN as i64..=u32::MAX as i64)
            .contains(&value)
            .then_some(value as i32 as i64),
        _ => i32::try_from(value).is_ok().then_some(value),
    }
}

/// Returns how many bytes an immediate takes in an instruction of `size` that has no 64-bit
/// immediate form.
fn imm_len(size: u8) -> usize {
    match size {
        1 => 1,
        2 => 2,
        _ => 4,
    }
}

fn fits_i8(value: i64) -> bool {
    i8::try_from(value).is_ok()
}

/// The arithmetic instructions that share one encoding pattern, with the opcode extension
/// each uses in the `83 /n` form.
const ARITHMETIC: [(&str, u8); 8] = [
    ("add", 0),
    ("or", 1),
    ("adc", 2),
    ("sbb", 3),
    ("and", 4),
    ("sub", 5),
    ("xor", 6),
    ("cmp", 7),
];

/// The instructions the `lock` prefix may make atomic, which the runtime uses on reference
/// counts that threads share.
const LOCKABLE: [&str; 5] = ["inc", "dec", "add", "xadd", "cmpxchg"];

/// Instructions on one register or memory operand, with their opcode for bytes, their opcode
/// otherwise, and their extension.
const UNARY: [(&str, u8, u8, u8); 8] = [
    ("inc", 0xfe, 0xff, 0),
    ("dec", 0xfe, 0xff, 1),
    ("not", 0xf6, 0xf7, 2),
    ("neg", 0xf6, 0xf7, 3),
    ("mul", 0xf6, 0xf7, 4),
    ("imul", 0xf6, 0xf7, 5),
    ("div", 0xf6, 0xf7, 6),
    ("idiv", 0xf6, 0xf7, 7),
];

/// SSE instructions written `op xmm, xmm/mem`, with their prefix and opcode: scalar doubles, then
/// packed doubles and quadwords.
const SSE: [(&str, u8, u8); 25] = [
    ("addsd", 0xf2, 0x58),
    ("mulsd", 0xf2, 0x59),
    ("subsd", 0xf2, 0x5c),
    ("divsd", 0xf2, 0x5e),
    ("sqrtsd", 0xf2, 0x51),
    ("ucomisd", 0x66, 0x2e),
    ("xorpd", 0x66, 0x57),
    ("andpd", 0x66, 0x54),
    // the load form, which is the only one the backends emit
    ("movsd", 0xf2, 0x10),
    ("movapd", 0x66, 0x28),
    ("addpd", 0x66, 0x58),
    ("mulpd", 0x66, 0x59),
    ("subpd", 0x66, 0x5c),
    ("divpd", 0x66, 0x5e),
    ("paddq", 0x66, 0xd4),
    ("psubq", 0x66, 0xfb),
    ("pxor", 0x66, 0xef),
    ("pand", 0x66, 0xdb),
    ("por", 0x66, 0xeb),
    ("punpcklqdq", 0x66, 0x6c),
    ("pcmpeqb", 0x66, 0x74),
    ("psadbw", 0x66, 0xf6),
    ("sqrtpd", 0x66, 0x51),
    ("unpcklpd", 0x66, 0x14),
    ("unpckhpd", 0x66, 0x15),
];

fn encode(
    mnemonic: &str,
    operands: &[Operand],
    decorations: Decorations,
) -> Result<Encoded, String> {
    use Operand::*;
    let bad = || {
        Err(format!(
            "'{mnemonic}' cannot take these operands ({} given)",
            operands.len()
        ))
    };
    let mismatch = || Err(format!("operand sizes of '{mnemonic}' do not match"));
    let unknown = || Err(format!("unknown instruction '{mnemonic}'"));

    if mnemonic.starts_with('v') {
        return avx(mnemonic, operands, decorations);
    }
    if let Some(encoded) = vex_scalar(mnemonic, operands) {
        return encoded;
    }
    let wide = |operand: &Operand| match operand {
        Reg(reg) => reg.size >= 32 || reg.kind == Kind::Mask,
        Mem(mem) => mem.size.is_some_and(|size| size >= 32),
        _ => false,
    };
    if operands.iter().any(wide) {
        // only VEX and EVEX instructions name ymm, zmm, and opmask registers
        return if is_known(mnemonic) { bad() } else { unknown() };
    }

    if let Some(&(_, ext)) = ARITHMETIC.iter().find(|(name, _)| *name == mnemonic) {
        let [dst, src] = operands else { return bad() };
        let base = ext * 8;
        return match (dst, src) {
            (Reg(_) | Mem(_), Reg(src)) if src.kind != Kind::Xmm => {
                let Some(dst_rm) = rm(dst) else { return bad() };
                if size_of(dst).is_some_and(|size| size != src.size) {
                    return mismatch();
                }
                let opcode = if src.size == 1 { base } else { base + 1 };
                Inst::new(&[opcode])
                    .size(src.size)
                    .reg(*src, dst_rm)
                    .finish()
            }
            (Reg(dst), Mem(mem)) if dst.kind != Kind::Xmm => {
                if mem.size.is_some_and(|size| size != dst.size) {
                    return mismatch();
                }
                let opcode = if dst.size == 1 { base + 2 } else { base + 3 };
                Inst::new(&[opcode])
                    .size(dst.size)
                    .reg(*dst, Rm::Mem(mem))
                    .finish()
            }
            (Reg(_) | Mem(_), Imm(value)) => {
                let (Some(size), Some(dst_rm)) = (size_of(dst), rm(dst)) else {
                    return bad();
                };
                let Some(value) = immediate(*value, size) else {
                    return Err(format!("immediate {value} is out of range"));
                };
                let accumulator = matches!(dst, Reg(r) if r.num == 0 && r.kind == Kind::General);
                if size == 1 {
                    if accumulator {
                        Inst::new(&[base + 4]).imm(value, 1).finish()
                    } else {
                        Inst::new(&[0x80]).ext(ext, dst_rm).imm(value, 1).finish()
                    }
                } else if fits_i8(value) {
                    Inst::new(&[0x83])
                        .size(size)
                        .ext(ext, dst_rm)
                        .imm(value, 1)
                        .finish()
                } else if accumulator {
                    Inst::new(&[base + 5])
                        .size(size)
                        .imm(value, imm_len(size))
                        .finish()
                } else {
                    Inst::new(&[0x81])
                        .size(size)
                        .ext(ext, dst_rm)
                        .imm(value, imm_len(size))
                        .finish()
                }
            }
            _ => bad(),
        };
    }

    if let Some(&(_, byte_op, op, ext)) = UNARY.iter().find(|(name, ..)| *name == mnemonic)
        && operands.len() == 1
    {
        let (Some(size), Some(target)) = (size_of(&operands[0]), rm(&operands[0])) else {
            return bad();
        };
        let opcode = if size == 1 { byte_op } else { op };
        return Inst::new(&[opcode]).size(size).ext(ext, target).finish();
    }

    match (mnemonic, operands) {
        ("movupd", [Reg(dst), src]) if dst.kind == Kind::Xmm => {
            let Some(src) = xmm_rm(src) else { return bad() };
            return Inst::new(&[0x0f, 0x10])
                .prefix(0x66)
                .reg(*dst, src)
                .finish();
        }
        ("movupd", [Mem(mem), Reg(src)]) if src.kind == Kind::Xmm => {
            return Inst::new(&[0x0f, 0x11])
                .prefix(0x66)
                .reg(*src, Rm::Mem(mem))
                .finish();
        }
        ("cmppd", [Reg(dst), src, Imm(predicate)]) if dst.kind == Kind::Xmm => {
            let Some(src) = xmm_rm(src) else { return bad() };
            return Inst::new(&[0x0f, 0xc2])
                .prefix(0x66)
                .reg(*dst, src)
                .imm(*predicate, 1)
                .finish();
        }
        ("movmskpd", [Reg(dst), Reg(src)]) if dst.size == 4 && src.kind == Kind::Xmm => {
            return Inst::new(&[0x0f, 0x50])
                .prefix(0x66)
                .reg(*dst, Rm::Reg(*src))
                .finish();
        }
        ("pmovmskb", [Reg(dst), Reg(src)]) if dst.size == 4 && src.kind == Kind::Xmm => {
            return Inst::new(&[0x0f, 0xd7])
                .prefix(0x66)
                .reg(*dst, Rm::Reg(*src))
                .finish();
        }
        _ => {}
    }

    if let Some(&(_, prefix, opcode)) = SSE.iter().find(|(name, ..)| *name == mnemonic) {
        let [Reg(dst), src] = operands else {
            return bad();
        };
        let Some(src) = xmm_rm(src).filter(|_| dst.kind == Kind::Xmm) else {
            return bad();
        };
        return Inst::new(&[0x0f, opcode])
            .prefix(prefix)
            .reg(*dst, src)
            .finish();
    }

    if let Some(cc) = mnemonic.strip_prefix('j').and_then(condition) {
        let [Label(target)] = operands else {
            return bad();
        };
        return Ok(Encoded::Branch {
            short: 0x70 + cc,
            long: vec![0x0f, 0x80 + cc],
            target: target.clone(),
        });
    }
    if let Some(cc) = mnemonic.strip_prefix("set").and_then(condition) {
        let [target] = operands else { return bad() };
        let (Some(1), Some(target)) = (size_of(target), rm(target)) else {
            return bad();
        };
        return Inst::new(&[0x0f, 0x90 + cc]).ext(0, target).finish();
    }
    if let Some(cc) = mnemonic.strip_prefix("cmov").and_then(condition) {
        let [Reg(dst), src] = operands else {
            return bad();
        };
        let Some(src) = rm(src) else { return bad() };
        return Inst::new(&[0x0f, 0x40 + cc])
            .size(dst.size)
            .reg(*dst, src)
            .finish();
    }

    match (mnemonic, operands) {
        ("mov", [dst, src]) => mov(dst, src),
        ("movabs", [Reg(dst), Imm(value)]) if dst.size == 8 => Inst::new(&[0xb8])
            .w(true)
            .plus(*dst)
            .imm(*value, 8)
            .finish(),
        ("lea", [Reg(dst), Mem(mem)]) if dst.size >= 4 => Inst::new(&[0x8d])
            .size(dst.size)
            .reg(*dst, Rm::Mem(mem))
            .finish(),
        ("movzx", [Reg(dst), src]) => {
            let (Some(from), Some(src)) = (size_of(src), rm(src)) else {
                return bad();
            };
            let opcode = match from {
                1 => 0xb6,
                2 => 0xb7,
                _ => return bad(),
            };
            Inst::new(&[0x0f, opcode])
                .size(dst.size)
                .reg(*dst, src)
                .finish()
        }
        ("movsxd", [Reg(dst), src]) if dst.size == 8 && size_of(src) == Some(4) => {
            let Some(src) = rm(src) else { return bad() };
            Inst::new(&[0x63]).w(true).reg(*dst, src).finish()
        }
        ("push", [Reg(reg)]) if reg.size == 8 => Inst::new(&[0x50]).plus(*reg).finish(),
        ("push", [Mem(mem)]) if mem.size == Some(8) => {
            Inst::new(&[0xff]).ext(6, Rm::Mem(mem)).finish()
        }
        ("push", [Imm(value)]) if fits_i8(*value) => Inst::new(&[0x6a]).imm(*value, 1).finish(),
        ("push", [Imm(value)]) if i32::try_from(*value).is_ok() => {
            Inst::new(&[0x68]).imm(*value, 4).finish()
        }
        ("pop", [Reg(reg)]) if reg.size == 8 => Inst::new(&[0x58]).plus(*reg).finish(),
        ("call", [Reg(reg)]) if reg.size == 8 => Inst::new(&[0xff]).ext(2, Rm::Reg(*reg)).finish(),
        ("call", [Label(target)]) => Ok(Encoded::Fixed(
            vec![0xe8, 0, 0, 0, 0],
            vec![LocalFixup {
                offset: 1,
                kind: FixupKind::X64Rel32,
                symbol: target.clone(),
                addend: -4,
            }],
        )),
        ("jmp", [Label(target)]) => Ok(Encoded::Branch {
            short: 0xeb,
            long: vec![0xe9],
            target: target.clone(),
        }),
        ("test", [dst, Reg(src)]) if src.kind != Kind::Xmm => {
            let Some(dst_rm) = rm(dst) else { return bad() };
            if size_of(dst).is_some_and(|size| size != src.size) {
                return mismatch();
            }
            let opcode = if src.size == 1 { 0x84 } else { 0x85 };
            Inst::new(&[opcode])
                .size(src.size)
                .reg(*src, dst_rm)
                .finish()
        }
        ("test", [dst, Imm(value)]) => {
            let (Some(size), Some(dst_rm)) = (size_of(dst), rm(dst)) else {
                return bad();
            };
            let Some(value) = immediate(*value, size) else {
                return Err(format!("immediate {value} is out of range"));
            };
            let accumulator = matches!(dst, Reg(r) if r.num == 0 && r.kind == Kind::General);
            match (size, accumulator) {
                (1, true) => Inst::new(&[0xa8]).imm(value, 1).finish(),
                (1, false) => Inst::new(&[0xf6]).ext(0, dst_rm).imm(value, 1).finish(),
                (_, true) => Inst::new(&[0xa9])
                    .size(size)
                    .imm(value, imm_len(size))
                    .finish(),
                (_, false) => Inst::new(&[0xf7])
                    .size(size)
                    .ext(0, dst_rm)
                    .imm(value, imm_len(size))
                    .finish(),
            }
        }
        ("imul", [Reg(dst), src]) => {
            let Some(src) = rm(src) else { return bad() };
            Inst::new(&[0x0f, 0xaf])
                .size(dst.size)
                .reg(*dst, src)
                .finish()
        }
        ("imul", [Reg(dst), src, Imm(value)]) => {
            let Some(src) = rm(src) else { return bad() };
            let Some(value) = immediate(*value, dst.size) else {
                return Err(format!("immediate {value} is out of range"));
            };
            if fits_i8(value) {
                Inst::new(&[0x6b])
                    .size(dst.size)
                    .reg(*dst, src)
                    .imm(value, 1)
                    .finish()
            } else {
                Inst::new(&[0x69])
                    .size(dst.size)
                    .reg(*dst, src)
                    .imm(value, imm_len(dst.size))
                    .finish()
            }
        }
        ("shl" | "sal" | "shr" | "sar" | "rol", [dst, count]) => {
            let ext = match mnemonic {
                "rol" => 0,
                "shr" => 5,
                "sar" => 7,
                _ => 4,
            };
            let (Some(size), Some(dst)) = (size_of(dst), rm(dst)) else {
                return bad();
            };
            let byte = size == 1;
            match count {
                Imm(1) => Inst::new(&[if byte { 0xd0 } else { 0xd1 }])
                    .size(size)
                    .ext(ext, dst)
                    .finish(),
                Imm(n) if (0..256).contains(n) => Inst::new(&[if byte { 0xc0 } else { 0xc1 }])
                    .size(size)
                    .ext(ext, dst)
                    .imm(*n, 1)
                    .finish(),
                Reg(count) if is_cl(*count) => Inst::new(&[if byte { 0xd2 } else { 0xd3 }])
                    .size(size)
                    .ext(ext, dst)
                    .finish(),
                _ => bad(),
            }
        }
        ("shld", [dst, Reg(src), count]) => {
            let Some(dst) = rm(dst) else { return bad() };
            match count {
                Reg(count) if is_cl(*count) => Inst::new(&[0x0f, 0xa5])
                    .size(src.size)
                    .reg(*src, dst)
                    .finish(),
                Imm(n) if (0..256).contains(n) => Inst::new(&[0x0f, 0xa4])
                    .size(src.size)
                    .reg(*src, dst)
                    .imm(*n, 1)
                    .finish(),
                _ => bad(),
            }
        }
        // LZCNT and BMI1, which count from the other end and give 64 for 0
        ("lzcnt" | "tzcnt", [Reg(dst), src]) if dst.kind == Kind::General && dst.size >= 4 => {
            let Some(src) = rm(src).filter(|_| size_of(&operands[1]) == Some(dst.size)) else {
                return bad();
            };
            let opcode = if mnemonic == "lzcnt" { 0xbd } else { 0xbc };
            Inst::new(&[0x0f, opcode])
                .prefix(0xf3)
                .w(dst.size == 8)
                .reg(*dst, src)
                .finish()
        }
        ("bsr" | "bsf", [Reg(dst), src]) => {
            let Some(src) = rm(src) else { return bad() };
            let opcode = if mnemonic == "bsr" { 0xbd } else { 0xbc };
            Inst::new(&[0x0f, opcode])
                .size(dst.size)
                .reg(*dst, src)
                .finish()
        }
        ("bt" | "bts" | "btr" | "btc", [dst, Imm(bit)]) if (0..256).contains(bit) => {
            let ext = match mnemonic {
                "bt" => 4,
                "bts" => 5,
                "btr" => 6,
                _ => 7,
            };
            let (Some(size), Some(dst)) = (size_of(dst), rm(dst)) else {
                return bad();
            };
            Inst::new(&[0x0f, 0xba])
                .size(size)
                .ext(ext, dst)
                .imm(*bit, 1)
                .finish()
        }
        ("movq", [Reg(dst), Reg(src)]) if dst.kind == Kind::Xmm && src.size == 8 => {
            Inst::new(&[0x0f, 0x6e])
                .prefix(0x66)
                .w(true)
                .reg(*dst, Rm::Reg(*src))
                .finish()
        }
        ("movq", [Reg(dst), Reg(src)]) if src.kind == Kind::Xmm && dst.size == 8 => {
            Inst::new(&[0x0f, 0x7e])
                .prefix(0x66)
                .w(true)
                .reg(*src, Rm::Reg(*dst))
                .finish()
        }
        ("movq", [Reg(dst), Mem(mem)]) if dst.kind == Kind::Xmm => Inst::new(&[0x0f, 0x7e])
            .prefix(0xf3)
            .reg(*dst, Rm::Mem(mem))
            .finish(),
        ("movq", [Mem(mem), Reg(src)]) if src.kind == Kind::Xmm => Inst::new(&[0x0f, 0xd6])
            .prefix(0x66)
            .reg(*src, Rm::Mem(mem))
            .finish(),
        ("cvtsi2sd", [dst, src]) => {
            let (Some(dst), Some(size), Some(src)) = (xmm(dst), size_of(src), rm(src)) else {
                return bad();
            };
            Inst::new(&[0x0f, 0x2a])
                .prefix(0xf2)
                .w(size == 8)
                .reg(dst, src)
                .finish()
        }
        // SSE4.1: rounds as the immediate says, 9 being down without a precision exception
        ("roundsd", [dst, src, Imm(mode)]) if (0..16).contains(mode) => {
            let (Some(dst), Some(src)) = (xmm(dst), xmm_rm(src)) else {
                return bad();
            };
            Inst::new(&[0x0f, 0x3a, 0x0b])
                .prefix(0x66)
                .reg(dst, src)
                .imm(*mode, 1)
                .finish()
        }
        ("cvttsd2si", [dst, src]) => {
            let (Some(dst), Some(src)) = (gpr(dst), xmm_rm(src)) else {
                return bad();
            };
            Inst::new(&[0x0f, 0x2c])
                .prefix(0xf2)
                .w(dst.size == 8)
                .reg(dst, src)
                .finish()
        }
        ("fld", [Mem(mem)]) => match mem.size {
            Some(8) => Inst::new(&[0xdd]).ext(0, Rm::Mem(mem)).finish(),
            Some(4) => Inst::new(&[0xd9]).ext(0, Rm::Mem(mem)).finish(),
            _ => bad(),
        },
        ("fstp", [Mem(mem)]) => match mem.size {
            Some(8) => Inst::new(&[0xdd]).ext(3, Rm::Mem(mem)).finish(),
            Some(4) => Inst::new(&[0xd9]).ext(3, Rm::Mem(mem)).finish(),
            _ => bad(),
        },
        ("fstp", [St(i)]) => fixed(&[0xdd, 0xd8 + i]),
        ("fprem", []) => fixed(&[0xd9, 0xf8]),
        ("fnstsw", [Reg(ax)]) if ax.num == 0 && ax.size == 2 => fixed(&[0xdf, 0xe0]),
        ("cqo", []) => fixed(&[0x48, 0x99]),
        ("ret", []) => fixed(&[0xc3]),
        ("leave", []) => fixed(&[0xc9]),
        ("nop", []) => fixed(&[0x90]),
        ("syscall", []) => fixed(&[0x0f, 0x05]),
        ("mfence", []) => fixed(&[0x0f, 0xae, 0xf0]),
        ("pause", []) => fixed(&[0xf3, 0x90]),
        // an exchange with memory, which is atomic without a prefix
        ("xchg", [Mem(mem), Reg(src)] | [Reg(src), Mem(mem)])
            if src.kind == Kind::General && src.size == 8 && mem.size.is_none_or(|s| s == 8) =>
        {
            Inst::new(&[0x87]).size(8).reg(*src, Rm::Mem(mem)).finish()
        }
        // an exchange and add, and a compare and exchange with `rax`, atomic after `lock`
        ("xadd", [Mem(mem), Reg(src)])
            if src.kind == Kind::General && src.size == 8 && mem.size.is_none_or(|s| s == 8) =>
        {
            Inst::new(&[0x0f, 0xc1])
                .size(8)
                .reg(*src, Rm::Mem(mem))
                .finish()
        }
        ("cmpxchg", [Mem(mem), Reg(src)])
            if src.kind == Kind::General && src.size == 8 && mem.size.is_none_or(|s| s == 8) =>
        {
            Inst::new(&[0x0f, 0xb1])
                .size(8)
                .reg(*src, Rm::Mem(mem))
                .finish()
        }
        ("cpuid", []) => fixed(&[0x0f, 0xa2]),
        ("xgetbv", []) => fixed(&[0x0f, 0x01, 0xd0]),
        ("movsb", []) => fixed(&[0xa4]),
        ("movsq", []) => fixed(&[0x48, 0xa5]),
        ("stosb", []) => fixed(&[0xaa]),
        ("rep", [Label(string)]) => match string.as_str() {
            "movsb" => fixed(&[0xf3, 0xa4]),
            "movsq" => fixed(&[0xf3, 0x48, 0xa5]),
            "stosb" => fixed(&[0xf3, 0xaa]),
            _ => bad(),
        },
        _ if is_known(mnemonic) => bad(),
        _ => unknown(),
    }
}

/// AVX instructions written `op dst, src1, src2/mem` on packed doubles or quadwords, with their
/// opcode in the `0f` map under an implied `66` prefix.
const AVX: [(&str, u8); 10] = [
    ("vaddpd", 0x58),
    ("vmulpd", 0x59),
    ("vsubpd", 0x5c),
    ("vdivpd", 0x5e),
    ("vxorpd", 0x57),
    ("vpaddq", 0xd4),
    ("vpsubq", 0xfb),
    ("vpxor", 0xef),
    ("vpand", 0xdb),
    ("vpor", 0xeb),
];

/// Returns a vector register of `size` bytes or a memory operand of that size (or none written)
/// as the ModRM `rm` field.
fn source(operand: &Operand, size: u8) -> Option<Rm<'_>> {
    match operand {
        Operand::Reg(reg) if reg.kind == Kind::Xmm && reg.size == size => Some(Rm::Reg(*reg)),
        Operand::Mem(mem) if mem.size.is_none_or(|bytes| bytes == size) => Some(Rm::Mem(mem)),
        _ => None,
    }
}

/// Encodes a VEX instruction, one of [`AVX`] or the few others the backend emits, or an EVEX
/// one ([`avx512`]) if it names a `zmm` or opmask register or is masked.
fn avx(mnemonic: &str, operands: &[Operand], decorations: Decorations) -> Result<Encoded, String> {
    use Operand::*;
    let evex = |operand: &Operand| match operand {
        Reg(reg) => reg.size == 64 || reg.kind == Kind::Mask,
        Mem(mem) => mem.size == Some(64),
        _ => false,
    };
    if decorations != Decorations::default() || operands.iter().any(evex) {
        return avx512(mnemonic, operands, decorations);
    }
    let bad = || {
        Err(format!(
            "'{mnemonic}' cannot take these operands ({} given)",
            operands.len()
        ))
    };
    // an implied 66 prefix in the 0f map, as every form here but vzeroupper and vpbroadcastq has
    let packed = |size: u8, vvvv: u8| Vex {
        pp: 1,
        map: 1,
        long: size == 32,
        vvvv,
    };
    let vector = |operand: &Operand| match operand {
        Reg(reg) if reg.kind == Kind::Xmm => Some(*reg),
        _ => None,
    };
    if let Some(&(_, opcode)) = AVX.iter().find(|(name, _)| *name == mnemonic) {
        let [dst, first, second] = operands else {
            return bad();
        };
        let (Some(dst), Some(first)) = (vector(dst), vector(first)) else {
            return bad();
        };
        let Some(second) = source(second, dst.size).filter(|_| first.size == dst.size) else {
            return bad();
        };
        return Inst::new(&[opcode])
            .vex(packed(dst.size, first.num))
            .reg(dst, second)
            .finish();
    }
    match (mnemonic, operands) {
        ("vmovupd", [Reg(dst), src]) if dst.kind == Kind::Xmm => {
            let Some(src) = source(src, dst.size).filter(|src| matches!(src, Rm::Mem(_))) else {
                return bad();
            };
            Inst::new(&[0x10])
                .vex(packed(dst.size, 0))
                .reg(*dst, src)
                .finish()
        }
        ("vmovupd", [Mem(mem), Reg(src)])
            if src.kind == Kind::Xmm && mem.size.is_none_or(|size| size == src.size) =>
        {
            Inst::new(&[0x11])
                .vex(packed(src.size, 0))
                .reg(*src, Rm::Mem(mem))
                .finish()
        }
        ("vcmppd", [dst, first, second, Imm(predicate)]) => {
            let (Some(dst), Some(first)) = (vector(dst), vector(first)) else {
                return bad();
            };
            let Some(second) = source(second, dst.size).filter(|_| first.size == dst.size) else {
                return bad();
            };
            Inst::new(&[0xc2])
                .vex(packed(dst.size, first.num))
                .reg(dst, second)
                .imm(*predicate, 1)
                .finish()
        }
        ("vmovmskpd", [Reg(dst), Reg(src)])
            if dst.kind == Kind::General && dst.size == 4 && src.kind == Kind::Xmm =>
        {
            Inst::new(&[0x50])
                .vex(packed(src.size, 0))
                .reg(*dst, Rm::Reg(*src))
                .finish()
        }
        ("vpbroadcastq", [Reg(dst), src]) if dst.kind == Kind::Xmm => {
            let Some(src) = source(src, 16) else {
                return bad();
            };
            Inst::new(&[0x59])
                .vex(Vex {
                    map: 2,
                    ..packed(dst.size, 0)
                })
                .reg(*dst, src)
                .finish()
        }
        // the high 128 bits of a ymm register, into an xmm register
        ("vextracti128", [Reg(dst), Reg(src), Imm(1)])
            if dst.kind == Kind::Xmm
                && dst.size == 16
                && src.kind == Kind::Xmm
                && src.size == 32 =>
        {
            Inst::new(&[0x39])
                .vex(Vex {
                    map: 3,
                    ..packed(32, 0)
                })
                .reg(*src, Rm::Reg(*dst))
                .imm(1, 1)
                .finish()
        }
        ("vzeroupper", []) => fixed(&[0xc5, 0xf8, 0x77]),
        _ if AVX.iter().any(|(name, _)| *name == mnemonic)
            || [
                "vmovupd",
                "vcmppd",
                "vmovmskpd",
                "vpbroadcastq",
                "vextracti128",
                "vzeroupper",
            ]
            .contains(&mnemonic) =>
        {
            bad()
        }
        _ => Err(format!("unknown instruction '{mnemonic}'")),
    }
}

/// AVX-512 instructions written `op dst, src1, src2` on packed doubles or quadwords: each one's
/// opcode map and opcode under an implied `66` prefix, all with EVEX.W1.
const AVX512: [(&str, u8, u8); 11] = [
    ("vaddpd", 1, 0x58),
    ("vmulpd", 1, 0x59),
    ("vsubpd", 1, 0x5c),
    ("vdivpd", 1, 0x5e),
    ("vxorpd", 1, 0x57),
    ("vpaddq", 1, 0xd4),
    ("vpsubq", 1, 0xfb),
    ("vpxorq", 1, 0xef),
    ("vpandq", 1, 0xdb),
    ("vporq", 1, 0xeb),
    ("vpmullq", 2, 0x40),
];

/// Encodes an EVEX instruction on `zmm` registers, one of [`AVX512`] or a move, broadcast, or
/// comparison the backend's packed loops emit.
fn avx512(
    mnemonic: &str,
    operands: &[Operand],
    decorations: Decorations,
) -> Result<Encoded, String> {
    use Operand::*;
    let bad = || {
        Err(format!(
            "'{mnemonic}' cannot take these operands ({} given)",
            operands.len()
        ))
    };
    let zmm = |operand: &Operand| match operand {
        Reg(reg) if reg.kind == Kind::Xmm && reg.size == 64 => Some(*reg),
        _ => None,
    };
    let evex = |map: u8, vvvv: u8| Evex {
        pp: 1,
        map,
        vvvv,
        decorations,
    };
    if let Some(&(_, map, opcode)) = AVX512.iter().find(|(name, ..)| *name == mnemonic) {
        let [dst, first, second] = operands else {
            return bad();
        };
        let (Some(dst), Some(first), Some(second)) = (zmm(dst), zmm(first), source(second, 64))
        else {
            return bad();
        };
        return Inst::new(&[opcode])
            .w(true)
            .evex(evex(map, first.num))
            .reg(dst, second)
            .finish();
    }
    match (mnemonic, operands) {
        ("vmovupd", [dst, Mem(mem)]) if mem.size.is_none_or(|size| size == 64) => {
            let Some(dst) = zmm(dst) else {
                return bad();
            };
            Inst::new(&[0x10])
                .w(true)
                .evex(evex(1, 0))
                .reg(dst, Rm::Mem(mem))
                .finish()
        }
        // a store keeps the elements it does not write, so it cannot zero them
        ("vmovupd", [Mem(mem), src])
            if mem.size.is_none_or(|size| size == 64) && !decorations.zero =>
        {
            let Some(src) = zmm(src) else {
                return bad();
            };
            Inst::new(&[0x11])
                .w(true)
                .evex(evex(1, 0))
                .reg(src, Rm::Mem(mem))
                .finish()
        }
        ("vpbroadcastq", [dst, Reg(src)]) if src.kind == Kind::General && src.size == 8 => {
            let Some(dst) = zmm(dst) else {
                return bad();
            };
            Inst::new(&[0x7c])
                .w(true)
                .evex(evex(2, 0))
                .reg(dst, Rm::Reg(*src))
                .finish()
        }
        ("vcmppd", [Reg(dst), first, second, Imm(predicate)])
            if dst.kind == Kind::Mask && !decorations.zero =>
        {
            let (Some(first), Some(second)) = (zmm(first), source(second, 64)) else {
                return bad();
            };
            Inst::new(&[0xc2])
                .w(true)
                .evex(evex(1, first.num))
                .reg(*dst, second)
                .imm(*predicate, 1)
                .finish()
        }
        _ if AVX512.iter().any(|(name, ..)| *name == mnemonic)
            || ["vmovupd", "vpbroadcastq", "vcmppd"].contains(&mnemonic) =>
        {
            bad()
        }
        _ => Err(format!("unknown instruction '{mnemonic}'")),
    }
}

/// Encodes a VEX instruction that works on general or opmask registers rather than vectors:
/// `kmovb` and `kortestb` (AVX-512DQ) and `bzhi`, `shlx`, `shrx`, `sarx`, and `rorx` (BMI2).
/// Returns `None` for any other.
fn vex_scalar(mnemonic: &str, operands: &[Operand]) -> Option<Result<Encoded, String>> {
    use Operand::*;
    let bad = || {
        Err(format!(
            "'{mnemonic}' cannot take these operands ({} given)",
            operands.len()
        ))
    };
    let vex = |pp: u8, map: u8, vvvv: u8| Vex {
        pp,
        map,
        long: false,
        vvvv,
    };
    let mask = |operand: &Operand| match operand {
        Reg(reg) if reg.kind == Kind::Mask => Some(*reg),
        _ => None,
    };
    let general = |operand: &Operand| match operand {
        Reg(reg) if reg.kind == Kind::General && reg.size >= 4 => Some(*reg),
        _ => None,
    };
    Some(match mnemonic {
        "kmovb" => match operands {
            [dst, Reg(src)] if src.kind == Kind::General && src.size == 4 => match mask(dst) {
                Some(dst) => Inst::new(&[0x92])
                    .vex(vex(1, 1, 0))
                    .reg(dst, Rm::Reg(*src))
                    .finish(),
                None => bad(),
            },
            _ => bad(),
        },
        "kortestb" => match operands {
            [first, second] => match (mask(first), mask(second)) {
                (Some(first), Some(second)) => Inst::new(&[0x98])
                    .vex(vex(1, 1, 0))
                    .reg(first, Rm::Reg(second))
                    .finish(),
                _ => bad(),
            },
            _ => bad(),
        },
        // bzhi dst, src, count: src with every bit from `count` up cleared
        "bzhi" => match operands {
            [dst, src, count] => match (general(dst), rm(src), general(count)) {
                (Some(dst), Some(src), Some(count))
                    if count.size == dst.size && size_of(&operands[1]) == Some(dst.size) =>
                {
                    Inst::new(&[0xf5])
                        .w(dst.size == 8)
                        .vex(vex(0, 2, count.num))
                        .reg(dst, src)
                        .finish()
                }
                _ => bad(),
            },
            _ => bad(),
        },
        // BMI2: shifts by a count in any register, and a rotation, none of which sets flags
        "shlx" | "shrx" | "sarx" => match operands {
            [dst, src, count] => match (general(dst), rm(src), general(count)) {
                (Some(dst), Some(src), Some(count))
                    if dst.size == 8 && count.size == 8 && size_of(&operands[1]) == Some(8) =>
                {
                    let pp = match mnemonic {
                        "shlx" => 1,
                        "sarx" => 2,
                        _ => 3,
                    };
                    Inst::new(&[0xf7])
                        .w(true)
                        .vex(vex(pp, 2, count.num))
                        .reg(dst, src)
                        .finish()
                }
                _ => bad(),
            },
            _ => bad(),
        },
        "rorx" => match operands {
            [dst, src, Imm(count)] if (0..64).contains(count) => match (general(dst), rm(src)) {
                (Some(dst), Some(src)) if dst.size == 8 && size_of(&operands[1]) == Some(8) => {
                    Inst::new(&[0xf0])
                        .w(true)
                        .vex(vex(3, 3, 0))
                        .reg(dst, src)
                        .imm(*count, 1)
                        .finish()
                }
                _ => bad(),
            },
            _ => bad(),
        },
        _ => return None,
    })
}

/// Returns whether `reg` is `cl`, the only register a shift count can be in.
fn is_cl(reg: Reg) -> bool {
    reg.num == 1 && reg.size == 1 && reg.kind == Kind::General
}

fn fixed(bytes: &[u8]) -> Result<Encoded, String> {
    Ok(Encoded::Fixed(bytes.to_vec(), vec![]))
}

/// Returns whether `mnemonic` is one [`encode`] knows, to tell a misused instruction from an
/// unknown one.
fn is_known(mnemonic: &str) -> bool {
    [
        "movupd",
        "cmppd",
        "movmskpd",
        "mov",
        "movabs",
        "lea",
        "movzx",
        "movsxd",
        "push",
        "pop",
        "call",
        "jmp",
        "test",
        "imul",
        "shl",
        "sal",
        "rol",
        "shr",
        "sar",
        "shld",
        "bsr",
        "bsf",
        "lzcnt",
        "tzcnt",
        "roundsd",
        "bt",
        "bts",
        "btr",
        "btc",
        "movq",
        "cvtsi2sd",
        "cvttsd2si",
        "fld",
        "fstp",
        "fprem",
        "fnstsw",
        "cqo",
        "ret",
        "leave",
        "nop",
        "syscall",
        "mfence",
        "pause",
        "xchg",
        "xadd",
        "cmpxchg",
        "lock",
        "cpuid",
        "xgetbv",
        "movsb",
        "movsq",
        "stosb",
        "rep",
    ]
    .contains(&mnemonic)
        || UNARY.iter().any(|(name, ..)| *name == mnemonic)
        || SSE.iter().any(|(name, ..)| *name == mnemonic)
        || ARITHMETIC.iter().any(|(name, _)| *name == mnemonic)
}

fn mov(dst: &Operand, src: &Operand) -> Result<Encoded, String> {
    use Operand::*;
    let bad = || Err("'mov' cannot take these operands".to_string());
    match (dst, src) {
        (Reg(_) | Mem(_), Reg(src)) if src.kind != Kind::Xmm => {
            let Some(dst_rm) = rm(dst) else { return bad() };
            if size_of(dst).is_some_and(|size| size != src.size) {
                return Err("operand sizes of 'mov' do not match".to_string());
            }
            let opcode = if src.size == 1 { 0x88 } else { 0x89 };
            Inst::new(&[opcode])
                .size(src.size)
                .reg(*src, dst_rm)
                .finish()
        }
        (Reg(dst), Mem(mem)) if dst.kind != Kind::Xmm => {
            if mem.size.is_some_and(|size| size != dst.size) {
                return Err("operand sizes of 'mov' do not match".to_string());
            }
            let opcode = if dst.size == 1 { 0x8a } else { 0x8b };
            Inst::new(&[opcode])
                .size(dst.size)
                .reg(*dst, Rm::Mem(mem))
                .finish()
        }
        (Reg(dst), Imm(value)) if dst.kind != Kind::Xmm => match dst.size {
            8 if i32::try_from(*value).is_ok() => Inst::new(&[0xc7])
                .w(true)
                .ext(0, Rm::Reg(*dst))
                .imm(*value, 4)
                .finish(),
            8 => Inst::new(&[0xb8])
                .w(true)
                .plus(*dst)
                .imm(*value, 8)
                .finish(),
            size => {
                let Some(value) = immediate(*value, size) else {
                    return Err(format!("immediate {value} is out of range"));
                };
                let opcode = if size == 1 { 0xb0 } else { 0xb8 };
                Inst::new(&[opcode])
                    .size(size)
                    .plus(*dst)
                    .imm(value, imm_len(size))
                    .finish()
            }
        },
        (Mem(mem), Imm(value)) => {
            let Some(size) = mem.size else { return bad() };
            let Some(value) = immediate(*value, size) else {
                return Err(format!("immediate {value} is out of range"));
            };
            let opcode = if size == 1 { 0xc6 } else { 0xc7 };
            Inst::new(&[opcode])
                .size(size)
                .ext(0, Rm::Mem(mem))
                .imm(value, imm_len(size))
                .finish()
        }
        _ => bad(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Encodes one line, returning its bytes, which must need no fixup.
    fn bytes(line: &str) -> Vec<u8> {
        let line = line.trim();
        let (mnemonic, rest) = line.split_once(char::is_whitespace).unwrap_or((line, ""));
        let operands = crate::codegen::asm::split_operands(rest.trim());
        match X64Encoder.instruction(mnemonic, &operands) {
            Ok(Encoded::Fixed(bytes, fixups)) if fixups.is_empty() => bytes,
            other => panic!("{line}: {other:?}"),
        }
    }

    fn hex(bytes: &[u8]) -> String {
        bytes
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// Checks lines against the bytes GNU as 2.42 writes for them.
    fn check(cases: &[(&str, &str)]) {
        let mut wrong = Vec::new();
        for (line, expected) in cases {
            let got = hex(&bytes(line));
            if got != *expected {
                wrong.push(format!("{line}: got {got}, expected {expected}"));
            }
        }
        assert!(wrong.is_empty(), "{}", wrong.join("\n"));
    }

    #[test]
    fn moves_match_gnu_as() {
        check(&[
            (
                "mov QWORD PTR [rbp - 200], 1",
                "48 c7 85 38 ff ff ff 01 00 00 00",
            ),
            ("lea rsi, [rbp - 300]", "48 8d b5 d4 fe ff ff"),
            ("cmp QWORD PTR [rbx - 16], 0", "48 83 7b f0 00"),
            ("mov rax, rbx", "48 89 d8"),
            ("mov r12, rdi", "49 89 fc"),
            ("mov eax, ecx", "89 c8"),
            ("mov rax, 1", "48 c7 c0 01 00 00 00"),
            ("mov r8, -1", "49 c7 c0 ff ff ff ff"),
            ("mov eax, 60", "b8 3c 00 00 00"),
            ("mov r10d, 0x302e", "41 ba 2e 30 00 00"),
            ("mov dl, 45", "b2 2d"),
            ("mov rax, 0x100000000", "48 b8 00 00 00 00 01 00 00 00"),
            (
                "movabs rax, 0x7ff0000000000000",
                "48 b8 00 00 00 00 00 00 f0 7f",
            ),
            ("mov rax, QWORD PTR [rbp - 8]", "48 8b 45 f8"),
            ("mov rax, QWORD PTR gs:[48]", "65 48 8b 04 25 30 00 00 00"),
            ("mov QWORD PTR [rax + 8], rcx", "48 89 48 08"),
            ("mov QWORD PTR [rsp], rax", "48 89 04 24"),
            ("mov QWORD PTR [r12 + 16], 0", "49 c7 44 24 10 00 00 00 00"),
            ("mov rcx, QWORD PTR [rdi + 32 + r8 * 8]", "4a 8b 4c c7 20"),
            ("mov rax, QWORD PTR [rbp - 24 + rcx]", "48 8b 44 0d e8"),
            ("mov rax, QWORD PTR [r13]", "49 8b 45 00"),
            ("mov rax, QWORD PTR [rbx + 4096]", "48 8b 83 00 10 00 00"),
            ("mov byte ptr [rsi], dl", "88 16"),
            ("mov byte ptr [rdi], 48", "c6 07 30"),
            ("mov BYTE PTR [rdi + rcx], sil", "40 88 34 0f"),
            ("mov al, BYTE PTR [rdi]", "8a 07"),
            ("mov DWORD PTR [r12], 0x666e69", "41 c7 04 24 69 6e 66 00"),
            ("mov WORD PTR [rax], 10", "66 c7 00 0a 00"),
            ("lea rsi, [rbp - 32]", "48 8d 75 e0"),
            ("lea rdi, [rax * 8]", "48 8d 3c c5 00 00 00 00"),
            ("lea ebx, [rbx + rax * 2]", "8d 1c 43"),
            ("movzx eax, byte ptr [rsi]", "0f b6 06"),
            ("movzx ecx, al", "0f b6 c8"),
            ("movzx rax, dil", "48 0f b6 c7"),
            ("movzx rbx, byte ptr [rdi + rsi]", "48 0f b6 1c 37"),
            ("movzx r12, byte ptr [r13 + 3]", "4d 0f b6 65 03"),
            ("push rbp", "55"),
            ("push r12", "41 54"),
            ("push 1", "6a 01"),
            ("push QWORD PTR [rbp - 120]", "ff 75 88"),
            ("push QWORD PTR [r12]", "41 ff 34 24"),
            ("push 1000", "68 e8 03 00 00"),
            ("pop r15", "41 5f"),
            ("call r11", "41 ff d3"),
            ("call rax", "ff d0"),
        ]);
    }

    #[test]
    fn arithmetic_matches_gnu_as() {
        check(&[
            ("add rax, rbx", "48 01 d8"),
            ("add rax, 1", "48 83 c0 01"),
            ("add rax, 1000", "48 05 e8 03 00 00"),
            ("add rcx, 1000", "48 81 c1 e8 03 00 00"),
            ("add rdi, 8 + 4095", "48 81 c7 07 10 00 00"),
            ("add dl, 48", "80 c2 30"),
            ("add al, 48", "04 30"),
            ("add QWORD PTR [rax - 8], 1", "48 83 40 f8 01"),
            ("sub rsp, 32", "48 83 ec 20"),
            ("sub r8, QWORD PTR [rdi]", "4c 2b 07"),
            ("and ecx, 255", "81 e1 ff 00 00 00"),
            ("and eax, 0xffffffff", "83 e0 ff"),
            ("xor eax, eax", "31 c0"),
            ("cmp rax, rcx", "48 39 c8"),
            ("cmp byte ptr [rsi + rdx], 0", "80 3c 16 00"),
            ("cmp cl, BYTE PTR [rdi]", "3a 0f"),
            ("cmp rax, 128", "48 3d 80 00 00 00"),
            ("adc rdx, 0", "48 83 d2 00"),
            ("sbb QWORD PTR [rdi], rax", "48 19 07"),
            ("test rax, rax", "48 85 c0"),
            ("test al, 1", "a8 01"),
            ("test cl, 1", "f6 c1 01"),
            ("test rcx, 1", "48 f7 c1 01 00 00 00"),
            ("test r8, 7", "49 f7 c0 07 00 00 00"),
            ("test r12, 1073741823", "49 f7 c4 ff ff ff 3f"),
            ("test QWORD PTR [rbp - 16], 1", "48 f7 45 f0 01 00 00 00"),
            ("test byte ptr [rdi], 1", "f6 07 01"),
            ("inc rax", "48 ff c0"),
            ("dec QWORD PTR [rdi - 8]", "48 ff 4f f8"),
            ("neg rax", "48 f7 d8"),
            ("not ecx", "f7 d1"),
            ("div rcx", "48 f7 f1"),
            ("idiv r8", "49 f7 f8"),
            ("imul rdx", "48 f7 ea"),
            ("mul rdx", "48 f7 e2"),
            ("mul r9", "49 f7 e1"),
            ("mov eax, DWORD PTR [rax]", "8b 00"),
            ("cmp ecx, DWORD PTR [rax]", "3b 08"),
            ("or rdx, rcx", "48 09 ca"),
            ("shl ecx, 3", "c1 e1 03"),
            ("neg ecx", "f7 d9"),
            ("shr r8, cl", "49 d3 e8"),
            ("mov r11d, r11d", "45 89 db"),
            (
                "movabs r9, 0x9e3779b97f4a7c15",
                "49 b9 15 7c 4a 7f b9 79 37 9e",
            ),
            ("xor rax, QWORD PTR [rdx]", "48 33 02"),
            ("mov r8, QWORD PTR [rdx + rcx - 8]", "4c 8b 44 0a f8"),
            ("mov rcx, QWORD PTR [r12 - 16]", "49 8b 4c 24 f0"),
            ("mov rdx, QWORD PTR [rdi + rax - 8]", "48 8b 54 07 f8"),
            ("cmp rdx, QWORD PTR [rsi + rax - 8]", "48 3b 54 06 f8"),
            ("mov dl, byte ptr [rdi + rax - 1]", "8a 54 07 ff"),
            ("cmp dl, byte ptr [rsi + rax - 1]", "3a 54 06 ff"),
            (
                "mov r9, -3689348814741910323",
                "49 b9 cd cc cc cc cc cc cc cc",
            ),
            ("mov byte ptr [rsi], cl", "88 0e"),
            ("imul rax, rcx", "48 0f af c1"),
            ("imul rax, rax, 10", "48 6b c0 0a"),
            ("imul rcx, rdx, 1000", "48 69 ca e8 03 00 00"),
            ("shl rax, 1", "48 d1 e0"),
            ("shl rax, 3", "48 c1 e0 03"),
            ("rol rax, 7", "48 c1 c0 07"),
            ("rol rdx, 45", "48 c1 c2 2d"),
            ("rol r9, 1", "49 d1 c1"),
            ("sar rdx, 63", "48 c1 fa 3f"),
            ("shr rax, cl", "48 d3 e8"),
            ("shl QWORD PTR [rdi], cl", "48 d3 27"),
            ("shld rdx, rax, cl", "48 0f a5 c2"),
            ("bsr rax, rcx", "48 0f bd c1"),
            ("bts rax, 63", "48 0f ba e8 3f"),
            ("btc rax, 63", "48 0f ba f8 3f"),
            ("cmovl rax, rcx", "48 0f 4c c1"),
            ("cmovb rax, rcx", "48 0f 42 c1"),
            ("cmovae eax, ecx", "0f 43 c1"),
            ("shl eax, 4", "c1 e0 04"),
            ("shr edi, 4", "c1 ef 04"),
            ("and edi, 15", "83 e7 0f"),
            ("lea eax, [rdi + 48]", "8d 47 30"),
            ("lea rax, [rcx + rax + 8]", "48 8d 44 01 08"),
            ("mov edi, r12d", "44 89 e7"),
            ("mov r13d, eax", "41 89 c5"),
            ("mov r12d, 39", "41 bc 27 00 00 00"),
            ("cmp eax, r12d", "44 39 e0"),
            ("cmp r13d, 10", "41 83 fd 0a"),
            ("cmp al, byte ptr [rdi]", "3a 07"),
            ("test al, al", "84 c0"),
            ("movzx eax, byte ptr [rdi + rsi]", "0f b6 04 37"),
            ("mov byte ptr [r15 + rcx], al", "41 88 04 0f"),
            ("mov rax, QWORD PTR [rdi - 16]", "48 8b 47 f0"),
            ("mov QWORD PTR [rbx - 16], rax", "48 89 43 f0"),
            ("mov QWORD PTR [rax], rdi", "48 89 38"),
            ("mov QWORD PTR [rax + 8], 1", "48 c7 40 08 01 00 00 00"),
            ("mov byte ptr [rax + rdi], 0", "c6 04 38 00"),
            ("shl eax, 5", "c1 e0 05"),
            ("lea rax, [rcx + rax + 16]", "48 8d 44 01 10"),
            ("lea rdi, [r12 - 1]", "49 8d 7c 24 ff"),
            ("lea r8, [rdi + rdi * 2]", "4c 8d 04 7f"),
            ("lea rax, [r13 + r13 * 8]", "4b 8d 44 ed 00"),
            ("lea rsi, [rbp + rbp * 4]", "48 8d 74 ad 00"),
            ("lea rdi, [r12 + r12 * 2]", "4b 8d 3c 64"),
            ("lea rdi, [r8 + 1]", "49 8d 78 01"),
            ("lea rbx, [rsi + rdi]", "48 8d 1c 3e"),
            ("lea rax, [r13 + r12]", "4b 8d 44 25 00"),
            ("lea r14, [rbx - 2147483648]", "4c 8d b3 00 00 00 80"),
            ("imul r8, rdi, 3", "4c 6b c7 03"),
            ("imul rax, QWORD PTR [rbp - 24], 10", "48 6b 45 e8 0a"),
            ("imul r15, r13, 1000", "4d 69 fd e8 03 00 00"),
            ("shl rax, 4", "48 c1 e0 04"),
            ("shl r12, 1", "49 d1 e4"),
            ("inc QWORD PTR [rdi]", "48 ff 07"),
            ("mov QWORD PTR [rcx + rax * 8], rsi", "48 89 34 c1"),
            ("cmp rax, QWORD PTR [rdi + 8]", "48 3b 47 08"),
            ("mov r12, QWORD PTR [r13 - 16]", "4d 8b 65 f0"),
            ("add rdi, 17", "48 83 c7 11"),
            ("sub rdi, 17", "48 83 ef 11"),
            ("cmp rax, QWORD PTR [rsi - 16]", "48 3b 46 f0"),
            ("cmova rsi, rdx", "48 0f 47 f2"),
            ("cmp eax, 192", "3d c0 00 00 00"),
            ("sub rax, QWORD PTR [rsi - 16]", "48 2b 46 f0"),
            ("mov esi, 4", "be 04 00 00 00"),
            ("sete al", "0f 94 c0"),
            ("setnp dl", "0f 9b c2"),
            ("cqo", "48 99"),
        ]);
    }

    #[test]
    fn win32_window_forms_match_gnu_as() {
        check(&[
            ("mov DWORD PTR [rsp + 96], 40", "c7 44 24 60 28 00 00 00"),
            (
                "mov DWORD PTR [rsp + 108], 2097153",
                "c7 44 24 6c 01 00 20 00",
            ),
            ("mov DWORD PTR [rax + 4], r14d", "44 89 70 04"),
            ("mov DWORD PTR [rax], r13d", "44 89 28"),
            ("mov eax, DWORD PTR [rsp + 104]", "8b 44 24 68"),
            ("sub eax, DWORD PTR [rsp + 96]", "2b 44 24 60"),
            ("movzx eax, al", "0f b6 c0"),
            ("add QWORD PTR [rsi + 32], 16", "48 83 46 20 10"),
            ("mov eax, 2147483648", "b8 00 00 00 80"),
            ("mov eax, 4294967294", "b8 fe ff ff ff"),
            ("test r14, 19", "49 f7 c6 13 00 00 00"),
            ("neg eax", "f7 d8"),
            ("cmova r12, rax", "4c 0f 47 e0"),
            ("cmp r13d, 129", "41 81 fd 81 00 00 00"),
            ("dec QWORD PTR [rax - 8]", "48 ff 48 f8"),
            ("movq QWORD PTR [rsp + 40], xmm4", "66 0f d6 64 24 28"),
            ("movq xmm5, QWORD PTR [rsp + 48]", "f3 0f 7e 6c 24 30"),
            ("cmovz r14, r13", "4d 0f 44 f5"),
            ("cmovg r14, r12", "4d 0f 4f f4"),
            ("imul rax, rax, 96", "48 6b c0 60"),
            ("movzx r9d, WORD PTR [rsp + 108]", "44 0f b7 4c 24 6c"),
            ("movzx eax, r14w", "41 0f b7 c6"),
            ("shl r9d, 16", "41 c1 e1 10"),
            ("or r9d, eax", "41 09 c1"),
            ("div rcx", "48 f7 f1"),
            ("shr rdx, 1", "48 d1 ea"),
            ("mov r12d, DWORD PTR [rsp + 168]", "44 8b a4 24 a8 00 00 00"),
            ("mov r8d, DWORD PTR [rbx]", "44 8b 03"),
        ]);
    }

    #[test]
    fn packed_doubles_and_quadwords_match_gnu_as() {
        check(&[
            ("movupd xmm3, XMMWORD PTR [rax + rcx * 8]", "66 0f 10 1c c8"),
            (
                "movupd xmm15, XMMWORD PTR [r9 + rcx * 8]",
                "66 45 0f 10 3c c9",
            ),
            ("movupd XMMWORD PTR [rax + rcx * 8], xmm3", "66 0f 11 1c c8"),
            (
                "movupd XMMWORD PTR [r12 + r13 * 8], xmm12",
                "66 47 0f 11 24 ec",
            ),
            ("addpd xmm3, xmm4", "66 0f 58 dc"),
            ("subpd xmm10, xmm3", "66 44 0f 5c d3"),
            ("mulpd xmm3, xmm15", "66 41 0f 59 df"),
            ("divpd xmm8, xmm9", "66 45 0f 5e c1"),
            ("paddq xmm3, xmm4", "66 0f d4 dc"),
            ("psubq xmm11, xmm12", "66 45 0f fb dc"),
            ("pand xmm3, xmm4", "66 0f db dc"),
            ("por xmm3, xmm15", "66 41 0f eb df"),
            ("pxor xmm10, xmm4", "66 44 0f ef d4"),
            ("pxor xmm5, xmm5", "66 0f ef ed"),
            ("punpcklqdq xmm3, xmm3", "66 0f 6c db"),
            ("punpcklqdq xmm13, xmm13", "66 45 0f 6c ed"),
            ("unpcklpd xmm0, xmm1", "66 0f 14 c1"),
            ("unpcklpd xmm0, xmm15", "66 41 0f 14 c7"),
            ("unpckhpd xmm9, xmm9", "66 45 0f 15 c9"),
            ("sqrtpd xmm0, xmm0", "66 0f 51 c0"),
            ("sqrtpd xmm8, xmm9", "66 45 0f 51 c1"),
            ("cmppd xmm5, xmm4, 0", "66 0f c2 ec 00"),
            ("cmppd xmm14, xmm9, 0", "66 45 0f c2 f1 00"),
            ("movmskpd eax, xmm5", "66 0f 50 c5"),
            ("movmskpd eax, xmm14", "66 41 0f 50 c6"),
            ("pcmpeqb xmm0, xmm1", "66 0f 74 c1"),
            ("pcmpeqb xmm8, xmm9", "66 45 0f 74 c1"),
            ("pcmpeqb xmm3, xmm2", "66 0f 74 da"),
            ("psadbw xmm1, xmm2", "66 0f f6 ca"),
            ("psadbw xmm9, xmm10", "66 45 0f f6 ca"),
            ("pmovmskb edx, xmm0", "66 0f d7 d0"),
            ("por xmm0, xmm3", "66 0f eb c3"),
            ("movapd xmm0, XMMWORD PTR [rax]", "66 0f 28 00"),
            ("movapd xmm0, XMMWORD PTR [r8 + 16]", "66 41 0f 28 40 10"),
            ("movq xmm1, rdx", "66 48 0f 6e ca"),
            ("bsf edx, edx", "0f bc d2"),
            ("bsf r9d, r10d", "45 0f bc ca"),
            ("shr edx, cl", "d3 ea"),
            ("imul rdx, rax", "48 0f af d0"),
            (
                "mov rax, 72340172838076673",
                "48 b8 01 01 01 01 01 01 01 01",
            ),
            ("pmovmskb eax, xmm0", "66 0f d7 c0"),
            ("pmovmskb r8d, xmm9", "66 45 0f d7 c1"),
            ("cmppd xmm0, xmm1, 4", "66 0f c2 c1 04"),
            (
                "movupd xmm1, XMMWORD PTR [r9 + rcx * 8]",
                "66 41 0f 10 0c c9",
            ),
            ("movq xmm13, rsi", "66 4c 0f 6e ee"),
            ("movq xmm3, r10", "66 49 0f 6e da"),
            ("movapd xmm4, xmm13", "66 41 0f 28 e5"),
            ("xorpd xmm3, xmm14", "66 41 0f 57 de"),
            ("andpd xmm3, xmm14", "66 41 0f 54 de"),
            ("andpd xmm0, XMMWORD PTR [rdi + 16]", "66 0f 54 47 10"),
            ("movsd xmm3, QWORD PTR [rbp - 8]", "f2 0f 10 5d f8"),
            ("movsd xmm12, xmm1", "f2 44 0f 10 e1"),
            ("btr r9, 63", "49 0f ba f1 3f"),
            ("cvttsd2si r10, xmm7", "f2 4c 0f 2c d7"),
        ]);
    }

    #[test]
    fn avx2_forms_match_gnu_as() {
        check(&[
            ("vextracti128 xmm1, ymm0, 1", "c4 e3 7d 39 c1 01"),
            ("vextracti128 xmm9, ymm12, 1", "c4 43 7d 39 e1 01"),
            ("vpaddq xmm0, xmm0, xmm1", "c5 f9 d4 c1"),
            ("vpaddq ymm0, ymm0, ymm1", "c5 fd d4 c1"),
            (
                "vmovupd ymm1, YMMWORD PTR [rdi + rcx * 8]",
                "c5 fd 10 0c cf",
            ),
            (
                "vmovupd ymm3, YMMWORD PTR [rax + rcx * 8]",
                "c5 fd 10 1c c8",
            ),
            (
                "vmovupd ymm15, YMMWORD PTR [r9 + rcx * 8]",
                "c4 41 7d 10 3c c9",
            ),
            (
                "vmovupd ymm4, YMMWORD PTR [r13 + rcx * 8]",
                "c4 c1 7d 10 64 cd 00",
            ),
            (
                "vmovupd YMMWORD PTR [rax + rcx * 8], ymm3",
                "c5 fd 11 1c c8",
            ),
            (
                "vmovupd YMMWORD PTR [r10 + rcx * 8], ymm12",
                "c4 41 7d 11 24 ca",
            ),
            ("vaddpd ymm3, ymm4, ymm5", "c5 dd 58 dd"),
            ("vaddpd ymm3, ymm4, ymm12", "c4 c1 5d 58 dc"),
            ("vaddpd ymm12, ymm4, ymm5", "c5 5d 58 e5"),
            ("vaddpd ymm3, ymm12, ymm5", "c5 9d 58 dd"),
            ("vaddpd ymm13, ymm14, ymm15", "c4 41 0d 58 ef"),
            ("vsubpd ymm3, ymm4, ymm12", "c4 c1 5d 5c dc"),
            ("vmulpd ymm3, ymm4, ymm12", "c4 c1 5d 59 dc"),
            ("vdivpd ymm3, ymm4, ymm12", "c4 c1 5d 5e dc"),
            ("vxorpd ymm3, ymm3, ymm3", "c5 e5 57 db"),
            ("vxorpd ymm9, ymm4, ymm11", "c4 41 5d 57 cb"),
            ("vpaddq ymm3, ymm4, ymm12", "c4 c1 5d d4 dc"),
            ("vpand ymm3, ymm4, ymm5", "c5 dd db dd"),
            ("vpor ymm13, ymm4, ymm15", "c4 41 5d eb ef"),
            ("vpsubq ymm3, ymm4, ymm12", "c4 c1 5d fb dc"),
            ("vpxor ymm3, ymm3, ymm3", "c5 e5 ef db"),
            ("vpxor ymm10, ymm10, ymm10", "c4 41 2d ef d2"),
            ("vcmppd ymm3, ymm4, ymm5, 0", "c5 dd c2 dd 00"),
            ("vcmppd ymm10, ymm4, ymm15, 0", "c4 41 5d c2 d7 00"),
            ("vmovmskpd eax, ymm3", "c5 fd 50 c3"),
            ("vmovmskpd eax, ymm12", "c4 c1 7d 50 c4"),
            ("vpbroadcastq ymm3, xmm3", "c4 e2 7d 59 db"),
            ("vpbroadcastq ymm12, xmm12", "c4 42 7d 59 e4"),
            ("vpbroadcastq ymm3, xmm12", "c4 c2 7d 59 dc"),
            ("vzeroupper", "c5 f8 77"),
            ("cpuid", "0f a2"),
            ("xgetbv", "0f 01 d0"),
        ]);
    }

    #[test]
    fn avx512_forms_match_gnu_as() {
        check(&[
            (
                "vmovupd zmm3, ZMMWORD PTR [rax + rcx * 8]",
                "62 f1 fd 48 10 1c c8",
            ),
            (
                "vmovupd zmm15, ZMMWORD PTR [r9 + rcx * 8]",
                "62 51 fd 48 10 3c c9",
            ),
            (
                "vmovupd zmm4, ZMMWORD PTR [r13 + rcx * 8]",
                "62 d1 fd 48 10 64 cd 00",
            ),
            (
                "vmovupd zmm3{k1}{z}, ZMMWORD PTR [rax + rcx * 8]",
                "62 f1 fd c9 10 1c c8",
            ),
            (
                "vmovupd zmm12{k1}{z}, ZMMWORD PTR [r13 + r12 * 8]",
                "62 11 fd c9 10 64 e5 00",
            ),
            (
                "vmovupd ZMMWORD PTR [rax + rcx * 8], zmm3",
                "62 f1 fd 48 11 1c c8",
            ),
            (
                "vmovupd ZMMWORD PTR [r10 + rcx * 8], zmm12",
                "62 51 fd 48 11 24 ca",
            ),
            (
                "vmovupd ZMMWORD PTR [rbp + rcx * 8]{k1}, zmm5",
                "62 f1 fd 49 11 6c cd 00",
            ),
            // displacements that are a multiple of 64 shrink to a byte
            (
                "vmovupd zmm3, ZMMWORD PTR [rax + 64]",
                "62 f1 fd 48 10 58 01",
            ),
            (
                "vmovupd zmm3, ZMMWORD PTR [rax + 128]",
                "62 f1 fd 48 10 58 02",
            ),
            (
                "vmovupd zmm3, ZMMWORD PTR [rax + 8]",
                "62 f1 fd 48 10 98 08 00 00 00",
            ),
            (
                "vmovupd zmm3, ZMMWORD PTR [rax - 8192]",
                "62 f1 fd 48 10 58 80",
            ),
            (
                "vmovupd zmm3, ZMMWORD PTR [rax - 8256]",
                "62 f1 fd 48 10 98 c0 df ff ff",
            ),
            ("vaddpd zmm3, zmm4, zmm5", "62 f1 dd 48 58 dd"),
            ("vaddpd zmm15, zmm14, zmm13", "62 51 8d 48 58 fd"),
            ("vsubpd zmm3, zmm12, zmm5", "62 f1 9d 48 5c dd"),
            ("vmulpd zmm10, zmm4, zmm15", "62 51 dd 48 59 d7"),
            ("vdivpd zmm3, zmm4, zmm5", "62 f1 dd 48 5e dd"),
            ("vxorpd zmm3, zmm4, zmm5", "62 f1 dd 48 57 dd"),
            ("vpaddq zmm3, zmm4, zmm5", "62 f1 dd 48 d4 dd"),
            ("vpandq zmm3, zmm4, zmm5", "62 f1 dd 48 db dd"),
            ("vporq zmm13, zmm4, zmm15", "62 51 dd 48 eb ef"),
            ("vpxorq zmm3, zmm14, zmm5", "62 f1 8d 48 ef dd"),
            ("vpsubq zmm12, zmm4, zmm13", "62 51 dd 48 fb e5"),
            ("vpxorq zmm3, zmm3, zmm3", "62 f1 e5 48 ef db"),
            ("vpmullq zmm3, zmm4, zmm5", "62 f2 dd 48 40 dd"),
            ("vpmullq zmm11, zmm12, zmm13", "62 52 9d 48 40 dd"),
            ("vaddpd zmm3{k1}{z}, zmm4, zmm5", "62 f1 dd c9 58 dd"),
            ("vpbroadcastq zmm3, rax", "62 f2 fd 48 7c d8"),
            ("vpbroadcastq zmm14, r12", "62 52 fd 48 7c f4"),
            ("vpbroadcastq zmm3, rdi", "62 f2 fd 48 7c df"),
            ("vcmppd k2, zmm3, zmm4, 0", "62 f1 e5 48 c2 d4 00"),
            ("vcmppd k2{k1}, zmm3, zmm14, 0", "62 d1 e5 49 c2 d6 00"),
            ("vcmppd k2{k1}, zmm13, zmm4, 0", "62 f1 95 49 c2 d4 00"),
            ("kmovb k1, eax", "c5 f9 92 c8"),
            ("kmovb k1, r9d", "c4 c1 79 92 c9"),
            ("kortestb k2, k2", "c5 f9 98 d2"),
            ("bzhi eax, eax, edx", "c4 e2 68 f5 c0"),
            ("bzhi r8d, r9d, r10d", "c4 42 28 f5 c1"),
            ("bzhi rax, rax, rdx", "c4 e2 e8 f5 c0"),
        ]);
    }

    #[test]
    fn scalar_level_forms_match_gnu_as() {
        check(&[
            ("roundsd xmm0, xmm0, 9", "66 0f 3a 0b c0 09"),
            ("roundsd xmm1, xmm5, 9", "66 0f 3a 0b cd 09"),
            ("roundsd xmm1, xmm12, 9", "66 41 0f 3a 0b cc 09"),
            ("roundsd xmm13, xmm1, 9", "66 44 0f 3a 0b e9 09"),
            ("sbb rax, 0", "48 83 d8 00"),
            ("sbb r12, 0", "49 83 dc 00"),
            ("cvtsi2sd xmm1, r12", "f2 49 0f 2a cc"),
            ("ucomisd xmm12, xmm1", "66 44 0f 2e e1"),
            ("lzcnt rcx, rcx", "f3 48 0f bd c9"),
            ("lzcnt rax, rax", "f3 48 0f bd c0"),
            ("lzcnt r9, r13", "f3 4d 0f bd cd"),
            ("lzcnt rax, QWORD PTR [rdi + rcx * 8]", "f3 48 0f bd 04 cf"),
            ("tzcnt r9, r9", "f3 4d 0f bc c9"),
            ("tzcnt rax, rdx", "f3 48 0f bc c2"),
            ("lzcnt rax, rax", "f3 48 0f bd c0"),
            ("bsf rax, rax", "48 0f bc c0"),
            ("cmove rax, rcx", "48 0f 44 c1"),
            ("xor rax, 63", "48 83 f0 3f"),
            ("shlx rdx, rdx, rcx", "c4 e2 f1 f7 d2"),
            ("shlx r8, r9, r10", "c4 42 a9 f7 c1"),
            ("shrx rax, rax, rcx", "c4 e2 f3 f7 c0"),
            ("shrx rdx, r13, rcx", "c4 c2 f3 f7 d5"),
            ("sarx rax, rbx, rcx", "c4 e2 f2 f7 c3"),
            ("rorx rax, rax, 57", "c4 e3 fb f0 c0 39"),
            ("rorx r10, r10, 19", "c4 43 fb f0 d2 13"),
            ("rorx r10, rax, 19", "c4 63 fb f0 d0 13"),
        ]);
    }

    #[test]
    fn decorations_belong_to_avx512_alone() {
        for line in [
            "vaddpd ymm3{k1}, ymm4, ymm5",
            "add rax{k1}, rbx",
            "vmovupd ZMMWORD PTR [rax]{k1}{z}, zmm3",
            "vaddpd zmm3{k9}, zmm4, zmm5",
            "vaddpd zmm3{k0}, zmm4, zmm5",
            "vaddpd zmm3, zmm4, ymm5",
            "kmovb zmm1, eax",
        ] {
            let (mnemonic, rest) = line.split_once(' ').unwrap();
            let operands = crate::codegen::asm::split_operands(rest);
            assert!(
                X64Encoder.instruction(mnemonic, &operands).is_err(),
                "{line}"
            );
        }
    }

    #[test]
    fn floats_and_strings_match_gnu_as() {
        check(&[
            ("movq xmm0, rax", "66 48 0f 6e c0"),
            ("movq rax, xmm1", "66 48 0f 7e c8"),
            ("movq xmm0, QWORD PTR [rsp]", "f3 0f 7e 04 24"),
            ("movq QWORD PTR [rsp], xmm0", "66 0f d6 04 24"),
            ("addsd xmm0, xmm1", "f2 0f 58 c1"),
            ("divsd xmm0, QWORD PTR [rsp + 8]", "f2 0f 5e 44 24 08"),
            ("sqrtsd xmm0, xmm0", "f2 0f 51 c0"),
            ("sqrtsd xmm1, xmm2", "f2 0f 51 ca"),
            ("ucomisd xmm0, xmm1", "66 0f 2e c1"),
            ("xorpd xmm2, xmm2", "66 0f 57 d2"),
            ("movapd xmm1, xmm0", "66 0f 28 c8"),
            ("cvtsi2sd xmm0, rax", "f2 48 0f 2a c0"),
            ("cvtsi2sd xmm1, QWORD PTR [rsp]", "f2 48 0f 2a 0c 24"),
            ("cvttsd2si rax, xmm0", "f2 48 0f 2c c0"),
            ("fld QWORD PTR [rsp + 8]", "dd 44 24 08"),
            ("fstp QWORD PTR [rsp]", "dd 1c 24"),
            ("fstp st(0)", "dd d8"),
            ("fprem", "d9 f8"),
            ("fnstsw ax", "df e0"),
            ("rep movsb", "f3 a4"),
            ("rep movsq", "f3 48 a5"),
            ("rep stosb", "f3 aa"),
            ("movsb", "a4"),
            ("syscall", "0f 05"),
            ("mfence", "0f ae f0"),
            ("leave", "c9"),
            ("lock inc QWORD PTR [rax - 8]", "f0 48 ff 40 f8"),
            ("lock dec QWORD PTR [r12 - 8]", "f0 49 ff 4c 24 f8"),
            ("lock dec QWORD PTR [rdi - 8]", "f0 48 ff 4f f8"),
            ("lock inc QWORD PTR [r15 - 8]", "f0 49 ff 47 f8"),
            ("xchg QWORD PTR [rcx], rdx", "48 87 11"),
            ("lock xadd QWORD PTR [rcx], rax", "f0 48 0f c1 01"),
            ("lock cmpxchg QWORD PTR [rdx], rcx", "f0 48 0f b1 0a"),
            ("pause", "f3 90"),
        ]);
    }

    #[test]
    fn labels_become_fixups_after_the_displacement() {
        let operands = ["QWORD PTR [rip + stone.live]", "12"];
        let Ok(Encoded::Fixed(bytes, fixups)) = X64Encoder.instruction("add", &operands) else {
            panic!()
        };
        assert_eq!(hex(&bytes), "48 83 05 00 00 00 00 0c");
        assert_eq!(
            fixups,
            [LocalFixup {
                offset: 3,
                kind: FixupKind::X64Rel32,
                symbol: "stone.live".to_string(),
                addend: -5,
            }]
        );
        let Ok(Encoded::Fixed(_, fixups)) =
            X64Encoder.instruction("lea", &["rax", "[rip + x + 8]"])
        else {
            panic!()
        };
        assert_eq!(fixups[0].addend, 4);
    }

    #[test]
    fn bad_operands_are_errors() {
        for (mnemonic, operands, error) in [
            ("frob", &["rax"][..], "unknown instruction 'frob'"),
            (
                "mov",
                &["rax", "ecx"],
                "operand sizes of 'mov' do not match",
            ),
            ("mov", &["[rax]", "1"], "'mov' cannot take these operands"),
            (
                "add",
                &["eax", "0x100000000"],
                "immediate 4294967296 is out of range",
            ),
            (
                "mov",
                &["ah", "sil"],
                "ah, bh, ch, and dh cannot be used here",
            ),
            (
                "lea",
                &["rax", "[rsp * 2]"],
                "rsp cannot be an index in '[rsp * 2]'",
            ),
            (
                "mov",
                &["rax", "[rax + rbx + rcx]"],
                "bad memory operand '[rax + rbx + rcx]'",
            ),
            (
                "push",
                &["eax"],
                "'push' cannot take these operands (1 given)",
            ),
            (
                "addpd",
                &["ymm3", "ymm4"],
                "'addpd' cannot take these operands (2 given)",
            ),
            (
                "vaddpd",
                &["ymm3", "xmm4", "ymm5"],
                "'vaddpd' cannot take these operands (3 given)",
            ),
        ] {
            assert_eq!(
                X64Encoder.instruction(mnemonic, operands),
                Err(error.to_string()),
                "{mnemonic} {operands:?}"
            );
        }
    }
}
