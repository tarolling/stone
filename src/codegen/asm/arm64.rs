//! Encodes the AArch64 instructions the backend emits.
//!
//! Every instruction is one little-endian 32-bit word. Where GNU as accepts an alias or picks
//! among encodings, this picks what it picks: `mov x0, #-1` is `movn`, `ldr x0, [x1, #-8]` is
//! `ldur`, and `add x0, x0, #-8` is `sub`.

use super::{Encoded, Encoder, FixupKind, LocalFixup, is_symbol, parse_int};

/// The AArch64 [`Encoder`].
pub struct Arm64Encoder;

impl Encoder for Arm64Encoder {
    fn comment(&self) -> &'static str {
        "//"
    }

    fn padding(&self, size: u64) -> Option<Vec<u8>> {
        // one `nop` per instruction's worth of the gap
        size.is_multiple_of(4)
            .then(|| [0x1f, 0x20, 0x03, 0xd5].repeat(size as usize / 4))
    }

    fn instruction(
        &self,
        mnemonic: &str,
        operands: &[&str],
    ) -> std::result::Result<Encoded, String> {
        encode(mnemonic, operands).map(|(word, fixup)| {
            let fixups = fixup
                .map(|(kind, symbol)| LocalFixup {
                    offset: 0,
                    kind,
                    symbol,
                    addend: 0,
                })
                .into_iter()
                .collect();
            Encoded::Fixed(word.to_le_bytes().to_vec(), fixups)
        })
    }
}

/// Which register file, and which width, a register belongs to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    X,
    W,
    D,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Reg {
    num: u32,
    kind: Kind,
    /// Whether register 31 was written `sp` rather than `xzr`.
    sp: bool,
}

impl Reg {
    /// The `sf` bit: 1 for a 64-bit register.
    fn sf(self) -> u32 {
        (self.kind == Kind::X) as u32
    }
}

type Result<T> = std::result::Result<T, String>;

/// An encoded word and the fixup it needs, if any.
type Word = (u32, Option<(FixupKind, String)>);

fn reg(text: &str) -> Result<Reg> {
    let bad = || Err(format!("bad register '{text}'"));
    let (num, kind, sp) = match text {
        "sp" => (31, Kind::X, true),
        "wsp" => (31, Kind::W, true),
        "xzr" => (31, Kind::X, false),
        "wzr" => (31, Kind::W, false),
        _ => {
            let kind = match text.chars().next() {
                Some('x') => Kind::X,
                Some('w') => Kind::W,
                Some('d') => Kind::D,
                _ => return bad(),
            };
            let Ok(num) = text[1..].parse::<u32>() else {
                return bad();
            };
            if num > 30 + (kind == Kind::D) as u32 || text[1..].starts_with('+') {
                return bad();
            }
            (num, kind, false)
        }
    };
    Ok(Reg { num, kind, sp })
}

/// Parses a general register of either width that is not `sp`.
fn gpr(text: &str) -> Result<Reg> {
    let reg = reg(text)?;
    if reg.kind == Kind::D || reg.sp {
        return Err(format!("'{text}' cannot be used here"));
    }
    Ok(reg)
}

/// Parses a general register of either width, allowing `sp`.
fn gpr_or_sp(text: &str) -> Result<Reg> {
    let reg = reg(text)?;
    if reg.kind == Kind::D || (reg.num == 31 && !reg.sp) {
        return Err(format!("'{text}' cannot be used here"));
    }
    Ok(reg)
}

fn xreg(text: &str) -> Result<Reg> {
    gpr(text).and_then(|reg| match reg.kind {
        Kind::X => Ok(reg),
        _ => Err(format!("'{text}' must be a 64-bit register")),
    })
}

fn dreg(text: &str) -> Result<Reg> {
    reg(text).and_then(|reg| match reg.kind {
        Kind::D => Ok(reg),
        _ => Err(format!("'{text}' must be a d register")),
    })
}

/// Parses an immediate such as `#-8` or `#0x2b65`.
fn imm(text: &str) -> Result<i64> {
    text.strip_prefix('#')
        .and_then(parse_int)
        .ok_or_else(|| format!("bad immediate '{text}'"))
}

fn label(text: &str) -> Result<String> {
    if is_symbol(text) {
        Ok(text.to_string())
    } else {
        Err(format!("bad label '{text}'"))
    }
}

/// Returns the condition code `name` stands for, such as 1 for `ne`.
fn condition(name: &str) -> Result<u32> {
    const NAMES: [&[&str]; 15] = [
        &["eq"],
        &["ne"],
        &["cs", "hs"],
        &["cc", "lo"],
        &["mi"],
        &["pl"],
        &["vs"],
        &["vc"],
        &["hi"],
        &["ls"],
        &["ge"],
        &["lt"],
        &["gt"],
        &["le"],
        &["al"],
    ];
    NAMES
        .iter()
        .position(|names| names.contains(&name))
        .map(|code| code as u32)
        .ok_or_else(|| format!("bad condition '{name}'"))
}

/// Parses a shift such as `lsl #3`, returning its type (0 for `lsl`, 1 for `lsr`, 2 for `asr`)
/// and amount.
fn shift(text: &str) -> Result<(u32, u32)> {
    let bad = || format!("bad shift '{text}'");
    let (kind, amount) = text.split_once(' ').ok_or_else(bad)?;
    let kind = match kind {
        "lsl" => 0,
        "lsr" => 1,
        "asr" => 2,
        _ => return Err(bad()),
    };
    let amount = imm(amount.trim()).map_err(|_| bad())?;
    let amount = u32::try_from(amount)
        .ok()
        .filter(|n| *n < 64)
        .ok_or_else(bad)?;
    Ok((kind, amount))
}

/// Checks that registers that must share a width do.
fn same_width(regs: &[Reg]) -> Result<()> {
    if regs.windows(2).any(|pair| pair[0].kind != pair[1].kind) {
        return Err("operands must all be 64-bit or all 32-bit".to_string());
    }
    Ok(())
}

/// Returns whether `and`, `orr`, and `eor` of x registers take `value` as an immediate.
///
/// For example, `0xff` and `-4096` are, but `0` and `0x1234` are not.
pub fn logical_imm(value: i64) -> bool {
    bitmask(value as u64, 64).is_some()
}

/// Returns the `N:immr:imms` fields that encode `value` as a logical immediate of `width`
/// bits, if it is one: a repeating element of a rotated run of ones.
///
/// For example, `0xff` in 64 bits is `N=1, immr=0, imms=7`.
fn bitmask(value: u64, width: u32) -> Option<u32> {
    let value = if width == 32 {
        if value >> 32 != 0 {
            return None;
        }
        value | value << 32
    } else {
        value
    };
    if value == 0 || value == u64::MAX {
        return None;
    }
    // the smallest element size the value repeats with
    let mut size = 64;
    while size > 2 {
        let half = size / 2;
        let mask = (1u64 << half) - 1;
        if value & mask != (value >> half) & mask {
            break;
        }
        size = half;
    }
    let mask = if size == 64 {
        u64::MAX
    } else {
        (1u64 << size) - 1
    };
    let element = value & mask;
    let ones = element.count_ones();
    let run = (1u64 << ones) - 1;
    let rotate = |x: u64, r: u32| {
        if r == 0 {
            x
        } else {
            ((x >> r) | (x << (size - r))) & mask
        }
    };
    let r = (0..size).find(|&r| rotate(element, r) == run)?;
    let immr = (size - r) % size;
    let imms = ((!(size - 1) << 1) | (ones - 1)) & 0x3f;
    let n = (size == 64) as u32;
    Some(n << 22 | immr << 16 | imms << 10)
}

/// Encodes an `fmov` immediate, which holds a sign, a 3-bit exponent, and a 4-bit fraction.
///
/// For example, `1.0` is `0x70` and `-2.0` is `0x80`.
pub(crate) fn float_imm(value: f64) -> Option<u32> {
    let bits = value.to_bits();
    let sign = (bits >> 63) as u32;
    let exponent = (bits >> 52 & 0x7ff) as u32;
    let fraction = bits & ((1 << 52) - 1);
    if fraction & ((1 << 48) - 1) != 0 {
        return None;
    }
    let b = (exponent >> 10 == 0) as u32;
    // the exponent is NOT(b), then b eight times, then two free bits
    let middle = exponent >> 2 & 0xff;
    if (b == 1 && middle != 0xff) || (b == 0 && middle != 0) {
        return None;
    }
    Some(sign << 7 | b << 6 | (exponent & 3) << 4 | (fraction >> 48) as u32)
}

/// Data-processing instructions on two registers and an immediate or shifted register.
enum AddSub {
    Add,
    Sub,
}

/// Encodes `add`, `adds`, `sub`, or `subs` of a register and `operand`, which is an immediate,
/// `:lo12:label`, or a register with an optional shift.
fn add_sub(op: AddSub, flags: bool, rd: Reg, rn: Reg, rest: &[&str]) -> Result<Word> {
    let s = flags as u32;
    let Some(&operand) = rest.first() else {
        return Err("missing operand".to_string());
    };
    if let Some(symbol) = operand.strip_prefix(":lo12:") {
        if !matches!(op, AddSub::Add) || flags || rest.len() > 1 {
            return Err("only add takes :lo12:".to_string());
        }
        let word = rd.sf() << 31 | 0x11000000 | rn.num << 5 | rd.num;
        return Ok((word, Some((FixupKind::Arm64AddLo12, label(symbol)?))));
    }
    if operand.starts_with('#') {
        let mut value = imm(operand)?;
        let mut op = op;
        if let Some(extra) = rest.get(1) {
            match shift(extra)? {
                (0, 12) => value <<= 12,
                (0, 0) => {}
                _ => return Err(format!("bad shift '{extra}'")),
            }
        }
        // like GNU as, a negative immediate flips add and sub
        if value < 0 {
            value = -value;
            op = match op {
                AddSub::Add => AddSub::Sub,
                AddSub::Sub => AddSub::Add,
            };
        }
        let (sh, imm12) = if value < 4096 {
            (0, value)
        } else if value & 0xfff == 0 && value >> 12 < 4096 {
            (1, value >> 12)
        } else {
            return Err(format!("immediate {value} is out of range"));
        };
        let op = matches!(op, AddSub::Sub) as u32;
        let word = rd.sf() << 31
            | op << 30
            | s << 29
            | 0x11000000
            | sh << 22
            | (imm12 as u32) << 10
            | rn.num << 5
            | rd.num;
        return Ok((word, None));
    }
    let rm = gpr(operand)?;
    same_width(&[rd, rn, rm])?;
    let (kind, amount) = match rest.get(1) {
        Some(text) => shift(text)?,
        None => (0, 0),
    };
    if rd.sp || rn.sp {
        // with sp, only the extended register form applies: `uxtx`, which `lsl` stands for
        if kind != 0 || amount > 4 || rd.kind != Kind::X {
            return Err("bad shift".to_string());
        }
        let op = matches!(op, AddSub::Sub) as u32;
        let word = 1 << 31
            | op << 30
            | s << 29
            | 0x0b206000
            | rm.num << 16
            | amount << 10
            | rn.num << 5
            | rd.num;
        return Ok((word, None));
    }
    if kind == 3 || amount >= 32 << rd.sf() {
        return Err("bad shift".to_string());
    }
    let op = matches!(op, AddSub::Sub) as u32;
    let word = rd.sf() << 31
        | op << 30
        | s << 29
        | 0x0b000000
        | kind << 22
        | rm.num << 16
        | amount << 10
        | rn.num << 5
        | rd.num;
    Ok((word, None))
}

/// Encodes a logical instruction (`and`, `orr`, `eor`, `ands`, given as `opc` 0 to 3) of a
/// register and an immediate or shifted register. `invert` gives `orn` and the like.
fn logical(opc: u32, invert: bool, rd: Reg, rn: Reg, rest: &[&str]) -> Result<Word> {
    let Some(&operand) = rest.first() else {
        return Err("missing operand".to_string());
    };
    if operand.starts_with('#') {
        let value = imm(operand)? as u64;
        let width = 32 << rd.sf();
        let value = if width == 32 && value >> 32 == 0xffffffff {
            value & 0xffffffff
        } else {
            value
        };
        let fields =
            bitmask(value, width).ok_or_else(|| format!("{operand} is not a logical immediate"))?;
        let word = rd.sf() << 31 | opc << 29 | 0x12000000 | fields | rn.num << 5 | rd.num;
        return Ok((word, None));
    }
    let rm = gpr(operand)?;
    same_width(&[rd, rn, rm])?;
    let (kind, amount) = match rest.get(1) {
        Some(text) => shift(text)?,
        None => (0, 0),
    };
    if amount >= 32 << rd.sf() {
        return Err("bad shift".to_string());
    }
    let word = rd.sf() << 31
        | opc << 29
        | 0x0a000000
        | kind << 22
        | (invert as u32) << 21
        | rm.num << 16
        | amount << 10
        | rn.num << 5
        | rd.num;
    Ok((word, None))
}

/// Encodes `ubfm` (`signed` false) or `sbfm` with the given fields.
fn bitfield(signed: bool, rd: Reg, rn: Reg, immr: u32, imms: u32) -> Word {
    let sf = rd.sf();
    let opc = if signed { 0 } else { 2 };
    let word = sf << 31
        | opc << 29
        | 0x13000000
        | sf << 22
        | immr << 16
        | imms << 10
        | rn.num << 5
        | rd.num;
    (word, None)
}

/// Encodes a two-source data-processing instruction such as `sdiv` (`opcode` 3) or `lslv`
/// (`opcode` 8).
fn two_source(opcode: u32, rd: Reg, rn: Reg, rm: Reg) -> Result<Word> {
    same_width(&[rd, rn, rm])?;
    let word = rd.sf() << 31 | 0x1ac00000 | rm.num << 16 | opcode << 10 | rn.num << 5 | rd.num;
    Ok((word, None))
}

/// The size and kind of a load or store: the access's log2 size, whether it is to a `d`
/// register, and its `opc` field.
struct Access {
    size: u32,
    vector: bool,
    opc: u32,
}

/// Encodes a load or store of `rt` at the memory operand `mem`, followed by the post-index
/// immediate `post` if there is one. `unscaled` forces the `ldur`/`stur` form.
/// Parses the memory operand of an exclusive or ordered access, a 64-bit base register with no
/// offset, as `[x9]` or `[sp]`, and returns the register's number.
fn exclusive_base(text: &str) -> Result<u32> {
    let inner = text
        .strip_prefix('[')
        .and_then(|rest| rest.strip_suffix(']'))
        .ok_or_else(|| format!("bad memory operand '{text}'"))?;
    let rn = gpr_or_sp(inner.trim()).or_else(|_| xreg(inner.trim()))?;
    if rn.kind != Kind::X {
        return Err(format!("bad memory operand '{text}'"));
    }
    Ok(rn.num)
}

fn load_store(
    access: Access,
    rt: Reg,
    mem: &str,
    post: Option<&str>,
    unscaled: bool,
) -> Result<Word> {
    let bad = || format!("bad memory operand '{mem}'");
    let base = access.size << 30 | 0x38000000 | (access.vector as u32) << 26 | access.opc << 22;
    let (inner, writeback) = match mem.strip_suffix('!') {
        Some(inner) => (inner, true),
        None => (mem, false),
    };
    let inner = inner
        .strip_prefix('[')
        .and_then(|rest| rest.strip_suffix(']'))
        .ok_or_else(bad)?;
    let parts: Vec<&str> = inner.split(',').map(str::trim).collect();
    let rn = gpr_or_sp(parts[0]).or_else(|_| xreg(parts[0]))?;
    if rn.kind != Kind::X {
        return Err(bad());
    }
    let imm9 = |value: i64| -> Result<u32> {
        if (-256..256).contains(&value) {
            Ok((value as u32 & 0x1ff) << 12)
        } else {
            Err(format!("offset {value} is out of range"))
        }
    };
    if let Some(post) = post {
        if writeback || parts.len() != 1 || unscaled {
            return Err(bad());
        }
        let word = base | imm9(imm(post)?)? | 0b01 << 10 | rn.num << 5 | rt.num;
        return Ok((word, None));
    }
    if writeback {
        let [_, offset] = parts[..] else {
            return Err(bad());
        };
        if unscaled {
            return Err(bad());
        }
        let word = base | imm9(imm(offset)?)? | 0b11 << 10 | rn.num << 5 | rt.num;
        return Ok((word, None));
    }
    match parts[1..] {
        [] => Ok((base | 1 << 24 | rn.num << 5 | rt.num, None)),
        [offset] if offset.starts_with(":lo12:") => {
            if unscaled {
                return Err(bad());
            }
            let symbol = label(&offset[":lo12:".len()..])?;
            let word = base | 1 << 24 | rn.num << 5 | rt.num;
            Ok((
                word,
                Some((FixupKind::Arm64LdStLo12(access.size as u8), symbol)),
            ))
        }
        [offset] if offset.starts_with('#') => {
            let value = imm(offset)?;
            let scale = 1i64 << access.size;
            if !unscaled && value >= 0 && value % scale == 0 && value / scale < 4096 {
                let word = base | 1 << 24 | ((value / scale) as u32) << 10 | rn.num << 5 | rt.num;
                return Ok((word, None));
            }
            Ok((base | imm9(value)? | rn.num << 5 | rt.num, None))
        }
        [index] | [index, _] if !unscaled => {
            let rm = xreg(index)?;
            let s = match parts.get(2) {
                Some(text) => {
                    let (kind, amount) = shift(text)?;
                    if kind != 0 || (amount != 0 && amount != access.size) {
                        return Err(bad());
                    }
                    1
                }
                None => 0,
            };
            let word = base | 1 << 21 | rm.num << 16 | 0b011 << 13 | s << 12 | 0b10 << 10;
            Ok((word | rn.num << 5 | rt.num, None))
        }
        _ => Err(bad()),
    }
}

/// Encodes `ldp` or `stp` of two 64-bit registers.
fn pair(load: bool, operands: &[&str]) -> Result<Word> {
    let (rt, rt2, mem, post) = match operands {
        [rt, rt2, mem] => (rt, rt2, *mem, None),
        [rt, rt2, mem, post] => (rt, rt2, *mem, Some(*post)),
        _ => return Err("bad operands".to_string()),
    };
    let rt = reg(rt)?;
    let rt2 = reg(rt2)?;
    if rt.kind != rt2.kind || rt.kind == Kind::W || rt.sp || rt2.sp {
        return Err("ldp and stp take two x or two d registers".to_string());
    }
    let (opc, vector) = match rt.kind {
        Kind::D => (1, 1),
        _ => (2, 0),
    };
    let bad = || format!("bad memory operand '{mem}'");
    let (inner, writeback) = match mem.strip_suffix('!') {
        Some(inner) => (inner, true),
        None => (mem, false),
    };
    let inner = inner
        .strip_prefix('[')
        .and_then(|rest| rest.strip_suffix(']'))
        .ok_or_else(bad)?;
    let parts: Vec<&str> = inner.split(',').map(str::trim).collect();
    let rn = gpr_or_sp(parts[0]).or_else(|_| xreg(parts[0]))?;
    let (mode, offset) = match (post, writeback, &parts[1..]) {
        (Some(post), false, []) => (0b01, imm(post)?),
        (None, true, [offset]) => (0b11, imm(offset)?),
        (None, false, [offset]) => (0b10, imm(offset)?),
        (None, false, []) => (0b10, 0),
        _ => return Err(bad()),
    };
    if offset % 8 != 0 || !(-512..512).contains(&offset) {
        return Err(format!("offset {offset} is out of range"));
    }
    let imm7 = (offset / 8) as u32 & 0x7f;
    let word = opc << 30
        | 0x28000000
        | vector << 26
        | mode << 23
        | (load as u32) << 22
        | imm7 << 15
        | rt2.num << 10
        | rn.num << 5
        | rt.num;
    Ok((word, None))
}

/// Encodes `mov` of an immediate the way GNU as does: `movz` if it is one 16-bit piece,
/// `movn` if its complement is, and otherwise `orr` of a logical immediate.
fn mov_imm(rd: Reg, value: i64) -> Result<Word> {
    let sf = rd.sf();
    let width = 32 << sf;
    let value = if width == 32 {
        if !(i32::MIN as i64..=u32::MAX as i64).contains(&value) {
            return Err(format!("immediate {value} is out of range"));
        }
        value as u64 & 0xffffffff
    } else {
        value as u64
    };
    let mask = if width == 32 { 0xffffffff } else { u64::MAX };
    let piece = |value: u64| (0..width / 16).find(|hw| value & !(0xffff << (16 * hw)) == 0);
    if let Some(hw) = piece(value) {
        let imm16 = (value >> (16 * hw)) as u32 & 0xffff;
        return Ok((sf << 31 | 0x52800000 | hw << 21 | imm16 << 5 | rd.num, None));
    }
    let inverted = !value & mask;
    if let Some(hw) = piece(inverted) {
        let imm16 = (inverted >> (16 * hw)) as u32 & 0xffff;
        return Ok((sf << 31 | 0x12800000 | hw << 21 | imm16 << 5 | rd.num, None));
    }
    if let Some(fields) = bitmask(value, width) {
        return Ok((sf << 31 | 0x32000000 | fields | 31 << 5 | rd.num, None));
    }
    Err(format!("{value:#x} cannot be moved in one instruction"))
}

/// Encodes `movz`, `movn`, or `movk` (`opc` 0, 2, or 3) with an optional `lsl`.
fn move_wide(opc: u32, operands: &[&str]) -> Result<Word> {
    let (rd, value, shift_text) = match operands {
        [rd, value] => (gpr(rd)?, imm(value)?, None),
        [rd, value, shift_text] => (gpr(rd)?, imm(value)?, Some(*shift_text)),
        _ => return Err("bad operands".to_string()),
    };
    let hw = match shift_text {
        Some(text) => match shift(text)? {
            (0, amount) if amount % 16 == 0 && amount < 32 << rd.sf() => amount / 16,
            _ => return Err(format!("bad shift '{text}'")),
        },
        None => 0,
    };
    if !(0..=0xffff).contains(&value) {
        return Err(format!("immediate {value} is out of range"));
    }
    let word = rd.sf() << 31 | opc << 29 | 0x12800000 | hw << 21 | (value as u32) << 5 | rd.num;
    Ok((word, None))
}

fn branch(word: u32, kind: FixupKind, target: &str) -> Result<Word> {
    Ok((word, Some((kind, label(target)?))))
}

/// Parses one of the two doubles of a vector register, returning the register and the index,
/// such as 16 and 1 from `v16.d[1]`.
fn lane(text: &str) -> Result<(u32, u32)> {
    text.strip_prefix('v')
        .and_then(|rest| rest.split_once(".d["))
        .and_then(|(num, index)| {
            let num = num.parse::<u32>().ok().filter(|num| *num < 32)?;
            let index = index
                .strip_suffix(']')?
                .parse::<u32>()
                .ok()
                .filter(|i| *i < 2)?;
            Some((num, index))
        })
        .ok_or_else(|| format!("bad register '{text}', expected a v register with .d[0] or .d[1]"))
}

/// Parses a vector register with the arrangement `arrangement`, such as `v16` from `v16.2d`.
fn vreg(text: &str, arrangement: &str) -> Result<u32> {
    text.strip_prefix('v')
        .and_then(|rest| rest.strip_suffix(arrangement))
        .and_then(|num| num.strip_suffix('.'))
        .and_then(|num| num.parse::<u32>().ok())
        .filter(|num| *num < 32)
        .ok_or_else(|| format!("bad register '{text}', expected a v register with .{arrangement}"))
}

/// Encodes the vector instructions the backends emit for arithmetic on two doubles or two ints
/// at once, returning `None` for anything else.
///
/// These are `ldr`/`str` of a `q` register at `[xN]`, the `.2d` forms of `fadd`, `fsub`,
/// `fmul`, `fdiv`, `add`, `sub`, `fneg`, `neg`, `dup` from an x register, and `fcmeq` with
/// `#0.0`, `addp` into a d register, `uaddlv` of `.16b` into an h register, and `mov`, `and`,
/// `orr`, and `eor` of whole `.16b` registers.
fn vector(mnemonic: &str, operands: &[&str]) -> Option<Result<u32>> {
    let first = operands.first()?;
    let q = first
        .strip_prefix('q')
        .is_some_and(|num| num.parse::<u32>().is_ok());
    let is_vector = q || (first.starts_with('v') && first.contains('.'));
    // a scalar fneg takes d registers
    let only_vector = matches!(mnemonic, "dup" | "fcmeq" | "addp" | "uaddlv")
        || (mnemonic == "fneg" && !first.starts_with('d'));
    if !is_vector && !only_vector {
        return None;
    }
    let count = |n: usize| -> Result<()> {
        match operands.len() == n {
            true => Ok(()),
            false => Err(format!(
                "'{mnemonic}' takes {n} operands, but {} were given",
                operands.len()
            )),
        }
    };
    let d2 = |text: &str| vreg(text, "2d");
    let three = |base: u32| -> Result<u32> {
        count(3)?;
        let (rd, rn, rm) = (d2(operands[0])?, d2(operands[1])?, d2(operands[2])?);
        Ok(base | rm << 16 | rn << 5 | rd)
    };
    let two = |base: u32| -> Result<u32> {
        count(2)?;
        let (rd, rn) = (d2(operands[0])?, d2(operands[1])?);
        Ok(base | rn << 5 | rd)
    };
    // the bitwise operations, which take whole registers of bytes
    let bytes = |base: u32| -> Result<u32> {
        count(3)?;
        let b16 = |text: &str| vreg(text, "16b");
        let (rd, rn, rm) = (b16(operands[0])?, b16(operands[1])?, b16(operands[2])?);
        Ok(base | rm << 16 | rn << 5 | rd)
    };
    Some(match mnemonic {
        "ldr" | "str" => (|| {
            count(2)?;
            let rt = first
                .strip_prefix('q')
                .and_then(|num| num.parse::<u32>().ok())
                .filter(|num| *num < 32)
                .ok_or_else(|| format!("bad register '{first}'"))?;
            let base = operands[1]
                .strip_prefix('[')
                .and_then(|rest| rest.strip_suffix(']'))
                .ok_or_else(|| format!("bad address '{}'", operands[1]))?;
            let rn = reg(base)?;
            if rn.kind != Kind::X {
                return Err(format!("bad address '{}'", operands[1]));
            }
            let opcode = if mnemonic == "ldr" {
                0x3dc00000
            } else {
                0x3d800000
            };
            Ok(opcode | rn.num << 5 | rt)
        })(),
        "fadd" => three(0x4e60d400),
        "fsub" => three(0x4ee0d400),
        "fmul" => three(0x6e60dc00),
        "fdiv" => three(0x6e60fc00),
        "add" => three(0x4ee08400),
        "sub" => three(0x6ee08400),
        "fneg" => two(0x6ee0f800),
        "fsqrt" => two(0x6ee1f800),
        "ins" => (|| {
            count(2)?;
            let (rd, i) = lane(operands[0])?;
            let (rn, j) = lane(operands[1])?;
            Ok(0x6e000400 | (i << 4 | 0b1000) << 16 | j << 14 | rn << 5 | rd)
        })(),
        "dup" if first.starts_with('d') => (|| {
            count(2)?;
            let (rn, i) = lane(operands[1])?;
            Ok(0x5e000400 | (i << 4 | 0b1000) << 16 | rn << 5 | dreg(first)?.num)
        })(),
        "neg" => two(0x6ee0b800),
        "and" => bytes(0x4e201c00),
        "orr" => bytes(0x4ea01c00),
        "eor" => bytes(0x6e201c00),
        "dup" if first.ends_with(".16b") => (|| {
            count(2)?;
            let rn = gpr(operands[1])?;
            if rn.kind != Kind::W {
                return Err("dup of bytes takes a w register".to_string());
            }
            Ok(0x4e010c00 | rn.num << 5 | vreg(first, "16b")?)
        })(),
        "dup" => (|| {
            count(2)?;
            let rd = d2(operands[0])?;
            let rn = gpr(operands[1])?;
            if rn.kind != Kind::X {
                return Err("dup takes an x register".to_string());
            }
            Ok(0x4e080c00 | rn.num << 5 | rd)
        })(),
        "fcmeq" if operands.get(2) != Some(&"#0.0") => three(0x4e60e400),
        // bytes, for a scan of a string
        "cmeq" if first.ends_with(".16b") => (|| {
            count(3)?;
            let b16 = |text: &str| vreg(text, "16b");
            let (rd, rn) = (b16(operands[0])?, b16(operands[1])?);
            match operands[2] {
                "#0" => Ok(0x4e209800 | rn << 5 | rd),
                rm => Ok(0x6e208c00 | b16(rm)? << 16 | rn << 5 | rd),
            }
        })(),
        "cmeq" => three(0x6ee08c00),
        // the high half of each 16-bit lane, shifted by 4, which packs a byte comparison into a
        // 64-bit mask of 4 bits a byte
        "shrn" => (|| {
            count(3)?;
            if operands[2] != "#4" {
                return Err("shrn shifts by #4".to_string());
            }
            Ok(0x0f0c8400 | vreg(operands[1], "8h")? << 5 | vreg(first, "8b")?)
        })(),
        "fcmeq" => (|| {
            count(3)?;
            Ok(0x4ee0d800 | d2(operands[1])? << 5 | d2(operands[0])?)
        })(),
        "addp" => (|| {
            count(2)?;
            Ok(0x5ef1b800 | d2(operands[1])? << 5 | dreg(operands[0])?.num)
        })(),
        // the sum of sixteen bytes, into the low lane of an h register
        "uaddlv" => (|| {
            count(2)?;
            let rd = operands[0]
                .strip_prefix('h')
                .and_then(|num| num.parse::<u32>().ok())
                .filter(|num| *num < 32)
                .ok_or_else(|| format!("bad register '{}', expected an h register", operands[0]))?;
            Ok(0x6e303800 | vreg(operands[1], "16b")? << 5 | rd)
        })(),
        "mov" => (|| {
            count(2)?;
            let (rd, rn) = (vreg(operands[0], "16b")?, vreg(operands[1], "16b")?);
            Ok(0x4ea01c00 | rn << 16 | rn << 5 | rd)
        })(),
        _ => Err(format!("'{mnemonic}' does not take vector registers")),
    })
}

/// Parses an SVE vector register `z0`-`z31` with the suffix `suffix`, such as `z16` from
/// `z16.d` (and `z16` itself for an empty suffix).
fn zreg(text: &str, suffix: &str) -> Result<u32> {
    text.strip_prefix('z')
        .and_then(|rest| rest.strip_suffix(suffix))
        .and_then(|num| num.parse::<u32>().ok())
        .filter(|num| *num < 32)
        .ok_or_else(|| format!("bad register '{text}', expected a z register{suffix}"))
}

/// Parses an SVE predicate register `p0`-`p15` with the suffix `suffix`, such as `p0` from
/// `p0/z` or `p1.d`.
fn preg(text: &str, suffix: &str) -> Result<u32> {
    text.strip_prefix('p')
        .and_then(|rest| rest.strip_suffix(suffix))
        .and_then(|num| num.parse::<u32>().ok())
        .filter(|num| *num < 16)
        .ok_or_else(|| format!("bad register '{text}', expected a p register{suffix}"))
}

/// Returns whether an instruction is one of SVE's, by its mnemonic or its first operand.
fn is_sve(mnemonic: &str, operands: &[&str]) -> bool {
    let register = |prefix: char| {
        operands.first().is_some_and(|first| {
            first
                .strip_prefix(prefix)
                .is_some_and(|rest| rest.starts_with(|c: char| c.is_ascii_digit()))
        })
    };
    matches!(
        mnemonic,
        "whilelo" | "ld1d" | "st1d" | "movprfx" | "ptest" | "incd"
    ) || register('z')
        || register('p')
}

/// Encodes the SVE instructions the backend emits for arithmetic on a vector of doubles or ints
/// as long as the processor's (`.d` elements only), returning `None` for anything else.
///
/// These are `whilelo` of x registers, `ld1d`/`st1d` at `[xN, xM, lsl #3]`, the unpredicated
/// `fadd`, `fsub`, `fmul`, `add`, `sub`, `and`, `orr`, `eor`, and SVE2's `mul`, the predicated
/// `fdiv`, `fdivr`,
/// `fneg`, and `neg`, `movprfx`, `dup` from an x register, `fcmeq` with `#0.0`, `ptest`, and
/// `incd`.
fn sve(mnemonic: &str, operands: &[&str]) -> Option<Result<u32>> {
    if !is_sve(mnemonic, operands) {
        return None;
    }
    let count = |n: usize| -> Result<()> {
        match operands.len() == n {
            true => Ok(()),
            false => Err(format!(
                "'{mnemonic}' takes {n} operands, but {} were given",
                operands.len()
            )),
        }
    };
    let zd = |text: &str| zreg(text, ".d");
    let three = |base: u32| -> Result<u32> {
        count(3)?;
        let (rd, rn, rm) = (zd(operands[0])?, zd(operands[1])?, zd(operands[2])?);
        Ok(base | rm << 16 | rn << 5 | rd)
    };
    // zdn, pg/m, zdn, zm: the first source must be the destination
    let destructive = |base: u32| -> Result<u32> {
        count(4)?;
        let (rdn, pg, first, rm) = (
            zd(operands[0])?,
            preg(operands[1], "/m")?,
            zd(operands[2])?,
            zd(operands[3])?,
        );
        if first != rdn {
            return Err(format!("'{mnemonic}' must write over its first source"));
        }
        Ok(base | pg << 10 | rm << 5 | rdn)
    };
    let unary = |base: u32| -> Result<u32> {
        count(3)?;
        let (rd, pg, rn) = (zd(operands[0])?, preg(operands[1], "/m")?, zd(operands[2])?);
        Ok(base | pg << 10 | rn << 5 | rd)
    };
    let x = |text: &str| -> Result<u32> { xreg(text).map(|reg| reg.num) };
    // {zt.d}, then [xn, xm, lsl #3]
    let access = |base: u32, predicate: &str| -> Result<u32> {
        count(3)?;
        let zt = operands[0]
            .strip_prefix('{')
            .and_then(|rest| rest.strip_suffix('}'))
            .ok_or_else(|| format!("bad register list '{}'", operands[0]))
            .and_then(zd)?;
        let pg = preg(operands[1], predicate)?;
        let bad = || format!("bad address '{}'", operands[2]);
        let inner = operands[2]
            .strip_prefix('[')
            .and_then(|rest| rest.strip_suffix(']'))
            .ok_or_else(bad)?;
        let parts: Vec<&str> = inner.split(',').map(str::trim).collect();
        let [rn, rm, "lsl #3"] = parts[..] else {
            return Err(bad());
        };
        let rn = gpr_or_sp(rn)
            .ok()
            .filter(|r| r.kind == Kind::X)
            .ok_or_else(bad)?;
        Ok(base | x(rm)? << 16 | pg << 10 | rn.num << 5 | zt)
    };
    Some(match mnemonic {
        "whilelo" => (|| {
            count(3)?;
            let pd = preg(operands[0], ".d")?;
            Ok(0x25e01c00 | x(operands[2])? << 16 | x(operands[1])? << 5 | pd)
        })(),
        "ld1d" => access(0xa5e04000, "/z"),
        "st1d" => access(0xe5e04000, ""),
        "fadd" => three(0x65c00000),
        "fsub" => three(0x65c00400),
        "fmul" => three(0x65c00800),
        "add" => three(0x04e00000),
        "sub" => three(0x04e00400),
        "mul" => three(0x04e06000),
        "and" => three(0x04203000),
        "orr" => three(0x04603000),
        "eor" => three(0x04a03000),
        "fdiv" => destructive(0x65cd8000),
        "fdivr" => destructive(0x65cc8000),
        "fneg" => unary(0x04dda000),
        "neg" => unary(0x04d7a000),
        "movprfx" => (|| {
            count(2)?;
            Ok(0x0420bc00 | zreg(operands[1], "")? << 5 | zreg(operands[0], "")?)
        })(),
        "dup" => (|| {
            count(2)?;
            Ok(0x05e03800 | x(operands[1])? << 5 | zd(operands[0])?)
        })(),
        "fcmeq" => (|| {
            count(4)?;
            if operands[3] != "#0.0" {
                return Err("fcmeq compares with #0.0".to_string());
            }
            let (pd, pg, zn) = (
                preg(operands[0], ".d")?,
                preg(operands[1], "/z")?,
                zd(operands[2])?,
            );
            Ok(0x65d22000 | pg << 10 | zn << 5 | pd)
        })(),
        "ptest" => (|| {
            count(2)?;
            Ok(0x2550c000 | preg(operands[0], "")? << 10 | preg(operands[1], ".b")? << 5)
        })(),
        "incd" => (|| {
            count(1)?;
            Ok(0x04f0e3e0 | x(operands[0])?)
        })(),
        _ => Err(format!("'{mnemonic}' does not take SVE registers")),
    })
}

fn encode(mnemonic: &str, operands: &[&str]) -> Result<Word> {
    let count = |n: usize| -> Result<()> {
        if operands.len() == n {
            Ok(())
        } else {
            Err(format!(
                "'{mnemonic}' takes {n} operands, but {} were given",
                operands.len()
            ))
        }
    };
    if let Some(word) = sve(mnemonic, operands) {
        return word.map(|word| (word, None));
    }
    if let Some(word) = vector(mnemonic, operands) {
        return word.map(|word| (word, None));
    }
    if let Some(cond) = mnemonic.strip_prefix("b.") {
        count(1)?;
        return branch(
            0x54000000 | condition(cond)?,
            FixupKind::Arm64Branch19,
            operands[0],
        );
    }
    match mnemonic {
        "mov" => {
            count(2)?;
            if operands[1].starts_with('#') {
                return mov_imm(gpr(operands[0])?, imm(operands[1])?);
            }
            let rd = reg(operands[0])?;
            let rm = reg(operands[1])?;
            same_width(&[rd, rm])?;
            if rd.kind == Kind::D {
                return Ok((0x1e604000 | rm.num << 5 | rd.num, None));
            }
            if rd.sp || rm.sp {
                // moves to and from sp are `add rd, rn, #0`
                return Ok((rd.sf() << 31 | 0x11000000 | rm.num << 5 | rd.num, None));
            }
            Ok((rd.sf() << 31 | 0x2a0003e0 | rm.num << 16 | rd.num, None))
        }
        "movz" => move_wide(2, operands),
        "movn" => move_wide(0, operands),
        "movk" => move_wide(3, operands),
        "add" | "adds" | "sub" | "subs" => {
            if operands.len() < 3 {
                return count(3).map(|_| (0, None));
            }
            let flags = mnemonic.ends_with('s');
            let op = if mnemonic.starts_with("add") {
                AddSub::Add
            } else {
                AddSub::Sub
            };
            let rd = if flags {
                gpr(operands[0])?
            } else {
                reg(operands[0])?
            };
            let rn = reg(operands[1])?;
            if rd.kind == Kind::D || rn.kind == Kind::D {
                return Err("add and sub take general registers".to_string());
            }
            add_sub(op, flags, rd, rn, &operands[2..])
        }
        "cmp" | "cmn" => {
            if operands.len() < 2 {
                return count(2).map(|_| (0, None));
            }
            let rn = reg(operands[0])?;
            let zr = Reg {
                num: 31,
                kind: rn.kind,
                sp: false,
            };
            let op = if mnemonic == "cmp" {
                AddSub::Sub
            } else {
                AddSub::Add
            };
            add_sub(op, true, zr, rn, &operands[1..])
        }
        "neg" | "negs" => {
            if operands.len() < 2 {
                return count(2).map(|_| (0, None));
            }
            let rd = gpr(operands[0])?;
            let zr = Reg {
                num: 31,
                kind: rd.kind,
                sp: false,
            };
            add_sub(AddSub::Sub, mnemonic == "negs", rd, zr, &operands[1..])
        }
        "adc" | "adcs" | "sbc" | "sbcs" => {
            count(3)?;
            let (rd, rn, rm) = (gpr(operands[0])?, gpr(operands[1])?, gpr(operands[2])?);
            same_width(&[rd, rn, rm])?;
            let op = mnemonic.starts_with("sbc") as u32;
            let s = mnemonic.ends_with('s') as u32;
            let word = rd.sf() << 31 | op << 30 | s << 29 | 0x1a000000 | rm.num << 16;
            Ok((word | rn.num << 5 | rd.num, None))
        }
        "and" | "orr" | "eor" | "ands" | "orn" | "bic" => {
            if operands.len() < 3 {
                return count(3).map(|_| (0, None));
            }
            let (opc, invert) = match mnemonic {
                "and" => (0, false),
                "orr" => (1, false),
                "eor" => (2, false),
                "ands" => (3, false),
                "orn" => (1, true),
                _ => (0, true),
            };
            let rd = gpr(operands[0])?;
            let rn = gpr(operands[1])?;
            if invert && operands[2].starts_with('#') {
                return Err(format!("'{mnemonic}' takes no immediate"));
            }
            logical(opc, invert, rd, rn, &operands[2..])
        }
        "tst" => {
            if operands.len() < 2 {
                return count(2).map(|_| (0, None));
            }
            let rn = gpr(operands[0])?;
            let zr = Reg {
                num: 31,
                kind: rn.kind,
                sp: false,
            };
            logical(3, false, zr, rn, &operands[1..])
        }
        "mvn" => {
            if operands.len() < 2 {
                return count(2).map(|_| (0, None));
            }
            let rd = gpr(operands[0])?;
            let zr = Reg {
                num: 31,
                kind: rd.kind,
                sp: false,
            };
            logical(1, true, rd, zr, &operands[1..])
        }
        "lsl" | "lsr" | "asr" => {
            count(3)?;
            let (rd, rn) = (gpr(operands[0])?, gpr(operands[1])?);
            same_width(&[rd, rn])?;
            if !operands[2].starts_with('#') {
                let opcode = match mnemonic {
                    "lsl" => 8,
                    "lsr" => 9,
                    _ => 10,
                };
                return two_source(opcode, rd, rn, gpr(operands[2])?);
            }
            let width = 32 << rd.sf();
            let amount = u32::try_from(imm(operands[2])?)
                .ok()
                .filter(|n| *n < width)
                .ok_or_else(|| format!("bad shift amount '{}'", operands[2]))?;
            Ok(match mnemonic {
                "lsl" => bitfield(false, rd, rn, (width - amount) % width, width - 1 - amount),
                "lsr" => bitfield(false, rd, rn, amount, width - 1),
                _ => bitfield(true, rd, rn, amount, width - 1),
            })
        }
        "ror" => {
            count(3)?;
            let (rd, rn) = (gpr(operands[0])?, gpr(operands[1])?);
            same_width(&[rd, rn])?;
            if rd.sf() == 0 {
                return Err("'ror' only rotates x registers".to_string());
            }
            let amount = u32::try_from(imm(operands[2])?)
                .ok()
                .filter(|n| *n < 64)
                .ok_or_else(|| format!("bad rotate amount '{}'", operands[2]))?;
            // an alias of extr with the same register twice
            Ok((
                0x93c00000 | rn.num << 16 | amount << 10 | rn.num << 5 | rd.num,
                None,
            ))
        }
        "ubfx" | "sbfx" => {
            count(4)?;
            let (rd, rn) = (gpr(operands[0])?, gpr(operands[1])?);
            same_width(&[rd, rn])?;
            let width = 32 << rd.sf();
            let lsb = imm(operands[2])?;
            let bits = imm(operands[3])?;
            if lsb < 0 || bits < 1 || lsb + bits > width as i64 {
                return Err("bad bitfield".to_string());
            }
            Ok(bitfield(
                mnemonic == "sbfx",
                rd,
                rn,
                lsb as u32,
                (lsb + bits - 1) as u32,
            ))
        }
        "mul" | "madd" | "msub" => {
            let (rd, rn, rm, ra) = match operands {
                [rd, rn, rm] if mnemonic == "mul" => (gpr(rd)?, gpr(rn)?, gpr(rm)?, 31),
                [rd, rn, rm, ra] if mnemonic != "mul" => {
                    (gpr(rd)?, gpr(rn)?, gpr(rm)?, gpr(ra)?.num)
                }
                _ => return Err(format!("bad operands for '{mnemonic}'")),
            };
            same_width(&[rd, rn, rm])?;
            let o0 = (mnemonic == "msub") as u32;
            let word = rd.sf() << 31 | 0x1b000000 | rm.num << 16 | o0 << 15 | ra << 10;
            Ok((word | rn.num << 5 | rd.num, None))
        }
        "smulh" | "umulh" => {
            count(3)?;
            let (rd, rn, rm) = (xreg(operands[0])?, xreg(operands[1])?, xreg(operands[2])?);
            let u = (mnemonic == "umulh") as u32;
            let word = 0x9b407c00 | u << 23 | rm.num << 16 | rn.num << 5 | rd.num;
            Ok((word, None))
        }
        "sdiv" | "udiv" => {
            count(3)?;
            let opcode = if mnemonic == "sdiv" { 3 } else { 2 };
            two_source(
                opcode,
                gpr(operands[0])?,
                gpr(operands[1])?,
                gpr(operands[2])?,
            )
        }
        "csel" | "csinc" | "csneg" => {
            count(4)?;
            let (rd, rn, rm) = (gpr(operands[0])?, gpr(operands[1])?, gpr(operands[2])?);
            same_width(&[rd, rn, rm])?;
            let cond = condition(operands[3])?;
            let (op, o2) = match mnemonic {
                "csel" => (0, 0),
                "csinc" => (0, 1),
                _ => (1, 1),
            };
            let word = rd.sf() << 31 | op << 30 | 0x1a800000 | rm.num << 16 | cond << 12;
            Ok((word | o2 << 10 | rn.num << 5 | rd.num, None))
        }
        "cset" => {
            count(2)?;
            let rd = gpr(operands[0])?;
            let cond = condition(operands[1])? ^ 1;
            Ok((rd.sf() << 31 | 0x1a9f07e0 | cond << 12 | rd.num, None))
        }
        "cneg" => {
            count(3)?;
            let (rd, rn) = (gpr(operands[0])?, gpr(operands[1])?);
            same_width(&[rd, rn])?;
            let cond = condition(operands[2])? ^ 1;
            let word = rd.sf() << 31 | 0x5a800400 | rn.num << 16 | cond << 12;
            Ok((word | rn.num << 5 | rd.num, None))
        }
        "clz" | "rbit" => {
            count(2)?;
            let (rd, rn) = (gpr(operands[0])?, gpr(operands[1])?);
            same_width(&[rd, rn])?;
            let opcode = if mnemonic == "clz" {
                0x5ac01000
            } else {
                0x5ac00000
            };
            Ok((rd.sf() << 31 | opcode | rn.num << 5 | rd.num, None))
        }
        "ldr" | "str" | "ldur" | "stur" | "ldrb" | "strb" | "ldrh" | "strh" | "ldrsw" => {
            let (rt, mem, post) = match operands {
                [rt, mem] => (*rt, *mem, None),
                [rt, mem, post] => (*rt, *mem, Some(*post)),
                _ => return count(2).map(|_| (0, None)),
            };
            let rt = reg(rt)?;
            if rt.sp {
                return Err("sp cannot be loaded or stored".to_string());
            }
            let load = mnemonic.starts_with("ld");
            let access = match (mnemonic, rt.kind) {
                ("ldrb" | "strb", Kind::W) => Access {
                    size: 0,
                    vector: false,
                    opc: load as u32,
                },
                ("ldrh" | "strh", Kind::W) => Access {
                    size: 1,
                    vector: false,
                    opc: load as u32,
                },
                ("ldrsw", Kind::X) => Access {
                    size: 2,
                    vector: false,
                    opc: 2,
                },
                ("ldr" | "str" | "ldur" | "stur", kind) => Access {
                    size: if kind == Kind::W { 2 } else { 3 },
                    vector: kind == Kind::D,
                    opc: load as u32,
                },
                _ => return Err(format!("'{mnemonic}' cannot take '{}'", operands[0])),
            };
            load_store(access, rt, mem, post, mnemonic.ends_with("ur"))
        }
        "ldp" | "stp" => pair(mnemonic == "ldp", operands),
        "adrp" => {
            count(2)?;
            let rd = xreg(operands[0])?;
            branch(0x90000000 | rd.num, FixupKind::Arm64AdrpPage21, operands[1])
        }
        "b" | "bl" => {
            count(1)?;
            let word = if mnemonic == "b" {
                0x14000000
            } else {
                0x94000000
            };
            branch(word, FixupKind::Arm64Branch26, operands[0])
        }
        "cbz" | "cbnz" => {
            count(2)?;
            let rt = gpr(operands[0])?;
            let op = (mnemonic == "cbnz") as u32;
            branch(
                rt.sf() << 31 | 0x34000000 | op << 24 | rt.num,
                FixupKind::Arm64Branch19,
                operands[1],
            )
        }
        "tbz" | "tbnz" => {
            count(3)?;
            let rt = gpr(operands[0])?;
            let bit = imm(operands[1])?;
            if !(0..32 << rt.sf()).contains(&bit) {
                return Err(format!("bad bit '{}'", operands[1]));
            }
            let bit = bit as u32;
            let op = (mnemonic == "tbnz") as u32;
            let word = (bit >> 5) << 31 | 0x36000000 | op << 24 | (bit & 31) << 19 | rt.num;
            branch(word, FixupKind::Arm64Branch14, operands[2])
        }
        "ret" => {
            count(0)?;
            Ok((0xd65f03c0, None))
        }
        "blr" => {
            count(1)?;
            Ok((0xd63f0000 | xreg(operands[0])?.num << 5, None))
        }
        "nop" => {
            count(0)?;
            Ok((0xd503201f, None))
        }
        // exclusive and ordered accesses of a doubleword, which atomic counts are made of
        "ldxr" | "ldaxr" | "ldar" | "stlr" => {
            count(2)?;
            let rt = gpr(operands[0])?;
            let rn = exclusive_base(operands[1])?;
            let opcode = match mnemonic {
                "ldxr" => 0xc85f7c00,
                "ldaxr" => 0xc85ffc00,
                "ldar" => 0xc8dffc00,
                _ => 0xc89ffc00,
            };
            // a 32-bit register clears the size's upper bit
            let size = if rt.kind == Kind::W { 1 << 30 } else { 0 };
            Ok((opcode & !size | rn << 5 | rt.num, None))
        }
        "stxr" | "stlxr" => {
            count(3)?;
            let rs = gpr(operands[0])?;
            if rs.kind != Kind::W {
                return Err(format!("'{}' must be a 32-bit register", operands[0]));
            }
            let rt = xreg(operands[1])?;
            let rn = exclusive_base(operands[2])?;
            let opcode = match mnemonic {
                "stxr" => 0xc8007c00,
                _ => 0xc800fc00,
            };
            Ok((opcode | rs.num << 16 | rn << 5 | rt.num, None))
        }
        "dmb" => {
            count(1)?;
            if operands[0] != "ish" {
                return Err(format!("only dmb ish is supported, not '{}'", operands[0]));
            }
            Ok((0xd5033bbf, None))
        }
        "dsb" => {
            count(1)?;
            if operands[0] != "sy" {
                return Err(format!("only dsb sy is supported, not '{}'", operands[0]));
            }
            Ok((0xd5033f9f, None))
        }
        "svc" => {
            count(1)?;
            let value = imm(operands[0])?;
            if !(0..=0xffff).contains(&value) {
                return Err(format!("immediate {value} is out of range"));
            }
            Ok((0xd4000001 | (value as u32) << 5, None))
        }
        "fmov" => {
            count(2)?;
            let rd = reg(operands[0])?;
            if let Some(text) = operands[1].strip_prefix('#') {
                let value: f64 = text
                    .parse()
                    .map_err(|_| format!("bad immediate '{}'", operands[1]))?;
                let imm8 = float_imm(value)
                    .ok_or_else(|| format!("{value} cannot be an fmov immediate"))?;
                if rd.kind != Kind::D {
                    return Err("fmov of an immediate needs a d register".to_string());
                }
                return Ok((0x1e601000 | imm8 << 13 | rd.num, None));
            }
            let rn = reg(operands[1])?;
            match (rd.kind, rn.kind) {
                (Kind::D, Kind::X) if !rn.sp => Ok((0x9e670000 | rn.num << 5 | rd.num, None)),
                (Kind::X, Kind::D) if !rd.sp => Ok((0x9e660000 | rn.num << 5 | rd.num, None)),
                (Kind::D, Kind::D) => Ok((0x1e604000 | rn.num << 5 | rd.num, None)),
                _ => Err("bad operands for 'fmov'".to_string()),
            }
        }
        "fsqrt" | "fneg" | "fabs" => {
            count(2)?;
            let (rd, rn) = (dreg(operands[0])?, dreg(operands[1])?);
            let base = match mnemonic {
                "fsqrt" => 0x1e61c000,
                "fneg" => 0x1e614000,
                _ => 0x1e60c000,
            };
            Ok((base | rn.num << 5 | rd.num, None))
        }
        "fadd" | "fsub" | "fmul" | "fdiv" => {
            count(3)?;
            let (rd, rn, rm) = (dreg(operands[0])?, dreg(operands[1])?, dreg(operands[2])?);
            let opcode = match mnemonic {
                "fmul" => 0,
                "fdiv" => 1,
                "fadd" => 2,
                _ => 3,
            };
            let word = 0x1e600800 | rm.num << 16 | opcode << 12 | rn.num << 5 | rd.num;
            Ok((word, None))
        }
        "fcmp" => {
            count(2)?;
            let rn = dreg(operands[0])?;
            if let Some(text) = operands[1].strip_prefix('#') {
                if text.parse::<f64>() != Ok(0.0) {
                    return Err("fcmp only compares with #0.0".to_string());
                }
                return Ok((0x1e602008 | rn.num << 5, None));
            }
            let rm = dreg(operands[1])?;
            Ok((0x1e602000 | rm.num << 16 | rn.num << 5, None))
        }
        // toward zero, or toward negative infinity
        "fcvtzs" | "fcvtms" => {
            count(2)?;
            let (rd, rn) = (xreg(operands[0])?, dreg(operands[1])?);
            let opcode = if mnemonic == "fcvtzs" {
                0x9e780000
            } else {
                0x9e700000
            };
            Ok((opcode | rn.num << 5 | rd.num, None))
        }
        "scvtf" => {
            count(2)?;
            let (rd, rn) = (dreg(operands[0])?, xreg(operands[1])?);
            Ok((0x9e620000 | rn.num << 5 | rd.num, None))
        }
        _ => Err(format!("unknown instruction '{mnemonic}'")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::asm::split_operands;

    /// Encodes one line, returning its word as hex and any fixup.
    fn word(line: &str) -> Result<(String, Option<(FixupKind, String)>)> {
        let line = line.trim();
        let (mnemonic, rest) = line.split_once(char::is_whitespace).unwrap_or((line, ""));
        encode(mnemonic, &split_operands(rest.trim()))
            .map(|(word, fixup)| (format!("{word:08x}"), fixup))
    }

    /// Checks lines against the words GNU as 2.42 writes for them.
    fn check(cases: &[(&str, &str)]) {
        let mut wrong = Vec::new();
        for (line, expected) in cases {
            match word(line) {
                Ok((got, None)) if got == *expected => {}
                other => wrong.push(format!("{line}: got {other:?}, expected {expected}")),
            }
        }
        assert!(wrong.is_empty(), "{}", wrong.join("\n"));
    }

    #[test]
    fn moves_and_arithmetic_match_gnu_as() {
        check(&[
            ("add x16, sp, #0", "910003f0"),
            ("add x16, sp, #4000", "913e83f0"),
            ("add x16, sp, x17", "8b3163f0"),
            ("mov x0, x1", "aa0103e0"),
            ("mov w10, w11", "2a0b03ea"),
            ("mov x29, sp", "910003fd"),
            ("mov sp, x29", "910003bf"),
            ("mov x0, #2", "d2800040"),
            ("mov x8, #94", "d2800bc8"),
            ("mov w10, #0x2b65", "52856caa"),
            ("mov x0, #-4096", "9281ffe0"),
            ("mov x0, #-1", "92800000"),
            ("mov w0, #-1", "12800000"),
            ("mov x9, #0x10000000000000", "d2e00209"),
            ("mov x9, #0x8000000000000000", "d2f00009"),
            ("mov x9, #0x7fffffffffffffff", "92f00009"),
            ("mov x9, #0xfffffffffffff", "92fffe09"),
            ("mov x9, #0x10000", "d2a00029"),
            ("movz x9, #0x7ff0, lsl #48", "d2effe09"),
            ("movk x9, #0x1234, lsl #16", "f2a24689"),
            ("mov x11, #0xcccd", "d29999ab"),
            ("movk x11, #0xcccc, lsl #48", "f2f9998b"),
            ("umulh x12, x9, x11", "9bcb7d2c"),
            ("ldr w0, [x0]", "b9400000"),
            ("orr x9, x9, x12", "aa0c0129"),
            ("lsr x13, x13, x14", "9ace25ad"),
            ("neg x14, x14", "cb0e03ee"),
            ("eor x9, x9, x9, lsr #29", "ca497529"),
            ("ldr x13, [x12], #8", "f840858d"),
            ("and x16, x16, #0xffffffff", "92407e10"),
            ("ldur x13, [x13, #-8]", "f85f81ad"),
            ("ldr x10, [x0, x9]", "f869680a"),
            ("ldr x11, [x1], #8", "f840842b"),
            ("ldrb w10, [x0, x9]", "3869680a"),
            ("ldrb w19, [x20, #3]", "39400e93"),
            ("ldrb w9, [x0, x1]", "38616809"),
            ("subs x9, x9, #8", "f1002129"),
            ("movz x1, #5", "d28000a1"),
            ("add x0, x1, #16", "91004020"),
            ("add x0, sp, #16", "910043e0"),
            ("add sp, sp, #4096", "914007ff"),
            ("add x0, x0, #-8", "d1002000"),
            ("sub sp, sp, #32", "d10083ff"),
            ("sub sp, x29, #48", "d100c3bf"),
            ("add w10, w10, #48", "1100c14a"),
            ("add x0, x1, x2", "8b020020"),
            ("add x8, sp, x8", "8b2863e8"),
            ("sub x8, sp, x8", "cb2863e8"),
            ("add sp, sp, x9", "8b2963ff"),
            ("add x0, sp, x1, lsl #3", "8b216fe0"),
            ("adds x0, sp, x1", "ab2163e0"),
            ("cmp sp, x1", "eb2163ff"),
            ("add x0, x1, x2, lsl #3", "8b020c20"),
            ("add x0, x1, x2, lsr #63", "8b42fc20"),
            ("sub x0, x1, x2", "cb020020"),
            ("adds x0, x1, #1", "b1000420"),
            ("adds x0, x1, x2", "ab020020"),
            ("subs x0, x1, #1", "f1000420"),
            ("subs x0, x1, x2", "eb020020"),
            ("cmp x0, #0", "f100001f"),
            ("cmp x0, #-1", "b100041f"),
            ("cmp x0, x1", "eb01001f"),
            ("cmp w10, #48", "7100c15f"),
            ("cmp w10, w11", "6b0b015f"),
            ("cmp x0, x1, asr #63", "eb81fc1f"),
            ("cmp xzr, xzr", "eb1f03ff"),
            ("cmn x0, #1", "b100041f"),
            ("cmn xzr, xzr", "ab1f03ff"),
            ("neg x0, x1", "cb0103e0"),
            ("negs x0, x1", "eb0103e0"),
            ("adc x0, x1, xzr", "9a1f0020"),
            ("adcs x0, x1, x2", "ba020020"),
            ("sbcs x0, x1, x2", "fa020020"),
            ("mul x0, x1, x2", "9b027c20"),
            ("madd x0, x1, x2, x3", "9b020c20"),
            ("msub x0, x1, x2, x3", "9b028c20"),
            ("msub x0, x1, x2, xzr", "9b02fc20"),
            ("smulh x0, x1, x2", "9b427c20"),
            ("umulh x0, x1, x2", "9bc27c20"),
            ("sdiv x0, x1, x2", "9ac20c20"),
            ("sdiv x0, xzr, x2", "9ac20fe0"),
            ("udiv x0, x1, x2", "9ac20820"),
        ]);
    }

    #[test]
    fn logic_and_shifts_match_gnu_as() {
        check(&[
            ("and x0, x1, #0xff", "92401c20"),
            ("and x0, x1, #-16", "927cec20"),
            ("and x0, x1, #1", "92400020"),
            ("orr x0, x1, #0x8000000000000000", "b2410020"),
            ("orr w10, w10, #32", "321b014a"),
            ("eor x0, x1, #1", "d2400020"),
            ("tst x0, #1", "f240001f"),
            ("tst x19, #7", "f2400a7f"),
            ("tst x0, #0x7fffffffffffffff", "f240f81f"),
            ("tst x0, #9223372036854775807", "f240f81f"),
            ("orr x0, x1, x2", "aa020020"),
            ("orr x0, x1, x2, lsl #52", "aa02d020"),
            ("mvn x0, x1", "aa2103e0"),
            ("lsl x0, x1, #3", "d37df020"),
            ("lsl x19, x20, #1", "d37ffa93"),
            ("lsl x0, x1, #62", "d3420420"),
            ("add x8, x9, x9, lsl #1", "8b090528"),
            ("add x19, x19, x19, lsl #3", "8b130e73"),
            ("add x0, x10, x10, lsl #62", "8b0af940"),
            ("lsl x0, x1, #0", "d340fc20"),
            ("lsr x0, x1, #3", "d343fc20"),
            ("asr x0, x1, #63", "937ffc20"),
            ("lsl x0, x1, x2", "9ac22020"),
            ("lsr x0, x1, x2", "9ac22420"),
            ("ubfx x0, x1, #52, #11", "d374f820"),
            ("clz x0, x1", "dac01020"),
            ("rbit x0, x1", "dac00020"),
            ("rbit x9, x9", "dac00129"),
            ("csel x0, x1, x2, ne", "9a821020"),
            ("csel x0, x1, xzr, gt", "9a9fc020"),
            ("cset x0, eq", "9a9f17e0"),
            ("cset x0, lt", "9a9fa7e0"),
            ("cneg x0, x1, lt", "da81a420"),
            ("cneg x0, x0, lo", "da802400"),
            ("csel x0, x10, x9, hs", "9a892140"),
            ("lsr w9, w9, #6", "53067d29"),
            ("lsr x0, x21, #4", "d344fea0"),
            ("ubfx x0, x21, #0, #4", "d3400ea0"),
            ("add x0, x0, x9, lsl #4", "8b091000"),
            ("mov x9, #-1", "92800009"),
            ("cmp w9, w20", "6b14013f"),
            ("cmp w9, #128", "7102013f"),
            ("strb w9, [x23, x8]", "38286ae9"),
            ("strb wzr, [x23, x8]", "38286aff"),
            ("strb w9, [x10], #1", "38001549"),
            ("ldur x0, [x0, #-16]", "f85f0000"),
            ("stur x0, [x20, #-16]", "f81f0280"),
            ("stp x12, x9, [x0]", "a900240c"),
            ("strb wzr, [x0, x12]", "382c681f"),
            ("add x0, x0, x9, lsl #5", "8b091400"),
            ("add x0, x0, #17", "91004400"),
            ("cmp w9, #192", "7103013f"),
            ("csel x1, x10, x1, hi", "9a818141"),
            ("ldur x10, [x1, #-16]", "f85f002a"),
            ("sub x10, x10, x1", "cb01014a"),
        ]);
    }

    #[test]
    fn loads_and_stores_match_gnu_as() {
        check(&[
            ("stp xzr, x17, [x16]", "a900461f"),
            ("ldur x9, [x19, #-16]", "f85f0269"),
            ("ldr x0, [x1]", "f9400020"),
            ("ldr x0, [x1, #8]", "f9400420"),
            ("ldr x0, [x1, #-8]", "f85f8020"),
            ("ldr x0, [x1, #4]", "f8404020"),
            ("ldr x0, [sp, #16]", "f9400be0"),
            ("ldr x0, [x1, #8]!", "f8408c20"),
            ("ldr x0, [x1], #8", "f8408420"),
            ("ldr x0, [x1, x2, lsl #3]", "f8627820"),
            ("ldp x9, x10, [x0]", "a9402809"),
            ("str x1, [x10, x9, lsl #3]", "f8297941"),
            ("ldur x19, [x20, #-16]", "f85f0293"),
            ("ldr x0, [x1, x2]", "f8626820"),
            ("ldr x0, [sp, x2]", "f8626be0"),
            ("ldr w0, [x1]", "b9400020"),
            ("ldr d0, [x1, #8]", "fd400420"),
            ("ldrb w0, [x1]", "39400020"),
            ("ldrb w0, [x1, #3]", "39400c20"),
            ("ldrb w0, [x1, x2]", "38626820"),
            ("ldrb w0, [x1], #1", "38401420"),
            ("ldrsw x0, [x1]", "b9800020"),
            ("str x0, [sp, #-16]!", "f81f0fe0"),
            ("str x0, [x1, #8]", "f9000420"),
            ("str xzr, [x1]", "f900003f"),
            ("str w0, [x1]", "b9000020"),
            ("str d0, [sp]", "fd0003e0"),
            ("strb w0, [x1], #1", "38001420"),
            ("strb wzr, [x1]", "3900003f"),
            ("strb w0, [x1, #-1]!", "381ffc20"),
            ("strh w0, [x1]", "79000020"),
            ("strh w0, [x1, #2]", "79000420"),
            ("ldur x0, [x1, #-8]", "f85f8020"),
            ("ldur x0, [x1, #8]", "f8408020"),
            ("stur x0, [x29, #-8]", "f81f83a0"),
            ("ldp x29, x30, [sp], #16", "a8c17bfd"),
            ("ldp x19, x20, [sp, #16]", "a94153f3"),
            ("stp x29, x30, [sp, #-16]!", "a9bf7bfd"),
            ("stp x19, x20, [sp, #16]", "a90153f3"),
            ("stp x0, x1, [x2]", "a9000440"),
        ]);
    }

    #[test]
    fn vectors_of_two_doubles_match_gnu_as() {
        check(&[
            ("ldr q16, [x16]", "3dc00210"),
            ("ldr q31, [x17]", "3dc0023f"),
            ("str q16, [x16]", "3d800210"),
            ("str q20, [x17]", "3d800234"),
            ("add x16, x9, x8, lsl #3", "8b080d30"),
            ("add x17, x21, x8, lsl #3", "8b080eb1"),
            ("fadd v16.2d, v16.2d, v17.2d", "4e71d610"),
            ("fsub v16.2d, v17.2d, v18.2d", "4ef2d630"),
            ("fmul v20.2d, v21.2d, v31.2d", "6e7fdeb4"),
            ("fdiv v16.2d, v16.2d, v17.2d", "6e71fe10"),
            ("add v16.2d, v16.2d, v17.2d", "4ef18610"),
            ("sub v30.2d, v16.2d, v17.2d", "6ef1861e"),
            ("fneg v16.2d, v17.2d", "6ee0fa30"),
            ("neg v16.2d, v17.2d", "6ee0ba30"),
            ("dup v16.2d, x0", "4e080c10"),
            ("dup v31.2d, x16", "4e080e1f"),
            ("fsqrt v0.2d, v0.2d", "6ee1f800"),
            ("fsqrt v5.2d, v6.2d", "6ee1f8c5"),
            ("ins v0.d[1], v1.d[0]", "6e180420"),
            ("ins v0.d[1], v31.d[0]", "6e1807e0"),
            ("ins v1.d[1], v2.d[0]", "6e180441"),
            ("ins v3.d[0], v4.d[1]", "6e084483"),
            ("dup d0, v0.d[1]", "5e180400"),
            ("dup d17, v0.d[1]", "5e180411"),
            ("dup d1, v3.d[0]", "5e080461"),
            ("cmeq v16.2d, v16.2d, v17.2d", "6ef18e10"),
            ("cmeq v0.2d, v1.2d, v31.2d", "6eff8c20"),
            ("dup v17.16b, w10", "4e010d51"),
            ("dup v1.16b, w2", "4e010c41"),
            ("cmeq v18.16b, v16.16b, #0", "4e209a12"),
            ("cmeq v16.16b, v16.16b, v17.16b", "6e318e10"),
            ("shrn v16.8b, v16.8h, #4", "0f0c8610"),
            ("shrn v2.8b, v3.8h, #4", "0f0c8462"),
            ("rbit x10, x10", "dac0014a"),
            ("clz x10, x10", "dac0114a"),
            ("lsr x10, x10, x11", "9acb254a"),
            ("add x0, x9, x10, lsr #2", "8b4a0920"),
            ("and x9, x0, #-16", "927cec09"),
            ("orr v16.16b, v16.16b, v18.16b", "4eb21e10"),
            ("fcmeq v16.2d, v16.2d, v17.2d", "4e71e610"),
            ("fcmeq v3.2d, v4.2d, v5.2d", "4e65e483"),
            ("add x17, x11, x9, lsl #3", "8b090d71"),
            ("and x16, x16, #-2", "927ffa10"),
            ("cmn x11, #2", "b100097f"),
            ("ands x10, x10, #-2", "f27ff94a"),
            ("sub x10, x10, #1", "d100054a"),
            ("eor v16.16b, v16.16b, v16.16b", "6e301e10"),
            ("fcmeq v17.2d, v16.2d, #0.0", "4ee0da11"),
            ("addp d17, v17.2d", "5ef1ba31"),
            ("uaddlv h17, v17.16b", "6e303a31"),
            ("uaddlv h0, v31.16b", "6e303be0"),
            ("fmov x16, d17", "9e660230"),
            ("fneg d3, d17", "1e614223"),
            ("fabs d3, d16", "1e60c203"),
            ("fabs d0, d1", "1e60c020"),
            ("and x9, x10, #0x7fffffffffffffff", "9240f949"),
            ("fmov d5, xzr", "9e6703e5"),
            ("ldr d4, [x17, x20, lsl #3]", "fc747a24"),
            ("str d20, [x17, x11, lsl #3]", "fc2b7a34"),
            ("mov v16.16b, v17.16b", "4eb11e30"),
            ("and v16.16b, v17.16b, v18.16b", "4e321e30"),
            ("orr v31.16b, v16.16b, v20.16b", "4eb41e1f"),
            ("eor v20.16b, v31.16b, v16.16b", "6e301ff4"),
            ("and x3, x4, #-256", "9278dc83"),
            ("eor x0, x1, #255", "d2401c20"),
            ("mvn x5, x6", "aa2603e5"),
            ("asr x1, x2, x3", "9ac32841"),
        ]);
    }

    #[test]
    fn sve_forms_match_gnu_as() {
        check(&[
            ("whilelo p0.d, x10, x11", "25eb1d40"),
            ("whilelo p0.d, xzr, x11", "25eb1fe0"),
            ("ld1d {z16.d}, p0/z, [x16, x10, lsl #3]", "a5ea4210"),
            ("ld1d {z31.d}, p0/z, [x9, x10, lsl #3]", "a5ea413f"),
            ("ld1d {z20.d}, p0/z, [x21, x10, lsl #3]", "a5ea42b4"),
            ("st1d {z16.d}, p0, [x16, x10, lsl #3]", "e5ea4210"),
            ("st1d {z31.d}, p0, [x22, x10, lsl #3]", "e5ea42df"),
            ("fadd z16.d, z17.d, z18.d", "65d20230"),
            ("fadd z31.d, z30.d, z29.d", "65dd03df"),
            ("fsub z16.d, z17.d, z18.d", "65d20630"),
            ("fmul z16.d, z17.d, z18.d", "65d20a30"),
            ("add z16.d, z17.d, z18.d", "04f20230"),
            ("sub z16.d, z17.d, z18.d", "04f20630"),
            ("mul z16.d, z17.d, z18.d", "04f26230"),
            ("mul z31.d, z3.d, z20.d", "04f4607f"),
            ("and z16.d, z17.d, z18.d", "04323230"),
            ("orr z31.d, z16.d, z20.d", "0474321f"),
            ("eor z20.d, z31.d, z16.d", "04b033f4"),
            ("fdiv z16.d, p0/m, z16.d, z18.d", "65cd8250"),
            ("fdiv z31.d, p0/m, z31.d, z17.d", "65cd823f"),
            ("fdivr z18.d, p0/m, z18.d, z16.d", "65cc8212"),
            ("fneg z16.d, p0/m, z17.d", "04dda230"),
            ("fneg z20.d, p0/m, z20.d", "04dda294"),
            ("neg z16.d, p0/m, z17.d", "04d7a230"),
            ("movprfx z16, z17", "0420be30"),
            ("movprfx z20, z16", "0420be14"),
            ("dup z16.d, x17", "05e03a30"),
            ("dup z31.d, x3", "05e0387f"),
            ("fcmeq p1.d, p0/z, z16.d, #0.0", "65d22201"),
            ("fcmeq p1.d, p0/z, z31.d, #0.0", "65d223e1"),
            ("ptest p0, p1.b", "2550c020"),
            ("incd x10", "04f0e3ea"),
            ("incd x5", "04f0e3e5"),
        ]);
        for line in [
            "fdiv z16.d, p0/m, z17.d, z18.d",
            "fadd z16.s, z17.s, z18.s",
            "ld1d {z16.d}, p0/m, [x16, x10, lsl #3]",
            "ld1d {z16.d}, p0/z, [x16, x10, lsl #2]",
            "st1d {z16.d}, p0/z, [x16, x10, lsl #3]",
            "fcmeq p1.d, p0/z, z16.d, #1.0",
            "whilelo p0.d, w10, w11",
            "dup z16.d, w3",
            "fadd z32.d, z17.d, z18.d",
            "whilelo p16.d, x10, x11",
            "incd w10",
        ] {
            assert!(word(line).is_err(), "{line}");
        }
    }

    #[test]
    fn floats_and_control_match_gnu_as() {
        check(&[
            ("fmov d0, x1", "9e670020"),
            ("fmov x0, d1", "9e660020"),
            ("fmov d0, xzr", "9e6703e0"),
            ("fmov d0, #1.0", "1e6e1000"),
            ("fmov d17, #-2.0", "1e701011"),
            ("fmov d3, #0.125", "1e681003"),
            ("fmov d4, #31.0", "1e67f004"),
            ("fadd d0, d1, d2", "1e622820"),
            ("fsub d0, d1, d2", "1e623820"),
            ("fmul d0, d1, d2", "1e620820"),
            ("fdiv d0, d1, d2", "1e621820"),
            ("fcmp d0, d1", "1e612000"),
            ("fcmp d1, #0.0", "1e602028"),
            ("fcvtzs x0, d1", "9e780020"),
            ("fcvtms x0, d0", "9e700000"),
            ("fcvtms x5, d17", "9e700225"),
            ("scvtf d0, x1", "9e620020"),
            ("fsqrt d0, d0", "1e61c000"),
            ("ror x0, x1, #57", "93c1e420"),
            ("ror x9, x9, #19", "93c94d29"),
            ("ror x10, x11, #1", "93cb056a"),
            ("fsqrt d3, d2", "1e61c043"),
            ("scvtf d0, xzr", "9e6203e0"),
            ("ret", "d65f03c0"),
            ("blr x17", "d63f0220"),
            ("blr x3", "d63f0060"),
            ("svc #0", "d4000001"),
            ("dsb sy", "d5033f9f"),
            ("ldxr x16, [x9]", "c85f7d30"),
            ("ldaxr x1, [x0]", "c85ffc01"),
            ("stxr w2, x1, [x0]", "c8027c01"),
            ("stlxr w17, x16, [x9]", "c811fd30"),
            ("ldar x1, [x0]", "c8dffc01"),
            ("ldar w2, [x0]", "88dffc02"),
            ("stlr x16, [x9]", "c89ffd30"),
            ("dmb ish", "d5033bbf"),
        ]);
    }

    #[test]
    fn labels_become_fixups() {
        for (line, word_hex, kind) in [
            ("b .L1", "14000000", FixupKind::Arm64Branch26),
            ("bl .L1", "94000000", FixupKind::Arm64Branch26),
            ("b.ne .L1", "54000001", FixupKind::Arm64Branch19),
            ("cbz x0, .L1", "b4000000", FixupKind::Arm64Branch19),
            ("cbnz w1, .L1", "35000001", FixupKind::Arm64Branch19),
            ("tbz x0, #63, .L1", "b6f80000", FixupKind::Arm64Branch14),
            ("tbnz w2, #3, .L1", "37180002", FixupKind::Arm64Branch14),
            ("adrp x16, .L1", "90000010", FixupKind::Arm64AdrpPage21),
            (
                "add x0, x16, :lo12:.L1",
                "91000200",
                FixupKind::Arm64AddLo12,
            ),
            (
                "ldr x0, [x16, :lo12:.L1]",
                "f9400200",
                FixupKind::Arm64LdStLo12(3),
            ),
            (
                "ldr d3, [x16, :lo12:.L1]",
                "fd400203",
                FixupKind::Arm64LdStLo12(3),
            ),
            (
                "ldr d31, [x16, :lo12:.L1]",
                "fd40021f",
                FixupKind::Arm64LdStLo12(3),
            ),
            (
                "strb w0, [x16, :lo12:.L1]",
                "39000200",
                FixupKind::Arm64LdStLo12(0),
            ),
        ] {
            assert_eq!(
                word(line),
                Ok((word_hex.to_string(), Some((kind, ".L1".to_string())))),
                "{line}"
            );
        }
    }

    #[test]
    fn logical_immediates_round_trip() {
        // decodes `N:immr:imms` back into the value it repeats
        fn decode(fields: u32, width: u32) -> u64 {
            let n = fields >> 22 & 1;
            let immr = fields >> 16 & 0x3f;
            let imms = fields >> 10 & 0x3f;
            let len = 31 - ((n << 6) | (!imms & 0x3f)).leading_zeros();
            let size = 1u32 << len;
            let ones = (imms & (size - 1)) + 1;
            let element = if ones == 64 {
                u64::MAX
            } else {
                (1u64 << ones) - 1
            };
            let mask = if size == 64 {
                u64::MAX
            } else {
                (1u64 << size) - 1
            };
            let rotated = if immr == 0 {
                element
            } else {
                ((element >> immr) | (element << (size - immr))) & mask
            };
            let mut value = 0;
            for i in (0..width).step_by(size as usize) {
                value |= rotated << i;
            }
            value
        }
        for value in [
            1u64,
            0xff,
            0x8000000000000000,
            0x5555555555555555,
            0xfff0,
            !0xf,
        ] {
            let fields = bitmask(value, 64).unwrap();
            assert_eq!(decode(fields, 64), value, "{value:#x}");
        }
        assert_eq!(bitmask(0, 64), None);
        assert_eq!(bitmask(u64::MAX, 64), None);
        assert_eq!(bitmask(0x1234, 64), None);
        assert_eq!(decode(bitmask(0xff00ff00, 32).unwrap(), 32), 0xff00ff00);
    }

    #[test]
    fn bad_operands_are_errors() {
        for (line, error) in [
            ("frob x0", "unknown instruction 'frob'"),
            (
                "mov x0, #0x1234567",
                "0x1234567 cannot be moved in one instruction",
            ),
            (
                "add x0, w1, w2",
                "operands must all be 64-bit or all 32-bit",
            ),
            ("and x0, x1, #3", ""),
            ("and x0, x1, #5", "#5 is not a logical immediate"),
            ("ldr x0, [x1, #32768]", "offset 32768 is out of range"),
            ("ret x0", "'ret' takes 0 operands, but 1 were given"),
            ("b.xx .L1", "bad condition 'xx'"),
            ("mov x31, x0", "bad register 'x31'"),
        ] {
            match word(line) {
                Ok(_) if error.is_empty() => {}
                result => assert_eq!(result, Err(error.to_string()), "{line}"),
            }
        }
    }
}
