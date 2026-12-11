//! The arm64 runtime of `bytes`, which mirrors `x64/bytes.rs` routine for routine, under the same
//! labels and contracts, with arguments in `x0` and up and results in `x0`.

use super::{pop_frame, push_frame};
use crate::codegen::AssemblyGenerator;
use crate::stdlib::gui::MAX_SCALED;

/// Emits the routines `used` lists, as `x64::bytes::bytes_runtime` describes them.
pub fn bytes_runtime(r#gen: &mut dyn AssemblyGenerator, used: &[&str]) {
    let uses = |label: &str| used.contains(&label);
    if uses("stone.bytes_eq") {
        // x9 holds the length and x11 the position
        r#gen.emit("stone.bytes_eq:");
        r#gen.emit("\tldur\tx9, [x0, #-16]");
        r#gen.emit("\tldur\tx10, [x1, #-16]");
        r#gen.emit("\tcmp\tx9, x10");
        r#gen.emit("\tb.ne\t.Lbytes_eq_no");
        r#gen.emit("\tmov\tx11, #0");
        r#gen.emit(".Lbytes_eq_next:");
        r#gen.emit("\tcmp\tx11, x9");
        r#gen.emit("\tb.hs\t.Lbytes_eq_yes");
        r#gen.emit("\tldrb\tw12, [x0, x11]");
        r#gen.emit("\tldrb\tw13, [x1, x11]");
        r#gen.emit("\tcmp\tw12, w13");
        r#gen.emit("\tb.ne\t.Lbytes_eq_no");
        r#gen.emit("\tadd\tx11, x11, #1");
        r#gen.emit("\tb\t.Lbytes_eq_next");
        r#gen.emit(".Lbytes_eq_yes:");
        r#gen.emit("\tmov\tx0, #1");
        r#gen.emit("\tret");
        r#gen.emit(".Lbytes_eq_no:");
        r#gen.emit("\tmov\tx0, #0");
        r#gen.emit("\tret");
    }
    if uses("stone.bytes_cmp") {
        // x9 and x10 hold the lengths, x11 the shorter, and x12 the position
        r#gen.emit("stone.bytes_cmp:");
        r#gen.emit("\tldur\tx9, [x0, #-16]");
        r#gen.emit("\tldur\tx10, [x1, #-16]");
        r#gen.emit("\tcmp\tx9, x10");
        r#gen.emit("\tcsel\tx11, x9, x10, lo");
        r#gen.emit("\tmov\tx12, #0");
        r#gen.emit(".Lbytes_cmp_next:");
        r#gen.emit("\tcmp\tx12, x11");
        r#gen.emit("\tb.hs\t.Lbytes_cmp_lengths");
        r#gen.emit("\tldrb\tw13, [x0, x12]");
        r#gen.emit("\tldrb\tw14, [x1, x12]");
        r#gen.emit("\tcmp\tw13, w14");
        r#gen.emit("\tb.ne\t.Lbytes_cmp_differ");
        r#gen.emit("\tadd\tx12, x12, #1");
        r#gen.emit("\tb\t.Lbytes_cmp_next");
        // one starts the other, so the shorter comes first
        r#gen.emit(".Lbytes_cmp_lengths:");
        r#gen.emit("\tmov\tx0, #0");
        r#gen.emit("\tcmp\tx9, x10");
        r#gen.emit("\tb.eq\t.Lbytes_cmp_done");
        r#gen.emit(".Lbytes_cmp_differ:");
        r#gen.emit("\tmov\tx0, #1");
        r#gen.emit("\tmov\tx15, #-1");
        r#gen.emit("\tcsel\tx0, x15, x0, lo");
        r#gen.emit(".Lbytes_cmp_done:");
        r#gen.emit("\tret");
    }
    if uses("stone.bytes_find") {
        // x9 holds the length searched, x10 the length sought, x11 where a match may start, and
        // x13 how far it matched
        r#gen.emit("stone.bytes_find:");
        r#gen.emit("\tldur\tx9, [x0, #-16]");
        r#gen.emit("\tldur\tx10, [x1, #-16]");
        r#gen.emit("\tmov\tx11, #0");
        r#gen.emit(".Lbytes_find_start:");
        r#gen.emit("\tadd\tx12, x11, x10");
        r#gen.emit("\tcmp\tx12, x9");
        r#gen.emit("\tb.hi\t.Lbytes_find_none");
        r#gen.emit("\tmov\tx13, #0");
        r#gen.emit(".Lbytes_find_next:");
        r#gen.emit("\tcmp\tx13, x10");
        r#gen.emit("\tb.hs\t.Lbytes_find_found");
        r#gen.emit("\tadd\tx14, x11, x13");
        r#gen.emit("\tldrb\tw15, [x0, x14]");
        r#gen.emit("\tldrb\tw16, [x1, x13]");
        r#gen.emit("\tcmp\tw15, w16");
        r#gen.emit("\tb.ne\t.Lbytes_find_on");
        r#gen.emit("\tadd\tx13, x13, #1");
        r#gen.emit("\tb\t.Lbytes_find_next");
        r#gen.emit(".Lbytes_find_on:");
        r#gen.emit("\tadd\tx11, x11, #1");
        r#gen.emit("\tb\t.Lbytes_find_start");
        r#gen.emit(".Lbytes_find_found:");
        r#gen.emit("\tmov\tx0, x11");
        r#gen.emit("\tret");
        r#gen.emit(".Lbytes_find_none:");
        r#gen.emit("\tmov\tx0, #-1");
        r#gen.emit("\tret");
    }
    if uses("stone.bytes_slice_of") {
        slice_of(r#gen);
    }
    if uses("stone.bytes_append_slice") {
        append_slice(r#gen);
    }
    if uses("stone.bytes_push") {
        push(r#gen);
    }
    if uses("stone.bytes_check") {
        // x9 holds the count, x10 the values, and x11 the position
        r#gen.emit("stone.bytes_check:");
        r#gen.emit("\tldr\tx9, [x0]");
        r#gen.emit("\tldr\tx10, [x0, #16]");
        r#gen.emit("\tmov\tx11, #0");
        r#gen.emit(".Lbytes_check_next:");
        r#gen.emit("\tcmp\tx11, x9");
        r#gen.emit("\tb.hs\t.Lbytes_check_none");
        // unsigned, so a negative value is out of range too
        r#gen.emit("\tldr\tx12, [x10, x11, lsl #3]");
        r#gen.emit("\tcmp\tx12, #255");
        r#gen.emit("\tb.hi\t.Lbytes_check_found");
        r#gen.emit("\tadd\tx11, x11, #1");
        r#gen.emit("\tb\t.Lbytes_check_next");
        r#gen.emit(".Lbytes_check_none:");
        r#gen.emit("\tmov\tx0, #-1");
        r#gen.emit("\tret");
        r#gen.emit(".Lbytes_check_found:");
        r#gen.emit("\tmov\tx0, x11");
        r#gen.emit("\tret");
    }
    if uses("stone.bytes_from_list") {
        // x19 holds the list; x9 the count, x10 the values, and x11 the position
        r#gen.emit("stone.bytes_from_list:");
        push_frame(r#gen, &["x19", "x20"]);
        r#gen.emit("\tmov\tx19, x0");
        r#gen.emit("\tldr\tx0, [x19]");
        r#gen.emit("\tbl\tstone.str_new");
        r#gen.emit("\tldr\tx9, [x19]");
        r#gen.emit("\tldr\tx10, [x19, #16]");
        r#gen.emit("\tmov\tx11, #0");
        r#gen.emit(".Lbytes_from_list_next:");
        r#gen.emit("\tcmp\tx11, x9");
        r#gen.emit("\tb.hs\t.Lbytes_from_list_done");
        r#gen.emit("\tldr\tx12, [x10, x11, lsl #3]");
        r#gen.emit("\tstrb\tw12, [x0, x11]");
        r#gen.emit("\tadd\tx11, x11, #1");
        r#gen.emit("\tb\t.Lbytes_from_list_next");
        r#gen.emit(".Lbytes_from_list_done:");
        pop_frame(r#gen, &["x19", "x20"]);
    }
    if uses("stone.gui_pack") {
        pack(r#gen);
    }
    if uses("stone.gui_pack_scaled") {
        pack_scaled(r#gen);
    }
}

/// Emits `stone.gui_pack_scaled`, as `x64::bytes` does, for the list in `x0`, the size in `x1`
/// and `x2`, the new size in `x3` and `x4`, and the format in `x5`.
fn pack_scaled(r#gen: &mut dyn AssemblyGenerator) {
    let saved = ["x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26"];
    // x19 holds the colors, x20 the width, x21 the height, x22 the new width, x23 the new
    // height, x24 the format, x25 the colors' count, and x26 the new bytes; x10 points where
    // the next pixel's bytes go, x9 counts rows, x11 is where the row taken starts, x12 counts
    // pixels, x13 is the pixel of the row taken, x14 the running sum, and x15 the color
    r#gen.emit("stone.gui_pack_scaled:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tmov\tx21, x2");
    r#gen.emit("\tmov\tx22, x3");
    r#gen.emit("\tmov\tx23, x4");
    r#gen.emit("\tmov\tx24, x5");
    // no bytes unless every size is from 1 to MAX_SCALED, which as unsigned is one test each
    r#gen.emit(&format!("\tmov\tx9, #{}", MAX_SCALED - 1));
    for reg in ["x20", "x21", "x22", "x23"] {
        r#gen.emit(&format!("\tsub\tx10, {reg}, #1"));
        r#gen.emit("\tcmp\tx10, x9");
        r#gen.emit("\tb.hi\t.Lgui_pack_scaled_empty");
    }
    r#gen.emit("\tmul\tx9, x22, x23");
    r#gen.emit("\tlsl\tx0, x9, #2");
    r#gen.emit("\tcmp\tx24, #1");
    r#gen.emit("\tb.ls\t.Lgui_pack_scaled_sized");
    r#gen.emit("\tcmp\tx24, #3");
    r#gen.emit("\tb.eq\t.Lgui_pack_scaled_sized");
    r#gen.emit("\tsub\tx0, x0, x9");
    r#gen.emit(".Lgui_pack_scaled_sized:");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tmov\tx26, x0");
    r#gen.emit("\tmov\tx10, x0");
    r#gen.emit("\tldr\tx25, [x19]");
    r#gen.emit("\tldr\tx19, [x19, #16]");
    r#gen.emit("\tmov\tx9, #0");
    r#gen.emit(".Lgui_pack_scaled_row:");
    r#gen.emit("\tcmp\tx9, x23");
    r#gen.emit("\tb.hs\t.Lgui_pack_scaled_done");
    r#gen.emit("\tmul\tx11, x9, x21");
    r#gen.emit("\tudiv\tx11, x11, x23");
    r#gen.emit("\tmul\tx11, x11, x20");
    r#gen.emit("\tmov\tx12, #0");
    r#gen.emit("\tmov\tx13, #0");
    r#gen.emit("\tmov\tx14, #0");
    r#gen.emit(".Lgui_pack_scaled_next:");
    r#gen.emit("\tcmp\tx12, x22");
    r#gen.emit("\tb.hs\t.Lgui_pack_scaled_rowed");
    r#gen.emit("\tadd\tx12, x12, #1");
    // a pixel past the colors is black
    r#gen.emit("\tadd\tx16, x11, x13");
    r#gen.emit("\tmov\tx15, #0");
    r#gen.emit("\tcmp\tx16, x25");
    r#gen.emit("\tb.hs\t.Lgui_pack_scaled_color");
    r#gen.emit("\tldr\tx15, [x19, x16, lsl #3]");
    r#gen.emit(".Lgui_pack_scaled_color:");
    r#gen.emit("\tlsr\tx16, x15, #8");
    r#gen.emit("\tlsr\tx17, x15, #16");
    r#gen.emit("\tcmp\tx24, #1");
    r#gen.emit("\tb.eq\t.Lgui_pack_scaled_xrgb");
    r#gen.emit("\tb.lo\t.Lgui_pack_scaled_bgrx");
    r#gen.emit("\tcmp\tx24, #3");
    r#gen.emit("\tb.eq\t.Lgui_pack_scaled_bgra");
    r#gen.emit("\tstrb\tw17, [x10]");
    r#gen.emit("\tstrb\tw16, [x10, #1]");
    r#gen.emit("\tstrb\tw15, [x10, #2]");
    r#gen.emit("\tadd\tx10, x10, #3");
    r#gen.emit("\tb\t.Lgui_pack_scaled_step");
    r#gen.emit(".Lgui_pack_scaled_bgrx:");
    r#gen.emit("\tstrb\tw15, [x10]");
    r#gen.emit("\tstrb\tw16, [x10, #1]");
    r#gen.emit("\tstrb\tw17, [x10, #2]");
    r#gen.emit("\tstrb\twzr, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    r#gen.emit("\tb\t.Lgui_pack_scaled_step");
    r#gen.emit(".Lgui_pack_scaled_bgra:");
    r#gen.emit("\tstrb\tw15, [x10]");
    r#gen.emit("\tstrb\tw16, [x10, #1]");
    r#gen.emit("\tstrb\tw17, [x10, #2]");
    r#gen.emit("\tlsr\tx16, x15, #24");
    r#gen.emit("\tstrb\tw16, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    r#gen.emit("\tb\t.Lgui_pack_scaled_step");
    r#gen.emit(".Lgui_pack_scaled_xrgb:");
    r#gen.emit("\tstrb\twzr, [x10]");
    r#gen.emit("\tstrb\tw17, [x10, #1]");
    r#gen.emit("\tstrb\tw16, [x10, #2]");
    r#gen.emit("\tstrb\tw15, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    // the pixel taken moves on by one each time the sum of widths passes the new width
    r#gen.emit(".Lgui_pack_scaled_step:");
    r#gen.emit("\tadd\tx14, x14, x20");
    r#gen.emit(".Lgui_pack_scaled_carry:");
    r#gen.emit("\tcmp\tx14, x22");
    r#gen.emit("\tb.lo\t.Lgui_pack_scaled_next");
    r#gen.emit("\tsub\tx14, x14, x22");
    r#gen.emit("\tadd\tx13, x13, #1");
    r#gen.emit("\tb\t.Lgui_pack_scaled_carry");
    r#gen.emit(".Lgui_pack_scaled_rowed:");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tb\t.Lgui_pack_scaled_row");
    r#gen.emit(".Lgui_pack_scaled_empty:");
    r#gen.emit("\tmov\tx0, #0");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tmov\tx26, x0");
    r#gen.emit(".Lgui_pack_scaled_done:");
    r#gen.emit("\tmov\tx0, x26");
    pop_frame(r#gen, &saved);
}

/// Emits `stone.gui_pack`, as `x64::bytes` does, for the list in `x0`, the first position in
/// `x1`, the count in `x2`, and the format in `x3`.
fn pack(r#gen: &mut dyn AssemblyGenerator) {
    let saved = ["x19", "x20", "x21", "x22"];
    // x19 holds the list, x20 the first position, x21 the count, and x22 the format; x9 points
    // at the colors, x10 where the next color's bytes go, and x11 counts
    r#gen.emit("stone.gui_pack:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tmov\tx22, x3");
    r#gen.emit("\tldr\tx9, [x19]");
    // the range is cut to the list
    r#gen.emit("\tcmp\tx1, #0");
    r#gen.emit("\tcsel\tx1, xzr, x1, lt");
    r#gen.emit("\tcmp\tx1, x9");
    r#gen.emit("\tcsel\tx20, x9, x1, gt");
    r#gen.emit("\tsub\tx9, x9, x20");
    r#gen.emit("\tcmp\tx2, #0");
    r#gen.emit("\tcsel\tx2, xzr, x2, lt");
    r#gen.emit("\tcmp\tx2, x9");
    r#gen.emit("\tcsel\tx21, x9, x2, gt");
    r#gen.emit("\tlsl\tx0, x21, #2");
    r#gen.emit("\tcmp\tx22, #1");
    r#gen.emit("\tb.ls\t.Lgui_pack_sized");
    r#gen.emit("\tcmp\tx22, #3");
    r#gen.emit("\tb.eq\t.Lgui_pack_sized");
    r#gen.emit("\tsub\tx0, x0, x21");
    r#gen.emit(".Lgui_pack_sized:");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tldr\tx9, [x19, #16]");
    r#gen.emit("\tadd\tx9, x9, x20, lsl #3");
    r#gen.emit("\tmov\tx10, x0");
    r#gen.emit("\tmov\tx11, #0");
    r#gen.emit(".Lgui_pack_next:");
    r#gen.emit("\tcmp\tx11, x21");
    r#gen.emit("\tb.hs\t.Lgui_pack_done");
    r#gen.emit("\tldr\tx12, [x9, x11, lsl #3]");
    r#gen.emit("\tadd\tx11, x11, #1");
    r#gen.emit("\tlsr\tx13, x12, #8");
    r#gen.emit("\tlsr\tx14, x12, #16");
    r#gen.emit("\tcmp\tx22, #1");
    r#gen.emit("\tb.eq\t.Lgui_pack_xrgb");
    r#gen.emit("\tb.lo\t.Lgui_pack_bgrx");
    r#gen.emit("\tcmp\tx22, #3");
    r#gen.emit("\tb.eq\t.Lgui_pack_bgra");
    r#gen.emit("\tstrb\tw14, [x10]");
    r#gen.emit("\tstrb\tw13, [x10, #1]");
    r#gen.emit("\tstrb\tw12, [x10, #2]");
    r#gen.emit("\tadd\tx10, x10, #3");
    r#gen.emit("\tb\t.Lgui_pack_next");
    r#gen.emit(".Lgui_pack_bgrx:");
    r#gen.emit("\tstrb\tw12, [x10]");
    r#gen.emit("\tstrb\tw13, [x10, #1]");
    r#gen.emit("\tstrb\tw14, [x10, #2]");
    r#gen.emit("\tstrb\twzr, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    r#gen.emit("\tb\t.Lgui_pack_next");
    r#gen.emit(".Lgui_pack_bgra:");
    r#gen.emit("\tstrb\tw12, [x10]");
    r#gen.emit("\tstrb\tw13, [x10, #1]");
    r#gen.emit("\tstrb\tw14, [x10, #2]");
    r#gen.emit("\tlsr\tx15, x12, #24");
    r#gen.emit("\tstrb\tw15, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    r#gen.emit("\tb\t.Lgui_pack_next");
    r#gen.emit(".Lgui_pack_xrgb:");
    r#gen.emit("\tstrb\twzr, [x10]");
    r#gen.emit("\tstrb\tw14, [x10, #1]");
    r#gen.emit("\tstrb\tw13, [x10, #2]");
    r#gen.emit("\tstrb\tw12, [x10, #3]");
    r#gen.emit("\tadd\tx10, x10, #4");
    r#gen.emit("\tb\t.Lgui_pack_next");
    r#gen.emit(".Lgui_pack_done:");
    pop_frame(r#gen, &saved);
}

/// Emits `stone.bytes_slice_of`, as `x64::bytes` does: the bytes themselves, retained, for a
/// slice of all of them, `stone.str_slice` for any other step of 1, and otherwise a copy of each
/// byte picked in turn.
fn slice_of(r#gen: &mut dyn AssemblyGenerator) {
    // x19 holds the bytes, x20 the first index, x21 the step, x22 the count, and x23 the new
    // bytes; x9 holds the length while the bounds are clamped
    let saved = ["x19", "x20", "x21", "x22", "x23"];
    r#gen.emit("stone.bytes_slice_of:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tbl\tstone.str_len");
    r#gen.emit("\tmov\tx9, x0");
    super::builtins::slice_bounds(r#gen, "bytes_slice_of");
    r#gen.emit("\tcmp\tx21, #1");
    r#gen.emit("\tb.ne\t.Lbytes_slice_of_each");
    // bytes never change, so a slice of all of them is them, shared
    r#gen.emit("\tcbnz\tx20, .Lbytes_slice_of_run");
    r#gen.emit("\tcmp\tx22, x9");
    r#gen.emit("\tb.ne\t.Lbytes_slice_of_run");
    r#gen.emit("\tldur\tx9, [x19, #-8]");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tstur\tx9, [x19, #-8]");
    r#gen.emit("\tmov\tx0, x19");
    r#gen.emit("\tb\t.Lbytes_slice_of_end");
    // a run of them is one copy
    r#gen.emit(".Lbytes_slice_of_run:");
    r#gen.emit("\tadd\tx0, x19, x20");
    r#gen.emit("\tmov\tx1, x22");
    r#gen.emit("\tbl\tstone.str_slice");
    r#gen.emit("\tb\t.Lbytes_slice_of_end");
    // any other step picks them one at a time
    r#gen.emit(".Lbytes_slice_of_each:");
    r#gen.emit("\tmov\tx0, x22");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tmov\tx23, x0");
    r#gen.emit("\tmov\tx12, x20");
    r#gen.emit("\tmov\tx8, #0");
    r#gen.emit(".Lbytes_slice_of_loop:");
    r#gen.emit("\tcmp\tx8, x22");
    r#gen.emit("\tb.ge\t.Lbytes_slice_of_copied");
    r#gen.emit("\tldrb\tw9, [x19, x12]");
    r#gen.emit("\tstrb\tw9, [x23, x8]");
    r#gen.emit("\tadd\tx12, x12, x21");
    r#gen.emit("\tadd\tx8, x8, #1");
    r#gen.emit("\tb\t.Lbytes_slice_of_loop");
    r#gen.emit(".Lbytes_slice_of_copied:");
    r#gen.emit("\tmov\tx0, x23");
    r#gen.emit(".Lbytes_slice_of_end:");
    pop_frame(r#gen, &saved);
}

/// Emits `stone.bytes_push`, as `x64::bytes` does: the bytes in `x0`, owned, and the byte in `x1`,
/// returning the bytes with it after them in `x0`.
fn push(r#gen: &mut dyn AssemblyGenerator) {
    use crate::codegen::context::LARGEST_CLASS;
    // x11 holds the length, and x10 the bytes the block holds past its header
    r#gen.emit("stone.bytes_push:");
    r#gen.emit("\tldur\tx9, [x0, #-8]");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tb.ne\t.Lbytes_push_copy");
    r#gen.emit("\tldur\tx11, [x0, #-16]");
    r#gen.emit("\tldur\tx9, [x0, #-24]");
    r#gen.emit("\tmov\tx10, x9");
    r#gen.emit(&format!("\tcmp\tx9, #{LARGEST_CLASS}"));
    r#gen.emit("\tb.hi\t.Lbytes_push_room");
    r#gen.emit("\tmov\tx10, #1");
    r#gen.emit("\tlsl\tx10, x10, x9");
    r#gen.emit(".Lbytes_push_room:");
    r#gen.emit("\tsub\tx10, x10, #8");
    // the length, the count, the bytes, the new one, and a terminator
    r#gen.emit("\tadd\tx12, x11, #18");
    r#gen.emit("\tcmp\tx12, x10");
    r#gen.emit("\tb.hi\t.Lbytes_push_grow");
    r#gen.emit("\tstrb\tw1, [x0, x11]");
    r#gen.emit("\tadd\tx11, x11, #1");
    r#gen.emit("\tstrb\twzr, [x0, x11]");
    r#gen.emit("\tstur\tx11, [x0, #-16]");
    r#gen.emit("\tret");
    // at least twice as big, so the block grows a constant number of times per doubling
    let saved = ["x19", "x20"];
    r#gen.emit(".Lbytes_push_grow:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x11");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tadd\tx10, x10, x10");
    r#gen.emit("\tcmp\tx12, x10");
    r#gen.emit("\tcsel\tx1, x12, x10, hs");
    r#gen.emit("\tsub\tx0, x0, #16");
    r#gen.emit("\tbl\tstone.mem_realloc");
    r#gen.emit("\tadd\tx0, x0, #16");
    r#gen.emit("\tstrb\tw20, [x0, x19]");
    r#gen.emit("\tadd\tx19, x19, #1");
    r#gen.emit("\tstrb\twzr, [x0, x19]");
    r#gen.emit("\tstur\tx19, [x0, #-16]");
    pop_frame(r#gen, &saved);
    // something else refers to the bytes, so they and the new one go into new bytes; x19 holds
    // the old bytes, x20 the byte, and x21 the new bytes
    let saved = ["x19", "x20", "x21"];
    r#gen.emit(".Lbytes_push_copy:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tldur\tx0, [x19, #-16]");
    r#gen.emit("\tadd\tx0, x0, #1");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tmov\tx21, x0");
    r#gen.emit("\tmov\tx9, x0");
    r#gen.emit("\tmov\tx11, x19");
    r#gen.emit("\tldur\tx10, [x19, #-16]");
    super::builtins::copy_bytes(r#gen, "x9", "x11", "x10", ".Lbytes_push_old");
    r#gen.emit("\tstrb\tw20, [x9]");
    r#gen.emit("\tldur\tx9, [x19, #-8]");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstur\tx9, [x19, #-8]");
    r#gen.emit("\tcbnz\tx9, .Lbytes_push_kept");
    r#gen.emit("\tmov\tx9, x19");
    r#gen.emit("\tbl\tstone.free_str");
    r#gen.emit(".Lbytes_push_kept:");
    r#gen.emit("\tmov\tx0, x21");
    pop_frame(r#gen, &saved);
}

/// Emits `stone.bytes_append_slice`, as `x64::bytes` does: the sum in `x0`, owned, the source in
/// `x1`, borrowed, the bounds in `x2` and `x3`, and which are missing in `x4`.
fn append_slice(r#gen: &mut dyn AssemblyGenerator) {
    // x23 holds the sum, x19 the source (0 while it is the sum's block being moved), x20 the
    // first index, x22 the count, and x24 the sum's length
    let saved = ["x19", "x20", "x21", "x22", "x23", "x24"];
    r#gen.emit("stone.bytes_append_slice:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx23, x0");
    r#gen.emit("\tmov\tx19, x1");
    r#gen.emit("\tldur\tx9, [x1, #-16]");
    r#gen.emit("\tmov\tx1, x2");
    r#gen.emit("\tmov\tx2, x3");
    // both bounds given with 0 <= start <= stop <= len, as inflate's copies are, need no
    // normalizing
    r#gen.emit("\ttst\tx4, #3");
    r#gen.emit("\tb.ne\t.Lbytes_append_slice_general");
    r#gen.emit("\ttbnz\tx1, #63, .Lbytes_append_slice_general");
    r#gen.emit("\tcmp\tx1, x2");
    r#gen.emit("\tb.gt\t.Lbytes_append_slice_general");
    r#gen.emit("\tcmp\tx2, x9");
    r#gen.emit("\tb.gt\t.Lbytes_append_slice_general");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tsub\tx22, x2, x1");
    r#gen.emit("\tb\t.Lbytes_append_slice_picked");
    r#gen.emit(".Lbytes_append_slice_general:");
    r#gen.emit("\torr\tx4, x4, #4");
    super::builtins::slice_bounds(r#gen, "bytes_append_slice");
    r#gen.emit(".Lbytes_append_slice_picked:");
    r#gen.emit("\tmov\tx0, x23");
    r#gen.emit("\tcbz\tx22, .Lbytes_append_slice_end");
    r#gen.emit("\tldur\tx24, [x23, #-16]");
    r#gen.emit("\tldur\tx9, [x23, #-8]");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tb.ne\t.Lbytes_append_slice_copy");
    // the bytes the sum needs, and those its block holds, as in `stone.str_append`
    r#gen.emit("\tadd\tx1, x24, x22");
    r#gen.emit("\tadd\tx1, x1, #17");
    r#gen.emit("\tsub\tx0, x23, #16");
    r#gen.emit("\tldur\tx9, [x0, #-8]");
    r#gen.emit("\tmov\tx10, x9");
    r#gen.emit(&format!(
        "\tcmp\tx9, #{}",
        crate::codegen::context::LARGEST_CLASS
    ));
    r#gen.emit("\tb.hi\t.Lbytes_append_slice_room");
    r#gen.emit("\tmov\tx10, #1");
    r#gen.emit("\tlsl\tx10, x10, x9");
    r#gen.emit(".Lbytes_append_slice_room:");
    r#gen.emit("\tsub\tx10, x10, #8");
    r#gen.emit("\tcmp\tx1, x10");
    r#gen.emit("\tb.ls\t.Lbytes_append_slice_write");
    r#gen.emit("\tadd\tx10, x10, x10");
    r#gen.emit("\tcmp\tx1, x10");
    r#gen.emit("\tcsel\tx1, x1, x10, hs");
    // growing may move the block, and the source with it if it is the sum
    r#gen.emit("\tcmp\tx19, x23");
    r#gen.emit("\tb.ne\t.Lbytes_append_slice_grow");
    r#gen.emit("\tmov\tx19, #0");
    r#gen.emit(".Lbytes_append_slice_grow:");
    r#gen.emit("\tbl\tstone.mem_realloc");
    r#gen.emit("\tadd\tx23, x0, #16");
    r#gen.emit("\tcbnz\tx19, .Lbytes_append_slice_write");
    r#gen.emit("\tmov\tx19, x23");
    r#gen.emit(".Lbytes_append_slice_write:");
    r#gen.emit("\tadd\tx9, x23, x24");
    r#gen.emit("\tadd\tx11, x19, x20");
    r#gen.emit("\tmov\tx10, x22");
    super::builtins::copy_bytes(r#gen, "x9", "x11", "x10", ".Lbytes_append_slice_bytes");
    r#gen.emit("\tstrb\twzr, [x9]");
    r#gen.emit("\tadd\tx24, x24, x22");
    r#gen.emit("\tstur\tx24, [x23, #-16]");
    r#gen.emit("\tmov\tx0, x23");
    r#gen.emit("\tb\t.Lbytes_append_slice_end");
    // something else refers to the sum, so the sum and the slice go into new bytes
    r#gen.emit(".Lbytes_append_slice_copy:");
    r#gen.emit("\tadd\tx20, x19, x20");
    r#gen.emit("\tadd\tx0, x24, x22");
    r#gen.emit("\tbl\tstone.str_new");
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tmov\tx9, x0");
    r#gen.emit("\tmov\tx11, x23");
    r#gen.emit("\tmov\tx10, x24");
    super::builtins::copy_bytes(r#gen, "x9", "x11", "x10", ".Lbytes_append_slice_old");
    r#gen.emit("\tmov\tx11, x20");
    r#gen.emit("\tmov\tx10, x22");
    super::builtins::copy_bytes(r#gen, "x9", "x11", "x10", ".Lbytes_append_slice_new");
    r#gen.emit("\tstrb\twzr, [x9]");
    r#gen.emit("\tldur\tx9, [x23, #-8]");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstur\tx9, [x23, #-8]");
    r#gen.emit("\tcbnz\tx9, .Lbytes_append_slice_kept");
    r#gen.emit("\tmov\tx9, x23");
    r#gen.emit("\tbl\tstone.free_str");
    r#gen.emit(".Lbytes_append_slice_kept:");
    r#gen.emit("\tmov\tx0, x19");
    r#gen.emit(".Lbytes_append_slice_end:");
    pop_frame(r#gen, &saved);
}

/// Emits `stone.print_bytes`, as `x64::bytes` does.
pub fn print_bytes(r#gen: &mut dyn AssemblyGenerator) {
    // x19 holds where the run starts, x20 the quote, x21 where the run ends, then the byte that
    // ended it, and x22 where the bytes end
    let saved = ["x19", "x20", "x21", "x22"];
    r#gen.emit("stone.print_bytes:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tldur\tx22, [x0, #-16]");
    r#gen.emit("\tadd\tx22, x22, x0");
    // x9 is set by a ' and x10 by a "
    r#gen.emit("\tmov\tx9, #0");
    r#gen.emit("\tmov\tx10, #0");
    r#gen.emit("\tmov\tx11, x0");
    r#gen.emit(".Lprint_bytes_scan:");
    r#gen.emit("\tcmp\tx11, x22");
    r#gen.emit("\tb.hs\t.Lprint_bytes_choose");
    r#gen.emit("\tldrb\tw12, [x11], #1");
    r#gen.emit("\tcmp\tw12, #39"); // '\''
    r#gen.emit("\tb.ne\t.Lprint_bytes_double");
    r#gen.emit("\tmov\tx9, #1");
    r#gen.emit("\tb\t.Lprint_bytes_scan");
    r#gen.emit(".Lprint_bytes_double:");
    r#gen.emit("\tcmp\tw12, #34"); // '"'
    r#gen.emit("\tb.ne\t.Lprint_bytes_scan");
    r#gen.emit("\tmov\tx10, #1");
    r#gen.emit("\tb\t.Lprint_bytes_scan");
    r#gen.emit(".Lprint_bytes_choose:");
    r#gen.emit("\tmov\tx20, #39");
    r#gen.emit("\tcbz\tx9, .Lprint_bytes_open");
    r#gen.emit("\tcbnz\tx10, .Lprint_bytes_open");
    r#gen.emit("\tmov\tx20, #34");
    r#gen.emit(".Lprint_bytes_open:");
    r#gen.emit("\tmov\tx0, #98"); // 'b'
    r#gen.emit("\tbl\tstone.print_char");
    r#gen.emit("\tmov\tx0, x20");
    r#gen.emit("\tbl\tstone.print_char");
    // a run ends at the end or a byte that needs an escape
    r#gen.emit(".Lprint_bytes_run:");
    r#gen.emit("\tmov\tx21, x19");
    r#gen.emit(".Lprint_bytes_plain:");
    r#gen.emit("\tcmp\tx21, x22");
    r#gen.emit("\tb.hs\t.Lprint_bytes_flush");
    r#gen.emit("\tldrb\tw9, [x21]");
    r#gen.emit("\tcmp\tw9, #92"); // '\\'
    r#gen.emit("\tb.eq\t.Lprint_bytes_flush");
    r#gen.emit("\tcmp\tw9, w20");
    r#gen.emit("\tb.eq\t.Lprint_bytes_flush");
    r#gen.emit("\tcmp\tw9, #32");
    r#gen.emit("\tb.lo\t.Lprint_bytes_flush");
    r#gen.emit("\tcmp\tw9, #127");
    r#gen.emit("\tb.hs\t.Lprint_bytes_flush");
    r#gen.emit("\tadd\tx21, x21, #1");
    r#gen.emit("\tb\t.Lprint_bytes_plain");
    r#gen.emit(".Lprint_bytes_flush:");
    r#gen.emit("\tsub\tx2, x21, x19");
    r#gen.emit("\tcbz\tx2, .Lprint_bytes_special");
    r#gen.emit("\tmov\tx1, x19");
    r#gen.emit("\tbl\tstone.text_append");
    r#gen.emit(".Lprint_bytes_special:");
    r#gen.emit("\tcmp\tx21, x22");
    r#gen.emit("\tb.hs\t.Lprint_bytes_close");
    r#gen.emit("\tldrb\tw9, [x21]");
    r#gen.emit("\tadd\tx19, x21, #1");
    r#gen.emit("\tmov\tx21, x9");
    r#gen.emit("\tmov\tx0, #92");
    r#gen.emit("\tbl\tstone.print_char");
    // what follows the backslash: n, t, r, the byte itself, or x and two hex digits
    r#gen.emit("\tmov\tx0, #110"); // 'n'
    r#gen.emit("\tcmp\tx21, #10");
    r#gen.emit("\tb.eq\t.Lprint_bytes_code");
    r#gen.emit("\tmov\tx0, #116"); // 't'
    r#gen.emit("\tcmp\tx21, #9");
    r#gen.emit("\tb.eq\t.Lprint_bytes_code");
    r#gen.emit("\tmov\tx0, #114"); // 'r'
    r#gen.emit("\tcmp\tx21, #13");
    r#gen.emit("\tb.eq\t.Lprint_bytes_code");
    r#gen.emit("\tmov\tx0, x21");
    r#gen.emit("\tcmp\tx21, #92");
    r#gen.emit("\tb.eq\t.Lprint_bytes_code");
    r#gen.emit("\tcmp\tx21, x20");
    r#gen.emit("\tb.eq\t.Lprint_bytes_code");
    r#gen.emit("\tmov\tx0, #120"); // 'x'
    r#gen.emit("\tbl\tstone.print_char");
    r#gen.emit("\tlsr\tx0, x21, #4");
    r#gen.emit("\tbl\t.Lprint_bytes_hex");
    r#gen.emit("\tubfx\tx0, x21, #0, #4");
    r#gen.emit("\tbl\t.Lprint_bytes_hex");
    r#gen.emit("\tb\t.Lprint_bytes_run");
    r#gen.emit(".Lprint_bytes_code:");
    r#gen.emit("\tbl\tstone.print_char");
    r#gen.emit("\tb\t.Lprint_bytes_run");
    r#gen.emit(".Lprint_bytes_close:");
    r#gen.emit("\tmov\tx0, x20");
    r#gen.emit("\tbl\tstone.print_char");
    pop_frame(r#gen, &saved);
    // prints the hex digit in x0, from 0 to 15, in lowercase, returning to the caller's caller
    r#gen.emit(".Lprint_bytes_hex:");
    r#gen.emit("\tadd\tx9, x0, #48"); // '0'
    r#gen.emit("\tadd\tx10, x0, #87"); // 'a' - 10
    r#gen.emit("\tcmp\tx0, #10");
    r#gen.emit("\tcsel\tx0, x10, x9, hs");
    r#gen.emit("\tb\tstone.print_char");
}
