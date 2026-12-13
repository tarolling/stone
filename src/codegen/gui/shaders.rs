//! The shaders that draw a canvas on a GPU, and the table of them a program carries.
//!
//! A canvas's operations (`op_rect` and the others in `gui.stn`) are drawn as instances of one
//! pipeline into an image of one unsigned 32-bit int per pixel, its `0xRRGGBB` color, which in
//! little-endian order is exactly the bytes `gui_sys.pack` gives for format 0. Each instance is
//! [`INSTANCE_INTS`] ints, `[kind, x, y, a, b, c, d, e]`, read as two per-instance inputs of four
//! ints:
//!
//! - rect (kind 0): fills `a` by `b` pixels from `x`, `y` with color `c`
//! - disc (kind 1): fills the pixels `dx`, `dy` from `x`, `y` with `dx² + dy² <= a² + a` with
//!   color `c`
//! - glyph (kind 2): of the 8 by 8 square of cells `a` pixels each from `x`, `y`, fills the cell
//!   in row `r` and column `k` with color `c` where bit `8r + k` of `d` (rows 0 to 3) or of `e`
//!   (rows 4 to 7, as `r - 4`) is set
//! - blit (kind 3): fills `a` by `b` pixels from `x`, `y` with the colors of the source buffer
//!   from int `c` on, `d` ints a row
//!
//! which is what `canvas._color_at` in `gui.stn` computes, given that a blit's source is in the
//! buffer. The vertex shader [`draw_vertex`] covers each instance's pixels with a rectangle one
//! pixel wider on every side, and the fragment shader [`draw_fragment`] keeps exactly the pixels
//! the instance fills, with integer tests, so no rounding of positions can change a pixel. Only a
//! color's low 24 bits are written, so colors and sources need no masking first. A
//! later instance draws over an earlier one, as Vulkan keeps the order of primitives. The
//! fragment shader reads the source buffer for every pixel it keeps, at int 0 for an instance
//! that is not a blit, so the buffer always holds at least one int.
//!
//! [`scale_compute`] then scales the drawn canvas to the window's size in physical pixels as
//! `gui_sys.pack_scaled` does: pixel `x` of an output row takes pixel `x * w / ow` of its row,
//! and row `y` takes row `y * h / oh`.
//!
//! The values given must keep within [`LIMIT`] (and a disc's radius within [`DISC_LIMIT`], a
//! canvas and its scaled size within [`MAX_SIZE`]), under which no int operation overflows and
//! every float is exact where it matters; `gui_vk.stn` draws anything beyond as rects.
//!
//! The table ([`blob`]) is little-endian:
//!
//! ```text
//! header   (16 bytes)  "STONEGUI", version u32, shaders u32
//! entries  (8 each)    offset u32 and size u32 of each shader's SPIR-V, in the order of [`all`]
//! code                 each shader's SPIR-V words
//! ```

use super::shader::{Buffer, Builder, Builtin, FloatOp, IntOp, Output, Shader, Stage, Value};
use crate::codegen::context::escape_bytes;

/// The first bytes of the table.
pub const MAGIC: &[u8; 8] = b"STONEGUI";
/// The version of the table's layout.
pub const VERSION: u32 = 1;
/// The label of the table in the executable.
pub const LABEL: &str = "stone.gui_shaders";
/// The size of the table's header.
pub const HEADER_SIZE: usize = 16;
/// The size of each shader's entry.
pub const ENTRY_SIZE: usize = 8;

/// The index of [`draw_vertex`] in the table.
pub const DRAW_VERTEX: usize = 0;
/// The index of [`draw_fragment`] in the table.
pub const DRAW_FRAGMENT: usize = 1;
/// The index of [`scale_compute`] in the table.
pub const SCALE_COMPUTE: usize = 2;

/// The ints of an instance.
pub const INSTANCE_INTS: usize = 8;
/// The kinds of instance, as `gui.stn` numbers its operations.
pub const KIND_RECT: i32 = 0;
pub const KIND_DISC: i32 = 1;
pub const KIND_GLYPH: i32 = 2;
pub const KIND_BLIT: i32 = 3;
/// The ints of push constants the drawing shaders read: the canvas's width and height.
pub const DRAW_PUSH: u32 = 2;
/// The ints of push constants the scaling shader reads: the canvas's width and height, then
/// the scaled width and height.
pub const SCALE_PUSH: u32 = 4;
/// The invocations of a workgroup of the scaling shader across and down.
pub const LOCAL_SIZE: u32 = 8;

/// How far from 0 any value of an instance may be.
pub const LIMIT: i32 = 1 << 20;
/// The largest radius of a disc.
pub const DISC_LIMIT: i32 = 1 << 14;
/// The largest width or height of a canvas, and of the size it is scaled to.
pub const MAX_SIZE: i32 = 1 << 14;

/// Returns every shader, in the order of the table.
pub fn all() -> Vec<Shader> {
    vec![draw_vertex(), draw_fragment(), scale_compute()]
}

/// The vertex shader of an instance: vertices 0 to 5 are two triangles that cover the pixels
/// the instance may fill with a pixel to spare on every side, and the instance's ints go on to
/// the fragment shader unchanged.
pub fn draw_vertex() -> Shader {
    let mut b = Builder::new("draw_vertex", Stage::Vertex, 2, DRAW_PUSH, &[]);
    let [kind, x, y, a] = b.inputs(0);
    let rest = b.inputs(1);
    let height_b = rest[0];
    let width = b.push(0);
    let height = b.push(1);
    let index = b.builtin(Builtin::VertexIndex);
    // the corners of the triangles (0, 1, 2) and (1, 4, 2), as vertices 0 to 5 are
    // (0,0), (1,0), (0,1), (1,0), (1,1), (0,1)
    let corner = |b: &mut Builder, vertices: [i32; 3]| {
        let tests = vertices.map(|vertex| {
            let vertex = b.int(vertex);
            b.eq(index, vertex)
        });
        b.any(&tests)
    };
    let right = corner(&mut b, [1, 3, 4]);
    let down = corner(&mut b, [2, 4, 5]);
    let disc_kind = b.int(KIND_DISC);
    let glyph_kind = b.int(KIND_GLYPH);
    let is_disc = b.eq(kind, disc_kind);
    let is_glyph = b.eq(kind, glyph_kind);
    // a disc's box starts `a` before its middle and is `2a + 1` across; a glyph's is `8a`
    let one = b.int(1);
    let two = b.int(2);
    let eight = b.int(8);
    let disc_left = b.sub(x, a);
    let disc_top = b.sub(y, a);
    let twice = b.mul(a, two);
    let diameter = b.add(twice, one);
    let glyph_size = b.mul(a, eight);
    let left = b.select(is_disc, disc_left, x);
    let top = b.select(is_disc, disc_top, y);
    let glyph_or_rect_width = b.select(is_glyph, glyph_size, a);
    let glyph_or_rect_height = b.select(is_glyph, glyph_size, height_b);
    let box_width = b.select(is_disc, diameter, glyph_or_rect_width);
    let box_height = b.select(is_disc, diameter, glyph_or_rect_height);
    // a pixel to spare on every side
    let left = b.sub(left, one);
    let top = b.sub(top, one);
    let box_width = b.add(box_width, two);
    let box_height = b.add(box_height, two);
    let zero = b.int(0);
    let across = b.select(right, box_width, zero);
    let downward = b.select(down, box_height, zero);
    let px = b.add(left, across);
    let py = b.add(top, downward);
    let nx = normalized(&mut b, px, width, two);
    let ny = normalized(&mut b, py, height, two);
    b.output(Output::Position { x: nx, y: ny });
    b.output(Output::Varying {
        location: 0,
        values: [kind, x, y, a],
    });
    b.output(Output::Varying {
        location: 1,
        values: rest,
    });
    b.finish()
}

/// Returns `(2 * position - size) / size`, the normalized device coordinate of the pixel edge
/// at `position` across `size` pixels.
fn normalized(b: &mut Builder, position: Value, size: Value, two: Value) -> Value {
    let twice = b.mul(position, two);
    let centered = b.sub(twice, size);
    let centered = b.to_float(centered);
    let size = b.to_float(size);
    b.float_op(FloatOp::Div, centered, size)
}

/// The fragment shader of an instance: keeps exactly the pixels the instance fills, with the
/// color it gives them.
pub fn draw_fragment() -> Shader {
    let sources = Buffer {
        binding: 0,
        writable: false,
    };
    let mut b = Builder::new("draw_fragment", Stage::Fragment, 2, 0, &[sources]);
    let [kind, x, y, a] = b.inputs(0);
    let [height, color, d, e] = b.inputs(1);
    let frag_x = b.builtin(Builtin::FragX);
    let frag_y = b.builtin(Builtin::FragY);
    let px = b.to_int(frag_x);
    let py = b.to_int(frag_y);
    let rx = b.sub(px, x);
    let ry = b.sub(py, y);
    let zero = b.int(0);
    let one = b.int(1);
    let four = b.int(4);
    let eight = b.int(8);
    let disc_kind = b.int(KIND_DISC);
    let glyph_kind = b.int(KIND_GLYPH);
    let blit_kind = b.int(KIND_BLIT);
    let is_disc = b.eq(kind, disc_kind);
    let is_glyph = b.eq(kind, glyph_kind);
    let is_blit = b.eq(kind, blit_kind);
    let inside = |b: &mut Builder, width: Value, height: Value| {
        let tests = [
            b.le(zero, rx),
            b.lt(rx, width),
            b.le(zero, ry),
            b.lt(ry, height),
        ];
        b.all(&tests)
    };
    // rects and blits: the box
    let in_box = inside(&mut b, a, height);
    // discs, with what other kinds give replaced by 0, so no product grows past an int
    let dx = b.select(is_disc, rx, zero);
    let dy = b.select(is_disc, ry, zero);
    let radius = b.select(is_disc, a, zero);
    let dx2 = b.mul(dx, dx);
    let dy2 = b.mul(dy, dy);
    let r2 = b.mul(radius, radius);
    let distance = b.add(dx2, dy2);
    let reach = b.add(r2, radius);
    let in_disc = b.le(distance, reach);
    // glyphs: the bit of the cell in the bits of its row
    let size = b.mul(a, eight);
    let in_square = inside(&mut b, size, size);
    let positive = b.lt(zero, a);
    let cell = b.select(positive, a, one);
    let column = b.div(rx, cell);
    let row = b.div(ry, cell);
    let lower = b.le(four, row);
    let bits = b.select(lower, e, d);
    let row_below = b.sub(row, four);
    let row = b.select(lower, row_below, row);
    let row_bits = b.mul(row, eight);
    let shift = b.add(row_bits, column);
    let thirty_one = b.int(31);
    let shift = b.int_op(IntOp::And, shift, thirty_one);
    let shifted = b.int_op(IntOp::ShrLogical, bits, shift);
    let bit = b.int_op(IntOp::And, shifted, one);
    let set = b.eq(bit, one);
    let in_glyph = b.all(&[in_square, set]);
    let glyph_or_box = b.select(is_glyph, in_glyph, in_box);
    let hit = b.select(is_disc, in_disc, glyph_or_box);
    b.guard(hit);
    // a blit's pixel, which is within its source, as the pixel is within its box
    let stride = b.select(is_blit, d, zero);
    let start = b.select(is_blit, color, zero);
    let column = b.select(is_blit, rx, zero);
    let row = b.select(is_blit, ry, zero);
    let row_start = b.mul(row, stride);
    let offset = b.add(start, row_start);
    let index = b.add(offset, column);
    let source = b.load(0, index);
    let color = b.select(is_blit, source, color);
    // only the low 24 bits are a color, as `gui_sys.pack` keeps them
    let low = b.int(0xFF_FFFF);
    let color = b.int_op(IntOp::And, color, low);
    b.output(Output::Color(color));
    b.finish()
}

/// The compute shader that scales the drawn canvas, read from the buffer at binding 0, to the
/// buffer at binding 1.
pub fn scale_compute() -> Shader {
    let canvas = Buffer {
        binding: 0,
        writable: false,
    };
    let out = Buffer {
        binding: 1,
        writable: true,
    };
    let stage = Stage::Compute(LOCAL_SIZE, LOCAL_SIZE);
    let mut b = Builder::new("scale_compute", stage, 0, SCALE_PUSH, &[canvas, out]);
    let x = b.builtin(Builtin::GlobalX);
    let y = b.builtin(Builtin::GlobalY);
    let width = b.push(0);
    let height = b.push(1);
    let out_width = b.push(2);
    let out_height = b.push(3);
    let in_width = b.lt(x, out_width);
    let in_height = b.lt(y, out_height);
    let inside = b.all(&[in_width, in_height]);
    b.guard(inside);
    let across = b.mul(x, width);
    let column = b.div(across, out_width);
    let down = b.mul(y, height);
    let row = b.div(down, out_height);
    let row_start = b.mul(row, width);
    let from = b.add(row_start, column);
    let color = b.load(0, from);
    let out_row = b.mul(y, out_width);
    let to = b.add(out_row, x);
    b.output(Output::Store {
        binding: 1,
        index: to,
        value: color,
    });
    b.finish()
}

/// Returns the table of every shader's SPIR-V.
pub fn blob() -> Vec<u8> {
    let modules: Vec<Vec<u32>> = all().iter().map(super::spirv::module).collect();
    let mut bytes = Vec::new();
    bytes.extend_from_slice(MAGIC);
    bytes.extend_from_slice(&VERSION.to_le_bytes());
    bytes.extend_from_slice(&(modules.len() as u32).to_le_bytes());
    let mut offset = HEADER_SIZE + ENTRY_SIZE * modules.len();
    for module in &modules {
        let size = module.len() * 4;
        bytes.extend_from_slice(&(offset as u32).to_le_bytes());
        bytes.extend_from_slice(&(size as u32).to_le_bytes());
        offset += size;
    }
    for module in &modules {
        for word in module {
            bytes.extend_from_slice(&word.to_le_bytes());
        }
    }
    bytes
}

/// Returns the assembly of the table in `.rodata` under [`LABEL`], aligned for SPIR-V's words,
/// going back to `.text` after.
pub fn assembly() -> String {
    format!(
        "\t.section .rodata\n\t.balign\t16\n{LABEL}:\n\t.string \"{}\"\n\t.text\n",
        escape_bytes(&blob())
    )
}

#[cfg(test)]
mod tests {
    use super::super::eval::{self, System};
    use super::*;
    use crate::stdlib::random::Rng;

    fn below(rng: &mut Rng, n: u64) -> i32 {
        (rng.next_u64() % n) as i32
    }

    fn between(rng: &mut Rng, low: i32, high: i32) -> i32 {
        low + below(rng, (high - low + 1) as u64)
    }

    /// A source of a blit: its width and height, and where its pixels start in the buffer.
    struct Source {
        width: i32,
        height: i32,
        start: i32,
    }

    /// The color of the pixel at `x`, `y` once `ops` are drawn over `base`, as `_color_at` in
    /// `gui.stn` computes it, with each blit's source in `sources` from the int its `c` names.
    fn color_at(
        ops: &[[i32; 8]],
        base: &[i32],
        width: i32,
        sources: &[i32],
        x: i32,
        y: i32,
    ) -> i32 {
        for op in ops.iter().rev() {
            let [kind, left, top, a, b, c, d, e] = *op;
            let (x, y, left, top, a, b) = (
                x as i64,
                y as i64,
                left as i64,
                top as i64,
                a as i64,
                b as i64,
            );
            match kind {
                KIND_RECT => {
                    if x >= left && y >= top && x < left + a && y < top + b {
                        return c;
                    }
                }
                KIND_DISC => {
                    let (dx, dy) = (x - left, y - top);
                    if dy >= -a && dy <= a && dx * dx + dy * dy <= a * a + a {
                        return c;
                    }
                }
                KIND_GLYPH => {
                    let size = 8 * a;
                    if x >= left && y >= top && x < left + size && y < top + size {
                        let column = (x - left) / a;
                        let mut row = (y - top) / a;
                        let mut bits = d as u32 as i64;
                        if row >= 4 {
                            bits = e as u32 as i64;
                            row -= 4;
                        }
                        if (bits >> (8 * row + column)) % 2 == 1 {
                            return c;
                        }
                    }
                }
                _ => {
                    if x >= left && y >= top && x < left + a && y < top + b {
                        let at = c as i64 + (y - top) * d as i64 + x - left;
                        return sources[at as usize];
                    }
                }
            }
        }
        base[(y * width + x) as usize]
    }

    /// Draws `ops` over `base` as a GPU does with the shaders: for each instance, runs the
    /// vertex shader for its six vertices, and the fragment shader for each pixel whose center
    /// is inside the rectangle they make, in order, the last to write a pixel giving its color.
    fn draw(ops: &[[i32; 8]], base: &[i32], width: i32, height: i32, sources: &[i32]) -> Vec<i32> {
        let (vertex, fragment) = (draw_vertex(), draw_fragment());
        let mut pixels = base.to_vec();
        let mut buffers = [sources.to_vec()];
        let push = [width, height];
        for op in ops {
            let inputs = [[op[0], op[1], op[2], op[3]], [op[4], op[5], op[6], op[7]]];
            let (mut low_x, mut high_x) = (f32::MAX, f32::MIN);
            let (mut low_y, mut high_y) = (f32::MAX, f32::MIN);
            for vertex_index in 0..6 {
                let system = System {
                    vertex_index,
                    ..System::default()
                };
                let written = eval::run(&vertex, &inputs, &push, &mut [], system).unwrap();
                assert_eq!(written.varyings, vec![(0, inputs[0]), (1, inputs[1])]);
                let (nx, ny) = written.position.unwrap();
                // the viewport is the whole canvas
                let fx = (nx + 1.0) * width as f32 / 2.0;
                let fy = (ny + 1.0) * height as f32 / 2.0;
                // every edge falls on a pixel's edge
                if fx.abs() < 4.0 * width as f32 {
                    assert!((fx - fx.round()).abs() < 0.01, "{op:?}: x {fx}");
                }
                if fy.abs() < 4.0 * height as f32 {
                    assert!((fy - fy.round()).abs() < 0.01, "{op:?}: y {fy}");
                }
                (low_x, high_x) = (low_x.min(fx), high_x.max(fx));
                (low_y, high_y) = (low_y.min(fy), high_y.max(fy));
            }
            for py in 0..height {
                for px in 0..width {
                    let center = (px as f32 + 0.5, py as f32 + 0.5);
                    let covered = low_x <= center.0
                        && center.0 < high_x
                        && low_y <= center.1
                        && center.1 < high_y;
                    if !covered {
                        // the instance fills no pixel outside the rectangle
                        let alone = color_at(&[*op], &vec![-1; base.len()], width, sources, px, py);
                        assert_eq!(alone, -1, "{op:?} fills {px}, {py} but does not cover it");
                        continue;
                    }
                    let system = System {
                        frag: center,
                        ..System::default()
                    };
                    if let Some(written) = eval::run(&fragment, &inputs, &[], &mut buffers, system)
                    {
                        pixels[(py * width + px) as usize] = written.color.unwrap();
                    }
                }
            }
        }
        pixels
    }

    /// Returns a random operation on a canvas `width` by `height`, often reaching past its edges
    /// and now and then as large as the limits allow, with blits drawing from `sources`.
    fn random_op(rng: &mut Rng, width: i32, height: i32, sources: &[Source]) -> [i32; 8] {
        // any 32 bits, of which only the low 24 are drawn
        let color = rng.next_u64() as u32 as i32;
        let far = below(rng, 8) == 0;
        let mut x = between(rng, -12, width + 6);
        let mut y = between(rng, -12, height + 6);
        match below(rng, 4) {
            0 => {
                let (mut a, mut b) = (between(rng, -2, 30), between(rng, -2, 30));
                if far {
                    // as wide as the limit, starting well before the canvas
                    (x, a) = (-LIMIT / 2, LIMIT / 2 + between(rng, -4, width + 4));
                    b = LIMIT;
                    y = -LIMIT / 2;
                }
                [KIND_RECT, x, y, a, b, color, 0, 0]
            }
            1 => {
                let mut radius = between(rng, 0, 20);
                if far {
                    // a circle whose edge crosses the canvas
                    radius = DISC_LIMIT;
                    x = between(rng, -4, width + 4) - DISC_LIMIT;
                }
                [KIND_DISC, x, y, radius, 0, color, 0, 0]
            }
            2 => {
                let mut scale = between(rng, 1, 5);
                if far {
                    scale = LIMIT / 8;
                    x = between(rng, -LIMIT + 1, 0);
                    y = between(rng, -LIMIT + 1, 0);
                }
                let low = rng.next_u64() as u32 as i32;
                let high = rng.next_u64() as u32 as i32;
                [KIND_GLYPH, x, y, scale, below(rng, 96), color, low, high]
            }
            _ => {
                let source = &sources[below(rng, sources.len() as u64) as usize];
                [
                    KIND_BLIT,
                    x,
                    y,
                    source.width,
                    source.height,
                    source.start,
                    source.width,
                    0,
                ]
            }
        }
    }

    #[test]
    fn the_shaders_draw_every_pixel_as_the_canvas_does() {
        let mut rng = Rng::seeded(7);
        for round in 0..150 {
            let width = between(&mut rng, 1, 33);
            let height = between(&mut rng, 1, 25);
            let mut buffer = Vec::new();
            let mut sources = Vec::new();
            for _ in 0..3 {
                let (w, h) = (between(&mut rng, 1, 12), between(&mut rng, 1, 9));
                sources.push(Source {
                    width: w,
                    height: h,
                    start: buffer.len() as i32,
                });
                for _ in 0..w * h {
                    buffer.push(rng.next_u64() as u32 as i32);
                }
            }
            let base: Vec<i32> = match round % 2 {
                0 => vec![below(&mut rng, 1 << 24); (width * height) as usize],
                _ => (0..width * height)
                    .map(|_| below(&mut rng, 1 << 24))
                    .collect(),
            };
            let count = between(&mut rng, 1, 12);
            let ops: Vec<[i32; 8]> = (0..count)
                .map(|_| random_op(&mut rng, width, height, &sources))
                .collect();
            let drawn = draw(&ops, &base, width, height, &buffer);
            for y in 0..height {
                for x in 0..width {
                    let expected = color_at(&ops, &base, width, &buffer, x, y) & 0xFF_FFFF;
                    assert_eq!(
                        drawn[(y * width + x) as usize],
                        expected,
                        "round {round}: pixel {x}, {y} of {width} by {height}, {ops:?}"
                    );
                }
            }
        }
    }

    #[test]
    fn a_glyph_draws_the_bits_of_its_rows_each_a_cell_square() {
        // the bits of rows 0 to 3 in `d` and 4 to 7 in `e`, the leftmost pixel the lowest bit
        let op = [KIND_GLYPH, 1, 0, 2, 0, 9, 0b0000_0001, 0b1000_0000 << 24];
        let drawn = draw(&[op], &[0; 18 * 16], 18, 16, &[0]);
        let filled: Vec<(i32, i32)> = (0..16)
            .flat_map(|y| (0..18).map(move |x| (x, y)))
            .filter(|&(x, y)| drawn[(y * 18 + x) as usize] == 9)
            .collect();
        assert_eq!(
            filled,
            [
                (1, 0),
                (2, 0),
                (1, 1),
                (2, 1),
                (15, 14),
                (16, 14),
                (15, 15),
                (16, 15)
            ]
        );
    }

    #[test]
    fn the_scaling_shader_maps_pixels_as_pack_scaled_does() {
        let shader = scale_compute();
        let mut rng = Rng::seeded(11);
        for _ in 0..60 {
            let (width, height) = (between(&mut rng, 1, 20), between(&mut rng, 1, 20));
            let (out_width, out_height) = (between(&mut rng, 1, 45), between(&mut rng, 1, 45));
            let canvas: Vec<i32> = (0..width * height)
                .map(|_| below(&mut rng, 1 << 24))
                .collect();
            let mut buffers = [canvas.clone(), vec![-1; (out_width * out_height) as usize]];
            let push = [width, height, out_width, out_height];
            let groups = |size: i32| (size as u32).div_ceil(LOCAL_SIZE) * LOCAL_SIZE;
            for gy in 0..groups(out_height) as i32 {
                for gx in 0..groups(out_width) as i32 {
                    let system = System {
                        global: (gx, gy),
                        ..System::default()
                    };
                    let written = eval::run(&shader, &[], &push, &mut buffers, system);
                    assert_eq!(written.is_some(), gx < out_width && gy < out_height);
                }
            }
            let pixels: Vec<i64> = canvas.iter().map(|&c| c as i64).collect();
            let bytes = crate::stdlib::gui::pack_scaled(
                &pixels,
                width as i64,
                height as i64,
                out_width as i64,
                out_height as i64,
                0,
            );
            let expected: Vec<i32> = bytes
                .chunks(4)
                .map(|b| i32::from_le_bytes([b[0], b[1], b[2], b[3]]))
                .collect();
            assert_eq!(buffers[1], expected);
        }
    }

    #[test]
    fn the_table_holds_each_shaders_spirv_after_its_header() {
        let blob = blob();
        assert_eq!(&blob[..8], MAGIC);
        let word = |at: usize| u32::from_le_bytes(blob[at..at + 4].try_into().unwrap());
        assert_eq!(word(8), VERSION);
        assert_eq!(word(12), 3);
        let mut end = HEADER_SIZE + 3 * ENTRY_SIZE;
        for (index, shader) in all().iter().enumerate() {
            let (offset, size) = (word(16 + 8 * index), word(20 + 8 * index));
            assert_eq!(offset as usize, end, "{}", shader.name);
            assert_eq!(offset % 4, 0);
            assert_eq!(word(offset as usize), super::super::spirv::MAGIC);
            assert_eq!(size as usize, super::super::spirv::module(shader).len() * 4);
            end += size as usize;
        }
        assert_eq!(end, blob.len());
        let text = assembly();
        assert!(text.starts_with("\t.section .rodata\n\t.balign\t16\nstone.gui_shaders:\n"));
        assert!(text.ends_with("\"\n\t.text\n"));
    }
}
