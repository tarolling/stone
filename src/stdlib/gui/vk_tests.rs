//! Tests of drawing canvases on a GPU from compiled programs: the table of shaders a program
//! carries, and `gui_vk`, which draws through Vulkan.

use crate::project::MapSources;
use std::path::Path;
use std::process::Output;

/// Builds `source`, which may use stone's internal modules and requires `required`, for this
/// machine, and runs it with the environment variables `env` set, giving its output.
pub(super) fn run_internal(source: &str, required: &[&str], env: &[(&str, &str)]) -> Output {
    let linked = crate::project::link_internal(
        Path::new("main.stn"),
        source,
        &MapSources::default(),
        required,
    );
    let (sources, checked) = crate::driver::check_linked(linked, &MapSources::default());
    let checked = checked.unwrap_or_else(|error| {
        let rendered: Vec<String> = error.0.iter().map(|d| sources.render(d)).collect();
        panic!("{}", rendered.join(""))
    });
    let dir = std::env::temp_dir().join(format!(
        "stone-gui-vk-{}-{:?}",
        std::process::id(),
        std::thread::current().id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join(if cfg!(windows) { "main.exe" } else { "main" });
    crate::driver::compile_module(
        &checked,
        &sources,
        &exe,
        crate::codegen::Target::host().unwrap(),
        crate::codegen::pe::Subsystem::Console,
        &crate::driver::Gpu::default(),
        false,
    )
    .unwrap();
    let output = std::process::Command::new(&exe)
        .envs(env.iter().copied())
        .output()
        .unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    output
}

#[test]
#[cfg(any(windows, target_os = "linux"))]
fn a_compiled_program_reads_the_table_of_shaders_it_carries() {
    let source = "use gpu_sys\nuse gui_sys\n\n\
        table = gui_sys.shaders()\n\
        print(gpu_sys.peek32(table))\n\
        print(gpu_sys.peek32(table + 12))\n\
        print(gpu_sys.peek32(table + gpu_sys.peek32(table + 16)))\n";
    let output = run_internal(source, &[], &[]);
    assert!(output.status.success(), "{output:?}");
    let magic = u32::from_le_bytes(*b"STON");
    let spirv = crate::codegen::gui::spirv::MAGIC;
    assert_eq!(
        String::from_utf8(output.stdout).unwrap(),
        format!("{magic}\n3\n{spirv}\n")
    );
}

#[test]
fn the_vulkan_module_checks_without_errors_or_warnings() {
    let linked = crate::project::link_with(
        Path::new("main.stn"),
        "print(1)\n",
        &MapSources::default(),
        &["gui_vk"],
    );
    let rendered: Vec<String> = linked
        .diagnostics
        .iter()
        .chain(crate::driver::analyze_linked(&linked).diagnostics.iter())
        .filter(|d| d.span.file != crate::span::FileId(0))
        .map(|d| linked.sources.render(d))
        .collect();
    assert!(rendered.is_empty(), "{}", rendered.join(""));
}

/// The start of a program that draws scenes both with `gui`'s canvases and with `gui_vk`, each
/// scene printing four lines: the canvas's pixels, the GPU's at the canvas's size, the
/// GPU's scaled to another size, and whether `read_back` gives the bytes `pack_scaled` does of
/// the canvas at that size.
const SCENES_PRELUDE: &str = "use gui
use gui_sys
use gui_vk

fn masked(xs: list[int]) -> list[int]:
    out = []
    for x in xs:
        out.append(x & 0xFFFFFF)
    ret out

// the bits of the glyph of `text`, rows 0 to 3 and rows 4 to 7, as `gui` records them
fn glyph(text: str) -> tuple[int, int]:
    c = gui.blank(8, 8, 0)
    c.text(0, 0, text, 1)
    low = 0
    high = 0
    for row in range(8):
        for column in range(8):
            if c.get(column, row).unwrap() == 1:
                if row < 4:
                    low = low | (1 << (8 * row + column))
                else:
                    high = high | (1 << (8 * (row - 4) + column))
    ret (low, high)

fn show(colors: result[list[int], str]):
    match colors:
        case ok(xs):
            print(xs)
        case err(message):
            print(\"no gpu: {message}\")

fn scene(c: gui.canvas, color: int, pixels: list[int], ops: list[int], sources: list[int], starts: list[int], ow: int, oh: int):
    print(masked(c.pixels()))
    show(gui_vk.render(c.width, c.height, color, pixels, ops, sources, starts, c.width, c.height))
    show(gui_vk.render(c.width, c.height, color, pixels, ops, sources, starts, ow, oh))
    match gui_vk.read_back(c.width, c.height, color, pixels, ops, sources, starts, ow, oh):
        case ok(image):
            print(image == gui_sys.pack_scaled(c.pixels(), c.width, c.height, ow, oh, 0))
        case err(message):
            print(\"no gpu: {message}\")

";

/// Returns a list literal of `values`.
fn list(values: &[i64]) -> String {
    let items: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    format!("[{}]", items.join(", "))
}

/// Returns the program of `count` random scenes from `seed`: canvases with a color or pixels
/// as their base, then rects, discs, glyphs, blits, and fills, some far past the canvas or past
/// what the shaders take, with colors of any 32 bits.
fn scenes(seed: i64, count: usize) -> String {
    use crate::stdlib::random::Rng;
    let mut rng = Rng::seeded(seed);
    let mut below = |n: i64| (rng.next_u64() % n as u64) as i64;
    let mut out = String::from(SCENES_PRELUDE);
    for scene in 0..count {
        let (w, h) = if scene == 0 {
            (300, 200)
        } else {
            (1 + below(40), 1 + below(30))
        };
        let random_color = |below: &mut dyn FnMut(i64) -> i64| below(1 << 32);
        let mut color = random_color(&mut below);
        let mut pixels: Vec<i64> = Vec::new();
        if below(3) == 0 {
            pixels = (0..w * h).map(|_| random_color(&mut below)).collect();
            out += &format!(
                "c = gui.from_pixels({w}, {h}, {}).unwrap()\n",
                list(&pixels)
            );
        } else {
            out += &format!("c = gui.blank({w}, {h}, {color})\n");
        }
        // three pictures to blit
        let mut sources = Vec::new();
        let mut starts = Vec::new();
        let mut sizes = Vec::new();
        for i in 0..3 {
            let (sw, sh) = (1 + below(14), 1 + below(10));
            let picture: Vec<i64> = (0..sw * sh).map(|_| random_color(&mut below)).collect();
            out += &format!(
                "p{i} = gui.from_pixels({sw}, {sh}, {}).unwrap()\n",
                list(&picture)
            );
            starts.push(sources.len() as i64);
            sources.extend(picture);
            sizes.push((sw, sh));
        }
        out += "ops = []\n";
        for _ in 0..below(16) {
            let c = random_color(&mut below);
            let far = below(6) == 0;
            let (mut x, mut y) = (below(w + 20) - 12, below(h + 20) - 12);
            match below(5) {
                0 => {
                    let (mut a, mut b) = (below(40) - 3, below(40) - 3);
                    if far {
                        (x, y, a, b) = (-1_000_000_000, -5, 2_000_000_000, h + 10);
                    }
                    out += &format!("c.rect({x}, {y}, {a}, {b}, {c})\n");
                    out += &format!("ops.extend([0, {x}, {y}, {a}, {b}, {c}, 0, 0])\n");
                }
                1 => {
                    let mut r = below(25);
                    if far {
                        // past the largest disc the shaders draw, its edge crossing the canvas
                        r = 20_000;
                        x = below(w + 8) - 4 - r;
                    }
                    out += &format!("c.disc({x}, {y}, {r}, {c})\n");
                    out += &format!("ops.extend([1, {x}, {y}, {r}, 0, {c}, 0, 0])\n");
                }
                2 => {
                    let text = ["A", "x", "#", "@", "?", "g", "W", "%"][below(8) as usize];
                    let mut scale = 1 + below(5);
                    if far {
                        // eight cells past the largest glyph the shaders draw
                        scale = 140_000;
                        x = -below(8 * scale - 1);
                        y = -below(8 * scale - 1);
                    }
                    out += &format!("c.text_scaled({x}, {y}, \"{text}\", {c}, {scale})\n");
                    out += &format!("g = glyph(\"{text}\")\n");
                    out += &format!("ops.extend([2, {x}, {y}, {scale}, 0, {c}, g[0], g[1]])\n");
                }
                3 => {
                    let i = below(3) as usize;
                    let (sw, sh) = sizes[i];
                    out += &format!("c.blit(p{i}, {x}, {y})\n");
                    out += &format!("ops.extend([3, {x}, {y}, {sw}, {sh}, {i}, 0, 0])\n");
                }
                _ => {
                    // a fill drops everything drawn before
                    color = c;
                    pixels.clear();
                    out += &format!("c.fill({c})\nops = []\n");
                }
            }
        }
        let (ow, oh) = (1 + below(60), 1 + below(50));
        out += &format!(
            "scene(c, {color}, {}, ops, {}, {}, {ow}, {oh})\n",
            list(&pixels),
            list(&sources),
            list(&starts)
        );
    }
    out
}

/// Reads the list of ints `line` prints as.
fn parse(line: &str) -> Vec<i64> {
    let inner = line.trim().trim_start_matches('[').trim_end_matches(']');
    if inner.is_empty() {
        return Vec::new();
    }
    inner.split(", ").map(|n| n.parse().unwrap()).collect()
}

#[test]
#[cfg(any(windows, target_os = "linux"))]
fn the_gpu_draws_every_pixel_of_a_canvas_as_the_processor_does() {
    let required = std::env::var("STONE_GUI_GPU").is_ok_and(|v| v == "require");
    let source = scenes(5, 40);
    let output = run_internal(&source, &[], &[]);
    let stdout = String::from_utf8(output.stdout).unwrap();
    assert!(
        output.status.success(),
        "{stdout}{}",
        String::from_utf8_lossy(&output.stderr)
    );
    if let Some(line) = stdout.lines().find(|line| line.starts_with("no gpu")) {
        assert!(!required, "STONE_GUI_GPU=require, but {line}");
        eprintln!("skipped drawing on a GPU: {line}");
        return;
    }
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines.len(), 4 * 40, "{stdout}");
    let calls: Vec<&str> = source.lines().filter(|l| l.starts_with("scene(")).collect();
    for (scene, chunk) in lines.chunks(4).enumerate() {
        let (canvas, drawn, scaled) = (parse(chunk[0]), parse(chunk[1]), parse(chunk[2]));
        assert_eq!(drawn, canvas, "scene {scene}: {}", calls[scene]);
        assert_eq!(chunk[3], "true", "scene {scene}'s bytes read back");
        // the size of the canvas and the scaled size come from the scene's call
        let call = calls[scene];
        let numbers: Vec<i64> = call[..call.len() - 1]
            .rsplit(", ")
            .take(2)
            .map(|n| n.parse().unwrap())
            .collect();
        let (ow, oh) = (numbers[1], numbers[0]);
        let size: Vec<i64> = source
            .lines()
            .filter(|l| l.starts_with("c = gui."))
            .nth(scene)
            .map(|l| {
                let open = l.find('(').unwrap();
                l[open + 1..]
                    .split(", ")
                    .take(2)
                    .map(|n| n.parse().unwrap())
                    .collect()
            })
            .unwrap();
        let bytes = super::pack_scaled(&canvas, size[0], size[1], ow, oh, 0);
        let expected: Vec<i64> = bytes
            .chunks(4)
            .map(|b| i64::from(u32::from_le_bytes([b[0], b[1], b[2], b[3]])))
            .collect();
        assert_eq!(scaled, expected, "scene {scene} scaled to {ow} by {oh}");
    }
    // again under Vulkan's validation layer, which must find nothing wrong
    let checked = run_internal(
        &source,
        &[],
        &[
            ("VK_INSTANCE_LAYERS", "VK_LAYER_KHRONOS_validation"),
            ("VK_KHRONOS_VALIDATION_VALIDATE_SYNC", "true"),
        ],
    );
    let text = String::from_utf8_lossy(&checked.stdout);
    assert!(!text.contains("Validation Error"), "{text}");
    assert_eq!(text, stdout, "the validation layer changed what was drawn");
}
