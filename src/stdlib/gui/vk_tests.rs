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
