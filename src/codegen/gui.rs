//! Code for drawing `gui` canvases on a GPU through Vulkan.
//!
//! A canvas keeps what is drawn on it as a list of operations (see `gui.stn`), and a GPU draws
//! them as instances of one pipeline whose shaders are written here. They are built in a tiny
//! integer [`shader`] IR, which [`spirv`] writes as SPIR-V 1.0 for Vulkan and, in tests, `eval`
//! runs on the processor, so tests check that every pixel comes out as the software drawing
//! gives it without a GPU. [`shaders`] holds the shaders themselves and lays them out as the
//! table a program carries in `.rodata`, which `gui_sys.shaders()` gives the address of and the
//! Vulkan runtime written in stone, `gui_vk.stn`, reads.

#[cfg(test)]
mod eval;
pub mod shader;
pub mod shaders;
pub mod spirv;
