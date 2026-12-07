//! The table of code a GPU build embeds in the executable.
//!
//! A program built with GPU code carries, in `.rodata` under the label `stone.gpu_image`, one blob
//! that holds the code of every kernel for every GPU it was built for, and what a launch needs to
//! know about each. The blob refers to itself by offsets from its start, so it holds no address
//! and is the same on every processor and system. Everything is little-endian, and every part
//! starts on a multiple of 8 bytes, except cubins, which start on a multiple of 128.
//!
//! ```text
//! header   (32 bytes)  "STONEGPU", version u32, devices u32, records u32, kernels u32, size u64
//! records  (4 each)    the kernel that computes each record, padded to 8 bytes
//! shapes   (48 each)   per kernel: params u32, flags u32, lists u64, then its cost per
//!                      element: bytes in u32, bytes out u32, processor time u32, GPU time u32,
//!                      then the offset and size of its program for a simulated GPU (u64 each)
//! devices  (40 each)   sm u32, specific u32, cubin offset u64, cubin size u64, PTX offset u64,
//!                      PTX size u64
//! code                 each kernel's program, then each cubin and each PTX text
//! ```
//!
//! A record is a piece of arithmetic on lists, as `Program::device_kernels` numbers them, which
//! is the number `gpu_plan.launch` is called with. A shape's flags bit 0 says the kernel takes
//! the address of a flag it sets when a divisor is zero as its last parameter, and bit 1 that it
//! computes floats; bit `i` of its lists says parameter `i` is the address of a list's elements.
//! Its times are in femtoseconds ([`Cost`](super::cost::Cost)), which the runtime weighs against
//! what it measures of the GPU to decide where to compute.
//!
//! A device entry carries the whole cubin `ptxas` made for that GPU, if it ran, and PTX, ended by
//! a 0 byte, which the GPU's driver compiles when no cubin suits the GPU. A size of 0 means the
//! entry has no such part, so an entry may hold a cubin alone or PTX alone.

use super::cost::Cost;
use super::cubin::CubinKernel;
use super::kernel::Shape;
use crate::codegen::context::escape_bytes;
use crate::codegen::device::Device;

/// The first bytes of an image.
pub const MAGIC: &[u8; 8] = b"STONEGPU";
/// The version of the layout above.
pub const VERSION: u32 = 6;
/// The label of the image in the executable.
pub const LABEL: &str = "stone.gpu_image";

/// The size of the header.
pub const HEADER_SIZE: usize = 32;
/// The size of a shape.
pub const SHAPE_SIZE: usize = 48;
/// The size of a device entry.
pub const DEVICE_SIZE: usize = 40;
const CODE_ALIGNMENT: usize = 128;

/// The flag of a shape whose kernel takes a fail flag last.
pub const FLAG_FAIL: u32 = 1;
/// The flag of a shape whose kernel computes floats.
pub const FLAG_FLOAT: u32 = 2;

/// A cubin as `ptxas` wrote it, with its kernels read out.
pub struct Cubin {
    pub bytes: Vec<u8>,
    pub kernels: Vec<CubinKernel>,
}

/// The code a GPU build embeds for one device: the cubin `ptxas` made for it, if it ran, and
/// its PTX, or an empty text for none.
pub struct DeviceCode {
    pub device: Device,
    pub cubin: Option<Cubin>,
    pub ptx: String,
}

/// The code of an image that is built for one GPU.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DeviceImage {
    /// The compute capability times 10, such as 75.
    pub sm: u32,
    /// Whether the code may use features that later GPUs lack (`sm_90a`).
    pub specific: bool,
    /// The whole cubin, or nothing.
    pub cubin: Vec<u8>,
    /// The PTX text without its 0 byte, or nothing.
    pub ptx: Vec<u8>,
}

/// An image read back.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Image {
    pub record_kernel: Vec<u32>,
    pub shapes: Vec<Shape>,
    /// Each kernel's program for a simulated GPU ([`program`](super::kernel::program)), or none.
    pub programs: Vec<Vec<u8>>,
    pub devices: Vec<DeviceImage>,
}

/// What a GPU loads of a device entry: its cubin or its PTX.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Module {
    Cubin,
    Ptx,
}

/// Returns the image of `devices`' code for a program whose records are computed by the
/// kernels `record_kernel` names, the kernels having `shapes` and `programs` (one each, or none
/// at all). Devices are sorted by compute capability, and each cubin must have every kernel,
/// named `stone_k0`, `stone_k1`, ... as [`kernels`](super::kernels) names them, and with as many
/// parameters as the shape says.
///
/// For example, a program with two kernels built for `sm_75` gives an image of one device that
/// holds the cubin and the PTX.
pub fn build(
    record_kernel: &[usize],
    shapes: &[Shape],
    programs: &[Vec<u8>],
    devices: &[DeviceCode],
) -> Result<Vec<u8>, String> {
    if record_kernel.iter().any(|&kernel| kernel >= shapes.len()) {
        return Err("a record names a kernel that does not exist".into());
    }
    if !programs.is_empty() && programs.len() != shapes.len() {
        return Err("there is not one program per kernel".into());
    }
    struct Ordered<'a> {
        sm: u32,
        specific: bool,
        cubin: &'a [u8],
        ptx: &'a str,
    }
    let mut ordered: Vec<Ordered> = Vec::new();
    for code in devices {
        let (sm, specific) = match code.device {
            Device::Nvptx { sm, specific } => (u32::from(sm), specific),
            device @ Device::Amdgcn { .. } => {
                return Err(format!("{device} has no image format yet"));
            }
        };
        if let Some(cubin) = &code.cubin {
            for (index, shape) in shapes.iter().enumerate() {
                let name = format!("stone_k{index}");
                let kernel = cubin
                    .kernels
                    .iter()
                    .find(|kernel| kernel.name == name)
                    .ok_or_else(|| {
                        format!("the cubin for {} has no kernel '{name}'", code.device)
                    })?;
                if kernel.param_size != shape.params * 8 {
                    return Err(format!(
                        "kernel '{name}' for {} takes {} bytes of parameters, not {}",
                        code.device,
                        kernel.param_size,
                        shape.params * 8
                    ));
                }
            }
        }
        ordered.push(Ordered {
            sm,
            specific,
            cubin: code
                .cubin
                .as_ref()
                .map_or(&[][..], |cubin| &cubin.bytes[..]),
            ptx: &code.ptx,
        });
    }
    ordered.sort_by_key(|device| (device.sm, device.specific));

    let shapes_at = align(HEADER_SIZE + 4 * record_kernel.len(), 8);
    let devices_at = shapes_at + SHAPE_SIZE * shapes.len();
    let code_start = align(devices_at + DEVICE_SIZE * ordered.len(), 8);

    let mut bytes = vec![0u8; code_start];
    for (index, shape) in shapes.iter().enumerate() {
        let at = shapes_at + SHAPE_SIZE * index;
        put_u32(&mut bytes, at, shape.params);
        let flags =
            if shape.fail_flag { FLAG_FAIL } else { 0 } | if shape.float { FLAG_FLOAT } else { 0 };
        put_u32(&mut bytes, at + 4, flags);
        put_u64(&mut bytes, at + 8, shape.lists);
        put_u32(&mut bytes, at + 16, shape.cost.in_bytes);
        put_u32(&mut bytes, at + 20, shape.cost.out_bytes);
        put_u32(&mut bytes, at + 24, shape.cost.cpu_fs);
        put_u32(&mut bytes, at + 28, shape.cost.gpu_fs);
    }
    let mut code = Vec::new();
    for (index, program) in programs.iter().enumerate() {
        let at = shapes_at + SHAPE_SIZE * index;
        put_u64(&mut bytes, at + 32, (code_start + code.len()) as u64);
        put_u64(&mut bytes, at + 40, program.len() as u64);
        code.extend_from_slice(program);
        code.resize(align(code.len(), 8), 0);
    }
    for (index, device) in ordered.iter().enumerate() {
        let device_at = devices_at + DEVICE_SIZE * index;
        put_u32(&mut bytes, device_at, device.sm);
        put_u32(&mut bytes, device_at + 4, u32::from(device.specific));
        if !device.cubin.is_empty() {
            // a cubin starts on a boundary of its own
            code.resize(
                align(code_start + code.len(), CODE_ALIGNMENT) - code_start,
                0,
            );
            put_u64(&mut bytes, device_at + 8, (code_start + code.len()) as u64);
            put_u64(&mut bytes, device_at + 16, device.cubin.len() as u64);
            code.extend_from_slice(device.cubin);
            code.resize(align(code.len(), 8), 0);
        }
        if !device.ptx.is_empty() {
            if device.ptx.as_bytes().contains(&0) {
                return Err(format!("the PTX for sm_{} holds a 0 byte", device.sm));
            }
            put_u64(&mut bytes, device_at + 24, (code_start + code.len()) as u64);
            put_u64(&mut bytes, device_at + 32, device.ptx.len() as u64);
            code.extend_from_slice(device.ptx.as_bytes());
            code.push(0);
            code.resize(align(code.len(), 8), 0);
        }
    }
    bytes[..8].copy_from_slice(MAGIC);
    put_u32(&mut bytes, 8, VERSION);
    put_u32(&mut bytes, 12, ordered.len() as u32);
    put_u32(&mut bytes, 16, record_kernel.len() as u32);
    put_u32(&mut bytes, 20, shapes.len() as u32);
    for (index, &kernel) in record_kernel.iter().enumerate() {
        put_u32(&mut bytes, HEADER_SIZE + 4 * index, kernel as u32);
    }
    bytes.extend_from_slice(&code);
    let size = align(bytes.len(), 8);
    bytes.resize(size, 0);
    put_u64(&mut bytes, 24, size as u64);
    Ok(bytes)
}

/// Reads an image back, checking every offset.
///
/// For example, `parse(&build(..)?)` gives the records' kernels, the kernels' shapes, and, for
/// each device, the code it carries. Bytes that do not start with [`MAGIC`] are the error
/// `not a GPU image: ...`.
pub fn parse(bytes: &[u8]) -> Result<Image, String> {
    let bad = |reason: &str| format!("not a GPU image: {reason}");
    if bytes.get(..8) != Some(MAGIC) {
        return Err(bad("wrong magic"));
    }
    // the image may be followed by bytes of its section, such as the terminator of a string
    let size = bytes
        .get(24..32)
        .map(|slice| u64::from_le_bytes(slice.try_into().unwrap()))
        .ok_or_else(|| bad("truncated"))?;
    let bytes = usize::try_from(size)
        .ok()
        .and_then(|size| bytes.get(..size))
        .ok_or_else(|| bad("the size does not match"))?;
    let word = |at: usize| -> Result<u32, String> {
        let slice = bytes.get(at..at + 4).ok_or_else(|| bad("truncated"))?;
        Ok(u32::from_le_bytes(slice.try_into().unwrap()))
    };
    let long = |at: usize| -> Result<u64, String> {
        let slice = bytes.get(at..at + 8).ok_or_else(|| bad("truncated"))?;
        Ok(u64::from_le_bytes(slice.try_into().unwrap()))
    };
    let offset = |at: usize| -> Result<usize, String> {
        usize::try_from(long(at)?).map_err(|_| bad("an offset is too large"))
    };
    let range = |at: usize| -> Result<&[u8], String> {
        let (start, size) = (offset(at)?, offset(at + 8)?);
        let end = start
            .checked_add(size)
            .ok_or_else(|| bad("bad code range"))?;
        bytes.get(start..end).ok_or_else(|| bad("code is cut off"))
    };
    if word(8)? != VERSION {
        return Err(bad("unknown version"));
    }
    let (devices, records, kernels) = (word(12)? as usize, word(16)? as usize, word(20)? as usize);
    let mut record_kernel = Vec::new();
    for index in 0..records {
        let kernel = word(HEADER_SIZE + 4 * index)?;
        if kernel as usize >= kernels {
            return Err(bad("a record names a missing kernel"));
        }
        record_kernel.push(kernel);
    }
    let shapes_at = align(HEADER_SIZE + 4 * records, 8);
    let mut shapes = Vec::new();
    let mut programs = Vec::new();
    for index in 0..kernels {
        let at = shapes_at + SHAPE_SIZE * index;
        let program = range(at + 32)?;
        if !program.is_empty() {
            programs.push(program.to_vec());
        }
        let flags = word(at + 4)?;
        shapes.push(Shape {
            params: word(at)?,
            fail_flag: flags & FLAG_FAIL != 0,
            float: flags & FLAG_FLOAT != 0,
            lists: long(at + 8)?,
            cost: Cost {
                in_bytes: word(at + 16)?,
                out_bytes: word(at + 20)?,
                cpu_fs: word(at + 24)?,
                gpu_fs: word(at + 28)?,
            },
        });
    }
    let devices_at = shapes_at + SHAPE_SIZE * kernels;
    let mut images = Vec::new();
    for index in 0..devices {
        let at = devices_at + DEVICE_SIZE * index;
        let ptx = range(at + 24)?;
        if !ptx.is_empty() && bytes.get(offset(at + 24)? + ptx.len()) != Some(&0) {
            return Err(bad("the PTX has no 0 byte after it"));
        }
        images.push(DeviceImage {
            sm: word(at)?,
            specific: word(at + 4)? != 0,
            cubin: range(at + 8)?.to_vec(),
            ptx: ptx.to_vec(),
        });
    }
    if programs.len() != kernels {
        programs.clear();
    }
    Ok(Image {
        record_kernel,
        shapes,
        programs,
        devices: images,
    })
}

/// Returns which device entry, and which part of it, a GPU driver should load for a GPU of
/// compute capability `major`.`minor`: the cubin of the newest device of the GPU's major
/// version that is not newer than it, else the PTX of the newest device that is not newer than
/// it, which the driver compiles for it. Code for a specific device (`sm_90a`) loads only on
/// exactly that capability. `gpu_cuda.stn`'s `pick_module` repeats this rule.
///
/// For example, with a cubin and PTX for 7.5, a 7.5 GPU gets the cubin and an 8.9 GPU the PTX,
/// and a 6.1 GPU nothing.
pub fn select_module(devices: &[DeviceImage], major: u32, minor: u32) -> Option<(usize, Module)> {
    let gpu = major * 10 + minor;
    newest(devices, gpu, |device| {
        device.sm / 10 == major && !device.cubin.is_empty()
    })
    .map(|index| (index, Module::Cubin))
    .or_else(|| {
        newest(devices, gpu, |device| !device.ptx.is_empty()).map(|index| (index, Module::Ptx))
    })
}

/// Returns the index of the newest of `devices` that `fits` and that runs on a GPU of
/// capability `gpu` (times 10): not newer than it, and exactly it if specific.
fn newest(devices: &[DeviceImage], gpu: u32, fits: impl Fn(&DeviceImage) -> bool) -> Option<usize> {
    devices
        .iter()
        .enumerate()
        .filter(|(_, device)| {
            fits(device) && device.sm <= gpu && (!device.specific || device.sm == gpu)
        })
        .max_by_key(|(_, device)| (device.sm, device.specific))
        .map(|(index, _)| index)
}

/// Returns assembly text that places `image` in `.rodata` under [`LABEL`].
///
/// For example, an image of 64 bytes becomes a `.section .rodata` directive, an alignment of 128,
/// the label, and one `.string` of escaped bytes.
pub fn assembly(image: &[u8]) -> String {
    format!(
        "\t.section .rodata\n\t.balign\t{CODE_ALIGNMENT}\n{LABEL}:\n\t.string \"{}\"\n",
        escape_bytes(image)
    )
}

fn align(value: usize, to: usize) -> usize {
    value.div_ceil(to) * to
}

fn put_u32(bytes: &mut [u8], at: usize, value: u32) {
    bytes[at..at + 4].copy_from_slice(&value.to_le_bytes());
}

fn put_u64(bytes: &mut [u8], at: usize, value: u64) {
    bytes[at..at + 8].copy_from_slice(&value.to_le_bytes());
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::Architecture;
    use crate::codegen::asm;
    use crate::codegen::gpu::cubin;

    const TWO_KERNELS: &[u8] = include_bytes!("testdata/two_kernels.sm_75.cubin");

    fn device(name: &str) -> Device {
        name.parse().unwrap()
    }

    /// `stone_k0` is `a * 2.0 + b` and `stone_k1` divides, as the fixture's PTX has them.
    fn shapes() -> Vec<Shape> {
        vec![
            Shape {
                float: true,
                fail_flag: false,
                params: 4,
                lists: 0b1101,
                cost: Cost {
                    in_bytes: 16,
                    out_bytes: 8,
                    cpu_fs: 1_680_000,
                    gpu_fs: 60_000,
                },
            },
            Shape {
                float: true,
                fail_flag: true,
                params: 5,
                lists: 0b1101,
                cost: Cost {
                    in_bytes: 16,
                    out_bytes: 8,
                    cpu_fs: 1_000_000,
                    gpu_fs: 80_000,
                },
            },
        ]
    }

    fn code(name: &str) -> DeviceCode {
        DeviceCode {
            device: device(name),
            cubin: Some(Cubin {
                bytes: TWO_KERNELS.to_vec(),
                kernels: cubin::parse(TWO_KERNELS).unwrap(),
            }),
            ptx: format!(".version 6.3\n.target {name}\n"),
        }
    }

    fn ptx_only(name: &str) -> DeviceCode {
        DeviceCode {
            cubin: None,
            ..code(name)
        }
    }

    fn cubin_only(name: &str) -> DeviceCode {
        DeviceCode {
            ptx: String::new(),
            ..code(name)
        }
    }

    /// Returns where the cubin of device `index` starts in an image of `records` records and two
    /// kernels.
    fn cubin_at(bytes: &[u8], records: usize, index: usize) -> usize {
        let at = align(HEADER_SIZE + 4 * records, 8) + SHAPE_SIZE * 2 + DEVICE_SIZE * index + 8;
        u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap()) as usize
    }

    #[test]
    fn an_image_gives_back_each_kernels_program_for_a_simulated_gpu() {
        let programs = vec![vec![1, 2, 1, 3, 16], vec![1, 2, 20]];
        let bytes = build(&[0, 1], &shapes(), &programs, &[]).unwrap();
        let image = parse(&bytes).unwrap();
        assert_eq!(image.programs, programs);
        assert_eq!(image.shapes, shapes());
        // a cubin after the programs still starts on a 128-byte boundary
        let bytes = build(&[0, 1], &shapes(), &programs, &[code("sm_75")]).unwrap();
        let image = parse(&bytes).unwrap();
        assert_eq!(image.programs, programs);
        assert_eq!(cubin_at(&bytes, 2, 0) % 128, 0);
        let error = build(&[0], &shapes(), &programs[..1], &[]).unwrap_err();
        assert!(error.contains("one program per kernel"), "{error}");
    }

    #[test]
    fn an_image_carries_each_devices_cubin_and_ptx() {
        let bytes = build(&[1, 0], &shapes(), &[], &[code("sm_75")]).unwrap();
        assert_eq!(bytes.len() % 8, 0);
        let image = parse(&bytes).unwrap();
        assert_eq!(image.record_kernel, [1, 0]);
        assert_eq!(image.shapes, shapes());
        let device = &image.devices[0];
        assert_eq!((device.sm, device.specific), (75, false));
        assert_eq!(device.cubin, TWO_KERNELS);
        assert_eq!(device.ptx, b".version 6.3\n.target sm_75\n");
        // the records start right after the header
        assert_eq!(&bytes[HEADER_SIZE..HEADER_SIZE + 4], &1u32.to_le_bytes());
        // the cubin starts on a 128-byte boundary and the PTX ends with a 0 byte
        assert_eq!(cubin_at(&bytes, 2, 0) % 128, 0);
        let ptx = bytes
            .windows(7)
            .position(|window| window == b".target")
            .unwrap();
        let end = ptx + bytes[ptx..].iter().position(|&byte| byte == 0).unwrap();
        assert_eq!(&bytes[end - 6..end], b"sm_75\n");
    }

    #[test]
    fn a_device_may_carry_its_ptx_or_its_cubin_alone() {
        let devices = [ptx_only("sm_50"), cubin_only("sm_75"), cubin_only("sm_86")];
        let bytes = build(&[0], &shapes(), &[], &devices).unwrap();
        let image = parse(&bytes).unwrap();
        assert_eq!(image.devices.len(), 3);
        assert_eq!(image.devices[0].sm, 50);
        assert!(image.devices[0].cubin.is_empty());
        assert_eq!(image.devices[0].ptx, b".version 6.3\n.target sm_50\n");
        for (index, device) in image.devices.iter().enumerate().skip(1) {
            assert!(device.ptx.is_empty());
            assert_eq!(device.cubin, TWO_KERNELS);
            assert_eq!(cubin_at(&bytes, 1, index) % 128, 0);
        }
    }

    #[test]
    fn devices_are_sorted_by_capability() {
        let devices = [code("sm_90"), code("sm_75"), code("sm_90a")];
        let bytes = build(&[], &shapes(), &[], &devices).unwrap();
        let image = parse(&bytes).unwrap();
        let order: Vec<(u32, bool)> = image.devices.iter().map(|d| (d.sm, d.specific)).collect();
        assert_eq!(order, [(75, false), (90, false), (90, true)]);
    }

    #[test]
    fn a_kernel_the_cubin_lacks_or_with_other_parameters_is_an_error() {
        let mut shapes = shapes();
        shapes.push(shapes[0]);
        let error = build(&[0], &shapes, &[], &[code("sm_75")]).unwrap_err();
        assert_eq!(error, "the cubin for sm_75 has no kernel 'stone_k2'");
        let mut shapes = self::shapes();
        shapes[0].params = 3;
        let error = build(&[0], &shapes, &[], &[code("sm_75")]).unwrap_err();
        assert!(
            error.starts_with("kernel 'stone_k0' for sm_75 takes 32 bytes"),
            "{error}"
        );
        let error = build(&[2], &self::shapes(), &[], &[code("sm_75")]).unwrap_err();
        assert!(error.contains("a kernel that does not exist"), "{error}");
        let error = build(&[0], &self::shapes(), &[], &[code("gfx1100")]).unwrap_err();
        assert!(error.contains("no image format"), "{error}");
    }

    #[test]
    fn a_damaged_image_is_an_error() {
        let bytes = build(&[0, 1], &shapes(), &[], &[code("sm_75")]).unwrap();
        assert!(parse(b"").unwrap_err().starts_with("not a GPU image"));
        assert!(parse(&[0; 64]).unwrap_err().starts_with("not a GPU image"));
        let mut cut = bytes.clone();
        cut.truncate(bytes.len() - 8);
        assert!(parse(&cut).unwrap_err().starts_with("not a GPU image"));
        // a record that names a kernel past the last
        let mut wrong = bytes.clone();
        wrong[HEADER_SIZE] = 9;
        assert!(parse(&wrong).unwrap_err().contains("missing kernel"));
        // a code range outside the image
        let mut far = bytes.clone();
        let at = align(HEADER_SIZE + 8, 8) + SHAPE_SIZE * 2 + 8;
        far[at..at + 8].copy_from_slice(&u64::MAX.to_le_bytes());
        assert!(parse(&far).unwrap_err().starts_with("not a GPU image"));
        // an older layout
        let mut old = bytes.clone();
        old[8] = 5;
        assert!(parse(&old).unwrap_err().contains("unknown version"));
        // trailing bytes after the image are fine
        let mut longer = bytes.clone();
        longer.push(0);
        assert!(parse(&longer).is_ok());
    }

    fn device_image(sm: u32, specific: bool) -> DeviceImage {
        DeviceImage {
            sm,
            specific,
            cubin: b"cubin".to_vec(),
            ptx: b"ptx".to_vec(),
        }
    }

    fn ptx_image(sm: u32, specific: bool) -> DeviceImage {
        DeviceImage {
            cubin: Vec::new(),
            ..device_image(sm, specific)
        }
    }

    #[test]
    fn a_cubin_runs_on_the_newest_gpu_of_its_major_version_that_is_not_older() {
        let devices = [
            device_image(70, false),
            device_image(75, false),
            device_image(80, false),
        ];
        let cubin = |major, minor| match select_module(&devices, major, minor) {
            Some((index, Module::Cubin)) => Some(index),
            _ => None,
        };
        assert_eq!(cubin(7, 2), Some(0));
        assert_eq!(cubin(7, 5), Some(1));
        assert_eq!(cubin(7, 9), Some(1));
        assert_eq!(cubin(8, 6), Some(2));
        assert_eq!(cubin(6, 1), None);
        assert_eq!(cubin(9, 0), None);
    }

    #[test]
    fn code_for_a_specific_device_runs_only_on_that_capability() {
        let devices = [device_image(90, false), device_image(90, true)];
        assert_eq!(select_module(&devices, 9, 0), Some((1, Module::Cubin)));
        let only = [device_image(90, true)];
        assert_eq!(select_module(&only, 9, 0), Some((0, Module::Cubin)));
        assert_eq!(select_module(&only, 9, 2), None);
        let mixed = [device_image(90, true), device_image(90, false)];
        assert_eq!(select_module(&mixed, 9, 2), Some((1, Module::Cubin)));
    }

    #[test]
    fn a_driver_loads_a_fitting_cubin_and_else_the_newest_ptx_not_newer_than_the_gpu() {
        let devices = [device_image(70, false), device_image(75, false)];
        assert_eq!(select_module(&devices, 7, 5), Some((1, Module::Cubin)));
        assert_eq!(select_module(&devices, 7, 2), Some((0, Module::Cubin)));
        // a newer major version compiles the newest PTX
        assert_eq!(select_module(&devices, 8, 9), Some((1, Module::Ptx)));
        assert_eq!(select_module(&devices, 12, 0), Some((1, Module::Ptx)));
        // nothing runs on an older GPU
        assert_eq!(select_module(&devices, 6, 1), None);
        assert_eq!(select_module(&[], 7, 5), None);
    }

    #[test]
    fn a_device_without_a_cubin_gives_its_ptx() {
        let devices = [ptx_image(75, false)];
        assert_eq!(select_module(&devices, 7, 5), Some((0, Module::Ptx)));
        // a cubin of the GPU's major version wins over newer PTX
        let devices = [device_image(80, false), ptx_image(86, false)];
        assert_eq!(select_module(&devices, 8, 6), Some((0, Module::Cubin)));
        assert_eq!(select_module(&devices, 8, 9), Some((0, Module::Cubin)));
        assert_eq!(select_module(&devices, 9, 0), Some((1, Module::Ptx)));
        // specific PTX compiles only for its own capability
        let devices = [ptx_image(75, false), ptx_image(90, true)];
        assert_eq!(select_module(&devices, 9, 0), Some((1, Module::Ptx)));
        assert_eq!(select_module(&devices, 10, 0), Some((0, Module::Ptx)));
    }

    #[test]
    fn the_assembly_places_the_image_in_rodata_unchanged() {
        let bytes = build(&[0, 1], &shapes(), &[], &[code("sm_75")]).unwrap();
        let text = assembly(&bytes);
        assert!(text.starts_with("\t.section .rodata\n\t.balign\t128\nstone.gpu_image:\n"));
        let object = asm::assemble(
            &format!("\t.text\n_start:\n\tret\n{text}"),
            Architecture::X64,
        )
        .unwrap();
        let label = object
            .symbols
            .iter()
            .find(|symbol| symbol.name == LABEL)
            .expect("the label is defined");
        let at = label.offset as usize;
        // the string adds a terminator after the image
        assert_eq!(&object.rodata[at..at + bytes.len()], &bytes[..]);
        assert_eq!(object.rodata[at + bytes.len()], 0);
        assert_eq!(at % 128, 0);
        assert_eq!(parse(&object.rodata[at..]).unwrap(), parse(&bytes).unwrap());
    }
}
