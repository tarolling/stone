//! The GPUs a build writes code for.
//!
//! A build for Linux or Windows of a program with arithmetic on lists carries code for a set of
//! NVIDIA GPUs ([`DEFAULT_DEVICES`]): PTX for the oldest, which every newer GPU's driver
//! compiles when the program first runs, and, when `ptxas` runs, a cubin for each, so common
//! GPUs need no compiling. The program measures the GPU it finds when it first launches a kernel
//! and keeps what it found for later runs (`gpu_plan.stn`), so nothing here depends on the
//! machine that builds. `--no-gpu` builds no GPU code at all, and [`DEVICES_VARIABLE`] names
//! devices instead.

use crate::codegen::device::Device;

/// The environment variable that names the GPUs a build writes code for instead of the default
/// ones, separated by commas, such as `sm_75,sm_89`, or none when empty.
pub const DEVICES_VARIABLE: &str = "STONE_GPU_DEVICES";

/// The GPUs a build writes code for by default: the oldest whose PTX every later GPU's driver
/// compiles, and the ones common enough to carry a cubin for.
pub const DEFAULT_DEVICES: [&str; 7] = [
    "sm_50", "sm_75", "sm_80", "sm_86", "sm_89", "sm_90", "sm_120",
];

/// The GPUs a build writes code for.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Gpu {
    pub devices: Vec<Device>,
    /// Whether [`DEVICES_VARIABLE`] named the devices. A build of the default devices carries
    /// PTX for the first alone, leaves out a device `ptxas` cannot compile for, and says nothing
    /// when there is no `ptxas`.
    pub named: bool,
}

impl Gpu {
    /// Returns the default devices, [`DEFAULT_DEVICES`].
    ///
    /// For example, `Gpu::standard().devices[0]` is `sm_50`.
    pub fn standard() -> Gpu {
        Gpu {
            devices: DEFAULT_DEVICES
                .iter()
                .map(|name| name.parse().expect("a default device is a device"))
                .collect(),
            named: false,
        }
    }
}

/// Returns the devices `value`, the setting of [`DEVICES_VARIABLE`], names, each one stone can
/// write code for, or why not.
///
/// For example, `sm_75,sm_89` gives two devices, an empty value none, and `gfx1100` the error
/// `STONE_GPU_DEVICES: AMD GPUs (gfx1100) are not supported yet`.
pub fn forced_devices(value: &str) -> Result<Vec<Device>, String> {
    let mut devices = Vec::new();
    for name in value
        .split(',')
        .map(str::trim)
        .filter(|name| !name.is_empty())
    {
        let device: Device = name
            .parse()
            .map_err(|error| format!("{DEVICES_VARIABLE}: {error}"))?;
        device
            .ptx_version()
            .map_err(|error| format!("{DEVICES_VARIABLE}: {error}"))?;
        if !devices.contains(&device) {
            devices.push(device);
        }
    }
    Ok(devices)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_default_devices_start_with_the_oldest_and_have_ptx_versions() {
        let gpu = Gpu::standard();
        assert!(!gpu.named);
        assert_eq!(gpu.devices.len(), DEFAULT_DEVICES.len());
        let sms: Vec<String> = gpu.devices.iter().map(Device::to_string).collect();
        assert_eq!(sms, DEFAULT_DEVICES);
        for device in &gpu.devices {
            device.ptx_version().unwrap();
        }
    }

    #[test]
    fn forced_devices_are_ones_stone_writes_code_for() {
        let names = |value: &str| -> Vec<String> {
            forced_devices(value)
                .unwrap()
                .iter()
                .map(Device::to_string)
                .collect()
        };
        assert_eq!(names("sm_75,sm_89"), ["sm_75", "sm_89"]);
        assert_eq!(names(" sm_75 , sm_75 "), ["sm_75"]);
        assert!(names("").is_empty());
        assert_eq!(
            forced_devices("sm_75,gfx1100").unwrap_err(),
            "STONE_GPU_DEVICES: AMD GPUs (gfx1100) are not supported yet"
        );
        assert!(
            forced_devices("cuda")
                .unwrap_err()
                .starts_with("STONE_GPU_DEVICES: unknown GPU 'cuda'")
        );
    }
}
