//! The cryptography TLS needs, written in stone as internal modules that only stone's own
//! modules may use, so both backends compute it alike on every target.
//!
//! `crypto_hash` holds SHA-256, SHA-384, SHA-512, HMAC, and HKDF, `crypto_aead`
//! ChaCha20-Poly1305 and AES-GCM, `crypto_bignum` Montgomery arithmetic modulo an odd number,
//! `crypto_ec` X25519 and P-256 and P-384 ECDH and ECDSA verification, and `crypto_rsa` RSA
//! PKCS #1 v1.5 and PSS verification. Each module's vectors are a
//! program in `src/stdlib/crypto/` beside the output it must print, which the tests here run
//! under the interpreter and compiled.

/// The modules, by name with their source.
pub const INTERNAL_SOURCES: [(&str, &str); 6] = [
    ("crypto_hash", include_str!("crypto_hash.stn")),
    ("crypto_aead", include_str!("crypto_aead.stn")),
    ("crypto_bignum", include_str!("crypto_bignum.stn")),
    ("crypto_ec", include_str!("crypto_ec.stn")),
    ("crypto_rsa", include_str!("crypto_rsa.stn")),
    ("tls_x509", include_str!("tls_x509.stn")),
];

#[cfg(test)]
mod tests {
    use crate::project::MapSources;
    use std::path::{Path, PathBuf};

    /// The directory holding the vector programs.
    fn vectors() -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("src/stdlib/crypto")
    }

    /// Runs `source`, which may use stone's internal modules, under the interpreter and compiled
    /// for the host with the leak check on, and for the other processor under qemu when
    /// [`crossed`] finds one, requiring all to print the same, and gives what they print.
    fn run_both(name: &str, source: &str) -> String {
        let linked = crate::project::link_internal(
            Path::new("main.stn"),
            source,
            &MapSources::default(),
            &[],
        );
        let (sources, checked) = crate::driver::check_linked(linked, &MapSources::default());
        let checked = checked.unwrap_or_else(|error| {
            let rendered: Vec<String> = error.0.iter().map(|d| sources.render(d)).collect();
            panic!("{}", rendered.join(""))
        });
        let mut out = Vec::new();
        crate::driver::run_module(
            &checked.module,
            &checked.calls,
            &mut std::io::empty(),
            &mut out,
            &[],
            crate::interpreter::Limits::DEFAULT,
        )
        .unwrap_or_else(|error| panic!("{name} failed under the interpreter: {error}"));
        let interpreted = String::from_utf8(out).unwrap();

        let host = crate::codegen::Target::host().unwrap();
        let compiled = run_compiled(name, &checked, &sources, host, None);
        assert_eq!(interpreted, compiled, "{name} prints differently compiled");
        if let Some((target, qemu)) = crossed() {
            let crossed = run_compiled(name, &checked, &sources, target, Some(qemu));
            assert_eq!(
                interpreted, crossed,
                "{name} prints differently built for {target}"
            );
        }
        interpreted
    }

    /// Builds `checked` for `target` and runs it with the leak check on, under `qemu` if given,
    /// giving what it prints.
    fn run_compiled(
        name: &str,
        checked: &crate::driver::Checked,
        sources: &crate::project::SourceMap,
        target: crate::codegen::Target,
        qemu: Option<&str>,
    ) -> String {
        let dir = std::env::temp_dir().join(format!(
            "stone-crypto-{}-{name}-{target}",
            std::process::id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join(match target.os {
            crate::codegen::Os::Windows => "main.exe",
            _ => "main",
        });
        crate::driver::compile_module(
            checked,
            sources,
            &exe,
            target,
            crate::codegen::pe::Subsystem::Console,
            &crate::driver::Gpu::default(),
            false,
        )
        .unwrap();
        let mut command = match qemu {
            Some(qemu) => {
                let mut command = std::process::Command::new(qemu);
                command.arg(&exe);
                command
            }
            None => std::process::Command::new(&exe),
        };
        let output = command.env("STONE_LEAK_CHECK", "1").output().unwrap();
        let _ = std::fs::remove_dir_all(&dir);
        assert!(
            output.status.success(),
            "{name} failed built for {target}: {output:?}"
        );
        String::from_utf8(output.stdout).unwrap()
    }

    /// The other processor's Linux target and the qemu that runs it, when this is Linux and
    /// that qemu is on `PATH`, so the vectors run as arm64 code on an x86-64 machine too.
    fn crossed() -> Option<(crate::codegen::Target, &'static str)> {
        use crate::codegen::{Architecture, Target};
        if !cfg!(target_os = "linux") {
            return None;
        }
        let (target, qemu) = match Target::host().ok()?.arch {
            Architecture::X64 => (Target::ARM64_LINUX, "qemu-aarch64"),
            Architecture::Arm64 => (Target::X64_LINUX, "qemu-x86_64"),
        };
        let runs = std::process::Command::new(qemu)
            .arg("--version")
            .output()
            .is_ok_and(|output| output.status.success());
        runs.then_some((target, qemu))
    }

    /// Runs the vector program `name` and compares what it prints with its `.out` file, line by
    /// line, so a failure names the vector.
    fn vectors_hold(name: &str) {
        let dir = vectors();
        let source = std::fs::read_to_string(dir.join(format!("{name}.stn"))).unwrap();
        let expected = std::fs::read_to_string(dir.join(format!("{name}.out"))).unwrap();
        let printed = run_both(name, &source);
        for (got, want) in printed.lines().zip(expected.lines()) {
            assert_eq!(got, want);
        }
        assert_eq!(printed.lines().count(), expected.lines().count());
    }

    #[test]
    fn sha2_and_hmac_match_their_vectors() {
        vectors_hold("hash");
    }

    #[test]
    fn hkdf_and_the_tls_key_schedule_match_their_vectors() {
        vectors_hold("kdf");
    }

    #[test]
    fn chacha20_poly1305_and_aes_gcm_match_their_vectors() {
        vectors_hold("aead");
    }

    #[test]
    fn x25519_and_the_nist_curves_match_their_vectors() {
        vectors_hold("ec");
    }

    #[test]
    fn rsa_signatures_match_their_vectors() {
        vectors_hold("rsa");
    }

    #[test]
    fn certificates_chains_and_host_names_check_as_python_says() {
        vectors_hold("x509");
    }

    /// Whether Windows programs run here: on Windows, or under WSL, whose interop runs them.
    fn runs_windows_programs() -> bool {
        cfg!(windows)
            || std::fs::read_dir("/proc/sys/fs/binfmt_misc").is_ok_and(|entries| {
                entries.flatten().any(|entry| {
                    entry
                        .file_name()
                        .to_string_lossy()
                        .starts_with("WSLInterop")
                })
            })
    }

    #[test]
    fn windows_programs_find_their_roots_in_the_system_store() {
        // the store's roots are read natively, so the build checks the routine assembles and
        // links on any machine, and runs where Windows programs can
        let source = "use tls_x509\n\
                      roots = tls_x509.system_roots().unwrap()\n\
                      parsed = 0\n\
                      for der in roots.roots:\n    \
                          if tls_x509.parse(der).is_ok():\n        \
                              parsed += 1\n\
                      print(roots.roots.len() > 10 and parsed > 10)\n";
        let linked = crate::project::link_internal(
            Path::new("main.stn"),
            source,
            &MapSources::default(),
            &[],
        );
        let (sources, checked) = crate::driver::check_linked(linked, &MapSources::default());
        let checked = checked.unwrap_or_else(|_| panic!("the roots program does not check"));
        let dir = std::env::temp_dir().join(format!("stone-crypto-{}-roots", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("roots.exe");
        crate::driver::compile_module(
            &checked,
            &sources,
            &exe,
            crate::codegen::Target::X64_WINDOWS,
            crate::codegen::pe::Subsystem::Console,
            &crate::driver::Gpu::default(),
            false,
        )
        .unwrap();
        if runs_windows_programs() {
            let output = std::process::Command::new(&exe)
                .env_remove("SSL_CERT_FILE")
                .env_remove("SSL_CERT_DIR")
                .env("STONE_LEAK_CHECK", "1")
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            assert_eq!(String::from_utf8_lossy(&output.stdout).trim(), "true");
        }
        let _ = std::fs::remove_dir_all(&dir);
    }
}
