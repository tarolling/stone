//! The `tls` module's tests: a stone program connects under both backends to `openssl s_server`
//! serving the test certificates of `tests/tls/` (written by its `make.py`), once per way a
//! server may answer. They are skipped, with a note, where OpenSSL 3 is not on `PATH`.

use super::*;
use std::io::{BufRead, BufReader};
use std::process::{Child, Stdio};

/// Whether `openssl` on `PATH` is OpenSSL 3, whose `s_server` speaks TLS 1.3 with the options
/// these tests give it (LibreSSL's, which macOS has, does not take them all).
fn has_openssl() -> bool {
    Command::new("openssl")
        .arg("version")
        .output()
        .is_ok_and(|output| String::from_utf8_lossy(&output.stdout).starts_with("OpenSSL 3"))
}

/// The directory of the test certificates.
fn certificates() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/tls")
}

/// An `openssl s_server` on a free port of the loopback, which writes each line it reads back
/// reversed, for two connections, one per backend.
struct Server {
    child: Child,
    port: u16,
}

impl Server {
    /// Starts a server with the options `args`, whose files are in [`certificates`].
    fn start(args: &[&str]) -> Server {
        Server::spawn(&["-rev", "-naccept", "2"], args)
    }

    /// Starts a server that answers each HTTP `GET` for two connections with a file of
    /// [`certificates`], with the options `args`.
    fn web(args: &[&str]) -> Server {
        Server::spawn(&["-WWW", "-naccept", "2"], args)
    }

    /// Starts a server in [`certificates`] with the options `mode` and then `args`, whose files
    /// are there.
    fn spawn(mode: &[&str], args: &[&str]) -> Server {
        let dir = certificates();
        let mut command = Command::new("openssl");
        command
            .args(["s_server", "-accept", "0"])
            .args(mode)
            .current_dir(&dir);
        for arg in args {
            if arg.ends_with(".pem") || arg.ends_with(".key") {
                command.arg(dir.join(arg));
            } else {
                command.arg(arg);
            }
        }
        let mut child = command
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("openssl should start");
        let mut lines = BufReader::new(child.stdout.take().unwrap()).lines();
        let port = loop {
            let line = lines
                .next()
                .expect("openssl s_server should say where it listens")
                .unwrap();
            if let Some(port) = line
                .strip_prefix("ACCEPT ")
                .and_then(|a| a.rsplit(':').next())
            {
                break port.parse().unwrap();
            }
        };
        // reads on, so the server never blocks writing what it reports
        std::thread::spawn(move || lines.for_each(drop));
        Server { child, port }
    }
}

impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// Connects to each port and host given in turn, sends two lines and then 300 more in one
/// write, so it takes several records each way, and prints what comes back.
const CLIENT: &str = r#"use tls
a = args()
i = 0
while i < a.len():
    port = int(a[i]).unwrap()
    host = a[i + 1]
    i += 2
    match tls.connect(host, port):
        case ok(s):
            s.set_timeout(30.0)
            s.send("hello tls\nsecond line\n").unwrap()
            first = s.read_line().unwrap()
            second = s.read_exact(12).unwrap()
            many = ""
            for k in range(300):
                many += "{k:03} abcdefghijklmnopqrstuvwxyz abcdefghijklmnopqrstuvwxyz abcdefghijklmnopqrstuvwxyz\n"
            s.send(many).unwrap()
            same = 0
            last = ""
            for k in range(300):
                line = s.read_line().unwrap().unwrap()
                n = "{k:03}"
                if line.len() == 84 and line.endswith(n[2:3] + n[1:2] + n[0:1]):
                    same += 1
                last = line
            print("{s.cipher_suite()} {first} {second} {same} {last[0:10]}")
            s.close()
        case err(e):
            print(e)
"#;

#[test]
fn tls_connections_work_alike_under_both_backends_against_openssl() {
    if !has_openssl() {
        eprintln!("skipping: OpenSSL 3's openssl is not on PATH");
        return;
    }
    // each server's options, the host to ask for, and what the client prints
    let cases: [(&[&str], &str, &str); 12] = [
        (
            &["-cert", "ec.pem", "-key", "ec.key"],
            "localhost",
            "TLS_CHACHA20_POLY1305_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        (
            &[
                "-cert",
                "ec.pem",
                "-key",
                "ec.key",
                "-ciphersuites",
                "TLS_AES_128_GCM_SHA256",
            ],
            "localhost",
            "TLS_AES_128_GCM_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        (
            &[
                "-cert",
                "ec.pem",
                "-key",
                "ec.key",
                "-ciphersuites",
                "TLS_AES_256_GCM_SHA384",
            ],
            "localhost",
            "TLS_AES_256_GCM_SHA384 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        // a key share for x25519 makes the server ask again for P-256
        (
            &["-cert", "ec.pem", "-key", "ec.key", "-groups", "P-256"],
            "localhost",
            "TLS_CHACHA20_POLY1305_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        (
            &["-cert", "p384.pem", "-key", "p384.key"],
            "localhost",
            "TLS_CHACHA20_POLY1305_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        (
            &[
                "-cert",
                "rsa.pem",
                "-key",
                "rsa.key",
                "-cert_chain",
                "rsa_chain.pem",
            ],
            "localhost",
            "TLS_CHACHA20_POLY1305_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        // a request for the client's certificate, which it answers with none
        (
            &["-cert", "ec.pem", "-key", "ec.key", "-verify", "1"],
            "127.0.0.1",
            "TLS_CHACHA20_POLY1305_SHA256 some('slt olleh') b'enil dnoces\\n' 300 zyxwvutsrq",
        ),
        (
            &["-cert", "other_host.pem", "-key", "other_host.key"],
            "localhost",
            "tls: the certificate is not valid for 'localhost'",
        ),
        (
            &["-cert", "expired.pem", "-key", "expired.key"],
            "localhost",
            "tls: the certificate has expired or is not yet valid",
        ),
        // without the intermediate, the chain leads nowhere
        (
            &["-cert", "rsa.pem", "-key", "rsa.key"],
            "localhost",
            "tls: the certificate was signed by an unknown authority",
        ),
        (
            &["-cert", "ec.pem", "-key", "ec.key", "-tls1_2"],
            "localhost",
            "tls: protocol_version from 'localhost'",
        ),
        (
            &["-cert", "ec.pem", "-key", "ec.key", "-groups", "P-384"],
            "localhost",
            "tls: handshake_failure from 'localhost'",
        ),
    ];
    let servers: Vec<Server> = cases.iter().map(|(args, ..)| Server::start(args)).collect();
    let mut args = vec![];
    for (server, (_, host, _)) in servers.iter().zip(&cases) {
        args.push(server.port.to_string());
        args.push(host.to_string());
    }
    let dir = project("tls_openssl", &[("main.stn", CLIENT)]);
    let build = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "main.stn", "-o", "out"])
        .current_dir(&dir)
        .output()
        .expect("stone should run");
    assert!(build.status.success(), "{build:?}");
    let roots = certificates().join("ca.pem");
    let run = |command: &mut Command| {
        command
            .args(&args)
            .current_dir(&dir)
            .env("SSL_CERT_FILE", &roots)
            .env_remove("SSL_CERT_DIR")
            .env("STONE_LEAK_CHECK", "1")
            .output()
            .expect("the program should run")
    };
    let interpreted =
        run(Command::new(env!("CARGO_BIN_EXE_stone")).args(["run", "main.stn", "--"]));
    let built = run(&mut Command::new(dir.join("out")));
    let outputs = [interpreted, built];
    assert_same_output(&outputs);
    let printed = String::from_utf8_lossy(&outputs[0].stdout);
    for (line, (_, host, expected)) in printed.lines().zip(&cases) {
        assert_eq!(line, *expected, "connecting to {host}");
    }
    assert_eq!(printed.lines().count(), cases.len());
}

#[test]
fn tls_needs_trusted_roots() {
    let source = "use tls\nmatch tls.connect(\"localhost\", 1):\n    case ok(_):\n        \
                  print(\"connected\")\n    case err(e):\n        print(e)\n";
    // a store with no certificate, found before any connection is made
    let env = [("SSL_CERT_FILE", "empty.pem"), ("SSL_CERT_DIR", "")];
    let write = |dir: &Path| std::fs::write(dir.join("empty.pem"), "").unwrap();
    let (_, outputs) = run_and_build_env("tls_no_roots", source, write, &env);
    assert_same_output(&outputs);
    assert_eq!(
        String::from_utf8_lossy(&outputs[0].stdout),
        "tls: no trusted certificates: set SSL_CERT_FILE\n"
    );
}

/// Runs `program`, which connects to the port it is given, against an `openssl s_server` whose
/// standard input asks for key updates, once the client says `ready`: one the client must answer
/// with its own, and one it need not, each followed by a line the client reads and answers.
/// Gives what it printed.
fn through_key_updates(program: &mut Command) -> String {
    use std::io::Write;
    use std::sync::mpsc;
    use std::time::Duration;
    let dir = certificates();
    let mut server = Command::new("openssl")
        .args(["s_server", "-accept", "0", "-naccept", "1", "-cert"])
        .arg(dir.join("ec.pem"))
        .arg("-key")
        .arg(dir.join("ec.key"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("openssl should start");
    let (send, lines) = mpsc::channel();
    let out = BufReader::new(server.stdout.take().unwrap());
    std::thread::spawn(move || {
        for line in out.lines().map_while(Result::ok) {
            if send.send(line).is_err() {
                break;
            }
        }
    });
    let wait_for = |wanted: &str| loop {
        let line = lines
            .recv_timeout(Duration::from_secs(120))
            .unwrap_or_else(|_| panic!("openssl s_server never said {wanted:?}"));
        if line.contains(wanted) {
            break line;
        }
    };
    let accepted = wait_for("ACCEPT ");
    let port = accepted.rsplit(':').next().unwrap().to_string();
    let client = program
        .arg(&port)
        .stdout(Stdio::piped())
        .spawn()
        .expect("the program should run");
    let mut input = server.stdin.take().unwrap();
    // what the server reports itself waits in a buffer, but what it reads comes at once
    wait_for("ready");
    // the server drops what follows a command in the same read, so the line waits a moment
    let command = |input: &mut std::process::ChildStdin, command: &[u8], line: &[u8]| {
        input.write_all(command).unwrap();
        input.flush().unwrap();
        std::thread::sleep(Duration::from_millis(500));
        input.write_all(line).unwrap();
        input.flush().unwrap();
    };
    command(&mut input, b"K\n", b"first\n");
    wait_for("got first");
    command(&mut input, b"k\n", b"second\n");
    wait_for("got second");
    let output = client.wait_with_output().unwrap();
    let _ = server.kill();
    let _ = server.wait();
    assert!(output.status.success(), "{output:?}");
    String::from_utf8_lossy(&output.stdout).into_owned()
}

#[test]
fn tls_streams_follow_the_servers_key_updates() {
    if !has_openssl() {
        eprintln!("skipping: OpenSSL 3's openssl is not on PATH");
        return;
    }
    // with standard input a pipe, s_server on Windows reads it before each read of the
    // connection, so it would wait on its input instead of reading the client's lines
    if cfg!(windows) {
        eprintln!("skipping: openssl s_server waits on piped input on Windows");
        return;
    }
    let source = "use tls\n\
                  s = tls.connect(\"localhost\", int(args()[0]).unwrap()).unwrap()\n\
                  s.set_timeout(60.0)\n\
                  s.send(\"ready\\n\").unwrap()\n\
                  print(s.read_line())\n\
                  s.send(\"got first\\n\").unwrap()\n\
                  print(s.read_line())\n\
                  s.send(\"got second\\n\").unwrap()\n\
                  s.close()\n";
    let dir = project("tls_key_update", &[("main.stn", source)]);
    let build = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "main.stn", "-o", "out"])
        .current_dir(&dir)
        .output()
        .expect("stone should run");
    assert!(build.status.success(), "{build:?}");
    let roots = certificates().join("ca.pem");
    let mut interpreted = Command::new(env!("CARGO_BIN_EXE_stone"));
    interpreted.args(["run", "main.stn", "--"]);
    let mut built = Command::new(dir.join("out"));
    for command in [&mut interpreted, &mut built] {
        command
            .current_dir(&dir)
            .env("SSL_CERT_FILE", &roots)
            .env_remove("SSL_CERT_DIR")
            .env("STONE_LEAK_CHECK", "1");
        assert_eq!(
            through_key_updates(command),
            "ok(some('first'))\nok(some('second'))\n"
        );
    }
}

/// Fetches a file over HTTPS, by the server's name and then by its address, printing what comes
/// back.
const FETCH: &str = r#"use http
port = args()[0]
match http.get("https://localhost:{port}/ca.pem"):
    case ok(r):
        print(r.status, r.reason, r.header("content-type"), r.text().unwrap().startswith("-----BEGIN"))
    case err(e):
        print(e)
print(http.get("https://127.0.0.1:{port}/ca.pem").is_ok())
"#;

#[test]
fn https_requests_work_alike_under_both_backends_against_openssl() {
    if !has_openssl() {
        eprintln!("skipping: OpenSSL 3's openssl is not on PATH");
        return;
    }
    let dir = project("https_openssl", &[("main.stn", FETCH)]);
    let build = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "main.stn", "-o", "out"])
        .current_dir(&dir)
        .output()
        .expect("stone should run");
    assert!(build.status.success(), "{build:?}");
    let roots = certificates().join("ca.pem");
    let outputs = [true, false].map(|interpreted| {
        // a server of its own per backend, as each takes one connection for each request
        let server = Server::web(&["-cert", "ec.pem", "-key", "ec.key"]);
        let mut command = if interpreted {
            let mut command = Command::new(env!("CARGO_BIN_EXE_stone"));
            command.args(["run", "main.stn", "--"]);
            command
        } else {
            Command::new(dir.join("out"))
        };
        command
            .arg(server.port.to_string())
            .current_dir(&dir)
            .env("SSL_CERT_FILE", &roots)
            .env_remove("SSL_CERT_DIR")
            .env("STONE_LEAK_CHECK", "1")
            .output()
            .expect("the program should run")
    });
    assert_same_output(&outputs);
    assert_eq!(
        String::from_utf8_lossy(&outputs[0].stdout),
        "200 ok some('text/plain') true\ntrue\n"
    );
}

/// Fetches a page of a real site with the system's roots. Run it by hand with
/// `cargo test https_requests_reach_real_sites -- --ignored`.
#[test]
#[ignore = "needs the internet"]
fn https_requests_reach_real_sites() {
    let source = "use http\n\
                  r = http.get(\"https://example.com/\").unwrap()\n\
                  print(r.status, \"Example Domain\" in r.text().unwrap())\n";
    let (_, outputs) = run_and_build_env("https_live", source, |_| {}, &[]);
    assert_same_output(&outputs);
    assert_eq!(String::from_utf8_lossy(&outputs[0].stdout), "200 true\n");
}
