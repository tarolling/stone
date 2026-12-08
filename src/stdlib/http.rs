//! The builtin `http` module: an HTTP/1.1 client, which also speaks `https` through `tls`, and a
//! server that answers one request at a time.
//!
//! Like `net` and `tls`, it is written in stone, in `http.stn`, so both backends speak it alike on
//! every target.

/// The name a program imports the module by, as in `use http`.
pub const MODULE: &str = "http";

/// The module's stone source, which `use http` links with the program.
pub const SOURCE: &str = include_str!("http.stn");
