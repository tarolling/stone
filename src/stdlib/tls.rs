//! The builtin `tls` module: TLS 1.3 connections, which check the server's certificate against
//! the system's trusted roots.
//!
//! Like `net`, it is written in stone, in `tls.stn`, over `net`'s sockets and stone's internal
//! cryptography modules (see `stdlib::crypto`), so both backends speak it alike on every target.

/// The name a program imports the module by, as in `use tls`.
pub const MODULE: &str = "tls";

/// The module's stone source, which `use tls` links with the program.
pub const SOURCE: &str = include_str!("tls.stn");
