//! The build cache: what builds did, kept on disk and shared by every program a user builds, so
//! a build does again only what is new to it. It keeps optimized functions, each file's parse
//! ([`crate::project::parse_cached`]), each library's checked form ([`crate::checker::facts`]),
//! and chunks of machine code (`asm::cache`).
//!
//! The optimizer looks each function up by a key made from its lowered IR and what it learns from
//! its callees (see [`crate::codegen::ir::opt`]), so a function whose code did not change is
//! reused wherever it sits in its file and whichever program uses it, while one whose code or
//! callees' promises changed is optimized again.
//!
//! The store is a directory (`STONE_CACHE_DIR`, else `cache` in stone's home,
//! [`crate::package::store::stone_home`]) holding `v1/<identity>/` for each build of stone that
//! used it ([`identity`]), each holding segment files ([`segment`]), never changed once written:
//!
//! - A build reads every segment's index of its identity's directory, the newest segment winning
//!   a key two hold, and reads an entry's bytes only when it needs them, keeping each segment it reads open
//!   until the build ends.
//! - At its end, a build that did anything new writes one new segment of what it did,
//!   through a `.partial` file renamed into place, so builds that run at once never write the
//!   same file. An entry it found in a segment last written more than [`PROMOTE_AGE`] ago is
//!   copied into the new segment too, so entries in use move to new segments and old segments
//!   hold only what nothing uses any more.
//! - Then, if the store is over its cap ([`DEFAULT_CAP`], or `STONE_CACHE_SIZE`) or the
//!   directory holds more than [`MAX_SEGMENTS`] segments, the build that takes the store's lock
//!   deletes the segments written longest ago until the store fits, from any identity, and merges
//!   the directory's segments into one.
//!
//! Nothing about the cache can fail a build: a segment that cannot be read or written is no
//! segment. `STONE_CACHE=off` (or `0`) builds without it.

pub mod segment;

use crate::codegen::sha256::sha256;
use crate::package::store::hex;
use segment::{Key, Place};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

/// The environment variable that turns the cache off when set to `off` or `0`.
pub const VARIABLE: &str = "STONE_CACHE";

/// The environment variable naming the store's directory.
pub const DIR_VARIABLE: &str = "STONE_CACHE_DIR";

/// The environment variable that sets the store's cap, such as `16M`.
pub const SIZE_VARIABLE: &str = "STONE_CACHE_SIZE";

/// The environment variable that has every function the cache serves optimized again and
/// compared with what it served, to test the cache.
pub const VERIFY_VARIABLE: &str = "STONE_CACHE_VERIFY";

/// How many bytes the store may hold before builds delete its oldest segments.
pub const DEFAULT_CAP: u64 = 64 << 20;

/// How many segments one identity's directory may hold before a build merges them.
pub const MAX_SEGMENTS: usize = 32;

/// How long after a segment was written an entry found in it is copied into a new one.
pub const PROMOTE_AGE: Duration = Duration::from_secs(24 * 60 * 60);

/// How long a build may hold the store's lock before others take it as left behind.
pub const STALE_LOCK: Duration = Duration::from_secs(10 * 60);

/// The directory of the store's layout, under its root.
const LAYOUT: &str = "v1";

/// The name of the lock a build holds while it deletes and merges segments.
const LOCK: &str = "maintain.lock";

/// A segment a store read the index of.
#[derive(Debug)]
struct Segment {
    path: PathBuf,
    modified: SystemTime,
}

/// The optimizer cache's store for one build: the entries of one identity's segments, and the
/// entries the build adds.
#[derive(Debug)]
pub struct Store {
    root: PathBuf,
    dir: PathBuf,
    segments: Vec<Segment>,
    /// Each segment's file, opened the first time an entry is read from it and kept open for
    /// the build, since opening a file costs more than reading an entry.
    files: Vec<Option<std::fs::File>>,
    entries: HashMap<Key, (usize, Place)>,
    fresh: BTreeMap<Key, Vec<u8>>,
    cap: u64,
    now: SystemTime,
}

impl Store {
    /// Opens the store at `root` for the build of stone `identity` names, reading the index of
    /// each of its segments, with a cap of `cap` bytes.
    pub fn open(root: &Path, identity: &str, cap: u64) -> Store {
        let dir = root.join(LAYOUT).join(identity);
        let mut segments: Vec<Segment> = segment_files(&dir)
            .into_iter()
            .map(|(path, _, modified)| Segment { path, modified })
            .collect();
        // oldest first, so the newest segment's entry wins a key two hold
        segments.sort_by(|a, b| (a.modified, &a.path).cmp(&(b.modified, &b.path)));
        let mut entries = HashMap::new();
        let mut read = Vec::new();
        for segment in segments {
            let Ok(mut file) = std::fs::File::open(&segment.path) else {
                continue;
            };
            let Some(size) = file.metadata().ok().map(|m| m.len()) else {
                continue;
            };
            let Some(index) = segment::read_index(&mut file, size) else {
                continue;
            };
            for (key, place) in index {
                entries.insert(key, (read.len(), place));
            }
            read.push(segment);
        }
        Store {
            root: root.to_path_buf(),
            dir,
            files: read.iter().map(|_| None).collect(),
            segments: read,
            entries,
            fresh: BTreeMap::new(),
            cap,
            now: SystemTime::now(),
        }
    }

    /// Returns the bytes of the entry `key` names, or `None` if the store has none.
    pub fn get(&mut self, key: &Key) -> Option<Vec<u8>> {
        if let Some(bytes) = self.fresh.get(key) {
            return Some(bytes.clone());
        }
        let &(i, place) = self.entries.get(key)?;
        let segment = &self.segments[i];
        let file = match &mut self.files[i] {
            Some(file) => file,
            slot => slot.insert(std::fs::File::open(&segment.path).ok()?),
        };
        let bytes = segment::read_entry_from(file, place)?;
        let age = self
            .now
            .duration_since(segment.modified)
            .unwrap_or_default();
        if age > PROMOTE_AGE {
            self.fresh.insert(*key, bytes.clone());
        }
        Some(bytes)
    }

    /// Adds an entry, which [`Store::finish`] writes.
    pub fn put(&mut self, key: Key, bytes: Vec<u8>) {
        self.fresh.insert(key, bytes);
    }

    /// Writes the entries this build added as a new segment, then deletes and merges segments if
    /// the store is over its cap or holds too many.
    pub fn finish(mut self) -> std::io::Result<()> {
        // close every segment first, so deleting and merging below can remove any of them
        self.files.clear();
        if self.fresh.is_empty() {
            return Ok(());
        }
        let entries: Vec<(Key, Vec<u8>)> = self.fresh.into_iter().collect();
        write_segment(&self.dir, &entries, None)?;
        let total: u64 = all_segments(&self.root)
            .iter()
            .map(|(_, size, _)| size)
            .sum();
        if total > self.cap || segment_files(&self.dir).len() > MAX_SEGMENTS {
            maintain(&self.root, &self.dir, self.cap)?;
        }
        Ok(())
    }
}

/// Returns each segment file of `dir` with its size and when it was last written.
fn segment_files(dir: &Path) -> Vec<(PathBuf, u64, SystemTime)> {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return Vec::new();
    };
    entries
        .flatten()
        .filter(|entry| entry.path().extension().is_some_and(|e| e == "seg"))
        .filter_map(|entry| {
            let metadata = entry.metadata().ok()?;
            Some((entry.path(), metadata.len(), metadata.modified().ok()?))
        })
        .collect()
}

/// Returns each segment file of every identity's directory of the store at `root`.
fn all_segments(root: &Path) -> Vec<(PathBuf, u64, SystemTime)> {
    let Ok(dirs) = std::fs::read_dir(root.join(LAYOUT)) else {
        return Vec::new();
    };
    dirs.flatten()
        .flat_map(|dir| segment_files(&dir.path()))
        .collect()
}

/// Writes a segment of `entries` (sorted by key, each key once) into `dir`, named by its
/// contents, written as of `modified` if given, and returns its path.
fn write_segment(
    dir: &Path,
    entries: &[(Key, Vec<u8>)],
    modified: Option<SystemTime>,
) -> std::io::Result<PathBuf> {
    let bytes = segment::write(entries)
        .ok_or_else(|| std::io::Error::other("a segment cannot hold 4 GiB"))?;
    std::fs::create_dir_all(dir)?;
    let name = format!("{}.seg", hex(&sha256(&bytes)[..8]));
    let path = dir.join(&name);
    let partial = dir.join(format!(".{name}.{}.partial", std::process::id()));
    std::fs::write(&partial, &bytes)?;
    if let Some(modified) = modified {
        let file = std::fs::File::options().write(true).open(&partial)?;
        file.set_modified(modified)?;
    }
    std::fs::rename(&partial, &path).inspect_err(|_| {
        let _ = std::fs::remove_file(&partial);
    })?;
    Ok(path)
}

/// Takes the lock of the store at `root`, returning whether this build holds it now, taking
/// over one held longer than [`STALE_LOCK`].
fn take_lock(root: &Path) -> bool {
    let lock = root.join(LOCK);
    let create = || {
        std::fs::File::options()
            .write(true)
            .create_new(true)
            .open(&lock)
            .is_ok()
    };
    if create() {
        return true;
    }
    let stale = std::fs::metadata(&lock)
        .and_then(|m| m.modified())
        .ok()
        .and_then(|modified| SystemTime::now().duration_since(modified).ok())
        .is_some_and(|age| age > STALE_LOCK);
    stale && std::fs::remove_file(&lock).is_ok() && create()
}

/// Brings the store at `root` under `cap` bytes, deleting the segments of any identity written
/// longest ago, then merges the segments of `dir` into one if it holds more than
/// [`MAX_SEGMENTS`], all while holding the store's lock. Another build holding it skips this.
pub fn maintain(root: &Path, dir: &Path, cap: u64) -> std::io::Result<()> {
    std::fs::create_dir_all(root)?;
    if !take_lock(root) {
        return Ok(());
    }
    let result = evict(root, cap).and_then(|()| merge(dir));
    let _ = std::fs::remove_file(root.join(LOCK));
    result
}

/// Deletes the segments written longest ago until the store at `root` holds at most `cap`
/// bytes, then partial files left behind and directories left empty.
fn evict(root: &Path, cap: u64) -> std::io::Result<()> {
    let mut segments = all_segments(root);
    segments.sort_by(|a, b| (a.2, &a.0).cmp(&(b.2, &b.0)));
    let mut total: u64 = segments.iter().map(|(_, size, _)| size).sum();
    for (path, size, _) in &segments {
        if total <= cap {
            break;
        }
        // a segment another build already deleted is gone either way
        let _ = std::fs::remove_file(path);
        total -= size;
    }
    let now = SystemTime::now();
    for dir in std::fs::read_dir(root.join(LAYOUT))?.flatten() {
        if let Ok(files) = std::fs::read_dir(dir.path()) {
            for file in files.flatten() {
                let old = file
                    .metadata()
                    .and_then(|m| m.modified())
                    .ok()
                    .and_then(|modified| now.duration_since(modified).ok())
                    .is_some_and(|age| age > STALE_LOCK);
                if old && file.path().extension().is_some_and(|e| e == "partial") {
                    let _ = std::fs::remove_file(file.path());
                }
            }
        }
        // only an empty directory goes
        let _ = std::fs::remove_dir(dir.path());
    }
    Ok(())
}

/// Merges the segments of `dir` into one if it holds more than [`MAX_SEGMENTS`], the newest
/// segment's entry winning a key two hold, written as of the newest of them.
fn merge(dir: &Path) -> std::io::Result<()> {
    let mut segments = segment_files(dir);
    if segments.len() <= MAX_SEGMENTS {
        return Ok(());
    }
    segments.sort_by(|a, b| (a.2, &a.0).cmp(&(b.2, &b.0)));
    let mut entries = BTreeMap::new();
    for (path, _, _) in &segments {
        // a damaged segment is dropped with the rest
        for (key, bytes) in segment::read_all(path).unwrap_or_default() {
            entries.insert(key, bytes);
        }
    }
    let newest = segments.last().map(|(_, _, modified)| *modified);
    let entries: Vec<(Key, Vec<u8>)> = entries.into_iter().collect();
    let merged = write_segment(dir, &entries, newest)?;
    for (path, _, _) in &segments {
        if *path != merged {
            let _ = std::fs::remove_file(path);
        }
    }
    Ok(())
}

/// Returns the name of this build of stone among the store's directories: the first 8 bytes,
/// in hexadecimal, of a hash of the segment format, stone's version, and the size and time of
/// the executable running, so a new build of stone never reads what another wrote.
pub fn identity() -> String {
    let mut text = format!("{}\n{}\n", segment::VERSION, env!("CARGO_PKG_VERSION"));
    if let Ok(metadata) = std::env::current_exe().and_then(std::fs::metadata) {
        let modified = metadata
            .modified()
            .ok()
            .and_then(|time| time.duration_since(SystemTime::UNIX_EPOCH).ok())
            .map_or(0, |since| since.as_nanos());
        text.push_str(&format!("{}\n{modified}\n", metadata.len()));
    }
    hex(&sha256(text.as_bytes())[..8])
}

/// Returns the key of an entry of `kind`, such as `parse`, made from `parts`: the first 16 bytes of
/// a SHA-256 of the kind and each part with its length, so entries of different kinds, or whose
/// parts split differently, never share a key.
///
/// For example, `key("parse", &[b"x = 1\n"])` and `key("check", &[b"x = 1\n"])` differ.
pub fn key(kind: &str, parts: &[&[u8]]) -> Key {
    let mut bytes = Vec::with_capacity(16 + parts.iter().map(|p| p.len() + 8).sum::<usize>());
    bytes.extend_from_slice(kind.as_bytes());
    bytes.push(0);
    for part in parts {
        bytes.extend_from_slice(&(part.len() as u64).to_le_bytes());
        bytes.extend_from_slice(part);
    }
    let mut key = [0; 16];
    key.copy_from_slice(&sha256(&bytes)[..16]);
    key
}

/// Returns the number of bytes `text` names, a number with an optional `K`, `M`, or `G` (powers
/// of 1024, either case), or `None` if it names none.
///
/// For example, `parse_size("16M")` is `Some(16777216)` and `parse_size("4096")` is
/// `Some(4096)`.
pub fn parse_size(text: &str) -> Option<u64> {
    let text = text.trim();
    let (digits, shift) = match text.chars().last()?.to_ascii_uppercase() {
        'K' => (&text[..text.len() - 1], 10),
        'M' => (&text[..text.len() - 1], 20),
        'G' => (&text[..text.len() - 1], 30),
        _ => (text, 0),
    };
    let n: u64 = digits.trim().parse().ok()?;
    n.checked_mul(1 << shift)
}

/// Returns the directory of the store the environment names, or `None` if neither
/// `STONE_CACHE_DIR` nor stone's home is known.
pub fn root() -> Option<PathBuf> {
    match std::env::var_os(DIR_VARIABLE) {
        Some(dir) if !dir.is_empty() => Some(PathBuf::from(dir)),
        _ => Some(crate::package::store::stone_home()?.join("cache")),
    }
}

/// Deletes everything the store at `root` holds, and `root` itself if nothing else is in it.
pub fn clean(root: &Path) -> std::io::Result<()> {
    match std::fs::remove_dir_all(root.join(LAYOUT)) {
        Err(error) if error.kind() != std::io::ErrorKind::NotFound => return Err(error),
        _ => {}
    }
    let _ = std::fs::remove_file(root.join(LOCK));
    let _ = std::fs::remove_dir(root);
    Ok(())
}

/// The cache a build uses: its store, and whether to check what the cache serves by doing the
/// work again.
///
/// A cache is a handle: its clones share one store, so linking, checking, optimizing, and
/// assembling a program all use the same one, and [`Cache::finish`] on the last handle writes
/// what they added.
#[derive(Debug, Clone)]
pub struct Cache {
    store: std::sync::Arc<std::sync::Mutex<Store>>,
    /// Whether every function the cache serves is optimized again and compared with it, as
    /// `STONE_CACHE_VERIFY` asks.
    pub verify: bool,
}

impl Cache {
    /// Returns a cache over the store at `root`, capped at `cap` bytes, for this build of stone.
    pub fn open(root: &Path, cap: u64, verify: bool) -> Cache {
        Cache {
            store: std::sync::Arc::new(std::sync::Mutex::new(Store::open(root, &identity(), cap))),
            verify,
        }
    }

    /// Returns the cache the environment asks for, or `None` if `STONE_CACHE` turns it off or
    /// no directory is known for it.
    pub fn from_env() -> Option<Cache> {
        let off = std::env::var(VARIABLE).is_ok_and(|v| {
            let v = v.trim().to_ascii_lowercase();
            v == "off" || v == "0" || v == "false" || v == "no"
        });
        if off {
            return None;
        }
        let cap = std::env::var(SIZE_VARIABLE)
            .ok()
            .and_then(|text| parse_size(&text))
            .unwrap_or(DEFAULT_CAP);
        let verify = std::env::var_os(VERIFY_VARIABLE).is_some_and(|v| v != "0");
        Some(Cache::open(&root()?, cap, verify))
    }

    /// Returns the bytes kept under `key`, if any.
    pub fn get(&self, key: &Key) -> Option<Vec<u8>> {
        self.store().get(key)
    }

    /// Keeps `bytes` under `key`.
    pub fn put(&self, key: Key, bytes: Vec<u8>) {
        self.store().put(key, bytes);
    }

    fn store(&self) -> std::sync::MutexGuard<'_, Store> {
        self.store
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Writes what the build added if this is the last handle to its store, ignoring any failure,
    /// since a cache that cannot be written only makes the next build slower. Any other handle
    /// only goes away.
    pub fn finish(self) {
        if let Ok(store) = std::sync::Arc::try_unwrap(self.store) {
            let store = store
                .into_inner()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            let _ = crate::timing::time("cache write", || store.finish());
        }
    }
}

#[cfg(test)]
mod tests;
