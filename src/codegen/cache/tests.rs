use super::*;

/// Makes an empty directory named `name` under the system's temporary directory, unique to this
/// process.
fn scratch(name: &str) -> PathBuf {
    let dir = std::env::temp_dir()
        .join(format!("stone-cache-{}", std::process::id()))
        .join(name);
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

fn key(n: u8) -> Key {
    [n; 16]
}

/// Marks the segment files of `dir` as written `age` ago.
fn age_segments(dir: &Path, age: Duration) {
    for (path, _, _) in segment_files(dir) {
        let file = std::fs::File::options().write(true).open(&path).unwrap();
        file.set_modified(SystemTime::now() - age).unwrap();
    }
}

/// Moves the segment files of `dir` back by `by` from when each was last written, so segments
/// aged in turn keep the order they were written in.
///
/// For example, pushing back a segment written a minute ago by a minute makes it two minutes old.
fn push_back(dir: &Path, by: Duration) {
    for (path, _, modified) in segment_files(dir) {
        let file = std::fs::File::options().write(true).open(&path).unwrap();
        file.set_modified(modified - by).unwrap();
    }
}

fn identity_dir(root: &Path, identity: &str) -> PathBuf {
    root.join(LAYOUT).join(identity)
}

#[test]
fn a_store_finds_what_an_earlier_build_put() {
    let root = scratch("found");
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(1)), None);
    store.put(key(1), b"one".to_vec());
    assert_eq!(store.get(&key(1)), Some(b"one".to_vec()));
    store.finish().unwrap();
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(1)), Some(b"one".to_vec()));
    // another build of stone sees none of it
    let mut other = Store::open(&root, "b", DEFAULT_CAP);
    assert_eq!(other.get(&key(1)), None);
}

#[test]
fn a_build_that_adds_nothing_writes_nothing() {
    let root = scratch("nothing");
    Store::open(&root, "a", DEFAULT_CAP).finish().unwrap();
    assert!(all_segments(&root).is_empty());
}

#[test]
fn the_newest_segment_wins_a_key_two_hold() {
    let root = scratch("newest");
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    store.put(key(1), b"old".to_vec());
    store.finish().unwrap();
    age_segments(&identity_dir(&root, "a"), Duration::from_secs(60));
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    store.put(key(1), b"new".to_vec());
    store.finish().unwrap();
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(1)), Some(b"new".to_vec()));
}

#[test]
fn a_damaged_or_vanished_segment_is_no_segment() {
    let root = scratch("damaged");
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    store.put(key(1), b"one".to_vec());
    store.put(key(2), b"two".to_vec());
    store.finish().unwrap();
    let dir = identity_dir(&root, "a");
    std::fs::write(dir.join("junk.seg"), b"not a segment").unwrap();
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(1)), Some(b"one".to_vec()));
    let mut unread = Store::open(&root, "a", DEFAULT_CAP);
    // another build deletes it between reading the index and reading an entry
    for (path, _, _) in segment_files(&dir) {
        std::fs::remove_file(path).unwrap();
    }
    // a segment already open still reads, its bytes being what they were
    assert_eq!(store.get(&key(2)), Some(b"two".to_vec()));
    assert_eq!(unread.get(&key(2)), None);
}

#[test]
fn an_entry_found_in_an_old_segment_moves_to_a_new_one() {
    let root = scratch("promoted");
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    store.put(key(1), b"used".to_vec());
    store.put(key(2), b"unused".to_vec());
    store.finish().unwrap();
    let dir = identity_dir(&root, "a");
    age_segments(&dir, PROMOTE_AGE + Duration::from_secs(60));
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(1)), Some(b"used".to_vec()));
    store.finish().unwrap();
    let mut segments = segment_files(&dir);
    assert_eq!(segments.len(), 2);
    segments.sort_by_key(|(_, _, modified)| *modified);
    let newest = segment::read_all(&segments[1].0).unwrap();
    assert_eq!(newest, [(key(1), b"used".to_vec())]);
    // a fresh segment's entries stay where they are
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert!(store.get(&key(1)).is_some());
    store.finish().unwrap();
    assert_eq!(segment_files(&dir).len(), 2);
}

#[test]
fn a_store_over_its_cap_deletes_the_oldest_segments_of_any_build() {
    let root = scratch("capped");
    let big = vec![7; 1000];
    for (identity, n) in [("old", 1), ("a", 2), ("a", 3)] {
        let mut store = Store::open(&root, identity, u64::MAX);
        store.put(key(n), big.clone());
        store.finish().unwrap();
        // each written a minute apart, the oldest first
        for dir in [identity_dir(&root, "old"), identity_dir(&root, "a")] {
            push_back(&dir, Duration::from_secs(60));
        }
    }
    let size = segment_files(&identity_dir(&root, "a"))[0].1;
    let mut store = Store::open(&root, "a", 2 * size + size / 2);
    store.put(key(4), big.clone());
    store.finish().unwrap();
    // the other build's segment went first, and its directory with it
    assert!(!identity_dir(&root, "old").exists());
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    assert_eq!(store.get(&key(2)), None);
    assert!(store.get(&key(3)).is_some());
    assert!(store.get(&key(4)).is_some());
    let total: u64 = all_segments(&root).iter().map(|(_, size, _)| size).sum();
    assert!(total <= 2 * size + size / 2);
}

#[test]
fn too_many_segments_merge_into_one() {
    let root = scratch("merged");
    for n in 0..=MAX_SEGMENTS as u8 {
        let mut store = Store::open(&root, "a", DEFAULT_CAP);
        store.put(key(n), vec![n]);
        // the same key in every segment, the newest one's to keep
        store.put(key(200), vec![n]);
        store.finish().unwrap();
        age_segments(&identity_dir(&root, "a"), Duration::from_secs(1));
    }
    let segments = segment_files(&identity_dir(&root, "a"));
    assert_eq!(segments.len(), 1);
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    for n in 0..=MAX_SEGMENTS as u8 {
        assert_eq!(store.get(&key(n)), Some(vec![n]));
    }
    assert_eq!(store.get(&key(200)), Some(vec![MAX_SEGMENTS as u8]));
}

#[test]
fn a_held_lock_skips_maintenance_unless_it_is_stale() {
    let root = scratch("locked");
    let dir = identity_dir(&root, "a");
    for n in 0..3 {
        let mut store = Store::open(&root, "a", u64::MAX);
        store.put(key(n), vec![n; 100]);
        store.finish().unwrap();
    }
    std::fs::write(root.join(LOCK), b"").unwrap();
    maintain(&root, &dir, 0).unwrap();
    assert_eq!(segment_files(&dir).len(), 3);
    let lock = std::fs::File::options()
        .write(true)
        .open(root.join(LOCK))
        .unwrap();
    lock.set_modified(SystemTime::now() - STALE_LOCK - Duration::from_secs(1))
        .unwrap();
    maintain(&root, &dir, 0).unwrap();
    assert!(all_segments(&root).is_empty());
    assert!(!root.join(LOCK).exists());
}

#[test]
fn cleaning_empties_the_store() {
    let root = scratch("cleaned");
    let mut store = Store::open(&root, "a", DEFAULT_CAP);
    store.put(key(1), b"one".to_vec());
    store.finish().unwrap();
    clean(&root).unwrap();
    assert!(!root.exists());
    // cleaning nothing is fine
    clean(&root).unwrap();
}

#[test]
fn sizes_read_as_bytes() {
    assert_eq!(parse_size("4096"), Some(4096));
    assert_eq!(parse_size("16M"), Some(16 << 20));
    assert_eq!(parse_size("2k"), Some(2048));
    assert_eq!(parse_size(" 1G "), Some(1 << 30));
    assert_eq!(parse_size("M"), None);
    assert_eq!(parse_size("lots"), None);
    assert_eq!(parse_size(""), None);
}

#[test]
fn an_identity_is_sixteen_hex_digits_and_the_same_each_time() {
    let identity = identity();
    assert_eq!(identity.len(), 16);
    assert!(identity.chars().all(|c| c.is_ascii_hexdigit()));
    assert_eq!(identity, super::identity());
}
