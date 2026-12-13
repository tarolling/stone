//! Segment files, which hold the optimizer cache's entries.
//!
//! A segment is never changed once written. It holds a header, an index sorted by key, and the
//! entries' bytes:
//!
//! ```text
//! "STONEOPT"  format version (u32)  entry count (u32)
//! count x { key (16 bytes)  offset (u32)  length (u32)  check (8 bytes) }
//! entry bytes ...
//! ```
//!
//! Numbers are little-endian, an offset counts from the start of the file, and a check is the
//! first 8 bytes of the SHA-256 of the entry's bytes, so an entry damaged on disk reads as no
//! entry rather than as other code. Reading a segment's index ([`read_index`]) reads its header
//! and index alone, which take [`ENTRY_SIZE`] bytes per entry.

use crate::codegen::sha256::sha256;
use std::io::{Read, Seek, SeekFrom};
use std::path::Path;

/// The first bytes of every segment.
pub const MAGIC: &[u8; 8] = b"STONEOPT";

/// The version of the segment layout and of everything in its entries: the IR codec's encoding
/// and how keys are made. Changing either changes it, so old segments are never read.
pub const VERSION: u32 = 2;

/// The bytes of the header.
pub const HEADER_SIZE: usize = 16;

/// The bytes of each entry of the index.
pub const ENTRY_SIZE: usize = 32;

/// A cache key: the first 16 bytes of a SHA-256.
pub type Key = [u8; 16];

/// Where an entry is in its segment, and the check its bytes must pass.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Place {
    pub offset: u32,
    pub length: u32,
    pub check: [u8; 8],
}

/// Returns the check of an entry's bytes.
pub fn check(bytes: &[u8]) -> [u8; 8] {
    let hash = sha256(bytes);
    let mut check = [0; 8];
    check.copy_from_slice(&hash[..8]);
    check
}

/// Returns the bytes of a segment holding `entries`, which must be sorted by key with no key
/// twice, or `None` if it would pass 4 GiB.
///
/// For example, a segment of one 3-byte entry is 16 + 32 + 3 = 51 bytes.
pub fn write(entries: &[(Key, Vec<u8>)]) -> Option<Vec<u8>> {
    let count = u32::try_from(entries.len()).ok()?;
    let mut offset = u32::try_from(HEADER_SIZE + ENTRY_SIZE * entries.len()).ok()?;
    let mut out = Vec::new();
    out.extend_from_slice(MAGIC);
    out.extend_from_slice(&VERSION.to_le_bytes());
    out.extend_from_slice(&count.to_le_bytes());
    for (key, bytes) in entries {
        let length = u32::try_from(bytes.len()).ok()?;
        out.extend_from_slice(key);
        out.extend_from_slice(&offset.to_le_bytes());
        out.extend_from_slice(&length.to_le_bytes());
        out.extend_from_slice(&check(bytes));
        offset = offset.checked_add(length)?;
    }
    for (_, bytes) in entries {
        out.extend_from_slice(bytes);
    }
    Some(out)
}

/// Returns the index of the segment `file`, whose size is `size`, or `None` if it is not a
/// segment of this [`VERSION`] or its index points outside it.
pub fn read_index(file: &mut impl Read, size: u64) -> Option<Vec<(Key, Place)>> {
    let mut header = [0; HEADER_SIZE];
    file.read_exact(&mut header).ok()?;
    if &header[..8] != MAGIC || header[8..12] != VERSION.to_le_bytes() {
        return None;
    }
    let count = u32::from_le_bytes(header[12..16].try_into().ok()?) as usize;
    let index_size = count.checked_mul(ENTRY_SIZE)?;
    // a damaged count cannot ask for more than the file holds
    if (HEADER_SIZE + index_size) as u64 > size {
        return None;
    }
    let mut index = vec![0; index_size];
    file.read_exact(&mut index).ok()?;
    let mut entries = Vec::with_capacity(count);
    for entry in index.as_chunks::<ENTRY_SIZE>().0 {
        let key: Key = entry[..16].try_into().ok()?;
        let place = Place {
            offset: u32::from_le_bytes(entry[16..20].try_into().ok()?),
            length: u32::from_le_bytes(entry[20..24].try_into().ok()?),
            check: entry[24..32].try_into().ok()?,
        };
        if u64::from(place.offset) + u64::from(place.length) > size {
            return None;
        }
        entries.push((key, place));
    }
    Some(entries)
}

/// Returns the bytes of the entry at `place` of the segment at `path`, or `None` if the
/// segment is gone or the bytes fail their check.
pub fn read_entry(path: &Path, place: Place) -> Option<Vec<u8>> {
    let mut file = std::fs::File::open(path).ok()?;
    read_entry_from(&mut file, place)
}

/// Returns the bytes of the entry at `place` of the open segment `file`, or `None` if they cannot
/// be read or fail their check.
pub fn read_entry_from(file: &mut (impl Read + Seek), place: Place) -> Option<Vec<u8>> {
    file.seek(SeekFrom::Start(u64::from(place.offset))).ok()?;
    let mut bytes = vec![0; place.length as usize];
    file.read_exact(&mut bytes).ok()?;
    (check(&bytes) == place.check).then_some(bytes)
}

/// Returns every entry of the segment at `path`, or `None` if it cannot be read whole.
pub fn read_all(path: &Path) -> Option<Vec<(Key, Vec<u8>)>> {
    let bytes = std::fs::read(path).ok()?;
    let index = read_index(&mut bytes.as_slice(), bytes.len() as u64)?;
    index
        .into_iter()
        .map(|(key, place)| {
            let start = place.offset as usize;
            let entry = bytes.get(start..start + place.length as usize)?;
            (check(entry) == place.check).then(|| (key, entry.to_vec()))
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key(n: u8) -> Key {
        [n; 16]
    }

    #[test]
    fn a_segment_reads_back_what_was_written() {
        let entries = vec![(key(1), b"abc".to_vec()), (key(2), Vec::new())];
        let bytes = write(&entries).unwrap();
        assert_eq!(bytes.len(), HEADER_SIZE + 2 * ENTRY_SIZE + 3);
        let index = read_index(&mut bytes.as_slice(), bytes.len() as u64).unwrap();
        assert_eq!(index.len(), 2);
        assert_eq!(index[0].0, key(1));
        assert_eq!(index[0].1.length, 3);
        assert_eq!(index[1].1.length, 0);
    }

    #[test]
    fn a_damaged_segment_reads_as_none() {
        let bytes = write(&[(key(1), b"abc".to_vec())]).unwrap();
        // cut short anywhere, or with a count larger than the file
        for end in 0..bytes.len() - 3 {
            assert_eq!(read_index(&mut &bytes[..end], end as u64), None, "{end}");
        }
        let mut wrong = bytes.clone();
        wrong[12] = 0xff;
        assert_eq!(read_index(&mut wrong.as_slice(), wrong.len() as u64), None);
        let mut old = bytes.clone();
        old[8] = 0;
        assert_eq!(read_index(&mut old.as_slice(), old.len() as u64), None);
        // an entry past the end
        let short = &bytes[..bytes.len() - 1];
        assert_eq!(read_index(&mut &short[..], short.len() as u64), None);
    }

    #[test]
    fn an_entry_that_fails_its_check_reads_as_none() {
        let dir = std::env::temp_dir().join(format!("stone-segment-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("one.seg");
        let mut bytes = write(&[(key(1), b"abc".to_vec())]).unwrap();
        std::fs::write(&path, &bytes).unwrap();
        let index = read_index(&mut bytes.as_slice(), bytes.len() as u64).unwrap();
        let place = index[0].1;
        assert_eq!(read_entry(&path, place), Some(b"abc".to_vec()));
        assert!(read_all(&path).is_some());
        let last = bytes.len() - 1;
        bytes[last] = b'x';
        std::fs::write(&path, &bytes).unwrap();
        assert_eq!(read_entry(&path, place), None);
        assert_eq!(read_all(&path), None);
        std::fs::remove_dir_all(&dir).unwrap();
        assert_eq!(read_entry(&path, place), None);
    }
}
