//! Bounded streaming payload handling. Imported executables and scripts never run.
use anyhow::{Context, Result, bail, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::{self, File, OpenOptions},
    io::{Read, Write},
    os::unix::fs::{MetadataExt, PermissionsExt, symlink},
    path::{Component, Path, PathBuf},
};

const MAX_NAME: u64 = 16 * 1024;
const MAX_FILE: u64 = 8 * 1024 * 1024 * 1024;
const MAX_TOTAL: u64 = 64 * 1024 * 1024 * 1024;
const MAX_ENTRIES: usize = 200_000;

#[derive(Clone, Debug)]
pub(super) struct Payload {
    pub owner: (u32, u32),
    pub mtimes: BTreeMap<PathBuf, u64>,
    pub modes: BTreeMap<PathBuf, u32>,
}

/// Normalize only harmless './' prefixes; reject ambiguous paths outright.
pub(super) fn relative(name: &str) -> Result<PathBuf> {
    ensure!(
        !name.is_empty() && !name.contains('\\') && !name.chars().any(char::is_control),
        "invalid archive path"
    );
    let mut path = PathBuf::new();
    for part in Path::new(name).components() {
        match part {
            Component::CurDir => (),
            Component::Normal(name) => path.push(name),
            _ => bail!("archive path must stay relative: {name}"),
        }
    }
    Ok(path)
}

fn number(bytes: &[u8], radix: u32) -> Result<u64> {
    u64::from_str_radix(std::str::from_utf8(bytes)?, radix).context("invalid cpio number")
}

struct Header {
    ino: u64,
    device: (u64, u64),
    mode: u32,
    uid: u32,
    gid: u32,
    nlink: u64,
    mtime: u64,
    size: u64,
    namesize: u64,
    newc: bool,
}

struct Hardlink {
    path: PathBuf,
    has_data: bool,
    mode: u32,
}

impl Header {
    fn odc(ino: u64, mode: u32, owner: (u32, u32), nlink: u64, mtime: u64, size: u64) -> Self {
        Self {
            ino,
            device: (0, 0),
            mode,
            uid: owner.0,
            gid: owner.1,
            nlink,
            mtime,
            size,
            namesize: 0,
            newc: false,
        }
    }
}

fn header(input: &mut impl Read) -> Result<Header> {
    let mut magic = [0; 6];
    input
        .read_exact(&mut magic)
        .context("reading cpio header")?;
    if &magic == b"070707" {
        let mut rest = [0; 70];
        input.read_exact(&mut rest)?;
        let n = |a, b| number(&rest[a..b], 8);
        Ok(Header {
            device: (n(0, 6)?, 0),
            ino: n(6, 12)?,
            mode: n(12, 18)?.try_into()?,
            uid: n(18, 24)?.try_into()?,
            gid: n(24, 30)?.try_into()?,
            nlink: n(30, 36)?,
            mtime: n(42, 53)?,
            namesize: n(53, 59)?,
            size: n(59, 70)?,
            newc: false,
        })
    } else if &magic == b"070701" {
        let mut rest = [0; 104];
        input.read_exact(&mut rest)?;
        let n = |index: usize| number(&rest[index * 8..(index + 1) * 8], 16);
        ensure!(n(12)? == 0, "unexpected newc checksum");
        Ok(Header {
            ino: n(0)?,
            mode: n(1)?.try_into()?,
            uid: n(2)?.try_into()?,
            gid: n(3)?.try_into()?,
            nlink: n(4)?,
            mtime: n(5)?,
            size: n(6)?,
            device: (n(7)?, n(8)?),
            namesize: n(11)?,
            newc: true,
        })
    } else {
        bail!("unsupported cpio payload (expected odc or newc)")
    }
}

fn padding(input: &mut impl Read, length: u64) -> Result<()> {
    let count = ((4 - length % 4) % 4) as usize;
    let mut bytes = [0; 3];
    input.read_exact(&mut bytes[..count])?;
    ensure!(
        bytes[..count].iter().all(|b| *b == 0),
        "invalid cpio padding"
    );
    Ok(())
}

/// Extract into a new, private directory. Links are installed only after files.
pub(super) fn extract(mut input: impl Read, root: &Path) -> Result<Payload> {
    fs::create_dir(root)?;
    let mut seen = BTreeSet::new();
    let mut mtimes = BTreeMap::new();
    let mut modes = BTreeMap::new();
    let mut links = Vec::new();
    let mut directories = Vec::new();
    let mut hardlinks: BTreeMap<((u64, u64), u64), Hardlink> = BTreeMap::new();
    let mut owner = None;
    let mut total = 0u64;
    loop {
        ensure!(seen.len() < MAX_ENTRIES, "too many cpio entries");
        let h = header(&mut input)?;
        ensure!(
            (1..=MAX_NAME).contains(&h.namesize),
            "cpio name exceeds limit"
        );
        ensure!(h.size <= MAX_FILE, "cpio file exceeds limit");
        total = total.checked_add(h.size).context("cpio size overflow")?;
        ensure!(total <= MAX_TOTAL, "cpio payload exceeds limit");
        let mut bytes = vec![0; h.namesize as usize];
        input.read_exact(&mut bytes)?;
        ensure!(
            bytes.pop() == Some(0) && !bytes.contains(&0),
            "invalid cpio name"
        );
        let name = std::str::from_utf8(&bytes)?;
        if h.newc {
            padding(&mut input, 110 + h.namesize)?;
        }
        if name == "TRAILER!!!" {
            ensure!(h.size == 0, "invalid cpio trailer");
            // Consume bounded zero padding, also checking the gzip trailer/CRC.
            let mut tail = Vec::new();
            input.take(1025).read_to_end(&mut tail)?;
            ensure!(
                tail.len() <= 1024 && tail.iter().all(|b| *b == 0),
                "data after cpio trailer"
            );
            break;
        }
        let path = relative(name)?;
        let folded = path.to_string_lossy().to_lowercase();
        ensure!(
            seen.insert(folded),
            "duplicate/case-colliding cpio entry: {name}"
        );
        ensure!(
            h.mode & 0o7000 == 0,
            "special permission bits in cpio payload"
        );
        let entry_owner = (h.uid, h.gid);
        ensure!(
            owner.is_none_or(|o| o == entry_owner),
            "mixed payload ownership is unsupported"
        );
        owner = Some(entry_owner);
        mtimes.insert(path.clone(), h.mtime);
        modes.insert(path.clone(), h.mode);
        let target = root.join(&path);
        if let Some(parent) = target.parent() {
            fs::create_dir_all(parent)?;
        }
        match h.mode & 0o170000 {
            0o040000 => {
                ensure!(h.size == 0, "directory has cpio data");
                fs::create_dir_all(&target)?;
                directories.push((target, h.mode & 0o777));
            }
            0o100000 => {
                ensure!(!path.as_os_str().is_empty(), "regular file at payload root");
                let mut file = if h.nlink > 1 {
                    match hardlinks.get_mut(&(h.device, h.ino)) {
                        Some(group) => {
                            ensure!(group.mode == h.mode, "hardlink permission mismatch");
                            ensure!(!group.has_data || h.size == 0, "duplicate hardlink content");
                            fs::hard_link(&group.path, &target)?;
                            if h.size > 0 {
                                group.has_data = true;
                            }
                            OpenOptions::new().write(true).open(target)?
                        }
                        None => {
                            let file = OpenOptions::new()
                                .write(true)
                                .create_new(true)
                                .open(&target)?;
                            hardlinks.insert(
                                (h.device, h.ino),
                                Hardlink {
                                    path: target,
                                    has_data: h.size > 0,
                                    mode: h.mode,
                                },
                            );
                            file
                        }
                    }
                } else {
                    OpenOptions::new()
                        .write(true)
                        .create_new(true)
                        .open(target)?
                };
                let copied = std::io::copy(&mut (&mut input).take(h.size), &mut file)?;
                ensure!(copied == h.size, "truncated cpio file");
                // Workspaces must remain writable until signing finishes.
                file.set_permissions(fs::Permissions::from_mode((h.mode & 0o777) | 0o200))?;
            }
            0o120000 => {
                ensure!(h.size <= MAX_NAME, "symlink target exceeds limit");
                let mut bytes = vec![0; h.size as usize];
                input.read_exact(&mut bytes)?;
                let link = std::str::from_utf8(&bytes)?;
                // Match the existing native codesign.sh's exact cleanup.
                if !path.ends_with("Contents/Resources/app/result") {
                    ensure!(
                        Path::new(link).is_relative()
                            && !link.is_empty()
                            && !link.contains('\\')
                            && !link.chars().any(char::is_control),
                        "invalid payload symlink"
                    );
                    let mut depth = path.components().count() - 1;
                    for part in Path::new(link).components() {
                        match part {
                            Component::ParentDir => {
                                ensure!(depth > 0, "symlink escapes payload");
                                depth -= 1;
                            }
                            Component::Normal(_) => depth += 1,
                            Component::CurDir => (),
                            _ => bail!("symlink escapes payload"),
                        }
                    }
                    links.push((target, PathBuf::from(link)));
                }
            }
            _ => bail!("special file in cpio payload: {name}"),
        }
        if h.newc {
            padding(&mut input, h.size)?;
        }
    }
    for (path, link) in links {
        ensure!(
            !path.try_exists()?,
            "symlink collides with payload directory"
        );
        symlink(link, path)?;
    }
    let canonical = root.canonicalize()?;
    super::validate_input_tree(root, &canonical)?;
    for (path, mode) in directories.into_iter().rev() {
        fs::set_permissions(path, fs::Permissions::from_mode(mode | 0o700))?;
    }
    Ok(Payload {
        owner: owner.context("empty payload")?,
        mtimes,
        modes,
    })
}

pub(super) fn restore_modes(root: &Path, payload: &Payload) -> Result<()> {
    let mut paths = Vec::new();
    entries(root, root, &mut paths)?;
    // Restore read-only directories last, after inspecting all descendants.
    for path in paths.into_iter().rev() {
        let full = root.join(&path);
        let metadata = fs::symlink_metadata(&full)?;
        if !metadata.file_type().is_symlink() {
            // Signing creates _CodeSignature/CodeResources paths that were not
            // in the payload. They must be accessible to installed users even
            // when the release operator uses umask 077.
            let mode = payload
                .modes
                .get(&path)
                .copied()
                .unwrap_or_else(|| if metadata.is_dir() { 0o755 } else { 0o644 });
            fs::set_permissions(full, fs::Permissions::from_mode(mode & 0o777))?;
        }
    }
    Ok(())
}

fn entries(root: &Path, path: &Path, paths: &mut Vec<PathBuf>) -> Result<()> {
    ensure!(paths.len() < MAX_ENTRIES, "too many payload files");
    paths.push(path.strip_prefix(root)?.to_owned());
    if fs::symlink_metadata(path)?.is_dir() {
        let mut children = fs::read_dir(path)?.collect::<std::io::Result<Vec<_>>>()?;
        children.sort_by_key(|e| e.file_name());
        for child in children {
            entries(root, &child.path(), paths)?;
        }
    }
    Ok(())
}

fn write_header(output: &mut impl Write, name: &str, h: Header) -> Result<()> {
    let Header {
        ino: inode,
        mode,
        uid,
        gid,
        nlink,
        mtime,
        size,
        ..
    } = h;
    let owner = (uid, gid);
    ensure!(
        inode < 0o1000000
            && mode < 0o1000000
            && owner.0 < 0o1000000
            && owner.1 < 0o1000000
            && nlink < 0o1000000
            && mtime < 0o100000000000
            && size < 0o100000000000
            && name.len() < MAX_NAME as usize,
        "payload exceeds odc field limits"
    );
    write!(
        output,
        "070707{dev:06o}{inode:06o}{mode:06o}{uid:06o}{gid:06o}{nlink:06o}{rdev:06o}{mtime:011o}{namesize:06o}{size:011o}",
        dev = 0,
        uid = owner.0,
        gid = owner.1,
        rdev = 0,
        namesize = name.len() + 1
    )?;
    output.write_all(name.as_bytes())?;
    output.write_all(&[0])?;
    Ok(())
}

/// Write portable native odc cpio and return (file count, installed byte size).
pub(super) fn write(root: &Path, payload: &Payload, output: &mut impl Write) -> Result<(u64, u64)> {
    let mut paths = Vec::new();
    entries(root, root, &mut paths)?;
    let mut groups: BTreeMap<(u64, u64), Vec<PathBuf>> = BTreeMap::new();
    for path in &paths {
        let metadata = fs::symlink_metadata(root.join(path))?;
        if metadata.is_file() {
            groups
                .entry((metadata.dev(), metadata.ino()))
                .or_default()
                .push(path.clone());
        }
    }
    let mut inodes = BTreeMap::new();
    let mut total = 0u64;
    let mut archive_size = 0u64;
    for (index, path) in paths.iter().enumerate() {
        let full = root.join(path);
        let m = fs::symlink_metadata(&full)?;
        let name = if path.as_os_str().is_empty() {
            ".".to_owned()
        } else {
            format!("./{}", path.to_str().context("non-UTF8 payload path")?)
        };
        let (inode, nlink, data) = if m.is_file() {
            let members = &groups[&(m.dev(), m.ino())];
            let inode = *inodes.entry((m.dev(), m.ino())).or_insert(index as u64 + 1);
            (inode, members.len() as u64, members.last() == Some(path))
        } else {
            (index as u64 + 1, 1, false)
        };
        let link = if m.file_type().is_symlink() {
            Some(fs::read_link(&full)?)
        } else {
            None
        };
        let link_bytes = link.as_ref().map(|p| p.as_os_str().as_encoded_bytes());
        let size = if let Some(bytes) = link_bytes {
            bytes.len() as u64
        } else if data {
            m.len()
        } else {
            0
        };
        archive_size += 76 + name.len() as u64 + 1 + size;
        ensure!(size <= MAX_FILE, "payload file exceeds limit");
        total = total.checked_add(size).context("payload size overflow")?;
        ensure!(total <= MAX_TOTAL, "payload exceeds limit");
        write_header(
            output,
            &name,
            Header::odc(
                inode,
                m.mode() & 0o170777,
                payload.owner,
                nlink,
                *payload.mtimes.get(path).unwrap_or(&0),
                size,
            ),
        )?;
        if let Some(bytes) = link_bytes {
            output.write_all(bytes)?;
        } else if data {
            ensure!(
                std::io::copy(&mut File::open(full)?, output)? == size,
                "payload changed while archiving"
            );
        }
    }
    write_header(output, "TRAILER!!!", Header::odc(0, 0, (0, 0), 1, 0, 0))?;
    archive_size += 76 + "TRAILER!!!".len() as u64 + 1;
    let padding = ((512 - archive_size % 512) % 512) as usize;
    output.write_all(&[0; 512][..padding])?;
    Ok((paths.len() as u64, total))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn entry(bytes: &mut Vec<u8>, name: &str, mode: u32, data: &[u8], inode: u64, nlink: u64) {
        write_header(
            bytes,
            name,
            Header::odc(inode, mode, (0, 0), nlink, 0, data.len() as u64),
        )
        .unwrap();
        bytes.extend(data);
    }
    fn finish(bytes: &mut Vec<u8>) {
        entry(bytes, "TRAILER!!!", 0, b"", 0, 1);
    }
    #[test]
    fn new_signature_resources_are_readable_after_rebuild_with_restrictive_modes() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("payload");
        let mut bytes = Vec::new();
        entry(&mut bytes, ".", 0o040755, b"", 1, 1);
        entry(&mut bytes, "A.app/Contents", 0o040755, b"", 2, 1);
        entry(&mut bytes, "A.app/Contents/main", 0o100555, b"binary", 3, 1);
        entry(
            &mut bytes,
            "A.app/Contents/private",
            0o100600,
            b"original",
            4,
            1,
        );
        finish(&mut bytes);
        let payload = extract(&bytes[..], &root).unwrap();
        let signature = root.join("A.app/Contents/_CodeSignature");
        fs::create_dir(&signature).unwrap();
        fs::write(signature.join("CodeResources"), b"seal").unwrap();
        // Simulate umask 077 without mutating global process state in parallel tests.
        fs::set_permissions(&signature, fs::Permissions::from_mode(0o700)).unwrap();
        fs::set_permissions(
            signature.join("CodeResources"),
            fs::Permissions::from_mode(0o600),
        )
        .unwrap();
        restore_modes(&root, &payload).unwrap();
        let mut encoded = Vec::new();
        write(&root, &payload, &mut encoded).unwrap();
        let unpacked = temp.path().join("unpacked");
        let roundtrip = extract(&encoded[..], &unpacked).unwrap();
        for (path, mode) in [
            ("A.app/Contents/_CodeSignature", 0o755),
            ("A.app/Contents/_CodeSignature/CodeResources", 0o644),
            ("A.app/Contents/main", 0o555),
            ("A.app/Contents/private", 0o600),
        ] {
            assert_eq!(roundtrip.modes[Path::new(path)] & 0o777, mode, "{path}");
        }
    }
    #[test]
    fn roundtrip_links_empty_dirs_modes_and_hardlinks() {
        let temp = tempfile::tempdir().unwrap();
        let mut bytes = Vec::new();
        entry(&mut bytes, ".", 0o040755, b"", 1, 1);
        entry(&mut bytes, "A.app/empty", 0o040755, b"", 2, 1);
        entry(&mut bytes, "A.app/main", 0o100755, b"", 3, 2);
        entry(&mut bytes, "A.app/alias", 0o100755, b"hello", 3, 2);
        entry(&mut bytes, "A.app/link", 0o120777, b"main", 4, 1);
        finish(&mut bytes);
        let root = temp.path().join("first");
        let payload = extract(&bytes[..], &root).unwrap();
        assert_eq!(fs::read(root.join("A.app/main")).unwrap(), b"hello");
        assert_eq!(
            fs::metadata(root.join("A.app/main")).unwrap().ino(),
            fs::metadata(root.join("A.app/alias")).unwrap().ino()
        );
        let mut encoded = Vec::new();
        write(&root, &payload, &mut encoded).unwrap();
        assert_eq!(encoded.len() % 512, 0);
        let archive = temp.path().join("payload.cpio");
        fs::write(&archive, &encoded).unwrap();
        let independent = temp.path().join("libarchive");
        fs::create_dir(&independent).unwrap();
        let decoded = std::process::Command::new("bsdtar")
            .arg("-xf")
            .arg(&archive)
            .arg("-C")
            .arg(&independent)
            .output()
            .unwrap();
        assert!(
            decoded.status.success(),
            "{}",
            String::from_utf8_lossy(&decoded.stderr)
        );
        assert_eq!(fs::read(independent.join("A.app/main")).unwrap(), b"hello");
        assert_eq!(
            fs::metadata(independent.join("A.app/main")).unwrap().ino(),
            fs::metadata(independent.join("A.app/alias")).unwrap().ino()
        );
        // Independent library decoder checks native archive compatibility.
        let mut reader = cpio_archive::reader(std::io::Cursor::new(encoded.clone())).unwrap();
        let mut count = 0;
        while reader.read_next().unwrap().is_some() {
            std::io::copy(&mut reader, &mut std::io::sink()).unwrap();
            count += 1;
        }
        assert!(count >= 6);
        let second = temp.path().join("second");
        extract(&encoded[..], &second).unwrap();
        assert_eq!(fs::read(second.join("A.app/link")).unwrap(), b"hello");
        assert!(second.join("A.app/empty").is_dir());
        assert_eq!(
            fs::metadata(second.join("A.app/main")).unwrap().mode() & 0o777,
            0o755
        );
    }
    #[test]
    fn rejects_traversal_links_collisions_special_files_and_truncation() {
        for (name, mode, data) in [
            ("../escape", 0o100644, &b"x"[..]),
            ("/escape", 0o100644, b"x"),
            ("link", 0o120777, b"../escape"),
            ("pipe", 0o010644, b""),
        ] {
            let temp = tempfile::tempdir().unwrap();
            let mut bytes = Vec::new();
            entry(&mut bytes, name, mode, data, 1, 1);
            finish(&mut bytes);
            assert!(extract(&bytes[..], &temp.path().join("root")).is_err());
        }
        let temp = tempfile::tempdir().unwrap();
        let mut bytes = Vec::new();
        entry(&mut bytes, "a", 0o100644, b"x", 1, 1);
        entry(&mut bytes, "A", 0o100644, b"y", 2, 1);
        finish(&mut bytes);
        assert!(extract(&bytes[..], &temp.path().join("root")).is_err());
        assert!(extract(&bytes[..20], &temp.path().join("short")).is_err());
    }
    #[test]
    fn newc_alignment_and_oversized_names_are_checked_before_allocation() {
        fn newc(bytes: &mut Vec<u8>, name: &str, mode: u64, data: &[u8]) {
            bytes.extend(b"070701");
            for number in [
                1,
                mode,
                0,
                0,
                1,
                0,
                data.len() as u64,
                0,
                0,
                0,
                0,
                name.len() as u64 + 1,
                0,
            ] {
                write!(bytes, "{number:08x}").unwrap();
            }
            bytes.extend(name.as_bytes());
            bytes.push(0);
            while !bytes.len().is_multiple_of(4) {
                bytes.push(0);
            }
            bytes.extend(data);
            while !bytes.len().is_multiple_of(4) {
                bytes.push(0);
            }
        }
        let temp = tempfile::tempdir().unwrap();
        let mut bytes = Vec::new();
        newc(&mut bytes, "file", 0o100755, b"12345");
        newc(&mut bytes, "TRAILER!!!", 0, b"");
        extract(&bytes[..], &temp.path().join("valid")).unwrap();
        assert_eq!(fs::read(temp.path().join("valid/file")).unwrap(), b"12345");
        bytes[94..102].copy_from_slice(b"ffffffff");
        assert!(extract(&bytes[..110], &temp.path().join("oversized")).is_err());
    }
}
