//! The image cache. The executable that reads an image is the
//! executable that wrote it, on its first run: entries live under the
//! cache directory by the executable's build id, which also covers the
//! packages compiled into it, keyed by the root that declares them and
//! the image format, so a rebuilt executable misses and recompiles; an
//! executable with no build id has no cache. A program's entry adds the
//! program (its file's path, or an embedded program's text) to the key
//! and carries the sources its compile read, re-verified on load.
//! Entries are written to a temporary file and renamed into place; a
//! load touches its entry, and the entries unused longest are collected
//! when one is written.

use ahash::AHashSet;
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::format_compact;
use graphix_compiler::rt::ProgramImage;
use graphix_compiler::{
    expr::{Load, Probe, names_nothing},
    image,
};
use graphix_package::SourcePackage;
use log::{info, warn};
use netidx_core::utils::make_sha3_token;
use poolshark::local::LPooled;
use std::{
    borrow::Cow,
    fmt::Write,
    fs,
    io::ErrorKind,
    path::{Path as FsPath, PathBuf},
    sync::atomic::{AtomicBool, AtomicU64, Ordering},
    time::{Duration, SystemTime},
};

#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, MetadataExt, OpenOptionsExt};

/// A cache path the current user cannot trust: the cache is not used.
#[derive(Debug)]
struct Untrusted(&'static str);

impl std::fmt::Display for Untrusted {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.0)
    }
}

impl std::error::Error for Untrusted {}

static UNTRUSTED_REPORTED: AtomicBool = AtomicBool::new(false);

/// Log `e`, and when it is a trust refusal also say so on stderr, once a
/// process: without a log nothing else tells why every start is cold.
pub(crate) fn report(e: &anyhow::Error) {
    warn!("{e:#}");
    if e.chain().any(|c| c.is::<Untrusted>())
        && !UNTRUSTED_REPORTED.swap(true, Ordering::Relaxed)
    {
        eprintln!("graphix: not using the image cache: {e:#}");
    }
}

fn check_owner(metadata: &fs::Metadata) -> Result<()> {
    #[cfg(unix)]
    if metadata.uid() != unsafe { libc::geteuid() } {
        return Err(Untrusted("cache path must be owned by the current user").into());
    }
    #[cfg(not(unix))]
    let _ = metadata;
    Ok(())
}

fn check_private(metadata: &fs::Metadata) -> Result<()> {
    check_owner(metadata)?;
    #[cfg(unix)]
    if metadata.mode() & 0o022 != 0 {
        return Err(
            Untrusted("cache path must not be writable by group or others").into()
        );
    }
    Ok(())
}

/// A cache directory: the base the platform names, which may be reached
/// through the user's links and shared by group write (a user private
/// group's umask), or one beneath it the cache makes. A base's group
/// cannot plant an entry: each is checked when opened.
#[derive(Clone, Copy)]
enum Dir {
    Base { links_left: u8 },
    Own,
}

fn check_dir(metadata: &fs::Metadata, dir: Dir) -> Result<()> {
    match dir {
        Dir::Own => check_private(metadata),
        Dir::Base { .. } => {
            check_owner(metadata)?;
            #[cfg(unix)]
            if metadata.mode() & 0o002 != 0 {
                return Err(Untrusted("cache base must not be writable by others").into());
            }
            Ok(())
        }
    }
}

fn cache_directory(path: &FsPath, create: bool, dir: Dir) -> Result<()> {
    let metadata = match fs::symlink_metadata(path) {
        Ok(metadata) => metadata,
        Err(e) if create && e.kind() == ErrorKind::NotFound => {
            let mut builder = fs::DirBuilder::new();
            builder.recursive(true);
            #[cfg(unix)]
            builder.mode(0o700);
            builder.create(path)?;
            fs::symlink_metadata(path)?
        }
        Err(e) => {
            return Err(anyhow::Error::from(e))
                .with_context(|| format_compact!("cache directory {}", path.display()));
        }
    };
    if let Dir::Base { links_left } = dir
        && links_left > 0
        && metadata.is_symlink()
    {
        check_owner(&metadata)
            .with_context(|| format_compact!("cache link {}", path.display()))?;
        let target = fs::read_link(path)?;
        let target = match target.is_absolute() {
            true => target,
            false => path.parent().unwrap_or(FsPath::new(".")).join(target),
        };
        return cache_directory(&target, false, Dir::Base { links_left: links_left - 1 });
    }
    if !metadata.is_dir() {
        return Err(anyhow::Error::from(Untrusted("cache path is not a directory")))
            .with_context(|| format_compact!("{}", path.display()));
    }
    check_dir(&metadata, dir)
        .with_context(|| format_compact!("cache directory {}", path.display()))
}

fn cache_file(metadata: &fs::Metadata) -> Result<()> {
    if !metadata.is_file() {
        return Err(Untrusted("cache entry is not a regular file").into());
    }
    check_private(metadata)
}

/// The bytes the entries of every build id may hold together.
const KEEP_BYTES: u64 = 512 << 20;
/// An entry unused this long is collected whatever the total.
const KEEP_UNUSED: Duration = Duration::from_secs(30 * 24 * 3600);
/// A temporary file this old is a writer that died.
const ABANDONED: Duration = Duration::from_secs(3600);
/// A program entry opens with its sources: this magic, their length
/// (u64 LE), the binary source record, and zeros to a multiple of `IMAGE_ALIGN`.
const DEPS_MAGIC: &[u8; 8] = b"GXDEPS\0\x01";
const IMAGE_ALIGN: usize = 64;

pub(crate) struct RegistrationCache {
    root: PathBuf,
    build: String,
    registration: String,
    program: Option<String>,
}

/// Which entry: the packages' registration alone, or the session with
/// the program compiled in.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Entry {
    Registration,
    Program,
}

fn hex(bytes: &[u8]) -> String {
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes {
        let _ = write!(s, "{b:02x}");
    }
    s
}

/// The parts' raw 16-byte SHA3 digest, each framed by its length, so no two
/// lists of parts read alike.
fn raw_digest(parts: &[&[u8]]) -> [u8; 16] {
    let lens: LPooled<Vec<[u8; 8]>> =
        parts.iter().map(|p| (p.len() as u64).to_le_bytes()).collect();
    let framed = lens.iter().zip(parts).flat_map(|(len, p)| [&len[..], *p]);
    let token = make_sha3_token(framed);
    let mut out = [0u8; 16];
    out.copy_from_slice(&token[..16]);
    out
}

/// The parts' hex digest, each framed by its length.
fn digest(parts: &[&[u8]]) -> String {
    hex(&raw_digest(parts))
}

/// The running executable's per-build id: the GNU build id note an ELF
/// linker stamps, a Mach-O `LC_UUID`, or a PE link stamp and size.
fn build_id() -> Option<String> {
    // the running inode, even when the path's file was replaced since
    #[cfg(target_os = "linux")]
    let file = fs::File::open("/proc/self/exe").ok()?;
    #[cfg(not(target_os = "linux"))]
    let file = fs::File::open(std::env::current_exe().ok()?).ok()?;
    // Mapped, so only the pages the walk touches are read: the headers
    // and the note, not the executable.
    let file = unsafe { memmap2::Mmap::map(&file) }.ok()?;
    elf_build_id(&file).or_else(|| macho_build_id(&file)).or_else(|| pe_build_id(&file))
}

fn u16_le(b: &[u8], i: usize) -> Option<u16> {
    Some(u16::from_le_bytes(b.get(i..i + 2)?.try_into().ok()?))
}

fn u32_le(b: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_le_bytes(b.get(i..i + 4)?.try_into().ok()?))
}

fn u64_le(b: &[u8], i: usize) -> Option<u64> {
    Some(u64::from_le_bytes(b.get(i..i + 8)?.try_into().ok()?))
}

fn u32_be(b: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_be_bytes(b.get(i..i + 4)?.try_into().ok()?))
}

fn u64_be(b: &[u8], i: usize) -> Option<u64> {
    Some(u64::from_be_bytes(b.get(i..i + 8)?.try_into().ok()?))
}

/// A PE executable's COFF `TimeDateStamp` and its length: the stamp is
/// the link time, or a hash of the contents under a reproducible link,
/// and the length separates two builds that share one. Any malformed
/// field is `None`, never a panic.
fn pe_build_id(file: &[u8]) -> Option<String> {
    if file.get(..2)? != b"MZ" {
        return None;
    }
    let pe = u32_le(file, 0x3c)? as usize;
    if file.get(pe..pe + 4)? != b"PE\0\0" {
        return None;
    }
    let stamp = u32_le(file, pe + 8)?;
    Some(format!("pe-{stamp:08x}-{:x}", file.len()))
}

/// A 64-bit Mach-O's `LC_UUID`, or for a universal binary its first
/// slice's. Any malformed field is `None`, never a panic.
fn macho_build_id(file: &[u8]) -> Option<String> {
    const LC_UUID: u32 = 0x1b;
    let thin = match file.get(..4)? {
        [0xca, 0xfe, 0xba, 0xbe] => {
            let (off, len) = (u32_be(file, 16)? as usize, u32_be(file, 20)? as usize);
            file.get(off..off.checked_add(len)?)?
        }
        [0xca, 0xfe, 0xba, 0xbf] => {
            let (off, len) = (u64_be(file, 16)? as usize, u64_be(file, 24)? as usize);
            file.get(off..off.checked_add(len)?)?
        }
        _ => file,
    };
    if thin.get(..4)? != [0xcf, 0xfa, 0xed, 0xfe] {
        return None;
    }
    let mut at = 32;
    for _ in 0..u32_le(thin, 16)? {
        let (cmd, size) = (u32_le(thin, at)?, u32_le(thin, at + 4)? as usize);
        if cmd == LC_UUID {
            return Some(format!("macho-{}", hex(thin.get(at + 8..at + 24)?)));
        }
        if size == 0 {
            return None;
        }
        at = at.checked_add(size)?;
    }
    None
}

/// Walk the ELF64 program headers for a `PT_NOTE` holding
/// `NT_GNU_BUILD_ID`. Any malformed field is `None`, never a panic.
fn elf_build_id(file: &[u8]) -> Option<String> {
    if file.get(..4)? != b"\x7fELF" || file.get(4)? != &2 || file.get(5)? != &1 {
        return None;
    }
    let phoff = u64_le(file, 32)? as usize;
    let phentsize = u16_le(file, 54)? as usize;
    let phnum = u16_le(file, 56)? as usize;
    for i in 0..phnum {
        let ph = file.get(phoff + i * phentsize..)?;
        if u32_le(ph, 0)? != 4 {
            continue;
        }
        let offset = u64_le(ph, 8)? as usize;
        let size = u64_le(ph, 32)? as usize;
        let mut notes = file.get(offset..offset + size)?;
        while notes.len() >= 12 {
            let namesz = u32_le(notes, 0)? as usize;
            let descsz = u32_le(notes, 4)? as usize;
            let ntype = u32_le(notes, 8)?;
            let name_end = 12 + namesz;
            let desc_start = (name_end + 3) & !3;
            let desc_end = desc_start + descsz;
            if ntype == 3 && notes.get(12..name_end)? == b"GNU\0" {
                return Some(hex(notes.get(desc_start..desc_end)?));
            }
            notes = notes.get((desc_end + 3) & !3..)?;
        }
    }
    None
}

#[cfg(unix)]
fn encode_path(path: &FsPath, out: &mut Vec<u8>) -> Option<()> {
    use std::os::unix::ffi::OsStrExt;
    let bytes = path.as_os_str().as_bytes();
    let len = u32::try_from(bytes.len()).ok()?;
    out.extend_from_slice(&len.to_le_bytes());
    out.extend_from_slice(bytes);
    Some(())
}

#[cfg(unix)]
fn decode_path<'a>(buf: &mut &'a [u8]) -> Option<Cow<'a, FsPath>> {
    use std::os::unix::ffi::OsStrExt;
    let len = u32_le(buf, 0)? as usize;
    let end = 4usize.checked_add(len)?;
    let bytes = buf.get(4..end)?;
    *buf = &buf[end..];
    Some(Cow::Borrowed(FsPath::new(std::ffi::OsStr::from_bytes(bytes))))
}

#[cfg(windows)]
fn encode_path(path: &FsPath, out: &mut Vec<u8>) -> Option<()> {
    use std::os::windows::ffi::OsStrExt;
    let wide: LPooled<Vec<u16>> = path.as_os_str().encode_wide().collect();
    let byte_len = wide.len().checked_mul(2)?;
    let len = u32::try_from(byte_len).ok()?;
    out.extend_from_slice(&len.to_le_bytes());
    for u in wide.iter() {
        out.extend_from_slice(&u.to_le_bytes());
    }
    Some(())
}

#[cfg(windows)]
fn decode_path<'a>(buf: &mut &'a [u8]) -> Option<Cow<'a, FsPath>> {
    use std::os::windows::ffi::OsStringExt;
    let len = u32_le(buf, 0)? as usize;
    if len % 2 != 0 {
        return None;
    }
    let end = 4usize.checked_add(len)?;
    let bytes = buf.get(4..end)?;
    *buf = &buf[end..];
    let wide: LPooled<Vec<u16>> =
        bytes.chunks_exact(2).map(|c| u16::from_le_bytes([c[0], c[1]])).collect();
    Some(Cow::Owned(PathBuf::from(std::ffi::OsString::from_wide(&wide))))
}

#[cfg(not(any(unix, windows)))]
fn encode_path(path: &FsPath, out: &mut Vec<u8>) -> Option<()> {
    let bytes = path.to_str()?.as_bytes();
    let len = u32::try_from(bytes.len()).ok()?;
    out.extend_from_slice(&len.to_le_bytes());
    out.extend_from_slice(bytes);
    Some(())
}

#[cfg(not(any(unix, windows)))]
fn decode_path<'a>(buf: &mut &'a [u8]) -> Option<Cow<'a, FsPath>> {
    let len = u32_le(buf, 0)? as usize;
    let end = 4usize.checked_add(len)?;
    let bytes = buf.get(4..end)?;
    *buf = &buf[end..];
    Some(Cow::Borrowed(FsPath::new(std::str::from_utf8(bytes).ok()?)))
}

/// A program entry's binary record of its sources:
/// - `b'+' <16-byte sha3> <len:u32 LE> <raw OS path bytes>` for each file read,
/// - `b'-' <len:u32 LE> <raw OS path bytes>` for each absent path probed,
/// - `b'=' <len:u32 LE> <raw link path> <len:u32 LE> <raw canonical path>` for
///   each path whose canonical target decided interface/submodule lookup.
/// `None` when the program read a module from netidx, which no file vouches for
/// on the next start.
fn sources_record(probes: &[Probe]) -> Option<Vec<u8>> {
    let mut record = Vec::new();
    let mut seen_files: LPooled<AHashSet<(&FsPath, Option<[u8; 16]>)>> = LPooled::take();
    let mut seen_links: LPooled<AHashSet<(&FsPath, &FsPath)>> = LPooled::take();
    for probe in probes {
        match probe {
            Probe::Netidx(p) => {
                info!("no program entry: the program reads {p} from netidx");
                return None;
            }
            Probe::File(p, Some(text)) => {
                let d = raw_digest(&[text.as_bytes()]);
                if seen_files.insert((p.as_path(), Some(d))) {
                    record.push(b'+');
                    record.extend_from_slice(&d);
                    encode_path(p, &mut record)?;
                }
            }
            Probe::File(p, None) => {
                if seen_files.insert((p.as_path(), None)) {
                    record.push(b'-');
                    encode_path(p, &mut record)?;
                }
            }
            Probe::Canonical(link, target) => {
                if seen_links.insert((link.as_path(), target.as_path())) {
                    record.push(b'=');
                    encode_path(link, &mut record)?;
                    encode_path(target, &mut record)?;
                }
            }
        }
    }
    Some(record)
}

/// Whether every source `record` lists is as the compile read it.
fn sources_unchanged(mut record: &[u8]) -> bool {
    while !record.is_empty() {
        let tag = record[0];
        record = &record[1..];
        match tag {
            b'-' => {
                let Some(path) = decode_path(&mut record) else { return false };
                if !fs::File::open(path.as_ref()).is_err_and(|e| names_nothing(&e)) {
                    return false;
                }
            }
            b'+' => {
                let Some(want) = record.get(..16) else { return false };
                record = &record[16..];
                let Some(path) = decode_path(&mut record) else { return false };
                if !fs::read(path.as_ref()).is_ok_and(|text| raw_digest(&[&text]) == want)
                {
                    return false;
                }
            }
            b'=' => {
                let Some(link) = decode_path(&mut record) else { return false };
                let Some(target) = decode_path(&mut record) else { return false };
                if !dunce::canonicalize(link.as_ref())
                    .is_ok_and(|actual| actual.as_path() == target.as_ref())
                {
                    return false;
                }
            }
            _ => return false,
        }
    }
    true
}

static TEMP: AtomicU64 = AtomicU64::new(0);

fn cache_keys(
    format: &[u8],
    isa: &str,
    fingerprint: u64,
    root: &str,
    program: Option<&Load>,
    flags: &[u8],
    source_packages: &[SourcePackage],
) -> (String, Option<String>) {
    let fp = fingerprint.to_le_bytes();
    let host = digest(&[isa.as_bytes(), &fp]);
    let registration = digest(&[format, host.as_bytes(), root.as_bytes()]);
    let program = program.and_then(|p| {
        let id = match p {
            Load::File(path) => path.as_os_str().as_encoded_bytes().to_vec(),
            Load::Text(text) => text.as_bytes().to_vec(),
            Load::Netidx(_) => return None,
        };
        // the search path decides which file a module name reaches
        // the whole module search path, the data dir's included
        let mut search = Vec::new();
        for dir in graphix_compiler::rt::search_dirs() {
            let dir = dir.into_os_string();
            search.extend_from_slice(&(dir.len() as u64).to_le_bytes());
            search.extend_from_slice(dir.as_encoded_bytes());
        }
        let mut pkgs = Vec::new();
        for sp in source_packages {
            pkgs.extend_from_slice(&(sp.name.len() as u64).to_le_bytes());
            pkgs.extend_from_slice(sp.name.as_bytes());
            let dir = sp.dir.as_os_str();
            pkgs.extend_from_slice(&(dir.len() as u64).to_le_bytes());
            pkgs.extend_from_slice(dir.as_encoded_bytes());
        }
        Some(digest(&[
            format,
            host.as_bytes(),
            root.as_bytes(),
            flags,
            &[matches!(p, Load::File(_)) as u8],
            &id,
            &search,
            &pkgs,
        ]))
    });
    (registration, program)
}

fn cache_base() -> Option<PathBuf> {
    #[cfg(not(target_os = "linux"))]
    if let Some(d) = std::env::var_os("XDG_CACHE_HOME").filter(|v| !v.is_empty()) {
        return Some(PathBuf::from(d));
    }
    #[cfg(windows)]
    if let Some(d) = std::env::var_os("LOCALAPPDATA").filter(|v| !v.is_empty()) {
        return Some(PathBuf::from(d));
    }
    dirs::cache_dir()
}

impl RegistrationCache {
    /// The cache entries for this root and, when it is one a later start
    /// can find again, the program; an error when there is no cache
    /// directory or no build id to file the entries under.
    pub(crate) fn new(
        root: &str,
        program: Option<&Load>,
        flags: u64,
        source_packages: &[SourcePackage],
    ) -> Result<Self> {
        let root_dir = cache_base()
            .ok_or_else(|| anyhow!("no cache directory"))?
            .join("graphix")
            .join("registration");
        let build =
            build_id().ok_or_else(|| anyhow!("the executable has no build id"))?;
        let format = [image::REGISTRATION_FORMAT];
        let flags = flags.to_le_bytes();
        let isa = graphix_compiler::fusion::emit::isa_description();
        let fingerprint = graphix_compiler::fusion::emit::build_fingerprint();
        let (registration, program) = cache_keys(
            &format,
            &isa,
            fingerprint,
            root,
            program,
            &flags,
            source_packages,
        );
        Ok(RegistrationCache { root: root_dir, build, registration, program })
    }

    pub(crate) fn has_program(&self) -> bool {
        self.program.is_some()
    }

    fn dir(&self) -> PathBuf {
        self.root.join(&self.build)
    }

    fn directories(&self, create: bool) -> Result<()> {
        let graphix = self.root.parent().ok_or_else(|| anyhow!("cache has no parent"))?;
        let base = graphix.parent().ok_or_else(|| anyhow!("cache has no base"))?;
        cache_directory(base, create, Dir::Base { links_left: 40 })?;
        for dir in [graphix, &self.root, &self.dir()] {
            cache_directory(dir, create, Dir::Own)?;
        }
        Ok(())
    }

    fn key(&self, entry: Entry) -> Option<&str> {
        match entry {
            Entry::Registration => Some(&self.registration),
            Entry::Program => self.program.as_deref(),
        }
    }

    fn path(&self, entry: Entry) -> Option<PathBuf> {
        Some(self.dir().join(format!("{}.img", self.key(entry)?)))
    }

    /// The entry mapped into memory, with its path. The mapping saves a
    /// copy; the restore's checksum reads the whole entry once. An entry is
    /// never rewritten in place (written to a temporary file and renamed),
    /// so the mapping stays valid. A program entry whose sources changed
    /// is a miss.
    pub(crate) fn load(&self, entry: Entry) -> Option<(ArcStr, Bytes)> {
        let path = self.path(entry)?;
        let file = (|| -> Result<fs::File> {
            self.directories(false)?;
            let mut open = fs::OpenOptions::new();
            open.read(true);
            #[cfg(unix)]
            open.custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK);
            let file = match open.open(&path) {
                #[cfg(unix)]
                Err(e) if e.raw_os_error() == Some(libc::ELOOP) => {
                    return Err(Untrusted("cache entry is a symbolic link").into());
                }
                r => r?,
            };
            cache_file(&file.metadata()?)?;
            Ok(file)
        })();
        let file = match file {
            Ok(f) => f,
            Err(e)
                if e.downcast_ref::<std::io::Error>()
                    .is_some_and(|e| e.kind() == ErrorKind::NotFound) =>
            {
                return None;
            }
            Err(e) => {
                report(&e.context(format_compact!(
                    "opening the {entry:?} image {}",
                    path.display()
                )));
                return None;
            }
        };
        let bytes = match unsafe { memmap2::Mmap::map(&file) } {
            Ok(map) => Bytes::from_owner(map),
            Err(e) => {
                warn!("mapping the {entry:?} image {}: {e}", path.display());
                return None;
            }
        };
        let image = match entry {
            Entry::Registration => bytes,
            Entry::Program => {
                let image = (|| {
                    if bytes.get(..8)? != DEPS_MAGIC {
                        return None;
                    }
                    let len = u64_le(&bytes, 8)? as usize;
                    let end = 16usize.checked_add(len)?;
                    let record = bytes.get(16..end)?;
                    let start = end.next_multiple_of(IMAGE_ALIGN);
                    (sources_unchanged(record) && start <= bytes.len())
                        .then(|| bytes.slice(start..))
                })();
                match image {
                    Some(image) => image,
                    None => {
                        info!("{entry:?} image {} is stale", path.display());
                        return None;
                    }
                }
            }
        };
        let _ = file.set_modified(SystemTime::now());
        info!("{entry:?} image {}", path.display());
        Some((format_compact!("{}", path.display()).as_str().into(), image))
    }

    pub(crate) fn store_registration(&self, image: &[u8]) -> Result<()> {
        self.store(Entry::Registration, &[image])
    }

    /// Write the program entry; a compile that read a source the next
    /// start cannot verify has none, which the caller reports.
    pub(crate) fn store_program(&self, program: &ProgramImage) -> Result<()> {
        let Some(record) = sources_record(&program.sources) else {
            bail!(
                "the program reads a source the next start cannot verify (a netidx module)"
            )
        };
        let mut head =
            Vec::with_capacity((16 + record.len()).next_multiple_of(IMAGE_ALIGN));
        head.extend_from_slice(DEPS_MAGIC);
        head.extend_from_slice(&(record.len() as u64).to_le_bytes());
        head.extend_from_slice(&record);
        head.resize(head.len().next_multiple_of(IMAGE_ALIGN), 0);
        self.store(Entry::Program, &[&head, &program.image])
    }

    /// Write the entry, then collect what has gone unused longest.
    fn store(&self, entry: Entry, parts: &[&[u8]]) -> Result<()> {
        let path = self.path(entry).ok_or_else(|| anyhow!("no {entry:?} entry"))?;
        let dir = self.dir();
        self.directories(true)?;
        let tmp = dir.join(
            format_compact!(
                "{}.img.{}.{}",
                self.key(entry).unwrap_or_default(),
                std::process::id(),
                TEMP.fetch_add(1, Ordering::Relaxed)
            )
            .as_str(),
        );
        let written = (|| {
            use std::io::Write;
            let mut open = fs::OpenOptions::new();
            open.write(true).create_new(true);
            #[cfg(unix)]
            open.mode(0o600);
            let mut f = open.open(&tmp)?;
            for part in parts {
                f.write_all(part)?;
            }
            f.sync_all()?;
            drop(f);
            fs::rename(&tmp, &path)
        })();
        if let Err(e) = written {
            let _ = fs::remove_file(&tmp);
            bail!("writing {}: {e}", path.display());
        }
        info!("{entry:?} image written to {}", path.display());
        self.collect();
        Ok(())
    }

    /// Remove abandoned temporary files, entries unused past
    /// `KEEP_UNUSED`, and the least recently used past `KEEP_BYTES`,
    /// across every build id; then the build ids left empty.
    fn collect(&self) {
        let now = SystemTime::now();
        let age = |m: &fs::Metadata| {
            m.modified().ok().and_then(|t| now.duration_since(t).ok()).unwrap_or_default()
        };
        let mut entries: LPooled<Vec<(Duration, u64, PathBuf)>> = LPooled::take();
        for build in fs::read_dir(&self.root).into_iter().flatten().flatten() {
            let build = build.path();
            if cache_directory(&build, false, Dir::Own).is_err() {
                continue;
            }
            for f in fs::read_dir(&build).into_iter().flatten().flatten() {
                let Ok(m) = fs::symlink_metadata(f.path()) else { continue };
                if cache_file(&m).is_err() {
                    let _ = fs::remove_file(f.path());
                    continue;
                }
                if f.path().extension().is_some_and(|e| e == "img") {
                    entries.push((age(&m), m.len(), f.path()));
                } else if age(&m) > ABANDONED {
                    let _ = fs::remove_file(f.path());
                }
            }
        }
        entries.sort_unstable_by_key(|(age, ..)| *age);
        let mut kept = 0;
        for (age, len, path) in entries.drain(..) {
            kept += len;
            if age > KEEP_UNUSED || kept > KEEP_BYTES {
                let _ = fs::remove_file(path);
            }
        }
        // only an empty directory is removed, never this build's: another
        // process may be about to write its entry there
        let own = self.dir();
        for build in fs::read_dir(&self.root).into_iter().flatten().flatten() {
            let path = build.path();
            if path != own && cache_directory(&path, false, Dir::Own).is_ok() {
                let _ = fs::remove_dir(path);
            }
        }
    }
}

#[cfg(test)]
#[path = "cache_test.rs"]
mod tests;
