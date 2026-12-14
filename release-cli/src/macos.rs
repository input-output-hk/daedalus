//! Operator-run compatibility proofs for the local macOS release backend.
//!
//! These commands intentionally do not enroll output in `drt release`. Native
//! macOS verification of the exact output is still a separate acceptance gate.

use anyhow::{Context, Result, bail, ensure};
use apple_codesign::{
    AppleCertificate, CertificateProfile, CodeSignatureFlags, MachFile, SettingsScope,
    SigningSettings, UnifiedSigner, cryptography::parse_pfx_data, verify_macho_data,
};
use apple_xar::reader::XarReader;
use clap::Subcommand;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fs::{self, File};
use std::io::{Read, Seek, SeekFrom, Write};
use std::path::{Component, Path, PathBuf};
use zeroize::Zeroizing;

mod cpio;
mod identity;
mod native;
mod notary;
mod package;
mod release;
mod xar;

pub(crate) use release::{Signer as ReleaseSigner, sign as sign_release};

pub(crate) fn package_is_release_ready(path: &Path) -> Result<bool> {
    Ok(package_is_signed(path)? && notary::has_ticket(path)?)
}

#[derive(Subcommand)]
pub enum MacosCommand {
    /// Encode an existing App Store Connect .p8 key into a private notary JSON file.
    EncodeNotaryKey {
        #[arg(long)]
        issuer_id: String,
        #[arg(long)]
        key_id: String,
        #[arg(long)]
        private_key_file: PathBuf,
        /// New file, created with mode 0600; parent must already exist.
        #[arg(long)]
        output: PathBuf,
    },
    /// Run Apple's verification tools locally on macOS and retain a JSON report.
    ValidatePackage {
        #[arg(long)]
        input: PathBuf,
        /// Required trusted SHA-256 of the exact final package.
        #[arg(long)]
        sha256: String,
        /// New evidence directory, retained even when native checks fail.
        #[arg(long)]
        output: PathBuf,
        /// Install on / using sudo, only after all package checks pass.
        #[arg(long)]
        install: bool,
        /// App installed by this package; repeat for each Pilot profile.
        /// Required with --install. Checks nested signatures after installation.
        #[arg(long, requires = "install", required_if_eq("install", "true"))]
        installed_app: Vec<PathBuf>,
    },
    /// Record package metadata without unpacking or executing the app/payload.
    InspectPackage {
        #[arg(long)]
        input: PathBuf,
        /// Optional trusted SHA-256, for example from the selected Hydra build.
        #[arg(long)]
        sha256: Option<String>,
        /// New evidence directory; existing paths are never overwritten.
        #[arg(long)]
        output: PathBuf,
    },
    /// Sign a copied .app or existing .pkg using Rust; output is not release-ready.
    SignProbe {
        #[arg(long)]
        input: PathBuf,
        /// New directory containing the signed artifact and probe report.
        #[arg(long)]
        output: PathBuf,
        /// PKCS#12 identity; defaults to APPLE_CODESIGN_P12 for apps or APPLE_SIGN_P12 for packages.
        #[arg(long)]
        p12_file: Option<PathBuf>,
        /// Optional password file; otherwise reads APPLE_CODESIGN (app) or APPLE_SIGN (package).
        /// File contents use the first line; environment passwords use the full value.
        #[arg(long)]
        p12_password_file: Option<PathBuf>,
        /// Expected Apple developer team ID.
        #[arg(long, env = "APPLE_TEAM_ID", hide_env_values = true)]
        team_id: String,
        /// JSON mapping app-relative scopes to entitlement XML files.
        /// Required for apps; paths are relative to this policy file.
        #[arg(long)]
        policy: Option<PathBuf>,
    },
}

pub fn run(command: MacosCommand) -> Result<()> {
    match command {
        MacosCommand::EncodeNotaryKey {
            issuer_id,
            key_id,
            private_key_file,
            output,
        } => notary::encode_key(&issuer_id, &key_id, &private_key_file, &output),
        MacosCommand::ValidatePackage {
            input,
            sha256,
            output,
            install,
            installed_app,
        } => native::validate_package(&input, &sha256, &output, install, &installed_app),
        MacosCommand::InspectPackage {
            input,
            sha256,
            output,
        } => inspect_package(&input, sha256.as_deref(), &output),
        MacosCommand::SignProbe {
            input,
            output,
            p12_file,
            p12_password_file,
            team_id,
            policy,
        } => sign_probe(
            &input,
            &output,
            p12_file.as_deref(),
            p12_password_file.as_deref(),
            &team_id,
            policy.as_deref(),
        ),
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct PackageEntry {
    archive_path: String,
    kind: String,
    size: Option<u64>,
    evidence_file: Option<String>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct PackageReport {
    schema_version: u32,
    sha256: String,
    file_size: u64,
    /// Cryptographic integrity only; these do not imply Apple trust or acceptance.
    rsa_signature_verified: bool,
    cms_signature_verified: bool,
    entries: Vec<PackageEntry>,
}

fn new_output(output: &Path) -> Result<tempfile::TempDir> {
    ensure_output_absent(output)?;
    let parent = output
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    ensure!(
        parent.is_dir(),
        "output parent must already exist: {}",
        parent.display()
    );
    let parent = parent.canonicalize()?;
    tempfile::Builder::new()
        .prefix(".drt-macos-")
        .tempdir_in(parent)
        .context("creating isolated workspace")
}

fn promote(workspace: tempfile::TempDir, output: &Path) -> Result<()> {
    // Reserve the destination atomically. Plain rename can replace an empty
    // directory created by another process after a preflight existence check.
    fs::create_dir(output).context("reserving new evidence directory")?;
    for entry in fs::read_dir(workspace.path())? {
        let entry = entry?;
        fs::rename(entry.path(), output.join(entry.file_name()))
            .context("moving completed evidence")?;
    }
    Ok(())
}

fn ensure_output_absent(output: &Path) -> Result<()> {
    match fs::symlink_metadata(output) {
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
        Err(error) => Err(error).context("checking output path"),
        Ok(_) => bail!("output already exists: {}", output.display()),
    }
}

fn write_json(path: &Path, value: &impl Serialize) -> Result<()> {
    let mut file = File::create(path)?;
    serde_json::to_writer_pretty(&mut file, value)?;
    file.write_all(b"\n")?;
    file.sync_all()?;
    Ok(())
}

/// Preflight the untrusted header before the library allocates its TOC buffer.
fn checked_xar(input: &Path) -> Result<XarReader<File>> {
    const MAX_TOC: u64 = 16 * 1024 * 1024;
    let mut file = File::open(input)?;
    let mut header = [0u8; 28];
    file.read_exact(&mut header).context("reading XAR header")?;
    ensure!(&header[..4] == b"xar!", "input is not a flat XAR package");
    let header_size = u16::from_be_bytes(header[4..6].try_into()?);
    let version = u16::from_be_bytes(header[6..8].try_into()?);
    let compressed = u64::from_be_bytes(header[8..16].try_into()?);
    let uncompressed = u64::from_be_bytes(header[16..24].try_into()?);
    ensure!(header_size >= 28 && version == 1, "unsupported XAR header");
    ensure!(
        compressed <= MAX_TOC && uncompressed <= MAX_TOC,
        "XAR table of contents exceeds limit"
    );
    ensure!(
        u64::from(header_size)
            .checked_add(compressed)
            .is_some_and(|n| n <= file.metadata().map(|m| m.len()).unwrap_or(0)),
        "truncated XAR table of contents"
    );
    // Verify the actual decompressed length before invoking the library, whose
    // reader trusts the declared length when choosing its allocation capacity.
    file.seek(SeekFrom::Start(u64::from(header_size)))?;
    let mut decoder = flate2::read::ZlibDecoder::new((&mut file).take(compressed));
    let actual = std::io::copy(&mut (&mut decoder).take(MAX_TOC + 1), &mut std::io::sink())?;
    ensure!(
        actual == uncompressed,
        "XAR table of contents length mismatch"
    );
    file.rewind()?;
    let mut reader = XarReader::new(file).context("parsing XAR table of contents")?;
    // The library allocates checksum/signature buffers from untrusted XML.
    // Validate their lengths and heap ranges before invoking those readers.
    let toc = reader.table_of_contents();
    let checksum_id: u32 = apple_xar::format::XarChecksum::from(toc.checksum.style).into();
    ensure!(
        checksum_id == reader.header().checksum_algorithm_id,
        "XAR checksum algorithm mismatch"
    );
    let checksum_size = match checksum_id {
        1 => 20,
        2 => 16,
        3 => 32,
        4 => 64,
        _ => bail!("unsupported XAR TOC checksum algorithm"),
    };
    ensure!(
        toc.checksum.size == checksum_size,
        "XAR checksum size mismatch"
    );
    let heap_size = fs::metadata(input)?
        .len()
        .checked_sub(reader.heap_start_offset())
        .context("XAR heap starts outside the file")?;
    let in_heap =
        |offset: u64, size: u64| offset.checked_add(size).is_some_and(|end| end <= heap_size);
    ensure!(
        in_heap(toc.checksum.offset, toc.checksum.size),
        "XAR checksum lies outside the file"
    );
    for signature in toc.signatures() {
        ensure!(
            signature.size > 0
                && signature.size <= 1024 * 1024
                && in_heap(signature.offset, signature.size),
            "invalid XAR signature heap range"
        );
    }
    ensure!(
        reader.verify_table_of_contents_checksum()?,
        "XAR table of contents checksum mismatch"
    );
    Ok(reader)
}

/// Check the signed container and every archived payload checksum. Native
/// Gatekeeper acceptance and notarization remain separate checks.
pub fn package_is_signed(input: &Path) -> Result<bool> {
    use apple_xar::table_of_contents::ChecksumType;
    let mut reader = checked_xar(input)?;
    package::check_installer_streams(&mut reader)?;
    if !xar::verify_rsa_signature(&mut reader)? || !reader.verify_cms_signature()? {
        return Ok(false);
    }
    let (_, certificates) = reader
        .rsa_signature()?
        .context("missing package signature")?;
    let certificate = certificates.first().context("missing package signer")?;
    ensure!(
        certificate.apple_guess_profile() == Some(CertificateProfile::DeveloperIdInstaller)
            && certificate.chains_to_apple_root_ca(),
        "package signer is not an Apple Developer ID Installer"
    );
    if let Ok(team) = std::env::var("APPLE_TEAM_ID") {
        ensure!(
            certificate.apple_team_id().as_deref() == Some(team.as_str()),
            "package signer team does not match APPLE_TEAM_ID"
        );
    }
    let heap = reader.heap_start_offset();
    let mut file = File::open(input)?;
    let file_size = file.metadata()?.len();
    let mut buffer = vec![0u8; 1024 * 1024];
    for (_, entry) in reader.files()? {
        let Some(data) = entry.data else { continue };
        let offset = heap
            .checked_add(data.offset)
            .context("package data offset overflow")?;
        ensure!(
            offset
                .checked_add(data.length)
                .is_some_and(|end| end <= file_size),
            "truncated signed package payload"
        );
        let mut digest: Box<dyn digest::DynDigest> = match data.archived_checksum.style {
            ChecksumType::Sha1 => Box::<sha1::Sha1>::default(),
            ChecksumType::Sha256 => Box::<sha2::Sha256>::default(),
            ChecksumType::Sha512 => Box::<sha2::Sha512>::default(),
            _ => bail!("unsupported signed package payload checksum"),
        };
        file.seek(SeekFrom::Start(offset))?;
        let mut remaining = data.length;
        while remaining > 0 {
            let count = usize::try_from(remaining.min(buffer.len() as u64))?;
            file.read_exact(&mut buffer[..count])?;
            digest.update(&buffer[..count]);
            remaining -= count as u64;
        }
        ensure!(
            hex::encode(digest.finalize()).eq_ignore_ascii_case(&data.archived_checksum.checksum),
            "signed package payload checksum mismatch"
        );
    }
    Ok(true)
}

struct BoundedWriter<W> {
    inner: W,
    remaining: u64,
}

impl<W: Write> Write for BoundedWriter<W> {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        if bytes.len() as u64 > self.remaining {
            return Err(std::io::Error::other("package metadata exceeds limit"));
        }
        let n = self.inner.write(bytes)?;
        self.remaining -= n as u64;
        Ok(n)
    }
    fn flush(&mut self) -> std::io::Result<()> {
        self.inner.flush()
    }
}

fn inspect_package(input: &Path, expected: Option<&str>, output: &Path) -> Result<()> {
    let sha256 = crate::hash::hash_file(input)?.sha256;
    if let Some(expected) = expected {
        ensure!(
            sha256 == expected,
            "package SHA-256 does not match trusted input"
        );
    }
    let mut reader = checked_xar(input)?;
    let rsa_signature_verified = xar::verify_rsa_signature(&mut reader)
        .context("verifying package RSA checksum signature")?;
    let cms_signature_verified = reader
        .verify_cms_signature()
        .context("verifying package CMS signature")?;
    let workspace = new_output(output)?;
    let mut entries = Vec::new();
    for (index, (name, entry)) in reader.files()?.into_iter().enumerate() {
        let leaf = name.rsplit('/').next().unwrap_or("");
        let evidence_file = if matches!(leaf, "PackageInfo" | "Distribution" | "Bom" | "Scripts") {
            let extension = if leaf == "PackageInfo" || leaf == "Distribution" {
                "xml"
            } else {
                "bin"
            };
            let filename = format!("entry-{index:04}-{leaf}.{extension}");
            let file = File::create(workspace.path().join(&filename))?;
            let mut writer = BoundedWriter {
                inner: file,
                remaining: 64 * 1024 * 1024,
            };
            reader.write_file_data_decoded_from_file(&entry, &mut writer)?;
            Some(filename)
        } else {
            None
        };
        entries.push(PackageEntry {
            archive_path: name,
            kind: entry.file_type.to_string(),
            size: entry.data.as_ref().map(|data| data.size).or(entry.size),
            evidence_file,
        });
    }
    let report = PackageReport {
        schema_version: 1,
        sha256,
        file_size: fs::metadata(input)?.len(),
        rsa_signature_verified,
        cms_signature_verified,
        entries,
    };
    write_json(&workspace.path().join("package-report.json"), &report)?;
    promote(workspace, output)?;
    println!("Package baseline: {}", output.display());
    Ok(())
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct SigningPolicy {
    schema_version: u32,
    /// Empty string means the outer bundle; other keys are app-relative paths.
    entitlements: BTreeMap<String, PathBuf>,
}

fn validate_scope(scope: &str) -> Result<()> {
    ensure!(
        scope.is_empty()
            || Path::new(scope)
                .components()
                .all(|c| matches!(c, Component::Normal(_))),
        "entitlement scope must be app-relative: {scope}"
    );
    ensure!(
        !scope.contains('\\'),
        "backslashes are not valid scope separators"
    );
    Ok(())
}

fn apply_policy(settings: &mut SigningSettings<'_>, input: &Path, path: &Path) -> Result<()> {
    let policy: SigningPolicy =
        serde_json::from_slice(&fs::read(path)?).context("reading signing policy")?;
    ensure!(
        policy.schema_version == 1,
        "unsupported signing policy schema"
    );
    let root = input.canonicalize()?;
    for (scope, entitlements) in policy.entitlements {
        validate_scope(&scope)?;
        let target = root
            .join(&scope)
            .canonicalize()
            .with_context(|| format!("missing entitlement scope: {scope}"))?;
        ensure!(
            target.starts_with(&root),
            "entitlement scope escapes input bundle"
        );
        let entitlements = if entitlements.is_absolute() {
            entitlements
        } else {
            path.parent().unwrap_or(Path::new(".")).join(entitlements)
        };
        let xml = fs::read_to_string(entitlements).context("reading entitlement XML")?;
        settings.set_entitlements_xml(
            if scope.is_empty() {
                SettingsScope::Main
            } else {
                SettingsScope::Path(scope)
            },
            xml,
        )?;
    }
    Ok(())
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ProbeReport {
    schema_version: u32,
    artifact: String,
    team_id: String,
    certificate_role: String,
    verified_macho_files: Vec<String>,
    release_ready: bool,
}

fn verify_tree(path: &Path, root: &Path, binaries: &mut Vec<String>) -> Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    if metadata.file_type().is_symlink() {
        ensure!(
            path.canonicalize()?.starts_with(root),
            "bundle symlink escapes input: {}",
            path.display()
        );
        return Ok(());
    }
    if metadata.is_dir() {
        let mut entries = fs::read_dir(path)?.collect::<std::io::Result<Vec<_>>>()?;
        entries.sort_by_key(|e| e.file_name());
        for entry in entries {
            verify_tree(&entry.path(), root, binaries)?;
        }
    } else if metadata.is_file() {
        let mut file = File::open(path)?;
        let mut magic = [0u8; 4];
        if file.read(&mut magic)? == 4
            && matches!(
                magic,
                [0xfe, 0xed, 0xfa, 0xce]
                    | [0xce, 0xfa, 0xed, 0xfe]
                    | [0xfe, 0xed, 0xfa, 0xcf]
                    | [0xcf, 0xfa, 0xed, 0xfe]
                    | [0xca, 0xfe, 0xba, 0xbe]
                    | [0xbe, 0xba, 0xfe, 0xca]
                    | [0xca, 0xfe, 0xba, 0xbf]
                    | [0xbf, 0xba, 0xfe, 0xca]
            )
        {
            let data = fs::read(path)?;
            let problems = verify_macho_data(&data);
            ensure!(
                problems.is_empty(),
                "Mach-O digest/signature verification failed for {}: {problems:?}",
                path.display()
            );
            for macho in MachFile::parse(&data)?.iter_macho() {
                ensure!(
                    macho.code_signature()?.is_some(),
                    "missing Mach-O signature"
                );
            }
            binaries.push(path.strip_prefix(root)?.to_string_lossy().into_owned());
        }
    } else {
        bail!("unsupported special file in bundle: {}", path.display());
    }
    Ok(())
}

fn sign_probe(
    input: &Path,
    output: &Path,
    p12: Option<&Path>,
    password_file: Option<&Path>,
    team: &str,
    policy: Option<&Path>,
) -> Result<()> {
    let input = input.canonicalize().context("resolving input")?;
    let is_bundle = input.is_dir() && input.extension().is_some_and(|e| e == "app");
    let is_package = input.is_file() && input.extension().is_some_and(|e| e == "pkg");
    ensure!(
        is_bundle || is_package,
        "sign-probe accepts a .app directory or .pkg file"
    );
    ensure!(
        !is_bundle || policy.is_some(),
        "app signing requires --policy"
    );
    ensure!(
        !is_package || policy.is_none(),
        "installer signing does not accept an app policy"
    );
    let identity_variable = if is_bundle {
        "APPLE_CODESIGN_P12"
    } else {
        "APPLE_SIGN_P12"
    };
    let identity_path = p12
        .map(Path::to_path_buf)
        .or_else(|| std::env::var_os(identity_variable).map(PathBuf::from))
        .with_context(|| format!("set {identity_variable} or supply --p12-file"))?;
    let workspace = new_output(output)?;
    let actual_output = workspace.path().canonicalize()?;
    ensure!(
        !actual_output.starts_with(&input),
        "output workspace must be outside the input bundle"
    );
    // Preflight the whole tree without following external links before signing
    // traverses or copies it. Unsigned Mach-O content is expected at this stage.
    if is_bundle {
        validate_input_tree(&input, &input)?;
    } else {
        checked_xar(&input)?;
    }
    let password = Zeroizing::new(match password_file {
        Some(path) => fs::read_to_string(path).context("reading PKCS#12 password file")?,
        None => {
            let variable = if is_bundle {
                "APPLE_CODESIGN"
            } else {
                "APPLE_SIGN"
            };
            std::env::var(variable)
                .with_context(|| format!("set {variable} or supply --p12-password-file"))?
        }
    });
    let password = if password_file.is_some() {
        password.lines().next().unwrap_or("")
    } else {
        password.as_str()
    };
    let identity = Zeroizing::new(fs::read(identity_path).context("reading PKCS#12 identity")?);
    let (certificate, key) = parse_pfx_data(&identity, password)
        .context("opening PKCS#12 identity (check file format and password)")?;
    let role = if is_bundle {
        CertificateProfile::DeveloperIdApplication
    } else {
        CertificateProfile::DeveloperIdInstaller
    };
    ensure!(
        certificate.apple_guess_profile() == Some(role),
        "certificate has the wrong Developer ID role"
    );
    ensure!(
        certificate.time_constraints_valid(None),
        "certificate is outside its validity period"
    );
    ensure!(
        certificate.chains_to_apple_root_ca(),
        "certificate does not chain to a known Apple root"
    );
    ensure!(
        certificate.apple_team_id().as_deref() == Some(team),
        "certificate team does not match --team-id"
    );
    let mut settings = SigningSettings::default();
    settings.set_signing_key(&key, certificate);
    settings
        .chain_apple_certificates()
        .context("resolving Apple certificate chain")?;
    settings.set_team_id(team);
    settings.set_time_stamp_url("http://timestamp.apple.com/ts01")?;
    if is_bundle {
        settings.set_for_notarization(true);
        settings.set_code_signature_flags(SettingsScope::Main, CodeSignatureFlags::RUNTIME);
        apply_policy(&mut settings, &input, policy.expect("validated policy"))?;
    }
    let name = input.file_name().context("input has no file name")?;
    let artifact = workspace.path().join(name);
    UnifiedSigner::new(settings)
        .sign_path(&input, &artifact)
        .context("signing compatibility artifact")?;
    let mut binaries = Vec::new();
    if is_bundle {
        verify_tree(&artifact, &artifact.canonicalize()?, &mut binaries)?;
        ensure!(
            !binaries.is_empty(),
            "signed bundle contains no Mach-O binaries"
        );
    } else {
        xar::correct_rsa_signature(&artifact, &key)?;
        let mut reader = checked_xar(&artifact)?;
        ensure!(
            xar::verify_rsa_signature(&mut reader)?,
            "installer RSA signature is missing"
        );
        ensure!(
            reader.verify_cms_signature()?,
            "installer CMS signature is missing"
        );
    }
    let report = ProbeReport {
        schema_version: 1,
        artifact: name.to_string_lossy().into_owned(),
        team_id: team.to_owned(),
        certificate_role: role.to_string(),
        verified_macho_files: binaries,
        release_ready: false,
    };
    write_json(&workspace.path().join("signing-probe.json"), &report)?;
    promote(workspace, output)?;
    println!(
        "Signed compatibility artifact: {}",
        output.join(name).display()
    );
    println!("Native macOS validation is required; this artifact is not enrolled for release.");
    Ok(())
}

fn validate_input_tree(path: &Path, root: &Path) -> Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    if metadata.file_type().is_symlink() {
        let target = fs::read_link(path)?;
        ensure!(
            target.is_relative() && path.canonicalize()?.starts_with(root),
            "bundle contains an external or absolute symlink: {}",
            path.display()
        );
    } else if metadata.is_dir() {
        for entry in fs::read_dir(path)? {
            validate_input_tree(&entry?.path(), root)?;
        }
    } else {
        ensure!(
            metadata.is_file(),
            "bundle contains a special file: {}",
            path.display()
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use apple_codesign::macho_builder::MachOBuilder;
    use apple_xar::table_of_contents::ChecksumType;
    use flate2::{Compression, write::ZlibEncoder};
    use sha1::{Digest, Sha1};
    use std::os::unix::fs::{PermissionsExt, symlink};

    fn pkg(path: &Path, name: &str, content: &[u8]) {
        pkg_with_checksum(path, name, content, ChecksumType::Sha1);
    }

    fn pkg_with_checksum(path: &Path, name: &str, content: &[u8], checksum: ChecksumType) {
        let digest = hex::encode(Sha1::digest(content));
        let checksum_size = checksum.digest_data(b"").unwrap().len();
        let toc = format!(
            "<xar><toc><creation-time>2000-01-01T00:00:00</creation-time><checksum style=\"{checksum}\"><offset>0</offset><size>{checksum_size}</size></checksum><file id=\"1\"><name>{name}</name><type>file</type><data><offset>{checksum_size}</offset><length>{size}</length><size>{size}</size><encoding style=\"application/octet-stream\"/><archived-checksum style=\"sha1\">{digest}</archived-checksum><extracted-checksum style=\"sha1\">{digest}</extracted-checksum></data></file></toc></xar>",
            size = content.len()
        );
        let mut encoder = ZlibEncoder::new(Vec::new(), Compression::default());
        encoder.write_all(toc.as_bytes()).unwrap();
        let compressed = encoder.finish().unwrap();
        let mut file = File::create(path).unwrap();
        file.write_all(b"xar!").unwrap();
        file.write_all(&28u16.to_be_bytes()).unwrap();
        file.write_all(&1u16.to_be_bytes()).unwrap();
        file.write_all(&(compressed.len() as u64).to_be_bytes())
            .unwrap();
        file.write_all(&(toc.len() as u64).to_be_bytes()).unwrap();
        let checksum_id: u32 = apple_xar::format::XarChecksum::from(checksum).into();
        file.write_all(&checksum_id.to_be_bytes()).unwrap();
        file.write_all(&compressed).unwrap();
        file.write_all(&checksum.digest_data(&compressed).unwrap())
            .unwrap();
        file.write_all(content).unwrap();
    }

    const NATIVE_XAR: &[u8] =
        include_bytes!("../tests/fixtures/macos/apple-mainnet-11.6.2.xar-prefix");

    // Preserve all heap-relative offsets while replacing a SHA-1 fixture's TOC.
    // Recompute its checksum so tests distinguish RSA binding from TOC integrity.
    fn rewrite_native_toc(edit: impl FnOnce(String) -> String) -> Vec<u8> {
        let header_size = u16::from_be_bytes(NATIVE_XAR[4..6].try_into().unwrap()) as usize;
        let compressed_size = u64::from_be_bytes(NATIVE_XAR[8..16].try_into().unwrap()) as usize;
        let heap = &NATIVE_XAR[header_size + compressed_size..];
        let mut xml = String::new();
        flate2::read::ZlibDecoder::new(&NATIVE_XAR[header_size..header_size + compressed_size])
            .read_to_string(&mut xml)
            .unwrap();
        let xml = edit(xml);
        let mut encoder = ZlibEncoder::new(Vec::new(), Compression::default());
        encoder.write_all(xml.as_bytes()).unwrap();
        let compressed = encoder.finish().unwrap();
        let mut bytes = NATIVE_XAR[..header_size].to_vec();
        bytes[8..16].copy_from_slice(&(compressed.len() as u64).to_be_bytes());
        bytes[16..24].copy_from_slice(&(xml.len() as u64).to_be_bytes());
        bytes.extend(&compressed);
        bytes.extend(Sha1::digest(&compressed));
        bytes.extend(&heap[20..]);
        bytes
    }

    #[test]
    fn native_reference_verifies_both_signatures_and_rejects_tampering() {
        let temp = tempfile::tempdir().unwrap();
        let path = temp.path().join("native.xar-prefix");
        fs::write(&path, NATIVE_XAR).unwrap();
        // A valid signed TOC alone cannot make a truncated installer count as
        // a completed signed release on a later drt sign invocation.
        assert!(package_is_signed(&path).is_err());
        let mut reader = checked_xar(&path).unwrap();
        assert!(xar::verify_rsa_signature(&mut reader).unwrap());
        assert!(reader.verify_cms_signature().unwrap());
        let rsa_slot = reader
            .table_of_contents()
            .find_signature(apple_xar::table_of_contents::SignatureStyle::Rsa)
            .unwrap();
        let rsa_end = (reader.heap_start_offset() + rsa_slot.offset + rsa_slot.size) as usize;
        let cms_start = reader.heap_start_offset()
            + reader
                .table_of_contents()
                .find_signature(apple_xar::table_of_contents::SignatureStyle::Cms)
                .unwrap()
                .offset;

        let mut changed = NATIVE_XAR.to_vec();
        changed[rsa_end - 1] ^= 1;
        fs::write(&path, changed).unwrap();
        assert!(xar::verify_rsa_signature(&mut checked_xar(&path).unwrap()).is_err());

        let mut changed = NATIVE_XAR.to_vec();
        changed[cms_start as usize] ^= 1;
        fs::write(&path, changed).unwrap();
        let mut reader = checked_xar(&path).unwrap();
        assert!(xar::verify_rsa_signature(&mut reader).unwrap());
        assert!(reader.verify_cms_signature().is_err());

        let changed = rewrite_native_toc(|xml| {
            assert!(xml.contains("2026-11-07"));
            xml.replace("2026-11-07", "2026-11-08")
        });
        fs::write(&path, changed).unwrap();
        assert!(xar::verify_rsa_signature(&mut checked_xar(&path).unwrap()).is_err());

        let mut changed = NATIVE_XAR.to_vec();
        let heap = 28 + u64::from_be_bytes(changed[8..16].try_into().unwrap()) as usize;
        changed[heap] ^= 1;
        fs::write(&path, changed).unwrap();
        assert!(checked_xar(&path).is_err());
    }

    #[test]
    fn xar_signature_and_checksum_metadata_are_bounded_before_reading() {
        let temp = tempfile::tempdir().unwrap();
        let path = temp.path().join("invalid.xar-prefix");
        for (from, to) in [
            ("<size>256</size>", "<size>18446744073709551615</size>"),
            (
                "<offset>20</offset>",
                "<offset>18446744073709551615</offset>",
            ),
            ("<size>20</size>", "<size>18446744073709551615</size>"),
            ("<checksum style=\"sha1\">", "<checksum style=\"sha256\">"),
        ] {
            let changed = rewrite_native_toc(|xml| {
                assert!(xml.contains(from));
                xml.replacen(from, to, 1)
            });
            fs::write(&path, changed).unwrap();
            assert!(checked_xar(&path).is_err(), "accepted {from} -> {to}");
        }
    }

    #[test]
    fn package_rsa_correction_matches_independent_verifier_and_preserves_cms_and_payload() {
        let (certificate, key) = apple_codesign::create_self_signed_code_signing_certificate(
            x509_certificate::KeyAlgorithm::Rsa,
            CertificateProfile::DeveloperIdInstaller,
            "DRTTEST123",
            "DRT test",
            "US",
            chrono::Duration::hours(1),
        )
        .unwrap();
        let der = key.to_pkcs8_one_asymmetric_key_der();
        let private_key =
            apple_codesign::cryptography::InMemoryPrivateKey::from_pkcs8_der(&der).unwrap();
        let reference_dir = tempfile::tempdir().unwrap();
        let reference = reference_dir.path().join("native.xar-prefix");
        fs::write(&reference, NATIVE_XAR).unwrap();
        assert!(xar::correct_rsa_signature(&reference, &private_key).is_err());
        assert_eq!(fs::read(&reference).unwrap(), NATIVE_XAR);
        for (checksum, algorithm) in [
            (
                ChecksumType::Sha1,
                &ring::signature::RSA_PKCS1_2048_8192_SHA1_FOR_LEGACY_USE_ONLY,
            ),
            (
                ChecksumType::Sha256,
                &ring::signature::RSA_PKCS1_2048_8192_SHA256,
            ),
            (
                ChecksumType::Sha512,
                &ring::signature::RSA_PKCS1_2048_8192_SHA512,
            ),
        ] {
            let temp = tempfile::tempdir().unwrap();
            let input = temp.path().join("unsigned.pkg");
            let output = temp.path().join("signed.pkg");
            pkg_with_checksum(&input, "Payload", b"unchanged payload", checksum);
            apple_xar::signing::XarSigner::new(checked_xar(&input).unwrap())
                .sign(
                    &mut File::create(&output).unwrap(),
                    &key,
                    &certificate,
                    None,
                    std::iter::empty(),
                )
                .unwrap();
            let mut reader = checked_xar(&output).unwrap();
            // Reproduces the upstream signing bug before applying the correction.
            assert!(xar::verify_rsa_signature(&mut reader).is_err());
            assert!(reader.verify_cms_signature().unwrap());
            let before = fs::read(&output).unwrap();
            let slot = reader
                .table_of_contents()
                .find_signature(apple_xar::table_of_contents::SignatureStyle::Rsa)
                .unwrap();
            let start = (reader.heap_start_offset() + slot.offset) as usize;
            let end = start + slot.size as usize;
            drop(reader);
            xar::correct_rsa_signature(&output, &private_key).unwrap();
            let after = fs::read(&output).unwrap();
            assert_eq!(&before[..start], &after[..start]);
            assert_eq!(&before[end..], &after[end..]);
            let mut reader = checked_xar(&output).unwrap();
            assert!(xar::verify_rsa_signature(&mut reader).unwrap());
            assert!(reader.verify_cms_signature().unwrap());
            assert_eq!(
                reader.get_file_data_from_path("Payload").unwrap().unwrap(),
                b"unchanged payload"
            );
            let (signature, _) = reader.rsa_signature().unwrap().unwrap();
            let header = reader.header();
            let raw_toc = &after[header.size as usize
                ..(u64::from(header.size) + header.toc_length_compressed) as usize];
            ring::signature::UnparsedPublicKey::new(algorithm, certificate.public_key_data())
                .verify(raw_toc, &signature)
                .unwrap();
            assert!(
                ring::signature::UnparsedPublicKey::new(algorithm, certificate.public_key_data())
                    .verify(&reader.checksum().unwrap().1, &signature)
                    .is_err()
            );
        }
    }

    #[test]
    fn package_baseline_uses_safe_names_and_requires_the_trusted_hash() {
        let temp = tempfile::tempdir().unwrap();
        let input = temp.path().join("input.pkg");
        pkg(
            &input,
            "../../PackageInfo",
            b"<pkg-info identifier=\"test\"/>",
        );
        let output = temp.path().join("evidence");
        assert!(inspect_package(&input, Some(&"0".repeat(64)), &output).is_err());
        assert!(!output.exists());
        let sha = crate::hash::hash_file(&input).unwrap().sha256;
        inspect_package(&input, Some(&sha), &output).unwrap();
        let report: serde_json::Value =
            serde_json::from_slice(&fs::read(output.join("package-report.json")).unwrap()).unwrap();
        assert_eq!(report["sha256"], sha);
        assert_eq!(report["rsaSignatureVerified"], false);
        assert_eq!(report["cmsSignatureVerified"], false);
        assert_eq!(report["entries"][0]["size"], 29);
        assert_eq!(report["entries"][0]["archivePath"], "../../PackageInfo");
        let entry = report["entries"][0]["evidenceFile"].as_str().unwrap();
        assert!(!entry.contains('/'));
        assert_eq!(
            fs::read(output.join(entry)).unwrap(),
            b"<pkg-info identifier=\"test\"/>"
        );
        assert!(!temp.path().join("PackageInfo").exists());
        assert!(inspect_package(&input, Some(&sha), &output).is_err());
    }

    #[test]
    fn malformed_xar_headers_are_rejected_before_allocation() {
        let temp = tempfile::tempdir().unwrap();
        let input = temp.path().join("invalid.pkg");
        pkg(&input, "PackageInfo", b"x");
        let original = fs::read(&input).unwrap();
        for (offset, bytes) in [
            (4, 0u16.to_be_bytes().to_vec()),
            (16, u64::MAX.to_be_bytes().to_vec()),
            (16, 1u64.to_be_bytes().to_vec()),
        ] {
            let mut corrupt = original.clone();
            corrupt[offset..offset + bytes.len()].copy_from_slice(&bytes);
            fs::write(&input, corrupt).unwrap();
            assert!(checked_xar(&input).is_err());
        }
    }

    pub(super) fn bundle(root: &Path, name: &str, arm: bool) -> PathBuf {
        let app = root.join(format!("{name}.app"));
        fs::create_dir_all(app.join("Contents/MacOS")).unwrap();
        fs::write(app.join("Contents/Info.plist"), format!(
            "<?xml version=\"1.0\"?><plist version=\"1.0\"><dict><key>CFBundleExecutable</key><string>{name}</string><key>CFBundleIdentifier</key><string>org.daedalus.probe.{name}</string><key>CFBundlePackageType</key><string>APPL</string></dict></plist>"
        )).unwrap();
        let builder = if arm {
            MachOBuilder::new_aarch64(2)
        } else {
            MachOBuilder::new_x86_64(2)
        };
        let executable = app.join("Contents/MacOS").join(name);
        fs::write(&executable, builder.write_macho().unwrap()).unwrap();
        fs::set_permissions(&executable, fs::Permissions::from_mode(0o755)).unwrap();
        app
    }

    #[test]
    fn library_signs_nested_helpers_and_native_addons_without_mutating_input() {
        for arm in [false, true] {
            let temp = tempfile::tempdir().unwrap();
            let input = bundle(temp.path(), "Daedalus", arm);
            let frameworks = input.join("Contents/Frameworks");
            fs::create_dir(&frameworks).unwrap();
            bundle(&frameworks, "Helper", arm);
            let addons = input.join("Contents/Resources/app/node_modules/addon");
            fs::create_dir_all(&addons).unwrap();
            let builder = if arm {
                MachOBuilder::new_aarch64(6)
            } else {
                MachOBuilder::new_x86_64(6)
            };
            fs::write(addons.join("addon.node"), builder.write_macho().unwrap()).unwrap();
            symlink("addon.node", addons.join("current.node")).unwrap();
            let original = fs::read(input.join("Contents/MacOS/Daedalus")).unwrap();
            let output = temp.path().join("Signed.app");
            let (certificate, key) = apple_codesign::create_self_signed_code_signing_certificate(
                x509_certificate::KeyAlgorithm::Ecdsa(x509_certificate::EcdsaCurve::Secp256r1),
                CertificateProfile::DeveloperIdApplication,
                "DRTTEST123",
                "DRT test",
                "US",
                chrono::Duration::hours(1),
            )
            .unwrap();
            let mut settings = SigningSettings::default();
            settings.set_signing_key(&key, certificate);
            settings.set_code_signature_flags(SettingsScope::Main, CodeSignatureFlags::RUNTIME);
            UnifiedSigner::new(settings)
                .sign_path(&input, &output)
                .unwrap();
            let mut binaries = Vec::new();
            verify_tree(&output, &output, &mut binaries).unwrap();
            assert_eq!(binaries.len(), 3);
            assert!(binaries.iter().any(|p| p.ends_with("addon.node")));
            assert!(binaries.iter().any(|p| p.contains("Helper.app")));
            assert!(
                output
                    .join("Contents/_CodeSignature/CodeResources")
                    .is_file()
            );
            assert!(
                fs::symlink_metadata(
                    output.join("Contents/Resources/app/node_modules/addon/current.node")
                )
                .unwrap()
                .file_type()
                .is_symlink()
            );
            assert_eq!(
                fs::read(input.join("Contents/MacOS/Daedalus")).unwrap(),
                original
            );
            assert!(!input.join("Contents/_CodeSignature").exists());
        }
    }

    #[test]
    fn in_place_signing_seals_generated_resource_template_signatures() {
        use base64::Engine;
        for arm in [false, true] {
            let temp = tempfile::tempdir().unwrap();
            let app = bundle(temp.path(), "Daedalus", arm);
            let relative = "Contents/Resources/app/node_modules/node-hid/hidapi/testgui/TestGUI.app.in/Contents";
            let template = app.join(relative);
            fs::create_dir_all(&template).unwrap();
            fs::write(template.join("Info.plist"), b"<?xml version=\"1.0\"?><plist version=\"1.0\"><dict><key>CFBundleIdentifier</key><string>org.daedalus.template</string><key>CFBundlePackageType</key><string>APPL</string></dict></plist>").unwrap();
            let resource_key = format!(
                "{}/_CodeSignature/CodeResources",
                relative.strip_prefix("Contents/").unwrap()
            );
            let output = temp.path().join("Separate.app");
            UnifiedSigner::new(SigningSettings::default())
                .sign_path(&app, &output)
                .unwrap();
            let old_seal =
                fs::read_to_string(output.join("Contents/_CodeSignature/CodeResources")).unwrap();
            assert!(!old_seal.contains(&resource_key));
            assert!(
                output
                    .join(relative)
                    .join("_CodeSignature/CodeResources")
                    .is_file()
            );
            let (certificate, key) = apple_codesign::create_self_signed_code_signing_certificate(
                x509_certificate::KeyAlgorithm::Ecdsa(x509_certificate::EcdsaCurve::Secp256r1),
                CertificateProfile::DeveloperIdApplication,
                "DRTTEST123",
                "DRT test",
                "US",
                chrono::Duration::hours(1),
            )
            .unwrap();
            let mut settings = SigningSettings::default();
            settings.set_signing_key(&key, certificate);
            UnifiedSigner::new(settings)
                .sign_path_in_place(&app)
                .unwrap();
            let seal =
                fs::read_to_string(app.join("Contents/_CodeSignature/CodeResources")).unwrap();
            assert!(seal.contains(&resource_key));
            let nested = fs::read(template.join("_CodeSignature/CodeResources")).unwrap();
            let digest =
                base64::engine::general_purpose::STANDARD.encode(sha2::Sha256::digest(&nested));
            assert!(seal.contains(&digest));
            let mut binaries = Vec::new();
            verify_tree(&app, &app, &mut binaries).unwrap();
        }
    }

    #[test]
    fn external_links_and_traversing_entitlement_scopes_are_rejected() {
        let temp = tempfile::tempdir().unwrap();
        let app = bundle(temp.path(), "Daedalus", true);
        symlink("/etc/passwd", app.join("Contents/external")).unwrap();
        assert!(validate_input_tree(&app, &app).is_err());
        for invalid in ["../other", "/tmp", "a/../b", "a\\b"] {
            assert!(validate_scope(invalid).is_err());
        }
        for valid in ["", "Contents/Frameworks/Helper.app"] {
            validate_scope(valid).unwrap();
        }
    }

    #[test]
    fn signing_probe_cannot_enter_normal_release_discovery() {
        let temp = tempfile::tempdir().unwrap();
        fs::write(temp.path().join("version"), "11.6.2").unwrap();
        fs::write(temp.path().join("daedalus-aarch64-darwin.pkg"), b"probe").unwrap();
        fs::write(temp.path().join("signing-probe.json"), b"{}").unwrap();
        let error = crate::installers::InstallerDir::load(temp.path())
            .err()
            .unwrap();
        assert!(error.to_string().contains("not a release directory"));
    }

    #[test]
    fn output_reservation_rejects_dangling_links_and_concurrent_directories() {
        let temp = tempfile::tempdir().unwrap();
        let output = temp.path().join("output");
        symlink("missing", &output).unwrap();
        assert!(new_output(&output).is_err());
        fs::remove_file(&output).unwrap();
        let workspace = new_output(&output).unwrap();
        fs::write(workspace.path().join("artifact"), b"new").unwrap();
        fs::create_dir(&output).unwrap();
        fs::write(output.join("existing"), b"keep").unwrap();
        assert!(promote(workspace, &output).is_err());
        assert_eq!(fs::read(output.join("existing")).unwrap(), b"keep");
        assert!(!output.join("artifact").exists());
    }
}
