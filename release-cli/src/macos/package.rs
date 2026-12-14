//! Preserve native Installer metadata/scripts while replacing the signed payload.
use super::{BoundedWriter, checked_xar, cpio};
use anyhow::{Context, Result, ensure};
use flate2::{Compression, read::GzDecoder, write::GzEncoder};
use quick_xml::{Reader, Writer, events::Event};
use std::{
    collections::BTreeSet,
    fs::{self, File},
    io::Read,
    path::{Path, PathBuf},
    process::Command,
};

struct DigestWriter {
    file: File,
    digest: Box<dyn digest::DynDigest>,
}
impl std::io::Write for DigestWriter {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        let count = self.file.write(bytes)?;
        self.digest.update(&bytes[..count]);
        Ok(count)
    }
    fn flush(&mut self) -> std::io::Result<()> {
        std::io::Write::flush(&mut self.file)
    }
}

pub(super) struct Template {
    pub archive: PathBuf,
    pub payload_root: PathBuf,
    pub app: PathBuf,
    component: PathBuf,
    payload: cpio::Payload,
}

fn command(command: &mut Command) -> Result<()> {
    let output = command.output().context("running package tool")?;
    ensure!(
        output.status.success(),
        "package tool failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(())
}

pub(super) fn extract(input: &Path, workspace: &Path) -> Result<Template> {
    let archive = workspace.join("archive");
    fs::create_dir(&archive)?;
    let mut reader = checked_xar(input)?;
    let heap_size = fs::metadata(input)?.len() - reader.heap_start_offset();
    let mut seen = BTreeSet::new();
    let mut payloads = Vec::new();
    let mut total = 0u64;
    for (name, entry) in reader.files()? {
        let relative = cpio::relative(&name)?;
        ensure!(!relative.as_os_str().is_empty(), "empty XAR path");
        ensure!(
            seen.insert(relative.to_string_lossy().to_lowercase()),
            "duplicate XAR path"
        );
        let path = archive.join(&relative);
        match entry.file_type.to_string().as_str() {
            "directory" => fs::create_dir_all(&path)?,
            "file" => {
                let data = entry.data.as_ref().context("XAR file has no data")?;
                ensure!(
                    data.offset
                        .checked_add(data.length)
                        .is_some_and(|n| n <= heap_size),
                    "XAR file outside heap"
                );
                ensure!(data.size <= 16 * 1024 * 1024 * 1024, "XAR entry too large");
                total = total.checked_add(data.size).context("XAR size overflow")?;
                ensure!(total <= 32 * 1024 * 1024 * 1024, "XAR archive too large");
                fs::create_dir_all(path.parent().context("XAR parent missing")?)?;
                let file = File::options().write(true).create_new(true).open(&path)?;
                let digest: Box<dyn digest::DynDigest> = match data.extracted_checksum.style {
                    apple_xar::table_of_contents::ChecksumType::Sha1 => {
                        Box::<sha1::Sha1>::default()
                    }
                    apple_xar::table_of_contents::ChecksumType::Sha256 => {
                        Box::<sha2::Sha256>::default()
                    }
                    apple_xar::table_of_contents::ChecksumType::Sha512 => {
                        Box::<sha2::Sha512>::default()
                    }
                    _ => anyhow::bail!("unsupported XAR extracted checksum algorithm"),
                };
                let mut writer = BoundedWriter {
                    inner: DigestWriter { file, digest },
                    remaining: data.size,
                };
                reader.write_file_data_decoded_from_file(&entry, &mut writer)?;
                ensure!(writer.remaining == 0, "XAR extracted size mismatch");
                ensure!(
                    hex::encode(writer.inner.digest.finalize())
                        .eq_ignore_ascii_case(&data.extracted_checksum.checksum),
                    "XAR extracted checksum mismatch"
                );
                if relative.file_name().is_some_and(|n| n == "Payload") {
                    payloads.push(relative);
                }
            }
            _ => anyhow::bail!("unsupported XAR entry type"),
        }
    }
    ensure!(
        payloads.len() == 1,
        "expected exactly one standalone component Payload; Pilot is not supported yet"
    );
    let component = payloads
        .remove(0)
        .parent()
        .unwrap_or(Path::new(""))
        .to_owned();
    ensure!(
        archive.join(&component).join("PackageInfo").is_file(),
        "component PackageInfo is missing"
    );
    let payload_path = archive.join(&component).join("Payload");
    let mut magic = [0; 6];
    File::open(&payload_path)?.read_exact(&mut magic)?;
    let payload_root = workspace.join("payload");
    let payload = if magic[..2] == [0x1f, 0x8b] {
        cpio::extract(GzDecoder::new(File::open(&payload_path)?), &payload_root)?
    } else {
        cpio::extract(File::open(&payload_path)?, &payload_root)?
    };
    let mut apps = Vec::new();
    top_apps(&payload_root, &mut apps)?;
    ensure!(
        apps.len() == 1,
        "expected one complete standalone application; Pilot requires a separate signing proof"
    );
    Ok(Template {
        archive,
        payload_root,
        app: apps.remove(0),
        component,
        payload,
    })
}

fn top_apps(path: &Path, apps: &mut Vec<PathBuf>) -> Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    if !metadata.is_dir() {
        return Ok(());
    }
    if path.extension().is_some_and(|e| e == "app") {
        apps.push(path.to_owned());
    } else {
        for entry in fs::read_dir(path)? {
            top_apps(&entry?.path(), apps)?;
        }
    }
    Ok(())
}

/// Preserve all unrelated XML events and attributes; change only payload sizes.
fn update_xml(path: &Path, count: u64, bytes: u64, distribution: bool) -> Result<()> {
    let data = fs::read(path)?;
    ensure!(
        data.len() <= 16 * 1024 * 1024,
        "Installer XML exceeds limit"
    );
    let mut reader = Reader::from_reader(&data[..]);
    let mut writer = Writer::new(Vec::new());
    let mut updated = 0;
    loop {
        let event = reader.read_event()?;
        let event = match event {
            Event::Start(ref element) | Event::Empty(ref element)
                if (!distribution && element.name().as_ref() == "payload")
                    || (distribution && element.name().as_ref() == "pkg-ref") =>
            {
                let attributes = element
                    .attributes()
                    .collect::<std::result::Result<Vec<_>, _>>()?;
                let mut element = element.to_owned();
                element.clear_attributes();
                let kbytes = bytes.div_ceil(1024).to_string();
                let count = count.to_string();
                for attribute in &attributes {
                    if attribute.key.as_ref() == "installKBytes" {
                        element.push_attribute(("installKBytes", kbytes.as_str()));
                    } else if !distribution && attribute.key.as_ref() == "numberOfFiles" {
                        element.push_attribute(("numberOfFiles", count.as_str()));
                    } else {
                        element.push_attribute(attribute.clone());
                    }
                }
                if !distribution {
                    if !attributes.iter().any(|a| a.key.as_ref() == "installKBytes") {
                        element.push_attribute(("installKBytes", kbytes.as_str()));
                    }
                    if !attributes.iter().any(|a| a.key.as_ref() == "numberOfFiles") {
                        element.push_attribute(("numberOfFiles", count.as_str()));
                    }
                }
                updated += 1;
                if matches!(event, Event::Empty(_)) {
                    Event::Empty(element)
                } else {
                    Event::Start(element)
                }
            }
            other => other.into_owned(),
        };
        if matches!(event, Event::Eof) {
            break;
        }
        writer.write_event(event)?;
    }
    ensure!(
        distribution || updated == 1,
        "expected one PackageInfo payload element"
    );
    fs::write(path, writer.into_inner())?;
    Ok(())
}

impl Template {
    pub(super) fn rebuild(&self, output: &Path) -> Result<()> {
        cpio::restore_modes(&self.payload_root, &self.payload)?;
        let component = self.archive.join(&self.component);
        let mut encoder = GzEncoder::new(
            File::create(component.join("Payload"))?,
            Compression::default(),
        );
        let (count, bytes) = cpio::write(&self.payload_root, &self.payload, &mut encoder)?;
        encoder.finish()?.sync_all()?;
        // mkbom describes the exact signed tree, without following symlinks.
        command(
            Command::new("mkbom")
                .arg("-u")
                .arg(self.payload.owner.0.to_string())
                .arg("-g")
                .arg(self.payload.owner.1.to_string())
                .arg(&self.payload_root)
                .arg(component.join("Bom")),
        )?;
        update_xml(&component.join("PackageInfo"), count, bytes, false)?;
        if self.archive.join("Distribution").is_file() {
            update_xml(&self.archive.join("Distribution"), count, bytes, true)?;
        }
        assemble(&self.archive, output)?;
        checked_xar(output)?;
        Ok(())
    }
}

fn assemble(root: &Path, output: &Path) -> Result<()> {
    let mut children = fs::read_dir(root)?.collect::<std::io::Result<Vec<_>>>()?;
    children.sort_by_key(|e| e.file_name());
    ensure!(!children.is_empty(), "empty package archive");
    command(
        Command::new("bsdtar")
            .args([
                "--format=xar",
                // PackageKit reads Payload/Scripts as gzip cpio streams from
                // the heap. A second compression layer breaks BOMCopier even
                // though generic xar/pkgutil extraction can decode it.
                "--options=xar:compression=none",
                "--uid",
                "0",
                "--gid",
                "0",
                "--uname",
                "root",
                "--gname",
                "wheel",
                "-cf",
            ])
            .arg(output)
            .arg("-C")
            .arg(root)
            .arg("--")
            .args(children.iter().map(|e| e.file_name())),
    )
}

pub(super) fn check_installer_streams(
    reader: &mut apple_xar::reader::XarReader<File>,
) -> Result<()> {
    for (name, entry) in reader.files()? {
        if matches!(name.rsplit('/').next(), Some("Payload" | "Scripts")) {
            let data = entry.data.context("Installer stream has no XAR data")?;
            ensure!(
                data.encoding.style == "application/octet-stream" && data.length == data.size,
                "Installer {name} has extra XAR compression, which native PackageKit cannot extract; rebuild and sign in a new release directory"
            );
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn installer_cpio_streams_are_stored_directly_in_the_xar_heap() {
        use std::io::{Seek, SeekFrom};
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("archive");
        fs::create_dir(&root).unwrap();
        let scripts = temp.path().join("scripts");
        fs::create_dir(&scripts).unwrap();
        fs::write(scripts.join("preinstall"), b"#!/bin/sh\nexit 0\n").unwrap();
        let metadata = cpio::Payload {
            owner: (0, 0),
            mtimes: Default::default(),
            modes: Default::default(),
        };
        let mut gzip = GzEncoder::new(Vec::new(), Compression::default());
        cpio::write(&scripts, &metadata, &mut gzip).unwrap();
        let compressed = gzip.finish().unwrap();
        for name in ["Scripts", "Payload"] {
            fs::write(root.join(name), &compressed).unwrap();
        }
        let output = temp.path().join("native.pkg");
        assemble(&root, &output).unwrap();
        let mut reader = checked_xar(&output).unwrap();
        check_installer_streams(&mut reader).unwrap();
        let heap = reader.heap_start_offset();
        let mut file = File::open(&output).unwrap();
        for (_, entry) in reader.files().unwrap() {
            let data = entry.data.unwrap();
            file.seek(SeekFrom::Start(heap + data.offset)).unwrap();
            let mut bytes = vec![0; data.length as usize];
            file.read_exact(&mut bytes).unwrap();
            assert_eq!(bytes, compressed);
        }
        let broken = temp.path().join("broken.pkg");
        command(
            Command::new("bsdtar")
                .args(["--format=xar", "-cf"])
                .arg(&broken)
                .arg("-C")
                .arg(&root)
                .args(["Scripts", "Payload"]),
        )
        .unwrap();
        let error = check_installer_streams(&mut checked_xar(&broken).unwrap()).unwrap_err();
        assert!(error.to_string().contains("extra XAR compression"));
        // Generic extraction still works; that alone is not Installer acceptance.
        let mut generic = checked_xar(&broken).unwrap();
        for (_, entry) in generic.files().unwrap() {
            let mut bytes = Vec::new();
            generic
                .write_file_data_decoded_from_file(&entry, &mut bytes)
                .unwrap();
            assert_eq!(bytes, compressed);
        }
    }
    #[test]
    fn preserves_native_template_scripts_and_metadata_and_rebuilds_inventory() {
        let temp = tempfile::tempdir().unwrap();
        let archive = temp.path().join("native");
        fs::create_dir(&archive).unwrap();
        let component = archive.join("Daedalus.pkg");
        fs::create_dir(&component).unwrap();
        fs::write(archive.join("Distribution"), b"<installer-gui-script minSpecVersion=\"1\"><allowed-os-versions><os-version min=\"13.0\"/></allowed-os-versions><pkg-ref id=\"org.Daedalus\" installKBytes=\"0\">#Daedalus.pkg</pkg-ref></installer-gui-script>").unwrap();
        fs::write(component.join("PackageInfo"), b"<pkg-info identifier=\"org.Daedalus\" version=\"0\" install-location=\"/Applications\"><payload installKBytes=\"0\" numberOfFiles=\"0\"/><scripts><preinstall file=\"./preinstall\"/></scripts></pkg-info>").unwrap();
        fs::write(
            component.join("Scripts"),
            b"opaque script archive, never executed",
        )
        .unwrap();
        let payload = temp.path().join("original");
        fs::create_dir_all(payload.join("Daedalus.app/Contents/empty")).unwrap();
        fs::write(payload.join("Daedalus.app/Contents/main"), b"unsigned").unwrap();
        use std::os::unix::fs::{PermissionsExt, symlink};
        fs::set_permissions(
            payload.join("Daedalus.app/Contents/main"),
            fs::Permissions::from_mode(0o444),
        )
        .unwrap();
        fs::write(
            payload.join("Daedalus.app/Contents/.hidden"),
            b"hidden payload",
        )
        .unwrap();
        fs::write(
            payload.join("Daedalus.app/Contents/with spaces"),
            b"link target",
        )
        .unwrap();
        symlink("with spaces", payload.join("Daedalus.app/Contents/link")).unwrap();
        let metadata = cpio::Payload {
            owner: (0, 0),
            mtimes: Default::default(),
            modes: Default::default(),
        };
        let mut gzip = GzEncoder::new(
            File::create(component.join("Payload")).unwrap(),
            Compression::default(),
        );
        cpio::write(&payload, &metadata, &mut gzip).unwrap();
        gzip.finish().unwrap();
        fs::write(component.join("Bom"), b"old").unwrap();
        let input = temp.path().join("unsigned.pkg");
        assemble(&archive, &input).unwrap();
        let workspace = temp.path().join("work");
        fs::create_dir(&workspace).unwrap();
        let template = extract(&input, &workspace).unwrap();
        fs::write(
            template.app.join("Contents/main"),
            b"signed, larger application content",
        )
        .unwrap();
        let output = temp.path().join("rebuilt.pkg");
        template.rebuild(&output).unwrap();
        let mut reader = checked_xar(&output).unwrap();
        let mut contents = BTreeMap::new();
        for (name, entry) in reader.files().unwrap() {
            if entry.data.is_some() {
                let mut bytes = Vec::new();
                reader
                    .write_file_data_decoded_from_file(&entry, &mut bytes)
                    .unwrap();
                contents.insert(name, bytes);
            }
        }
        assert_eq!(
            contents["Daedalus.pkg/Scripts"],
            b"opaque script archive, never executed"
        );
        let xml = String::from_utf8(contents["Distribution"].clone()).unwrap();
        assert!(xml.contains("min=\"13.0\""));
        assert!(xml.contains("installKBytes=\"1\""));
        let xml = String::from_utf8(contents["Daedalus.pkg/PackageInfo"].clone()).unwrap();
        assert!(xml.contains("identifier=\"org.Daedalus\""));
        assert!(xml.contains("preinstall"));
        assert!(contents["Daedalus.pkg/Bom"].starts_with(b"BOMStore"));
        let list = Command::new("lsbom")
            .arg(template.archive.join("Daedalus.pkg/Bom"))
            .output()
            .unwrap();
        assert!(list.status.success());
        assert!(String::from_utf8_lossy(&list.stdout).contains("Contents/main"));
        let list = String::from_utf8(list.stdout).unwrap();
        assert!(list.contains("Contents/.hidden"));
        assert!(list.contains("with spaces"));
        assert_eq!(
            list.lines()
                .find(|line| line.contains("Contents/link\t"))
                .unwrap()
                .split('\t')
                .nth(5),
            Some("with spaces")
        );
        assert_eq!(
            fs::metadata(template.app.join("Contents/main"))
                .unwrap()
                .permissions()
                .mode()
                & 0o777,
            0o444
        );
        let independent = Command::new("bsdtar")
            .arg("-tf")
            .arg(output)
            .output()
            .unwrap();
        assert!(independent.status.success());
    }

    #[test]
    fn signed_app_survives_package_rebuild_outer_signing_and_mock_notarization() {
        use super::super::{notary, xar};
        use apple_codesign::{CertificateProfile, SigningSettings, UnifiedSigner};
        for arm in [false, true] {
            let temp = tempfile::tempdir().unwrap();
            let native = temp.path().join("native");
            fs::create_dir(&native).unwrap();
            let component = native.join("Daedalus.pkg");
            fs::create_dir(&component).unwrap();
            fs::write(component.join("PackageInfo"), b"<pkg-info identifier=\"org.Daedalus.pkg\" version=\"0\" install-location=\"/Applications\"><payload/><scripts><preinstall file=\"./preinstall\"/></scripts></pkg-info>").unwrap();
            fs::write(component.join("Scripts"), b"opaque original scripts").unwrap();
            fs::write(component.join("Bom"), b"original Bom").unwrap();
            let payload_root = temp.path().join("payload-source");
            fs::create_dir(&payload_root).unwrap();
            let app = crate::macos::tests::bundle(&payload_root, "Daedalus", arm);
            fs::create_dir(app.join("Contents/Frameworks")).unwrap();
            crate::macos::tests::bundle(&app.join("Contents/Frameworks"), "Helper", arm);
            let metadata = cpio::Payload {
                owner: (0, 0),
                mtimes: Default::default(),
                modes: Default::default(),
            };
            let mut gzip = GzEncoder::new(
                File::create(component.join("Payload")).unwrap(),
                Compression::default(),
            );
            cpio::write(&payload_root, &metadata, &mut gzip).unwrap();
            gzip.finish().unwrap();
            let input = temp.path().join("unsigned.pkg");
            assemble(&native, &input).unwrap();
            let original = crate::hash::hash_file(&input).unwrap().sha256;
            let work = temp.path().join("work");
            fs::create_dir(&work).unwrap();
            let template = extract(&input, &work).unwrap();
            let (cert, key) = apple_codesign::create_self_signed_code_signing_certificate(
                x509_certificate::KeyAlgorithm::Rsa,
                CertificateProfile::DeveloperIdApplication,
                "DRTTEST123",
                "DRT test",
                "US",
                chrono::Duration::hours(1),
            )
            .unwrap();
            let mut settings = SigningSettings::default();
            settings.set_signing_key(&key, cert);
            settings.set_for_notarization(true);
            UnifiedSigner::new(settings)
                .sign_path_in_place(&template.app)
                .unwrap();
            let built = work.join("built.pkg");
            template.rebuild(&built).unwrap();
            let (cert, key) = apple_codesign::create_self_signed_code_signing_certificate(
                x509_certificate::KeyAlgorithm::Rsa,
                CertificateProfile::DeveloperIdInstaller,
                "DRTTEST123",
                "DRT test",
                "US",
                chrono::Duration::hours(1),
            )
            .unwrap();
            let signed = work.join("signed.pkg");
            apple_xar::signing::XarSigner::new(checked_xar(&built).unwrap())
                .sign(
                    &mut File::create(&signed).unwrap(),
                    &key,
                    &cert,
                    None,
                    std::iter::empty(),
                )
                .unwrap();
            let private = apple_codesign::cryptography::InMemoryPrivateKey::from_pkcs8_der(
                key.to_pkcs8_one_asymmetric_key_der(),
            )
            .unwrap();
            xar::correct_rsa_signature(&signed, &private).unwrap();
            let mut reader = checked_xar(&signed).unwrap();
            assert!(xar::verify_rsa_signature(&mut reader).unwrap());
            assert!(reader.verify_cms_signature().unwrap());
            struct Mock {
                hash: String,
            }
            impl notary::Service for Mock {
                fn submit(
                    &self,
                    _: &Path,
                    record_id: &mut dyn FnMut(&str) -> Result<()>,
                ) -> Result<String> {
                    let id = "12345678-1234-1234-1234-123456789abc";
                    record_id(id)?;
                    Ok(id.into())
                }
                fn wait(&self, _: &str) -> Result<bool> {
                    Ok(true)
                }
                fn log(&self, id: &str) -> Result<serde_json::Value> {
                    Ok(serde_json::json!({"jobId":id,"sha256":self.hash,"status":"Accepted"}))
                }
                fn ticket(&self, _: &Path) -> Result<Vec<u8>> {
                    Ok(b"test-only ticket, not an Apple acceptance proof".to_vec())
                }
            }
            let service = Mock {
                hash: crate::hash::hash_file(&signed).unwrap().sha256,
            };
            let final_path = notary::finish(&work, &signed, &service, None).unwrap();
            assert!(notary::has_ticket(&final_path).unwrap());
            let verification = temp.path().join("verification");
            fs::create_dir(&verification).unwrap();
            let final_template = extract(&final_path, &verification).unwrap();
            let mut binaries = Vec::new();
            crate::macos::verify_tree(
                &final_template.app,
                &final_template.app.canonicalize().unwrap(),
                &mut binaries,
            )
            .unwrap();
            assert_eq!(binaries.len(), 2);
            assert_eq!(
                fs::read(final_template.archive.join("Daedalus.pkg/Scripts")).unwrap(),
                b"opaque original scripts"
            );
            assert!(
                final_template
                    .app
                    .join("Contents/_CodeSignature/CodeResources")
                    .is_file()
            );
            assert_eq!(crate::hash::hash_file(&input).unwrap().sha256, original);
        }
    }
    use std::collections::BTreeMap;
}
