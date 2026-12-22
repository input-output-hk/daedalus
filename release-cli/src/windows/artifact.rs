//! Microsoft Artifact Signing backend: the jsign invocation and the
//! verification that decides whether a file carries our signature.
//!
//! Verification does not trust anything inside the file. The signer is the
//! certificate the PKCS#7 SignerInfo names, the signature, the Authenticode
//! digest over the file and the chain to the configured roots are checked by
//! OpenSSL, and the RFC 3161 timestamp token is verified against its own roots
//! and bound to the signature. The certificate chain is checked as of the
//! timestamp, because Artifact Signing certificates expire within days.
use super::{ArtifactArgs, TOKEN_ENV, TOKEN_RESOURCE, checked};
use anyhow::{Context, Result, bail, ensure};
use sha2::{Digest, Sha256};
use std::io::{Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};
use std::process::Command;

/// Validated Artifact Signing settings.
#[derive(Debug)]
pub(super) struct ArtifactConfig {
    pub endpoint: String,
    pub alias: String,
    pub jar: PathBuf,
    pub java: PathBuf,
    pub az: PathBuf,
    /// Expected signer subject, normalised.
    pub subject: String,
    pub ca_file: PathBuf,
    pub tsa_ca_file: PathBuf,
}

fn present(value: &Option<String>) -> Option<&str> {
    value.as_deref().map(str::trim).filter(|v| !v.is_empty())
}

fn present_path(value: &Option<PathBuf>) -> Option<&Path> {
    value.as_deref().filter(|p| !p.as_os_str().is_empty())
}

/// Accept `<name>.codesigning.azure.net`, optionally prefixed with `https://`.
/// The access token is sent to this host, so nothing else is allowed.
fn endpoint_host(value: &str) -> Result<String> {
    let host = value.strip_prefix("https://").unwrap_or(value);
    let label = host.strip_suffix(".codesigning.azure.net");
    ensure!(
        label.is_some_and(|label| !label.is_empty()
            && label
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')),
        "WIN_ARTIFACT_ENDPOINT must be <region>.codesigning.azure.net"
    );
    Ok(host.to_owned())
}

/// Reduce a distinguished name to a comparable form without depending on how
/// any OpenSSL version prints it: split on unescaped commas, trim, upper-case
/// the attribute types, and sort. Values are compared exactly.
pub(super) fn normalise_subject(subject: &str) -> Result<String> {
    let mut parts = Vec::new();
    let mut current = String::new();
    let mut escaped = false;
    for character in subject.chars().chain(std::iter::once(',')) {
        if escaped {
            current.push(character);
            escaped = false;
        } else if character == '\\' {
            current.push(character);
            escaped = true;
        } else if character == ',' {
            if !current.trim().is_empty() {
                let (key, value) = current
                    .split_once('=')
                    .with_context(|| format!("subject component without '=': {current}"))?;
                let (key, value) = (key.trim(), value.trim());
                ensure!(
                    !key.is_empty() && !value.is_empty(),
                    "empty subject component: {current}"
                );
                parts.push(format!("{}={value}", key.to_ascii_uppercase()));
            }
            current.clear();
        } else {
            current.push(character);
        }
    }
    ensure!(!parts.is_empty(), "subject is empty");
    parts.sort();
    Ok(parts.join(","))
}

impl ArtifactArgs {
    /// Check every setting and tool without contacting Azure.
    pub(super) fn resolve(&self, ca_file: Option<&Path>) -> Result<ArtifactConfig> {
        let endpoint = present(&self.artifact_endpoint);
        let account = present(&self.artifact_account);
        let profile = present(&self.artifact_profile);
        let subject = present(&self.artifact_subject);
        let jar = present_path(&self.jsign_jar);
        let ca_file = ca_file.filter(|p| !p.as_os_str().is_empty());
        let or_default = |tool: &Path, default: &str| {
            if tool.as_os_str().is_empty() {
                PathBuf::from(default)
            } else {
                tool.to_path_buf()
            }
        };
        let (java, az) = (or_default(&self.java, "java"), or_default(&self.az, "az"));
        let missing: Vec<&str> = [
            ("WIN_ARTIFACT_ENDPOINT", endpoint.is_some()),
            ("WIN_ARTIFACT_ACCOUNT", account.is_some()),
            ("WIN_ARTIFACT_PROFILE", profile.is_some()),
            ("WIN_ARTIFACT_SUBJECT", subject.is_some()),
            ("WIN_JSIGN_JAR", jar.is_some()),
            ("WIN_SIGN_CA_FILE", ca_file.is_some()),
        ]
        .into_iter()
        .filter(|(_, set)| !set)
        .map(|(name, _)| name)
        .collect();
        ensure!(
            missing.is_empty(),
            "Artifact Signing is selected but these settings are missing: {}",
            missing.join(", ")
        );
        let (Some(endpoint), Some(account), Some(profile), Some(subject), Some(jar), Some(ca_file)) =
            (endpoint, account, profile, subject, jar, ca_file)
        else {
            unreachable!("missing settings were reported above");
        };
        let endpoint = endpoint_host(endpoint)?;
        ensure!(
            !account.contains('/') && !profile.contains('/'),
            "WIN_ARTIFACT_ACCOUNT and WIN_ARTIFACT_PROFILE must not contain '/'"
        );
        let subject = normalise_subject(subject).context("WIN_ARTIFACT_SUBJECT")?;
        std::fs::File::open(jar)
            .with_context(|| format!("jsign jar is not readable: {}", jar.display()))?;
        let tsa_ca_file = present_path(&self.tsa_ca_file).unwrap_or(ca_file);
        checked(
            Command::new("openssl").arg("version"),
            "running openssl, which verifies Artifact Signing signatures",
        )?;
        for (label, path) in [
            ("WIN_SIGN_CA_FILE", ca_file),
            ("WIN_SIGN_TSA_CA_FILE", tsa_ca_file),
        ] {
            ensure!(path.is_file(), "{label} is not a file: {}", path.display());
            // The first certificate must parse as PEM, so a wrong file fails now.
            checked(
                Command::new("openssl")
                    .args(["x509", "-noout", "-in"])
                    .arg(path),
                &format!("reading a certificate from {label}"),
            )?;
        }
        ensure!(
            find_program(&java).is_some(),
            "java was not found ({}); install a JRE or set WIN_JAVA",
            java.display()
        );
        ensure!(
            find_program(&az).is_some(),
            "the Azure CLI was not found ({}); install it or set WIN_AZ",
            az.display()
        );
        Ok(ArtifactConfig {
            endpoint,
            alias: format!("{account}/{profile}"),
            jar: jar.to_path_buf(),
            java,
            az,
            subject,
            ca_file: ca_file.to_path_buf(),
            tsa_ca_file: tsa_ca_file.to_path_buf(),
        })
    }
}

fn find_program(program: &Path) -> Option<PathBuf> {
    if program.components().count() > 1 {
        return program.is_file().then(|| program.to_path_buf());
    }
    let path = std::env::var_os("PATH")?;
    std::env::split_paths(&path)
        .map(|directory| directory.join(program))
        .find(|candidate| candidate.is_file())
}

/// Ask the Azure CLI for a token. The token is only ever returned to the
/// caller; failures report the CLI's stderr, which does not carry it.
pub(super) fn access_token(az: &Path) -> Result<String> {
    let output = Command::new(az)
        .args([
            "account",
            "get-access-token",
            "--resource",
            TOKEN_RESOURCE,
            "--query",
            "accessToken",
            "-o",
            "tsv",
        ])
        .output()
        .context("obtaining Azure access token: could not start the Azure CLI")?;
    if !output.status.success() {
        bail!(
            "no Azure access token ({}); sign in with `az login`:\n{}",
            output.status,
            String::from_utf8_lossy(&output.stderr).trim()
        );
    }
    let token = String::from_utf8(output.stdout)
        .context("Azure access token is not text")?
        .trim()
        .to_owned();
    ensure!(
        !token.is_empty(),
        "the Azure CLI returned an empty access token"
    );
    Ok(token)
}

/// jsign takes the token from the named environment variable, so it never
/// appears in the argument list.
pub(super) fn jsign_command(
    config: &ArtifactConfig,
    timestamp_url: &str,
    description: Option<&str>,
    url: Option<&str>,
    file: &Path,
) -> Command {
    let mut command = Command::new(&config.java);
    command
        .arg("-jar")
        .arg(&config.jar)
        .args(["--storetype", "TRUSTEDSIGNING", "--keystore"])
        .arg(&config.endpoint)
        .arg("--storepass")
        .arg(format!("env:{TOKEN_ENV}"))
        .arg("--alias")
        .arg(&config.alias)
        .args(["--alg", "SHA-256", "--tsaurl"])
        .arg(timestamp_url)
        .args(["--tsmode", "RFC3161"]);
    if let Some(description) = description.map(str::trim).filter(|v| !v.is_empty()) {
        command.arg("--name").arg(description);
    }
    if let Some(url) = url.map(str::trim).filter(|v| !v.is_empty()) {
        command.arg("--url").arg(url);
    }
    command.arg("--replace").arg(file);
    command
}

/// Minimal DER reader: enough to find the SignerInfo parts, the timestamp
/// token and the digests, with every length checked against the buffer.
mod der {
    use anyhow::{Result, bail, ensure};

    pub struct Tlv<'a> {
        pub tag: u8,
        pub whole: &'a [u8],
        pub content: &'a [u8],
    }

    pub fn parse(data: &[u8]) -> Result<(Tlv<'_>, &[u8])> {
        ensure!(data.len() >= 2, "truncated DER");
        let tag = data[0];
        ensure!(tag & 0x1f != 0x1f, "unsupported DER tag");
        let first = data[1] as usize;
        let (header, length) = if first < 0x80 {
            (2, first)
        } else {
            let count = first & 0x7f;
            ensure!(
                (1..=4).contains(&count),
                "unsupported DER length (indefinite or too large)"
            );
            ensure!(data.len() >= 2 + count, "truncated DER length");
            let length = data[2..2 + count]
                .iter()
                .fold(0usize, |acc, b| (acc << 8) | *b as usize);
            (2 + count, length)
        };
        let Some(end) = header.checked_add(length).filter(|end| *end <= data.len()) else {
            bail!("DER length exceeds the buffer");
        };
        Ok((
            Tlv {
                tag,
                whole: &data[..end],
                content: &data[header..end],
            },
            &data[end..],
        ))
    }

    pub fn children(content: &[u8]) -> Result<Vec<Tlv<'_>>> {
        let mut result = Vec::new();
        let mut rest = content;
        while !rest.is_empty() {
            let (item, next) = parse(rest)?;
            result.push(item);
            rest = next;
        }
        Ok(result)
    }

    pub fn encode(tag: u8, content: &[u8]) -> Vec<u8> {
        let mut out = vec![tag];
        if content.len() < 0x80 {
            out.push(content.len() as u8);
        } else {
            let bytes = (content.len() as u32).to_be_bytes();
            let skip = bytes.iter().take_while(|b| **b == 0).count();
            out.push(0x80 | (4 - skip) as u8);
            out.extend_from_slice(&bytes[skip..]);
        }
        out.extend_from_slice(content);
        out
    }
}

/// OBJECT IDENTIFIER 1.3.6.1.4.1.311.3.3.1, the Authenticode RFC 3161
/// countersignature attribute.
const TIMESTAMP_ATTRIBUTE: [u8; 12] = [
    0x06, 0x0A, 0x2B, 0x06, 0x01, 0x04, 0x01, 0x82, 0x37, 0x03, 0x03, 0x01,
];
/// Content octets of OBJECT IDENTIFIER 2.16.840.1.101.3.4.2.1 (SHA-256).
const SHA256_OID: [u8; 9] = [0x60, 0x86, 0x48, 0x01, 0x65, 0x03, 0x04, 0x02, 0x01];

/// The parts of a signature that the verification binds together.
struct SignerParts<'a> {
    signature: &'a [u8],
    timestamp_token: Option<&'a [u8]>,
}

fn signer_parts(pkcs7: &[u8]) -> Result<SignerParts<'_>> {
    let (content_info, rest) = der::parse(pkcs7)?;
    ensure!(
        content_info.tag == 0x30 && rest.iter().all(|byte| *byte == 0),
        "signature is not a single PKCS#7 structure"
    );
    let content_info = der::children(content_info.content)?;
    let explicit = content_info
        .get(1)
        .filter(|item| item.tag == 0xA0)
        .context("PKCS#7 has no content")?;
    let (signed_data, _) = der::parse(explicit.content)?;
    let signed_data = der::children(signed_data.content)?;
    let signer_infos = signed_data
        .last()
        .filter(|item| item.tag == 0x31)
        .context("PKCS#7 has no signer information")?;
    let signer_infos = der::children(signer_infos.content)?;
    ensure!(
        signer_infos.len() == 1,
        "the signature must have exactly one signer"
    );
    let signer = der::children(signer_infos[0].content)?;
    let signature = signer
        .iter()
        .find(|item| item.tag == 0x04)
        .context("signer has no signature value")?;
    let mut timestamp_token = None;
    if let Some(unsigned) = signer.iter().find(|item| item.tag == 0xA1) {
        for attribute in der::children(unsigned.content)? {
            let attribute = der::children(attribute.content)?;
            if attribute.first().map(|oid| oid.whole) == Some(&TIMESTAMP_ATTRIBUTE[..]) {
                let values = der::children(attribute.get(1).context("empty attribute")?.content)?;
                timestamp_token = values.first().map(|token| token.whole);
            }
        }
    }
    Ok(SignerParts {
        signature: signature.content,
        timestamp_token,
    })
}

/// Authenticode stores the signed content as a bare SEQUENCE where CMS expects
/// an OCTET STRING, and digests only the SEQUENCE's contents. Return the
/// signature with that content removed, which OpenSSL can verify against the
/// returned bytes, and the full content structure.
fn detach_content(pkcs7: &[u8]) -> Result<(Vec<u8>, Vec<u8>, Vec<u8>)> {
    let (info, _) = der::parse(pkcs7)?;
    let info = der::children(info.content)?;
    let explicit = info.get(1).context("PKCS#7 has no content")?;
    let (signed_data, _) = der::parse(explicit.content)?;
    let signed_data = der::children(signed_data.content)?;
    let encapsulated = signed_data.get(2).context("PKCS#7 has no signed content")?;
    let encapsulated = der::children(encapsulated.content)?;
    let (kind, wrapper) = (
        encapsulated.first().context("signed content has no type")?,
        encapsulated.get(1).context("signed content is empty")?,
    );
    ensure!(
        wrapper.tag == 0xA0,
        "signed content is not explicitly tagged"
    );
    let (content, _) = der::parse(wrapper.content)?;
    ensure!(content.tag == 0x30, "signed content is not a SEQUENCE");
    let mut parts: Vec<Vec<u8>> = signed_data.iter().map(|c| c.whole.to_vec()).collect();
    parts[2] = der::encode(0x30, kind.whole);
    let detached = der::encode(
        0x30,
        &[
            info[0].whole.to_vec(),
            der::encode(0xA0, &der::encode(0x30, &parts.concat())),
        ]
        .concat(),
    );
    Ok((detached, content.content.to_vec(), content.whole.to_vec()))
}

/// Digest and certificate table of a PE file, read without loading it whole.
struct PeFile {
    digest: [u8; 32],
    certificate: Option<(u64, u64)>,
}

fn pe_file<R: Read + Seek>(file: &mut R) -> Result<PeFile> {
    let length = file.seek(SeekFrom::End(0))?;
    fn bytes<R: Read + Seek>(
        file: &mut R,
        length: u64,
        offset: u64,
        count: u64,
    ) -> Result<Vec<u8>> {
        ensure!(
            offset.checked_add(count).is_some_and(|end| end <= length),
            "file is too short to be a signed PE file"
        );
        file.seek(SeekFrom::Start(offset))?;
        let mut buffer = vec![0; count as usize];
        file.read_exact(&mut buffer)?;
        Ok(buffer)
    }
    fn le32(buffer: &[u8]) -> u64 {
        u64::from(u32::from_le_bytes([
            buffer[0], buffer[1], buffer[2], buffer[3],
        ]))
    }
    fn le16(buffer: &[u8]) -> u64 {
        u64::from(u16::from_le_bytes([buffer[0], buffer[1]]))
    }
    ensure!(
        bytes(file, length, 0, 2)? == b"MZ",
        "not a Windows executable"
    );
    let pe = le32(&bytes(file, length, 0x3C, 4)?);
    ensure!(bytes(file, length, pe, 4)? == b"PE\0\0", "no PE header");
    bytes(file, length, pe + 4, 20)?;
    let optional = pe + 24;
    let magic = le16(&bytes(file, length, optional, 2)?);
    let (directories, count_at) = match magic {
        0x20B => (optional + 112, optional + 108),
        0x10B => (optional + 96, optional + 92),
        _ => bail!("unknown PE optional header"),
    };
    ensure!(
        le32(&bytes(file, length, count_at, 4)?) >= 5,
        "PE has no certificate table entry"
    );
    let checksum = optional + 64;
    let table = directories + 4 * 8;
    let entry = bytes(file, length, table, 8)?;
    let (cert_offset, cert_size) = (le32(&entry[..4]), le32(&entry[4..]));

    let mut hasher = Sha256::new();
    let mut hash_range = |file: &mut R, start: u64, end: u64| -> Result<()> {
        ensure!(start <= end && end <= length, "PE range outside the file");
        file.seek(SeekFrom::Start(start))?;
        let mut remaining = end - start;
        let mut buffer = vec![0u8; 1 << 20];
        while remaining > 0 {
            let step = remaining.min(buffer.len() as u64) as usize;
            file.read_exact(&mut buffer[..step])?;
            hasher.update(&buffer[..step]);
            remaining -= step as u64;
        }
        Ok(())
    };
    hash_range(file, 0, checksum)?;
    hash_range(file, checksum + 4, table)?;
    // The table must be the last thing in the file, so that hashing everything
    // after the directory entries up to it (as jsign and osslsigncode do) covers
    // every other byte. Anything else could hide data from the digest.
    let certificate = if cert_size == 0 {
        hash_range(file, table + 8, length)?;
        None
    } else {
        ensure!(
            cert_offset >= table + 8
                && cert_offset.checked_add(cert_size) == Some(length)
                && cert_offset.is_multiple_of(8)
                && cert_size.is_multiple_of(8),
            "the certificate table must be the last part of the file"
        );
        hash_range(file, table + 8, cert_offset)?;
        Some((cert_offset, cert_size))
    };
    Ok(PeFile {
        digest: hasher.finalize().into(),
        certificate,
    })
}

/// The PKCS#7 blob of the certificate table's single entry. The entry, padded
/// with zeros to a multiple of eight bytes, must fill the table exactly.
fn pe_pkcs7<R: Read + Seek>(file: &mut R, offset: u64, size: u64) -> Result<Vec<u8>> {
    ensure!(size >= 8, "malformed certificate table entry");
    file.seek(SeekFrom::Start(offset))?;
    let mut header = [0u8; 8];
    file.read_exact(&mut header)?;
    let length = u64::from(u32::from_le_bytes([
        header[0], header[1], header[2], header[3],
    ]));
    let kind = u16::from_le_bytes([header[6], header[7]]);
    ensure!(
        kind == 2,
        "certificate table holds type {kind}, not a PKCS#7 signature"
    );
    ensure!(
        length >= 8 && length <= size && length.next_multiple_of(8) == size,
        "the certificate table must hold exactly one entry"
    );
    let mut blob = vec![0; (length - 8) as usize];
    file.read_exact(&mut blob)?;
    let mut padding = vec![0; (size - length) as usize];
    file.read_exact(&mut padding)?;
    ensure!(
        padding.iter().all(|byte| *byte == 0),
        "the certificate table padding is not zero"
    );
    Ok(blob)
}

/// Seconds since the epoch for an ASN.1 GeneralizedTime such as 20261218101530Z.
fn generalized_time(text: &str) -> Result<i64> {
    let digits = text.strip_suffix('Z').context("timestamp is not UTC")?;
    let (digits, _fraction) = digits.split_once('.').unwrap_or((digits, ""));
    ensure!(
        digits.len() == 14 && digits.bytes().all(|b| b.is_ascii_digit()),
        "unreadable timestamp time"
    );
    let number = |range: std::ops::Range<usize>| digits[range].parse::<i64>();
    let (year, month, day) = (number(0..4)?, number(4..6)?, number(6..8)?);
    let (hour, minute, second) = (number(8..10)?, number(10..12)?, number(12..14)?);
    ensure!(
        (1..=12).contains(&month)
            && (1..=31).contains(&day)
            && hour < 24
            && minute < 60
            && second < 61,
        "timestamp time out of range"
    );
    let year = if month <= 2 { year - 1 } else { year };
    let era = year.div_euclid(400);
    let year_of_era = year - era * 400;
    let month_index = (month + 9) % 12;
    let day_of_year = (153 * month_index + 2) / 5 + day - 1;
    let day_of_era = year_of_era * 365 + year_of_era / 4 - year_of_era / 100 + day_of_year;
    let days = era * 146_097 + day_of_era - 719_468;
    Ok(days * 86_400 + hour * 3600 + minute * 60 + second)
}

/// The signer of an Artifact Signing signature, once everything checks out.
pub(super) fn verify_signature(path: &Path, config: &ArtifactConfig) -> Result<String> {
    let mut file =
        std::fs::File::open(path).with_context(|| format!("opening {}", path.display()))?;
    let pe = pe_file(&mut file)?;
    let (offset, size) = pe.certificate.context("no Authenticode signature")?;
    let pkcs7 = pe_pkcs7(&mut file, offset, size)?;
    let parts = signer_parts(&pkcs7)?;
    let token = parts
        .timestamp_token
        .context("the signature has no RFC 3161 timestamp")?;

    let workspace = tempfile::tempdir()?;
    let at = |name: &str| workspace.path().join(name);
    std::fs::write(at("token.der"), token)?;
    let (detached, digested, content) = detach_content(&pkcs7)?;
    std::fs::write(at("signature.p7"), detached)?;
    std::fs::write(at("content.bin"), digested)?;

    // The token's signature and chain are verified first without regard to
    // validity periods, because the time to check them at is inside the token.
    let verify_token = |time: &[&str], output: &str, step: &str| {
        checked(
            Command::new("openssl")
                .args(["cms", "-verify", "-inform", "DER", "-in"])
                .arg(at("token.der"))
                .arg("-CAfile")
                .arg(&config.tsa_ca_file)
                .args(["-no-CApath", "-no-CAstore"])
                .args(["-purpose", "timestampsign"])
                .args(time)
                .args(["-binary", "-out"])
                .arg(at(output)),
            step,
        )
    };
    verify_token(
        &["-no_check_time"],
        "tstinfo.der",
        "verifying the timestamp token",
    )?;
    let tst_info = std::fs::read(at("tstinfo.der"))?;
    let (tst_info, _) = der::parse(&tst_info)?;
    let tst_info = der::children(tst_info.content)?;
    let imprint = tst_info
        .get(2)
        .map(|item| der::children(item.content))
        .transpose()?
        .context("timestamp has no message imprint")?;
    let algorithm = der::children(imprint.first().context("empty message imprint")?.content)?;
    ensure!(
        algorithm.first().map(|oid| oid.content) == Some(&SHA256_OID[..]),
        "timestamp imprint is not SHA-256"
    );
    ensure!(
        imprint.get(1).map(|hash| hash.content) == Some(Sha256::digest(parts.signature).as_slice()),
        "the timestamp does not cover this signature"
    );
    let when = tst_info
        .get(4)
        .filter(|item| item.tag == 0x18)
        .context("timestamp has no time")?;
    let when = generalized_time(std::str::from_utf8(when.content)?)?;
    let when = when.to_string();
    // Every certificate in the timestamp authority's chain must have been valid
    // when it issued the token; it may have expired since.
    verify_token(
        &["-attime", &when],
        "tstinfo-at-time.der",
        "verifying the timestamp authority's certificates at the time of the timestamp",
    )?;

    // The signer is the certificate the SignerInfo names. The chain is checked
    // as of the timestamp, because the certificate has expired by now.
    checked(
        Command::new("openssl")
            .args(["cms", "-verify", "-inform", "DER", "-in"])
            .arg(at("signature.p7"))
            .arg("-content")
            .arg(at("content.bin"))
            .arg("-CAfile")
            .arg(&config.ca_file)
            .args(["-no-CApath", "-no-CAstore"])
            .args(["-purpose", "any", "-attime"])
            .arg(&when)
            .args(["-binary", "-out"])
            .arg(at("verified.bin"))
            .arg("-signer")
            .arg(at("signer.pem")),
        "verifying the Windows signature and its certificate chain",
    )?;

    // The signed content must carry the digest of this file.
    let (content, _) = der::parse(&content)?;
    let content = der::children(content.content)?;
    let digest_info = der::children(content.get(1).context("no digest in signed data")?.content)?;
    let algorithm = der::children(digest_info.first().context("no digest algorithm")?.content)?;
    ensure!(
        algorithm.first().map(|oid| oid.content) == Some(&SHA256_OID[..]),
        "the signature does not use SHA-256"
    );
    ensure!(
        digest_info.get(1).map(|digest| digest.content) == Some(&pe.digest[..]),
        "the signature does not match the file contents"
    );

    let signer = checked(
        Command::new("openssl")
            .args(["x509", "-in"])
            .arg(at("signer.pem"))
            .args([
                "-noout",
                "-subject",
                "-nameopt",
                "RFC2253",
                "-ext",
                "extendedKeyUsage",
            ]),
        "reading the signer certificate",
    )?;
    let text = String::from_utf8(signer.stdout)?;
    // OpenSSL prints the id-kp-codeSigning OID (1.3.6.1.5.5.7.3.3) as exactly
    // "Code Signing"; look at the extension's own items, not the whole text.
    let usages = text
        .lines()
        .skip_while(|line| !line.contains("Extended Key Usage"))
        .skip(1)
        .take_while(|line| line.starts_with(char::is_whitespace))
        .flat_map(|line| line.split(','))
        .map(str::trim);
    ensure!(
        usages.into_iter().any(|usage| usage == "Code Signing"),
        "the signer certificate is not a code signing certificate"
    );
    let subject = text
        .lines()
        .find_map(|line| line.strip_prefix("subject="))
        .context("OpenSSL did not print the signer subject")?
        .trim()
        .to_owned();
    ensure!(
        normalise_subject(&subject)? == config.subject,
        "the signature was made by '{subject}', which is not the configured WIN_ARTIFACT_SUBJECT"
    );
    Ok(subject)
}

#[cfg(test)]
mod tests;
