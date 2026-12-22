use super::*;
use crate::windows::{Backend, EnvSettings, SigningArgs};
use clap::Parser;
use std::io::Cursor;
use std::os::unix::fs::PermissionsExt;

fn run(command: &mut Command) {
    let output = command.output().unwrap();
    assert!(
        output.status.success(),
        "{command:?}: {}",
        String::from_utf8_lossy(&output.stderr)
    );
}

fn openssl() -> Command {
    Command::new("openssl")
}

/// Certificates made with the real openssl, standing in for a CA, a signer
/// and a timestamp authority.
struct Pki {
    dir: tempfile::TempDir,
}

impl Pki {
    fn new() -> Self {
        Self {
            dir: tempfile::tempdir().unwrap(),
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.dir.path().join(name)
    }

    fn key_args(command: &mut Command) -> &mut Command {
        command.args([
            "-newkey",
            "ec",
            "-pkeyopt",
            "ec_paramgen_curve:prime256v1",
            "-nodes",
        ])
    }

    fn ca(&self, name: &str, subject: &str) {
        let mut command = openssl();
        command.args(["req", "-x509", "-days", "30", "-subj", subject]);
        Self::key_args(&mut command)
            .args([
                "-addext",
                "basicConstraints=critical,CA:TRUE",
                "-addext",
                "keyUsage=critical,keyCertSign,cRLSign",
            ])
            .arg("-keyout")
            .arg(self.path(&format!("{name}.key")))
            .arg("-out")
            .arg(self.path(&format!("{name}.pem")));
        run(&mut command);
    }

    fn leaf(&self, name: &str, ca: &str, subject: &str, usage: &str) {
        let mut command = openssl();
        command.args(["req", "-subj", subject]);
        Self::key_args(&mut command)
            .arg("-keyout")
            .arg(self.path(&format!("{name}.key")))
            .arg("-out")
            .arg(self.path(&format!("{name}.csr")));
        run(&mut command);
        std::fs::write(
            self.path(&format!("{name}.ext")),
            format!("basicConstraints=CA:FALSE\nkeyUsage=critical,digitalSignature\nextendedKeyUsage={usage}\n"),
        )
        .unwrap();
        run(openssl()
            .args(["x509", "-req", "-days", "3", "-CAcreateserial"])
            .arg("-in")
            .arg(self.path(&format!("{name}.csr")))
            .arg("-CA")
            .arg(self.path(&format!("{ca}.pem")))
            .arg("-CAkey")
            .arg(self.path(&format!("{ca}.key")))
            .arg("-extfile")
            .arg(self.path(&format!("{name}.ext")))
            .arg("-out")
            .arg(self.path(&format!("{name}.pem"))));
    }

    /// The standard cast: a trusted CA named like Microsoft's, a code signer
    /// and a separate timestamp authority.
    fn standard() -> Self {
        let pki = Self::new();
        pki.ca(
            "ca",
            "/O=Microsoft Corporation/CN=Microsoft ID Verified CS EOC CA 01",
        );
        pki.leaf(
            "signer",
            "ca",
            "/C=US/O=Test Org/CN=Test Signer",
            "critical,codeSigning",
        );
        pki.ca("tsa-ca", "/O=Test TSA/CN=Test Timestamp CA");
        pki.leaf("tsa", "tsa-ca", "/CN=Test TSA", "critical,timeStamping");
        pki
    }

    fn config(&self) -> ArtifactConfig {
        ArtifactConfig {
            endpoint: "eus.codesigning.azure.net".into(),
            alias: "account/profile".into(),
            jar: "/opt/jsign.jar".into(),
            java: "java".into(),
            az: "az".into(),
            subject: normalise_subject("CN=Test Signer, O=Test Org, C=US").unwrap(),
            ca_file: self.path("ca.pem"),
            tsa_ca_file: self.path("tsa-ca.pem"),
        }
    }
}

const HEADERS: usize = 0x200;
/// Eight bytes, so the signed image needs no padding before its certificate table.
const BODY: &[u8] = b"program!";

/// A minimal PE32+ image: headers, no sections, `body` as trailing data and
/// an optional certificate table entry.
fn pe_image(body: &[u8], signature: Option<&[u8]>) -> Vec<u8> {
    let pe = 0x40usize;
    let optional = pe + 24;
    let directories = optional + 112;
    let mut image = vec![0u8; HEADERS];
    image[..2].copy_from_slice(b"MZ");
    image[0x3C..0x40].copy_from_slice(&(pe as u32).to_le_bytes());
    image[pe..pe + 4].copy_from_slice(b"PE\0\0");
    image[pe + 20..pe + 22].copy_from_slice(&240u16.to_le_bytes());
    image[optional..optional + 2].copy_from_slice(&0x20Bu16.to_le_bytes());
    image[optional + 60..optional + 64].copy_from_slice(&(HEADERS as u32).to_le_bytes());
    image[optional + 108..optional + 112].copy_from_slice(&16u32.to_le_bytes());
    image.extend_from_slice(body);
    if let Some(signature) = signature {
        while !image.len().is_multiple_of(8) {
            image.push(0);
        }
        let offset = image.len();
        let mut entry = Vec::new();
        entry.extend_from_slice(&((signature.len() + 8) as u32).to_le_bytes());
        entry.extend_from_slice(&0x0200u16.to_le_bytes());
        entry.extend_from_slice(&2u16.to_le_bytes());
        entry.extend_from_slice(signature);
        while !entry.len().is_multiple_of(8) {
            entry.push(0);
        }
        image[directories + 32..directories + 36].copy_from_slice(&(offset as u32).to_le_bytes());
        image[directories + 36..directories + 40]
            .copy_from_slice(&(entry.len() as u32).to_le_bytes());
        image.extend_from_slice(&entry);
    }
    image
}

fn spc_content(digest: &[u8]) -> Vec<u8> {
    let kind = der::encode(0x06, &[0x2B, 6, 1, 4, 1, 0x82, 0x37, 2, 1, 15]);
    let data = der::encode(0x30, &[kind, der::encode(0x30, &[])].concat());
    let algorithm = der::encode(0x30, &[der::encode(0x06, &SHA256_OID), vec![5, 0]].concat());
    let info = der::encode(0x30, &[algorithm, der::encode(0x04, digest)].concat());
    der::encode(0x30, &[data, info].concat())
}

/// Turn OpenSSL's CMS output (OCTET STRING content) into Authenticode's layout,
/// where the signed content is a bare SEQUENCE.
fn authenticode_style(pkcs7: &[u8]) -> Vec<u8> {
    let (info, _) = der::parse(pkcs7).unwrap();
    let info = der::children(info.content).unwrap();
    let (signed_data, _) = der::parse(info[1].content).unwrap();
    let signed_data = der::children(signed_data.content).unwrap();
    let encapsulated = der::children(signed_data[2].content).unwrap();
    let (octets, _) = der::parse(encapsulated[1].content).unwrap();
    let sequence = der::encode(0x30, octets.content);
    let encapsulated = der::encode(
        0x30,
        &[encapsulated[0].whole.to_vec(), der::encode(0xA0, &sequence)].concat(),
    );
    let mut parts: Vec<Vec<u8>> = signed_data.iter().map(|c| c.whole.to_vec()).collect();
    parts[2] = encapsulated;
    der::encode(
        0x30,
        &[
            info[0].whole.to_vec(),
            der::encode(0xA0, &der::encode(0x30, &parts.concat())),
        ]
        .concat(),
    )
}

/// Put `token` into the signer's unsigned attributes, as Authenticode does.
fn attach_timestamp(pkcs7: &[u8], token: &[u8]) -> Vec<u8> {
    let (info, _) = der::parse(pkcs7).unwrap();
    let info = der::children(info.content).unwrap();
    let (signed_data, _) = der::parse(info[1].content).unwrap();
    let signed_data = der::children(signed_data.content).unwrap();
    let (last, others) = signed_data.split_last().unwrap();
    let signers = der::children(last.content).unwrap();
    let signer = der::children(signers[0].content).unwrap();
    let attribute = der::encode(
        0x30,
        &[TIMESTAMP_ATTRIBUTE.to_vec(), der::encode(0x31, token)].concat(),
    );
    let signer = der::encode(
        0x30,
        &[
            signer.iter().flat_map(|c| c.whole.to_vec()).collect(),
            der::encode(0xA1, &attribute),
        ]
        .concat(),
    );
    let signed_data = der::encode(
        0x30,
        &[
            others.iter().flat_map(|c| c.whole.to_vec()).collect(),
            der::encode(0x31, &signer),
        ]
        .concat(),
    );
    der::encode(
        0x30,
        &[info[0].whole.to_vec(), der::encode(0xA0, &signed_data)].concat(),
    )
}

struct Build<'a> {
    pki: &'a Pki,
    leaf: &'a str,
    /// Certificates added to the signature (the chain, and anything else).
    bag: &'a str,
    tsa: Option<&'a str>,
}

impl Build<'_> {
    fn signed_image(&self, body: &[u8]) -> Vec<u8> {
        let pki = self.pki;
        let digest = pe_file(&mut Cursor::new(pe_image(body, None)))
            .unwrap()
            .digest;
        let content = spc_content(&digest);
        let inner = der::parse(&content).unwrap().0.content.to_vec();
        std::fs::write(pki.path("content.der"), inner).unwrap();
        run(openssl()
            .args(["cms", "-sign", "-binary", "-nodetach", "-nosmimecap"])
            .args(["-inform", "DER", "-outform", "DER", "-md", "sha256"])
            .args(["-econtent_type", "1.3.6.1.4.1.311.2.1.4"])
            .arg("-in")
            .arg(pki.path("content.der"))
            .arg("-signer")
            .arg(pki.path(&format!("{}.pem", self.leaf)))
            .arg("-inkey")
            .arg(pki.path(&format!("{}.key", self.leaf)))
            .arg("-certfile")
            .arg(pki.path(self.bag))
            .arg("-out")
            .arg(pki.path("signature.p7")));
        let mut pkcs7 = authenticode_style(&std::fs::read(pki.path("signature.p7")).unwrap());
        if let Some(tsa) = self.tsa {
            let signature = signer_parts(&pkcs7).unwrap().signature.to_vec();
            pkcs7 = attach_timestamp(&pkcs7, &self.token(tsa, &Sha256::digest(&signature)));
        }
        pe_image(body, Some(&pkcs7))
    }

    /// An RFC 3161 token over `digest`, issued by the named TSA.
    fn token(&self, tsa: &str, digest: &[u8]) -> Vec<u8> {
        let pki = self.pki;
        std::fs::write(pki.path("serial"), "01\n").unwrap();
        std::fs::write(
            pki.path("tsa.cnf"),
            format!(
                "[tsa]\ndefault_tsa=t\n[t]\nserial={}\nsigner_digest=sha256\ndefault_policy=1.2.3.4.1\ndigests=sha256\naccuracy=secs:1\nordering=yes\ntsa_name=yes\ness_cert_id_alg=sha256\n",
                pki.path("serial").display()
            ),
        )
        .unwrap();
        run(openssl()
            .args(["ts", "-query", "-sha256", "-cert", "-no_nonce", "-digest"])
            .arg(hex::encode(digest))
            .arg("-out")
            .arg(pki.path("request.tsq")));
        run(openssl()
            .args(["ts", "-reply", "-token_out"])
            .arg("-queryfile")
            .arg(pki.path("request.tsq"))
            .arg("-config")
            .arg(pki.path("tsa.cnf"))
            .arg("-signer")
            .arg(pki.path(&format!("{tsa}.pem")))
            .arg("-inkey")
            .arg(pki.path(&format!("{tsa}.key")))
            .arg("-chain")
            .arg(pki.path("tsa-ca.pem"))
            .arg("-out")
            .arg(pki.path("token.der")));
        std::fs::read(pki.path("token.der")).unwrap()
    }
}

fn verify(pki: &Pki, image: &[u8], config: &ArtifactConfig) -> Result<String> {
    let path = pki.path("candidate.exe");
    std::fs::write(&path, image).unwrap();
    verify_signature(&path, config)
}

fn bag(pki: &Pki, name: &str, files: &[&str]) -> String {
    let contents: String = files
        .iter()
        .map(|f| std::fs::read_to_string(pki.path(f)).unwrap())
        .collect();
    std::fs::write(pki.path(name), contents).unwrap();
    name.to_owned()
}

#[test]
fn a_genuine_signature_is_accepted_and_names_its_signer() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let signer = verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap();
    assert!(signer.contains("CN=Test Signer"), "{signer}");
}

#[test]
fn the_subject_must_match_exactly() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let image = build.signed_image(BODY);
    for wrong in [
        "CN=Test Signe,O=Test Org,C=US",
        "CN=Test Signers,O=Test Org,C=US",
        "CN=Test Signer,O=Test Org",
        "CN=Test Signer,O=Test Org,C=US,L=Town",
        "CN=Test,O=Test Org,C=US",
    ] {
        let mut config = pki.config();
        config.subject = normalise_subject(wrong).unwrap();
        let error = format!("{:#}", verify(&pki, &image, &config).unwrap_err());
        assert!(error.contains("WIN_ARTIFACT_SUBJECT"), "{wrong}: {error}");
    }
}

#[test]
fn an_impostor_ca_with_a_lookalike_name_and_subject_is_rejected() {
    let pki = Pki::standard();
    // A CA named like Microsoft's and a signer with the expected subject, but
    // neither chains to the trusted root.
    pki.ca(
        "fake-ca",
        "/O=Microsoft Corporation/CN=Microsoft ID Verified CS EOC CA 01",
    );
    pki.leaf(
        "fake",
        "fake-ca",
        "/C=US/O=Test Org/CN=Test Signer",
        "critical,codeSigning",
    );
    let chain = bag(&pki, "fake-chain.pem", &["fake-ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "fake",
        bag: &chain,
        tsa: None,
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("no RFC 3161 timestamp"), "{error}");
    let build = Build {
        pki: &pki,
        leaf: "fake",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("certificate chain"), "{error}");
}

#[test]
fn a_genuine_certificate_in_the_bag_does_not_make_someone_elses_signature_ours() {
    let pki = Pki::standard();
    pki.leaf(
        "other",
        "ca",
        "/C=US/O=Other Org/CN=Other Signer",
        "critical,codeSigning",
    );
    let chain = bag(&pki, "mixed.pem", &["ca.pem", "signer.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "other",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("Other Signer"), "{error}");
    assert!(error.contains("WIN_ARTIFACT_SUBJECT"), "{error}");
}

#[test]
fn a_signature_without_a_timestamp_is_rejected() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: None,
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("no RFC 3161 timestamp"), "{error}");
}

#[test]
fn a_changed_file_no_longer_matches_its_signature() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let mut image = build.signed_image(BODY);
    image[HEADERS + 1] ^= 1;
    let error = format!("{:#}", verify(&pki, &image, &pki.config()).unwrap_err());
    assert!(
        error.contains("does not match the file contents"),
        "{error}"
    );
}

#[test]
fn a_timestamp_for_another_signature_is_rejected() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: None,
    };
    let image = build.signed_image(BODY);
    let (offset, size) = pe_file(&mut Cursor::new(image.clone()))
        .unwrap()
        .certificate
        .unwrap();
    let pkcs7 = pe_pkcs7(&mut Cursor::new(image), offset, size).unwrap();
    let token = build.token("tsa", &Sha256::digest(b"something else"));
    let image = pe_image(BODY, Some(&attach_timestamp(&pkcs7, &token)));
    let error = format!("{:#}", verify(&pki, &image, &pki.config()).unwrap_err());
    assert!(error.contains("does not cover this signature"), "{error}");
}

#[test]
fn a_timestamp_from_an_untrusted_authority_is_rejected() {
    let pki = Pki::standard();
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let image = build.signed_image(BODY);
    let mut config = pki.config();
    config.tsa_ca_file = pki.path("ca.pem");
    let error = format!("{:#}", verify(&pki, &image, &config).unwrap_err());
    assert!(error.contains("timestamp token"), "{error}");
}

#[test]
fn a_signer_that_is_not_a_code_signing_certificate_is_rejected() {
    let pki = Pki::standard();
    pki.leaf(
        "client",
        "ca",
        "/C=US/O=Test Org/CN=Test Signer",
        "critical,clientAuth",
    );
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "client",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("code signing"), "{error}");
}

#[test]
fn unsigned_and_malformed_files_are_rejected_without_large_allocations() {
    let unsigned = pe_file(&mut Cursor::new(pe_image(BODY, None))).unwrap();
    assert!(unsigned.certificate.is_none());
    assert!(pe_file(&mut Cursor::new(b"not a pe".to_vec())).is_err());
    assert!(pe_file(&mut Cursor::new(b"MZ".to_vec())).is_err());
    let mut hostile = pe_image(BODY, Some(b"x"));
    let table = 0x40 + 24 + 112 + 32;
    hostile[table + 4..table + 8].copy_from_slice(&0xFFFF_FFF0u32.to_le_bytes());
    let error = format!("{:#}", pe_file(&mut Cursor::new(hostile)).err().unwrap());
    assert!(
        error.contains("must be the last part of the file"),
        "{error}"
    );
    let mut wrong_kind = pe_image(BODY, Some(b"x"));
    let (offset, size) = pe_file(&mut Cursor::new(wrong_kind.clone()))
        .unwrap()
        .certificate
        .unwrap();
    wrong_kind[offset as usize + 6] = 1;
    let error = format!(
        "{:#}",
        pe_pkcs7(&mut Cursor::new(wrong_kind), offset, size).unwrap_err()
    );
    assert!(error.contains("not a PKCS#7 signature"), "{error}");
}

#[test]
fn der_lengths_are_checked_against_the_buffer() {
    assert!(der::parse(&[0x30, 0x05, 0x00]).is_err());
    assert!(der::parse(&[0x30, 0x80, 0x00, 0x00]).is_err());
    assert!(der::parse(&[0x30, 0x84, 0xFF, 0xFF, 0xFF, 0xFF]).is_err());
    let (item, rest) = der::parse(&[0x04, 0x01, 0xAA, 0xBB]).unwrap();
    assert_eq!(
        (item.tag, item.content, rest),
        (0x04, &[0xAA][..], &[0xBB][..])
    );
}

#[test]
fn generalized_time_is_converted_to_epoch_seconds() {
    assert_eq!(generalized_time("19700101000000Z").unwrap(), 0);
    assert_eq!(generalized_time("20000301000000Z").unwrap(), 951_868_800);
    assert_eq!(generalized_time("20210101000000Z").unwrap(), 1_609_459_200);
    assert_eq!(
        generalized_time("20210101000001.5Z").unwrap(),
        1_609_459_201
    );
    assert!(generalized_time("20210101000000").is_err());
    assert!(generalized_time("2021-01-01Z").is_err());
}

#[test]
fn subjects_compare_by_component_and_not_by_print_format() {
    let expected = normalise_subject("C=US,O=Test Org,CN=Test Signer").unwrap();
    for same in [
        "CN=Test Signer,O=Test Org,C=US",
        "C = US, O = Test Org, CN = Test Signer",
        "cn=Test Signer, o=Test Org, c=US",
    ] {
        assert_eq!(normalise_subject(same).unwrap(), expected, "{same}");
    }
    for different in [
        "CN=Test Signer,O=Test Org",
        "CN=test signer,O=Test Org,C=US",
    ] {
        assert_ne!(
            normalise_subject(different).unwrap(),
            expected,
            "{different}"
        );
    }
    assert_eq!(
        normalise_subject(r"CN=Last\, First,O=X").unwrap(),
        r"CN=Last\, First,O=X"
    );
    assert!(normalise_subject("").is_err());
    assert!(normalise_subject("no equals").is_err());
}

#[test]
fn only_azure_signing_hosts_may_receive_the_token() {
    for good in [
        "eus.codesigning.azure.net",
        "https://weu.codesigning.azure.net",
    ] {
        assert!(
            endpoint_host(good)
                .unwrap()
                .ends_with(".codesigning.azure.net")
        );
    }
    assert!(
        !endpoint_host("https://weu.codesigning.azure.net")
            .unwrap()
            .starts_with("https")
    );
    for bad in [
        "http://eus.codesigning.azure.net",
        "evil.example",
        "eus.codesigning.azure.net.evil.example",
        "https://eus.codesigning.azure.net/path",
        "https://a@eus.codesigning.azure.net",
        ".codesigning.azure.net",
        "EUS.codesigning.azure.net",
        "",
    ] {
        assert!(endpoint_host(bad).is_err(), "{bad}");
    }
}

#[test]
fn jsign_receives_the_token_by_environment_name_only() {
    let pki = Pki::new();
    let command = jsign_command(
        &pki.config(),
        "http://timestamp.example",
        Some("Release"),
        Some("https://example.org"),
        Path::new("/work/file.exe"),
    );
    let args: Vec<String> = command
        .get_args()
        .map(|a| a.to_string_lossy().into_owned())
        .collect();
    assert!(
        args.windows(2)
            .any(|w| w == ["--storepass", "env:DRT_AZURE_TOKEN"])
    );
    assert!(
        args.windows(2)
            .any(|w| w == ["--keystore", "eus.codesigning.azure.net"])
    );
    assert!(args.windows(2).any(|w| w == ["--alias", "account/profile"]));
    assert!(args.windows(2).any(|w| w == ["--tsmode", "RFC3161"]));
    assert!(args.windows(2).any(|w| w == ["--alg", "SHA-256"]));
    assert!(args.windows(2).any(|w| w == ["--name", "Release"]));
    assert!(
        args.windows(2)
            .any(|w| w == ["--url", "https://example.org"])
    );
    assert_eq!(args[args.len() - 2], "--replace");
    let blank = jsign_command(
        &pki.config(),
        "http://t",
        None,
        Some("  "),
        Path::new("f.exe"),
    );
    assert!(!blank.get_args().any(|a| a == "--name" || a == "--url"));
}

fn arguments(pki: &Pki, java: &Path, az: &Path) -> SigningArgs {
    std::fs::write(pki.path("jsign.jar"), b"jar").unwrap();
    let argv: Vec<String> = [
        "--backend",
        "artifact-signing",
        "--artifact-endpoint",
        "eus.codesigning.azure.net",
        "--artifact-account",
        "account",
        "--artifact-profile",
        "profile",
        "--artifact-subject",
        "CN=Test Signer,O=Test Org,C=US",
        "--jsign-jar",
        pki.path("jsign.jar").to_str().unwrap(),
        "--java",
        java.to_str().unwrap(),
        "--az",
        az.to_str().unwrap(),
        "--ca-file",
        pki.path("ca.pem").to_str().unwrap(),
        "--tsa-ca-file",
        pki.path("tsa-ca.pem").to_str().unwrap(),
    ]
    .iter()
    .map(|s| s.to_string())
    .collect();
    EnvSettings::try_parse_from(argv).unwrap().signing
}

fn script(pki: &Pki, name: &str, body: &str) -> PathBuf {
    let path = pki.path(name);
    std::fs::write(&path, format!("#!/bin/sh\nset -eu\n{body}")).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path
}

const TOKEN: &str = "SECRET-TOKEN-VALUE";

/// jsign and az replaced by scripts: the fake jsign copies `signed` over the
/// file it is asked to sign and records its arguments and token.
fn stubs(pki: &Pki, signed: &Path) -> (PathBuf, PathBuf) {
    let java = script(
        pki,
        "java",
        &format!(
            "printf '%s\\n' \"$*\" > '{log}.args'\nprintf '%s' \"${{DRT_AZURE_TOKEN:-}}\" > '{log}.token'\nfor last; do :; done\ncat '{signed}' > \"$last\"\n",
            log = pki.path("log").display(),
            signed = signed.display()
        ),
    );
    let az = script(pki, "az", &format!("printf '%s\\n' '{TOKEN}'\n"));
    (java, az)
}

fn genuine(pki: &Pki) -> PathBuf {
    let chain = bag(pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let path = pki.path("genuine.exe");
    std::fs::write(&path, build.signed_image(b"unsigned program")).unwrap();
    path
}

#[test]
fn signing_publishes_a_verified_copy_and_keeps_the_token_out_of_arguments() {
    let pki = Pki::standard();
    let signed = genuine(&pki);
    let (java, az) = stubs(&pki, &signed);
    let signing = arguments(&pki, &java, &az);
    let input = pki.path("input.exe");
    std::fs::write(&input, pe_image(b"unsigned program", None)).unwrap();
    let output = pki.path("output.exe");
    signing.sign(&input, &output).unwrap();
    assert_eq!(
        std::fs::read(&output).unwrap(),
        std::fs::read(&signed).unwrap()
    );
    assert_eq!(
        std::fs::read(&input).unwrap(),
        pe_image(b"unsigned program", None)
    );
    let args = std::fs::read_to_string(pki.path("log.args")).unwrap();
    assert!(args.contains("--storepass env:DRT_AZURE_TOKEN"), "{args}");
    assert!(!args.contains(TOKEN));
    assert_eq!(
        std::fs::read_to_string(pki.path("log.token")).unwrap(),
        TOKEN
    );
    assert!(
        signing.sign(&input, &output).is_err(),
        "output must not be replaced"
    );
}

#[test]
fn stream_mode_writes_only_the_verified_signed_bytes() {
    let pki = Pki::standard();
    let signed = genuine(&pki);
    let (java, az) = stubs(&pki, &signed);
    let signing = arguments(&pki, &java, &az);
    let mut output = Vec::new();
    signing
        .sign_stream(
            &mut Cursor::new(pe_image(b"unsigned program", None)),
            &mut output,
        )
        .unwrap();
    assert_eq!(output, std::fs::read(&signed).unwrap());
}

#[test]
fn a_signature_that_fails_verification_publishes_and_streams_nothing() {
    let pki = Pki::standard();
    pki.ca(
        "fake-ca",
        "/O=Microsoft Corporation/CN=Microsoft ID Verified CS EOC CA 01",
    );
    pki.leaf(
        "fake",
        "fake-ca",
        "/C=US/O=Test Org/CN=Test Signer",
        "critical,codeSigning",
    );
    let chain = bag(&pki, "fake-chain.pem", &["fake-ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "fake",
        bag: &chain,
        tsa: None,
    };
    let forged = pki.path("forged.exe");
    std::fs::write(&forged, build.signed_image(b"unsigned program")).unwrap();
    let (java, az) = stubs(&pki, &forged);
    let signing = arguments(&pki, &java, &az);
    let input = pki.path("input.exe");
    std::fs::write(&input, pe_image(b"unsigned program", None)).unwrap();
    let output = pki.path("output.exe");
    assert!(signing.sign(&input, &output).is_err());
    assert!(!output.exists());
    let mut streamed = Vec::new();
    assert!(
        signing
            .sign_stream(
                &mut Cursor::new(pe_image(b"unsigned program", None)),
                &mut streamed
            )
            .is_err()
    );
    assert!(streamed.is_empty());
}

#[test]
fn a_missing_azure_sign_in_stops_before_jsign_runs() {
    let pki = Pki::standard();
    let signed = genuine(&pki);
    let (java, _) = stubs(&pki, &signed);
    let az = script(&pki, "az-fail", "echo 'Please run az login' >&2\nexit 1\n");
    let signing = arguments(&pki, &java, &az);
    let input = pki.path("input.exe");
    std::fs::write(&input, pe_image(b"x", None)).unwrap();
    let error = format!(
        "{:#}",
        signing.sign(&input, &pki.path("output.exe")).unwrap_err()
    );
    assert!(error.contains("az login"), "{error}");
    assert!(!pki.path("log.args").exists());
}

#[test]
fn every_missing_setting_is_named_and_the_subject_and_roots_are_required() {
    let error = ArtifactArgs::default()
        .resolve(None)
        .unwrap_err()
        .to_string();
    for name in [
        "WIN_ARTIFACT_ENDPOINT",
        "WIN_ARTIFACT_ACCOUNT",
        "WIN_ARTIFACT_PROFILE",
        "WIN_ARTIFACT_SUBJECT",
        "WIN_JSIGN_JAR",
        "WIN_SIGN_CA_FILE",
    ] {
        assert!(error.contains(name), "{error}");
    }
    let pki = Pki::standard();
    let tool = script(&pki, "tool", "");
    let mut signing = arguments(&pki, &tool, &tool);
    signing.artifact.artifact_subject = Some("  ".into());
    let error = signing
        .artifact
        .resolve(signing.ca_file.as_deref())
        .unwrap_err()
        .to_string();
    assert!(error.contains("WIN_ARTIFACT_SUBJECT") && !error.contains("WIN_ARTIFACT_ENDPOINT"));
    assert!(
        arguments(&pki, &tool, &tool)
            .artifact
            .resolve(None)
            .unwrap_err()
            .to_string()
            .contains("WIN_SIGN_CA_FILE")
    );
}

#[test]
fn settings_are_validated_before_use() {
    let pki = Pki::standard();
    let tool = script(&pki, "tool", "");
    let good = || arguments(&pki, &tool, &tool);
    let resolved = good().artifact.resolve(Some(&pki.path("ca.pem"))).unwrap();
    assert_eq!(resolved.alias, "account/profile");
    let check = |edit: &dyn Fn(&mut SigningArgs), needle: &str| {
        let mut signing = good();
        edit(&mut signing);
        let error = signing
            .artifact
            .resolve(signing.ca_file.as_deref())
            .unwrap_err();
        assert!(format!("{error:#}").contains(needle), "{error:#}");
    };
    check(
        &|s| s.artifact.artifact_endpoint = Some("evil.example".into()),
        "codesigning.azure.net",
    );
    check(&|s| s.artifact.artifact_profile = Some("a/b".into()), "'/'");
    check(
        &|s| s.artifact.jsign_jar = Some(pki.path("absent.jar")),
        "not readable",
    );
    check(
        &|s| s.artifact.java = pki.path("no-java"),
        "java was not found",
    );
    check(&|s| s.artifact.az = pki.path("no-az"), "Azure CLI");
    check(
        &|s| s.ca_file = Some(pki.path("absent.pem")),
        "WIN_SIGN_CA_FILE is not a file",
    );
    check(
        &|s| s.artifact.tsa_ca_file = Some(pki.path("absent.pem")),
        "WIN_SIGN_TSA_CA_FILE is not a file",
    );
}

#[test]
fn backend_values_parse_like_the_other_settings() {
    let parse = |args: &[&str]| EnvSettings::try_parse_from(args.iter().map(|s| s.to_string()));
    assert_eq!(
        parse(&["--backend", ""]).unwrap().signing.backend,
        Backend::Pkcs11
    );
    assert_eq!(
        parse(&["--backend", "pkcs11"]).unwrap().signing.backend,
        Backend::Pkcs11
    );
    assert!(parse(&["--backend", "other"]).is_err());
}

const TABLE: usize = 0x40 + 24 + 112 + 32;

fn genuine_image(pki: &Pki, body: &[u8]) -> Vec<u8> {
    let chain = bag(pki, "chain.pem", &["ca.pem"]);
    Build {
        pki,
        leaf: "signer",
        bag: &chain,
        tsa: Some("tsa"),
    }
    .signed_image(body)
}

#[test]
fn a_certificate_table_that_does_not_end_the_file_is_rejected() {
    let pki = Pki::standard();
    let body = b"AAAAAAAABBBBBBBB";
    let image = genuine_image(&pki, body);
    assert!(verify(&pki, &image, &pki.config()).is_ok());
    // Move the table between the two halves of the trailing data and point the
    // directory entry at it: the hashed bytes are unchanged and the file differs.
    let size = u32::from_le_bytes(image[TABLE + 4..TABLE + 8].try_into().unwrap()) as usize;
    let table = &image[image.len() - size..];
    let mut relocated = image[..HEADERS + 8].to_vec();
    relocated.extend_from_slice(table);
    relocated.extend_from_slice(&body[8..]);
    relocated[TABLE..TABLE + 4].copy_from_slice(&((HEADERS + 8) as u32).to_le_bytes());
    let error = format!("{:#}", verify(&pki, &relocated, &pki.config()).unwrap_err());
    assert!(error.contains("last part of the file"), "{error}");
}

#[test]
fn bytes_added_inside_the_certificate_table_are_rejected() {
    let pki = Pki::standard();
    let image = genuine_image(&pki, BODY);
    let table_start =
        image.len() - u32::from_le_bytes(image[TABLE + 4..TABLE + 8].try_into().unwrap()) as usize;
    // Past the entry's own length, in the padding.
    let mut padded = image.clone();
    padded.extend_from_slice(b"ATTACKER");
    let size = (padded.len() - table_start) as u32;
    padded[TABLE + 4..TABLE + 8].copy_from_slice(&size.to_le_bytes());
    let error = format!("{:#}", verify(&pki, &padded, &pki.config()).unwrap_err());
    assert!(error.contains("exactly one entry"), "{error}");
    // Inside the entry's length, after the PKCS#7 structure.
    let mut inside = padded.clone();
    let length = u32::from_le_bytes(inside[table_start..table_start + 4].try_into().unwrap()) + 8;
    inside[table_start..table_start + 4].copy_from_slice(&length.to_le_bytes());
    let error = format!("{:#}", verify(&pki, &inside, &pki.config()).unwrap_err());
    assert!(
        error.contains("single PKCS#7 structure") || error.contains("padding is not zero"),
        "{error}"
    );
    // Non-zero padding inside the rounded size.
    let mut dirty = image.clone();
    let last = dirty.len() - 1;
    let length =
        u32::from_le_bytes(dirty[table_start..table_start + 4].try_into().unwrap()) as usize;
    if length < dirty.len() - table_start {
        dirty[last] = 1;
        let error = format!("{:#}", verify(&pki, &dirty, &pki.config()).unwrap_err());
        assert!(error.contains("padding is not zero"), "{error}");
    }
}

#[test]
fn a_certificate_valid_only_for_individual_code_signing_is_rejected() {
    let pki = Pki::standard();
    pki.leaf(
        "individual",
        "ca",
        "/C=US/O=Test Org/CN=Test Signer",
        "critical,msCodeInd",
    );
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let build = Build {
        pki: &pki,
        leaf: "individual",
        bag: &chain,
        tsa: Some("tsa"),
    };
    let error = format!(
        "{:#}",
        verify(&pki, &build.signed_image(BODY), &pki.config()).unwrap_err()
    );
    assert!(error.contains("not a code signing certificate"), "{error}");
}

/// The default OpenSSL certificate directory must not add trust. Verification
/// runs in child processes that inherit the environment, so the test starts a
/// copy of itself with `SSL_CERT_DIR` pointing at a directory holding a rogue root.
#[test]
fn roots_in_the_default_certificate_directory_are_not_trusted() {
    let Some(directory) = std::env::var_os("DRT_TEST_ROGUE_DIR") else {
        let pki = Pki::standard();
        pki.ca("rogue-ca", "/O=Some Public CA/CN=Some Public Root R1");
        pki.leaf(
            "rogue",
            "rogue-ca",
            "/C=US/O=Test Org/CN=Test Signer",
            "critical,codeSigning",
        );
        let chain = bag(&pki, "rogue-chain.pem", &["rogue-ca.pem"]);
        let build = Build {
            pki: &pki,
            leaf: "rogue",
            bag: &chain,
            tsa: Some("tsa"),
        };
        std::fs::write(pki.path("rogue.exe"), build.signed_image(BODY)).unwrap();
        // A directory in OpenSSL's hashed layout holding only the rogue root.
        let hash = checked(
            openssl()
                .args(["x509", "-noout", "-hash", "-in"])
                .arg(pki.path("rogue-ca.pem")),
            "hashing the rogue root",
        )
        .unwrap();
        let hash = String::from_utf8(hash.stdout).unwrap().trim().to_owned();
        let trust = pki.path("trust");
        std::fs::create_dir(&trust).unwrap();
        std::fs::copy(pki.path("rogue-ca.pem"), trust.join(format!("{hash}.0"))).unwrap();
        let output = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "windows::artifact::tests::roots_in_the_default_certificate_directory_are_not_trusted", "--nocapture"])
            .env("DRT_TEST_ROGUE_DIR", pki.dir.path())
            .env("SSL_CERT_DIR", &trust)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        return;
    };
    let pki = Pki {
        dir: tempfile::tempdir_in(&directory).unwrap(),
    };
    for name in ["ca.pem", "tsa-ca.pem", "rogue-ca.pem", "rogue.exe"] {
        std::fs::copy(Path::new(&directory).join(name), pki.path(name)).unwrap();
    }
    // The directory really is trusted by a plain OpenSSL verification.
    checked(
        openssl()
            .args(["verify", "-CAfile"])
            .arg(pki.path("ca.pem"))
            .arg(Path::new(&directory).join("rogue-ca.pem")),
        "control: the rogue root verifies through the default directory",
    )
    .unwrap();
    let image = std::fs::read(pki.path("rogue.exe")).unwrap();
    let error = format!("{:#}", verify(&pki, &image, &pki.config()).unwrap_err());
    assert!(error.contains("certificate chain"), "{error}");
}

/// Certificates with fixed validity periods, which `openssl x509 -req` can only
/// set from OpenSSL 3.4 on. Dates are YYYYMMDDHHMMSSZ.
impl Pki {
    fn issue(
        &self,
        name: &str,
        ca: Option<&str>,
        subject: &str,
        extensions: &str,
        period: [&str; 2],
    ) {
        let mut command = openssl();
        command.args(["req", "-new", "-subj", subject]);
        Self::key_args(&mut command)
            .arg("-keyout")
            .arg(self.path(&format!("{name}.key")))
            .arg("-out")
            .arg(self.path(&format!("{name}.csr")));
        run(&mut command);
        let database = self.path(&format!("{name}.db"));
        std::fs::create_dir(&database).unwrap();
        std::fs::write(database.join("index.txt"), "").unwrap();
        std::fs::write(
            database.join("ca.cnf"),
            format!(
                "[ca]\ndefault_ca=d\n[d]\ndatabase={0}/index.txt\nnew_certs_dir={0}\nrand_serial=yes\ndefault_md=sha256\npolicy=p\nx509_extensions=e\n[p]\nC=optional\nO=optional\nCN=supplied\n[e]\n{extensions}\n",
                database.display()
            ),
        )
        .unwrap();
        let mut command = openssl();
        command
            .args(["ca", "-batch", "-notext", "-preserveDN", "-config"])
            .arg(database.join("ca.cnf"))
            .args(["-startdate", period[0], "-enddate", period[1]])
            .arg("-in")
            .arg(self.path(&format!("{name}.csr")))
            .arg("-keyfile")
            .arg(self.path(&format!("{}.key", ca.unwrap_or(name))))
            .arg("-out")
            .arg(self.path(&format!("{name}.pem")));
        match ca {
            Some(ca) => command.arg("-cert").arg(self.path(&format!("{ca}.pem"))),
            None => command.arg("-selfsign"),
        };
        run(&mut command);
    }

    /// An RFC 3161 token over `digest` that gives `time` as its genTime.
    fn token_at(&self, tsa: &str, digest: &[u8], time: &str) -> Vec<u8> {
        let algorithm = der::encode(0x30, &[der::encode(0x06, &SHA256_OID), vec![5, 0]].concat());
        let info = [
            der::encode(0x02, &[1]),
            der::encode(0x06, &[0x2A, 3, 4, 1]),
            der::encode(0x30, &[algorithm, der::encode(0x04, digest)].concat()),
            der::encode(0x02, &[1]),
            der::encode(0x18, time.as_bytes()),
        ];
        std::fs::write(self.path("tstinfo.der"), der::encode(0x30, &info.concat())).unwrap();
        run(openssl()
            .args(["cms", "-sign", "-binary", "-nodetach", "-nosmimecap"])
            .args(["-outform", "DER", "-md", "sha256"])
            .args(["-econtent_type", "1.2.840.113549.1.9.16.1.4"])
            .arg("-in")
            .arg(self.path("tstinfo.der"))
            .arg("-signer")
            .arg(self.path(&format!("{tsa}.pem")))
            .arg("-inkey")
            .arg(self.path(&format!("{tsa}.key")))
            .arg("-out")
            .arg(self.path("token.der")));
        std::fs::read(self.path("token.der")).unwrap()
    }
}

/// Verify a file signed and timestamped on 15 June 2020 by a signer valid from
/// 2019 to 2021, with a timestamp authority and root of the given periods.
fn verify_timestamped_in_2020(tsa: [&str; 2], tsa_root: [&str; 2]) -> Result<String> {
    const AUTHORITY: &str =
        "basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign";
    let leaf = |usage: &str| {
        format!(
            "basicConstraints=CA:FALSE\nkeyUsage=critical,digitalSignature\nextendedKeyUsage=critical,{usage}"
        )
    };
    let period = ["20190101000000Z", "20210101000000Z"];
    let pki = Pki::new();
    pki.issue("ca", None, "/CN=Test CA", AUTHORITY, period);
    pki.issue(
        "signer",
        Some("ca"),
        "/C=US/O=Test Org/CN=Test Signer",
        &leaf("codeSigning"),
        period,
    );
    pki.issue("tsa-ca", None, "/CN=Test Timestamp CA", AUTHORITY, tsa_root);
    pki.issue(
        "tsa",
        Some("tsa-ca"),
        "/CN=Test TSA",
        &leaf("timeStamping"),
        tsa,
    );
    let chain = bag(&pki, "chain.pem", &["ca.pem"]);
    let image = Build {
        pki: &pki,
        leaf: "signer",
        bag: &chain,
        tsa: None,
    }
    .signed_image(BODY);
    let mut file = Cursor::new(&image);
    let (offset, size) = pe_file(&mut file).unwrap().certificate.unwrap();
    let pkcs7 = pe_pkcs7(&mut file, offset, size).unwrap();
    let digest = Sha256::digest(signer_parts(&pkcs7).unwrap().signature);
    let token = pki.token_at("tsa", &digest, "20200615120000Z");
    let image = pe_image(BODY, Some(&attach_timestamp(&pkcs7, &token)));
    verify(&pki, &image, &pki.config())
}

#[test]
fn a_historical_timestamp_from_a_since_expired_authority_is_accepted() {
    let period = ["20190101000000Z", "20210101000000Z"];
    let signer = verify_timestamped_in_2020(period, period).unwrap();
    assert!(signer.contains("CN=Test Signer"), "{signer}");
}

#[test]
fn a_timestamp_outside_its_authoritys_validity_is_rejected() {
    let valid = ["20190101000000Z", "20210101000000Z"];
    let expired = ["20190101000000Z", "20200615115959Z"];
    let has_expired = "certificate has expired";
    // Valid today, but not when the timestamp was issued.
    let not_yet_valid = ["20200615120001Z", "20991231235959Z"];
    for (tsa, root, reason) in [
        (expired, valid, has_expired),
        (not_yet_valid, valid, "certificate is not yet valid"),
        (valid, expired, has_expired),
        (valid, not_yet_valid, "certificate is not yet valid"),
    ] {
        let error = format!("{:#}", verify_timestamped_in_2020(tsa, root).unwrap_err());
        assert!(
            error.contains("the timestamp authority's certificates") && error.contains(reason),
            "{tsa:?} {root:?}: {error}"
        );
    }
}
