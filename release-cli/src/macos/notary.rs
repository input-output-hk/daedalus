//! Crash-safe notarization. Never retry an upload whose submission ID was lost.
use anyhow::{Context, Result, ensure};
use apple_codesign::{
    notarization::Notarizer,
    stapling::{Stapler, xar_notarization_trailer},
};
use serde::{Deserialize, Serialize};
use std::{
    fs::{self, File},
    io::{Read, Seek, SeekFrom, Write},
    path::Path,
    time::Duration,
};

mod asp;

pub(super) fn encode_key(issuer: &str, id: &str, private_key: &Path, output: &Path) -> Result<()> {
    let key = app_store_connect::UnifiedApiKey::from_ecdsa_pem_path(issuer, id, private_key)
        .context("reading App Store Connect .p8 key")?;
    // Validate usable signing material before writing an output file.
    let _: app_store_connect::ConnectTokenEncoder = key.clone().try_into()?;
    let json = zeroize::Zeroizing::new(key.to_json_string()?);
    let mut options = File::options();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options
        .open(output)
        .context("creating new private API-key file (parent must exist)")?;
    file.write_all(json.as_bytes())?;
    file.write_all(b"\n")?;
    file.sync_all()?;
    println!("Notary key configuration: {}", output.display());
    Ok(())
}

pub(super) trait Service {
    fn submit(
        &self,
        package: &Path,
        record_id: &mut dyn FnMut(&str) -> Result<()>,
    ) -> Result<String>;
    fn wait(&self, id: &str) -> Result<bool>;
    fn log(&self, id: &str) -> Result<serde_json::Value>;
    fn ticket(&self, package: &Path) -> Result<Vec<u8>>;
}

pub(super) struct Apple {
    authentication: Authentication,
    timeout: Duration,
}

enum Authentication {
    ApiKey {
        notary: Notarizer,
        client: Box<app_store_connect::AppStoreConnectClient>,
    },
    Password(asp::Client),
}

#[derive(Debug, PartialEq)]
enum AuthenticationKind {
    ApiKey,
    Password,
}

fn authentication_kind(user: bool, password: bool, key: bool) -> Result<AuthenticationKind> {
    ensure!(
        user == password,
        "APPLE_NOTARY_USER and APPLE_NOTARY_PASS must be supplied together"
    );
    if user {
        Ok(AuthenticationKind::Password)
    } else {
        ensure!(
            key,
            "set APPLE_NOTARY_USER/APPLE_NOTARY_PASS and APPLE_TEAM_ID, or APPLE_NOTARY_KEY_FILE"
        );
        Ok(AuthenticationKind::ApiKey)
    }
}

impl Apple {
    pub fn from_environment() -> Result<Self> {
        let user = std::env::var("APPLE_NOTARY_USER").ok();
        let password = std::env::var("APPLE_NOTARY_PASS")
            .ok()
            .map(zeroize::Zeroizing::new);
        let path = std::env::var_os("APPLE_NOTARY_KEY_FILE");
        let authentication =
            match authentication_kind(user.is_some(), password.is_some(), path.is_some())? {
                AuthenticationKind::Password => Authentication::Password(asp::Client::new(
                    user.unwrap(),
                    password.unwrap(),
                    std::env::var("APPLE_TEAM_ID").context("set APPLE_TEAM_ID")?,
                )?),
                AuthenticationKind::ApiKey => {
                    let path = path.unwrap();
                    let encoder =
                        app_store_connect::UnifiedApiKey::from_json_path(&path)?.try_into()?;
                    Authentication::ApiKey {
                        notary: Notarizer::from_api_key(Path::new(&path))
                            .context("opening Apple notary API key")?,
                        client: Box::new(app_store_connect::AppStoreConnectClient::new(encoder)?),
                    }
                }
            };
        let seconds = std::env::var("APPLE_NOTARY_TIMEOUT_SECONDS")
            .unwrap_or_else(|_| "1800".into())
            .parse::<u64>()?;
        ensure!(
            (1..=86400).contains(&seconds),
            "invalid APPLE_NOTARY_TIMEOUT_SECONDS"
        );
        if let Authentication::Password(client) = &authentication {
            // Fail bad credentials before signing code or recording upload intent.
            client.authenticate()?;
        }
        Ok(Self {
            authentication,
            timeout: Duration::from_secs(seconds),
        })
    }
}

impl Service for Apple {
    fn submit(
        &self,
        package: &Path,
        record_id: &mut dyn FnMut(&str) -> Result<()>,
    ) -> Result<String> {
        match &self.authentication {
            Authentication::Password(client) => client.submit(package, record_id),
            Authentication::ApiKey { client, .. } => {
                let hash = crate::hash::hash_file(package)?.sha256;
                let name = package
                    .file_name()
                    .and_then(|n| n.to_str())
                    .context("invalid notary package filename")?;
                let submission = client.create_submission(&hash, name)?;
                asp::Client::upload(package, submission, record_id)
            }
        }
    }
    fn wait(&self, id: &str) -> Result<bool> {
        match &self.authentication {
            Authentication::Password(client) => client.wait(id, self.timeout),
            Authentication::ApiKey { notary, .. } => Ok(notary
                .wait_on_notarization(id, self.timeout)?
                .into_result()
                .is_ok()),
        }
    }
    fn log(&self, id: &str) -> Result<serde_json::Value> {
        match &self.authentication {
            Authentication::Password(client) => client.log(id),
            Authentication::ApiKey { notary, .. } => Ok(notary.fetch_notarization_log(id)?),
        }
    }
    fn ticket(&self, package: &Path) -> Result<Vec<u8>> {
        Ok(Stapler::new()?.lookup_ticket_for_xar(&mut super::checked_xar(package)?)?)
    }
}

#[derive(Default, Deserialize, Serialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct State {
    schema_version: u32,
    submitted_sha256: String,
    upload_intended: bool,
    submission_id: Option<String>,
    #[serde(default = "legacy_upload_complete")]
    upload_complete: bool,
    #[serde(default)]
    previous_submissions: Vec<String>,
    accepted: bool,
    rejected: bool,
    final_sha256: Option<String>,
}

fn legacy_upload_complete() -> bool {
    true
}

pub(super) fn atomic_json(path: &Path, data: &impl Serialize) -> Result<()> {
    let parent = path.parent().context("checkpoint parent missing")?;
    let mut file = tempfile::NamedTempFile::new_in(parent)?;
    serde_json::to_writer_pretty(&mut file, data)?;
    file.write_all(b"\n")?;
    file.as_file().sync_all()?;
    file.persist(path).map_err(|e| e.error)?;
    File::open(parent)?.sync_all()?;
    Ok(())
}

fn valid_id(id: &str) -> Result<()> {
    ensure!(
        id.len() == 36
            && id
                .bytes()
                .enumerate()
                .all(|(index, b)| if [8, 13, 18, 23].contains(&index) {
                    b == b'-'
                } else {
                    b.is_ascii_hexdigit()
                }),
        "invalid Apple submission ID"
    );
    Ok(())
}

fn bind_log(log: &serde_json::Value, id: &str, hash: &str) -> Result<()> {
    ensure!(
        log["sha256"]
            .as_str()
            .is_some_and(|s| s.eq_ignore_ascii_case(hash)),
        "Apple log does not match the submitted package SHA-256"
    );
    ensure!(
        log["jobId"].as_str() == Some(id),
        "Apple log submission ID mismatch"
    );
    Ok(())
}

#[cfg(test)]
pub(super) fn finish(
    directory: &Path,
    signed: &Path,
    service: &impl Service,
    reconcile_id: Option<&str>,
) -> Result<std::path::PathBuf> {
    finish_recovery(directory, signed, service, reconcile_id, false)
}

pub(super) fn finish_recovery(
    directory: &Path,
    signed: &Path,
    service: &impl Service,
    reconcile_id: Option<&str>,
    retry_upload: bool,
) -> Result<std::path::PathBuf> {
    let checkpoint = directory.join("notary.json");
    let hash = crate::hash::hash_file(signed)?.sha256;
    let mut state: State = if checkpoint.is_file() {
        let state: State = serde_json::from_slice(&fs::read(&checkpoint)?)?;
        ensure!(
            state.schema_version == 1 && state.submitted_sha256 == hash,
            "notary checkpoint input changed"
        );
        state
    } else {
        State {
            schema_version: 1,
            submitted_sha256: hash.clone(),
            ..Default::default()
        }
    };
    let final_path = directory.join("final.pkg");
    if let Some(expected) = &state.final_sha256 {
        ensure!(
            crate::hash::hash_file(&final_path)?.sha256 == *expected && has_ticket(&final_path)?,
            "final notarized package changed"
        );
        return Ok(final_path);
    }
    ensure!(
        !state.rejected,
        "Apple rejected this package; see notary-log.json; fix the cause and use a new attempt directory"
    );
    if retry_upload && state.upload_intended && !state.upload_complete {
        let id = state.submission_id.take().context(
            "cannot retry an upload with an unknown submission ID; reconcile with Apple first",
        )?;
        state.previous_submissions.push(id);
        state.upload_intended = false;
        atomic_json(&checkpoint, &state)?;
    }
    if state.submission_id.is_none() {
        if let Some(id) = reconcile_id {
            valid_id(id)?;
            ensure!(
                state.upload_intended,
                "cannot reconcile an attempt that has not submitted"
            );
            let log = service.log(id)?;
            bind_log(&log, id, &hash)?;
            state.submission_id = Some(id.to_owned());
            state.upload_complete = true;
            atomic_json(&checkpoint, &state)?;
        } else {
            ensure!(
                !state.upload_intended,
                "previous Apple upload has an unknown outcome; reconcile its ID using APPLE_NOTARY_SUBMISSION_ID (DRT will verify Apple's log against these exact bytes)"
            );
            state.upload_intended = true;
            atomic_json(&checkpoint, &state)?;
            crate::progress!("macOS: uploading signed package to Apple for notarization");
            let id = service.submit(signed, &mut |id| {
                valid_id(id)?;
                state.submission_id = Some(id.to_owned());
                atomic_json(&checkpoint, &state)?;
                crate::progress!("Apple notarization submission (saved before upload): {id}");
                Ok(())
            }).context("Apple upload did not complete; retain the attempt and its recorded ID; APPLE_NOTARY_RETRY_UPLOAD=1 explicitly starts a new submission of the same bytes when an ID is known")?;
            valid_id(&id)?;
            ensure!(
                state.submission_id.as_deref() == Some(&id),
                "Apple upload returned a different submission ID"
            );
            state.submission_id = Some(id);
            state.upload_complete = true;
            atomic_json(&checkpoint, &state)?;
        }
    }
    ensure!(
        state.upload_complete,
        "Apple submission {} was recorded but its upload did not complete; rerun with APPLE_NOTARY_RETRY_UPLOAD=1 to explicitly resubmit these exact bytes",
        state.submission_id.as_deref().unwrap_or("unknown")
    );
    let id = state
        .submission_id
        .as_deref()
        .context("missing submission ID")?;
    crate::progress!("Apple notarization submission: {id}");
    if !state.accepted {
        crate::progress!(
            "macOS: waiting for Apple notarization (rerun the same command to resume after timeout)"
        );
        let accepted = service.wait(id).context(
            "waiting for notarization; rerun the same command to resume this submission",
        )?;
        let log = service.log(id)?;
        // Always retain rejection details, even when Apple's response is malformed.
        atomic_json(&directory.join("notary-log.json"), &log)?;
        bind_log(&log, id, &hash)?;
        state.accepted = accepted && log["status"].as_str() == Some("Accepted");
        state.rejected = !state.accepted;
        atomic_json(&checkpoint, &state)?;
        ensure!(
            state.accepted,
            "Apple rejected the package; see {}",
            directory.join("notary-log.json").display()
        );
    } else {
        let log: serde_json::Value =
            serde_json::from_slice(&fs::read(directory.join("notary-log.json"))?)?;
        bind_log(&log, id, &hash)?;
        ensure!(
            log["status"].as_str() == Some("Accepted"),
            "accepted notarization log changed"
        );
    }
    // A ticket propagation error leaves Accepted intact, so reruns only retry this lookup.
    crate::progress!("macOS: notarization accepted ({id})");
    crate::progress!("macOS: retrieving and stapling Apple notarization ticket");
    let ticket = service.ticket(signed).context("notarization accepted but ticket unavailable; rerun to retry stapling without uploading again")?;
    ensure!(
        !ticket.is_empty() && ticket.len() <= 4 * 1024 * 1024,
        "invalid notarization ticket length"
    );
    let mut candidate = tempfile::NamedTempFile::new_in(directory)?;
    std::io::copy(&mut File::open(signed)?, &mut candidate)?;
    candidate.write_all(&xar_notarization_trailer(&ticket)?)?;
    candidate.as_file().sync_all()?;
    candidate.persist(&final_path).map_err(|e| e.error)?;
    ensure!(has_ticket(&final_path)?, "stapled ticket missing");
    state.final_sha256 = Some(crate::hash::hash_file(&final_path)?.sha256);
    atomic_json(&checkpoint, &state)?;
    crate::progress!("macOS: notarized package stapled and verified");
    Ok(final_path)
}

/// Validate the package trailer's framing. Apple native validation checks trust.
pub(super) fn has_ticket(path: &Path) -> Result<bool> {
    let mut file = File::open(path)?;
    let size = file.metadata()?.len();
    if size < 32 {
        return Ok(false);
    }
    file.seek(SeekFrom::End(-16))?;
    let mut trailer = [0; 16];
    file.read_exact(&mut trailer)?;
    if &trailer[..8] != b"t8lr\x01\x00\x02\x00" {
        return Ok(false);
    }
    let length = u64::from(u32::from_le_bytes(trailer[8..12].try_into()?));
    if length == 0 || length > 4 * 1024 * 1024 || length + 32 > size || trailer[12..] != [0; 4] {
        return Ok(false);
    }
    file.seek(SeekFrom::Start(size - length - 32))?;
    file.read_exact(&mut trailer)?;
    Ok(&trailer == b"t8lr\x01\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\x00")
}

#[cfg(test)]
mod tests {
    use super::*;
    use anyhow::bail;
    #[test]
    fn password_authentication_is_selected_without_a_key_and_partial_pairs_fail() {
        assert_eq!(
            authentication_kind(true, true, false).unwrap(),
            AuthenticationKind::Password
        );
        assert_eq!(
            authentication_kind(true, true, true).unwrap(),
            AuthenticationKind::Password
        );
        assert_eq!(
            authentication_kind(false, false, true).unwrap(),
            AuthenticationKind::ApiKey
        );
        assert!(authentication_kind(true, false, true).is_err());
        assert!(authentication_kind(false, true, true).is_err());
        assert!(authentication_kind(false, false, false).is_err());
    }
    #[test]
    fn encoded_key_is_usable_private_and_never_overwrites() {
        use std::os::unix::fs::PermissionsExt;
        let directory = tempfile::tempdir().unwrap();
        let input = directory.path().join("generated-test-key.p8");
        let generated = std::process::Command::new("openssl")
            .args([
                "genpkey",
                "-algorithm",
                "EC",
                "-pkeyopt",
                "ec_paramgen_curve:P-256",
                "-out",
            ])
            .arg(&input)
            .output()
            .unwrap();
        assert!(generated.status.success());
        let output = directory.path().join("notary-key.json");
        encode_key(
            "12345678-1234-1234-1234-123456789abc",
            "DRTTEST123",
            &input,
            &output,
        )
        .unwrap();
        assert_eq!(
            fs::metadata(&output).unwrap().permissions().mode() & 0o777,
            0o600
        );
        let key = app_store_connect::UnifiedApiKey::from_json_path(&output).unwrap();
        let _: app_store_connect::ConnectTokenEncoder = key.try_into().unwrap();
        let bytes = fs::read(&output).unwrap();
        assert!(encode_key("other", "other", &input, &output).is_err());
        assert_eq!(bytes, fs::read(output).unwrap());
    }
    use std::cell::{Cell, RefCell};
    const ID: &str = "12345678-1234-1234-1234-123456789abc";
    struct Mock {
        submits: Cell<usize>,
        polls: Cell<usize>,
        tickets: Cell<usize>,
        fail_upload: bool,
        fail_after_id: Cell<bool>,
        fail_ticket: Cell<bool>,
        timeout: Cell<bool>,
        accepted: bool,
        hash: RefCell<String>,
    }
    impl Mock {
        fn new(path: &Path) -> Self {
            Self {
                submits: Cell::new(0),
                polls: Cell::new(0),
                tickets: Cell::new(0),
                fail_upload: false,
                fail_after_id: Cell::new(false),
                fail_ticket: Cell::new(false),
                timeout: Cell::new(false),
                accepted: true,
                hash: RefCell::new(crate::hash::hash_file(path).unwrap().sha256),
            }
        }
    }
    impl Service for Mock {
        fn submit(
            &self,
            _: &Path,
            record_id: &mut dyn FnMut(&str) -> Result<()>,
        ) -> Result<String> {
            self.submits.set(self.submits.get() + 1);
            if self.fail_upload {
                bail!("interrupted upload");
            }
            record_id(ID)?;
            ensure!(!self.fail_after_id.replace(false), "interrupted S3 upload");
            Ok(ID.into())
        }
        fn wait(&self, _: &str) -> Result<bool> {
            self.polls.set(self.polls.get() + 1);
            ensure!(!self.timeout.replace(false), "timeout");
            Ok(self.accepted)
        }
        fn log(&self, _: &str) -> Result<serde_json::Value> {
            Ok(
                serde_json::json!({"sha256":*self.hash.borrow(), "jobId": ID, "status":if self.accepted {"Accepted"} else {"Invalid"}}),
            )
        }
        fn ticket(&self, _: &Path) -> Result<Vec<u8>> {
            self.tickets.set(self.tickets.get() + 1);
            ensure!(!self.fail_ticket.replace(false), "ticket pending");
            Ok(b"synthetic signed ticket".to_vec())
        }
    }
    fn fixture() -> (tempfile::TempDir, std::path::PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        let pkg = dir.path().join("signed.pkg");
        fs::write(&pkg, b"signed package bytes").unwrap();
        (dir, pkg)
    }
    #[test]
    fn accepted_staple_failure_resumes_without_polling_or_resubmitting() {
        let (dir, pkg) = fixture();
        let mock = Mock::new(&pkg);
        mock.fail_ticket.set(true);
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        let final_path = finish(dir.path(), &pkg, &mock, None).unwrap();
        assert!(has_ticket(&final_path).unwrap());
        finish(dir.path(), &pkg, &mock, None).unwrap();
        assert_eq!(
            (mock.submits.get(), mock.polls.get(), mock.tickets.get()),
            (1, 1, 2)
        );
        fs::write(final_path, b"tampered").unwrap();
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
    }
    #[test]
    fn timeout_preserves_submission_and_changed_inputs_are_rejected() {
        let (dir, pkg) = fixture();
        let mock = Mock::new(&pkg);
        mock.timeout.set(true);
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        finish(dir.path(), &pkg, &mock, None).unwrap();
        assert_eq!((mock.submits.get(), mock.polls.get()), (1, 2));
        fs::write(&pkg, b"changed").unwrap();
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
    }
    #[test]
    fn ambiguous_upload_requires_digest_bound_reconciliation() {
        let (dir, pkg) = fixture();
        let mut mock = Mock::new(&pkg);
        mock.fail_upload = true;
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        assert_eq!(mock.submits.get(), 1);
        *mock.hash.borrow_mut() = "wrong digest".into();
        assert!(finish(dir.path(), &pkg, &mock, Some(ID)).is_err());
        *mock.hash.borrow_mut() = crate::hash::hash_file(&pkg).unwrap().sha256;
        finish(dir.path(), &pkg, &mock, Some(ID)).unwrap();
        assert_eq!(mock.submits.get(), 1);
    }
    #[test]
    fn failed_upload_retains_id_and_requires_explicit_digest_bound_resubmission() {
        let (dir, pkg) = fixture();
        let mock = Mock::new(&pkg);
        mock.fail_after_id.set(true);
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        let state: State =
            serde_json::from_slice(&fs::read(dir.path().join("notary.json")).unwrap()).unwrap();
        assert_eq!(state.submission_id.as_deref(), Some(ID));
        assert!(!state.upload_complete);
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        assert_eq!(mock.submits.get(), 1);
        fs::write(&pkg, b"changed bytes").unwrap();
        assert!(finish_recovery(dir.path(), &pkg, &mock, None, true).is_err());
        fs::write(&pkg, b"signed package bytes").unwrap();
        finish_recovery(dir.path(), &pkg, &mock, None, true).unwrap();
        assert_eq!(mock.submits.get(), 2);
        let state: State =
            serde_json::from_slice(&fs::read(dir.path().join("notary.json")).unwrap()).unwrap();
        assert_eq!(state.previous_submissions, [ID]);
        assert!(state.upload_complete);
    }
    #[test]
    fn rejection_retains_log_and_never_staples_or_reuploads() {
        let (dir, pkg) = fixture();
        let mut mock = Mock::new(&pkg);
        mock.accepted = false;
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        assert!(dir.path().join("notary-log.json").is_file());
        assert!(finish(dir.path(), &pkg, &mock, None).is_err());
        assert_eq!((mock.submits.get(), mock.tickets.get()), (1, 0));
    }
}
