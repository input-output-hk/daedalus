//! Local standalone package signing, followed by resumable Apple notarization.
use super::{identity::Identity, notary, package};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{
    fs::{self, File, OpenOptions},
    path::Path,
};

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Attempt {
    schema_version: u32,
    input_sha256: String,
    entitlements_sha256: String,
    team_id: String,
    application_certificate_sha256: String,
    installer_certificate_sha256: String,
    signed_sha256: Option<String>,
}

pub(crate) struct Signer {
    team: String,
    application: Identity,
    installer: Identity,
    apple: notary::Apple,
}

impl Signer {
    pub(crate) fn from_environment() -> Result<Self> {
        let team = std::env::var("APPLE_TEAM_ID").context("set APPLE_TEAM_ID")?;
        ensure!(
            team.len() == 10 && team.bytes().all(|b| b.is_ascii_alphanumeric()),
            "invalid APPLE_TEAM_ID"
        );
        // Preflight both identities and notary credentials before expensive signing.
        crate::progress!(
            "macOS: validating signing identities and authenticating notarization credentials"
        );
        let application = Identity::load(true, &team)?;
        let installer = Identity::load(false, &team)?;
        let apple = notary::Apple::from_environment()?;
        Ok(Self {
            team,
            application,
            installer,
            apple,
        })
    }
}

pub(crate) fn sign(
    signer: &Signer,
    input: &Path,
    output: &Path,
    directory: &Path,
    entitlements: &Path,
) -> Result<()> {
    let Signer {
        team,
        application,
        installer,
        apple,
    } = signer;
    fs::create_dir_all(directory)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(directory, fs::Permissions::from_mode(0o700))?;
    }
    let lock = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(directory.join("attempt.lock"))?;
    lock.try_lock()
        .context("another process holds this macOS attempt")?;
    let checkpoint = directory.join("attempt.json");
    let mut expected = Attempt {
        schema_version: 3,
        input_sha256: crate::hash::hash_file(input)?.sha256,
        entitlements_sha256: crate::hash::hash_file(entitlements)?.sha256,
        team_id: team.clone(),
        application_certificate_sha256: application.fingerprint.clone(),
        installer_certificate_sha256: installer.fingerprint.clone(),
        signed_sha256: None,
    };
    if checkpoint.is_file() {
        let previous: Attempt = serde_json::from_slice(&fs::read(&checkpoint)?)?;
        ensure!(
            previous.schema_version == 3
                && previous.input_sha256 == expected.input_sha256
                && previous.entitlements_sha256 == expected.entitlements_sha256
                && previous.team_id == expected.team_id
                && previous.application_certificate_sha256
                    == expected.application_certificate_sha256
                && previous.installer_certificate_sha256 == expected.installer_certificate_sha256,
            "macOS attempt inputs or identities changed; retain this evidence and select a new release directory"
        );
        expected = previous;
    } else {
        notary::atomic_json(&checkpoint, &expected)?;
    }
    let signed = directory.join("signed.pkg");
    if let Some(hash) = &expected.signed_sha256 {
        crate::progress!("macOS: checking completed signing checkpoint");
        ensure!(
            crate::hash::hash_file(&signed)?.sha256 == *hash && super::package_is_signed(&signed)?,
            "signed macOS checkpoint package changed"
        );
    } else {
        ensure!(
            !directory.join("notary.json").try_exists()?,
            "notary state exists without a signed package checkpoint"
        );
        let workspace = tempfile::Builder::new()
            .prefix("work-")
            .tempdir_in(directory)?;
        crate::progress!("macOS: extracting unsigned Installer package");
        let template = package::extract(input, workspace.path())
            .context("extracting unsigned native Installer template")?;
        crate::progress!(
            "Signing macOS application: {}",
            template.app.file_name().unwrap().to_string_lossy()
        );
        application.sign(
            &template.app,
            // This is already an isolated extraction, never the input PKG.
            // Signing in place lets the outer resource walk see newly created
            // CodeResources files in resource-directory bundle templates.
            &template.app,
            team,
            Some(&fs::read_to_string(entitlements)?),
        )?;
        let rebuilt = workspace.path().join("rebuilt.pkg");
        crate::progress!("macOS: rebuilding Installer payload and signing package");
        template.rebuild(&rebuilt)?;
        let candidate = workspace.path().join("signed.pkg");
        installer.sign(&rebuilt, &candidate, team, None)?;
        File::open(&candidate)?.sync_all()?;
        fs::rename(candidate, &signed)?;
        expected.signed_sha256 = Some(crate::hash::hash_file(&signed)?.sha256);
        notary::atomic_json(&checkpoint, &expected)?;
        crate::progress!("macOS: application and Installer package signed");
    }
    let reconcile = std::env::var("APPLE_NOTARY_SUBMISSION_ID").ok();
    let retry_upload = std::env::var("APPLE_NOTARY_RETRY_UPLOAD").unwrap_or_default();
    ensure!(
        retry_upload.is_empty() || retry_upload == "1",
        "APPLE_NOTARY_RETRY_UPLOAD must be unset or 1"
    );
    let final_path = notary::finish_recovery(
        directory,
        &signed,
        apple,
        reconcile.as_deref(),
        retry_upload == "1",
    )?;
    crate::progress!("macOS: verifying notarized package");
    ensure!(
        super::package_is_signed(&final_path)? && notary::has_ticket(&final_path)?,
        "final macOS package signature/ticket verification failed"
    );
    fs::copy(&final_path, output)?;
    Ok(())
}
