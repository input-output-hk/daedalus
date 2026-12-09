//! Runtime-only credentials. No private material enters Nix inputs or state.
use anyhow::{Context, Result, ensure};
use apple_codesign::{
    AppleCertificate, CertificateProfile, SettingsScope, SigningSettings, UnifiedSigner,
    cryptography::{InMemoryPrivateKey, parse_pfx_data},
};
use sha2::{Digest, Sha256};
use std::{fs, path::Path};
use x509_certificate::{CapturedX509Certificate, Sign};
use zeroize::Zeroizing;

pub(super) struct Identity {
    certificate: CapturedX509Certificate,
    key: InMemoryPrivateKey,
    pub fingerprint: String,
}

impl Identity {
    pub fn load(application: bool, team: &str) -> Result<Self> {
        let (path_var, password_var, role) = if application {
            (
                "APPLE_CODESIGN_P12",
                "APPLE_CODESIGN",
                CertificateProfile::DeveloperIdApplication,
            )
        } else {
            (
                "APPLE_SIGN_P12",
                "APPLE_SIGN",
                CertificateProfile::DeveloperIdInstaller,
            )
        };
        let path = std::env::var_os(path_var).with_context(|| format!("set {path_var}"))?;
        let password = Zeroizing::new(
            std::env::var(password_var).with_context(|| format!("set {password_var}"))?,
        );
        let data = Zeroizing::new(fs::read(path).with_context(|| format!("reading {path_var}"))?);
        let (certificate, key) = parse_pfx_data(&data, password.as_str())
            .with_context(|| format!("opening {path_var}: check the password in {password_var}"))?;
        ensure!(
            certificate.apple_guess_profile() == Some(role),
            "{path_var} has the wrong Developer ID certificate role"
        );
        ensure!(
            certificate.time_constraints_valid(None),
            "{path_var} certificate has expired or is not yet valid"
        );
        ensure!(
            certificate.chains_to_apple_root_ca(),
            "{path_var} does not chain to an Apple root"
        );
        ensure!(
            certificate.apple_team_id().as_deref() == Some(team),
            "{path_var} team differs from APPLE_TEAM_ID"
        );
        ensure!(
            certificate.public_key_data() == key.public_key_data(),
            "{path_var} certificate and private key do not match"
        );
        let fingerprint = hex::encode(Sha256::digest(certificate.constructed_data()));
        Ok(Self {
            certificate,
            key,
            fingerprint,
        })
    }

    pub fn sign(
        &self,
        input: &Path,
        output: &Path,
        team: &str,
        entitlements: Option<&str>,
    ) -> Result<()> {
        let mut settings = SigningSettings::default();
        settings.set_signing_key(&self.key, self.certificate.clone());
        settings
            .chain_apple_certificates()
            .context("resolving Apple signing chain")?;
        settings.set_team_id(team);
        settings.set_time_stamp_url("http://timestamp.apple.com/ts01")?;
        if let Some(xml) = entitlements {
            settings.set_for_notarization(true);
            settings.set_entitlements_xml(SettingsScope::Main, xml)?;
            configure_nested(&mut settings, input, input, xml)?;
            super::validate_input_tree(input, &input.canonicalize()?)?;
        } else {
            super::checked_xar(input)?;
        }
        UnifiedSigner::new(settings)
            .sign_path(input, output)
            .context("signing local macOS artifact")?;
        if entitlements.is_some() {
            let mut binaries = Vec::new();
            super::verify_tree(output, &output.canonicalize()?, &mut binaries)?;
            ensure!(
                !binaries.is_empty(),
                "application contains no signed Mach-O code"
            );
        } else {
            super::xar::correct_rsa_signature(output, &self.key)?;
            ensure!(
                super::package_is_signed(output)?,
                "package signature failed verification"
            );
        }
        Ok(())
    }
}

fn configure_nested(
    settings: &mut SigningSettings<'_>,
    root: &Path,
    path: &Path,
    xml: &str,
) -> Result<()> {
    let metadata = fs::symlink_metadata(path)?;
    if !metadata.is_dir() {
        return Ok(());
    }
    let relative = path.strip_prefix(root)?;
    // Electron child apps need the same JIT permissions as the outer app.
    // Backend binaries receive hardened runtime without Electron's entitlements.
    if path != root
        && path.extension().is_some_and(|e| e == "app")
        && relative.starts_with("Contents/Frameworks")
    {
        settings.set_entitlements_xml(
            SettingsScope::Path(relative.to_string_lossy().into_owned()),
            xml,
        )?;
    }
    for entry in fs::read_dir(path)? {
        configure_nested(settings, root, &entry?.path(), xml)?;
    }
    Ok(())
}
