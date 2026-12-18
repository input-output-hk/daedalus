//! Local PKCS#11 Authenticode signing. PIN management is deliberately absent.
use anyhow::{Context, Result, bail, ensure};
use clap::{Args, Subcommand};
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

#[derive(Subcommand)]
pub enum WindowsCommand {
    /// List public token certificates without logging in.
    Inspect(ModuleArgs),
    /// Sign and verify one PE file, preserving the input and existing output.
    Sign {
        #[command(flatten)]
        signing: SigningArgs,
        #[arg(long)]
        input: PathBuf,
        #[arg(long)]
        output: PathBuf,
    },
    /// Binary stdin/stdout adapter used by the Windows installer builder.
    SignStream(SigningArgs),
}

#[derive(Args)]
pub struct ModuleArgs {
    /// Vendor PKCS#11 library; private keys remain on the token.
    #[arg(long, env = "WIN_PKCS11_MODULE")]
    module: PathBuf,
}

#[derive(Args)]
pub struct SigningArgs {
    #[command(flatten)]
    module: ModuleArgs,
    /// PKCS#11 private-key URI, including a token and object ID.
    #[arg(long, env = "WIN_PKCS11_KEY")]
    key: String,
    /// Public signing certificate and optional intermediate certificates (PEM).
    #[arg(long, env = "WIN_SIGN_CERT")]
    certificate: PathBuf,
    /// PIN source file; contents are never placed in command arguments.
    #[arg(long, env = "WIN_SIGN_PIN_FILE")]
    pin_file: PathBuf,
    /// libp11 OpenSSL engine shared library.
    #[arg(long, env = "WIN_PKCS11_ENGINE")]
    engine: PathBuf,
    /// RFC3161 timestamp service. A timestamp is required.
    #[arg(
        long,
        env = "WIN_TIMESTAMP_URL",
        default_value = "http://timestamp.digicert.com"
    )]
    timestamp_url: String,
    /// Description embedded in the Authenticode signature.
    #[arg(long, env = "WIN_SIGN_DESCRIPTION", default_value = "IOG signed file")]
    description: String,
    /// Publisher URL embedded in the Authenticode signature.
    #[arg(long, env = "WIN_SIGN_URL", default_value = "https://iog.io")]
    publisher_url: String,
    /// Additional public intermediate certificates to embed (PEM).
    #[arg(long, env = "WIN_SIGN_CHAIN")]
    chain: Option<PathBuf>,
    /// Trust roots for signature verification (defaults to system roots).
    #[arg(long, env = "WIN_SIGN_CA_FILE")]
    ca_file: Option<PathBuf>,
}

pub fn run(command: WindowsCommand) -> Result<()> {
    match command {
        WindowsCommand::Inspect(module) => {
            let output = checked(
                Command::new("pkcs11-tool")
                    .arg("--module")
                    .arg(module.module)
                    .args(["--list-objects", "--type", "cert"]),
                "reading public token certificates",
            )?;
            io::stdout().write_all(&output.stdout)?;
            io::stderr().write_all(&output.stderr)?;
            Ok(())
        }
        WindowsCommand::Sign {
            signing,
            input,
            output,
        } => signing.sign(&input, &output),
        WindowsCommand::SignStream(signing) => {
            tracing::debug!("signing Windows binary stream");
            let workspace = tempfile::tempdir()?;
            let input = workspace.path().join("input.exe");
            let output = workspace.path().join("output.exe");
            io::copy(&mut io::stdin().lock(), &mut std::fs::File::create(&input)?)?;
            signing.sign(&input, &output)?;
            io::copy(&mut std::fs::File::open(output)?, &mut io::stdout().lock())?;
            Ok(())
        }
    }
}

impl SigningArgs {
    fn sign(&self, input: &Path, output: &Path) -> Result<()> {
        ensure!(input.is_file(), "signing input is not a file");
        ensure!(
            !output.try_exists()?,
            "output already exists: {}",
            output.display()
        );
        ensure!(
            self.key.starts_with("pkcs11:")
                && self.key.contains("token=")
                && self.key.contains("id=")
                && !self.key.to_ascii_lowercase().contains("pin-"),
            "key must be a PKCS#11 URI selecting token and ID, without PIN attributes"
        );
        for (label, path) in [
            ("PKCS#11 module", &self.module.module),
            ("PKCS#11 engine", &self.engine),
            ("certificate", &self.certificate),
            ("PIN file", &self.pin_file),
        ] {
            ensure!(path.is_file(), "{label} is not a file: {}", path.display());
        }
        let parent = output
            .parent()
            .filter(|p| !p.as_os_str().is_empty())
            .unwrap_or(Path::new("."));
        let workspace = tempfile::tempdir_in(parent)?;
        let candidate = workspace.path().join("signed.exe");
        let certificate = checked(
            Command::new("openssl")
                .args(["x509", "-in"])
                .arg(&self.certificate)
                .args(["-noout", "-checkend", "0", "-fingerprint", "-sha256"]),
            "checking signing certificate validity and identity",
        )?;
        let fingerprint = String::from_utf8(certificate.stdout)?;
        let fingerprint = fingerprint
            .lines()
            .find_map(|line| {
                line.strip_prefix("sha256 Fingerprint=")
                    .or_else(|| line.strip_prefix("SHA256 Fingerprint="))
            })
            .context("OpenSSL did not return the signing certificate fingerprint")?
            .replace(':', "");
        ensure!(
            fingerprint.len() == 64 && fingerprint.bytes().all(|b| b.is_ascii_hexdigit()),
            "invalid certificate fingerprint"
        );

        let mut command = Command::new("osslsigncode");
        command
            .args(["sign", "-engine"])
            .arg(&self.engine)
            .arg("-pkcs11module")
            .arg(&self.module.module)
            .arg("-key")
            .arg(&self.key)
            .arg("-certs")
            .arg(&self.certificate)
            .arg("-readpass")
            .arg(&self.pin_file)
            .args(["-h", "sha256", "-ts"])
            .arg(&self.timestamp_url)
            .arg("-n")
            .arg(&self.description)
            .arg("-i")
            .arg(&self.publisher_url)
            .arg("-in")
            .arg(input)
            .arg("-out")
            .arg(&candidate);
        if let Some(chain) = &self.chain {
            command.arg("-ac").arg(chain);
        }
        // One signing attempt only. Authentication errors never trigger a retry.
        checked(&mut command, "signing Windows file")?;
        let mut verify = Command::new("osslsigncode");
        verify
            .args(["verify", "-in"])
            .arg(&candidate)
            .arg("-require-leaf-hash")
            .arg(format!("SHA256:{fingerprint}"));
        if let Some(ca_file) = &self.ca_file {
            verify
                .arg("-CAfile")
                .arg(ca_file)
                .arg("-TSA-CAfile")
                .arg(ca_file);
        }
        checked(&mut verify, "verifying Windows signature and timestamp")?;
        let staged = tempfile::NamedTempFile::new_in(parent)?;
        std::fs::copy(&candidate, staged.path())?;
        staged
            .persist_noclobber(output)
            .map_err(|error| error.error)
            .context("publishing verified Windows signature without overwriting output")?;
        Ok(())
    }
}

fn checked(command: &mut Command, operation: &str) -> Result<Output> {
    let output = command
        .output()
        .with_context(|| format!("{operation}: could not start tool"))?;
    if !output.status.success() {
        let diagnostics = format!(
            "{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        let lower = diagnostics.to_ascii_lowercase();
        if lower.contains("ckr_pin_expired")
            || lower.contains("pin expired")
            || lower.contains("pin has expired")
        {
            bail!("HSM PIN expired; handle it outside DRT. No PIN change or retry was attempted.");
        }
        bail!(
            "{operation} failed ({}):\n{diagnostics}\nNo automatic retry or PIN change was attempted.",
            output.status
        );
    }
    Ok(output)
}

/// Verify an existing artifact without loading the vendor library or logging in.
/// The expected public certificate is required so another publisher's signature
/// cannot make DRT skip our release signing step.
pub fn file_is_signed(input: &Path) -> Result<bool> {
    let certificate = std::env::var_os("WIN_SIGN_CERT")
        .context("set WIN_SIGN_CERT to verify existing Windows installers")?;
    let output = checked(
        Command::new("openssl")
            .args(["x509", "-in"])
            .arg(certificate)
            .args(["-noout", "-fingerprint", "-sha256"]),
        "reading expected Windows signer",
    )?;
    let text = String::from_utf8(output.stdout)?;
    let fingerprint = text
        .lines()
        .find_map(|line| {
            line.strip_prefix("sha256 Fingerprint=")
                .or_else(|| line.strip_prefix("SHA256 Fingerprint="))
        })
        .context("OpenSSL did not return a signing certificate fingerprint")?
        .replace(':', "");
    ensure!(
        fingerprint.len() == 64 && fingerprint.bytes().all(|b| b.is_ascii_hexdigit()),
        "invalid certificate fingerprint"
    );
    let mut command = Command::new("osslsigncode");
    command
        .args(["verify", "-in"])
        .arg(input)
        .arg("-require-leaf-hash")
        .arg(format!("SHA256:{fingerprint}"));
    if let Some(ca) = std::env::var_os("WIN_SIGN_CA_FILE") {
        command.arg("-CAfile").arg(&ca).arg("-TSA-CAfile").arg(ca);
    }
    let output = command
        .output()
        .context("verifying existing Windows installer")?;
    if !output.status.success() {
        crate::progress!(
            "Existing Windows installer has no valid matching signature; rebuilding it."
        );
    }
    Ok(output.status.success())
}
