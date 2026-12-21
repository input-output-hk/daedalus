//! Local Authenticode signing through a PKCS#11 token (osslsigncode) or
//! Microsoft Artifact Signing (jsign). PIN management is deliberately absent.
use anyhow::{Context, Result, bail, ensure};
use clap::{Args, Parser, Subcommand};
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

mod artifact;
use artifact::{access_token, jsign_command, verify_signature};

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

/// Signing backend, selected at run time.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Backend {
    /// Hardware token through osslsigncode and a PKCS#11 engine.
    Pkcs11,
    /// Microsoft Artifact Signing through jsign.
    ArtifactSigning,
}

/// Accepts an empty value, which counts as unset like it does for the
/// string-valued `WIN_*` variables; clap would otherwise reject it.
fn path_arg(value: &str) -> Result<PathBuf, String> {
    Ok(PathBuf::from(value))
}

/// An empty value counts as unset, like the other `WIN_*` variables.
fn parse_backend(value: &str) -> Result<Backend, String> {
    match value.trim() {
        "" | "pkcs11" => Ok(Backend::Pkcs11),
        "artifact-signing" => Ok(Backend::ArtifactSigning),
        other => Err(format!(
            "unknown signing backend '{other}'; use pkcs11 or artifact-signing"
        )),
    }
}

#[derive(Args)]
pub struct SigningArgs {
    /// Signing backend: pkcs11 (hardware token, the default) or artifact-signing.
    #[arg(long, env = "WIN_SIGN_BACKEND", value_parser = parse_backend, default_value = "pkcs11")]
    backend: Backend,
    /// Vendor PKCS#11 library; private keys remain on the token (pkcs11 backend).
    #[arg(long, env = "WIN_PKCS11_MODULE", value_parser = path_arg)]
    module: Option<PathBuf>,
    /// PKCS#11 private-key URI, including a token and object ID (pkcs11 backend).
    #[arg(long, env = "WIN_PKCS11_KEY")]
    key: Option<String>,
    /// Public signing certificate and optional intermediate certificates, PEM (pkcs11 backend).
    #[arg(long, env = "WIN_SIGN_CERT", value_parser = path_arg)]
    certificate: Option<PathBuf>,
    /// PIN source file; contents are never placed in command arguments (pkcs11 backend).
    #[arg(long, env = "WIN_SIGN_PIN_FILE", value_parser = path_arg)]
    pin_file: Option<PathBuf>,
    /// libp11 OpenSSL engine shared library (pkcs11 backend).
    #[arg(long, env = "WIN_PKCS11_ENGINE", value_parser = path_arg)]
    engine: Option<PathBuf>,
    /// RFC3161 timestamp service. A timestamp is required. Defaults to
    /// http://timestamp.digicert.com (pkcs11) or http://timestamp.acs.microsoft.com
    /// (artifact-signing).
    #[arg(long, env = "WIN_TIMESTAMP_URL")]
    timestamp_url: Option<String>,
    /// Description embedded in the Authenticode signature. Defaults to
    /// "IOG signed file" for pkcs11; omitted for artifact-signing when unset.
    #[arg(long, env = "WIN_SIGN_DESCRIPTION")]
    description: Option<String>,
    /// Publisher URL embedded in the Authenticode signature. Defaults to
    /// https://iog.io for pkcs11; omitted for artifact-signing when unset.
    #[arg(long, env = "WIN_SIGN_URL")]
    publisher_url: Option<String>,
    /// Additional public intermediate certificates to embed, PEM (pkcs11 backend).
    #[arg(long, env = "WIN_SIGN_CHAIN", value_parser = path_arg)]
    chain: Option<PathBuf>,
    /// Trust roots for signature verification (pkcs11: defaults to system roots;
    /// artifact-signing: required, the code signing roots of the account's CA).
    #[arg(long, env = "WIN_SIGN_CA_FILE", value_parser = path_arg)]
    ca_file: Option<PathBuf>,
    #[command(flatten)]
    artifact: ArtifactArgs,
}

/// Microsoft Artifact Signing settings. Nothing here has a built-in identity:
/// the endpoint, account and certificate profile always come from the caller.
#[derive(Args, Default)]
pub struct ArtifactArgs {
    /// Artifact Signing endpoint, for example <region>.codesigning.azure.net.
    #[arg(long, env = "WIN_ARTIFACT_ENDPOINT")]
    artifact_endpoint: Option<String>,
    /// Artifact Signing account name.
    #[arg(long, env = "WIN_ARTIFACT_ACCOUNT")]
    artifact_account: Option<String>,
    /// Certificate profile name within the account.
    #[arg(long, env = "WIN_ARTIFACT_PROFILE")]
    artifact_profile: Option<String>,
    /// jsign jar (7.x, TRUSTEDSIGNING store support).
    #[arg(long, env = "WIN_JSIGN_JAR", value_parser = path_arg)]
    jsign_jar: Option<PathBuf>,
    /// Java launcher used to run jsign.
    #[arg(long, env = "WIN_JAVA", default_value = "java", value_parser = path_arg)]
    java: PathBuf,
    /// Azure CLI used to obtain the Artifact Signing access token.
    #[arg(long, env = "WIN_AZ", default_value = "az", value_parser = path_arg)]
    az: PathBuf,
    /// Full subject of the signing certificate, for example
    /// "CN=Example Signer,O=Example Org,L=City,ST=State,C=US". Compared exactly,
    /// in any component order. Required: it is what makes a signature ours.
    #[arg(long, env = "WIN_ARTIFACT_SUBJECT")]
    artifact_subject: Option<String>,
    /// Trust roots for the RFC 3161 timestamp token (defaults to WIN_SIGN_CA_FILE).
    #[arg(long, env = "WIN_SIGN_TSA_CA_FILE", value_parser = path_arg)]
    tsa_ca_file: Option<PathBuf>,
}

/// Reads the same environment variables clap reads for the subcommands, so
/// code outside `drt windows` sees one configuration.
#[derive(Parser)]
#[command(no_binary_name = true)]
struct EnvSettings {
    #[command(flatten)]
    signing: SigningArgs,
}

const DEFAULT_PKCS11_TIMESTAMP: &str = "http://timestamp.digicert.com";
const DEFAULT_ARTIFACT_TIMESTAMP: &str = "http://timestamp.acs.microsoft.com";
const TOKEN_ENV: &str = "DRT_AZURE_TOKEN";
const TOKEN_RESOURCE: &str = "https://codesigning.azure.net";

/// The backend and settings chosen by the environment, for callers outside
/// the `windows` subcommands.
fn environment() -> Result<SigningArgs> {
    Ok(EnvSettings::try_parse_from(std::iter::empty::<String>())
        .map_err(|error| anyhow::anyhow!("{error}"))?
        .signing)
}

pub fn selected_backend() -> Result<Backend> {
    Ok(environment()?.backend)
}

/// Fail before any build starts when Artifact Signing is selected but its
/// settings are incomplete: every setting, the roots, jsign, java and az.
pub fn preflight_settings() -> Result<()> {
    let signing = environment()?;
    if signing.backend == Backend::ArtifactSigning {
        signing.artifact.resolve(signing.ca_file.as_deref())?;
    }
    Ok(())
}

/// Fail before any build starts when no Azure access token can be obtained.
pub fn preflight_token() -> Result<()> {
    let signing = environment()?;
    if signing.backend == Backend::ArtifactSigning {
        let config = signing.artifact.resolve(signing.ca_file.as_deref())?;
        access_token(&config.az)?;
    }
    Ok(())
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
            signing.sign_stream(&mut io::stdin().lock(), &mut io::stdout().lock())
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
        let parent = output
            .parent()
            .filter(|p| !p.as_os_str().is_empty())
            .unwrap_or(Path::new("."));
        match self.backend {
            Backend::Pkcs11 => self.sign_pkcs11(input, output, parent),
            Backend::ArtifactSigning => self.sign_artifact(input, output, parent),
        }
    }

    /// Stdin-to-stdout adapter: the data goes through a private work directory
    /// and nothing but the verified signed bytes is written.
    fn sign_stream(&self, input: &mut impl Read, output: &mut impl Write) -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let unsigned = workspace.path().join("input.exe");
        let signed = workspace.path().join("output.exe");
        io::copy(input, &mut std::fs::File::create(&unsigned)?)?;
        self.sign(&unsigned, &signed)?;
        io::copy(&mut std::fs::File::open(signed)?, output)?;
        Ok(())
    }

    fn sign_artifact(&self, input: &Path, output: &Path, parent: &Path) -> Result<()> {
        let config = self.artifact.resolve(self.ca_file.as_deref())?;
        let workspace = tempfile::tempdir_in(parent)?;
        // jsign signs in place, so it works on a private copy.
        let candidate = workspace.path().join("signed.exe");
        std::fs::copy(input, &candidate).context("copying Windows file for signing")?;
        let token = access_token(&config.az)?;
        let mut command = jsign_command(
            &config,
            self.timestamp_url
                .as_deref()
                .unwrap_or(DEFAULT_ARTIFACT_TIMESTAMP),
            self.description.as_deref(),
            self.publisher_url.as_deref(),
            &candidate,
        );
        command.env(TOKEN_ENV, &token);
        // One signing attempt only. Authentication errors never trigger a retry.
        checked(&mut command, "signing Windows file with Artifact Signing")?;
        let signer = verify_signature(&candidate, &config)
            .context("verifying Windows signature and timestamp")?;
        crate::progress!("Windows file signed by {signer}");
        publish(&candidate, parent, output)
    }

    fn sign_pkcs11(&self, input: &Path, output: &Path, parent: &Path) -> Result<()> {
        let missing: Vec<&str> = [
            (
                "WIN_PKCS11_MODULE",
                self.module
                    .as_ref()
                    .is_some_and(|p| !p.as_os_str().is_empty()),
            ),
            (
                "WIN_PKCS11_ENGINE",
                self.engine
                    .as_ref()
                    .is_some_and(|p| !p.as_os_str().is_empty()),
            ),
            (
                "WIN_SIGN_CERT",
                self.certificate
                    .as_ref()
                    .is_some_and(|p| !p.as_os_str().is_empty()),
            ),
            (
                "WIN_SIGN_PIN_FILE",
                self.pin_file
                    .as_ref()
                    .is_some_and(|p| !p.as_os_str().is_empty()),
            ),
            ("WIN_PKCS11_KEY", self.key.is_some()),
        ]
        .into_iter()
        .filter(|(_, set)| !set)
        .map(|(name, _)| name)
        .collect();
        ensure!(
            missing.is_empty(),
            "the pkcs11 backend needs these settings: {}",
            missing.join(", ")
        );
        let (Some(module), Some(engine), Some(certificate_path), Some(pin_file), Some(key)) = (
            &self.module,
            &self.engine,
            &self.certificate,
            &self.pin_file,
            &self.key,
        ) else {
            unreachable!("missing settings were reported above");
        };
        ensure!(
            key.starts_with("pkcs11:")
                && key.contains("token=")
                && key.contains("id=")
                && !key.to_ascii_lowercase().contains("pin-"),
            "key must be a PKCS#11 URI selecting token and ID, without PIN attributes"
        );
        for (label, path) in [
            ("PKCS#11 module", module),
            ("PKCS#11 engine", engine),
            ("certificate", certificate_path),
            ("PIN file", pin_file),
        ] {
            ensure!(path.is_file(), "{label} is not a file: {}", path.display());
        }
        let workspace = tempfile::tempdir_in(parent)?;
        let candidate = workspace.path().join("signed.exe");
        let certificate = checked(
            Command::new("openssl")
                .args(["x509", "-in"])
                .arg(certificate_path)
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
            .arg(engine)
            .arg("-pkcs11module")
            .arg(module)
            .arg("-key")
            .arg(key)
            .arg("-certs")
            .arg(certificate_path)
            .arg("-readpass")
            .arg(pin_file)
            .args(["-h", "sha256", "-ts"])
            .arg(
                self.timestamp_url
                    .as_deref()
                    .unwrap_or(DEFAULT_PKCS11_TIMESTAMP),
            )
            .arg("-n")
            .arg(self.description.as_deref().unwrap_or("IOG signed file"))
            .arg("-i")
            .arg(self.publisher_url.as_deref().unwrap_or("https://iog.io"))
            .arg("-in")
            .arg(input)
            .arg("-out")
            .arg(&candidate);
        if let Some(chain) = self.chain.as_ref().filter(|p| !p.as_os_str().is_empty()) {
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
        if let Some(ca_file) = self.ca_file.as_ref().filter(|p| !p.as_os_str().is_empty()) {
            verify
                .arg("-CAfile")
                .arg(ca_file)
                .arg("-TSA-CAfile")
                .arg(ca_file);
        }
        checked(&mut verify, "verifying Windows signature and timestamp")?;
        publish(&candidate, parent, output)
    }
}

fn publish(candidate: &Path, parent: &Path, output: &Path) -> Result<()> {
    let staged = tempfile::NamedTempFile::new_in(parent)?;
    std::fs::copy(candidate, staged.path())?;
    staged
        .persist_noclobber(output)
        .map_err(|error| error.error)
        .context("publishing verified Windows signature without overwriting output")?;
    Ok(())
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
    let signing = environment()?;
    if signing.backend == Backend::ArtifactSigning {
        let config = signing.artifact.resolve(signing.ca_file.as_deref())?;
        return match verify_signature(input, &config) {
            Ok(_) => Ok(true),
            Err(error) => {
                crate::progress!(
                    "Existing Windows installer has no valid matching signature ({error:#}); rebuilding it."
                );
                Ok(false)
            }
        };
    }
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
    if let Some(ca) = std::env::var_os("WIN_SIGN_CA_FILE").filter(|v| !v.is_empty()) {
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
