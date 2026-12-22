//! Resolve one release source, acquire Nix/Hydra outputs, and sign locally.
use crate::{
    fetch, hash,
    installers::{InstallerDir, Meta, Platform},
    macos, provenance, sign, windows,
};
use anyhow::{Context, Result, ensure};
use std::{
    collections::HashSet,
    fs::{self, File, OpenOptions},
    io::{IsTerminal, Write},
    path::{Path, PathBuf},
    process::Command,
    sync::OnceLock,
};

mod parallel;

pub struct Options {
    pub installers_dir: PathBuf,
    pub source_version: String,
    pub environment: Option<String>,
    pub skip_linux: bool,
    pub gpg_user: Option<String>,
    pub skip_gpg: bool,
    pub no_gpg_pause: bool,
    pub skip_code_sign: bool,
    pub skip_darwin: bool,
    pub skip_darwin_legacy: bool,
    pub skip_windows: bool,
    pub verbose: bool,
}

fn nix_json(args: &[&str], verbose: bool) -> Result<serde_json::Value> {
    let mut command = Command::new("nix");
    command.args(args);
    if verbose {
        command.arg("--verbose");
    }
    let output = crate::progress::command_output(&mut command, verbose).context("running Nix")?;
    ensure!(
        output.status.success(),
        "nix {} failed ({}): {}",
        args.join(" "),
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).context("reading Nix JSON result")
}

struct Source {
    flake: String,
    rev: String,
    nar_hash: String,
    version: String,
    path: PathBuf,
    /// Whether the release environment is an experimental network.
    experimental: bool,
}

fn validate_reference(reference: &str) -> Result<()> {
    ensure!(
        !reference.is_empty()
            && reference
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"-._/".contains(&b)),
        "--version must be a Daedalus Git revision or tag"
    );
    Ok(())
}

fn resolve(reference: &str, verbose: bool) -> Result<Source> {
    validate_reference(reference)?;
    let requested = format!("github:input-output-hk/daedalus/{reference}");
    let data = nix_json(
        &[
            "flake",
            "metadata",
            "--json",
            "--no-write-lock-file",
            &requested,
        ],
        verbose,
    )?;
    let locked = &data["locked"];
    let rev = locked["rev"]
        .as_str()
        .context("Nix source has no resolved commit")?;
    ensure!(
        rev.len() == 40 && rev.bytes().all(|b| b.is_ascii_hexdigit()),
        "invalid resolved commit"
    );
    require_repository_revision(rev, "https://github.com/input-output-hk/daedalus.git")?;
    let nar_hash = locked["narHash"]
        .as_str()
        .context("Nix source has no NAR hash")?;
    ensure!(
        nar_hash.starts_with("sha256-"),
        "unexpected source hash algorithm"
    );
    let source_path = data["path"].as_str().context("Nix source path missing")?;
    // Read exactly the resolved source's package.json; never enumerate the store.
    let package: serde_json::Value =
        serde_json::from_slice(&fs::read(Path::new(source_path).join("package.json"))?)?;
    let version = package["version"]
        .as_str()
        .context("package.json has no version")?;
    let encoded_hash = nar_hash
        .replace('%', "%25")
        .replace('+', "%2B")
        .replace('/', "%2F")
        .replace('=', "%3D");
    Ok(Source {
        flake: format!("github:input-output-hk/daedalus/{rev}?narHash={encoded_hash}"),
        rev: rev.into(),
        nar_hash: nar_hash.into(),
        version: version.into(),
        path: source_path.into(),
        experimental: false,
    })
}

/// What the source's `packaging/experimental-networks.toml` says of a release
/// environment.
#[derive(Debug, PartialEq)]
struct Environment {
    /// The application version of the environment's build: the `version` of
    /// its table when it has one, otherwise the version in `package.json`.
    version: String,
    /// Whether the file has a table for the environment, which makes it an
    /// experimental network.
    experimental: bool,
}

fn read_environment(source_path: &Path, package_version: &str, env: &str) -> Result<Environment> {
    let file = Path::new(source_path).join("packaging/experimental-networks.toml");
    if !file.try_exists()? {
        return Ok(Environment {
            version: package_version.into(),
            experimental: false,
        });
    }
    let text = fs::read_to_string(&file).context("reading experimental-networks.toml")?;
    parse_environment(&text, package_version, env)
}

fn parse_environment(networks: &str, package_version: &str, env: &str) -> Result<Environment> {
    let table: toml::Table = networks
        .parse()
        .context("parsing experimental-networks.toml")?;
    let entry = table.get(env).and_then(|entry| entry.as_table());
    let version = match entry.and_then(|entry| entry.get("version")) {
        Some(version) => version
            .as_str()
            .with_context(|| {
                format!("version of {env} in experimental-networks.toml is not a string")
            })?
            .into(),
        None => package_version.into(),
    };
    Ok(Environment {
        version,
        experimental: entry.is_some(),
    })
}

fn require_repository_revision(rev: &str, repository: &str) -> Result<()> {
    // GitHub's archive endpoint can serve commits from any fork. Only refs
    // advertised by the upstream repository may authorize release source.
    let directory = tempfile::tempdir()?;
    for args in [
        vec!["init", "--bare", "--initial-branch=master"],
        vec![
            "fetch",
            "--quiet",
            "--filter=blob:none",
            "--no-tags",
            repository,
            "+refs/heads/*:refs/remotes/upstream/*",
            "+refs/tags/*:refs/tags/*",
        ],
    ] {
        let output = Command::new("git")
            .arg("-C")
            .arg(directory.path())
            .args(args)
            .output()
            .context("checking upstream source reachability with Git")?;
        ensure!(
            output.status.success(),
            "upstream source reachability check failed: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    let output = Command::new("git")
        .arg("-C")
        .arg(directory.path())
        .args([
            "for-each-ref",
            "--format=%(refname)",
            "--contains",
            rev,
            "refs/remotes/upstream",
            "refs/tags",
        ])
        .output()?;
    ensure!(
        output.status.success() && !output.stdout.is_empty(),
        "selected commit is not reachable from an upstream Daedalus branch or tag"
    );
    Ok(())
}

fn attribute(source: &Source, system: &str, package: &str, env: &str) -> String {
    format!("{}#packages.{system}.{package}-{env}", source.flake)
}

fn artifacts(directory: &Path, platform: Platform) -> Result<Vec<PathBuf>> {
    let mut result = Vec::new();
    for entry in fs::read_dir(directory)? {
        let entry = entry?;
        let name = entry.file_name();
        let Some(name) = name.to_str() else { continue };
        if !name.contains("-unsigned.") && Platform::from_filename(name) == Some(platform) {
            ensure!(
                entry.file_type()?.is_file(),
                "installer must be a regular file: {name}"
            );
            result.push(entry.path());
        }
    }
    ensure!(
        result.len() <= 1,
        "multiple {} artifacts in release directory",
        platform.display_name()
    );
    Ok(result)
}

fn is_signed(path: &Path, platform: Platform) -> Result<bool> {
    match platform {
        Platform::Windows => windows::file_is_signed(path),
        Platform::MacOsArm | Platform::MacOsX86 => match macos::package_is_release_ready(path) {
            Ok(signed) => Ok(signed),
            Err(error) => {
                crate::progress!("Existing macOS package signature is invalid: {error:#}");
                Ok(false)
            }
        },
        _ => Ok(false),
    }
}

fn validate_name(path: &Path, platform: Platform, source: &Source, env: &str) -> Result<()> {
    let name = path
        .file_name()
        .and_then(|n| n.to_str())
        .context("invalid installer name")?;
    ensure!(
        Platform::from_filename(name) == Some(platform),
        "wrong platform from builder: {name}"
    );
    let rev = provenance::rev_from_filename(name)
        .context("installer has no source revision in its filename")?;
    ensure!(
        rev.len() >= 7 && source.rev.starts_with(rev),
        "installer source does not match selected revision: {name}"
    );
    ensure!(
        name.starts_with(&format!("daedalus-{}-", source.version)),
        "installer version does not match selected source: {name}"
    );
    ensure!(
        name.contains(&format!("-{env}-{rev}-")),
        "installer environment does not match --env: {name}"
    );
    Ok(())
}

fn publish(staged: &Path, directory: &Path, existing: &[PathBuf]) -> Result<PathBuf> {
    let destination = directory.join(staged.file_name().context("missing artifact name")?);
    if destination.exists()
        && hash::hash_file(&destination)?.sha256 == hash::hash_file(staged)?.sha256
    {
        return Ok(destination);
    }
    // Only replace the artifact already checked for this platform, never another
    // unrecognized path. Candidate bytes are complete before existing files change.
    ensure!(
        !destination.try_exists()? || existing.contains(&destination),
        "output already exists: {}",
        destination.display()
    );
    let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
    std::io::copy(&mut File::open(staged)?, temporary.as_file_mut())?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = if destination.extension().is_some_and(|ext| ext == "bin") {
            0o755
        } else {
            0o644
        };
        temporary
            .as_file()
            .set_permissions(fs::Permissions::from_mode(mode))?;
    }
    temporary.as_file().sync_all()?;
    temporary.persist(&destination).map_err(|e| e.error)?;
    for old in existing {
        let signature = PathBuf::from(format!("{}.asc", old.display()));
        if signature.try_exists()? {
            fs::remove_file(signature)?;
        }
        if old != &destination {
            fs::remove_file(old)?;
        }
    }
    Ok(destination)
}

fn acquire_unsigned(
    flake_ref: &str,
    staging: &Path,
    platform: Platform,
    source: &Source,
    env: &str,
    verbose: bool,
    hydra: &OnceLock<std::result::Result<fetch::HydraRelease, String>>,
) -> Result<PathBuf> {
    if matches!(platform, Platform::MacOsArm | Platform::MacOsX86) {
        let runtime = tokio::runtime::Handle::current();
        let hydra = hydra
            .get_or_init(|| {
                runtime
                    .block_on(fetch::HydraRelease::find(&source.rev))
                    .map_err(|error| format!("{error:#}"))
            })
            .as_ref()
            .map_err(|error| anyhow::anyhow!("{error}"))?;
        let system = if platform == Platform::MacOsArm {
            "aarch64-darwin"
        } else {
            "x86_64-darwin"
        };
        let path = runtime.block_on(hydra.download(system, env, source.experimental, staging))?;
        validate_name(&path, platform, source, env)?;
        return Ok(path);
    }
    crate::progress!(
        "{}: building {package} (using cache when available)",
        platform.display_name(),
        package = flake_ref
            .split_once('#')
            .map_or(flake_ref, |(_, attr)| attr)
    );
    let mut args = vec!["build", "--json", "--no-link"];
    if verbose {
        args.push("-L");
    }
    args.push(flake_ref);
    let outputs = nix_json(&args, verbose)?;
    crate::progress!("{}: Nix output ready", platform.display_name());
    let outputs = outputs
        .as_array()
        .context("Nix build did not return an output array")?;
    ensure!(outputs.len() == 1, "expected one Nix build output");
    let output = Path::new(
        outputs[0]["outputs"]["out"]
            .as_str()
            .context("Nix build has no out path")?,
    );
    let products = fs::read_to_string(output.join("nix-support/hydra-build-products"))
        .context("reading exact Nix output's artifact manifest")?;
    let mut candidates = Vec::new();
    for line in products.lines() {
        let Some(path) = line.strip_prefix("file binary-dist ") else {
            continue;
        };
        let path = Path::new(path.trim_matches('"'));
        if Platform::from_filename(path.file_name().and_then(|n| n.to_str()).unwrap_or(""))
            == Some(platform)
        {
            ensure!(
                path.starts_with(output)
                    && path.is_file()
                    && path.canonicalize()?.starts_with(output.canonicalize()?),
                "invalid Nix build product path"
            );
            validate_name(path, platform, source, env)?;
            candidates.push(path.to_path_buf());
        }
    }
    ensure!(
        candidates.len() == 1,
        "expected one {} build product",
        platform.display_name()
    );
    let candidate = &candidates[0];
    let staged = staging.join(
        candidate
            .file_name()
            .context("build product filename missing")?,
    );
    fs::copy(candidate, &staged)?;
    Ok(staged)
}

/// Reject foreseeable interactive signing before any worker or Apple preflight.
/// Completed releases can still verify existing signatures without a terminal.
fn preflight_gpg(
    options: &Options,
    directory: &Path,
    targets: impl IntoIterator<Item = (Platform, bool)>,
) -> Result<()> {
    if options.skip_gpg || options.no_gpg_pause || std::io::stdin().is_terminal() {
        return Ok(());
    }
    for (platform, skip) in targets {
        if skip {
            continue;
        }
        let existing = artifacts(directory, platform)?;
        let Some(path) = existing.first() else {
            return parallel::require_gpg_terminal(false);
        };
        if !options.skip_code_sign
            && matches!(
                platform,
                Platform::Windows | Platform::MacOsArm | Platform::MacOsX86
            )
            && !is_signed(path, platform)?
        {
            return parallel::require_gpg_terminal(false);
        }
    }
    if InstallerDir::load(directory)?
        .installers
        .iter()
        .any(|installer| !installer.sig_path().is_file())
    {
        return parallel::require_gpg_terminal(false);
    }
    Ok(())
}

pub fn run(options: Options) -> Result<()> {
    let progress = crate::progress::Session::start()?;
    crate::progress!(
        "Resolving Daedalus source with Nix: {}",
        options.source_version
    );
    let mut source = resolve(&options.source_version, options.verbose)?;
    fs::create_dir_all(&options.installers_dir).context("creating release directory")?;
    let directory = options.installers_dir.canonicalize()?;
    ensure!(
        !directory.join("signing-probe.json").try_exists()?,
        "macOS compatibility probe output is not a release directory"
    );
    let lock = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(directory.join(".drt-sign.lock"))?;
    lock.try_lock()
        .context("another signing operation holds this release directory")?;
    let previous: Option<Meta> = if directory.join("meta.json").exists() {
        Some(serde_json::from_slice(&fs::read(
            directory.join("meta.json"),
        )?)?)
    } else {
        None
    };
    let env = options
        .environment
        .as_deref()
        .or_else(|| previous.as_ref().and_then(|m| m.env.as_deref()))
        .context("--env is required for a new release directory")?
        .to_owned();
    ensure!(
        !env.is_empty() && env.bytes().all(|b| b.is_ascii_lowercase() || b == b'-'),
        "invalid release environment"
    );
    let environment = read_environment(&source.path, &source.version, &env)?;
    source.version = environment.version;
    source.experimental = environment.experimental;
    ensure!(
        env != "pilot"
            || options.skip_code_sign
            || (options.skip_windows && options.skip_darwin && options.skip_darwin_legacy),
        "Pilot signing is not supported; no signing operation was started"
    );
    if let Some(previous) = &previous {
        ensure!(
            previous.gitrev.as_deref() == Some(&source.rev)
                && previous.version == source.version
                && previous.env.as_deref() == Some(env.as_str())
                && previous
                    .nar_hash
                    .as_deref()
                    .is_none_or(|hash| hash == source.nar_hash),
            "existing meta.json belongs to a different source, version or environment; choose a new directory"
        );
    }
    for entry in fs::read_dir(&directory)? {
        let entry = entry?;
        let name = entry.file_name();
        let name = name.to_string_lossy();
        if let Some(platform) = Platform::from_filename(&name) {
            if !name.contains("-unsigned.") {
                validate_name(&entry.path(), platform, &source, &env)?;
            }
        }
    }
    let meta = Meta {
        version: source.version.clone(),
        gitrev: Some(source.rev.clone()),
        nar_hash: Some(source.nar_hash.clone()),
        env: Some(env.clone()),
        eval_url: previous.and_then(|m| m.eval_url),
    };
    let mut metadata = tempfile::NamedTempFile::new_in(&directory)?;
    serde_json::to_writer_pretty(&mut metadata, &meta)?;
    metadata.write_all(b"\n")?;
    metadata.as_file().sync_all()?;
    metadata
        .persist(directory.join("meta.json"))
        .map_err(|e| e.error)?;
    crate::progress!(
        "Version: {}\nCommit: {}\nEnvironment: {env}",
        source.version,
        source.rev
    );

    let targets = [
        (
            Platform::LinuxBin,
            options.skip_linux,
            "x86_64-linux",
            "installer",
        ),
        (
            Platform::LinuxDeb,
            options.skip_linux,
            "x86_64-linux",
            "deb-installer",
        ),
        (
            Platform::LinuxRpm,
            options.skip_linux,
            "x86_64-linux",
            "rpm-installer",
        ),
        (
            Platform::LinuxArch,
            options.skip_linux,
            "x86_64-linux",
            "arch-installer",
        ),
        (
            Platform::Windows,
            options.skip_windows,
            "x86_64-linux",
            "installer-x86_64-windows",
        ),
        (
            Platform::MacOsArm,
            options.skip_darwin,
            "aarch64-darwin",
            "installer",
        ),
        (
            Platform::MacOsX86,
            options.skip_darwin_legacy,
            "x86_64-darwin",
            "installer",
        ),
    ];
    preflight_gpg(
        &options,
        &directory,
        targets
            .iter()
            .map(|(platform, skip, _, _)| (*platform, *skip)),
    )?;
    // Fail missing/invalid Apple credentials before Linux/Windows builds or
    // Hydra downloads, but keep completed and unsigned-only reruns credential-free.
    let mut ready_macos = HashSet::new();
    let mut macos_signer = None;
    if !options.skip_code_sign {
        for (platform, skip, _, _) in targets {
            if skip || !matches!(platform, Platform::MacOsArm | Platform::MacOsX86) {
                continue;
            }
            let existing = artifacts(&directory, platform)?;
            if existing
                .first()
                .map(|path| is_signed(path, platform))
                .transpose()?
                .unwrap_or(false)
            {
                ready_macos.insert(platform);
            } else if macos_signer.is_none() {
                macos_signer = Some(macos::ReleaseSigner::from_environment()?);
            }
        }
    }
    // Artifact Signing needs complete settings, jsign, java and a live Azure
    // token; check them now so a gap cannot surface after the builds.
    if !options.skip_code_sign
        && targets
            .iter()
            .any(|(platform, skip, _, _)| !skip && matches!(platform, Platform::Windows))
        && windows::selected_backend()? == windows::Backend::ArtifactSigning
    {
        windows::preflight_settings()?;
        let signed = artifacts(&directory, Platform::Windows)?
            .first()
            .map(|path| is_signed(path, Platform::Windows))
            .transpose()?
            .unwrap_or(false);
        if !signed {
            windows::preflight_token()?;
        }
    }
    let context = RunContext {
        source: &source,
        env: &env,
        directory: &directory,
        options: &options,
        macos_signer: macos_signer.as_ref(),
        ready_macos: &ready_macos,
        hydra: OnceLock::new(),
    };
    let workers = [
        ("Windows", vec![Platform::Windows]),
        ("macOS ARM", vec![Platform::MacOsArm]),
        ("macOS Intel", vec![Platform::MacOsX86]),
        (
            "Linux",
            vec![
                Platform::LinuxBin,
                Platform::LinuxDeb,
                Platform::LinuxRpm,
                Platform::LinuxArch,
            ],
        ),
    ]
    .into_iter()
    .map(|(name, platforms)| {
        let targets = targets
            .iter()
            .filter(|(platform, skip, _, _)| !skip && platforms.contains(platform))
            .map(|(platform, _, system, package)| (*platform, *system, *package))
            .collect();
        (name, targets)
    })
    .collect();
    let result = parallel::run(workers, |&(platform, system, package)| {
        context.target(platform, system, package)
    });
    // Metadata remains parent-owned; even partial failures retain their exact eval.
    if let Some(Ok(hydra)) = context.hydra.get() {
        let mut meta = meta;
        meta.eval_url = Some(hydra.eval_url());
        let mut metadata = tempfile::NamedTempFile::new_in(&directory)?;
        serde_json::to_writer_pretty(&mut metadata, &meta)?;
        metadata.write_all(b"\n")?;
        metadata.as_file().sync_all()?;
        metadata
            .persist(directory.join("meta.json"))
            .map_err(|e| e.error)?;
    }
    result?;
    progress.finish()?;
    if !options.skip_gpg {
        let user = options.gpg_user.or_else(|| std::env::var("GPG_USER").ok());
        let mut pending = Vec::new();
        for installer in InstallerDir::load(&directory)?.installers {
            if installer.sig_path().exists() {
                let status = Command::new("gpg2")
                    .arg("--verify")
                    .arg(installer.sig_path())
                    .arg(&installer.path)
                    .status()?;
                ensure!(
                    status.success(),
                    "existing GPG signature is invalid: {}",
                    installer.sig_path().display()
                );
            } else {
                pending.push(installer.path);
            }
        }
        if !pending.is_empty() {
            parallel::confirm_gpg(options.no_gpg_pause)?;
            for path in pending {
                println!("GPG: {}", path.display());
                sign::sign_file(&path, user.as_deref())?;
            }
        }
    }
    println!(
        "Release directory ready for verification: {}",
        directory.display()
    );
    Ok(())
}

struct RunContext<'a> {
    source: &'a Source,
    env: &'a str,
    directory: &'a Path,
    options: &'a Options,
    macos_signer: Option<&'a macos::ReleaseSigner>,
    ready_macos: &'a HashSet<Platform>,
    hydra: OnceLock<std::result::Result<fetch::HydraRelease, String>>,
}

impl RunContext<'_> {
    fn target(&self, platform: Platform, system: &str, package: &str) -> Result<()> {
        let source = self.source;
        let directory = self.directory;
        let options = self.options;
        let env = self.env;
        let existing = artifacts(directory, platform)?;
        let code_sign = !options.skip_code_sign
            && matches!(
                platform,
                Platform::Windows | Platform::MacOsArm | Platform::MacOsX86
            );
        if options.skip_code_sign && !existing.is_empty() {
            crate::progress!(
                "{}: code signing skipped, keeping existing {}",
                platform.display_name(),
                existing[0].display()
            );
            return Ok(());
        }
        if code_sign {
            if let Some(path) = existing.first() {
                crate::progress!("{}: checking existing signature", platform.display_name());
                if self.ready_macos.contains(&platform) || is_signed(path, platform)? {
                    crate::progress!(
                        "{}: verified signed, keeping {}",
                        platform.display_name(),
                        path.display()
                    );
                    return Ok(());
                }
            }
        }
        let staging = tempfile::Builder::new()
            .prefix(".drt-sign-")
            .tempdir_in(directory)?;
        let staged = if code_sign {
            match platform {
                Platform::Windows => sign::build_windows(
                    &attribute(source, system, "makeSignedInstaller-x86_64-windows", env),
                    staging.path(),
                    options.verbose,
                )?,
                _ => {
                    ensure!(
                        env != "pilot",
                        "Pilot signing remains gated on its shared-code seal proof"
                    );
                    let unsigned = acquire_unsigned(
                        &attribute(source, system, package, env),
                        staging.path(),
                        platform,
                        source,
                        env,
                        options.verbose,
                        &self.hydra,
                    )?;
                    let output_dir = staging.path().join("signed");
                    fs::create_dir(&output_dir)?;
                    let output =
                        output_dir.join(unsigned.file_name().context("missing package filename")?);
                    macos::sign_release(
                        self.macos_signer
                            .context("macOS signing preflight missing")?,
                        &unsigned,
                        &output,
                        &directory.join(".drt-macos").join(system),
                        &source.path.join("installers/entitlements.xml"),
                    )?;
                    output
                }
            }
        } else {
            acquire_unsigned(
                &attribute(source, system, package, env),
                staging.path(),
                platform,
                source,
                env,
                options.verbose,
                &self.hydra,
            )?
        };
        validate_name(&staged, platform, source, env)?;
        if code_sign {
            crate::progress!("{}: verifying signed output", platform.display_name());
            ensure!(
                is_signed(&staged, platform)?,
                "builder output does not have a valid release signature"
            );
        }
        let published = publish(&staged, directory, &existing)?;
        crate::progress!("{}: {}", platform.display_name(), published.display());
        Ok(())
    }
}

#[cfg(test)]
mod source_tests {
    use super::*;

    const NETWORKS: &str =
        "[dojo]\nversion = \"12.0.0\"\nnetwork = \"musashi\"\n\n[dojo.node]\nrev = \"abc\"\n";

    #[test]
    fn an_entry_with_a_version_gives_that_version_and_is_experimental() {
        assert_eq!(
            parse_environment(NETWORKS, "11.7.0", "dojo").unwrap(),
            Environment {
                version: "12.0.0".into(),
                experimental: true,
            }
        );
    }

    #[test]
    fn an_environment_without_an_entry_gives_the_package_version_and_is_a_release_network() {
        assert_eq!(
            parse_environment(NETWORKS, "11.7.0", "mainnet").unwrap(),
            Environment {
                version: "11.7.0".into(),
                experimental: false,
            }
        );
    }

    #[test]
    fn an_entry_without_a_version_gives_the_package_version_and_is_experimental() {
        assert_eq!(
            parse_environment("[dojo]\nnetwork = \"musashi\"\n", "11.7.0", "dojo").unwrap(),
            Environment {
                version: "11.7.0".into(),
                experimental: true,
            }
        );
    }

    #[test]
    fn a_source_without_the_networks_file_is_a_release_network() {
        let source = tempfile::tempdir().unwrap();
        assert_eq!(
            read_environment(source.path(), "11.7.0", "mainnet").unwrap(),
            Environment {
                version: "11.7.0".into(),
                experimental: false,
            }
        );
    }

    #[test]
    fn a_dojo_release_tag_is_an_accepted_reference() {
        validate_reference("dojo-12.0.1").unwrap();
        validate_reference("11.7.0").unwrap();
        assert!(validate_reference("dojo 12.0.1").is_err());
        assert!(validate_reference("").is_err());
    }

    #[test]
    fn a_dojo_artifact_passes_name_validation() {
        let source = Source {
            flake: String::new(),
            rev: "7cd045af4".repeat(5)[..40].into(),
            nar_hash: String::new(),
            version: "12.0.0".into(),
            path: PathBuf::new(),
            experimental: true,
        };
        let name = "daedalus-12.0.0-89476-dojo-7cd045af4-x86_64-windows.exe";
        validate_name(
            Path::new(name),
            Platform::from_filename(name).unwrap(),
            &source,
            "dojo",
        )
        .unwrap();
        let mainnet = Source {
            version: "11.7.0".into(),
            experimental: false,
            ..source
        };
        assert!(
            validate_name(
                Path::new(name),
                Platform::from_filename(name).unwrap(),
                &mainnet,
                "dojo"
            )
            .is_err()
        );
    }
    #[test]
    fn only_commits_reachable_from_advertised_branches_or_tags_are_accepted() {
        let upstream = tempfile::tempdir().unwrap();
        let git = |args: &[&str]| {
            let output = Command::new("git")
                .arg("-C")
                .arg(upstream.path())
                .args([
                    "-c",
                    "user.name=DRT test",
                    "-c",
                    "user.email=drt@example.invalid",
                    "-c",
                    "commit.gpgsign=false",
                ])
                .args(args)
                .output()
                .unwrap();
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stderr)
            );
            String::from_utf8(output.stdout).unwrap().trim().to_owned()
        };
        git(&["init", "--initial-branch=master"]);
        git(&["commit", "--allow-empty", "-m", "ancestor"]);
        let ancestor = git(&["rev-parse", "HEAD"]);
        git(&["commit", "--allow-empty", "-m", "branch tip"]);
        git(&["checkout", "--orphan", "tag-only"]);
        git(&["commit", "--allow-empty", "-m", "tag-only commit"]);
        let tagged = git(&["rev-parse", "HEAD"]);
        git(&[
            "-c",
            "tag.gpgSign=false",
            "tag",
            "-a",
            "release",
            "-m",
            "release",
        ]);
        git(&["checkout", "--orphan", "fork-only"]);
        git(&["commit", "--allow-empty", "-m", "unreachable fork commit"]);
        let fork = git(&["rev-parse", "HEAD"]);
        git(&["checkout", "master"]);
        git(&["branch", "-D", "tag-only", "fork-only"]);
        let repository = upstream.path().to_str().unwrap();
        require_repository_revision(&ancestor, repository).unwrap();
        require_repository_revision(&tagged, repository).unwrap();
        assert!(require_repository_revision(&fork, repository).is_err());
    }
}
