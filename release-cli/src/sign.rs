//! GPG and local Windows code signing.
//!
//! * `sign_file`          — GPG detached-signature via `gpg2`
//! * `build_windows` — Windows installer assembly via a local token

use anyhow::{Context, Result, bail};
use std::io::{BufRead, BufReader, Read, Seek, Write};
use std::path::Path;
use std::process::{Command, Stdio};

/// GPG-sign `data` bytes, returning the armored detached signature.
///
/// Writes `data` to a temp file under `std::env::temp_dir()`, calls
/// `sign_file`, reads back the `.asc`, then removes the temp dir.
pub fn sign_data(data: &[u8], gpg_user: Option<&str>) -> Result<Vec<u8>> {
    let tmp = tempfile::tempdir()?;
    let data_path = tmp.path().join("data");
    std::fs::write(&data_path, data)?;
    sign_file(&data_path, gpg_user)?;
    std::fs::read(tmp.path().join("data.asc")).context("reading detached signature")
}

/// GPG clearsign `data` bytes, returning the signed message (armored).
///
/// Used to produce APT `InRelease` files, which are clearsigned `Release` files.
pub fn clearsign_data(data: &[u8], gpg_user: Option<&str>) -> Result<Vec<u8>> {
    let mut cmd = Command::new("gpg2");
    cmd.args(["--pinentry-mode", "loopback", "--clearsign", "--armor"]);
    if let Some(user) = gpg_user {
        cmd.arg("--local-user").arg(user);
    }
    let mut child = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .map_err(|e| anyhow::anyhow!("failed to spawn gpg2 --clearsign: {e}"))?;
    child.stdin.as_mut().unwrap().write_all(data)?;
    drop(child.stdin.take());
    let output = child.wait_with_output().context("gpg2 --clearsign wait")?;
    if !output.status.success() {
        anyhow::bail!("gpg2 --clearsign exited with {}", output.status);
    }
    Ok(output.stdout)
}

/// Export the armored GPG public key for `gpg_user` (or the default key if None).
pub fn export_public_key(gpg_user: Option<&str>) -> Result<Vec<u8>> {
    let mut cmd = Command::new("gpg2");
    cmd.args(["--armor", "--export"]);
    if let Some(user) = gpg_user {
        cmd.arg(user);
    }
    let output = cmd
        .output()
        .map_err(|e| anyhow::anyhow!("failed to spawn gpg2 --export: {e}"))?;
    if !output.status.success() {
        anyhow::bail!("gpg2 --export exited with {}", output.status);
    }
    if output.stdout.is_empty() {
        anyhow::bail!(
            "gpg2 --export produced no output — is the key in the keyring?\n\
             Hint: gpg2 --list-secret-keys"
        );
    }
    Ok(output.stdout)
}

/// GPG-sign `path`, producing `<path>.asc`.
///
/// `gpg_user` is passed as `--local-user` when supplied; otherwise
/// GPG uses the default secret key.  stdin/stdout/stderr are inherited
/// so that pinentry prompts work.
pub fn sign_file(path: &Path, gpg_user: Option<&str>) -> Result<()> {
    let path_str = path
        .to_str()
        .ok_or_else(|| anyhow::anyhow!("non-UTF-8 path: {}", path.display()))?;

    let mut cmd = Command::new("gpg2");
    cmd.args([
        "--pinentry-mode",
        "loopback",
        "--detach-sig",
        "--armor",
        "--sign",
    ]);
    if let Some(user) = gpg_user {
        cmd.arg("--local-user").arg(user);
    }
    cmd.arg(path_str);

    let status = cmd
        .status()
        .map_err(|e| anyhow::anyhow!("failed to spawn gpg2: {e}"))?;

    if !status.success() {
        bail!("gpg2 exited with {} for {}", status, path.display());
    }
    Ok(())
}

/// Obtain and run the selected Windows builder. Its payload comes from Nix,
/// never from an extracted CI installer. Token operations stay sequential.
pub fn build_windows(flake_ref: &str, staging: &Path, verbose: bool) -> Result<std::path::PathBuf> {
    eprintln!("Windows: checking Nix builder signing protocol");
    let protocol = Command::new("nix")
        .args([
            "eval",
            "--json",
            &format!("{flake_ref}.localSigningProtocol"),
        ])
        .stderr(if verbose {
            Stdio::inherit()
        } else {
            Stdio::piped()
        })
        .output()
        .context("checking Windows local signing protocol")?;
    anyhow::ensure!(
        protocol.status.success() && protocol.stdout == b"1\n",
        "selected revision does not support local Windows signing protocol 1; select a commit containing this release's DRT integration: {}",
        String::from_utf8_lossy(&protocol.stderr)
    );
    let mut command = Command::new("nix");
    eprintln!("Windows: building installer payload (using cache when available)");
    if verbose {
        eprintln!("Windows builder: {flake_ref}");
    }
    command
        .arg("run")
        .env("DRT_WINDOWS_SIGNER", std::env::current_exe()?)
        .env("DRT_WINDOWS_WORK_DIR", staging);
    if verbose {
        command.args(["-L", "--verbose"]);
    }
    command.arg(flake_ref);
    // A file avoids a full stderr pipe blocking the builder while stdout is
    // consumed for phase updates. It is private and removed after the attempt.
    let mut diagnostics = tempfile::tempfile()?;
    let mut child = command
        .stderr(if verbose {
            Stdio::inherit()
        } else {
            Stdio::from(diagnostics.try_clone()?)
        })
        .stdout(Stdio::piped())
        .spawn()
        .context("running Windows installer builder")?;
    let mut final_path = None;
    let mut signing_payload = false;
    let mut assembling = false;
    let mut stdout_tail = std::collections::VecDeque::new();
    let stdout = child
        .stdout
        .take()
        .context("missing Windows builder stdout")?;
    for line in BufReader::new(stdout).lines() {
        let line = line.context("reading Windows builder output")?;
        if verbose {
            eprintln!("{line}");
        } else if line.starts_with("Signing:") && !signing_payload {
            eprintln!("Windows: signing payload files");
            signing_payload = true;
        } else if line.starts_with("~~~ Generating installer") {
            eprintln!("Windows: assembling NSIS installer");
            assembling = true;
        } else if assembling && line.starts_with("Signing:") {
            eprintln!("Windows: signing final installer");
            assembling = false;
        }
        if let Some(path) = line.trim().strip_prefix("Final installer: ") {
            final_path = Some(path.to_owned());
        }
        if stdout_tail.len() == 20 {
            stdout_tail.pop_front();
        }
        stdout_tail.push_back(line);
    }
    let status = child
        .wait()
        .context("waiting for Windows installer builder")?;
    if !status.success() {
        diagnostics.rewind()?;
        let mut stderr = String::new();
        diagnostics.read_to_string(&mut stderr)?;
        bail!(
            "Windows builder failed ({status}):\n{}\n{stderr}",
            stdout_tail.into_iter().collect::<Vec<_>>().join("\n")
        );
    }
    let path = final_path
        .as_deref()
        .context("Windows builder did not report its final installer")?;
    let path = Path::new(path);
    anyhow::ensure!(
        path.is_absolute() && path.extension().is_some_and(|ext| ext == "exe"),
        "invalid final Windows installer path"
    );
    let staged = staging.join(path.file_name().context("installer filename missing")?);
    if path != staged {
        std::fs::copy(path, &staged).context("staging signed Windows installer")?;
    }
    Ok(staged)
}
