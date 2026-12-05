//! Native acceptance evidence, run by the operator on their own Mac.
use super::{new_output, promote, write_json};
use anyhow::{ensure, Context, Result};
use serde::Serialize;
use std::fs::{self, File};
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
struct Check {
    program: String,
    arguments: Vec<String>,
    exit_code: Option<i32>,
    success: bool,
    stdout: String,
    stderr: String,
    error: Option<String>,
}

fn run(program: &str, args: &[String]) -> Check {
    // File-backed capture avoids unbounded output allocations. sudo can still
    // prompt on the operator's terminal; no password is collected by DRT.
    let result = (|| -> Result<_> {
        let mut stdout = tempfile::tempfile()?;
        let mut stderr = tempfile::tempfile()?;
        let status = Command::new(program)
            .args(args)
            .env("LC_ALL", "C")
            .stdin(Stdio::inherit())
            .stdout(stdout.try_clone()?)
            .stderr(stderr.try_clone()?)
            .status()?;
        fn captured(file: &mut File) -> Result<String> {
            use std::io::{Seek, SeekFrom};
            file.seek(SeekFrom::Start(0))?;
            let mut bytes = Vec::new();
            file.take(1024 * 1024).read_to_end(&mut bytes)?;
            let mut text = String::from_utf8_lossy(&bytes).into_owned();
            if file.metadata()?.len() > 1024 * 1024 {
                text.push_str("\n[output truncated at 1 MiB]\n");
            }
            Ok(text)
        }
        Ok((status, captured(&mut stdout)?, captured(&mut stderr)?))
    })();
    match result {
        Ok((status, stdout, stderr)) => Check {
            program: program.into(),
            arguments: args.to_vec(),
            exit_code: status.code(),
            success: status.success(),
            stdout,
            stderr,
            error: None,
        },
        Err(error) => Check {
            program: program.into(),
            arguments: args.to_vec(),
            exit_code: None,
            success: false,
            stdout: String::new(),
            stderr: String::new(),
            error: Some(format!("{error:#}")),
        },
    }
}

// Keep the installation gate here so tests exercise the same orchestration
// used on macOS, without executing any native or privileged program.
fn checks(
    package: &Path,
    install: bool,
    apps: &[PathBuf],
    mut execute: impl FnMut(&str, &[String]) -> Check,
) -> Vec<Check> {
    let package = package.to_string_lossy().into_owned();
    let mut results = Vec::new();
    for (program, arguments) in [
        ("/usr/bin/sw_vers", vec![]),
        ("/usr/bin/uname", vec!["-m"]),
        ("/usr/sbin/pkgutil", vec!["--check-signature", &package]),
        (
            "/usr/sbin/spctl",
            vec!["--assess", "--type", "install", "--verbose=4", &package],
        ),
        (
            "/usr/bin/xcrun",
            vec!["stapler", "validate", "-v", &package],
        ),
    ] {
        let arguments: Vec<String> = arguments.into_iter().map(String::from).collect();
        results.push(execute(program, &arguments));
    }
    if install && results.iter().all(|r| r.success) {
        let args = [
            "/usr/sbin/installer",
            "-pkg",
            &package,
            "-target",
            "/",
            "-verboseR",
        ]
        .map(String::from);
        let installed = execute("/usr/bin/sudo", &args);
        let success = installed.success;
        results.push(installed);
        if success {
            for app in apps {
                let args = vec![
                    "--verify".into(),
                    "--deep".into(),
                    "--strict".into(),
                    "--verbose=4".into(),
                    app.to_string_lossy().into_owned(),
                ];
                results.push(execute("/usr/bin/codesign", &args));
                let args = vec![
                    "--assess".into(),
                    "--type".into(),
                    "execute".into(),
                    "--verbose=4".into(),
                    app.to_string_lossy().into_owned(),
                ];
                results.push(execute("/usr/sbin/spctl", &args));
            }
        }
    }
    results
}

pub(super) fn validate_package(
    input: &Path,
    expected: &str,
    output: &Path,
    install: bool,
    apps: &[PathBuf],
) -> Result<()> {
    ensure!(
        cfg!(target_os = "macos"),
        "validate-package must run locally on macOS"
    );
    ensure!(
        expected.len() == 64 && expected.bytes().all(|b| b.is_ascii_hexdigit()),
        "--sha256 must be a 64-character hexadecimal digest"
    );
    ensure!(
        !install || !apps.is_empty(),
        "--install requires --installed-app"
    );
    ensure!(
        apps.iter()
            .all(|p| p.is_absolute() && p.extension().is_some_and(|e| e == "app")),
        "installed app paths must be absolute .app paths"
    );
    ensure!(
        input.is_file() && input.extension().is_some_and(|e| e == "pkg"),
        "input must be a flat .pkg file"
    );
    let workspace = new_output(output)?;
    let package = workspace.path().join("package.pkg");
    fs::copy(input, &package).context("copying package for independent validation")?;
    let digest = crate::hash::hash_file(&package)?.sha256;
    ensure!(
        digest.eq_ignore_ascii_case(expected),
        "package SHA-256 does not match --sha256"
    );
    let mut permissions = fs::metadata(&package)?.permissions();
    permissions.set_readonly(true);
    fs::set_permissions(&package, permissions)?;
    let results = checks(&package, install, apps, run);
    let unchanged = crate::hash::hash_file(&package)?.sha256 == digest;
    let success = unchanged && results.iter().all(|r| r.success);
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Report<'a> {
        schema_version: u32,
        drt_version: &'a str,
        sha256: &'a str,
        package_unchanged: bool,
        install_requested: bool,
        installed_apps: &'a [PathBuf],
        automated_checks_passed: bool,
        full_release_acceptance: bool,
        untested: &'a [&'a str],
        checks: &'a [Check],
    }
    write_json(
        &workspace.path().join("report.json"),
        &Report {
            schema_version: 1,
            drt_version: env!("CARGO_PKG_VERSION"),
            sha256: &digest,
            package_unchanged: unchanged,
            install_requested: install,
            installed_apps: apps,
            automated_checks_passed: success,
            full_release_acceptance: false,
            untested: &[
                "offline/quarantine behavior",
                "launch and backend startup",
                "upgrade/refusal behavior",
                "ownership and receipts",
                "Pilot profile sharing and hardlinks",
                "other OS versions and architectures",
            ],
            checks: &results,
        },
    )?;
    // Keep evidence but avoid duplicating a multi-gigabyte installer in it.
    fs::remove_file(&package)?;
    promote(workspace, output)?;
    ensure!(
        success,
        "native validation failed; inspect {}",
        output.join("report.json").display()
    );
    eprintln!(
        "Native checks passed; report: {}",
        output.join("report.json").display()
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::Parser;

    #[test]
    fn cli_requires_explicit_install_and_app_together() {
        let base = [
            "drt",
            "macos",
            "validate-package",
            "--input",
            "a.pkg",
            "--sha256",
            "abcd",
            "--output",
            "evidence",
        ];
        assert!(crate::cli::Cli::try_parse_from(base).is_ok());
        let mut args = base.to_vec();
        args.push("--install");
        assert!(crate::cli::Cli::try_parse_from(&args).is_err());
        args.extend(["--installed-app", "/Applications/A.app"]);
        assert!(crate::cli::Cli::try_parse_from(&args).is_ok());
        let mut args = base.to_vec();
        args.extend(["--installed-app", "/Applications/A.app"]);
        assert!(crate::cli::Cli::try_parse_from(args).is_err());
    }
    fn fake(program: &str, args: &[String], success: bool) -> Check {
        Check {
            program: program.into(),
            arguments: args.to_vec(),
            exit_code: Some(if success { 0 } else { 1 }),
            success,
            stdout: String::new(),
            stderr: String::new(),
            error: None,
        }
    }
    #[test]
    fn installation_requires_every_preflight_check() {
        for failure in 0..5 {
            let mut index = 0;
            let results = checks(
                Path::new("/tmp/a package.pkg"),
                true,
                &["/Applications/A.app".into()],
                |p, a| {
                    let result = fake(p, a, index != failure);
                    index += 1;
                    result
                },
            );
            assert_eq!(results.len(), 5);
            assert!(!results.iter().any(|c| c.program.ends_with("sudo")));
        }
    }
    #[test]
    fn read_only_validation_never_installs() {
        let results = checks(Path::new("/tmp/a.pkg"), false, &[], |p, a| fake(p, a, true));
        assert_eq!(results.len(), 5);
    }
    #[test]
    fn failed_install_does_not_validate_an_older_app() {
        let results = checks(
            Path::new("/tmp/a.pkg"),
            true,
            &["/Applications/A.app".into()],
            |p, a| fake(p, a, !p.ends_with("sudo")),
        );
        assert_eq!(results.len(), 6);
        assert!(!results.last().unwrap().success);
    }
    #[test]
    fn successful_install_checks_each_profile_and_preserves_path_arguments() {
        let results = checks(
            Path::new("/tmp/a package.pkg"),
            true,
            &[
                "/Applications/Pilot A.app".into(),
                "/Applications/Pilot B.app".into(),
            ],
            |p, a| fake(p, a, true),
        );
        assert_eq!(results.len(), 10);
        assert_eq!(results[5].arguments[2], "/tmp/a package.pkg");
        assert_eq!(
            results[6].arguments.last().unwrap(),
            "/Applications/Pilot A.app"
        );
        assert_eq!(
            results[8].arguments.last().unwrap(),
            "/Applications/Pilot B.app"
        );
    }
}
