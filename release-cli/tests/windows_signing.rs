//! Exercise the external-tool boundary without a hardware login in CI.
use std::io::Write;
use std::os::unix::fs::PermissionsExt;
use std::process::{Command, Output, Stdio};

struct Fixture {
    root: tempfile::TempDir,
}

impl Fixture {
    fn new() -> Self {
        let root = tempfile::tempdir().unwrap();
        let fixture = Self { root };
        for name in ["module.so", "engine.so", "cert.pem", "pin"] {
            std::fs::write(fixture.path(name), "DO-NOT-LOG-PIN").unwrap();
        }
        fixture.script("openssl", "printf 'sha256 Fingerprint=%064d\\n' 0\n");
        fixture.script("osslsigncode", r#"
printf '%s\n' "$1" >> "$TEST_LOG"
stage=$1
shift
input= output= fingerprint=
while [ "$#" -gt 0 ]; do
  case "$1" in
    -in) input=$2; shift;;
    -out) output=$2; shift;;
    -require-leaf-hash) fingerprint=$2; shift;;
    -n) printf '%s\n' "$2" > "$TEST_LOG.description"; shift;;
    -i) printf '%s\n' "$2" > "$TEST_LOG.url"; shift;;
    -pass|-askpass) exit 90;;
  esac
  shift
done
if [ "${TEST_FAIL:-}" = "$stage" ]; then
  printf 'CKR_PIN_EXPIRED\n' >&2
  exit 1
fi
if [ "$stage" = sign ]; then
  cat "$input" > "$output"
  printf SIGNATURE >> "$output"
  printf 'signer diagnostics must not enter the binary stream\n'
else
  test "$fingerprint" = "SHA256:0000000000000000000000000000000000000000000000000000000000000000" || exit 91
fi
"#);
        fixture
    }

    fn path(&self, name: &str) -> std::path::PathBuf {
        self.root.path().join(name)
    }

    fn script(&self, name: &str, body: &str) {
        let shell = std::env::split_paths(&std::env::var_os("PATH").unwrap())
            .map(|directory| directory.join("sh"))
            .find(|path| path.is_file())
            .unwrap();
        let path = self.path(name);
        std::fs::write(&path, format!("#!{}\nset -eu\n{body}", shell.display())).unwrap();
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).unwrap();
    }

    fn command(&self, subcommand: &str) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_drt"));
        command.args(["windows", subcommand]);
        let path = std::env::join_paths(
            std::iter::once(self.root.path().to_path_buf())
                .chain(std::env::split_paths(&std::env::var_os("PATH").unwrap())),
        )
        .unwrap();
        command
            .env("PATH", path)
            .env("TEST_LOG", self.path("log"))
            .env("WIN_PKCS11_MODULE", self.path("module.so"))
            .env("WIN_PKCS11_ENGINE", self.path("engine.so"))
            .env("WIN_PKCS11_KEY", "pkcs11:token=test;id=%01;type=private")
            .env("WIN_SIGN_CERT", self.path("cert.pem"))
            .env("WIN_SIGN_PIN_FILE", self.path("pin"))
            .env_remove("WIN_SIGN_CHAIN")
            .env_remove("WIN_SIGN_CA_FILE")
            .env_remove("WIN_SIGN_BACKEND")
            .env_remove("WIN_SIGN_TSA_CA_FILE")
            .env_remove("WIN_ARTIFACT_ENDPOINT")
            .env_remove("WIN_ARTIFACT_ACCOUNT")
            .env_remove("WIN_ARTIFACT_PROFILE")
            .env_remove("WIN_ARTIFACT_SUBJECT")
            .env_remove("WIN_JSIGN_JAR");
        command
    }

    fn sign(&self, failure: Option<&str>) -> Output {
        let mut command = self.command("sign");
        command
            .arg("--input")
            .arg(self.path("input.exe"))
            .arg("--output")
            .arg(self.path("output.exe"));
        if let Some(failure) = failure {
            command.env("TEST_FAIL", failure);
        }
        command.output().unwrap()
    }
}

#[test]
fn file_signing_verifies_before_publishing_and_never_overwrites() {
    let fixture = Fixture::new();
    std::fs::write(fixture.path("input.exe"), b"MZ\x00original").unwrap();
    let output = fixture.sign(None);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(
        std::fs::read(fixture.path("input.exe")).unwrap(),
        b"MZ\x00original"
    );
    assert_eq!(
        std::fs::read(fixture.path("output.exe")).unwrap(),
        b"MZ\x00originalSIGNATURE"
    );
    assert_eq!(
        std::fs::read_to_string(fixture.path("log")).unwrap(),
        "sign\nverify\n"
    );
    assert!(!fixture.sign(None).status.success());
    assert_eq!(
        std::fs::read_to_string(fixture.path("log")).unwrap(),
        "sign\nverify\n"
    );
}

#[test]
fn signing_or_verification_failure_preserves_input_and_publishes_nothing() {
    for stage in ["sign", "verify"] {
        let fixture = Fixture::new();
        std::fs::write(fixture.path("input.exe"), b"original").unwrap();
        let output = fixture.sign(Some(stage));
        assert!(!output.status.success());
        let diagnostics = String::from_utf8_lossy(&output.stderr);
        assert!(diagnostics.contains("PIN expired"));
        assert!(!diagnostics.contains("DO-NOT-LOG-PIN"));
        assert!(!fixture.path("output.exe").exists());
        assert_eq!(
            std::fs::read(fixture.path("input.exe")).unwrap(),
            b"original"
        );
        assert_eq!(
            std::fs::read_to_string(fixture.path("log")).unwrap(),
            if stage == "sign" {
                "sign\n"
            } else {
                "sign\nverify\n"
            }
        );
    }
}

#[test]
fn stream_stdout_contains_only_verified_binary_data() {
    let fixture = Fixture::new();
    let mut child = fixture
        .command("sign-stream")
        .env("RUST_LOG", "drt=trace")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(b"MZ\x00\xfffixture")
        .unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.stdout, b"MZ\x00\xfffixtureSIGNATURE");
    assert!(String::from_utf8_lossy(&output.stderr).contains("signing Windows binary stream"));
}

#[test]
fn signature_metadata_is_configurable_without_shell_interpolation() {
    let fixture = Fixture::new();
    std::fs::write(fixture.path("input.exe"), b"MZfixture").unwrap();
    let output = fixture
        .command("sign")
        .arg("--input")
        .arg(fixture.path("input.exe"))
        .arg("--output")
        .arg(fixture.path("output.exe"))
        .env("WIN_SIGN_DESCRIPTION", "Publisher's release $(literal)")
        .env("WIN_SIGN_URL", "https://publisher.example/release")
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(
        std::fs::read_to_string(fixture.path("log.description")).unwrap(),
        "Publisher's release $(literal)\n"
    );
    assert_eq!(
        std::fs::read_to_string(fixture.path("log.url")).unwrap(),
        "https://publisher.example/release\n"
    );
}

#[test]
fn failed_stream_emits_no_binary_and_inspection_does_not_login() {
    let fixture = Fixture::new();
    let mut child = fixture
        .command("sign-stream")
        .env("TEST_FAIL", "sign")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(b"MZfixture").unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    fixture.script(
        "pkcs11-tool",
        r#"
for argument do
  case "$argument" in --login|--test|--change-pin|--init-pin|--init-token) exit 92;; esac
done
printf 'public certificate\n'
"#,
    );
    let output = fixture.command("inspect").output().unwrap();
    assert!(output.status.success());
    assert_eq!(output.stdout, b"public certificate\n");
}

#[test]
fn actual_builder_function_uses_local_signer_with_or_without_explicit_path() {
    let fixture = Fixture::new();
    let source = option_env!("DRT_WINDOWS_BUILDER_SOURCE")
        .map(std::path::PathBuf::from)
        .unwrap_or_else(|| {
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../flake/lib/builders/windows.nix")
        });
    let builder = std::fs::read_to_string(source).unwrap();
    let function = builder
        .split_once("sign_cmd() {")
        .unwrap()
        .1
        .split_once("\n              }")
        .unwrap()
        .0
        .replace("''${", "${");
    fixture.script(
        "local-signer",
        "test \"$1 $2\" = 'windows sign-stream'\ncat\nprintf LOCAL\n",
    );
    fixture.script(
        "drt",
        "test \"$1 $2\" = 'windows sign-stream'\ncat\nprintf LOCAL\n",
    );
    fixture.script("ssh", "exit 94\n");
    fixture.script(
        "builder",
        &format!("sign_cmd() {{{function}\n}}\nsign_cmd \"$TEST_INPUT\"\n"),
    );
    for explicit in [true, false] {
        std::fs::write(fixture.path("input.exe"), b"MZfixture").unwrap();
        let mut command = fixture.command("inspect");
        let environment: Vec<_> = command
            .get_envs()
            .map(|(k, v)| (k.to_os_string(), v.map(|s| s.to_os_string())))
            .collect();
        command = Command::new(fixture.path("builder"));
        for (key, value) in environment {
            if let Some(value) = value {
                command.env(key, value);
            } else {
                command.env_remove(key);
            }
        }
        command
            .env("TEST_INPUT", fixture.path("input.exe"))
            .env("WIN_SIGN_HOST", "remote-token");
        if explicit {
            command.env("DRT_WINDOWS_SIGNER", fixture.path("local-signer"));
        } else {
            command.env_remove("DRT_WINDOWS_SIGNER");
        }
        let output = command.output().unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(
            std::fs::read(fixture.path("input.exe")).unwrap(),
            b"MZfixtureLOCAL"
        );
    }
}

#[test]
fn an_explicit_or_empty_pkcs11_backend_behaves_like_the_default() {
    for backend in ["pkcs11", ""] {
        let fixture = Fixture::new();
        std::fs::write(fixture.path("input.exe"), b"MZoriginal").unwrap();
        let output = fixture
            .command("sign")
            .env("WIN_SIGN_BACKEND", backend)
            .arg("--input")
            .arg(fixture.path("input.exe"))
            .arg("--output")
            .arg(fixture.path("output.exe"))
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(
            std::fs::read(fixture.path("output.exe")).unwrap(),
            b"MZoriginalSIGNATURE"
        );
    }
}

#[test]
fn missing_pkcs11_settings_are_reported_together_for_every_spelling_of_the_default() {
    for backend in [None, Some("pkcs11")] {
        let fixture = Fixture::new();
        std::fs::write(fixture.path("input.exe"), b"MZoriginal").unwrap();
        let mut command = fixture.command("sign");
        command
            .env_remove("WIN_PKCS11_MODULE")
            .env_remove("WIN_SIGN_CERT")
            .arg("--input")
            .arg(fixture.path("input.exe"))
            .arg("--output")
            .arg(fixture.path("output.exe"));
        if let Some(backend) = backend {
            command.env("WIN_SIGN_BACKEND", backend);
        }
        let output = command.output().unwrap();
        assert!(!output.status.success());
        let message = String::from_utf8_lossy(&output.stderr);
        assert!(
            message.contains("WIN_PKCS11_MODULE") && message.contains("WIN_SIGN_CERT"),
            "{message}"
        );
        assert!(!fixture.path("output.exe").exists());
    }
}

fn write_root(path: &std::path::Path) {
    let output = std::process::Command::new("openssl")
        .args([
            "req",
            "-x509",
            "-newkey",
            "ec",
            "-pkeyopt",
            "ec_paramgen_curve:prime256v1",
            "-nodes",
            "-days",
            "2",
            "-subj",
            "/CN=Test Root",
            "-keyout",
        ])
        .arg(path.with_extension("key"))
        .arg("-out")
        .arg(path)
        .output()
        .unwrap();
    assert!(output.status.success());
}

/// Artifact Signing backend through the real binary, with java and az stubbed.
mod artifact {
    use super::*;

    const TOKEN: &str = "SECRET-TOKEN-VALUE";

    fn fixture() -> Fixture {
        let fixture = Fixture::new();
        std::fs::write(fixture.path("jsign.jar"), b"jar").unwrap();
        write_root(&fixture.path("ca.pem"));
        fixture.script("az", &format!("printf '%s\\n' '{TOKEN}'\n"));
        fixture.script(
            "java",
            "printf '%s\\n' \"$*\" > \"$TEST_LOG.jsign\"\nfor last; do :; done\nprintf 'MZnot signed' > \"$last\"\n",
        );
        fixture
    }

    fn command(fixture: &Fixture, subcommand: &str) -> Command {
        let mut command = fixture.command(subcommand);
        command
            .env("WIN_SIGN_BACKEND", "artifact-signing")
            .env("WIN_ARTIFACT_ENDPOINT", "eus.codesigning.azure.net")
            .env("WIN_ARTIFACT_ACCOUNT", "account")
            .env("WIN_ARTIFACT_PROFILE", "profile")
            .env("WIN_ARTIFACT_SUBJECT", "CN=Test Signer")
            .env("WIN_JSIGN_JAR", fixture.path("jsign.jar"))
            .env("WIN_SIGN_CA_FILE", fixture.path("ca.pem"))
            .env("WIN_JAVA", fixture.path("java"))
            .env("WIN_AZ", fixture.path("az"));
        command
    }

    fn sign(fixture: &Fixture, configure: impl FnOnce(&mut Command)) -> Output {
        std::fs::write(fixture.path("input.exe"), b"MZunsigned").unwrap();
        let mut command = command(fixture, "sign");
        command
            .arg("--input")
            .arg(fixture.path("input.exe"))
            .arg("--output")
            .arg(fixture.path("output.exe"));
        configure(&mut command);
        command.output().unwrap()
    }

    #[test]
    fn the_token_reaches_jsign_by_environment_and_an_unverifiable_result_is_not_published() {
        let fixture = fixture();
        let output = sign(&fixture, |_| {});
        assert!(!output.status.success());
        assert!(!fixture.path("output.exe").exists());
        let arguments = std::fs::read_to_string(fixture.path("log.jsign")).unwrap();
        assert!(arguments.contains("--storepass env:DRT_AZURE_TOKEN"));
        assert!(!arguments.contains(TOKEN));
        for stream in [&output.stdout, &output.stderr] {
            assert!(!String::from_utf8_lossy(stream).contains(TOKEN));
        }
    }

    #[test]
    fn a_failed_stream_emits_no_bytes() {
        let fixture = fixture();
        let mut child = command(&fixture, "sign-stream")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child
            .stdin
            .take()
            .unwrap()
            .write_all(b"MZunsigned")
            .unwrap();
        let output = child.wait_with_output().unwrap();
        assert!(!output.status.success());
        assert!(output.stdout.is_empty());
    }

    #[test]
    fn missing_azure_sign_in_stops_before_jsign_runs() {
        let fixture = fixture();
        fixture.script("az", "echo 'Please run az login' >&2\nexit 1\n");
        let output = sign(&fixture, |_| {});
        assert!(!output.status.success());
        assert!(String::from_utf8_lossy(&output.stderr).contains("az login"));
        assert!(!fixture.path("log.jsign").exists());
    }

    #[test]
    fn the_subject_and_roots_are_required_and_reported_with_the_other_gaps() {
        let fixture = fixture();
        let output = sign(&fixture, |c| {
            c.env_remove("WIN_ARTIFACT_SUBJECT")
                .env_remove("WIN_SIGN_CA_FILE")
                .env_remove("WIN_ARTIFACT_ENDPOINT");
        });
        assert!(!output.status.success());
        let message = String::from_utf8_lossy(&output.stderr);
        for name in [
            "WIN_ARTIFACT_SUBJECT",
            "WIN_SIGN_CA_FILE",
            "WIN_ARTIFACT_ENDPOINT",
        ] {
            assert!(message.contains(name), "{message}");
        }
        assert!(!fixture.path("log.jsign").exists());
    }

    #[test]
    fn a_lookalike_endpoint_never_receives_a_token() {
        let fixture = fixture();
        let output = sign(&fixture, |c| {
            c.env(
                "WIN_ARTIFACT_ENDPOINT",
                "eus.codesigning.azure.net.evil.example",
            );
        });
        assert!(!output.status.success());
        assert!(!fixture.path("log.jsign").exists());
    }
}
