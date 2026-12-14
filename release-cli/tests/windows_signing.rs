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
            .env_remove("WIN_SIGN_CA_FILE");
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
