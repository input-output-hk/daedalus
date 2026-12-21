//! Full direct-source orchestration, with no network, HSM login or SSH in CI.
use std::{
    fs,
    os::unix::fs::PermissionsExt,
    path::PathBuf,
    process::{Command, Output},
};
const REV: &str = "abcdef1234567890abcdef1234567890abcdef12";
struct Fixture {
    root: tempfile::TempDir,
}
impl Fixture {
    async fn hydra(&self, wrong_source: bool) -> (String, tokio::task::JoinHandle<()>) {
        use axum::{Router, extract::OriginalUri, response::IntoResponse};
        let root = self.root.path().to_owned();
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let base = format!("http://{}", listener.local_addr().unwrap());
        let app = Router::new().fallback(move |OriginalUri(uri): OriginalUri| {
            let root = root.clone();
            async move {
            if uri.path() == "/project/input-output-hk-daedalus" {
                use std::io::Write;
                writeln!(fs::OpenOptions::new().create(true).append(true).open(root.join("hydra-lookups")).unwrap(), "lookup").unwrap();
            }
            let data = match uri.path() {
                "/project/input-output-hk-daedalus" => serde_json::json!({"jobsets":["master"]}),
                "/eval/42" => serde_json::json!({"flake":format!("github:input-output-hk/daedalus/{REV}"),"builds":[1,2]}),
                "/jobset/input-output-hk-daedalus/master/evals" => serde_json::json!({"evals":[{"id":42,"flake":format!("github:input-output-hk/daedalus/{REV}"),"builds":[1,2]}],"next":null}),
                "/build/1" | "/build/2" => {
                    use sha2::{Digest, Sha256};
                    let id = if uri.path() == "/build/1" {1} else {2};
                    let system = if id == 1 {"aarch64-darwin"} else {"x86_64-darwin"};
                    let rev = if wrong_source {"111111111"} else {"abcdef123"};
                    serde_json::json!({"id":id,"job":format!("installer.{system}.preprod"),"finished":1,"buildstatus":0,"buildproducts":{"1":{"type":"file","name":format!("daedalus-11.6.4-1-preprod-{rev}-{system}.pkg"),"sha256hash":hex::encode(Sha256::digest(b"unsigned macos"))}}})
                }
                path if path.contains("/download/") => {
                    let lane = if path.contains("/build/1/") {"arm"} else {"intel"};
                    fs::write(root.join(format!("{lane}-started")), b"").unwrap();
                    if root.join("parallel-test").exists() {
                        let ready = tokio::time::timeout(std::time::Duration::from_secs(5), async {
                            while !["windows", "linux", "arm", "intel"].iter().all(|lane| root.join(format!("{lane}-started")).exists()) {
                                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
                            }
                        }).await;
                        if ready.is_err() { return axum::http::StatusCode::GATEWAY_TIMEOUT.into_response(); }
                    }
                    fs::write(root.join(format!("{lane}-done")), b"").unwrap();
                    return b"unsigned macos".to_vec().into_response();
                },
                _ => return axum::http::StatusCode::NOT_FOUND.into_response(),
            };
            axum::Json(data).into_response()
        }});
        let task = tokio::spawn(async move {
            axum::serve(listener, app).await.unwrap();
        });
        (base, task)
    }

    fn new() -> Self {
        let fixture = Self {
            root: tempfile::tempdir().unwrap(),
        };
        fs::create_dir(fixture.path("source")).unwrap();
        fs::write(
            fixture.path("source/package.json"),
            r#"{"version":"11.6.4"}"#,
        )
        .unwrap();
        fs::write(
            fixture.path("metadata.json"),
            serde_json::to_vec(&serde_json::json!({
                "locked":{"rev":REV,"narHash":"sha256-test"}, "path":fixture.path("source")
            }))
            .unwrap(),
        )
        .unwrap();
        fixture.script(
            "wait-for-workers",
            r#"
lane=$1
touch "$FIXTURE_ROOT/$lane-started"
if [ "${PARALLEL_LANES:-}" != '' ]; then
  remaining=500
  for other in $PARALLEL_LANES; do
    until test -e "$FIXTURE_ROOT/$other-started"; do
      remaining=$((remaining - 1))
      if [ "$remaining" -le 0 ]; then printf 'workers did not overlap\n' >&2; exit 93; fi
      sleep 0.01
    done
  done
fi
"#,
        );
        fixture.script(
            "worker-diagnostics",
            r#"
i=0
while [ "$i" -lt "${DIAGNOSTIC_STRESS:-0}" ]; do
  printf 'DIAG-%s-%04d %0200d END\n' "$1" "$i" 0 >&2
  i=$((i + 1))
done
"#,
        );
        fixture.script(
            "nix",
            r#"
printf 'nix %s\n' "$*" >> "$TEST_LOG"
printf 'NOISY_NIX_DIAGNOSTIC\n' >&2
case "$1" in
  flake) cat "$FIXTURE_ROOT/metadata.json";;
  eval) test "${NO_PROTOCOL:-}" != yes; printf '1\n';;
  run)
    wait-for-workers windows
    worker-diagnostics windows
    printf 'NOISY_BUILDER_LOG\n'
    test -n "$DRT_WINDOWS_WORK_DIR"
    printf 'Signing: inner.dll\n'
    file="$DRT_WINDOWS_WORK_DIR/daedalus-11.6.4-1-preprod-abcdef123-x86_64-windows.exe"
    printf MZpayload | "$DRT_WINDOWS_SIGNER" windows sign-stream > "$file"
    printf '~~~ Generating installer\nSigning: outer.exe\n'
    printf 'Final installer: %s\n' "$file"
    touch "$FIXTURE_ROOT/windows-done";;
  build)
    ref=
    for arg do
      case "$arg" in *'#packages.'*) ref=$arg;; esac
    done
    test -n "$ref"
    case "$ref" in
      *deb-installer-preprod) kind=deb;;
      *rpm-installer-preprod) kind=rpm;;
      *arch-installer-preprod) kind=arch;;
      *installer-x86_64-windows-preprod) kind=windows;;
      *packages.aarch64-darwin.installer-preprod) kind=macos;;
      *) kind=bin;;
    esac
    if [ "$kind" = windows ]; then wait-for-workers windows; fi
    if [ "$kind" = bin ]; then wait-for-workers linux; worker-diagnostics linux; fi
    cat "$FIXTURE_ROOT/$kind.json"
    if [ "$kind" = windows ]; then touch "$FIXTURE_ROOT/windows-done"; fi
    if [ "$kind" = arch ]; then touch "$FIXTURE_ROOT/linux-done"; fi;;
  *) exit 90;;
esac
"#,
        );
        fixture.script("openssl", "printf 'sha256 Fingerprint=%064d\\n' 0\n");
        fixture.script("git", r#"
printf 'git %s\n' "$*" >> "$TEST_LOG"
case "$3" in
  for-each-ref) if [ "${NOT_UPSTREAM:-}" != yes ]; then printf 'refs/remotes/upstream/master\n'; fi;;
esac
"#);
        fixture.script(
            "osslsigncode",
            r#"
printf 'osslsigncode %s\n' "$1" >> "$TEST_LOG"
stage=$1
shift
input= output=
while [ "$#" -gt 0 ]; do
  case "$1" in -in) input=$2; shift;; -out) output=$2; shift;; esac
  shift
done
if [ "${FAIL_STAGE:-}" = "$stage" ]; then printf 'CKR_PIN_EXPIRED\n' >&2; exit 91; fi
if [ "$stage" = sign ]; then cat "$input" > "$output"; printf SIGNATURE >> "$output";
else case "$(cat "$input")" in *SIGNATURE) :;; *) exit 1;; esac; fi
"#,
        );
        fixture.script("ssh", "printf 'UNEXPECTED SSH' >&2\nexit 92\n");
        fixture.script(
            "gpg2",
            r#"
if [ "$1" = --verify ]; then exit 0; fi
for lane in ${PARALLEL_LANES:-}; do
  test -e "$FIXTURE_ROOT/$lane-done" || { printf 'GPG started before %s completed\n' "$lane" >&2; exit 94; }
done
for file do :; done
test ! -e "$file.asc"
printf signature > "$file.asc"
printf 'gpg sign\n' >> "$TEST_LOG"
"#,
        );
        for name in ["module", "engine", "cert", "pin"] {
            fs::write(fixture.path(name), "test credential path").unwrap();
        }
        for (kind, system, extension) in [
            ("bin", "x86_64-linux", "bin"),
            ("deb", "x86_64-linux", "deb"),
            ("rpm", "x86_64-linux", "rpm"),
            ("arch", "x86_64-linux", "pkg.tar.zst"),
            ("windows", "x86_64-windows", "exe"),
            ("macos", "aarch64-darwin", "pkg"),
        ] {
            let output = fixture.path(&format!("out-{kind}"));
            fs::create_dir_all(output.join("nix-support")).unwrap();
            let file = output.join(format!(
                "daedalus-11.6.4-1-preprod-abcdef123-{system}.{extension}"
            ));
            fs::write(&file, format!("unsigned {kind}")).unwrap();
            fs::write(
                output.join("nix-support/hydra-build-products"),
                format!("file binary-dist \"{}\"\n", file.display()),
            )
            .unwrap();
            fs::write(
                fixture.path(&format!("{kind}.json")),
                serde_json::to_vec(&serde_json::json!([
                    {"outputs":{"out":output}}
                ]))
                .unwrap(),
            )
            .unwrap();
        }
        fixture
    }
    fn path(&self, path: &str) -> PathBuf {
        self.root.path().join(path)
    }
    fn name(&self) -> PathBuf {
        self.path("release/daedalus-11.6.4-1-preprod-abcdef123-x86_64-windows.exe")
    }
    fn script(&self, name: &str, body: &str) {
        let shell = std::env::split_paths(&std::env::var_os("PATH").unwrap())
            .map(|directory| directory.join("sh"))
            .find(|p| p.is_file())
            .unwrap();
        let path = self.path(name);
        fs::write(&path, format!("#!{}\nset -eu\n{body}", shell.display())).unwrap();
        fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
    }
    fn command(&self) -> Command {
        self.command_for("preprod")
    }
    fn command_without(&self, removed: &[&str]) -> Command {
        let base = self.command();
        let mut command = Command::new(base.get_program());
        command.args(
            base.get_args()
                .filter(|arg| !removed.contains(&arg.to_str().unwrap_or(""))),
        );
        for (key, value) in base.get_envs() {
            match value {
                Some(value) => {
                    command.env(key, value);
                }
                None => {
                    command.env_remove(key);
                }
            }
        }
        command
    }
    fn command_for(&self, environment: &str) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_drt"));
        command.arg("sign").arg(self.path("release")).args([
            "--version",
            "11.6.4",
            "--env",
            environment,
            "--no-gpg-pause",
            "--skip-darwin",
            "--skip-darwin-legacy",
        ]);
        let path = std::env::join_paths(
            std::iter::once(self.root.path().to_owned())
                .chain(std::env::split_paths(&std::env::var_os("PATH").unwrap())),
        )
        .unwrap();
        command
            .env("PATH", path)
            .env("FIXTURE_ROOT", self.root.path())
            .env("XDG_CACHE_HOME", self.path("cache"))
            .env("TEST_LOG", self.path("log"))
            .env("WIN_SIGN_CERT", self.path("cert"))
            .env("WIN_SIGN_PIN_FILE", self.path("pin"))
            .env("WIN_PKCS11_MODULE", self.path("module"))
            .env("WIN_PKCS11_ENGINE", self.path("engine"))
            .env("WIN_PKCS11_KEY", "pkcs11:token=test;id=%01;type=private")
            .env_remove("WIN_SIGN_CA_FILE")
            .env_remove("WIN_SIGN_CHAIN")
            .env_remove("WIN_SIGN_BACKEND")
            .env_remove("WIN_SIGN_TSA_CA_FILE")
            .env_remove("WIN_ARTIFACT_ENDPOINT")
            .env_remove("WIN_ARTIFACT_ACCOUNT")
            .env_remove("WIN_ARTIFACT_PROFILE")
            .env_remove("WIN_ARTIFACT_SUBJECT")
            .env_remove("WIN_JSIGN_JAR")
            .env_remove("WIN_JAVA")
            .env_remove("WIN_AZ")
            .env_remove("FAIL_STAGE")
            .env_remove("NO_PROTOCOL")
            .env_remove("DIAGNOSTIC_STRESS")
            .env_remove("PARALLEL_LANES");
        command.env_remove("NOT_UPSTREAM");
        command
    }
    fn windows(&self) -> Command {
        let mut command = self.command();
        command.args(["--skip-linux", "--skip-gpg"]);
        command
    }
    fn log(&self) -> String {
        fs::read_to_string(self.path("log")).unwrap_or_default()
    }
}
fn success(output: Output) {
    assert!(
        output.status.success(),
        "{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn new_directory_signs_windows_from_locked_source_and_writes_release_metadata() {
    let f = Fixture::new();
    let output = f.windows().output().unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(!stdout.contains("NOISY_NIX_DIAGNOSTIC"));
    assert!(!stdout.contains("NOISY_BUILDER_LOG"));
    assert!(stdout.contains("Resolving Daedalus source"));
    assert!(stdout.contains("Windows: building installer payload"));
    assert!(stdout.contains("Windows: signing payload files"));
    assert!(stdout.contains("Windows: assembling NSIS installer"));
    assert!(stdout.contains("Windows: signing final installer"));
    assert!(output.stderr.is_empty());
    success(output);
    assert_eq!(fs::read(f.name()).unwrap(), b"MZpayloadSIGNATURE");
    let meta: serde_json::Value =
        serde_json::from_slice(&fs::read(f.path("release/meta.json")).unwrap()).unwrap();
    assert_eq!(meta["version"], "11.6.4");
    assert_eq!(meta["gitrev"], REV);
    assert_eq!(meta["env"], "preprod");
    assert_eq!(meta["nar_hash"], "sha256-test");
    assert!(f.log().contains(&format!("github:input-output-hk/daedalus/{REV}?narHash=sha256-test#packages.x86_64-linux.makeSignedInstaller-x86_64-windows-preprod")));
    assert!(!f.log().contains("nix fetch"));
}

#[test]
fn verbose_shows_nix_diagnostics_and_builder_logs() {
    let f = Fixture::new();
    let output = f.windows().arg("--verbose").output().unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("NOISY_NIX_DIAGNOSTIC"));
    assert!(stdout.contains("NOISY_BUILDER_LOG"));
    assert!(output.stderr.is_empty());
    success(output);
}
#[test]
fn signed_windows_is_kept_and_unsigned_file_is_replaced_without_retagging() {
    let f = Fixture::new();
    fs::create_dir(f.path("release")).unwrap();
    fs::write(f.name(), b"unsigned original").unwrap();
    success(f.windows().output().unwrap());
    success(f.windows().output().unwrap());
    assert_eq!(
        f.log().lines().filter(|l| l.starts_with("nix run")).count(),
        1
    );
    fs::write(f.name(), b"unsigned again").unwrap();
    success(f.windows().output().unwrap());
    assert_eq!(
        f.log().lines().filter(|l| l.starts_with("nix run")).count(),
        2
    );
}

#[test]
fn unsigned_rerun_keeps_signed_bytes_and_gpg_signature_without_signing_credentials() {
    let f = Fixture::new();
    success(f.windows().output().unwrap());
    fs::write(f.name().with_extension("exe.asc"), b"detached signature").unwrap();
    let output = f
        .windows()
        .arg("--skip-code-sign")
        .env_remove("WIN_SIGN_CERT")
        .env_remove("WIN_PKCS11_MODULE")
        .output()
        .unwrap();
    success(output);
    assert_eq!(fs::read(f.name()).unwrap(), b"MZpayloadSIGNATURE");
    assert_eq!(
        fs::read(f.name().with_extension("exe.asc")).unwrap(),
        b"detached signature"
    );
    assert_eq!(
        f.log().lines().filter(|l| l.starts_with("nix run")).count(),
        1
    );
    assert!(!f.log().lines().any(|l| l.starts_with("nix build")));
}

#[test]
fn fork_only_revision_stops_before_building_or_creating_release_directory() {
    let f = Fixture::new();
    let output = f.windows().env("NOT_UPSTREAM", "yes").output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("not reachable"));
    assert!(!f.path("release").exists());
    assert!(!f.log().contains("nix run"));
}

#[test]
fn pilot_stops_before_any_token_operation() {
    let f = Fixture::new();
    let output = f
        .command_for("pilot")
        .args(["--skip-linux", "--skip-gpg"])
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("Pilot signing is not supported"));
    assert!(!f.log().contains("osslsigncode"));
    assert!(!f.log().contains("nix run"));
}
#[test]
fn failed_pin_stops_once_and_preserves_unsigned_file() {
    let f = Fixture::new();
    fs::create_dir(f.path("release")).unwrap();
    fs::write(f.name(), b"unsigned original").unwrap();
    let output = f.windows().env("FAIL_STAGE", "sign").output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("PIN"));
    assert!(String::from_utf8_lossy(&output.stderr).contains("NOISY_NIX_DIAGNOSTIC"));
    assert_eq!(fs::read(f.name()).unwrap(), b"unsigned original");
    assert_eq!(
        f.log()
            .lines()
            .filter(|l| *l == "osslsigncode sign")
            .count(),
        1
    );
}
#[test]
fn incompatible_builder_preserves_existing_artifact() {
    let f = Fixture::new();
    fs::create_dir(f.path("release")).unwrap();
    fs::write(f.name(), b"unsigned original").unwrap();
    let output = f.windows().env("NO_PROTOCOL", "yes").output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("protocol 1"));
    assert!(String::from_utf8_lossy(&output.stderr).contains("NOISY_NIX_DIAGNOSTIC"));
    assert_eq!(fs::read(f.name()).unwrap(), b"unsigned original");
    assert!(!f.log().contains("nix run"));
}
#[test]
fn all_linux_formats_are_obtained_from_nix_and_gpg_signed_once() {
    let f = Fixture::new();
    success(f.command().arg("--skip-windows").output().unwrap());
    assert_ne!(
        fs::metadata(f.path("release/daedalus-11.6.4-1-preprod-abcdef123-x86_64-linux.bin"))
            .unwrap()
            .permissions()
            .mode()
            & 0o111,
        0
    );
    success(f.command().arg("--skip-windows").output().unwrap());
    assert_eq!(f.log().lines().filter(|l| *l == "gpg sign").count(), 4);
    for extension in ["bin", "deb", "rpm", "pkg.tar.zst"] {
        assert!(
            f.path(&format!(
                "release/daedalus-11.6.4-1-preprod-abcdef123-x86_64-linux.{extension}.asc"
            ))
            .exists()
        );
    }
    assert!(!f.log().contains("nix run"));
}
#[test]
fn unsigned_mode_obtains_ci_equivalent_output_without_token_login() {
    let f = Fixture::new();
    success(f.windows().arg("--skip-code-sign").output().unwrap());
    assert_eq!(fs::read(f.name()).unwrap(), b"unsigned windows");
    assert!(!f.log().contains("osslsigncode"));
    assert!(!f.log().contains("nix run"));
}
#[test]
fn source_mismatch_is_rejected_before_any_artifact_is_replaced() {
    let f = Fixture::new();
    success(f.windows().output().unwrap());
    let path = f.path("release/meta.json");
    let mut meta: serde_json::Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    meta["gitrev"] = serde_json::json!("different source");
    fs::write(path, serde_json::to_vec(&meta).unwrap()).unwrap();
    let output = f.windows().output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("different source"));
    assert_eq!(
        f.log().lines().filter(|l| l.starts_with("nix run")).count(),
        1
    );
}
#[test]
fn missing_version_is_a_cli_error() {
    let output = Command::new(env!("CARGO_BIN_EXE_drt"))
        .args(["sign", "--skip-gpg"])
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--version"));
}
#[test]
fn all_platform_skips_perform_no_build_or_signing() {
    let f = Fixture::new();
    success(f.windows().arg("--skip-windows").output().unwrap());
    assert!(!f.log().contains("nix run"));
    assert!(!f.log().contains("nix build"));
}

#[test]
fn wrong_environment_artifact_is_rejected_before_a_build() {
    let f = Fixture::new();
    fs::create_dir(f.path("release")).unwrap();
    fs::write(
        f.path("release/daedalus-11.6.4-1-mainnet-abcdef123-x86_64-windows.exe"),
        b"unsigned",
    )
    .unwrap();
    let output = f.windows().output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("environment"));
    assert!(!f.log().contains("nix run"));
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn missing_apple_credentials_fail_before_any_platform_build_or_hydra_download() {
    let f = Fixture::new();
    let (base, server) = f.hydra(false).await;
    fs::create_dir(f.path("release")).unwrap();
    let package = f.path("release/daedalus-11.6.4-1-preprod-abcdef123-aarch64-darwin.pkg");
    fs::write(&package, b"unsigned package").unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_drt"));
    for (key, value) in f.command().get_envs() {
        if let Some(value) = value {
            command.env(key, value);
        } else {
            command.env_remove(key);
        }
    }
    let output = command
        .arg("sign")
        .arg(f.path("release"))
        .args([
            "--version",
            "11.6.4",
            "--env",
            "preprod",
            "--skip-darwin-legacy",
            "--skip-gpg",
        ])
        .env("OSX_SIGN_HOST", "must-not-be-used")
        .env("DRT_HYDRA_URL", base)
        .env_remove("APPLE_TEAM_ID")
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("APPLE_TEAM_ID"));
    assert!(!f.log().contains("nix build"));
    assert!(!f.log().contains("nix run"));
    assert!(!f.log().contains("osslsigncode sign"));
    assert!(!String::from_utf8_lossy(&output.stdout).contains("Hydra:"));
    assert!(!f.path("hydra-lookups").exists());
    assert!(!String::from_utf8_lossy(&output.stderr).contains("UNEXPECTED SSH"));
    assert_eq!(fs::read(package).unwrap(), b"unsigned package");
    server.abort();
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn both_darwin_architectures_come_from_hydra_and_record_the_eval() {
    let f = Fixture::new();
    let (base, server) = f.hydra(false).await;
    let mut command = Command::new(env!("CARGO_BIN_EXE_drt"));
    for (key, value) in f.command().get_envs() {
        if let Some(value) = value {
            command.env(key, value);
        } else {
            command.env_remove(key);
        }
    }
    success(
        command
            .arg("sign")
            .arg(f.path("release"))
            .args([
                "--version",
                "11.6.4",
                "--env",
                "preprod",
                "--skip-linux",
                "--skip-windows",
                "--skip-code-sign",
                "--skip-gpg",
            ])
            .env("DRT_HYDRA_URL", &base)
            .output()
            .unwrap(),
    );
    for system in ["aarch64-darwin", "x86_64-darwin"] {
        assert_eq!(
            fs::read(f.path(&format!(
                "release/daedalus-11.6.4-1-preprod-abcdef123-{system}.pkg"
            )))
            .unwrap(),
            b"unsigned macos"
        );
    }
    let meta: serde_json::Value =
        serde_json::from_slice(&fs::read(f.path("release/meta.json")).unwrap()).unwrap();
    assert_eq!(meta["eval_url"], format!("{base}/eval/42"));
    assert!(!f.log().contains("nix build"));
    server.abort();
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn fetch_never_overwrites_a_signed_installer_without_an_unsigned_companion() {
    let f = Fixture::new();
    let (base, server) = f.hydra(false).await;
    fs::create_dir(f.path("release")).unwrap();
    let file = f.path("release/daedalus-11.6.4-1-preprod-abcdef123-aarch64-darwin.pkg");
    fs::write(&file, b"signed and stapled bytes").unwrap();
    let signature = file.with_extension("pkg.asc");
    fs::write(&signature, b"detached signature").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_drt"))
        .args([
            "fetch-installers",
            "--url",
            &format!("{base}/eval/42"),
            "--env",
            "preprod",
            "-o",
        ])
        .arg(f.path("release"))
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("use a new download directory"));
    assert_eq!(fs::read(file).unwrap(), b"signed and stapled bytes");
    assert_eq!(fs::read(signature).unwrap(), b"detached signature");
    server.abort();
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn hydra_filename_source_mismatch_preserves_existing_release_artifacts() {
    let f = Fixture::new();
    let (base, server) = f.hydra(true).await;
    fs::create_dir(f.path("release")).unwrap();
    let package = f.path("release/daedalus-11.6.4-1-preprod-abcdef123-x86_64-linux.bin");
    fs::write(&package, b"existing unsigned").unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_drt"));
    for (key, value) in f.command().get_envs() {
        if let Some(value) = value {
            command.env(key, value);
        } else {
            command.env_remove(key);
        }
    }
    let output = command
        .arg("sign")
        .arg(f.path("release"))
        .args([
            "--version",
            "11.6.4",
            "--env",
            "preprod",
            "--skip-code-sign",
            "--skip-linux",
            "--skip-windows",
            "--skip-darwin-legacy",
            "--skip-gpg",
        ])
        .env("DRT_HYDRA_URL", base)
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("installer source does not match"));
    assert_eq!(fs::read(package).unwrap(), b"existing unsigned");
    assert!(!f.log().contains("nix build"));
    server.abort();
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn platform_workers_overlap_share_hydra_and_join_before_gpg() {
    let f = Fixture::new();
    fs::write(f.path("parallel-test"), b"").unwrap();
    let (base, server) = f.hydra(false).await;
    let output = f
        .command_without(&["--skip-darwin", "--skip-darwin-legacy"])
        .arg("--skip-code-sign")
        .env("PARALLEL_LANES", "windows arm intel linux")
        .env("DRT_HYDRA_URL", base)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let starts: Vec<_> = stdout
        .lines()
        .filter(|line| line.starts_with("Starting "))
        .collect();
    assert_eq!(
        starts,
        [
            "Starting Windows worker",
            "Starting macOS ARM worker",
            "Starting macOS Intel worker",
            "Starting Linux worker"
        ]
    );
    assert!(
        output.stderr.is_empty(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let gpg = stdout.find("GPG:").unwrap();
    assert_eq!(stdout[..gpg].matches("Worker complete").count(), 4);
    success(output);
    assert_eq!(
        fs::read_to_string(f.path("hydra-lookups"))
            .unwrap()
            .lines()
            .count(),
        1
    );
    assert_eq!(f.log().matches("gpg sign").count(), 7);
    server.abort();
}

#[test]
fn windows_failure_joins_linux_keeps_its_outputs_and_prevents_all_gpg() {
    let f = Fixture::new();
    let output = f
        .command()
        .env("PARALLEL_LANES", "windows linux")
        .env("FAIL_STAGE", "sign")
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("PIN"));
    assert!(String::from_utf8_lossy(&output.stdout).contains("[Linux] Worker complete"));
    assert!(
        f.path("release/daedalus-11.6.4-1-preprod-abcdef123-x86_64-linux.deb")
            .exists()
    );
    assert!(!f.name().exists());
    assert_eq!(f.log().matches("osslsigncode sign").count(), 1);
    assert!(!f.log().contains("gpg sign"));
}

#[test]
fn noninteractive_gpg_fails_before_workers_but_allows_verification_only_reruns() {
    let f = Fixture::new();
    let output = f.command_without(&["--no-gpg-pause"]).output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--no-gpg-pause"));
    assert_eq!(
        String::from_utf8_lossy(&output.stdout)
            .matches("Worker complete")
            .count(),
        0
    );
    assert!(!f.name().exists());
    assert!(!f.log().contains("nix build"));
    assert!(!f.log().contains("nix run"));
    assert!(!f.log().contains("osslsigncode sign"));
    assert!(!f.log().contains("gpg sign"));
    success(f.command().output().unwrap());
    let signatures = f.log().matches("gpg sign").count();
    success(f.command_without(&["--no-gpg-pause"]).output().unwrap());
    assert_eq!(f.log().matches("gpg sign").count(), signatures);
}

#[test]
fn noninteractive_gpg_rejects_missing_sidecars_and_required_resigning_before_workers() {
    let f = Fixture::new();
    success(f.command().output().unwrap());
    let signature = f.name().with_extension("exe.asc");
    fs::remove_file(&signature).unwrap();
    let before = f.log();
    let output = f.command_without(&["--no-gpg-pause"]).output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--no-gpg-pause"));
    assert!(!String::from_utf8_lossy(&output.stdout).contains("Starting "));
    assert_eq!(
        f.log().matches("nix build").count(),
        before.matches("nix build").count()
    );
    assert_eq!(
        f.log().matches("osslsigncode sign").count(),
        before.matches("osslsigncode sign").count()
    );

    fs::write(&signature, b"stale signature").unwrap();
    fs::write(f.name(), b"unsigned replacement").unwrap();
    let output = f.command_without(&["--no-gpg-pause"]).output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--no-gpg-pause"));
    assert!(!String::from_utf8_lossy(&output.stdout).contains("Starting "));
    assert_eq!(fs::read(f.name()).unwrap(), b"unsigned replacement");
    assert_eq!(fs::read(signature).unwrap(), b"stale signature");
    assert_eq!(
        f.log().matches("osslsigncode sign").count(),
        before.matches("osslsigncode sign").count()
    );
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn noninteractive_gpg_fails_before_apple_preflight_or_hydra_discovery() {
    let f = Fixture::new();
    let (base, server) = f.hydra(false).await;
    let output = f
        .command_without(&["--no-gpg-pause", "--skip-darwin", "--skip-darwin-legacy"])
        .env("DRT_HYDRA_URL", base)
        .env_remove("APPLE_TEAM_ID")
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--no-gpg-pause"));
    assert!(!String::from_utf8_lossy(&output.stdout).contains("Starting "));
    assert!(!f.path("hydra-lookups").exists());
    assert!(!f.log().contains("nix run"));
    assert!(!f.log().contains("nix build"));
    server.abort();
}

#[test]
fn verbose_concurrent_diagnostics_are_whole_stdout_messages_and_do_not_block_pipes() {
    let f = Fixture::new();
    let output = f
        .command()
        .args(["--verbose", "--skip-gpg"])
        .env("PARALLEL_LANES", "windows linux")
        .env("DIAGNOSTIC_STRESS", "1024")
        .output()
        .unwrap();
    assert!(
        output.stderr.is_empty(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    let diagnostics: Vec<_> = stdout
        .lines()
        .filter(|line| line.contains("DIAG-"))
        .collect();
    assert_eq!(diagnostics.len(), 2048);
    for line in diagnostics {
        assert!(
            line.starts_with("[Windows] DIAG-windows-") || line.starts_with("[Linux] DIAG-linux-"),
            "{line}"
        );
        assert!(line.ends_with(" END"), "{line}");
        assert_eq!(line.matches("DIAG-").count(), 1);
    }
    success(output);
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

/// The environment of a correctly configured Artifact Signing run.
fn artifact_environment(f: &Fixture, command: &mut Command) {
    f.script("az", "echo 'ERROR: Please run az login' >&2\nexit 1\n");
    f.script("java", "exit 0\n");
    fs::write(f.path("jsign.jar"), b"jar").unwrap();
    write_root(&f.path("roots.pem"));
    command
        .env("WIN_SIGN_BACKEND", "artifact-signing")
        .env("WIN_ARTIFACT_ENDPOINT", "eus.codesigning.azure.net")
        .env("WIN_ARTIFACT_ACCOUNT", "account")
        .env("WIN_ARTIFACT_PROFILE", "profile")
        .env("WIN_ARTIFACT_SUBJECT", "CN=Test Signer")
        .env("WIN_JSIGN_JAR", f.path("jsign.jar"))
        .env("WIN_SIGN_CA_FILE", f.path("roots.pem"))
        .env("WIN_JAVA", f.path("java"))
        .env("WIN_AZ", f.path("az"));
}

fn nothing_ran(f: &Fixture) {
    assert!(!f.log().contains("nix run"), "{}", f.log());
    assert!(!f.log().contains("nix build"), "{}", f.log());
}

#[test]
fn artifact_signing_without_an_azure_sign_in_fails_before_any_build() {
    let f = Fixture::new();
    let mut command = f.windows();
    artifact_environment(&f, &mut command);
    let output = command.output().unwrap();
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("az login"), "{stderr}");
    nothing_ran(&f);
}

#[test]
fn artifact_signing_requires_the_subject_before_any_build() {
    let f = Fixture::new();
    let mut command = f.windows();
    artifact_environment(&f, &mut command);
    f.script("az", "printf 'token\\n'\n");
    let output = command.env_remove("WIN_ARTIFACT_SUBJECT").output().unwrap();
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("WIN_ARTIFACT_SUBJECT"), "{stderr}");
    nothing_ran(&f);
}

#[test]
fn artifact_signing_requires_the_roots_before_any_build() {
    let f = Fixture::new();
    let mut command = f.windows();
    artifact_environment(&f, &mut command);
    f.script("az", "printf 'token\\n'\n");
    let output = command.env_remove("WIN_SIGN_CA_FILE").output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("WIN_SIGN_CA_FILE"));
    nothing_ran(&f);
}

#[test]
fn artifact_signing_with_missing_settings_fails_before_any_build() {
    let f = Fixture::new();
    let output = f
        .windows()
        .env("WIN_SIGN_BACKEND", "artifact-signing")
        .output()
        .unwrap();
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("WIN_ARTIFACT_ENDPOINT"), "{stderr}");
    nothing_ran(&f);
}

#[test]
fn a_forged_installer_is_not_kept_as_already_signed() {
    let f = Fixture::new();
    fs::create_dir(f.path("release")).unwrap();
    fs::write(f.name(), b"MZ looks plausible but carries no signature").unwrap();
    let mut command = f.windows();
    artifact_environment(&f, &mut command);
    let output = command.output().unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("az login"));
    nothing_ran(&f);
}
