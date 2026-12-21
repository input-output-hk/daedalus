//! Locate unsigned Darwin installers in Hydra without executing a Darwin build.
use super::{HydraBuild, HydraEval, download_with_retry_delay, fetch_build, parse_flake};
use anyhow::{Context, Result, bail, ensure};
use reqwest::{Client, Url};
use serde::Deserialize;
use std::{
    collections::HashSet,
    fs::{self, File, OpenOptions},
    path::{Path, PathBuf},
    time::Duration,
};

const PROJECT: &str = "input-output-hk-daedalus";

pub struct Release {
    client: Client,
    base: Url,
    eval_id: u64,
    builds: Vec<u64>,
    cache: PathBuf,
    wait_timeout: Duration,
}

#[derive(Deserialize)]
struct Project {
    jobsets: Vec<String>,
}

#[derive(Deserialize)]
struct EvalPage {
    evals: Vec<Eval>,
    next: Option<String>,
}

#[derive(Deserialize)]
struct Eval {
    id: u64,
    #[serde(flatten)]
    evaluation: HydraEval,
}

fn endpoint(base: &Url, segments: &[&str]) -> Result<Url> {
    let mut url = base.clone();
    url.path_segments_mut()
        .map_err(|_| anyhow::anyhow!("invalid Hydra base URL"))?
        .pop_if_empty()
        .extend(segments);
    Ok(url)
}

async fn json<T: serde::de::DeserializeOwned>(client: &Client, url: Url) -> Result<T> {
    retry_request(
        || async {
            client
                .get(url.clone())
                .header("Accept", "application/json")
                .timeout(Duration::from_secs(60))
                .send()
                .await
                .with_context(|| format!("requesting {url}"))?
                .error_for_status()?
                .json()
                .await
                .with_context(|| format!("reading Hydra JSON from {url}"))
        },
        Duration::from_secs(1),
    )
    .await
}

async fn retry_request<T, F, Fut>(mut request: F, delay: Duration) -> Result<T>
where
    F: FnMut() -> Fut,
    Fut: std::future::Future<Output = Result<T>>,
{
    for attempt in 1..=3 {
        match request().await {
            Ok(result) => return Ok(result),
            Err(error) if attempt < 3 => {
                crate::progress!("Hydra: request failed ({attempt}/3): {error:#}; retrying");
                tokio::time::sleep(delay).await;
            }
            Err(error) => return Err(error),
        }
    }
    unreachable!()
}

async fn build_with_retry(
    client: &Client,
    base: &str,
    id: u64,
    delay: Duration,
) -> Result<HydraBuild> {
    retry_request(
        || async {
            tokio::time::timeout(Duration::from_secs(60), fetch_build(client, base, id))
                .await
                .context("Hydra build lookup timed out")?
        },
        delay,
    )
    .await
}

impl Release {
    pub async fn find(rev: &str) -> Result<Self> {
        let base = std::env::var("DRT_HYDRA_URL").unwrap_or_else(|_| "https://ci.iog.io".into());
        let cache = std::env::var_os("XDG_CACHE_HOME")
            .filter(|p| !p.is_empty())
            .map(PathBuf::from)
            .or_else(|| std::env::var_os("HOME").map(|p| PathBuf::from(p).join(".cache")))
            .context("set XDG_CACHE_HOME or HOME for the unsigned installer cache")?;
        ensure!(
            cache.is_absolute(),
            "unsigned installer cache location must be absolute"
        );
        let seconds = std::env::var("DRT_HYDRA_WAIT_SECONDS")
            .unwrap_or_else(|_| "21600".into())
            .parse::<u64>()?;
        ensure!(
            (1..=86400).contains(&seconds),
            "DRT_HYDRA_WAIT_SECONDS must be between 1 and 86400"
        );
        let mut release = Self::find_at(&base, rev, &cache.join("drt/hydra")).await?;
        release.wait_timeout = Duration::from_secs(seconds);
        Ok(release)
    }

    async fn find_at(base: &str, rev: &str, cache: &Path) -> Result<Self> {
        ensure!(
            rev.len() == 40 && rev.bytes().all(|b| b.is_ascii_hexdigit()),
            "Hydra lookup requires a full Git revision"
        );
        let base = Url::parse(base).context("invalid DRT_HYDRA_URL")?;
        ensure!(
            matches!(base.scheme(), "https" | "http")
                && base.username().is_empty()
                && base.password().is_none()
                && base.query().is_none()
                && base.fragment().is_none(),
            "invalid Hydra server URL"
        );
        let client = Client::builder()
            .user_agent("drt/0.1")
            .redirect(reqwest::redirect::Policy::none())
            .connect_timeout(Duration::from_secs(30))
            .timeout(Duration::from_secs(1800))
            .build()?;
        crate::progress!("Hydra: looking for Daedalus evaluation at {rev}");
        let project: Project = json(&client, endpoint(&base, &["project", PROJECT])?).await?;
        let mut jobsets: Vec<_> = project
            .jobsets
            .into_iter()
            .collect::<HashSet<_>>()
            .into_iter()
            .collect();
        jobsets.sort();
        let mut pending: Vec<_> = jobsets.into_iter().map(|jobset| (jobset, 1u32)).collect();
        // Breadth-first discovery checks recent evals in all jobsets (including
        // PRs) before older pages. Never use an unrelated latest-success build.
        for _ in 0..100 {
            let mut next = Vec::new();
            let mut matching = Vec::new();
            for batch in pending.chunks(16) {
                let mut tasks = tokio::task::JoinSet::new();
                for (jobset, page) in batch {
                    let mut url = endpoint(&base, &["jobset", PROJECT, jobset, "evals"])?;
                    url.query_pairs_mut().append_pair("page", &page.to_string());
                    let client = client.clone();
                    let jobset = jobset.clone();
                    let page = *page;
                    tasks.spawn(async move {
                        Ok::<_, anyhow::Error>((
                            jobset,
                            page,
                            json::<EvalPage>(&client, url).await?,
                        ))
                    });
                }
                while let Some(result) = tasks.join_next().await {
                    let (jobset, page, data) = result.context("Hydra discovery task failed")??;
                    matching.extend(data.evals.into_iter().filter(|eval| {
                        eval.evaluation
                            .flake
                            .as_deref()
                            .and_then(|flake| parse_flake(flake).0)
                            .as_deref()
                            == Some(rev)
                    }));
                    if data.next.is_some() {
                        next.push((jobset, page + 1));
                    }
                }
            }
            if let Some(eval) = matching.into_iter().max_by_key(|eval| eval.id) {
                crate::progress!("Hydra: found evaluation {}", eval.id);
                return Ok(Self {
                    client,
                    base,
                    eval_id: eval.id,
                    builds: eval.evaluation.builds,
                    cache: cache.join(rev),
                    wait_timeout: Duration::from_secs(21600),
                });
            }
            if next.is_empty() {
                bail!("no Hydra evaluation found for Daedalus revision {rev}");
            }
            pending = next;
            crate::progress!(
                "Hydra: searching older evaluation history (page {})",
                pending[0].1
            );
        }
        bail!(
            "Hydra evaluation search exceeded 100 pages per jobset for {rev}; no artifact selected"
        )
    }

    pub fn eval_url(&self) -> String {
        format!(
            "{}/eval/{}",
            self.base.as_str().trim_end_matches('/'),
            self.eval_id
        )
    }

    /// Downloads the unsigned macOS installer of `env` for `system`.
    /// `experimental` says whether `env` is an experimental network, whose
    /// jobs Hydra builds under `experimental-networks`.
    pub async fn download(
        &self,
        system: &str,
        env: &str,
        experimental: bool,
        staging: &Path,
    ) -> Result<PathBuf> {
        self.download_polling(system, env, experimental, staging, Duration::from_secs(30))
            .await
    }

    async fn download_polling(
        &self,
        system: &str,
        env: &str,
        experimental: bool,
        staging: &Path,
        interval: Duration,
    ) -> Result<PathBuf> {
        tokio::time::timeout(
            self.wait_timeout,
            self.download_inner(system, env, experimental, staging, interval),
        )
        .await
        .context("Hydra acquisition deadline reached; rerun to resume")?
    }

    async fn download_inner(
        &self,
        system: &str,
        env: &str,
        experimental: bool,
        staging: &Path,
        interval: Duration,
    ) -> Result<PathBuf> {
        ensure!(
            matches!(system, "aarch64-darwin" | "x86_64-darwin"),
            "Hydra acquisition is only for Darwin installers"
        );
        let job = installer_job(system, env, experimental);
        crate::progress!("Hydra: locating {job} in evaluation {}", self.eval_id);
        let base = self.base.as_str().trim_end_matches('/');
        let mut matching = Vec::new();
        for batch in self.builds.chunks(16) {
            let mut tasks = tokio::task::JoinSet::new();
            for id in batch {
                let client = self.client.clone();
                let base = base.to_owned();
                let id = *id;
                tasks.spawn(async move {
                    let build =
                        build_with_retry(&client, &base, id, interval.min(Duration::from_secs(3)))
                            .await?;
                    ensure!(build.id == id, "Hydra returned the wrong build ID");
                    Ok::<_, anyhow::Error>(build)
                });
            }
            while let Some(result) = tasks.join_next().await {
                let build = result.context("Hydra build lookup task failed")??;
                if build.job == job {
                    matching.push(build);
                }
            }
        }
        ensure!(
            matching.len() == 1,
            "expected one Hydra job {job} in evaluation {}; found {}",
            self.eval_id,
            matching.len()
        );
        let mut build = matching.pop().unwrap();
        while build.finished != Some(1) {
            crate::progress!("Hydra: waiting for CI to build {job} (build {})", build.id);
            tokio::time::sleep(interval).await;
            let updated = build_with_retry(
                &self.client,
                base,
                build.id,
                interval.min(Duration::from_secs(3)),
            )
            .await?;
            ensure!(
                updated.id == build.id && updated.job == job,
                "Hydra build identity changed while waiting"
            );
            build = updated;
        }
        ensure!(
            build.buildstatus == Some(0),
            "Hydra build {} ({job}) failed with status {:?}: {}/build/{}",
            build.id,
            build.buildstatus,
            base,
            build.id
        );
        let (number, product) = select_product(&build, system)?;
        let expected = product
            .sha256hash
            .as_deref()
            .context("Hydra installer has no SHA-256")?;
        ensure!(
            expected.len() == 64 && expected.bytes().all(|b| b.is_ascii_hexdigit()),
            "invalid Hydra installer SHA-256"
        );
        let cache_dir = self.cache.join(expected.to_ascii_lowercase());
        fs::create_dir_all(&cache_dir).context("creating unsigned installer cache")?;
        let cache_path = cache_dir.join(&product.name);
        let lock_path = cache_dir.join(format!("{}.lock", product.name));
        // Acquiring a cross-process lock can block; keep it off the async
        // worker so another task can complete the download we're waiting for.
        let _lock = tokio::task::spawn_blocking(move || -> Result<File> {
            let file = OpenOptions::new()
                .read(true)
                .write(true)
                .create(true)
                .truncate(false)
                .open(lock_path)?;
            file.lock()
                .context("locking unsigned installer cache entry")?;
            Ok(file)
        })
        .await
        .context("unsigned cache lock task failed")??;
        if let Ok(metadata) = fs::symlink_metadata(&cache_path) {
            ensure!(
                metadata.is_file(),
                "unsigned installer cache entry is not a regular file"
            );
            crate::progress!("Hydra: checking cached unsigned {}", product.name);
            if super::sha256_file(&cache_path)?.eq_ignore_ascii_case(expected) {
                crate::progress!(
                    "Hydra: reusing cached unsigned {} (SHA-256 verified)",
                    product.name
                );
                return stage_cached(&cache_path, staging);
            }
            crate::progress!(
                "Hydra: cached unsigned {} failed SHA-256; downloading again",
                product.name
            );
        }
        crate::progress!("Hydra: downloading {} (build {})", product.name, build.id);
        let mut temporary = tempfile::NamedTempFile::new_in(&cache_dir)?;
        let actual = download_with_retry_delay(
            &self.client,
            base,
            build.id,
            number,
            &product.name,
            temporary.path(),
            interval.min(Duration::from_secs(3)),
        )
        .await?;
        ensure!(
            actual.eq_ignore_ascii_case(expected),
            "Hydra SHA-256 mismatch for {}",
            product.name
        );
        temporary.as_file_mut().sync_all()?;
        temporary.persist(&cache_path).map_err(|e| e.error)?;
        File::open(&cache_dir)?.sync_all()?;
        crate::progress!("Hydra: {} ready (SHA-256 verified)", product.name);
        stage_cached(&cache_path, staging)
    }
}

/// The Hydra job that builds the unsigned macOS installer of `env` for
/// `system`: `installer.<system>.<env>` for a release network, and
/// `experimental-networks.<env>.installer.<system>` for an experimental one.
fn installer_job(system: &str, env: &str, experimental: bool) -> String {
    if experimental {
        format!("experimental-networks.{env}.installer.{system}")
    } else {
        format!("installer.{system}.{env}")
    }
}

fn stage_cached(cache: &Path, staging: &Path) -> Result<PathBuf> {
    let mut temporary = tempfile::NamedTempFile::new_in(staging)?;
    std::io::copy(&mut File::open(cache)?, temporary.as_file_mut())?;
    temporary.as_file().sync_all()?;
    let destination = staging.join(
        cache
            .file_name()
            .context("cached installer has no filename")?,
    );
    temporary
        .persist_noclobber(&destination)
        .map_err(|e| e.error)?;
    Ok(destination)
}

fn select_product<'a>(
    build: &'a HydraBuild,
    system: &str,
) -> Result<(&'a str, &'a super::HydraProduct)> {
    let mut products = build
        .buildproducts
        .iter()
        .filter(|(_, p)| p.kind == "file" && p.name.ends_with(&format!("-{system}.pkg")));
    let (number, product) = products
        .next()
        .context("Hydra build has no matching unsigned macOS PKG")?;
    ensure!(
        products.next().is_none(),
        "Hydra build has multiple matching macOS PKGs"
    );
    ensure!(
        !number.is_empty() && number.bytes().all(|b| b.is_ascii_digit()),
        "invalid Hydra product number"
    );
    ensure!(
        !product.name.starts_with('.')
            && product
                .name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"-._".contains(&b)),
        "unsafe Hydra installer filename"
    );
    Ok((number, product))
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::{
        Router,
        extract::{OriginalUri, State},
        response::{IntoResponse, Response},
    };
    use serde_json::{Value, json};
    use std::sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    };
    const REV: &str = "abcdef1234567890abcdef1234567890abcdef12";
    const OTHER_REV: &str = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb";

    struct Mock {
        polls: AtomicUsize,
        downloads: AtomicUsize,
        mode: &'static str,
        cache: tempfile::TempDir,
    }
    async fn handler(State(state): State<Arc<Mock>>, OriginalUri(uri): OriginalUri) -> Response {
        let revision = if state.mode == "other-rev" {
            OTHER_REV
        } else {
            REV
        };
        let payload: &[u8] = if state.mode == "updated" {
            b"updated unsigned pkg"
        } else {
            b"unsigned pkg"
        };
        let data: Value = match uri.path() {
            "/project/input-output-hk-daedalus" => json!({"jobsets":["master", "pullrequest-7"]}),
            "/jobset/input-output-hk-daedalus/master/evals" => json!({"evals":[],"next":null}),
            "/jobset/input-output-hk-daedalus/pullrequest-7/evals" => {
                if uri.query() == Some("page=1") {
                    json!({"evals":[{"id":99,"flake":"github:input-output-hk/daedalus/1111111111111111111111111111111111111111","builds":[1,2]}],"next":"?page=2"})
                } else {
                    // The same evaluation also builds an experimental network's
                    // installer in "with-dojo".
                    let builds = if state.mode == "with-dojo" {
                        json!([1, 2, 3])
                    } else {
                        json!([1, 2])
                    };
                    json!({"evals": if state.mode == "absent" { vec![] } else { vec![json!({"id":42,"flake":format!("git+https://github.com/input-output-hk/daedalus?rev={revision}"),"builds":builds})] }, "next":null})
                }
            }
            "/build/1" | "/build/2" => {
                if state.mode == "poll-fail" && state.polls.fetch_add(1, Ordering::SeqCst) == 0 {
                    return axum::http::StatusCode::SERVICE_UNAVAILABLE.into_response();
                }
                let id = if uri.path() == "/build/1" { 1 } else { 2 };
                let system = if id == 1 {
                    "aarch64-darwin"
                } else {
                    "x86_64-darwin"
                };
                let pending = state.mode == "forever-pending"
                    || (state.mode == "pending" && state.polls.fetch_add(1, Ordering::SeqCst) < 2);
                let name = if state.mode == "unsafe" {
                    format!("../evil-{system}.pkg")
                } else {
                    format!("daedalus-11.6.4-1-mainnet-{}-{system}.pkg", &revision[..9])
                };
                let hash = if state.mode == "hash" {
                    "0".repeat(64)
                } else {
                    hex::encode(sha2::Sha256::digest(payload))
                };
                json!({"id":id,"job":format!("installer.{system}.mainnet"),"finished":if pending {0} else {1},"buildstatus":if state.mode=="failed" {1} else {0},"buildproducts":if state.mode=="missing" {json!({})} else {json!({"1":{"type":"file","name":name,"sha256hash":if state.mode=="no-hash" {None} else {Some(hash)}}})}})
            }
            "/build/3" => {
                let name = format!(
                    "daedalus-12.0.1-1-dojo-{}-aarch64-darwin.pkg",
                    &revision[..9]
                );
                let hash = hex::encode(sha2::Sha256::digest(payload));
                json!({"id":3,"job":"experimental-networks.dojo.installer.aarch64-darwin","finished":1,"buildstatus":0,"buildproducts":{"1":{"type":"file","name":name,"sha256hash":hash}}})
            }
            path if path.contains("/download/") => {
                let attempt = state.downloads.fetch_add(1, Ordering::SeqCst);
                if state.mode == "download-fail"
                    || (state.mode == "download-once-fail" && attempt == 0)
                {
                    return axum::http::StatusCode::SERVICE_UNAVAILABLE.into_response();
                }
                return payload.to_vec().into_response();
            }
            _ => return axum::http::StatusCode::NOT_FOUND.into_response(),
        };
        axum::Json(data).into_response()
    }
    async fn server(mode: &'static str) -> (String, tokio::task::JoinHandle<()>, Arc<Mock>) {
        let state = Arc::new(Mock {
            polls: AtomicUsize::new(0),
            downloads: AtomicUsize::new(0),
            mode,
            cache: tempfile::tempdir().unwrap(),
        });
        let router = Router::new().fallback(handler).with_state(state.clone());
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let base = format!("http://{}", listener.local_addr().unwrap());
        let task = tokio::spawn(async move {
            axum::serve(listener, router).await.unwrap();
        });
        (base, task, state)
    }
    use sha2::Digest;

    #[tokio::test]
    async fn discovers_paginated_pr_eval_and_downloads_both_architectures() {
        let (base, task, state) = server("ok").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        assert_eq!(release.eval_url(), format!("{base}/eval/42"));
        let staging = tempfile::tempdir().unwrap();
        for system in ["aarch64-darwin", "x86_64-darwin"] {
            let path = release
                .download_polling(system, "mainnet", false, staging.path(), Duration::ZERO)
                .await
                .unwrap();
            assert!(
                path.file_name()
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .ends_with(&format!("-{system}.pkg"))
            );
            assert_eq!(std::fs::read(path).unwrap(), b"unsigned pkg");
            let reused = tempfile::tempdir().unwrap();
            release
                .download_polling(system, "mainnet", false, reused.path(), Duration::ZERO)
                .await
                .unwrap();
        }
        assert_eq!(state.downloads.load(Ordering::SeqCst), 2);
        task.abort();
    }
    #[tokio::test]
    async fn waits_for_ci_then_downloads_the_same_build() {
        let (base, task, state) = server("pending").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let staging = tempfile::tempdir().unwrap();
        release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                staging.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        assert!(state.polls.load(Ordering::SeqCst) >= 3);
        task.abort();
    }
    #[tokio::test]
    async fn retries_transient_build_lookup_and_download_failures() {
        for mode in ["poll-fail", "download-once-fail"] {
            let (base, task, state) = server(mode).await;
            let release = Release::find_at(&base, REV, state.cache.path())
                .await
                .unwrap();
            let staging = tempfile::tempdir().unwrap();
            let path = release
                .download_polling(
                    "aarch64-darwin",
                    "mainnet",
                    false,
                    staging.path(),
                    Duration::ZERO,
                )
                .await
                .unwrap();
            assert_eq!(fs::read(path).unwrap(), b"unsigned pkg");
            assert_eq!(
                state.downloads.load(Ordering::SeqCst),
                if mode == "download-once-fail" { 2 } else { 1 }
            );
            task.abort();
        }
    }
    #[tokio::test]
    async fn queued_build_deadline_preserves_existing_staging() {
        let (base, task, state) = server("forever-pending").await;
        let mut release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        release.wait_timeout = Duration::from_millis(25);
        let staging = tempfile::tempdir().unwrap();
        let kept = staging.path().join("kept.pkg");
        fs::write(&kept, b"existing signed installer").unwrap();
        let error = release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                staging.path(),
                Duration::from_millis(1),
            )
            .await
            .unwrap_err();
        assert!(error.to_string().contains("deadline"));
        assert_eq!(fs::read(kept).unwrap(), b"existing signed installer");
        assert_eq!(state.downloads.load(Ordering::SeqCst), 0);
        task.abort();
    }
    #[tokio::test]
    async fn no_matching_eval_fails_without_a_build_or_download() {
        let (base, task, state) = server("absent").await;
        let error = Release::find_at(&base, REV, state.cache.path())
            .await
            .err()
            .unwrap();
        assert!(error.to_string().contains("no Hydra evaluation"));
        assert_eq!(state.polls.load(Ordering::SeqCst), 0);
        task.abort();
    }
    #[tokio::test]
    async fn reuses_verified_unsigned_input_across_staging_directories() {
        let (base, task, state) = server("ok").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let first = tempfile::tempdir().unwrap();
        let path = release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                first.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        // Signing/staging changes cannot modify the persistent unsigned input.
        fs::write(path, b"signed output").unwrap();
        let second = tempfile::tempdir().unwrap();
        let rediscovered = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let path = rediscovered
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                second.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        assert_eq!(fs::read(path).unwrap(), b"unsigned pkg");
        assert_eq!(state.downloads.load(Ordering::SeqCst), 1);
        task.abort();
    }
    #[tokio::test]
    async fn corrupt_cached_input_is_downloaded_and_verified_again() {
        let (base, task, state) = server("ok").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let staging = tempfile::tempdir().unwrap();
        let path = release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                staging.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        let cached = release
            .cache
            .join(hex::encode(sha2::Sha256::digest(b"unsigned pkg")))
            .join(path.file_name().unwrap());
        fs::write(&cached, b"corrupted").unwrap();
        let second = tempfile::tempdir().unwrap();
        let path = release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                second.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        assert_eq!(fs::read(path).unwrap(), b"unsigned pkg");
        assert_eq!(fs::read(cached).unwrap(), b"unsigned pkg");
        assert_eq!(state.downloads.load(Ordering::SeqCst), 2);
        task.abort();
    }
    #[tokio::test]
    async fn concurrent_acquisition_downloads_once() {
        let (base, task, state) = server("ok").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let first = tempfile::tempdir().unwrap();
        let second = tempfile::tempdir().unwrap();
        let (a, b) = tokio::join!(
            release.download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                first.path(),
                Duration::ZERO
            ),
            release.download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                second.path(),
                Duration::ZERO
            )
        );
        assert_eq!(fs::read(a.unwrap()).unwrap(), b"unsigned pkg");
        assert_eq!(fs::read(b.unwrap()).unwrap(), b"unsigned pkg");
        assert_eq!(state.downloads.load(Ordering::SeqCst), 1);
        task.abort();
    }
    #[tokio::test]
    async fn failed_download_never_publishes_a_cache_entry() {
        let (base, task, state) = server("download-fail").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let staging = tempfile::tempdir().unwrap();
        let error = release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                staging.path(),
                Duration::ZERO,
            )
            .await
            .unwrap_err();
        assert!(format!("{error:#}").contains("503"));
        let hash = hex::encode(sha2::Sha256::digest(b"unsigned pkg"));
        let entries: Vec<_> = fs::read_dir(release.cache.join(hash))
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(entries.len(), 1);
        assert!(entries[0].to_str().unwrap().ends_with(".lock"));
        assert_eq!(fs::read_dir(staging.path()).unwrap().count(), 0);
        task.abort();
    }
    #[tokio::test]
    async fn different_revision_and_updated_hydra_hash_select_distinct_cache_entries() {
        let (base, task, state) = server("ok").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let staging = tempfile::tempdir().unwrap();
        release
            .download_polling(
                "aarch64-darwin",
                "mainnet",
                false,
                staging.path(),
                Duration::ZERO,
            )
            .await
            .unwrap();
        for (mode, rev, bytes) in [
            ("updated", REV, b"updated unsigned pkg".as_slice()),
            ("other-rev", OTHER_REV, b"unsigned pkg".as_slice()),
        ] {
            let (base, other_task, other_state) = server(mode).await;
            let release = Release::find_at(&base, rev, state.cache.path())
                .await
                .unwrap();
            let staging = tempfile::tempdir().unwrap();
            let path = release
                .download_polling(
                    "aarch64-darwin",
                    "mainnet",
                    false,
                    staging.path(),
                    Duration::ZERO,
                )
                .await
                .unwrap();
            assert_eq!(fs::read(path).unwrap(), bytes);
            assert_eq!(other_state.downloads.load(Ordering::SeqCst), 1);
            other_task.abort();
        }
        assert_eq!(state.downloads.load(Ordering::SeqCst), 1);
        task.abort();
    }
    #[tokio::test]
    async fn rejects_failed_builds_wrong_environment_unsafe_names_and_unverified_bytes() {
        for (mode, env, expected) in [
            ("failed", "mainnet", "failed"),
            ("ok", "preprod", "expected one Hydra job"),
            ("missing", "mainnet", "no matching"),
            ("unsafe", "mainnet", "unsafe"),
            ("hash", "mainnet", "mismatch"),
            ("no-hash", "mainnet", "no SHA-256"),
        ] {
            let (base, task, state) = server(mode).await;
            let release = Release::find_at(&base, REV, state.cache.path())
                .await
                .unwrap();
            let staging = tempfile::tempdir().unwrap();
            let error = release
                .download_polling("aarch64-darwin", env, false, staging.path(), Duration::ZERO)
                .await
                .unwrap_err();
            assert!(error.to_string().contains(expected), "{mode}: {error:#}");
            assert_eq!(std::fs::read_dir(staging.path()).unwrap().count(), 0);
            task.abort();
        }
    }
    #[test]
    fn release_networks_keep_their_job_names_and_experimental_networks_have_their_own() {
        assert_eq!(
            installer_job("aarch64-darwin", "mainnet", false),
            "installer.aarch64-darwin.mainnet"
        );
        assert_eq!(
            installer_job("x86_64-darwin", "mainnet", false),
            "installer.x86_64-darwin.mainnet"
        );
        assert_eq!(
            installer_job("aarch64-darwin", "dojo", true),
            "experimental-networks.dojo.installer.aarch64-darwin"
        );
    }
    #[tokio::test]
    async fn finds_release_and_experimental_installers_in_one_evaluation() {
        let (base, task, state) = server("with-dojo").await;
        let release = Release::find_at(&base, REV, state.cache.path())
            .await
            .unwrap();
        let staging = tempfile::tempdir().unwrap();
        for (env, experimental, name) in [
            (
                "mainnet",
                false,
                format!("daedalus-11.6.4-1-mainnet-{}-aarch64-darwin.pkg", &REV[..9]),
            ),
            (
                "dojo",
                true,
                format!("daedalus-12.0.1-1-dojo-{}-aarch64-darwin.pkg", &REV[..9]),
            ),
        ] {
            let path = release
                .download_polling(
                    "aarch64-darwin",
                    env,
                    experimental,
                    staging.path(),
                    Duration::ZERO,
                )
                .await
                .unwrap();
            assert_eq!(path.file_name().unwrap().to_str().unwrap(), name);
        }
        // An experimental network has no job under the release name.
        let error = release
            .download_polling(
                "aarch64-darwin",
                "dojo",
                false,
                staging.path(),
                Duration::ZERO,
            )
            .await
            .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("expected one Hydra job installer.aarch64-darwin.dojo"),
            "{error:#}"
        );
        assert_eq!(fs::read_dir(staging.path()).unwrap().count(), 2);
        task.abort();
    }
}
