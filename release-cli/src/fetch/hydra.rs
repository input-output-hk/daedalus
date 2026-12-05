//! Locate unsigned Darwin installers in Hydra without executing a Darwin build.
use super::{HydraBuild, HydraEval, download_file, fetch_build, parse_flake};
use anyhow::{Context, Result, bail, ensure};
use reqwest::{Client, Url};
use serde::Deserialize;
use std::{
    collections::HashSet,
    path::{Path, PathBuf},
    time::Duration,
};

const PROJECT: &str = "input-output-hk-daedalus";

pub struct Release {
    client: Client,
    base: Url,
    eval_id: u64,
    builds: Vec<u64>,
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
}

impl Release {
    pub async fn find(rev: &str) -> Result<Self> {
        let base = std::env::var("DRT_HYDRA_URL").unwrap_or_else(|_| "https://ci.iog.io".into());
        Self::find_at(&base, rev).await
    }

    async fn find_at(base: &str, rev: &str) -> Result<Self> {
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
        eprintln!("Hydra: looking for Daedalus evaluation at {rev}");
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
                eprintln!("Hydra: found evaluation {}", eval.id);
                return Ok(Self {
                    client,
                    base,
                    eval_id: eval.id,
                    builds: eval.evaluation.builds,
                });
            }
            if next.is_empty() {
                bail!("no Hydra evaluation found for Daedalus revision {rev}");
            }
            pending = next;
            eprintln!(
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

    pub async fn download(&self, system: &str, env: &str, staging: &Path) -> Result<PathBuf> {
        self.download_polling(system, env, staging, Duration::from_secs(30))
            .await
    }

    async fn download_polling(
        &self,
        system: &str,
        env: &str,
        staging: &Path,
        interval: Duration,
    ) -> Result<PathBuf> {
        ensure!(
            matches!(system, "aarch64-darwin" | "x86_64-darwin"),
            "Hydra acquisition is only for Darwin installers"
        );
        let job = format!("installer.{system}.{env}");
        eprintln!("Hydra: locating {job} in evaluation {}", self.eval_id);
        let base = self.base.as_str().trim_end_matches('/');
        let mut matching = Vec::new();
        for batch in self.builds.chunks(16) {
            let mut tasks = tokio::task::JoinSet::new();
            for id in batch {
                let client = self.client.clone();
                let base = base.to_owned();
                let id = *id;
                tasks.spawn(async move {
                    let build = fetch_build(&client, &base, id).await?;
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
            eprintln!("Hydra: waiting for CI to build {job} (build {})", build.id);
            tokio::time::sleep(interval).await;
            let updated = fetch_build(&self.client, base, build.id).await?;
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
        eprintln!("Hydra: downloading {} (build {})", product.name, build.id);
        let mut temporary = tempfile::NamedTempFile::new_in(staging)?;
        let actual = download_file(
            &self.client,
            base,
            build.id,
            number,
            &product.name,
            temporary.path(),
        )
        .await?;
        ensure!(
            actual.eq_ignore_ascii_case(expected),
            "Hydra SHA-256 mismatch for {}",
            product.name
        );
        temporary.as_file_mut().sync_all()?;
        let destination = staging.join(&product.name);
        temporary
            .persist_noclobber(&destination)
            .map_err(|e| e.error)?;
        eprintln!("Hydra: {} ready (SHA-256 verified)", product.name);
        Ok(destination)
    }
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

    struct Mock {
        polls: AtomicUsize,
        mode: &'static str,
    }
    async fn handler(State(state): State<Arc<Mock>>, OriginalUri(uri): OriginalUri) -> Response {
        let data: Value = match uri.path() {
            "/project/input-output-hk-daedalus" => json!({"jobsets":["master", "pullrequest-7"]}),
            "/jobset/input-output-hk-daedalus/master/evals" => json!({"evals":[],"next":null}),
            "/jobset/input-output-hk-daedalus/pullrequest-7/evals" => {
                if uri.query() == Some("page=1") {
                    json!({"evals":[{"id":99,"flake":"github:input-output-hk/daedalus/1111111111111111111111111111111111111111","builds":[1,2]}],"next":"?page=2"})
                } else {
                    json!({"evals": if state.mode == "absent" { vec![] } else { vec![json!({"id":42,"flake":format!("git+https://github.com/input-output-hk/daedalus?rev={REV}"),"builds":[1,2]})] }, "next":null})
                }
            }
            "/build/1" | "/build/2" => {
                let id = if uri.path() == "/build/1" { 1 } else { 2 };
                let system = if id == 1 {
                    "aarch64-darwin"
                } else {
                    "x86_64-darwin"
                };
                let pending =
                    state.mode == "pending" && state.polls.fetch_add(1, Ordering::SeqCst) < 2;
                let name = if state.mode == "unsafe" {
                    format!("../evil-{system}.pkg")
                } else {
                    format!("daedalus-11.6.4-1-mainnet-abcdef123-{system}.pkg")
                };
                let hash = if state.mode == "hash" {
                    "0".repeat(64)
                } else {
                    hex::encode(sha2::Sha256::digest(b"unsigned pkg"))
                };
                json!({"id":id,"job":format!("installer.{system}.mainnet"),"finished":if pending {0} else {1},"buildstatus":if state.mode=="failed" {1} else {0},"buildproducts":if state.mode=="missing" {json!({})} else {json!({"1":{"type":"file","name":name,"sha256hash":if state.mode=="no-hash" {None} else {Some(hash)}}})}})
            }
            path if path.contains("/download/") => return b"unsigned pkg".to_vec().into_response(),
            _ => return axum::http::StatusCode::NOT_FOUND.into_response(),
        };
        axum::Json(data).into_response()
    }
    async fn server(mode: &'static str) -> (String, tokio::task::JoinHandle<()>, Arc<Mock>) {
        let state = Arc::new(Mock {
            polls: AtomicUsize::new(0),
            mode,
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
        let (base, task, _) = server("ok").await;
        let release = Release::find_at(&base, REV).await.unwrap();
        assert_eq!(release.eval_url(), format!("{base}/eval/42"));
        let staging = tempfile::tempdir().unwrap();
        for system in ["aarch64-darwin", "x86_64-darwin"] {
            let path = release
                .download_polling(system, "mainnet", staging.path(), Duration::ZERO)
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
        }
        task.abort();
    }
    #[tokio::test]
    async fn waits_for_ci_then_downloads_the_same_build() {
        let (base, task, state) = server("pending").await;
        let release = Release::find_at(&base, REV).await.unwrap();
        let staging = tempfile::tempdir().unwrap();
        release
            .download_polling("aarch64-darwin", "mainnet", staging.path(), Duration::ZERO)
            .await
            .unwrap();
        assert!(state.polls.load(Ordering::SeqCst) >= 3);
        task.abort();
    }
    #[tokio::test]
    async fn no_matching_eval_fails_without_a_build_or_download() {
        let (base, task, state) = server("absent").await;
        let error = Release::find_at(&base, REV).await.err().unwrap();
        assert!(error.to_string().contains("no Hydra evaluation"));
        assert_eq!(state.polls.load(Ordering::SeqCst), 0);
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
            let (base, task, _) = server(mode).await;
            let release = Release::find_at(&base, REV).await.unwrap();
            let staging = tempfile::tempdir().unwrap();
            let error = release
                .download_polling("aarch64-darwin", env, staging.path(), Duration::ZERO)
                .await
                .unwrap_err();
            assert!(error.to_string().contains(expected), "{mode}: {error:#}");
            assert_eq!(std::fs::read_dir(staging.path()).unwrap().count(), 0);
            task.abort();
        }
    }
}
