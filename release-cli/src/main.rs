mod arch_repo;
mod cli;
mod direct_sign;
mod fetch;
mod hash;
mod installers;
mod linux_repo_cmd;
mod linux_repo_publish;
mod linux_repo_state;
mod macos;
mod newsfeed_cmd;
mod progress;
mod provenance;
mod repo_signing;
mod s3;
mod serve;
mod sign;
mod version_json;
mod windows;

use anyhow::{Context, Result};
use clap::Parser;
use cli::{Cli, Commands, NewsfeedCommands};
use std::collections::HashMap;

#[tokio::main]
async fn main() -> Result<()> {
    let cli = Cli::parse();
    let verbose = matches!(&cli.command, Commands::Sign { verbose: true, .. });
    let mut log_filter = tracing_subscriber::EnvFilter::from_default_env()
        .add_directive(tracing::Level::WARN.into());
    if !verbose {
        log_filter = log_filter.add_directive("apple_codesign=error".parse()?);
    }
    tracing_subscriber::fmt()
        .with_writer(progress::TraceWriter::default)
        .with_env_filter(log_filter)
        .init();

    match cli.command {
        Commands::Windows { command } => {
            tokio::task::spawn_blocking(move || windows::run(*command)).await?
        }
        Commands::Macos { command } => {
            // The signing library uses blocking HTTP for timestamps. Keep its
            // runtime separate from DRT's asynchronous command dispatcher.
            tokio::task::spawn_blocking(move || macos::run(command)).await?
        }
        Commands::Sign {
            installers_dir,
            source_version,
            environment,
            skip_linux,
            gpg_user,
            skip_gpg,
            no_gpg_pause,
            skip_code_sign,
            skip_darwin,
            skip_darwin_legacy,
            skip_windows,
            verbose,
        } => {
            tokio::task::spawn_blocking(move || {
                direct_sign::run(direct_sign::Options {
                    installers_dir,
                    source_version,
                    environment,
                    skip_linux,
                    gpg_user,
                    skip_gpg,
                    no_gpg_pause,
                    skip_code_sign,
                    skip_darwin,
                    skip_darwin_legacy,
                    skip_windows,
                    verbose,
                })
            })
            .await?
        }

        Commands::Release {
            installers_dir,
            bucket,
            bucket_url,
            release_notes,
            dry_run,
            test,
            skip_version_json,
            repo,
            skip_tag_check,
        } => {
            cmd_release(ReleaseOptions {
                installers_dir: &installers_dir,
                bucket: &bucket,
                bucket_url: &bucket_url,
                release_notes,
                dry_run,
                test,
                skip_version_json,
                repo: &repo,
                skip_tag_check,
            })
            .await
        }

        Commands::Newsfeed { command } => match command {
            NewsfeedCommands::Release {
                repos,
                installer_json,
                release_notes,
            } => {
                newsfeed_cmd::cmd_newsfeed_release(
                    &repos.env,
                    &repos.newsfeed_repo,
                    &repos.verification_repo,
                    &installer_json,
                    release_notes.as_deref(),
                )
                .await
            }
            NewsfeedCommands::Publish {
                repos,
                bucket,
                bucket_url,
                dry_run,
            } => {
                newsfeed_cmd::cmd_newsfeed_publish(
                    &repos.env,
                    &repos.newsfeed_repo,
                    &repos.verification_repo,
                    &bucket,
                    &bucket_url,
                    dry_run,
                )
                .await
            }
            NewsfeedCommands::Message { repos, min_version } => {
                newsfeed_cmd::cmd_newsfeed_message(
                    &repos.env,
                    &repos.newsfeed_repo,
                    &repos.verification_repo,
                    &min_version,
                )
                .await
            }
        },

        Commands::PublishLinuxRepos {
            installers_dir,
            state_dir,
            initialize,
            gc_grace_days,
            bucket,
            bucket_url,
            gpg_user,
            endpoint_url,
            no_acl,
            dry_run,
            skip_apt,
            skip_yum,
            skip_arch,
        } => {
            linux_repo_cmd::cmd_publish_linux_repos(linux_repo_cmd::PublishLinuxReposOpts {
                installers_dir: &installers_dir,
                state_dir: &state_dir,
                initialize,
                gc_grace_days,
                bucket: &bucket,
                bucket_url: &bucket_url,
                endpoint_url,
                gpg_user: gpg_user.as_deref(),
                no_acl,
                dry_run,
                skip_apt,
                skip_yum,
                skip_arch,
            })
            .await
        }

        Commands::FetchInstallers { url, env, out_dir } => {
            fetch::fetch_installers(&url, &env, &out_dir).await
        }

        Commands::Serve {
            port,
            host,
            installers,
            release_notes,
        } => {
            let dir = installers::InstallerDir::load(&installers)?;
            serve::serve(&host, port, dir, release_notes).await
        }
    }
}

/// HTTP client for the GitHub API, carrying GITHUB_TOKEN when one is set.
fn github_client() -> Result<reqwest::Client> {
    let mut headers = reqwest::header::HeaderMap::new();
    if let Ok(token) = std::env::var("GITHUB_TOKEN") {
        if !token.is_empty() {
            let mut value = reqwest::header::HeaderValue::from_str(&format!("Bearer {token}"))
                .context("GITHUB_TOKEN is not a valid header value")?;
            value.set_sensitive(true);
            headers.insert(reqwest::header::AUTHORIZATION, value);
        }
    }
    reqwest::Client::builder()
        .user_agent("drt/0.1")
        .default_headers(headers)
        .build()
        .context("building the GitHub API client")
}

/// Everything `cmd_release` needs, grouped so the signature stays readable as
/// options accumulate.
struct ReleaseOptions<'a> {
    installers_dir: &'a std::path::Path,
    bucket: &'a str,
    bucket_url: &'a str,
    release_notes: Option<String>,
    dry_run: bool,
    test: bool,
    skip_version_json: bool,
    repo: &'a str,
    skip_tag_check: bool,
}

async fn cmd_release(opts: ReleaseOptions<'_>) -> Result<()> {
    let ReleaseOptions {
        installers_dir,
        bucket,
        bucket_url,
        release_notes,
        dry_run,
        test,
        skip_version_json,
        repo,
        skip_tag_check,
    } = opts;
    let installer_dir = installers::InstallerDir::load(installers_dir)?;

    println!("Version  : {}", installer_dir.version);
    println!("Cluster  : {}", bucket_url);
    println!("Bucket   : {}", bucket);
    println!("Dry run  : {dry_run}");
    println!("Test mode: {test}");
    println!();

    for inst in &installer_dir.installers {
        println!("  {} [{}]", inst.filename, inst.platform.display_name());
    }
    println!();

    // ── 0. Provenance ────────────────────────────────────────────────────────
    // Before anything is hashed, signed or uploaded: do these artifacts come
    // from one commit, and is it the commit the release tag names?
    println!("=== Checking provenance ===");
    let tag = provenance::release_tag(&installer_dir)?;
    let tag_rev = if skip_tag_check {
        println!("  tag check skipped (--skip-tag-check)");
        None
    } else {
        let client = github_client()?;
        Some(provenance::resolve_tag_commit(&client, repo, &tag).await?)
    };
    provenance::verify(&installer_dir, tag_rev.as_deref())?;
    println!();

    // ── 1. Hash ──────────────────────────────────────────────────────────────
    println!("=== Hashing ===");
    let mut hashes: HashMap<installers::Platform, hash::Hashes> = HashMap::new();
    for inst in &installer_dir.installers {
        print!("  {} … ", inst.filename);
        let h = hash::hash_file(&inst.path)?;
        println!(
            "blake2b-cbor={:.16}…  sha256={:.16}…",
            h.blake2b_cbor, h.sha256
        );
        hashes.insert(inst.platform, h);
    }

    // ── 2. Collect signatures ─────────────────────────────────────────────────
    let mut signatures: HashMap<installers::Platform, Option<String>> = HashMap::new();
    for inst in &installer_dir.installers {
        let sig = inst.read_signature()?;
        if sig.is_some() {
            println!("  sig found: {}", inst.sig_path().display());
        }
        signatures.insert(inst.platform, sig);
    }

    // ── 4a. Dry run ───────────────────────────────────────────────────────────
    if dry_run {
        let urls: HashMap<_, _> = installer_dir
            .installers
            .iter()
            .map(|inst| {
                (
                    inst.platform,
                    format!("https://{bucket_url}/{}", inst.filename),
                )
            })
            .collect();

        let vj = version_json::VersionJson::build(
            &installer_dir.version,
            &hashes,
            &urls,
            &signatures,
            release_notes,
        );
        println!("\n=== Version JSON (dry run) ===");
        println!("{}", serde_json::to_string_pretty(&vj)?);
        return Ok(());
    }

    // ── 4b. Upload ────────────────────────────────────────────────────────────
    let s3 =
        s3::S3Client::new(bucket.to_string(), bucket_url.to_string(), None, true, None).await?;
    if s3.key_prefix.is_empty() {
        println!("\n=== Uploading to s3://{} ===", s3.bucket);
    } else {
        println!(
            "\n=== Uploading to s3://{}/{} ===",
            s3.bucket, s3.key_prefix
        );
    }

    let mut urls: HashMap<installers::Platform, String> = HashMap::new();
    for inst in &installer_dir.installers {
        let h = &hashes[&inst.platform];
        let url = s3
            .upload_installer(&inst.path, &h.blake2b_cbor, &inst.filename)
            .await?;
        urls.insert(inst.platform, url);
    }

    for inst in &installer_dir.installers {
        let sig_path = inst.sig_path();
        if sig_path.exists() {
            let sig_filename = sig_path.file_name().unwrap().to_str().unwrap().to_string();
            s3.upload_signature(&sig_path, &sig_filename).await?;
        }
    }

    // ── 5. Generate + upload version JSON ─────────────────────────────────────
    let vj = version_json::VersionJson::build(
        &installer_dir.version,
        &hashes,
        &urls,
        &signatures,
        release_notes,
    );
    let json = serde_json::to_vec_pretty(&vj)?;
    if skip_version_json {
        println!("\n=== Skipping daedalus-latest-version.json (--skip-version-json) ===");
        println!("{}", String::from_utf8_lossy(&json));
        return Ok(());
    }
    let version_url = s3.upload_version_json(&json).await?;

    // ── 6. (Test mode) Upload newsfeed stub + verification ────────────────────
    let mut newsfeed_urls: Option<(String, String)> = None;
    if test {
        let env = installer_dir
            .meta
            .env
            .as_deref()
            .unwrap_or("mainnet")
            .to_string();
        println!("\n=== Uploading newsfeed stub (--test) ===");
        let nf = serve::build_newsfeed(&installer_dir, &hashes, &urls)?;
        let newsfeed_key = format!("newsfeed/newsfeed_{env}.json");
        let verification_key = format!("newsfeed-verification/{env}/{}.txt", nf.timestamp_ms);
        // no-store: newsfeed JSON changes on every run; verification files are
        // unique-by-timestamp so caching is fine, but no-store avoids any
        // chance of a stale hash being served after a re-run.
        s3.upload_bytes(
            &newsfeed_key,
            &nf.bytes,
            "application/json",
            Some("no-store"),
        )
        .await?;
        s3.upload_bytes(
            &verification_key,
            nf.sha256_hex.as_bytes(),
            "text/plain",
            Some("no-store"),
        )
        .await?;
        newsfeed_urls = Some((s3.cdn_url(&newsfeed_key), s3.cdn_url(&verification_key)));
    }

    println!("\n=== Done ===");
    println!("Version : {}", installer_dir.version);
    println!("JSON    : {version_url}");
    println!();
    for inst in &installer_dir.installers {
        if let Some(url) = urls.get(&inst.platform) {
            println!("  {} [{}]", url, inst.platform.display_name());
        }
    }
    if let Some((newsfeed_url, verification_url)) = newsfeed_urls {
        println!();
        println!("Newsfeed     : {newsfeed_url}");
        println!("Verification : {verification_url}");
    }

    Ok(())
}
