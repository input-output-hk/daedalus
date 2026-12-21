use clap::{Args, Parser, Subcommand};
use std::path::PathBuf;

#[derive(Parser)]
#[command(name = "drt", about = "Daedalus release tool", version)]
pub struct Cli {
    #[command(subcommand)]
    pub command: Commands,
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn serve_is_loopback_by_default_and_accepts_an_explicit_lan_address() {
        for (args, expected) in [
            (vec!["drt", "serve"], "127.0.0.1"),
            (vec!["drt", "serve", "--host", "192.0.2.10"], "192.0.2.10"),
        ] {
            let Cli {
                command: Commands::Serve { host, .. },
            } = Cli::try_parse_from(args).unwrap()
            else {
                panic!("expected serve");
            };
            assert_eq!(host, expected);
        }
    }
}

#[derive(Subcommand)]
pub enum Commands {
    /// Inspect a local PKCS#11 token or sign Windows files without SSH.
    Windows {
        #[command(subcommand)]
        command: Box<crate::windows::WindowsCommand>,
    },
    /// macOS release compatibility checks (experimental; does not publish).
    Macos {
        #[command(subcommand)]
        command: crate::macos::MacosCommand,
    },
    /// Hash installers, collect existing .asc signatures, upload to S3,
    /// and push daedalus-latest-version.json.
    ///
    /// Expects an INSTALLERS_DIR containing:
    ///   - one or more installer files (.bin, .pkg, .exe)
    ///   - a 'meta.json' file (written by `drt sign` or `drt fetch-installers`)
    ///   - (optional) pre-existing .asc signature files from `drt sign`
    Release {
        /// Directory containing installer files and a 'meta.json' file.
        #[arg(default_value = "installers")]
        installers_dir: PathBuf,

        /// S3 bucket name (e.g. update-cardano-mainnet.iohk.io).
        #[arg(long)]
        bucket: String,

        /// Public base URL for the bucket, without protocol
        /// (e.g. update-cardano-mainnet.iohk.io).
        #[arg(long)]
        bucket_url: String,

        /// Release notes text to embed in daedalus-latest-version.json.
        #[arg(long)]
        release_notes: Option<String>,

        /// Dry-run: hash but do NOT upload to S3.
        /// Prints the version JSON that would be uploaded.
        #[arg(long)]
        dry_run: bool,

        /// Test mode: also upload newsfeed stub and verification file to S3.
        /// In production, newsfeeds are managed via GitHub — omit this flag.
        #[arg(long)]
        test: bool,

        /// Upload installers and signatures but skip updating daedalus-latest-version.json.
        /// Useful for staging binaries before making them the latest version.
        #[arg(long)]
        skip_version_json: bool,

        /// Repository, as owner/name, whose tags name the release commits.
        /// Resolved over the GitHub API; GITHUB_TOKEN is used when set.
        #[arg(long, default_value = "input-output-hk/daedalus")]
        repo: String,

        /// Do not resolve the release tag; check only that the installers are
        /// internally consistent.
        ///
        /// Useful when the tag has not been pushed yet.
        #[arg(long)]
        skip_tag_check: bool,
    },

    /// Obtain Nix/Hydra installers and sign a release from a Git revision/tag.
    /// Windows signing runs locally through a PKCS#11 token (default) or Microsoft
    /// Artifact Signing, chosen with WIN_SIGN_BACKEND. No SSH signing is supported.
    /// macOS signs app/package code locally, notarizes with Apple and staples the ticket.
    ///
    /// Runtime credentials are read from environment variables:
    ///   WIN_SIGN_BACKEND — pkcs11 (default) or artifact-signing
    ///   WIN_PKCS11_MODULE/KEY/ENGINE, WIN_SIGN_CERT/PIN_FILE — Windows token
    ///   WIN_ARTIFACT_ENDPOINT/ACCOUNT/PROFILE — Artifact Signing account and profile
    ///   WIN_JSIGN_JAR, WIN_JAVA, WIN_AZ — jsign jar, java and Azure CLI (az login first)
    ///   WIN_ARTIFACT_SUBJECT — exact subject of our signing certificate (required)
    ///   WIN_SIGN_CA_FILE — trust roots for the signature (required; WIN_SIGN_TSA_CA_FILE
    ///     adds separate roots for the timestamp, otherwise the same file is used)
    ///   WIN_TIMESTAMP_URL, WIN_SIGN_DESCRIPTION, WIN_SIGN_URL — optional
    ///   APPLE_TEAM_ID, APPLE_CODESIGN_P12/APPLE_CODESIGN, APPLE_SIGN_P12/APPLE_SIGN
    ///   APPLE_NOTARY_USER/PASS — Apple ID and app-specific password
    ///   APPLE_NOTARY_KEY_FILE — optional App Store Connect JSON API key instead
    ///
    /// GPG signs installers unless --skip-gpg is given. Select a key with
    /// --gpg-user or GPG_USER, otherwise GnuPG uses its default key.
    Sign {
        /// Release directory; created if missing. Metadata is written to meta.json.
        #[arg(default_value = "installers")]
        installers_dir: PathBuf,

        /// Daedalus Git revision or tag to build and sign (no prior fetch needed).
        #[arg(long = "version", value_name = "GITREV_OR_TAG")]
        source_version: String,

        /// Release environment; required for a new directory, otherwise read from meta.json.
        #[arg(long = "env")]
        environment: Option<String>,

        /// Skip obtaining Linux installers and packages.
        #[arg(long)]
        skip_linux: bool,

        /// GPG key ID / e-mail for signing (overrides GPG_USER env var).
        /// Omit to use the default GPG key.
        #[arg(long)]
        gpg_user: Option<String>,

        /// Skip GPG signing entirely.
        #[arg(long)]
        skip_gpg: bool,
        /// Begin GPG signing without the interactive confirmation checkpoint.
        #[arg(long)]
        no_gpg_pause: bool,

        /// Obtain unsigned macOS / Windows installers instead of code signing.
        #[arg(long)]
        skip_code_sign: bool,

        /// Skip obtaining/signing the aarch64-darwin (Apple Silicon) installer.
        #[arg(long)]
        skip_darwin: bool,

        /// Skip obtaining/signing the x86_64-darwin (Intel) installer.
        #[arg(long)]
        skip_darwin_legacy: bool,

        /// Skip obtaining/signing the Windows installer.
        #[arg(long)]
        skip_windows: bool,

        /// Stream full Nix/build logs and evaluation warnings (otherwise only on failure).
        #[arg(short, long)]
        verbose: bool,
    },

    /// Download unsigned installer artifacts from a Hydra eval into a local
    /// directory, ready for `drt sign` / `drt release`.
    ///
    /// Fetches all `installer.<system>.<env>` builds, downloads the .bin /
    /// .pkg / .exe files, verifies SHA-256, and writes a `meta.json` file.
    FetchInstallers {
        /// Hydra eval URL (e.g. https://ci.iog.io/eval/107478).
        #[arg(long)]
        url: String,

        /// Cluster / environment to fetch (e.g. mainnet, preprod, preview).
        #[arg(long)]
        env: String,

        /// Directory to write installers and meta.json into.
        #[arg(long, short)]
        out_dir: PathBuf,
    },

    /// Newsfeed management: add release entries, standalone messages, or
    /// publish the current newsfeed to an S3 bucket for testing.
    Newsfeed {
        #[command(subcommand)]
        command: NewsfeedCommands,
    },

    /// Build and publish APT, YUM, and Arch Linux package repositories
    /// to a Cloudflare R2 (or any S3-compatible) bucket.
    ///
    /// Imports INSTALLERS_DIR into persistent deployment-host state. Rebuilds
    /// signed indexes from the current and previous release of each native
    /// package identity, then automatically collects expired older releases.
    ///
    /// REPO_ACCESS_KEY_ID and REPO_SECRET_ACCESS_KEY override the standard
    /// AWS SDK credential chain. REPO_ENDPOINT_URL overrides --endpoint-url.
    ///
    /// For Cloudflare R2, set AWS_ENDPOINT_URL to your R2 endpoint and
    /// pass --no-acl (R2 buckets manage public access at the bucket level).
    PublishLinuxRepos {
        /// Directory containing .deb, .rpm, and/or .pkg.tar.zst files.
        #[arg(default_value = "installers")]
        installers_dir: PathBuf,

        /// Persistent inventory on the sole publishing host; back this up.
        #[arg(long, env = "REPO_STATE_DIR")]
        state_dir: PathBuf,

        /// Initialize new state from the COMPLETE existing package set.
        #[arg(long)]
        initialize: bool,

        /// Days to retain withdrawn package files before automatic deletion.
        #[arg(long, default_value_t = 7)]
        gc_grace_days: u64,

        /// S3/R2 bucket name.
        #[arg(long, env = "REPO_BUCKET")]
        bucket: String,

        /// Public base URL for the bucket, without protocol
        /// (e.g. pkgs.daedaluswallet.io).
        #[arg(long, env = "REPO_BUCKET_URL")]
        bucket_url: String,

        /// GPG key ID / e-mail for signing (overrides GPG_USER env var).
        #[arg(long)]
        gpg_user: Option<String>,

        /// S3-compatible endpoint URL (e.g. https://<id>.r2.cloudflarestorage.com).
        /// Overrides AWS_ENDPOINT_URL when set.
        #[arg(long)]
        endpoint_url: Option<String>,

        /// Skip S3 ACL on all uploads.
        /// Required when the bucket does not support per-object ACLs (Cloudflare R2 default).
        #[arg(long)]
        no_acl: bool,

        /// Preview imports, retention and GC without changing state or contacting S3.
        #[arg(long)]
        dry_run: bool,

        /// Skip APT (.deb) repository generation.
        #[arg(long)]
        skip_apt: bool,

        /// Skip YUM (.rpm) repository generation.
        #[arg(long)]
        skip_yum: bool,

        /// Skip Arch (.pkg.tar.zst) repository generation.
        #[arg(long)]
        skip_arch: bool,
    },

    /// Run a local HTTP server that emulates the S3 update bucket plus
    /// the newsfeed endpoints, for end-to-end tester workflows.
    ///
    /// All URLs printed at startup can be dropped straight into
    /// launcher-config.yaml overrides.
    Serve {
        /// Port to listen on.
        #[arg(short, long, default_value_t = 8080)]
        port: u16,

        /// Address to bind to.
        #[arg(long, default_value = "127.0.0.1")]
        host: String,

        /// Directory with installer files and a 'meta.json' file.
        #[arg(long, default_value = "installers")]
        installers: PathBuf,

        /// Release notes text to embed in the served version JSON.
        #[arg(long)]
        release_notes: Option<String>,
    },
}

// ── Shared newsfeed repo args ─────────────────────────────────────────────────

/// Common arguments shared by all `drt newsfeed` subcommands.
///
/// All three can be supplied via environment variables so you only need to
/// set them once in a `.envrc` or shell profile:
///   NEWSFEED_ENV               — environment (mainnet, preprod, preview, …)
///   NEWSFEED_REPO     — path to daedalus-newsfeed-content
///   NEWSFEED_VERIFICATION_REPO — path to daedalus-newsfeed-verification
#[derive(Args)]
pub struct NewsfeedRepoArgs {
    /// Environment: mainnet, preprod, preview, …
    #[arg(long, env = "NEWSFEED_ENV")]
    pub env: String,

    /// Path to the daedalus-newsfeed-content repository.
    #[arg(long, env = "NEWSFEED_REPO")]
    pub newsfeed_repo: PathBuf,

    /// Path to the daedalus-newsfeed-verification repository.
    #[arg(long, env = "NEWSFEED_VERIFICATION_REPO")]
    pub verification_repo: PathBuf,
}

// ── Newsfeed subcommands ──────────────────────────────────────────────────────

#[derive(Subcommand)]
pub enum NewsfeedCommands {
    /// Add a software-update + announcement entry for a new Daedalus release.
    ///
    /// Fetches installer metadata (version, SHA-256, URLs) from the installer
    /// JSON, builds a draft of the two new newsfeed items, opens $EDITOR for
    /// review, then writes the updated newsfeed JSON and verification file.
    ///
    /// NEWSFEED_INSTALLER_JSON — overrides --installer-json
    Release {
        #[command(flatten)]
        repos: NewsfeedRepoArgs,

        /// URL of daedalus-latest-version.json (the installer manifest).
        #[arg(long, env = "NEWSFEED_INSTALLER_JSON")]
        installer_json: String,

        /// Release notes URL (e.g. GitHub release page).
        /// The ja-JP URL is this value suffixed with #japanese.
        /// Defaults to https://github.com/input-output-hk/daedalus/releases/tag/<version>
        /// derived from the installer JSON.
        #[arg(long)]
        release_notes: Option<String>,
    },

    /// Upload the local newsfeed JSON and verification file to an S3 bucket.
    ///
    /// Reads the current state of both repos and uploads to the bucket so you
    /// can point a local Daedalus instance at the bucket URL for end-to-end
    /// testing before pushing to GitHub.
    ///
    /// NEWSFEED_BUCKET     — overrides --bucket
    /// NEWSFEED_BUCKET_URL — overrides --bucket-url
    Publish {
        #[command(flatten)]
        repos: NewsfeedRepoArgs,

        /// S3 bucket name (e.g. update-cardano-mainnet.iohk.io).
        #[arg(long, env = "NEWSFEED_BUCKET")]
        bucket: String,

        /// Public base URL for the bucket, without protocol.
        #[arg(long, env = "NEWSFEED_BUCKET_URL")]
        bucket_url: String,

        /// Print what would be uploaded without actually uploading.
        #[arg(long)]
        dry_run: bool,
    },

    /// Add a standalone announcement message (not tied to a release).
    ///
    /// Opens $EDITOR with a single announcement item template.  Fill in the
    /// title, content, and action fields, then save to write the updated
    /// newsfeed JSON and verification file.
    Message {
        #[command(flatten)]
        repos: NewsfeedRepoArgs,

        /// Minimum Daedalus version to target.
        /// The item's target range will be ">=MIN_VERSION".
        /// Defaults to "2.3.0" (all auto-update capable installs).
        #[arg(long, default_value = "2.3.0")]
        min_version: String,
    },
}
