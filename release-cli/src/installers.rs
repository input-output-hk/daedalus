use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};

/// Which OS/arch an installer targets, inferred from the filename.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Platform {
    LinuxBin,  // self-extracting .bin
    LinuxDeb,  // Debian/Ubuntu .deb
    LinuxRpm,  // Fedora/RHEL .rpm
    LinuxArch, // Arch Linux .pkg.tar.zst
    MacOsArm,  // aarch64-darwin (Apple Silicon)
    MacOsX86,  // x86_64-darwin  (Intel)
    Windows,
}

impl Platform {
    /// Infer platform from the installer filename.
    /// `.pkg.tar.zst` is checked before the extension-only match to avoid
    /// collision with macOS `.pkg` files.
    /// macOS `.pkg` files must contain `aarch64-darwin` or `x86_64-darwin`.
    pub fn from_filename(filename: &str) -> Option<Self> {
        if filename.ends_with(".pkg.tar.zst") {
            return Some(Self::LinuxArch);
        }
        let ext = Path::new(filename).extension()?.to_str()?;
        match ext {
            "bin" => Some(Self::LinuxBin),
            "deb" => Some(Self::LinuxDeb),
            "rpm" => Some(Self::LinuxRpm),
            "exe" => Some(Self::Windows),
            "pkg" if filename.contains("aarch64-darwin") => Some(Self::MacOsArm),
            "pkg" if filename.contains("x86_64-darwin") => Some(Self::MacOsX86),
            _ => None,
        }
    }

    pub fn display_name(self) -> &'static str {
        match self {
            Platform::LinuxBin => "Linux (self-extracting .bin)",
            Platform::LinuxDeb => "Linux (Debian .deb)",
            Platform::LinuxRpm => "Linux (RPM .rpm)",
            Platform::LinuxArch => "Linux (Arch .pkg.tar.zst)",
            Platform::MacOsArm => "macOS (Apple Silicon)",
            Platform::MacOsX86 => "macOS (Intel)",
            Platform::Windows => "Windows",
        }
    }

    /// Key for the newsfeed softwareUpdate map, or `None` if this format is
    /// not surfaced in the newsfeed.  Package-manager formats (deb/rpm/arch)
    /// appear only in daedalus-latest-version.json; only the .bin
    /// auto-update installer is included in the newsfeed.
    pub fn newsfeed_key(self) -> Option<&'static str> {
        match self {
            Platform::LinuxBin => Some("linux"),
            Platform::LinuxDeb => None,
            Platform::LinuxRpm => None,
            Platform::LinuxArch => None,
            Platform::MacOsArm => Some("darwin-arm"),
            Platform::MacOsX86 => Some("darwin"),
            Platform::Windows => Some("win32"),
        }
    }
}

pub struct Installer {
    pub path: PathBuf,
    /// Bare filename (e.g. `daedalus-6.0.1-mainnet-x86_64-linux.bin`).
    pub filename: String,
    pub platform: Platform,
}

impl Installer {
    /// Path to the GPG detached-signature file (filename + ".asc").
    pub fn sig_path(&self) -> PathBuf {
        self.path
            .parent()
            .unwrap_or(Path::new("."))
            .join(format!("{}.asc", self.filename))
    }

    /// Path to the unsigned-original companion file (`stem-unsigned.ext`).
    pub fn unsigned_path(&self) -> PathBuf {
        let unsigned_name = match self.filename.rsplit_once('.') {
            Some((stem, ext)) => format!("{stem}-unsigned.{ext}"),
            None => format!("{}-unsigned", self.filename),
        };
        self.path
            .parent()
            .unwrap_or(Path::new("."))
            .join(unsigned_name)
    }

    /// Returns true if the `-unsigned.` companion already exists, meaning this
    /// installer was already code-signed in a previous run.
    pub fn is_already_code_signed(&self) -> bool {
        self.unsigned_path().exists()
    }

    /// Read the signature file contents, returning `None` if absent.
    pub fn read_signature(&self) -> Result<Option<String>> {
        let p = self.sig_path();
        if p.exists() {
            Ok(Some(
                std::fs::read_to_string(&p).with_context(|| format!("reading {}", p.display()))?,
            ))
        } else {
            Ok(None)
        }
    }
}

/// Metadata written by `drt fetch-installers` and read by `drt sign` / `drt release`.
/// Stored as `meta.json` in the installer directory.
/// Falls back to reading a plain `version` file if `meta.json` is absent.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Meta {
    pub version: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub gitrev: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub nar_hash: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub env: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub eval_url: Option<String>,
}

/// Everything in an installer directory.
pub struct InstallerDir {
    pub dir: PathBuf,
    pub version: String,
    pub meta: Meta,
    pub installers: Vec<Installer>,
}

impl InstallerDir {
    /// Scan `dir` for installer files (.bin / .pkg / .exe) and read metadata.
    /// Tries `meta.json` first; falls back to a plain `version` file.
    pub fn load(dir: &Path) -> Result<Self> {
        anyhow::ensure!(
            !dir.join("signing-probe.json").try_exists()?,
            "macOS compatibility probe output is not a release directory"
        );
        let meta_path = dir.join("meta.json");
        let meta = if meta_path.exists() {
            let data = std::fs::read_to_string(&meta_path)
                .with_context(|| format!("reading {}", meta_path.display()))?;
            serde_json::from_str::<Meta>(&data)
                .with_context(|| format!("parsing {}", meta_path.display()))?
        } else {
            let version = std::fs::read_to_string(dir.join("version"))
                .with_context(|| {
                    format!(
                        "neither 'meta.json' nor 'version' file found in {}",
                        dir.display()
                    )
                })?
                .trim()
                .to_string();
            Meta {
                version,
                gitrev: None,
                nar_hash: None,
                env: None,
                eval_url: None,
            }
        };
        let version = meta.version.clone();

        let mut installers: Vec<Installer> = std::fs::read_dir(dir)
            .with_context(|| format!("reading directory {}", dir.display()))?
            .filter_map(|entry| {
                let entry = entry.ok()?;
                let path = entry.path();
                if !path.is_file() {
                    return None;
                }
                let filename = path.file_name()?.to_str()?.to_string();
                // Skip unsigned originals left over from the signing step.
                if filename.contains("-unsigned.") {
                    return None;
                }
                let platform = Platform::from_filename(&filename)?;
                Some(Installer {
                    path,
                    filename,
                    platform,
                })
            })
            .collect();

        // Stable order for deterministic output
        installers.sort_by(|a, b| a.filename.cmp(&b.filename));

        anyhow::ensure!(
            !installers.is_empty(),
            "no installer files (.bin, .pkg, .exe) found in {}",
            dir.display()
        );

        Ok(InstallerDir {
            dir: dir.to_path_buf(),
            version,
            meta,
            installers,
        })
    }
}
