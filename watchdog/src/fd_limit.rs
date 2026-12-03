//! The open-file limit that cardano-node, cardano-wallet and every other child
//! inherit.
//!
//! An app started from Finder or the Dock on macOS gets launchd's default soft
//! limit of 256 open files. cardano-node holds its LSM ledger tables, chain
//! database files, peer sockets and local client connections open at once,
//! can need more than 256, and exits with "Too many open files" when it runs
//! out. Children inherit the watchdog's limit, so raising it once, before
//! anything is spawned, covers all of them.

use libc::rlim_t;

/// The highest soft limit asked for. cardano-node needs far fewer descriptors
/// than this, and a bounded limit keeps a child that walks its whole
/// descriptor table cheap.
const CEILING: rlim_t = 65_536;

/// `OPEN_MAX` from macOS's `<sys/syslimits.h>`. setrlimit(2) on macOS documents
/// `min(OPEN_MAX, rlim_max)` as the soft limit it accepts, so this is the
/// value tried when the kernel refuses a higher one.
#[cfg(target_os = "macos")]
const OPEN_MAX: rlim_t = 10_240;

/// What `raise` found and did, for the log.
pub enum Outcome {
    Raised {
        from: rlim_t,
        to: rlim_t,
        hard: rlim_t,
        /// A higher value the kernel refused before `to` was accepted.
        refused: Option<(rlim_t, std::io::Error)>,
    },
    Unchanged {
        soft: rlim_t,
        hard: rlim_t,
    },
    Refused {
        soft: rlim_t,
        hard: rlim_t,
        wanted: rlim_t,
        error: std::io::Error,
    },
    Unreadable(std::io::Error),
}

/// The soft limit to ask for: the hard limit, held to `CEILING` and to the
/// kernel's per-process maximum where it has one, and never below the current
/// soft limit.
fn target_soft_limit(soft: rlim_t, hard: rlim_t, kernel_max: Option<rlim_t>) -> rlim_t {
    let mut target = hard.min(CEILING);
    if let Some(max) = kernel_max {
        target = target.min(max);
    }
    target.max(soft)
}

/// The kernel's per-process maximum, `kern.maxfilesperproc`. With the usual
/// unlimited hard limit, macOS refuses a soft limit above it.
#[cfg(target_os = "macos")]
fn kernel_max_files() -> Option<rlim_t> {
    let mut value: libc::c_int = 0;
    let mut size = std::mem::size_of::<libc::c_int>();
    // Safety: the name is NUL-terminated, and `value` and `size` describe a
    // buffer of the size the kernel writes for this integer sysctl.
    let rc = unsafe {
        libc::sysctlbyname(
            c"kern.maxfilesperproc".as_ptr(),
            (&raw mut value).cast(),
            &mut size,
            std::ptr::null_mut(),
            0,
        )
    };
    (rc == 0 && value > 0).then_some(value as rlim_t)
}

/// Linux holds the hard limit to `fs.nr_open` already.
#[cfg(not(target_os = "macos"))]
fn kernel_max_files() -> Option<rlim_t> {
    None
}

fn set_soft(soft: rlim_t, hard: rlim_t) -> std::io::Result<()> {
    let limit = libc::rlimit {
        rlim_cur: soft,
        rlim_max: hard,
    };
    // Safety: setrlimit only reads the struct passed to it.
    if unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &limit) } == 0 {
        Ok(())
    } else {
        Err(std::io::Error::last_os_error())
    }
}

/// Raise this process's soft `RLIMIT_NOFILE` towards its hard limit. Call it
/// before spawning any child.
pub fn raise() -> Outcome {
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // Safety: getrlimit only writes the struct passed to it.
    if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &mut limit) } != 0 {
        return Outcome::Unreadable(std::io::Error::last_os_error());
    }
    let (soft, hard) = (limit.rlim_cur, limit.rlim_max);
    let wanted = target_soft_limit(soft, hard, kernel_max_files());
    if wanted <= soft {
        return Outcome::Unchanged { soft, hard };
    }
    match set_soft(wanted, hard) {
        Ok(()) => Outcome::Raised {
            from: soft,
            to: wanted,
            hard,
            refused: None,
        },
        Err(error) => {
            #[cfg(target_os = "macos")]
            if wanted > OPEN_MAX && soft < OPEN_MAX && set_soft(OPEN_MAX, hard).is_ok() {
                return Outcome::Raised {
                    from: soft,
                    to: OPEN_MAX,
                    hard,
                    refused: Some((wanted, error)),
                };
            }
            Outcome::Refused {
                soft,
                hard,
                wanted,
                error,
            }
        }
    }
}

fn show(limit: rlim_t) -> String {
    if limit == libc::RLIM_INFINITY {
        "unlimited".to_string()
    } else {
        limit.to_string()
    }
}

impl Outcome {
    pub fn log(&self) {
        match self {
            Outcome::Raised {
                from,
                to,
                hard,
                refused: None,
            } => tracing::info!(
                "open file limit raised from {from} to {to} (hard limit {})",
                show(*hard)
            ),
            Outcome::Raised {
                from,
                to,
                hard,
                refused: Some((wanted, error)),
            } => tracing::info!(
                "open file limit raised from {from} to {to} (hard limit {}); {wanted} was refused: {error}",
                show(*hard)
            ),
            Outcome::Unchanged { soft, hard } => {
                tracing::info!("open file limit {soft} (hard limit {})", show(*hard))
            }
            Outcome::Refused {
                soft,
                hard,
                wanted,
                error,
            } => tracing::warn!(
                "open file limit stays at {soft} (hard limit {}): raising it to {wanted} failed: {error}",
                show(*hard)
            ),
            Outcome::Unreadable(error) => tracing::warn!("open file limit unknown: {error}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn macos_default_is_raised_to_the_kernel_maximum() {
        assert_eq!(
            target_soft_limit(256, libc::RLIM_INFINITY, Some(24_576)),
            24_576
        );
    }

    #[test]
    fn a_kernel_maximum_above_the_ceiling_is_held_to_the_ceiling() {
        assert_eq!(
            target_soft_limit(256, libc::RLIM_INFINITY, Some(122_880)),
            CEILING
        );
    }

    #[test]
    fn linux_default_is_raised_to_the_ceiling() {
        assert_eq!(target_soft_limit(1_024, 524_288, None), CEILING);
    }

    #[test]
    fn a_hard_limit_below_the_ceiling_is_the_target() {
        assert_eq!(target_soft_limit(256, 4_096, None), 4_096);
    }

    #[test]
    fn a_soft_limit_above_the_ceiling_is_kept() {
        assert_eq!(target_soft_limit(1_048_576, 1_048_576, None), 1_048_576);
    }

    #[test]
    fn a_soft_limit_equal_to_the_hard_limit_is_kept() {
        assert_eq!(target_soft_limit(512, 512, None), 512);
    }
}
