//! Independent OS work, with an explicit join before interactive GPG signing.
use anyhow::{Context, Result, ensure};
use std::{
    io::{self, BufRead, IsTerminal, Write},
    thread,
};

pub(super) fn run<T: Send>(
    workers: Vec<(&'static str, Vec<T>)>,
    operation: impl Fn(&T) -> Result<()> + Sync,
) -> Result<()> {
    thread::scope(|scope| {
        let mut handles = Vec::new();
        for (name, targets) in workers {
            if targets.is_empty() {
                continue;
            }
            crate::progress!("Starting {name} worker");
            let operation = &operation;
            let runtime = tokio::runtime::Handle::current();
            handles.push((
                name,
                scope.spawn(move || {
                    let _runtime = runtime.enter();
                    crate::progress::in_worker(name, || {
                        let result = targets.iter().try_for_each(operation);
                        match &result {
                            Ok(()) => crate::progress!("Worker complete"),
                            Err(error) => crate::progress!("Worker failed: {error:#}"),
                        }
                        result
                    })
                }),
            ));
        }
        let mut failures = Vec::new();
        // Always join every worker, including after another worker fails. Apple
        // submissions already in flight must keep their resumable checkpoints.
        for (name, handle) in handles {
            match handle.join() {
                Ok(Ok(())) => (),
                Ok(Err(error)) => failures.push(format!("{name}: {error:#}")),
                Err(_) => failures.push(format!("{name}: worker panicked")),
            }
        }
        ensure!(
            failures.is_empty(),
            "Platform workers failed; GPG signing was not started:\n{}",
            failures.join("\n")
        );
        Ok(())
    })
}

pub(super) fn require_gpg_terminal(unattended: bool) -> Result<()> {
    if unattended {
        return Ok(());
    }
    ensure!(
        io::stdin().is_terminal(),
        "GPG signing needs an interactive confirmation; use --no-gpg-pause for unattended signing or --skip-gpg"
    );
    Ok(())
}

pub(super) fn confirm_gpg(unattended: bool) -> Result<()> {
    require_gpg_terminal(unattended)?;
    if unattended {
        return Ok(());
    }
    confirmation(&mut io::stdin().lock(), &mut io::stdout().lock())
}

fn confirmation(input: &mut impl BufRead, output: &mut impl Write) -> Result<()> {
    writeln!(
        output,
        "All selected installers are ready. Have your GPG passphrase ready from your vault."
    )?;
    write!(
        output,
        "Press Enter to start GPG signing; paste the passphrase only when GPG prompts: "
    )?;
    output.flush()?;
    let mut line = zeroize::Zeroizing::new(String::new());
    ensure!(
        input
            .read_line(&mut line)
            .context("reading GPG confirmation")?
            != 0,
        "GPG confirmation ended without input; no GPG signature was created"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        sync::atomic::{AtomicBool, AtomicUsize, Ordering},
        time::{Duration, Instant},
    };

    fn rendezvous(started: &AtomicUsize, required: usize) -> Result<()> {
        started.fetch_add(1, Ordering::SeqCst);
        let deadline = Instant::now() + Duration::from_secs(5);
        while started.load(Ordering::SeqCst) < required {
            ensure!(Instant::now() < deadline, "workers did not overlap");
            thread::sleep(Duration::from_millis(1));
        }
        Ok(())
    }

    #[tokio::test]
    async fn both_mac_notarizations_overlap_other_platforms_and_finish_before_join() {
        let all_started = AtomicUsize::new(0);
        let arm = AtomicBool::new(false);
        let intel = AtomicBool::new(false);
        run(
            vec![
                ("Windows", vec![0]),
                ("macOS ARM", vec![1]),
                ("macOS Intel", vec![2]),
                ("Linux", vec![3]),
            ],
            |target| {
                rendezvous(&all_started, 4)?;
                // The same coordinator runs complete signing/notary/staple jobs.
                if *target == 1 {
                    arm.store(true, Ordering::SeqCst);
                }
                if *target == 2 {
                    intel.store(true, Ordering::SeqCst);
                }
                Ok(())
            },
        )
        .unwrap();
        assert!(arm.load(Ordering::SeqCst) && intel.load(Ordering::SeqCst));
    }

    #[tokio::test]
    async fn failed_windows_worker_does_not_detach_an_inflight_mac_worker() {
        let all_started = AtomicUsize::new(0);
        let mac_complete = AtomicBool::new(false);
        let result = run(
            vec![("Windows", vec![false]), ("macOS ARM", vec![true])],
            |mac| {
                rendezvous(&all_started, 2)?;
                if !mac {
                    anyhow::bail!("CKR_PIN_EXPIRED");
                }
                mac_complete.store(true, Ordering::SeqCst);
                Ok(())
            },
        );
        assert!(
            result
                .unwrap_err()
                .to_string()
                .contains("GPG signing was not started")
        );
        assert!(mac_complete.load(Ordering::SeqCst));
    }

    #[test]
    fn gpg_checkpoint_requires_input_and_never_echoes_it() {
        let mut output = Vec::new();
        assert!(confirmation(&mut io::Cursor::new(b""), &mut output).is_err());
        output.clear();
        confirmation(&mut io::Cursor::new(b"discarded input\n"), &mut output).unwrap();
        let output = String::from_utf8(output).unwrap();
        assert!(output.contains("Press Enter"));
        assert!(!output.contains("discarded input"));
        confirm_gpg(true).unwrap();
    }
}
