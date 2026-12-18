# Implementation plan

Use scoped Rust threads for Windows, ARM macOS, Intel macOS and Linux workers.
Enter the existing Tokio runtime in each worker for asynchronous Hydra IO. Keep
one Windows worker and sequential Linux formats. Extract per-target work into a
shared run context; retain the release lock and metadata ownership in the parent.
Use synchronized one-time Hydra discovery without holding a lock over downloads
or Apple waits. Share the immutable preflighted signing context.

Add a command-scoped progress channel and a single output thread. Release stages,
Hydra retries, notarization events, subprocess diagnostic readers and the tracing
writer forward complete messages to it. Tag workers by OS/architecture; preserve
stderr fallback for standalone commands and binary sign-stream. Drain child pipes
concurrently to avoid deadlocks; never inherit worker diagnostic streams directly.
Stop/drain progress after all joins and before GPG terminal interaction.

Add an explicit --no-gpg-pause option. After existing signature verification and
all successful worker results, pause once for Enter before signing missing GPG
sidecars. Noninteractive signing needs the explicit option; skipped or already
signed runs require no confirmation. Test confirmation without changing global
terminal state or handling any real secret.
Check terminal availability before Apple preflight and worker launch when
signatures will be needed; preserve terminal-free verification-only reruns.
Keep the final confirmation check after workers to cover changed output bytes.

Use existing Nix crane cargoTest/Clippy checks and portable offline fixtures.
Keep changes isolated from the current release worktree and commit the spec/plan
and tested implementation locally. No new dependencies are expected.
