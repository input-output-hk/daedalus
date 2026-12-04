# Ledger replay recovery

The watchdog retains a verified download after conversion fails. The pipeline returns a pending recovery to the supervisor, which owns the user-choice wait, settings persistence, directory validation and retry policy. Retrying discards staging and preserves a forced bootstrap; replay resumes the existing install boundary without another download. Cancel, stop and explicit node continuation remove staging.

Replay discards only downloaded ledger/LSM/volatile/clean state. A partial install keeps the local ledger, LSM and volatile state and merges the downloaded immutable files. All replay installs withhold clean to require node validation. A replay must remove its install record successfully before starting the node; otherwise it reports INSTALL_FAILED and stays stopped.

The renderer immediately shows preparing progress after replay is chosen. Preparation failures have dedicated error copy. User-facing text distinguishes local replay from a full blockchain rebuild and describes the several-hour mainnet cost. Japanese strings remain marked for translation.

Validation covers recovery commands and settings, forced retries below the normal partial-sync threshold, retained local state, cleanup/install failures and UI progress/error behavior. Rust, Jest, TypeScript, lint, i18n and formatting checks use the project's pinned Nix tools.
