# Logging through the `log` facade

## Context

Spec #292 makes logging a cross-cutting concern instead of ad-hoc `println!`
and `eprintln!` calls scattered through the front ends and the audio sink.
Two forces shape the design: the emulator is a library that must stay usable
inside another program's logging setup, and the shipped binaries want useful
output out of the box without a configuration file. A workspace-wide choice
also has to hold for every crate at once, including the ones that are not
binaries.

## Decision

- **Non-test, non-`nes_cpu_test` code reports through the `log` facade.**
  Libraries only emit records; they never install a logger. Binaries install
  `env_logger` with an `info` default filter (`RUST_LOG` overrides it) and no
  timestamps, because a terminal front end prints its own framed output and a
  clock prefix on every line only adds noise.
- **Level vocabulary:** `error` for hard failures that abort an operation,
  `warn` for recoverable problems, skipped functionality and invalid input,
  `info` for status and progress. A failed save-state save or load is a
  `warn`, not an `error`: the state operation failed but the session
  continues, so it is recoverable from the user's point of view.
- **No `debug!` or `trace!`.** The workspace `log` dependency enables
  `release_max_level_info`, so those records compile away in release builds;
  relying on them would make behavior differ between debug and release.
- **Fully qualified macro names** (`log::info!`, `log::warn!`) so a reader can
  see where a record goes without checking imports.
- **Raw stderr is kept only where there is no logger to speak to:**
  `nes_cpu_test`, test modules, and the `nes_core` integration tests and
  benches. These are test harnesses, not shipped front ends.
- **`nes_audio` declares `log` as a normal (non-optional) dependency**, so the
  cpal stream error callback reports through the same facade as the rest of
  the workspace instead of writing to stderr behind the front end's back.

## Considered Options

- **`println!`/`eprintln!` in the front ends.** Rejected: output cannot be
  filtered, redirected to a file by level, or captured by a host embedding the
  emulator, and every new message invents its own format.
- **A workspace logging crate of our own.** Rejected: `log` plus `env_logger`
  already provide the facade and the binary-side setup; a wrapper would only
  add indirection.
- **`tracing`.** Rejected: the emulator emits plain text records with no
  spans, structured fields, or async context to model.
- **One shared `env_logger` init helper.** Rejected: the only candidates are
  the two binary crates, and a shared crate owning three lines would drag
  `env_logger` into `nes_core` or a new utility crate. The duplication is
  smaller than the dependency edge.
- **`debug!` for per-frame detail.** Rejected: `release_max_level_info`
  strips it, so it would only work in debug builds.

## Consequences

- Message text and formatting arguments are unchanged from the previous
  `println!`/`eprintln!` output, including existing `Warning:` prefixes;
  only the destination and level changed.
- Library crates stay silent until the host installs a logger. A front end
  that forgets the init call loses its records, so the init lives at the top
  of each binary's `main`.
- `RUST_LOG` is the only tuning knob; there is no config file or CLI flag for
  log filtering.
- Tests keep using raw stderr, so asserting on log output would require
  capturing the logger instead.
