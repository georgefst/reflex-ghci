# Revision history for reflex-ghci

## Unreleased

* *Breaking change*: `Repl` reports output as it arrives rather than accumulating it. `_repl_output` gives each complete line, tagged with the index of the command that produced it; `_repl_finished` gives the indices of commands whose output is complete; `_repl_sent` and `_repl_running` track commands. Index 0 is startup. `Cmd`, `Lines` and the `Accum` machinery are gone, along with the test helpers `Repl` used to export.
* *Breaking change*: `ghci`, `ghciWatch` and `ghciWatchIgnoring` return a `GHCi`, which interprets the session: its `Activity` (including compilation progress), `LoadResult`s, finished evaluations, and the diagnostics that currently apply, by file. Loads and evaluations that finish together are reported together, as a `NonEmpty`. `hasErrors` is gone, and with it the detection of exceptions by matching GHCi's `*** Exception:` text.
* Diagnostics come from GHC's `-fdiagnostics-as-json` (GHC 9.10 and later), parsed by the new `Reflex.Process.GHCi.Diagnostic`.
* Requires GHC 9.10 or later.
* Reload requests during a load are deferred until it finishes, rather than queued or interrupting it.
* *Breaking change*: the expression `ghciWatch` evaluates after each successful load is a `Behavior`, sampled at that load.
* GHCi runs in a process group of its own, so that interrupting it before a reload can't reach the caller. `ghci` no longer installs a process-wide `SIGINT` handler to protect the caller, nor resets it to the default when GHCi exits, which discarded any handler the caller had installed in the meantime.
* *Breaking change*: `ghci`, `ghciWatch` and `ghciWatchIgnoring` take a `ProcessGroups`, from the new `withProcessGroups`, which kills every session's process group however the program ends, and turns SIGHUP and SIGTERM into an exception in the calling thread so that it gets the chance. GHCi being in a group of its own, it no longer gets the terminal's SIGHUP, so would otherwise outlive a program that ends while it's evaluating something.
* Shutting down interrupts an expression being evaluated before sending `:q`, rather than leaving `:q` unread until GHCi is killed.
* Support reflex-vty 1.3.
* *Breaking change*: `ghciWatch` and `ghciWatchIgnoring` take an `Event` of other commands to send, such as expressions typed in by a user. `_ghci_sent` reports the indices they got.
* `_repl_sent` fires in the same frame as the commands are given, numbered in the order given, so that a caller can tell which index each got. `GHCi`'s new `_ghci_sent` does so for the commands given to `ghci` (or the other commands given to `ghciWatch`).
* *Breaking change*: `_ghci_evaluated` reports an `Evaluated`: each command's index, and the diagnostics it reported, so that errors in an expression can be told apart from those of other commands.
* `isSourceFile`: whether a diagnostic's file is on disk, rather than, say, an expression at the prompt.

## 0.2.0.1

* Support reflex-vty 0.5

## 0.2.0.0

* Support ghc 9.6 and reflex-vty 0.4
* *Breaking change*: Expose a new interface that more robustly represents the state of the child ghci process.
* Show the most recently run commands and allow user to select from them to see their output

## 0.1.5.4

* Support ghc 8.10 and reflex-vty 0.3

## 0.1.5.3

* Loosen version bounds on optparse-applicative and vty

## 0.1.5.2

* Use reflex-vty 0.2

## 0.1.5.1

* Extend version bounds to support reflex 0.8

## 0.1.5.0

* Fix various circumstances under which reflex-ghci would hang due to failure to properly parse GHCi output or failure to detect filesystem changes (the latter particularly on macOS)

## 0.1.4.2

* Tests: Ensure proper shutdown.
* Tests: Fix tests for GHC 8.8.4

## 0.1.4.1

* Library: Require at least version 0.7.1 of `reflex`.
* Library: Require at least version 0.3 of `reflex-process`.
* Library: Expand version bounds for `regex-tdfa` and `vty`.
* Tests: Include test fixtures in sdist.
* Tests: Fix some bugs.

## 0.1.4.0

* Library: Export `shutdown` and `getExitEvent` to make it easier for library users to cleanly exit
* Library: Fix regex to capture "Failed, one module loaded"
* Tests: Add basic test suite, covering module loading, expression execution, exceptions, and filesystem notification-based reloading.
* Library: Reset module output pane scroll position on reload events (like we do with the expression output pane).
* Executable: Show executable version number (taken from cabal file) in help output

## 0.1.3.1

* Update for compatibility with `reflex-process`-0.2.0.0.

## 0.1.3.0

* Library: Fix parsing of "Failed, n modules loaded." message
* Library: Properly initialize when GHCi version message is the first output line
* Executable: Terminate ghci process when ctrl-c is received
* Library: Don't use a separate process group. Send termination signal to process, not group
* Library: Use `watchDirectoryTree` from `Reflex.FSNotify` to avoid symlink cycles when enumerating directories

## 0.1.2.0

* Extract console GHCi widgets from the executable into a library module
* Executable: Run with -Wall when repl command is unspecified

## 0.1.1.0

* Executable: Fix option parser so that there is no expression to evaluate by default

## 0.1.0.0

* Initial release. A reflex-process wrapper for GHCi and cabal repl commands and a reflex-vty-based executable.
