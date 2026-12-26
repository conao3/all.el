# Stage 2 independent disproof

Reviewed `a7548a9301930d7c60bb7c1b696f029678f790f9` on Debian 13, GNU Emacs 30.1.
Four findings survived, including two leads assigned local IDs CI1 and P1.
None were disproved or vetoed. P1 requires the first-marker correction below.

## S1. Same-size hook edits bypass stale-result protection

Survived at `all.el:158`.

I used the audit fixture with a hook that replaces character 5 only while it is a space. After inserting X, the view held "Xhit abc\n", the source held "Xhit\nabc\n", and all--check-source accepted it. Deleting the visible space then produced "Xhitabc\n" in the source. The conditional hook did nothing on this second edit.

The net size check accepts the hook's new tick. Both all-before-change-function and all-mode-goto trust that tick. The shifted-results test exercises extra growth and the independent-edit test changes the source after propagation. Neither catches this case. Require refresh on divergence while preserving property-only changes and synthetic display newlines.

## S2. Buttercup has no remaining project test consumer

Survived at `Cask:8-9`.

The old describe/it suite was replaced in 0b917a1. The current suite loads cl-lib, ert and all. The pre-commit hook calls make test, which compiles and runs Emacs with -Q. The package header requires only Emacs. A tracked-file search found no other Buttercup dependency or caller outside the audit.

Limit cleanup to the obsolete development dependency. Retain the Cask manifest, sources and package-file declaration for external tooling. External users of the development environment cannot be enumerated here.

## CI1. Cask setup has no consumer in the matrix

Survived at `.github/workflows/test.yml:24`.

Both conditional branches run make test directly. The snapshot branch only changes failure handling. Neither invokes Cask or installs manifest dependencies. All 21 tests passed locally without Cask.

I checked GitHub's jobs API for run 51855955454. Cask setup took 3, 4, 4, 5 and 4 seconds for 26.1, 26.2, 26.3, 31.1 and snapshot. That is 20 aggregate runner-seconds in one run. Parallel execution and second-resolution timestamps preclude a guaranteed elapsed saving. This survives as unused setup. Python removal, cancellation and timeouts have no demonstrated benefit here. A future workflow edit would need a lock update.

## P1. Sparse rendering benefits from incremental line counts with a correct first label

Survived at `all.el:211`.

The benchmark shortcut fails when narrowing starts inside a line. Narrow "xxxhit\nskip\nhit\n" from position 4 to the end and search for hit with zero context. Stock labels are 1 and 3. Counting from position 1 gives 2 and 4 because count-lines includes a partial line. Reject that initialization.

For the independent run I reset state per numbering pass, used stock line-number-at-pos for the first marker and accumulated count-lines between subsequent markers. The collector merges adjacent regions and render restores source order. Later pieces start on line boundaries. Keep the widened width calculation intact. In-memory instrumentation returned 1 and 3 and passed all 21 ERT tests.

I reversed the order in 10wh.md, running incremental then stock, discarded one warmup pair and retained ten pairs. On 150,000 lines with 1,500 isolated hits, median paired speedup was 63.52x and minimum 55.17x. The fixture checked text including properties and all label positions and strings. Raw seconds are in disproof.json. This finding covers sparse rendering only. Fixed order can bias timings.

## Compatibility and scope

Keep all entries in api-surface.before.txt. In particular, all-insert accepts
a region and standard-output even without internal callers. The documented
all-edit autoload and non-string dispatch preserve compatibility with the
native all predicate. The native predicate branch was inactive on Emacs 30.1.
Keep the mode bindings, hooks, variables and public overlay helpers.

No timeout or cancellation victim sleeps were present. Repeated rejected
edits exercise guard persistence. No test deletion or speculative refactor
is justified. Only the two reports change, so no workflow lock update is needed.
