# CI execution time

## One measured opportunity

Omit cask/setup-cask from .github/workflows/test.yml. The locked v1.1.0
step consumes **20 runner-seconds** across the five jobs in
[run 51855955454](https://github.com/conao3/all.el/actions/runs/51855955454)
at the baseline SHA. The Actions jobs API reports 3, 4, 4, 5 and 4 seconds
for 26.1, 26.2, 26.3, 31.1 and snapshot respectively, using step completion
minus start at whole-second resolution. This estimates removable work
excluding queue time. Parallel jobs limit elapsed savings to roughly
3 to 5 seconds if other timings stay constant.

Make invokes Emacs directly with -Q and built-in ERT. Ten VM runs pass
without Cask. Python setup and cleanup together account for one additional
runner-second. Confirm setup-emacs requirements before changing Python.

## Workflow checks

The two test steps have mutually exclusive conditions. Each job compiles
once. No project Nix, Cargo, external test dependency cache, source-built
tool or single-job flag applies to the Make path. PR concurrency cancellation
and timeout-minutes are absent. They can bound superseded or stalled work,
with no measured savings on a single successful run. All four action refs
are release tags in actions.lock. Workflow and lock remain unchanged.
