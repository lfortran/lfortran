# Agent CI policy

Detailed CI requirements for [Repository Guidelines](../AGENTS.md).
Read this policy before changing CI workflows, coverage, caches, required
checks, or release validation.

- `Quick checks` is the normal PR gate and runs the same builds, tests and
  selections on PRs, main, release tags and manual runs. It runs the two
  core Linux LLVM 11/21 jobs — full Linux LLVM/reference/descriptor/leak
  coverage, GFortran/OpenMP/C/C++/direct-WASM/Lean/LSP checks, and
  Caffeine-backed coarray capability checks — without duplicating the Linux
  LLVM 11 Debug build. Exhaustive never runs on PRs and
  is not required before review or merge; it runs on `main`, release tags, and
  manual dispatch and owns macOS, Windows, additional LLVM versions, Metal,
  CUDA-on-CPU, Fortran backend, LLVM-WASM, no-LLVM, MLIR, and compiler-to-WASM
  builds.
  Caffeine's own LFortran unit tests and all coarray capability tests always run.
  Only Linux GFortran/OpenCoarrays reference validation is source-change-aware:
  use the same input comparison on every event, validate conservatively when
  inputs cannot be determined, and retain full reference validation in Exhaustive.
  Data, support and unknown-path changes request reference validation by default;
  only explicit compiler-source and simple standalone-test cases may skip it.
  Do not infer arbitrary runtime file dependencies from a Fortran keyword list.
- Quick's LLVM 11 Debug compiler owns the full normal/fast and Fortran 2023
  suites; LLVM 21 Debug owns full separate-compilation and leak-detection suites.
  Every full Quick suite runs with assertions and per-pass ASR verification.
  The LLVM 11 compiler is a Debug build compiled with `-O2` (assertions and
  verification stay on, no `NDEBUG`), which makes its four full passes ~1.6x
  faster. The Linux LLVM 11 and LLVM 21 platform compilers are compiled with
  `-O2` the same way (in `.github/actions/build-platform`, also for Exhaustive's
  copies, cache key suffix `-o2`); Exhaustive's macOS and Windows platform
  builds keep their defaults. Both full-suite compilers also use the platform
  C/C++ diagnostic/hardening flags (including `-Werror`) and
  `WITH_INTERNAL_ALLOC_CHECK=yes`.
  These modes are not just smoke selections.
  Exhaustive checks add missing configurations without replaying Quick:
  LLVM-WASM, no-LLVM, MLIR, `Build LFortran to WASM`, macOS (including full
  Metal), Windows, Linux CUDA-on-CPU, and the Fortran backend belong to
  Exhaustive.
  The LLVM 19 WASM compiler is also a Debug build compiled with `-O2`; its
  WASI and Emscripten suites run in two parallel jobs.
  Full Linux LLVM 11/21 Debug platform suites, macOS LLVM 11 normal/reference
  coverage, and Windows LLVM 11 checks belong to Exhaustive's `platform` job.
- Main runs Quick plus Exhaustive. Exhaustive is identical on main and on
  manual dispatch, including the third-party application catalog; only
  publishing and deployment are push-only.
- Third-party applications are **bug generators for integration tests**, not
  part of ordinary PR checks. They run on the latest `main` and in every
  requested Exhaustive run, including applications such as FIATS.
- A compiler failure found by an application must become a reduced, registered
  integration regression. Fix it promptly or revert the offending change,
  and verify the original application failure as well as the regression.
  Do not add whole applications to Quick or waive their failures.
- Run Exhaustive for a PR only when explicitly requested, by dispatching it on
  the PR branch in a fork (`gh workflow run Exhaustive-Checks-CI.yml --repo
  <fork-owner>/lfortran --ref <branch>`; see `doc/src/installation.md`). Never
  do it automatically based on files or compiler subsystems touched. Verify the
  tested SHA and result, and link the run from the PR.
- Quick and Exhaustive (full compiler matrix and application validation) on
  `main` are each coalesced: at most one run is in progress and one is
  pending. A running main run is never cancelled; a newer push replaces the
  pending run, so the latest `main` is always tested but intermediate commits
  may be skipped. To test a skipped commit, re-run its cancelled run
  (`gh run rerun <run-id>`); `workflow_dispatch` accepts only a branch or tag. Release-tag workflows keep compiler and packaging checks without
  repeating the application catalog.
- Release only a main commit whose own Quick and Exhaustive runs, including
  applications, are green (re-run them if they were skipped). Quick or extended
  PR checks alone do not qualify a release. With no commit named, that commit
  is the tip of `main`, and a newer tip replaces it. A commit the user named
  stays the candidate after `main` moves; if its runs fail, do not release it
  and do not substitute a later tip. The procedure is
  `.agents/skills/make-release/SKILL.md`.
- Every CI job sets `timeout-minutes` (about twice its slowest normal run) so a
  hang fails fast instead of holding a runner for 6 hours.
- Compiler caches are saved only on `main` and restored everywhere; keep
  `save: ${{ github.ref == 'refs/heads/main' }}` on every cache step. Save
  each cache from one job only: Quick saves the Linux platform caches and
  Exhaustive restores them without re-saving (`save-cache: 'false'` on
  Ubuntu), while Exhaustive saves the macOS and Windows platform caches.
- `integration_tests/run_tests.py --smoke` selects the maintained feature set in
  `integration_tests/smoke_tests.cmake` before compilation. This is for secondary
  CI configurations, not a replacement for full local regression testing.
- The `main` ruleset requires both Quick jobs directly (listed in
  `doc/src/installation.md`); there is no aggregate status job. Keep their
  job names stable, and update the ruleset in the same rollout when a
  required Quick job is renamed or added. Do not gate required jobs on
  repository variables: `vars` is not passed to PRs from forks.

See [CI coverage and policy](../doc/src/installation.md#ci-coverage) for commands
and the distinction between capability tests and application validation.

