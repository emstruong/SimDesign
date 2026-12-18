# Load-balancing PR stack: working plan

Living plan for the parallel load-balancing work (see `.claude/issues/101.md`).
Keep this file updated as work progresses so it can be resumed after a break.

_Last updated: 2026-12-18_

## Goal

Get the load-balancing work (and the bug fixes found along the way) into a set
of pull requests against upstream `philchalmers/SimDesign` that:

1. are compatible with upstream `main` (now **2.28, released to CRAN 2026-10-06**);
2. are in line with the #101 discussion with the owner;
3. merge in the documented order **with zero conflicts**, with the final merged
   tree passing the full test suite.

## Branch stack

The branches are **stacked**: each one is built on the one above it, so the
PRs must be merged in this order. (Stacking is needed because every branch adds
entries to the same new `## Changes in SimDesign 2.29` NEWS section, which
conflicts if the branches are independent.)

| # | Branch | Content |
|---|--------|---------|
| 1 | `claude/remove-leftover-browser` | Removes leftover `browser()` in `Analysis()` (still present on upstream main). Opens the 2.29 NEWS section; dev version `2.28.1`. |
| 2 | `claude/fix-array-progress-default` | **New.** `runArraySimulation()` signature still says `progress = TRUE` although the 2.28 NEWS/docs (and #101) say `FALSE`; the mismatch shipped in CRAN 2.28. Fixes signature + Rd, adds test. |
| 3 | `claude/fix-parallel-export-lookup` | Fixes "object not found" when exporting non-global user functions through `runArraySimulation()`/`SimSolve()` in parallel. |
| 4 | `claude/fix-max-time-partial-results` | `max_time` crash fixes (NULL results, all-timed-out condition) + wall-clock deadlines on workers + no unbounded retry after an interrupt (SLURM safety). |
| 5 | `claude/simulation-load-balancing-06jgq4` | The load-balancing feature + hardening from the adversarial review. Contains `.claude/` notes. |

## Status

### Done
- [x] Merged upstream `main` (2.28) into the bottom of the stack; rebuilt the
      stack 1 → 5 with merge commits (no history rewritten).
- [x] Resolved conflicts: test-03 appended blocks (kept both); upstream's
      `missing(verbose)` handling (#105) next to the wall-clock `max_time.start`;
      DESCRIPTION version; NEWS restructured so all entries sit in 2.29.
- [x] LB docs now say "versions prior to 2.29" (was 2.27, which is released).
- [x] Reinstalled deps after container recycle: **mirai 2.7.3, pbapply 1.7.5**.
      Full suite passes on every branch (LB branch: 197 pass, 0 fail, 0 warn).
      Re-verified on mirai 2.7.3: crash watchdog, PSOCK crash teardown,
      export-clobber safety, re-entrant `runSimulation()`.
- [x] #101 experiments (see Findings).
- [x] Committed the bit-identity test (now `test-09-load-balancing.R`):
      runArraySimulation ≡ runSimulation with `genSeeds(iseed, arrayID)`,
      serial and parallel. Full suite on branch 5: 199 pass, 0 fail, 0 warn.

- [x] 2026-12-18: merged the fork's `main` (upstream 2.29 dev, 22 commits past
      `9649040`) into branch 5 for PR #2. Upstream fixed `max_time` itself
      (`SimDesign_row_timed_out` marker; `runSimulation()` returns completed
      rows, or errors if none), so our `FATAL_TERMINATION` placeholder for
      all-timed-out rows was dropped and test-08 updated to the upstream
      semantics. Upstream also removed the dead `save_results` block holding
      the `browser()` call, so branch 1's NEWS entry was dropped. Kept: the
      wall-clock deadlines, no-retry-after-interrupt, export lookup fix,
      `progress = FALSE` default, load balancing. Version now `2.29`.
      `test-07-load-balancing.R` renamed to `test-09-` (upstream added
      `test-07-descript.R`). Branches 1-4 were not rebuilt (not on this fork).

- [x] 2026-12-18: per review, replaced the hand-written dispatch helpers in
      `R/util.R` with built-ins: `mirai::mirai_map()` + `collect_mirai(.stop,
      .progress)` on dispatcher daemons, and `parallel::clusterMap(.scheduling
      = 'dynamic')` for PSOCK; exports/package loading via `mirai::everywhere()`.
      Per-replication seeds are a new `rng_seed` argument of `mainsim()`. Only
      `gen_replication_RNGseeds()` remains. Results are bit-identical to before.
      Trade-offs: PSOCK + progress = TRUE uses pbapply's batched bar (same seeds);
      invariant arguments are sent with each replication again (as upstream's
      `pblapply()` path did). The all-daemons-died watchdog was then re-added
      inline in `Analysis()` (polling loop, ~25 lines) with a crash test.

### In progress
- (nothing)

### To do
- [ ] Before opening the upstream PR for branch 5: decide whether to drop the
      `.claude/` directory (issue notes + this plan) from the PR.
- [ ] Decide on the open question below (serial per-replication streams).

### Verified merge order (2026-10-24)
- Replayed 1 → 5 onto upstream `main` (`9649040`) from a fresh clone: all five
  merge as **fast-forwards**. Merged tree `d2539a2` equals branch 5's tree, which
  passes the full suite (199 pass, 0 fail, 0 warn).
- Merge-order page updated: https://claude.ai/artifact/6daSqVScx24zM8Znu1Px4K

## Findings for the #101 discussion

- **`pboptions(use_lb = TRUE)` is reproducible, as the owner said** — but only
  because pbapply splits the work into chunks of exactly `ncores` items, so each
  worker still runs one replication per chunk. That is the same structure that
  causes the "waves", so `use_lb` cannot balance across them.
- **`use_lb` has no effect when `progress = FALSE`**: the legacy path then calls
  `parallel::parLapply()` directly. Since `runArraySimulation()` now defaults to
  `progress = FALSE`, the suggested workaround does nothing for array jobs.
- Benchmark (4 cores, 80 reps, 14 irregular 1 s stragglers, startup subtracted):
  upstream 6.8–7.2 s of compute in every configuration (`use_lb` included);
  LB branch 4.8–5.2 s; ideal 4.3 s.
- Bit-identity under the LB branch: runArraySimulation ≡ runSimulation (serial
  and parallel); parallel identical across core counts and mirai/PSOCK.
  **Serial ≠ parallel** (one continuous stream vs one stream per replication).

## Open decisions (for the user / owner)

- Make the serial path use per-replication streams too? This would make results
  bit-identical across all four [runSimulation, runArraySimulation] ×
  [serial, parallel] combinations, but changes serial results for every seeded
  user. Not done; needs a decision.

## Resuming after a break

```sh
# 1. dependencies (the container may have been recycled)
Rscript -e 'options(repos=c(P3M="https://packagemanager.posit.co/cran/__linux__/noble/latest"), Ncpus=8); install.packages(c("parallelly","dplyr","sessioninfo","beepr","pbapply","future","future.apply","progressr","R.utils","clipr","e1071","qs2","mirai","extraDistr","testthat"))'
# 2. install the checked-out branch and run the suite
R CMD INSTALL --no-docs --no-byte-compile .
Rscript -e "library('testthat',quietly=TRUE);library('SimDesign',quietly=TRUE);options(warn=2);test_dir('tests/tests')"
# 3. merge-order check: clone, checkout origin/main, merge branches 1..5 in order
```
