# CI execution time

## One measured opportunity

In tests/leaf-browser-test.el:82, reduce the request loop's accept-process-output timeout from 0.05 to 0.005 seconds. Retain the five-second deadline, client liveness assertion and independent lifecycle waits. This change increases the maximum polling frequency for slow requests. Verify on the supported Emacs matrix before adoption.

Ten alternating A/B pairs in Codex Cloud used fresh Emacs 30.1 processes timed with Python perf_counter including startup. All 20 runs passed all 13 tests. A is the original suite in baseline.json. B uses the same command with tests/leaf-browser-test.el replaced by ../deps/fast.el, an external copy differing only at line 82.

B wall seconds in pair order

    0.751461 0.742531 0.630341 0.665931 0.529383 0.589906 0.613597 0.588756 0.688852 0.789000

Median A was 1.958889 s and median B was 0.648136 s. Median paired saving was 1.279924 s per suite. Six jobs at that rate would save 7.68 aggregate runner seconds. Hosted runner timing, queue time, dependency setup, build and lint are outside this estimate.

## Workflow review

.github/workflows/test.yml runs make check once per distinct Emacs version. The Makefile shares the install prerequisite. The two legacy jobs pin simple-httpd for compatibility. All three actions use release tags listed in actions.lock. No Cargo, Nix, forced single-job setting, duplicate build or explicit tool compilation appears. Keg uses a shallow clone and dependencies have no explicit cache. A cache needs per-version isolation and invalidation for unpinned packages.

PR concurrency cancellation and timeout-minutes are absent. Cancellation scoped to superseded PR runs and a job timeout could limit wasted work. No measured saving is assigned to either or to caching. Workflow and lockfile remain unchanged.
