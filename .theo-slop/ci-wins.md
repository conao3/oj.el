# CI execution time

One opportunity in .github/workflows/test.yml. Group pull request runs by workflow and PR number with cancel-in-progress enabled. Give master and manual runs unique run IDs so they never cancel each other.

A superseded run with 30 seconds remaining on each of nine active jobs costs 270 runner-seconds, excluding queue time. Immediate cancellation saves up to 270 seconds in that scenario, less cancellation overhead. With no overlap the saving is zero. This is a conditional estimate. The local median of 0.591397907 seconds covers only one Cort invocation and cannot establish hosted setup or cancellation time.

The nine Emacs versions cover distinct environments. Only 31.1 runs lint. Its Makefile dependency stamp shares installation with the test build. No explicit Cask dependency cache or job timeout is configured. Measure cold installs and cache restore costs per Emacs version before caching. Use hosted runtime percentiles to choose a timeout for stalled jobs. Neither has quantified savings here.

No Nix, Cargo, forced single-job builds, explicit tool compilation or duplicate builds appear in the workflow. All three uses references match release tags in actions.lock. No workflow or lock edits.
