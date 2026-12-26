# Stage 2 independent review

Pinned commit `71a56c15d4dd112aea5c40508e0ed5f9b2a10779`

Of seven audit findings, 2 survived, 4 were disproved and 1 was vetoed.
The two supplemental leads are counted separately.

Emacs 30.1, uncompiled source and the five baseline dependency revisions. Cort passed 65/65 normally and 65/65 with both in-memory changes below (findings 1 and 2). Verified all 30 API snapshot entries including interactive command signatures. No timeout or cancellation victim sleeps were found. No workflow or actions.lock change is needed.

## Audit findings

### 1. Invalid sample tests can pass for the wrong reason (survived)

oj-tests.el:131-138, oj.el:901-902

Neither case visits a solution. If sample validation returns nil, oj-test continues to oj--source-file (oj.el:358-368), whose unrelated user-error satisfies both assertions. Suppressing just user-error from oj--sample-files left both tests green. Exercise the helper directly with an absent input and an existing input without its output, or check the specific failures with a saved solution. Keep the successful shell cases.

### 2. Retain the one-argument Quickrun wrapper (vetoed)

oj.el:400-402,865

An exact symbol search outside the audit found only the definition. The suite also passes with it unbound. However, commit 822fe5a retained the previous signature when moving internal calls to oj--test-commands-for-info. The latter requires a second argument. The wrapper is private and absent from the API snapshot, but deleting it would break any external one-argument callers. External use remains unknown and removal saves no work on the active path.

### 3. Repeated command setup (disproved)

oj.el:902-905,914-917,927-930

Each entry point looks up Quickrun info once. oj-test validates samples before saving, oj-submit skips test expansion, and oj-test-submit reuses info for both steps. The unsupported-command test at oj-tests.el:277-290 checks that execution stops. No redundant lookup within an invocation or divergent error behavior was found. Extracting a helper is optional restructuring.

### 4. Shell polling (disproved)

oj-tests.el:110-119,227-235

The first loop checks chosen or all-sample output and reports the shell executable. The second waits for a sentinel before inspecting test and submission markers. Both exit on a match or process death. Five seconds is a ceiling and accept-process-output can return before 50 ms. Sharing the loop offers no deterministic speedup. Preserve all waits.

### 5. Judge choices (disproved)

oj.el:260-302

Compared every widget tag with the corresponding registry name in Emacs. All 18 match. oj-judge-options also checks widget matching and sorted keys. The order of aoj2 and anrchy-golf differs. Derivation from a mutable defvar could change presentation or customization behavior without fixing a current mismatch.

### 6. AOJ Arena and shortcodes (disproved)

oj.el:283-306

The aoj-arena symbol is absent and a direct shortcode lookup for 1000 signals user-error. But the list at oj.el:305 and README.org:51 describes sample downloads. It does not promise a shortcode for each service. oj-prepare at lines 822-838 passes full web URLs to oj-prepare without registry lookup. The lookup failure establishes no download defect. Do not add an alias or remove a capability on that evidence.

### 7. Attached time limit bypasses override detection (survived)

oj.el:535-552,873-874

With oj-test-args set to ("-t5"), a configured 2 produces ("-t" "2") before the explicit flag. The v12.0.0 onlinejudge_command/subcommand/test.py:47 argparse declaration accepts attached floats. Replaying it parsed -t 2 -t5 as 5, so the explicit value still wins. The concrete failure is that a configured 0 raises user-error despite the explicit override, unlike -t 5 and --tle=5. Recognize valid attached short values and test both cases alongside oj-tests.el:490-506. Preserve rejection of an unoverridden invalid default.

## Supplemental leads

### 10wh. Long POJ queries only (survived)

Repeated the 10wh.md full oj--url-to-dirs comparison on uncompiled Emacs 30.1 with save-match-data around the candidate. The seven equivalence probes passed. After one warmup, ten pairs alternated order with GC before each arm. With id=1000 first and 1000 trailing &x=123 fields (200 calls per arm), median paired speedup was 11.45x, about 265 microseconds saved per call. With no trailing fields (2000 calls), it was 1.06x. Only the stress case clears 1.5x. No end-to-end claim. Preserve raw first-id semantics for both POJ and Aizu, including empty and repeated values.

### ci-wins. CI cancellation savings (disproved)

The nine versions are distinct. Only 31.1 lints and make shares the installation stamp. The 270 runner-seconds assume nine overlapping jobs with 30 seconds left each. No measured overlap, cache benefit or timeout distribution supports a change. The three workflow references match actions.lock.
