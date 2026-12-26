# Stage 1 audit

Full review of oj.el, oj-tests.el, Cask, Makefile, git-hooks/pre-commit at 3f219df80eacf6bfb19f0a422a76f56ff581247c. These seven findings require independent review before edits.

## 1. test coverage

oj-tests.el:131-138, oj.el:901-902

Both invalid sample cases accept any user-error. Without a visited solution, oj--source-file raises the same condition if sample checks are bypassed. Suppressing only errors from oj--sample-files leaves all 65 tests green. Exercise the helper directly or provide a valid source and assert the specific failure.

## 2. unused wrapper

oj.el:400-402,865

oj--test-commands combines lookup and expansion but has no repository caller. The active path passes precomputed info to oj--test-commands-for-info. Check external private callers before removal.

## 3. duplication

oj.el:902-905,914-917,927-930

Test, submit and test-submit repeat the saved-file lookup, Quickrun catch and string-to-user-error conversion. Share the conversion while preserving sample validation order and single lookup per command.

## 4. duplication

oj-tests.el:110-119,227-235

Two shell helpers repeat the five-second deadline, process liveness check, output wait and buffer search. A shared waiter must preserve distinct expected output and sentinel patterns.

## 5. duplication

oj.el:260-302

The customization choices and judge registry repeat 18 identifiers and display labels. oj-judge-options checks identifier parity but label drift is possible. Verify widget behavior before deriving choices from the registry.

## 6. documentation

oj.el:283-306

The sample download list includes aoj-arena but the registry lacks that key. Selecting it as a shortcode judge fails the membership check at line 498. Clarify upstream capabilities versus selectable judges.

## 7. option handling

oj.el:535-552,873-874

With oj-test-args set to ("-t5") and oj-test-time-limit set to 2, oj--test-time-limit-args returns ("-t" "2"). The detector misses attached short values and emits two limits. Check attached -t values alongside --tle=5 before generating a default.

## Coverage check

With the dependencies in baseline.json on the load path, the following in-memory mutation passes all 65 cases.

```sh
emacs -Q --batch -L . -l oj-tests.el --eval "(advice-add 'oj--sample-files :around (lambda (fn file) (ignore-errors (funcall fn file))))" -f cort-test-run
```

No unconditional assertions, redundant inline comments or fixed sleeps identified. accept-process-output at oj-tests.el lines 116 and 232 returns on process activity. Quickrun slash helpers support the declared 2.2 minimum. The pku and facebook-hacker-cup aliases have regression tests.
