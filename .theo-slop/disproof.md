# Stage 2 independent review

Audit commit `330bce8b30a6c97278d5fe19fdfb16a4b7362f9e`

8 survived, 2 disproved, 2 vetoed.

Static review of the pinned source, callers, API snapshot, README, ERT tests and build configuration via GitHub. Cloud provisioning failed. No fresh Emacs runs. Stage 1 recorded 21 passing tests in each of ten baseline runs. Timing checks here use the raw recorded pairs.

Preserve all public symbols and downstream call patterns. No timeout or cancellation victim sleeps were found or approved for shortening.

## 1. Per-entry initialization (survived)

navbar.el:253-264,403-426

README.org promises an initial value for dynamic items. Normalization accepts keyless plists. Lines 412-426 register both entries before updating by key, so assq at 258 selects the first nil key twice. Two getters returning A and B yield A and nil. ERT lines 86-96 use one unique key. Initialize each entry directly while preserving first-match public key lookup and private copies.

## 2. Rollback reaches untouched items (survived)

navbar.el:403-443

The full alist must be visible to initializers, but an error at line 425 jumps to 429 and 438-443 visits even the next item. Its cleanup can release a resource it never acquired. ERT lines 293-302 have no second item. Limit rollback to reached entries, including partial setup of the failing one. Preserve normal mode-off callbacks and hook cleanup.

## 3. Forced clock and Mew updates (survived)

navbar.el:264, navbar-item.el:69,131

Generated public updates at navbar.el:223-226 forward non-nil force. With display-time-mode or mew-init-p enabled, line 264 supplies one argument to a zero-argument getter. The handler warns and retains stale text. Routine hooks omit force and ERT lines 98-115 use a force-aware stub. Preserve zero-argument getter calls and force forwarding for ElScreen and custom items.

## 4. Clock hook ownership (survived)

navbar-item.el:76-88

With navbar-item-time-update already on display-time-hook, time-on skips installation but time-off removes it. Generic hook tracking at navbar.el:417-423 covers the mode hooks only. ERT lines 304-340 start with empty hooks. Track ownership independently of the saved clock position, which can be nil even after installation.

## 5. Detached marker lookup (survived)

navbar.el:122-128

With a live window, a fresh marker passes integer-or-marker-p but has no numeric position for <=. This violates the nil contract at line 124. ElScreen mouse and help callers usually pass positions, but the helper is public. Check a detached marker alongside valid markers, integers and dead windows.

## 6. Keep Makefunc.mk (vetoed)

Makefunc.mk:1-85

Makefile, the pre-commit hook, Travis and Actions use ordinary Make targets without including this file. External includes and make -f Makefunc.mk colortest remain possible. The ECHO_WHOTE typo really omits white and the second ECHO_WHITE definition overwrites the first. Neither proves the helper interface is disposable.

## 7. Keep Cort entry points (vetoed)

cort-test.el:1-261, Makefile:6

The 21 ERT cases require navbar-item and do not run Cort. Makefile still includes cort-test.el in lint and strict compilation. Although provide is commented out, direct load exposes cort-deftest, cort-test-run, interactive cort-test-prune and customization variables. The navbar API snapshot cannot rule out such callers.

## 8. False positive expected errors (survived)

cort-test.el:136-143

cort-deftest registers the four fields consumed by cort-test-test. For (sample :cort-error error 1), the protected expression returns 1 normally. The handler never runs and the branch at line 243 counts a pass. Require a matching signal, checking normal nil and non-nil returns and unexpected errors separately.

## 9. Failure reporting repeats side effects (survived)

cort-test.el:143,182

For an ordinary :equal case expecting 0 with GIVEN (setq counter (1+ counter)) and a global counter initially zero, line 143 compares 1. Line 245 invokes the printer without err, so line 182 increments again and reports 2. This path excludes unexpected errors and :cort-error. Retain the first result without changing public call signatures.

## 10. Backtrace cleanup has low impact (disproved)

cort-test.el:193-194

The inner when is an identity like the adjacent guards. Lines 167-169 do capture a trace even when hidden, but only in the Cort failure reporter. No diagnostic defect or measured speedup in make check justifies this isolated cleanup.

## 11. Dependency comments convey provenance (disproved)

navbar-item.el:58,186

Both labels identify Emacs-bundled libraries, information absent from require and declare-function. They distinguish built-ins from nearby optional dependencies. Removing them is cosmetic.

## 12. Long runs of styled strings only (survived)

navbar.el:322-333

navbar-display calls this path. For 400 adjacent 32-character strings and a one-character separator, the 399 outer concatenations produce 2,646,168 characters in total versus 13,199 for one join. The trial retains filtering and flushes at glue and end. Recomputing all ten paired ratios from 10wh.md gives a minimum of 388.32x and median of 669.31x, above 1.5x even in the slowest pair. Fixed order and synthetic size limit the claim to this workload. Preserve separator properties, consecutive glue and skipped values. ERT lines 63-84 and 280-291 do not establish short-bar performance.

## Separate CI lead

Reject the separate ci-wins.md proposal. One of five parallel checks regressed and the median paired saving was only 0.474493 seconds. No deterministic improvement. Leave the matrix, workflow and actions.lock unchanged.
