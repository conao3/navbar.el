# Stage 1 audit

All 21 ERT tests have falsifiable checks. The two side-window reuse tests share setup but check different cleanup stages. No redundant forwarding wrappers or fixed sleeps found. No deletion proposed without independent verification.

## 1. Duplicate or absent keys route initialization to the first entry

navbar.el:253-264,403-426 (bug)

Two plists with only :get share nil as the key. The first getter runs twice and the second never runs. Check both values after initialization.

## 2. Rollback calls cleanup on untouched items

navbar.el:403-443 (bug)

If the first initializer signals, the entire list already exists. A later item can run :deinitialize without ever running :initialize. Use a counter on the second cleanup.

## 3. Forced clock and Mew refreshes lose updates

navbar.el:264, navbar-item.el:69,131 (bug)

Generated update functions accept FORCE. Enabled time and Mew getters accept zero arguments, so a forced call warns and keeps stale text.

## 4. Teardown can remove a preexisting clock hook

navbar-item.el:76-88 (bug)

Prepopulate display-time-hook with navbar-item-time-update. The on function skips installation but the off function unconditionally removes it.

## 5. Detached markers signal during property lookup

navbar.el:122-128 (bug)

A fresh make-marker passes integer-or-marker-p but fails the numeric bounds check. The documented result for an invalid position is nil.

## 6. Unreferenced Make helpers

Makefunc.mk:1-85 (legacy)

The active Makefile includes no helper file. The standalone colortest target also calls ECHO_WHOTE instead of ECHO_WHITE. Check external consumers before removal.

## 7. Unused Cort runner

cort-test.el:1-261, Makefile:6 (legacy)

Lint and compilation still cover Cort. The suite defines only ERT tests and invokes no Cort runner.

## 8. Expected-error check accepts successful truthy results

cort-test.el:136-143 (bug)

A :cort-error case with GIVEN equal to 1 returns 1 without signaling. The dormant runner counts that as a pass.

## 9. Failure reporting reevaluates the tested form

cort-test.el:143,182 (duplication)

The comparator evaluates GIVEN and the failure printer evaluates it again. A stateful form can report a different value or repeat a side effect.

## 10. Redundant backtrace guard

cort-test.el:193-194 (redundancy)

The inner (when mesbacktrace mesbacktrace) returns exactly mesbacktrace. Backtrace formatting also runs when display is disabled.

## 11. Comments repeat library names

navbar-item.el:58,186 (comment)

The time and format-spec labels repeat the adjacent require or declaration without explaining the dependency.

## 12. Serialization repeatedly copies the accumulated string

navbar.el:322-333 (performance)

Every adjacent visible string copies the previous run including its text properties. See 10wh.md for the measured stress case.

## Reproduce the behavior checks

Run `emacs -Q --batch -L . -l probe.el` with this temporary file. Assertions describe the observed behavior on Emacs 30.1.

```elisp
(require 'navbar-item)
(load "cort-test")
(cl-assert (cort-test-test '(sample :cort-error error 1)))
(cl-assert (condition-case nil (navbar-property-at (make-marker) 'face (selected-window)) (error t)))
(let ((navbar-item-list '((:get (lambda () "a")) (:get (lambda () "b")))))
  (navbar-initialize)
  (cl-assert (equal (mapcar (lambda (e) (plist-get (cdr e) :value)) navbar-item-alist) '("a" nil)))
  (navbar-deinitialize))
(let* ((hits 0) (navbar-item-list (list (list :initialize (lambda () (error "stop"))) (list :deinitialize (lambda () (setq hits (1+ hits)))))))
  (ignore-errors (navbar-initialize))
  (cl-assert (= hits 1)))
(let ((display-time-hook '(navbar-item-time-update)))
  (navbar-item-time-off)
  (cl-assert (null display-time-hook)))
(dolist (f '(navbar-item-time-get navbar-item-mew-get))
  (cl-assert (equal (func-arity f) '(0 . 0))))
```
