# Stage 1 audit

Base `acaffc3e9c79c8d8b37b584c033ce7a5ca7cc9c2`

Stage 1 review of all 786 lines of ppp.el and 710 lines of ppp-tests.el, Makefile, Cask, git-hooks/pre-commit and the test workflow.

No wholly vacuous tests or fixed sleeps found. The 21 Cort cases compare output against literals. All 19 ERT tests have falsifiable checks. See [baseline.json](baseline.json) for ten runs and [the API inventory](api-surface.before.txt) for compatibility checks.

The seven findings below await independent verification. No deletions are proposed for public entry points.

## F1 Escaped spaces change symbol names

`ppp.el:272-275,442-446,454-456` (bug)

With default settings, (let ((x (intern "x "))) (eq x (read (ppp-sexp-to-string x)))) returns nil on Emacs 30.1. The final space is stripped after its backslash and the appended newline becomes part of the name. The same loss occurs before a nested list in (list x (list 1)). Check escaped whitespace at both boundaries.

## F2 Four private movement helpers have no repository callers

`ppp.el:161-189,201-209` (dead wrappers)

Search the base tree for ppp--backward-sexp, ppp--forward-list, ppp--backward-list and ppp--backward-up-list. Each occurs only at its definition. Retain the scan-error and movement checks of the three live helpers.

## F3 Two scanners repeat list entry and exit edits

`ppp.el:438-453,475-491` (duplication)

Both paths skip quote prefixes, trim whitespace, insert newlines and move overlays. Preserve the separate operator dispatch and final indentation behavior of ppp-buffer and ppp-pp-buffer.

## F4 The setq handler repeats the grouping loop

`ppp.el:314-316,368-370` (duplication)

Its body is equivalent to (ppp--add-newline-per-sexp 2). The handler itself has a zero-argument callback contract.

## F5 The string printer initializes debug overlays twice

`ppp.el:385-388,397-401,520-521` (redundant work)

The working buffer creates overlays before calling ppp-buffer, which deletes and recreates them when debugging is enabled. Other working-buffer callers do not all call ppp-buffer.

## F6 Redundant and inactive scan comments

`ppp.el:306,474` (comment)

The RES comment restates (= 0 nsexp). The commented message in ppp-pp-buffer is inactive tracing code.

## F7 The second buffer can have zero overlays

`ppp-tests.el:577-583` (test gap)

cl-every succeeds on nil. Suppressing creation only in the second buffer leaves this assertion true. Check the length there as well. The first buffer has an independent count assertion.
