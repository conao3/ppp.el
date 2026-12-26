# Stage 2 independent disproof

Reviewed `253141b11ebbc8a7d35abd062a24e91ab4659792`.

**4 survived, 3 disproved, 0 vetoed** across the seven audit findings. Disproved includes accurate observations that do not justify a change. The two performance leads are assessed separately.

GNU Emacs 30.1 with a byte-compiled scratch copy and both baseline dependency pins passed 21 Cort cases and 19 ERT tests. All 38 API inventory entries remain unchanged. No intentional timeout or cancellation sleeps were found. No source, test or workflow changes.

## F1 (survived) Escaped trailing space corrupts data

ppp.el:272-275,442-456 and ppp-tests.el:455-465

With x bound to (intern "x "), (eq x (read (ppp-sexp-to-string x))) returned nil. The backward scan deletes the escaped space and leaves a backslash quoting the final newline. With ppp-tail-newline nil the reader signaled end-of-file. (list x (list 1)) failed equality with both settings. An internal space round-tripped, as in the existing test. Preserve escaped whitespace at both boundaries, including backslash parity. Check the shared trimming callers in the package handler and ppp-pp-buffer.

## F2 (survived) Four unused private movement functions

ppp.el:161-189,201-209

A tracked-tree search outside the audit found only the definitions of ppp--backward-sexp, ppp--forward-list, ppp--backward-list and ppp--backward-up-list. No autoloads, callback references, constructed names or documented uses were found. All four are private and absent from the API inventory. Keep ppp--forward-sexp, ppp--down-list and ppp--up-list with their movement and scan-error checks. External use of private names cannot be excluded.

## F3 (disproved) Scanner consolidation is speculative

ppp.el:420-493

Both branches are live. The main scanner interleaves operator dispatch with movement, then trims and optionally indents the region. Public ppp-pp-buffer uses direct insert calls and finishes with indent-sexp. The shared whitespace bug warrants a focused fix under F1. No separate failure or measured benefit justifies restructuring both scanners.

## F4 (disproved) Grouping loop replacement is low signal

ppp.el:47-55,314-316,368-370 and ppp-tests.el:183-215,398-399

The loop matches the helper with argument 2, but both implementations are live. The default setq and setf entries require a zero-argument callback and examples print its name. Direct substitution breaks arity. Delegating inside the callback replaces one line without fixing a defect.

## F5 (survived) First debug overlay set is discarded unused

ppp.el:372-401,520-521,543-573

Tracing ppp--debug-ov-make during (ppp-sexp-to-string '(foo)) with ppp-debug enabled showed 0 to 5 overlays then 5 to 5. All five old overlays were detached on the second return. No formatting happens between resets. Only the redundant initialization on this path is dead work. Preserve initialization for list and plist printers, direct buffer and region callers, and cleanup when debugging is off. No speedup claimed.

## F6 (disproved) Comment-only changes lack impact

ppp.el:306,474

The RES note describes the zero-iteration result of dotimes correctly. The message is already commented out and cannot emit output. Neither affects execution or misstates behavior. Reject standalone comment churn.

## F7 (survived) Second buffer assertion misses absent overlays

ppp-tests.el:563-590

An in-memory cl-letf wrapper skipped ppp--debug-ov-make only for the buffer containing (foo). The skip was observed and ppp-buffer-owns-its-debug-overlays still passed. cl-every accepts nil. Assert the second count against the palette length before checking ownership. Keep the first buffer identity and cleanup checks. This is a test defect, not evidence that production creation fails.

## Additional leads

### 10wh.md (disproved)

The 180-car fixture is faster, but returning nil for an opening parenthesis is observable. With ppp-indent-spec set to (list (list (lambda () (cl-incf calls)) nil)), printing (foo x) ran the callback zero times originally and once under the proposed binding. nil is a valid symbol for memq at lines 231-238 and 501. A fresh uninterned placeholder measured 2.078x geometric mean (95% lower endpoint 2.018x, ten pairs after warmup, identical text and read-back), but that global substitution also covers the package reader at line 347. No general replacement is approved. Preserve real nil, reader syntax, custom dispatch and package keywords.

### ci-wins.md (disproved)

The workflow fetches distinct pinned dependencies sequentially. The three reported ratios are about 1.86x, 1.16x and 1.87x for fetches alone. The middle trial misses the threshold and none measures full job speedup. Network timings cannot guarantee a deterministic test reduction. No workflow change warranted. Both action tags match actions.lock.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
