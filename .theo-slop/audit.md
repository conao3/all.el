# Stage 1 audit

All 21 ERT cases have observable assertions. Ten runs pass on Emacs 30.1.
The native predicate branch at tests/all-tests.el:303 requires an Emacs
with a built-in all predicate and stays inactive here. The alias assertion
still runs. The repeated illegal edits test guard survival after rejection.

## S1. Same-size source changes can leave stale results editable

At all.el:158 the expected net size alone permits the new source tick.
With the tests loaded, evaluate this form on Emacs 30.1.

```elisp
(all-test--with-results ("hit" "hit abc\n")
  (with-current-buffer source
    (add-hook 'after-change-functions
              (lambda (&rest _)
                (save-excursion (goto-char 5) (delete-char 1) (insert "\n")))
              nil t))
  (goto-char all--header-end)
  (insert "X")
  (list (all-test--body) (all-test--source source)
        (all-test--numbers) (eq source (all--check-source))))
```

The result is `("Xhit abc\n" "Xhit\nabc\n" ("1 ") t)`. Deleting the
displayed space would join source lines. The shifted-results test covers
growth only. A regression test should require refresh before further edits
when the displayed piece diverges from the source.

## S2. Unused Buttercup development dependency

Cask:8-9 declares Buttercup. The suite requires cl-lib, ert and all.
Both the Makefile and git-hooks/pre-commit use the same ERT path.
Check external Cask consumers before retiring the manifest.

## Other checks

No fixed sleeps, redundant wrappers, duplicated logic or explanatory
comments that merely repeat code warrant removal. The public all-insert
helper has no internal callers but accepts a region and standard-output.
The all-edit alias supports autoloading when Emacs owns all. Preserve both
pending compatibility review. No source or test deletions are proposed.
