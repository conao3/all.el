;;; all-tests.el --- Test definitions for all  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/all.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `all'.


;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'all)

(cl-defmacro all-test--with-results ((regexp contents &optional nlines) &body body)
  "Render REGEXP against CONTENTS with NLINES and evaluate BODY in the view."
  (declare (indent 1))
  (let ((previous (make-symbol "previous")))
    `(let ((,previous (get-buffer "*All*")))
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (insert ,contents)
              (let* ((source (current-buffer))
                     (result (all ,regexp ,nlines)))
                (ignore source result)
                (with-current-buffer result ,@body))))
        (unless ,previous
          (when (get-buffer "*All*")
            (kill-buffer (get-buffer "*All*"))))))))

(defun all-test--body ()
  "Return the results without the header or source line numbers."
  (buffer-substring-no-properties all--header-end (point-max)))

(defun all-test--source (source)
  "Return the full text of SOURCE without text properties."
  (with-current-buffer source
    (save-restriction
      (widen)
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun all-test--numbers ()
  "Return the labels of the result line-number overlays in order."
  (mapcar (lambda (ov) (substring-no-properties (overlay-get ov 'before-string)))
          (sort (delq nil
                      (mapcar (lambda (ov)
                                (when (overlay-get ov 'all-line-number) ov))
                              (overlays-in (point-min) (point-max))))
                (lambda (left right)
                  (< (overlay-start left) (overlay-start right))))))

(ert-deftest all-test-first-invocation-and-existing-bindings ()
  (should-not (get-buffer "*All*"))
  (all-test--with-results ("foo" "FOO\nno\nfoo\n")
    (should (derived-mode-p 'all-mode))
    (should (eq all-buffer source))
    (should (equal (all-test--body) "FOO\nfoo\n"))
    (should (equal (all-test--numbers) '("1 " "3 ")))
    (should (eq (get-text-property all--header-end 'face) 'match))
    (should (eq (key-binding (kbd "C-x h")) 'all-mark-whole-contents))
    (should (eq (key-binding (kbd "C-c C-k")) 'quit-window))
    (should (eq (key-binding (kbd "C-c C-c")) 'all-mode-goto))
    (should (eq (key-binding (kbd "C-c C-r")) 'all-refresh))
    (goto-char (point-max))
    (call-interactively (key-binding (kbd "C-x h")))
    (should (= (region-beginning) all--header-end))
    (should (= (region-end) (point-max)))))

(ert-deftest all-test-empty-results-and-buffer ()
  (all-test--with-results ("missing" "one\n")
    (should (equal (all-test--body) ""))
    (should-not all--pieces)
    (goto-char (point-max))
    (should-error (insert "not source") :type 'user-error)
    (with-current-buffer source (erase-buffer))
    (all-refresh)
    (should (equal (all-test--body) ""))
    (all "^")
    (should (equal (all-test--body) ""))))

(ert-deftest all-test-zero-width-matches-make-progress ()
  (all-test--with-results ("^" "one\n\nthree\n")
    (should (equal (all-test--body) "one\n\nthree\n"))
    (all "$")
    (should (equal (all-test--body) "one\n\nthree\n"))
    (all "")
    (should (equal (all-test--body) "one\n\nthree\n"))))

(ert-deftest all-test-zero-width-match-on-unterminated-last-line ()
  (all-test--with-results ("$" "one\nlast")
    (should (equal (all-test--body) "one\nlast\n"))))

(ert-deftest all-test-multiline-and-context-regions ()
  (all-test--with-results ("hit\nnext\n" "before\nhit\nnext\nafter\n")
    (should (equal (all-test--body) "hit\nnext\n"))
    (all "next" -1)
    (should (equal (all-test--body) "hit\nnext\n"))
    (all "hit\\|after" '(4))
    (should (equal (all-test--body) "before\nhit\nnext\nafter\n--------\n"))
    (should (= (length all--pieces) 1))))

(ert-deftest all-test-edits-and-undo-propagate-without-display-properties ()
  (all-test--with-results ("hit" "ignore\nhit!\nignore\n")
    (goto-char all--header-end)
    (undo-boundary)
    (insert (propertize "pre-" 'face 'bold))
    (undo-boundary)
    (should (equal (all-test--source source) "ignore\npre-hit!\nignore\n"))
    (with-current-buffer source
      (should-not (text-property-not-all (point-min) (point-max) 'face nil)))
    (let ((inhibit-message t))
      (undo-only 1))
    (should (equal (all-test--source source) "ignore\nhit!\nignore\n"))
    (should (equal (all-test--body) "hit!\n"))))

(ert-deftest all-test-edits-stay-inside-one-piece-after-errors ()
  (all-test--with-results ("hit" "hit one\nignore\nhit two\n")
    (dotimes (_ 2)
      (goto-char (point-min))
      (should-error (insert "header") :type 'user-error)
      (goto-char all--header-end)
      (should-error (delete-region (point) (point-max)) :type 'user-error))
    (goto-char (point-max))
    (should-error (insert "trailing") :type 'user-error)
    (goto-char all--header-end)
    (end-of-line)
    (insert "!")
    (should (equal (all-test--source source) "hit one!\nignore\nhit two\n"))))

(ert-deftest all-test-separators-are-protected ()
  (all-test--with-results ("hit" "hit\n1\n2\n3\nhit\n" 1)
    (should (equal (all-test--body) "hit\n1\n--------\n3\nhit\n--------\n"))
    (goto-char (overlay-end (car all--pieces)))
    (should-error (insert "separator") :type 'user-error)
    (should-error (delete-char 1) :type 'user-error)))

(ert-deftest all-test-edits-at-empty-and-unterminated-lines ()
  (all-test--with-results ("^" "\nlast")
    (goto-char all--header-end)
    (insert "first")
    (goto-char (1- (point-max)))
    (insert "!")
    (should (equal (all-test--source source) "first\nlast!"))
    (should (equal (all-test--body) "first\nlast!\n"))
    (beginning-of-line)
    (delete-region (point) (line-end-position))
    (should (equal (all-test--source source) "first\n"))
    (should (equal (all-test--body) "first\n\n"))))

(ert-deftest all-test-numbering-follows-inserted-and-removed-newlines ()
  (all-test--with-results ("hit" "hit one\nignore\nhit two\n")
    (goto-char all--header-end)
    (end-of-line)
    (let ((pos (point)))
      (insert "\nnew line")
      (should (equal (all-test--numbers) '("1 " "2 " "4 ")))
      (delete-region pos (point))
      (should (equal (all-test--numbers) '("1 " "3 "))))))

(ert-deftest all-test-numbering-from-mid-line-source-narrowing ()
  (all-test--with-results ("hit" "xxxhit\nskip\nhit\n" 0)
    (with-current-buffer source
      (narrow-to-region 4 (point-max)))
    (all-refresh)
    (should (equal (all-test--numbers) '("1 " "3 ")))
    (goto-char all--header-end)
    (insert "new\n")
    (should (equal (all-test--numbers) '("1 " "2 " "4 ")))))

(ert-deftest all-test-numbering-updates-when-results-are-narrowed ()
  (all-test--with-results ("hit" "hit one\nignore\nhit two\n")
    (let ((start (overlay-start (cadr all--pieces))))
      (save-restriction
        (narrow-to-region start (point-max))
        (goto-char (point-min))
        (insert "new\n")))
    (should (equal (all-test--numbers) '("1 " "3 " "4 ")))
    (should (equal (all-test--source source) "hit one\nignore\nnew\nhit two\n"))))

(ert-deftest all-test-read-only-source-and-text-stay-unchanged ()
  (all-test--with-results ("hit" "hit\n")
    (goto-char all--header-end)
    (with-current-buffer source (setq buffer-read-only t))
    (should-error (insert "!") :type 'user-error)
    (with-current-buffer source
      (setq buffer-read-only nil)
      (add-text-properties 2 3 '(read-only t)))
    (should-error (delete-region (point) (+ (point) 2)) :type 'user-error)
    (should (equal (all-test--body) "hit\n"))
    (should (equal (all-test--source source) "hit\n"))
    (insert "still editable ")
    (should (equal (all-test--source source) "still editable hit\n"))))

(ert-deftest all-test-result-properties-preserve-source-properties ()
  (all-test--with-results ("hit" "hit abc\n")
    (with-current-buffer source
      (put-text-property 1 4 'sample t))
    (let ((tick (buffer-chars-modified-tick source)))
      (put-text-property all--header-end (+ all--header-end 3) 'face 'bold)
      (should (equal tick (buffer-chars-modified-tick source)))
      (should (with-current-buffer source (get-text-property 1 'sample))))
    (goto-char all--header-end)
    (insert "X")
    (should (equal (all-test--source source) "Xhit abc\n"))))

(ert-deftest all-test-source-hook-invalidates-shifted-results ()
  (all-test--with-results ("hit" "hit abc\n")
    (with-current-buffer source
      (add-hook 'after-change-functions (lambda (&rest _) (insert "!")) nil t))
    (goto-char all--header-end)
    (insert "X")
    (should (equal (all-test--source source) "X!hit abc\n"))
    (should-error (delete-char 1) :type 'user-error)
    (should (equal (all-test--source source) "X!hit abc\n"))
    (all-refresh)
    (should (equal (all-test--body) "X!hit abc\n"))))

(ert-deftest all-test-source-hook-invalidates-same-size-rewrites ()
  (all-test--with-results ("hit" "hit abc\n")
    (with-current-buffer source
      (add-hook 'after-change-functions
                (lambda (&rest _)
                  (when (eq (char-after 5) ?\s)
                    (save-excursion
                      (goto-char 5)
                      (delete-char 1)
                      (insert "\n"))))
                nil t))
    (goto-char all--header-end)
    (insert "X")
    (search-forward " ")
    (should-error (all-mode-goto) :type 'user-error)
    (should-error (delete-char -1) :type 'user-error)
    (should (equal (all-test--source source) "Xhit\nabc\n"))
    (all-refresh)
    (should (equal (all-test--body) "Xhit\n"))))

(ert-deftest all-test-refresh-after-independent-source-edits ()
  (all-test--with-results ("hit" "hit one\nnothing\n")
    (goto-char all--header-end)
    (insert "old ")
    (with-current-buffer source
      (goto-char (point-max))
      (insert "hit two\n"))
    (should-error (all-mode-goto) :type 'user-error)
    (should-error (insert "stale ") :type 'user-error)
    (call-interactively (key-binding (kbd "C-c C-r")))
    (should (equal (all-test--body) "old hit one\nhit two\n"))
    (should-not buffer-undo-list)
    (goto-char all--header-end)
    (forward-line 1)
    (forward-char 4)
    (call-interactively (key-binding (kbd "C-c C-c")))
    (should (eq (current-buffer) source))
    (should (looking-at "two"))))

(ert-deftest all-test-killed-source-is-rejected ()
  (all-test--with-results ("hit" "hit\n")
    (kill-buffer source)
    (goto-char all--header-end)
    (should-error (all-refresh) :type 'user-error)
    (should-error (all-mode-goto) :type 'user-error)
    (should-error (insert "!") :type 'user-error)
    (should (equal (all-test--body) "hit\n"))))

(ert-deftest all-test-source-narrowing-case-folding-and-position ()
  (all-test--with-results ("hit" "hit outside\nHIT upper\nhit lower\nother\n")
    (with-current-buffer source
      (goto-char (point-min))
      (forward-line 1)
      (narrow-to-region (point) (point-max))
      (setq-local case-fold-search nil)
      (let ((point (point)))
        (string-match "preserved" "preserved")
        (with-current-buffer result (all-refresh))
        (should (= (point) point))
        (should (equal (match-string 0 "preserved") "preserved"))))
    (should (equal (all-test--body) "hit lower\n"))
    (should (equal (all-test--numbers) '("3 ")))
    (goto-char all--header-end)
    (insert "new ")
    (should (equal (all-test--source source)
                   "hit outside\nHIT upper\nnew hit lower\nother\n"))
    (should (with-current-buffer source (buffer-narrowed-p)))))

(ert-deftest all-test-invalid-regexp-keeps-existing-results ()
  (all-test--with-results ("hit" "hit\n")
    (should-error (all "[") :type 'invalid-regexp)
    (should (equal (all-test--body) "hit\n"))
    (goto-char all--header-end)
    (insert "safe ")
    (should (equal (all-test--source source) "safe hit\n"))))

(ert-deftest all-test-unrelated-all-buffer-is-not-overwritten ()
  (let ((other (get-buffer-create "*All*")))
    (unwind-protect
        (progn
          (with-current-buffer other (insert "keep me"))
          (with-temp-buffer
            (insert "hit\n")
            (should-error (all "hit") :type 'user-error))
          (with-current-buffer other
            (should-error (all "keep") :type 'user-error)
            (should (equal (buffer-string) "keep me"))))
      (kill-buffer other))))

(ert-deftest all-test-invalid-initial-regexp-does-not-create-results ()
  (with-temp-buffer
    (insert "hit\n")
    (should-error (all "[") :type 'invalid-regexp))
  (should-not (get-buffer "*All*")))

(ert-deftest all-test-compatibility-alias-and-native-predicate ()
  (should (commandp 'all-edit))
  (when all--builtin-function
    (should (all #'numberp '(1 2)))
    (should-not (all #'numberp '(1 "two")))))

(provide 'all-tests)

;;; all-tests.el ends here
