;;; all.el --- Edit all lines matching a given regexp  -*- lexical-binding: t; -*-

;; Copyright (C) 1985-1987,1992,1994,2011-2012 Free Software Foundation, Inc.
;; Copyright (C) 2020  Naoya Yamashita

;; Author: Per Abrahamsen <abraham@dina.kvl.dk>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: matching
;; Version: 1.0
;; URL: https://github.com/conao3/all.el
;; Package-Requires: ((emacs "24.4"))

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

;; Like Occur, but edits to the displayed lines are propagated to their
;; source buffer.  Use C-c C-c to visit the source and C-c C-r to refresh
;; the results.

;;; Code:

(require 'replace)

(defvar all--builtin-function
  (when (and (fboundp 'all) (not (commandp 'all)))
    (symbol-function 'all))
  "The original predicate named `all', when provided by Emacs.")

(defgroup all nil
  "Edit all lines matching a given regexp."
  :group 'matching)

(defvar all-initialization-p nil)
(defvar-local all-buffer nil)
(defvar-local all--regexp nil)
(defvar-local all--context nil)
(defvar-local all--source-tick nil)
(defvar-local all--header-end nil)
(defvar-local all--pieces nil)
(defvar-local all--pending-position nil)
(defvar-local all--pending-tick nil)
(defvar-local all--changed-newlines nil)

(defvar all-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-x h")   'all-mark-whole-contents)
    (define-key map (kbd "C-c C-k") 'quit-window)
    (define-key map (kbd "C-c C-c") 'all-mode-goto)
    (define-key map (kbd "C-c C-r") 'all-refresh)
    map))

(defun all-mark-whole-contents ()
  "Mark the displayed contents of the All buffer, excluding the header."
  (interactive)
  (goto-char (or all--header-end (point-min)))
  (push-mark (point-max) nil t))

(defun all-mode-find-overlay (pos)
  "Find the source piece overlay containing POS."
  (let ((overlays (overlays-at pos)))
    (while (and overlays (null (overlay-get (car overlays) 'all-marker)))
      (setq overlays (cdr overlays)))
    (car overlays)))

(defun all-mode-find (pos)
  "Find the source buffer position corresponding to POS, or return nil."
  (let* ((overlay (all-mode-find-overlay pos))
         (marker (and overlay (overlay-get overlay 'all-marker))))
    (when (and marker (marker-buffer marker))
      (+ (marker-position marker)
         (- pos (overlay-start overlay))))))

(defun all--source-buffer ()
  "Return the live source buffer for the current results."
  (unless (buffer-live-p all-buffer)
    (user-error "The All source buffer no longer exists"))
  all-buffer)

(defun all--check-source ()
  "Return the live source buffer, rejecting stale result positions."
  (let ((source (all--source-buffer)))
    (unless (eql all--source-tick (buffer-chars-modified-tick source))
      (user-error "The source changed; refresh the All buffer with C-c C-r"))
    source))

(defun all-mode-goto ()
  "Move point to the corresponding position in the source buffer."
  (interactive)
  (let ((source (all--check-source))
        (pos (all-mode-find (point))))
    (unless pos
      (user-error "This text is not from the source buffer"))
    (with-current-buffer source
      (unless (<= (point-min) pos (point-max))
        (user-error "This position is outside the source's narrowing")))
    (pop-to-buffer source)
    (goto-char pos)))

(defun all-before-change-function (from to)
  "Check that the edit from FROM to TO belongs to a single source piece."
  (let ((source (all--check-source))
        (piece (all-mode-find-overlay from)))
    ;; Every piece includes a final display newline.  It provides a
    ;; stable boundary even for empty lines and unterminated source lines.
    (unless (and piece (< to (overlay-end piece)))
      (user-error "Changes must stay within one piece of source text"))
    (setq all--pending-tick (buffer-chars-modified-tick)
          all--pending-position (all-mode-find from)
          all--changed-newlines
          (save-excursion
            (goto-char from)
            (search-forward "\n" to t)))
    (let* ((start all--pending-position)
           (end (+ start (- to from))))
      (with-current-buffer source
        (save-restriction
          (widen)
          (when (or buffer-read-only
                    (get-pos-property start 'read-only))
            (user-error "The source text is read-only"))
          (while (< start end)
            (when (get-char-property start 'read-only)
              (user-error "The source text is read-only"))
            (setq start (next-char-property-change start end))))))))

(defun all--piece-matches-p (piece results)
  "Compare PIECE in RESULTS with the current widened source buffer."
  (let* ((case-fold-search nil)
         (start (overlay-start piece))
         (end (- (overlay-end piece)
                 (if (overlay-get piece 'all-synthetic-newline) 1 0)))
         (pos (marker-position (overlay-get piece 'all-marker)))
         (limit (+ pos (- end start))))
    (and (<= limit (point-max))
         (zerop (compare-buffer-substrings results start end nil pos limit)))))

(defun all--pieces-match-source-p ()
  "Return non-nil if every displayed piece still matches its source text."
  (let ((results (current-buffer))
        (pieces all--pieces))
    (save-restriction
      (widen)
      (with-current-buffer all-buffer
        (save-restriction
          (widen)
          (while (and pieces (all--piece-matches-p (car pieces) results))
            (setq pieces (cdr pieces)))
          (null pieces))))))

(defun all-after-change-function (from to length)
  "Propagate the edit from FROM to TO, replacing LENGTH old characters."
  (let ((source all-buffer)
        (pos all--pending-position)
        (size (buffer-size all-buffer))
        (text (buffer-substring-no-properties from to)))
    (setq all--pending-position nil
          all--source-tick nil)
    ;; Do not copy match faces into the source or bypass its change hooks.
    (with-current-buffer source
      (let ((inhibit-modification-hooks nil))
        (save-restriction
          (widen)
          (save-excursion
            (atomic-change-group
              (goto-char pos)
              (delete-region pos (+ pos length))
              (insert text))))))
    ;; Hooks can rewrite even a different piece without changing the size.
    (when (and (= (buffer-size source) (+ size (- to from) (- length)))
               (all--pieces-match-source-p))
      (setq all--source-tick (buffer-chars-modified-tick source))
      (when (or all--changed-newlines (string-match-p "\n" text))
        (all--update-line-numbers)))))

(defun all--guard-change (_overlay after from to &optional length)
  "Validate or propagate a change reported by the results overlay.
AFTER, FROM, TO and LENGTH follow the overlay change hook convention."
  ;; A failing before-change-functions callback is dropped by Emacs.
  ;; An overlay hook survives rejection of an illegal edit.
  (unless all-initialization-p
    (if after
        ;; Overlay hooks also report changes to display properties.
        (unless (eql all--pending-tick (buffer-chars-modified-tick))
          (all-after-change-function from to length))
      (all-before-change-function from to))))

(defun all-make-lineno-overlay (lineno &optional width)
  "Display LINENO in an overlay at point, padded to WIDTH."
  (let ((ov (make-overlay (point) (point)))
        (face (if (facep 'line-number) 'line-number 'default)))
    (overlay-put ov 'all-line-number t)
    (overlay-put ov 'before-string
                 (propertize (format (format "%%%dd " (or width 1)) lineno)
                             'face face))
    ov))

(defun all-make-lineno-overlays-from-here (to lineno &optional width)
  "Display line numbers beginning with LINENO up to TO, padded to WIDTH."
  (all-make-lineno-overlay lineno width)
  (while (search-forward "\n" (1- to) t)
    (setq lineno (1+ lineno))
    (all-make-lineno-overlay lineno width)))

(defun all--update-line-numbers ()
  "Recreate the source line numbers in the results buffer."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'all-line-number t)
    (let (previous lineno
                   (width (with-current-buffer all-buffer
                            (save-restriction
                              (widen)
                              (length (number-to-string
                                       (line-number-at-pos (point-max))))))))
      (save-excursion
        (dolist (piece all--pieces)
          (let ((marker (overlay-get piece 'all-marker)))
            (goto-char (overlay-start piece))
            ;; Only the first piece can start mid-line under narrowing.
            (with-current-buffer all-buffer
              (save-restriction
                (widen)
                (setq lineno (if previous
                                 (+ lineno (count-lines previous marker))
                               (line-number-at-pos marker))
                      previous marker)))
            (all-make-lineno-overlays-from-here
             (overlay-end piece) lineno width)))))))

(defun all--collect (regexp nlines)
  "Return source regions and highlights for REGEXP with NLINES context."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (let (pieces matches (searching t))
        (while (and searching (re-search-forward regexp nil t))
          (let ((beg (match-beginning 0))
                (end (match-end 0)))
            (when (< beg end)
              (push (cons beg end) matches))
            ;; There is no source text on the virtual line at EOF.
            (when (or (< beg (point-max))
                      (and (> beg (point-min))
                           (not (eq (char-before beg) ?\n))))
              (let ((start (save-excursion
                             (goto-char beg)
                             (forward-line (- (abs nlines)))
                             (point)))
                    (stop (save-excursion
                            (goto-char (if (< beg end) (1- end) end))
                            (forward-line (1+ (max 0 nlines)))
                            (point))))
                (if (and pieces (<= start (cdar pieces)))
                    (setcdr (car pieces) (max stop (cdar pieces)))
                  (push (cons start stop) pieces))))
            (when (= beg end)
              (if (eobp)
                  (setq searching nil)
                (forward-char 1)))))
        (cons (nreverse pieces) (nreverse matches))))))

(defun all--insert-piece (source start end nlines matches)
  "Insert a piece from SOURCE, START to END, and apply MATCHES.
Insert a separator when NLINES is positive."
  (let* ((from (point))
         (marker (with-current-buffer source (copy-marker start)))
         (text (with-current-buffer source
                 (buffer-substring-no-properties start end)))
         (synthetic (with-current-buffer source
                      (not (eq (char-before end) ?\n)))))
    (insert text)
    (when synthetic
      (insert "\n"))
    (let ((piece (make-overlay from (point))))
      (overlay-put piece 'all-marker marker)
      (overlay-put piece 'all-synthetic-newline synthetic)
      (push piece all--pieces))
    (while (and matches (< (caar matches) end))
      (let ((match (pop matches)))
        (put-text-property (+ from (- (car match) start))
                           (+ from (- (cdr match) start))
                           'face 'match)))
    (when (> nlines 0)
      (insert "--------\n"))
    matches))

(defun all-insert (start end regexp nlines)
  "Insert source region START to END, highlighting REGEXP.
Insert a separator when NLINES is positive."
  (let ((source (current-buffer))
        (matches (save-restriction
                   (narrow-to-region start end)
                   (cdr (all--collect regexp 0)))))
    (with-current-buffer standard-output
      (all--insert-piece source start end nlines matches))))

(define-derived-mode all-mode fundamental-mode "All"
  "Major mode for editing matching pieces from a source buffer.

Press \\[all-mode-goto] to visit the source or \\[all-refresh] to refresh.")

(defun all--render (source regexp nlines result)
  "Render matches for REGEXP and NLINES from SOURCE in RESULT.
Return the results buffer, creating it if RESULT is nil."
  ;; Search first so an invalid regexp does not destroy existing results.
  (let ((data (with-current-buffer source (all--collect regexp nlines)))
        (all-initialization-p t))
    (setq result (or result (get-buffer-create "*All*")))
    (with-current-buffer result
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t))
        (widen)
        (erase-buffer)
        (remove-overlays)
        (all-mode)
        (buffer-disable-undo)
        (setq all-buffer source
              all--regexp regexp
              all--context nlines
              all--source-tick (buffer-chars-modified-tick source))
        (insert (format "Lines matching %s in buffer %s.\n--------\n"
                        (prin1-to-string regexp) (buffer-name source)))
        (setq all--header-end (point))
        (let ((matches (cdr data)))
          (dolist (piece (car data))
            (setq matches (all--insert-piece source (car piece) (cdr piece)
                                              nlines matches))))
        (setq all--pieces (nreverse all--pieces))
        (all--update-line-numbers)
        (let ((guard (make-overlay (point-min) (point-max) nil nil t)))
          (dolist (property '(modification-hooks
                              insert-in-front-hooks
                              insert-behind-hooks))
            (overlay-put guard property '(all--guard-change))))
        (set-buffer-modified-p nil)
        (buffer-enable-undo)
        (goto-char (point-min))))
    result))

(defun all-refresh ()
  "Rebuild these results from the live source with the same search.
Use the source buffer's current narrowing and discard the old result undo
history; edits already made in the source are kept."
  (interactive)
  (unless (and (derived-mode-p 'all-mode) all--regexp)
    (user-error "This is not an All results buffer"))
  (all--render (all--source-buffer) all--regexp all--context (current-buffer)))

;;;###autoload
(defun all (regexp &optional nlines)
  "Show all lines in the current buffer containing a match for REGEXP.

Multiline matches show all the lines they span.  A positive NLINES
shows context before and after the match, while a negative value shows
context before it only.  NLINES defaults to
`list-matching-lines-default-context-lines'; interactively it is the
prefix argument.

Edits within one piece of text in the *All* buffer are propagated to
the source.  If the source changed independently, use \\[all-refresh]
to rebuild the results before editing or jumping back to the source."
  (interactive
   (list (let ((default (car regexp-history)))
           (read-string (concat "Edit lines matching regexp"
                                (when default
                                  (format " (default `%s')" default))
                                ": ")
                        nil 'regexp-history default))
         current-prefix-arg))
  (if (and all--builtin-function (not (stringp regexp)))
      (funcall all--builtin-function regexp nlines)
    (let* ((nlines (if nlines
                       (prefix-numeric-value nlines)
                     list-matching-lines-default-context-lines))
           (source (if (derived-mode-p 'all-mode)
                       (all--source-buffer)
                     (current-buffer)))
           (result (get-buffer "*All*")))
      (when (and result (or (eq result source)
                           (not (with-current-buffer result
                                  (derived-mode-p 'all-mode)))))
        (user-error "The *All* buffer is already in use"))
      (setq result (all--render source regexp nlines result))
      (display-buffer result)
      result)))

;; Newer Emacs releases already use 'all' for a predicate.  Its compiler
;; macro must not rewrite calls to the editor command, and its existing
;; function prevents a plain autoload for 'all' from taking effect.
(when all--builtin-function
  (put 'all 'compiler-macro nil))

;;;###autoload (autoload 'all-edit "all" "Edit lines matching a regexp." t)
(defalias 'all-edit #'all)

(provide 'all)

;;; all.el ends here
