;;; diff-origin.el --- Show the source of a diff in its header line -*- lexical-binding: t; -*-

;;; Commentary:

;; VC and ordinary file comparisons both recreate their buffers on revert.
;; Record the inputs at those entry points, where the files and revisions
;; are still available even if the diff is empty.

;;; Code:

(defvar diff-vc-backend)
(defvar diff-vc-revisions)

(defvar-local diff-origin--header nil
  "Literal text describing the comparison in this buffer.")
;; Allow the scope's help-echo property in the header line.
(put 'diff-origin--header 'risky-local-variable t)

(defun diff-origin--set-header (text)
  "Display TEXT alongside the current buffer's existing header."
  (unless diff-origin--header
    (let ((previous header-line-format))
      ;; Keep elements of an existing sequence accessible to its owners.
      ;; A single construct such as (:eval FORM) must stay together.
      (setq-local header-line-format
                  (cons '("" diff-origin--header "  ")
                        (cond ((null previous) nil)
                              ((and (consp previous)
                                    (or (listp (car previous))
                                        (stringp (car previous))))
                               previous)
                              (t (list previous)))))))
  (setq diff-origin--header text)
  (force-mode-line-update))

(defun diff-origin--revisions (backend old new)
  "Describe the comparison of OLD and NEW requested from BACKEND."
  (if (eq backend 'JJ)
      ;; In this configuration `my/vc-jj-diff-fix-merge-commits' turns
      ;; a request with both revisions omitted into a diff of change @.
      (let ((from (or old (if new "root()" "@")))
            (to (or new "@")))
        (if (equal from to)
            (concat "change " to)
          (concat from " → " to)))
    (concat (or old "backend default") " → " (or new "working tree"))))

(defun diff-origin--scope (backend files)
  "Describe the scope of FILES for BACKEND, with full paths in a tooltip."
  (let* ((paths (mapcar #'expand-file-name files))
         (root (ignore-errors
                 (vc-call-backend backend 'root (or (car paths) default-directory))))
         (first (or (car paths) root default-directory))
         (path (if (file-directory-p first) (file-name-as-directory first) first))
         (parent (and root (file-name-parent-directory root)))
         (label (if parent (file-relative-name path parent) (abbreviate-file-name path))))
    (propertize (concat label (cond ((null paths) " (no path filter)")
                                    ((cdr paths) (format " (+%d more)" (1- (length paths))))))
                'help-echo (if paths (string-join paths "\n") default-directory))))

(defun diff-origin--vc-header (_async fileset &rest _)
  "Show the origin of the VC diff of FILESET in its output buffer."
  ;; `vc-diff-internal' leaves the output buffer current, including for
  ;; empty and asynchronous diffs.  Its return value is a boolean.
  (diff-origin--set-header
   (concat (symbol-name diff-vc-backend) "  "
           (apply #'diff-origin--revisions diff-vc-backend diff-vc-revisions)
           "  ·  " (diff-origin--scope diff-vc-backend (cadr fileset)))))

(defun diff-origin--patch-header (_patch)
  "Identify a VC commit preview generated from supplied patch text."
  (diff-origin--set-header (format "%s  supplied patch" diff-vc-backend)))

(defun diff-origin--operand (file-or-buffer)
  "Describe FILE-OR-BUFFER as an operand of an ordinary diff."
  (if (bufferp file-or-buffer)
      (concat "buffer " (buffer-name file-or-buffer))
    (abbreviate-file-name (expand-file-name file-or-buffer))))

(defun diff-origin--file-comparison (original old new &rest args)
  "Call ORIGINAL with OLD, NEW and ARGS and label the resulting diff."
  (let ((output (apply original old new args)))
    (with-current-buffer output
      (diff-origin--set-header
       (concat "Diff  " (diff-origin--operand old) " → " (diff-origin--operand new))))
    output))

(with-eval-after-load 'vc
  (advice-add 'vc-diff-internal :after #'diff-origin--vc-header)
  (advice-add 'vc-diff-patch-string :after #'diff-origin--patch-header))

(with-eval-after-load 'diff
  (advice-add 'diff-no-select :around #'diff-origin--file-comparison))

(provide 'diff-origin)
;;; diff-origin.el ends here
