;;; my-vc-jj-interdiff.el --- Compare a jj bookmark with origin -*- lexical-binding: t; -*-

(require 'consult)
(require 'diff-mode)
(require 'diff-origin)
(require 'vc-jj)

(declare-function evil-local-set-key "evil-core")

(defun my/vc-jj-interdiff--patch (bookmark)
  "Return the interdiff from BOOKMARK at origin to its local target."
  (let ((name (json-serialize bookmark))
        (stderr (make-temp-file "jj-interdiff-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (vc-jj--call nil (list t stderr) "interdiff" "--git"
                                     "--from" (format "remote_bookmarks(exact:%s, origin)" name)
                                     "--to" (format "bookmarks(exact:%s)" name))))
            (unless (eq status 0)
              (erase-buffer)
              (insert-file-contents stderr)
              (user-error "Cannot compare %s@origin with %s: %s"
                          bookmark bookmark (string-trim (buffer-string)))))
          (buffer-string))
      (delete-file stderr))))

(defun my/vc-jj-interdiff--insert (patch)
  "Replace the current diff with PATCH."
  (let ((inhibit-read-only t))
    (widen)
    (erase-buffer)
    (insert (if (string-empty-p patch) "No patch changes.\n" patch))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun my/vc-jj-bookmark-interdiff ()
  "Choose a local jj bookmark in trunk()..@ and compare its patch with origin.
The comparison uses jj's last known position of the bookmark on origin.
Refresh the diff to compare the same bookmark again."
  (interactive)
  (let* ((root (or (vc-jj-root default-directory)
                   (user-error "This directory is outside a jj workspace")))
         (default-directory root)
         (names (vc-jj--process-lines
                 nil "bookmark" "list" "-r" "trunk()..@" "--remote" "origin"
                 "-T" "if(remote && present, json(name) ++ \"\\n\")"))
         (bookmark (consult--read
                    (or (mapcar #'json-parse-string names)
                        (user-error "No bookmarks in trunk()..@ have an origin revision"))
                    :prompt "Compare bookmark with origin: " :require-match t))
         (patch (my/vc-jj-interdiff--patch bookmark))
         (buffer (get-buffer-create
                  (format "*jj interdiff[%s]*"
                          (abbreviate-file-name (directory-file-name root))))))
    (with-current-buffer buffer
      (setq default-directory root)
      (diff-mode)
      (read-only-mode 1)
      ;; jj rebases the old patch onto the local parents before comparing it.
      (when diff-font-lock-syntax
        (setq-local diff-font-lock-syntax 'hunk-only))
      (setq-local revert-buffer-function
                  (lambda (&rest _)
                    (my/vc-jj-interdiff--insert (my/vc-jj-interdiff--patch bookmark))))
      (when (bound-and-true-p evil-local-mode)
        (evil-local-set-key 'normal "g" #'revert-buffer))
      (diff-origin--set-header (format "JJ interdiff  %s@origin → %s" bookmark bookmark))
      (my/vc-jj-interdiff--insert patch))
    (pop-to-buffer buffer)))

(provide 'my-vc-jj-interdiff)
;;; my-vc-jj-interdiff.el ends here
