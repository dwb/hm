;;; my-vc-jj-interdiff-test.el --- Tests for bookmark interdiffs -*- lexical-binding: t; -*-

(require 'ert-x)
(require 'my-vc-jj-interdiff)

(ert-deftest my/vc-jj-bookmark-interdiff-select-and-refresh ()
  (ert-with-temp-directory dir
    (let* ((root (file-name-as-directory dir))
           (default-directory root)
           (bookmark "topic/review+\"1\"")
           (patch "diff --git a/file b/file\n--- a/file\n+++ b/file\n@@ -1 +1 @@\n-old\n+new\n")
           (next-patch patch)
           (selections 0)
           (vc-handled-backends nil)
           (completing-read-function
            (lambda (_prompt table pred require-match &rest _)
              (should require-match)
              (should (equal (all-completions "" table pred) (list "synced" bookmark)))
              (cl-incf selections)
              bookmark)))
      (make-directory ".jj")
      (make-directory "subdir")
      (cl-letf (((symbol-function 'vc-jj--call)
                 (lambda (_in destination &rest args)
                   (should (file-equal-p default-directory root))
                   (pcase (car args)
                     ("bookmark"
                      (should (equal args '("bookmark" "list" "-r" "trunk()..@" "--remote" "origin"
                                            "-T" "if(remote && present, json(name) ++ \"\\n\")")))
                      (insert "\"synced\"\n" (json-serialize bookmark) "\n")
                      0)
                     ("interdiff"
                      (should (equal args '("interdiff" "--git"
                                            "--from" "remote_bookmarks(exact:\"topic/review+\\\"1\\\"\", origin)"
                                            "--to" "bookmarks(exact:\"topic/review+\\\"1\\\"\")")))
                      (if next-patch
                          (progn (insert next-patch) 0)
                        (with-temp-file (cadr destination)
                          (insert "Error: Revision resolved to no revisions\n"))
                        1))
                     (_ (ert-fail args))))))
        (save-window-excursion
          (let* ((default-directory (expand-file-name "subdir/" root))
                 (buffer (call-interactively #'my/vc-jj-bookmark-interdiff)))
            (unwind-protect
                (with-current-buffer buffer
                  (should (derived-mode-p 'diff-mode))
                  (should buffer-read-only)
                  (should (file-equal-p default-directory root))
                  (should (equal (buffer-string) patch))
                  (should (equal diff-origin--header
                                 (format "JJ interdiff  %s@origin → %s" bookmark bookmark)))
                  (should (eq (key-binding "g") #'revert-buffer))
                  (setq next-patch "")
                  (call-interactively (key-binding "g"))
                  (should (equal (buffer-string) "No patch changes.\n"))
                  (setq next-patch nil)
                  (should (string-match-p "Revision resolved to no revisions"
                                          (error-message-string
                                           (should-error (revert-buffer nil t) :type 'user-error))))
                  (should (equal (buffer-string) "No patch changes.\n"))
                  (should (= selections 1)))
              (kill-buffer buffer))))))))

(ert-deftest my/vc-jj-bookmark-interdiff-no-candidates ()
  (cl-letf (((symbol-function 'vc-jj-root) (lambda (_) default-directory))
            ((symbol-function 'vc-jj--process-lines) #'ignore)
            ((symbol-function 'consult--read) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
    (should (equal (should-error (my/vc-jj-bookmark-interdiff) :type 'user-error)
                   '(user-error "No bookmarks in trunk()..@ have an origin revision")))))

;;; my-vc-jj-interdiff-test.el ends here
