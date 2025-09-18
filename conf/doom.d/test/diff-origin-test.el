;;; diff-origin-test.el --- Tests for diff origin headers -*- lexical-binding: t; -*-

(require 'ert-x)
(require 'diff-origin)
(require 'diff)
(require 'diff-mode)
(require 'vc)

(ert-deftest diff-origin-revisions ()
  (should (equal (diff-origin--revisions 'JJ nil nil) "change @"))
  (should (equal (diff-origin--revisions 'JJ "bookmark" "bookmark") "change bookmark"))
  (should (equal (diff-origin--revisions 'JJ "trunk()" nil) "trunk() → @"))
  (should (equal (diff-origin--revisions 'JJ nil "bookmark") "root() → bookmark"))
  (should (equal (diff-origin--revisions 'Hg "rev" "rev") "rev → rev"))
  (should (equal (diff-origin--revisions 'Hg nil nil) "backend default → working tree")))

(ert-deftest diff-origin-vc-refresh-and-reuse ()
  (ert-with-temp-directory dir
    (let* ((root (expand-file-name "repo/" dir))
           (default-directory root)
           (files '("conf/%b.el" "other.el"))
           (vc-diff-finish-functions nil)
           (vc-handled-backends nil))
      (make-directory "conf" t)
      (cl-letf (((symbol-function 'vc-jj-root) (lambda (_) root))
                ((symbol-function 'vc-jj-diff)
                 (lambda (_files _old _new buffer _async)
                   (with-current-buffer buffer
                     (let ((inhibit-read-only t)) (insert "changes\n")))))
                ((symbol-function 'vc-responsible-backend) (lambda (_) 'JJ)))
        (ert-with-buffer-renamed ("*vc-diff*")
          (save-window-excursion
            (vc-diff-internal nil (list 'JJ (list root)) nil nil)
            (should (equal diff-origin--header "JJ  change @  ·  repo/"))
            (vc-diff-internal nil '(JJ ("conf")) "trunk()" "@")
            (should (equal diff-origin--header "JJ  trunk() → @  ·  repo/conf/"))
            (vc-diff-internal nil (list 'JJ files) "change-id" "change-id")
            (let ((header diff-origin--header))
              (should (equal header "JJ  change change-id  ·  repo/conf/%b.el (+1 more)"))
              (should (equal (get-text-property (1- (length header)) 'help-echo header)
                             (mapconcat #'expand-file-name files "\n")))
              (setq diff-origin--header nil)
              (revert-buffer nil t)
              (should (equal-including-properties header diff-origin--header)))
            (vc-diff-patch-string "supplied patch text\n")
            (should (equal diff-origin--header "JJ  supplied patch"))
            (revert-buffer nil t)
            (should (equal diff-origin--header "JJ  supplied patch"))))))))

(ert-deftest diff-origin-asynchronous-vc ()
  (ert-with-temp-directory dir
    (with-temp-buffer
      (let* ((default-directory dir)
             (vc-handled-backends nil)
             (finished nil)
             (vc-diff-finish-functions (list (lambda () (setq finished t))))
             (expected (concat "Hg  base → working tree  ·  "
                               (abbreviate-file-name (expand-file-name "file")))))
        (cl-letf (((symbol-function 'vc-hg-root) #'ignore)
                  ((symbol-function 'vc-hg-diff)
                   (lambda (_files _old _new buffer _async)
                     (make-process :name "diff-origin-test" :buffer buffer
                                   :command '("cat") :connection-type 'pipe
                                   :sentinel #'ignore :noquery t))))
          (save-window-excursion
            (vc-diff-internal t '(Hg ("file")) "base" nil nil (current-buffer))
            (should (equal diff-origin--header expected))
            (should-not finished)
            (let ((proc (get-buffer-process (current-buffer))))
              (process-send-string proc "changes\n")
              (process-send-eof proc)
              (with-timeout (5 (ert-fail "VC diff did not finish"))
                (while (not finished) (accept-process-output proc 0.1))))
            (should (equal diff-origin--header expected))))))))

(ert-deftest diff-origin-empty-unfiltered-vc ()
  (ert-with-temp-directory dir
    (with-temp-buffer
      (let ((default-directory dir)
            (vc-handled-backends nil))
        (cl-letf (((symbol-function 'vc-hg-root) #'ignore)
                  ((symbol-function 'vc-hg-diff) #'ignore))
          (should-not (vc-diff-internal nil '(Hg nil) nil nil nil (current-buffer)))
          (should (zerop (buffer-size)))
          (should (equal diff-origin--header
                         (concat "Hg  backend default → working tree  ·  "
                                 (abbreviate-file-name dir) " (no path filter)"))))))))

(ert-deftest diff-origin-file-and-buffer-comparisons ()
  (ert-with-temp-file file :suffix "%b.txt" :text "on disk\n"
    (with-temp-buffer
      (let* ((source (current-buffer))
             (default-directory (file-name-directory file))
             (name (file-name-nondirectory file))
             (expected (concat "Diff  " (abbreviate-file-name file) " → buffer " (buffer-name)))
             (existing '(:eval "existing header"))
             (diff-mode-hook (list (lambda () (setq-local header-line-format (list existing))))))
        (insert "edited\n")
        (with-temp-buffer
          (let ((output (current-buffer)))
            (should (eq output (diff-no-select name source "-u" t output)))
            (should (equal diff-origin--header expected))
            (should (memq existing header-line-format))
            (revert-buffer nil t)
            (should (equal diff-origin--header expected))
            (diff-no-select source name "-u" t output)
            (should (equal diff-origin--header
                           (concat "Diff  buffer " (buffer-name source) " → "
                                   (abbreviate-file-name file))))))))))

(ert-deftest diff-origin-saved-patch ()
  (ert-with-temp-file file :suffix ".patch" :text "--- a/file\n+++ b/file\n"
    (let* ((vc-handled-backends nil)
           (buffer (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buffer
            (should (derived-mode-p 'diff-mode))
            (should-not diff-origin--header))
        (kill-buffer buffer)))))

;;; diff-origin-test.el ends here
