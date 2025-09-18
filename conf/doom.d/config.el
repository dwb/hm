;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

(require 'desktop)
(require 'rx)
(require 'server)

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!

;; TODO
;; * binary search movement hydra?
;; * if switched-to project tab doesn't show a buffer from that project, show magit
;;   status instead.

;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
(setq user-full-name "Dani Brown"
      user-mail-address "d@dani.cool")

;; Doom exposes five (optional) variables for controlling fonts in Doom. Here
;; are the three important ones:
;;
;; + `doom-font'
;; + `doom-variable-pitch-font'
;; + `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;;
;; They all accept either a font-spec, font string ("Input Mono-12"), or xlfd
;; font string. You generally only need these two:
;; (setq doom-font (font-spec :family "monospace" :size 12 :weight 'semi-light)
;;       doom-variable-pitch-font (font-spec :family "sans" :size 13))

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'modus-operandi)

(with-eval-after-load 'org
  ;; If you use `org' and don't want your org files in the default location below,
  ;; change `org-directory'. It must be set before org loads!
  (when-let* ((d (seq-find #'file-exists-p '(;; "~/Library/Mobile Documents/com~apple~CloudDocs/org/"
                                             "~/org/"))))
    (setopt org-directory d)
    (setopt org-roam-directory d))

  (setopt org-capture-templates
          '(("t" "Personal todo" entry (file+headline +org-capture-todo-file "Inbox") "* TODO %?\n%i\n%a"
             :prepend t)
            ("n" "Personal notes" entry (file+headline +org-capture-notes-file "Inbox") "* %u %?\n%i\n%a"
             :prepend t)
            ("j" "Journal" entry (file+olp+datetree +org-capture-journal-file) "* %U %?\n%i\n%a" :prepend t)
            ("p" "Templates for projects")
            ("pt" "Project-local todo" entry (file+headline +org-capture-project-todo-file "Inbox")
             "* TODO %?\n%i\n%a" :prepend t)
            ("pn" "Project-local notes" entry (file+headline +org-capture-project-notes-file "Inbox")
             "* %U %?\n%i\n%a" :prepend t)
            ("pc" "Project-local changelog" entry
             (file+headline +org-capture-project-changelog-file "Unreleased") "* %U %?\n%i\n%a" :prepend t)
            ("o" "Centralized templates for projects")
            ("ot" "Project todo" entry #'+org-capture-central-project-todo-file "* TODO %?\n %i\n %a" :heading
             "Tasks" :prepend nil)
            ("on" "Project notes" entry #'+org-capture-central-project-notes-file "* %U %?\n %i\n %a" :heading
             "Notes" :prepend t)
            ("oc" "Project changelog" entry #'+org-capture-central-project-changelog-file "* %U %?\n %i\n %a"
             :heading "Changelog" :prepend t)))

  (setopt org-agenda-todo-ignore-scheduled 'future)

  (dolist (face '(org-block-begin-line 
                  org-block-end-line 
                  org-block
                  org-drawer
                  org-property-value
                  org-verbatim
                  org-code
                  org-meta-line
                  org-table))
    (set-face-attribute face nil :inherit 'fixed-pitch))
  (setopt org-agenda-start-on-weekday 1)
  (setopt org-blank-before-new-entry
          '((heading . t) (plain-list-item . nil)))

  (defun my/show-org ()
    (interactive)
    (if-let* ((tab-index (tab-bar--tab-index-by-name "org")))
        (tab-bar-select-tab (1+ tab-index))
      (projectile-switch-project-by-name "org")))

  (defun my/org-mode-return ()
    "Add new list item, heading or table row with RET."
    (interactive)
    (if (org-in-item-p)
        (org-insert-item)
      (org-return)))

  (defun my/org-focus-subtree ()
    "Fold everything except the subtree at point and the headings above it."
    (interactive)
    (org-overview)
    (org-fold-reveal)
    (save-excursion
      (org-back-to-heading t)
      (org-fold-show-subtree)))

  (map!
   :mode org-mode

   :n "g k" #'evil-previous-visual-line
   :n "g j" #'evil-next-visual-line

   :desc "Unfold only subtree"
   :n "C-c f" #'my/org-focus-subtree

   ;; these are actually quite annoying, let's think of something else
   ;; :n "h" #'org-up-element
   ;; :n "j" nil
   ;; :n "k" nil
   ;; :n "l" #'org-down-element

   :i "RET" #'my/org-mode-return

   :mode org-agenda-mode

   :g "s-r" #'org-agenda-redo)

  (defun my/set-org-line-spacing ()
    (setopt-local line-spacing 0.1))
  (add-hook 'org-mode-hook #'my/set-org-line-spacing)

  (add-hook 'org-mode-hook #'variable-pitch-mode)

  (when (or (fboundp 'ns-dock-badge-set) (fboundp 'system-taskbar-badge))
    (defun my/org-open-todos-count ()
      (let ((count 0))
        (org-map-entries (lambda () (incf count))
                         "+SCHEDULED=\"\"|+SCHEDULED<=*\"<now>\"/!"
                         'agenda)
        count))

    (defun my/org-todos-dock-update ()
      (let* ((count (my/org-open-todos-count)))
        (if (fboundp 'ns-dock-badge-set)
            (ns-dock-badge-set count)
          (system-taskbar-badge (if (eq 0 count) nil count)))))
    
    (run-with-idle-timer 2 t #'my/org-todos-dock-update))

  (with-eval-after-load 'evil
    (defvar my/org-hide-emphasis-markers-states '(normal)
      "Evil states in which `org-hide-emphasis-markers' is on in Org buffers.
In all other states the markers are shown.")

    (defun my/org-update-emphasis-markers ()
      "Set `org-hide-emphasis-markers' locally for the current Evil state.
Refontify the buffer when the value changes, because Org applies the
setting only during fontification (see `org-do-emphasis-faces')."
      (let ((hide (and (memq evil-state my/org-hide-emphasis-markers-states) t)))
        (unless (eq hide org-hide-emphasis-markers)
          (setq-local org-hide-emphasis-markers hide)
          (font-lock-flush))))

    (defun my/org-setup-emphasis-markers ()
      "Make `org-hide-emphasis-markers' follow the Evil state in this buffer."
      (dolist (state (mapcar #'car evil-state-properties))
        (add-hook (evil-state-property state :entry-hook)
                  #'my/org-update-emphasis-markers nil t))
      (my/org-update-emphasis-markers))

    (add-hook 'org-mode-hook #'my/org-setup-emphasis-markers)))

(with-eval-after-load 'which-key
  (setopt which-key-max-display-columns 3))

(with-eval-after-load 'markdown-mode
  (defun my/markdown-follow-file-link-with-line (url)
    "Follow a relative or file: URL whose filename ends in :LINE.
LINE is one-based.  Return nil for other links so Markdown can follow them
normally."
    (when-let* ((parsed (url-generic-parse-url url))
                ((member (url-type parsed) '(nil "file")))
                ((member (url-host parsed) '(nil "" "localhost")))
                (filename (url-filename parsed))
                ((string-match (rx string-start
                                   (group (+ (not (any "?#\n"))))
                                   ":"
                                   (group (in "1-9") (* (in "0-9")))
                                   string-end)
                               filename))
                (file (match-string 1 filename))
                (line (string-to-number (match-string 2 filename))))
      (find-file (funcall markdown-translate-filename-function file))
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (my/recenter-without-buffer-trailer)
      t))

  (add-hook 'markdown-follow-link-functions #'my/markdown-follow-file-link-with-line)

  (dolist (face '(markdown-markup-face
                  markdown-table-face
                  markdown-inline-code-face
                  markdown-language-keyword-face
                  markdown-language-info-face))
    (set-face-attribute face nil :inherit 'fixed-pitch)))

(condition-case-unless-debug nil
    (use-package markdown-ts-mode
      :ensure nil
      :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
      :config
      (require 'markdown-ts-mode-x)
      (add-hook 'markdown-ts-mode-hook #'variable-pitch-mode)
      (set-face-attribute 'markdown-ts-code-block nil :inherit 'fixed-pitch)
      (set-face-attribute 'markdown-ts-code-block-markup-hidden nil :inherit 'fixed-pitch)

      (setopt markdown-ts-hide-markup t)

      (with-eval-after-load 'evil
        (defvar-local my/markdown-ts-markup-was-hidden nil)

        (defun my/markdown-ts-show-markup-on-insert ()
          (setq my/markdown-ts-markup-was-hidden markdown-ts-hide-markup)
          (setq markdown-ts-hide-markup nil)
          (markdown-ts--set-hide-markup markdown-ts-hide-markup))

        (defun my/markdown-ts-hide-markup-after-insert ()
          (setq markdown-ts-hide-markup my/markdown-ts-markup-was-hidden)
          (markdown-ts--set-hide-markup markdown-ts-hide-markup))

        (defun my/markdown-ts-setup ()
          (add-hook 'evil-insert-state-entry-hook #'my/markdown-ts-show-markup-on-insert nil t)
          (add-hook 'evil-insert-state-exit-hook #'my/markdown-ts-hide-markup-after-insert nil t))
      
        (add-hook 'markdown-ts-mode-hook #'my/markdown-ts-setup)))
  (error nil))

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; Right Alt behaves as regular Option on macOS
(when (eq system-type 'darwin)
  (setq mac-right-option-modifier 'none))

(defun my/switch-to-prev-buffer-skip (window buffer bury-or-kill)
  "Unused; kept so mode/project-based filtering can be revived by
binding `switch-to-prev-buffer-skip' to this function."
  (with-current-buffer buffer
    (or
     (and (not (eq major-mode
                   (with-current-buffer (window-buffer window)
                     major-mode)))
          (not (memq buffer (window-prev-buffers window))))
     (and (eq 'side (window-dedicated-p window))
          (derived-mode-p '(prog-mode text-mode)))
     (and (fboundp 'frame-project-dedicate-switch-to-prev-buffer-skip)
          (buffer-file-name buffer)
          (frame-project-dedicate-switch-to-prev-buffer-skip
           window buffer bury-or-kill)))))

(defun my/switch-to-prev-buffer--skip-p (window buffer bury-or-kill)
  "Honour `switch-to-prev-buffer-skip' in any of its supported value forms."
  (let ((skip switch-to-prev-buffer-skip))
    (cond
     ((null skip) nil)
     ((functionp skip) (funcall skip window buffer bury-or-kill))
     ((eq skip 'this) (eq buffer (window-buffer (selected-window))))
     ((eq skip 'visible) (and (get-buffer-window buffer 'visible) t))
     ((eq skip 'other) (and (get-buffer-window buffer t) t))
     (t nil))))

(defun my/switch-to-prev-buffer-pick (window bury-or-kill)
  "First viable entry from WINDOW's `window-prev-buffers', or nil."
  (when (window-live-p window)
    (seq-find
     (lambda (entry)
       (let ((buf (car entry)))
         (and (buffer-live-p buf)
              (not (eq buf (window-buffer window)))
              (not (my/switch-to-prev-buffer--skip-p window buf bury-or-kill)))))
     (window-prev-buffers window))))

(defun my/frame-project-placeholder-buffer (frame)
  "FRAME's project placeholder buffer, or nil if it has no project."
  (and-let* (((fboundp 'frame-project-dedicate--get-frame-project))
             ((fboundp 'frame-project-dedicate--project-placeholder-buffer))
             (project (frame-project-dedicate--get-frame-project frame)))
    (frame-project-dedicate--project-placeholder-buffer project)))

(defun my/window-deletable-p (window only-window-on-frame)
  "Veto deletion of a project frame whose last window loses its buffer.
For `window-deletable-functions', which `quit-restore-window',
`kill-buffer' and `bury-buffer' consult.  A nil return keeps WINDOW alive
and has Emacs show some other buffer in it, which
`my/switch-to-prev-buffer-fallback' then supplies.

Only ONLY-WINDOW-ON-FRAME deletions are vetoed, which is the case where
`quit-restore-window' would otherwise delete the frame.  Ordinary windows
stay deletable, so `quit-window' and `kill-buffer' can still close a
window that `display-buffer' created for the buffer being dismissed.
Side windows need no special case: one is never a frame's root window."
  (or (not only-window-on-frame)
      (not (my/frame-project-placeholder-buffer (window-frame window)))))

(add-hook 'window-deletable-functions #'my/window-deletable-p)

;; Route `kill-buffer' through `quit-restore-window' rather than the older
;; path in `replace-buffer-in-windows' that only deleted dedicated windows.
;; This is what makes `window-deletable-functions' apply, and it lets Emacs
;; delete an exhausted window itself instead of `switch-to-prev-buffer' having
;; to call `delete-window' mid-iteration, which used to error on side windows.
(setopt kill-buffer-quit-windows t)

(defun my/switch-to-prev-buffer-fallback (window)
  "Fallback when WINDOW has no viable prev-buffer on kill/bury.
Show the frame's project placeholder buffer, or `*scratch*'."
  (let ((buffer (or (my/frame-project-placeholder-buffer (window-frame window))
                    (get-scratch-buffer-create))))
    (set-window-buffer window buffer)
    buffer))

(define-advice switch-to-prev-buffer
    (:around (orig-fn &optional window bury-or-kill)
             my/from-prev-buffers-only)
  "Restrict candidates to WINDOW's `window-prev-buffers'.
On kill/bury with no viable candidate, show the frame's project
placeholder (else `*scratch*').  Since that always succeeds, the
`window--delete' fallback in `quit-restore-window' is unreachable: an
exhausted window is only ever deleted by that function's earlier
branches, subject to `my/window-deletable-p'.  For plain navigation,
defer to the original implementation so `next-buffers' and the frame
buffer list remain reachable."
  (when (or (null window) (window-live-p window))
    (let* ((window (window-normalize-window window t))
           (entry (my/switch-to-prev-buffer-pick window bury-or-kill)))
      (cond
       (entry
        (set-window-buffer-start-and-point
         window (nth 0 entry) (nth 1 entry) (nth 2 entry))
        (nth 0 entry))
       (bury-or-kill
        (my/switch-to-prev-buffer-fallback window))
       (t
        ;; Note that this means previous-buffer can still pull in "wrong"
        ;; buffers; if that gets annoying then remove this branch.
        (funcall orig-fn window bury-or-kill))))))

(setq window-sides-vertical t)

;; Emacs 31 changed the default to `longest', which prefers a horizontal split
;; on landscape frames.  `window-min-width' is 101 here and the right-hand side
;; window takes 101 of a 220-column frame, so a horizontal split of what's left
;; cannot meet the minimum anyway.  Keep the pre-31 behaviour.
(setopt split-window-preferred-direction 'vertical)

(setq uniquify-buffer-name-style 'post-forward-angle-brackets)

(setq history-delete-duplicates t)

(setq switch-to-buffer-obey-display-actions t)
(setf switch-to-buffer-in-dedicated-window 'pop)

(setq compilation-scroll-output 'first-error)
(setq compilation-auto-jump-to-first-error nil)

(setq next-error-message-highlight t)
(setq completions-detailed t)
(setq help-enable-symbol-autoload t)

(setf treesit-font-lock-level 4)

(setq! evil-want-C-u-scroll nil
       evil-want-C-d-scroll nil)

(setq-default fill-column 100)

(setq-default term-prompt-regexp nil)

(setf confirm-kill-processes nil)

(setopt confirm-kill-emacs nil)

(setopt tab-bar-show nil)

(setopt help-window-keep-selected t)

(add-to-list 'default-frame-alist '(width . 220))
(add-to-list 'default-frame-alist '(fullscreen . fullheight))

;; Child frames would otherwise inherit `fullscreen' from
;; `default-frame-alist'.  On NS, `alter-fullscreen-frames' is `inhibit', so a
;; fullscreen frame rejects any resize that changes its height, and popups stay
;; at their initial size.
(define-advice make-frame (:filter-args (args) my/no-fullscreen-child-frames)
  (pcase-let ((`(,parameters) args))
    (if (and (assq 'parent-frame parameters)
             (not (assq 'fullscreen parameters)))
        (list (cons (cons 'fullscreen nil) parameters))
      args)))

(add-to-list 'auto-mode-alist `(,(rx ".mts" (? "x") eos) . typescript-ts-mode))

;; line numbers in variable-pitch mode give a wobbly indent without this
(defun my/fix-line-number-face (&rest _args)
  (set-face-attribute 'line-number nil :inherit 'fixed-pitch)
  (set-face-attribute 'line-number-current-line nil :inherit '(bold fixed-pitch)))
(add-to-list 'enable-theme-functions #'my/fix-line-number-face)

(when (fboundp 'system-taskbar-mode)
  (system-taskbar-mode))

(keymap-global-set "C-M-`" #'other-window-backward)

(when (fboundp 'iconify-frame)
  (defun my/iconfiy-other-frames ()
    (interactive)
    (when-let* ((sf (selected-frame)))
      (setq f (next-frame sf))
      (while (not (eq f sf))
        (iconify-frame f)
        (setq f (next-frame f)))))
  (keymap-global-set "M-s-m" #'my/iconfiy-other-frames))

(defun my/recenter-without-buffer-trailer ()
  (interactive)
  (recenter (- (+ 1 (count-screen-lines (point) (point-max) t)))))

(define-advice scroll-up
    (:before-while (&optional _arg) my/no-scrolling-past-end-of-buffer)
  (let* ((end (window-end)))
    (with-current-buffer (window-buffer)
      (or (null end)
          (< end (point-max))
          (prog1 nil
            (my/recenter-without-buffer-trailer)
            ;; This isn't quite right but at least it means that the point
            ;; doesn't appear to be where it isn't:
            (goto-char (point-max)))))))

(after! imenu
  ;; default is 60, way too small
  (setopt imenu-max-item-length 250))

(with-eval-after-load 'diff-mode
  (defun my/diff-mode-imenu-create-index ()
    (goto-char (point-min))
    (cl-loop
     with pat = (rx line-start (group (or "---" "+++")) (+ space)
                    (? (any "ab") "/")
                    (group (+ (not space))))
     for fn = (and (re-search-forward pat nil t)
                   (buffer-substring-no-properties
                    (match-beginning 2)
                    (match-end 2)))
     while fn
     if (not (equal "/dev/null" fn))
     collect (cons fn (line-beginning-position))
     and
     if (equal "---" (match-string 1))
     do (next-line 2)))

  (defun my/diff-mode-better-imenu-hook ()
    (setq-local imenu-generic-expression nil)
    (setq-local imenu-create-index-function #'my/diff-mode-imenu-create-index))

  (add-hook 'diff-mode-hook #'my/diff-mode-better-imenu-hook))

(defun my/save-all-file-buffers ()
  (save-some-buffers t))

(defun my/save-all-file-buffers-on-defocus ()
  "Save file buffers once no frame has input focus.
`after-focus-change-function' runs on both gain and loss of focus, so
check `frame-focus-state' rather than assuming a loss."
  (unless (seq-some #'frame-focus-state (visible-frame-list))
    (my/save-all-file-buffers)))


(when (eq initial-window-system 'ns)
  ;; NS (macOS Cocoa) port does not reliably deliver focus-out events, so
  ;; `frame-focus-state' can report multiple frames as focused simultaneously
  ;; and `selected-frame' can get stuck on a stale frame. Work around this by
  ;; tracking which frames are newly focused and selecting the most recent one.
  (defvar my/focus-previous-focused-frames nil
    "Set of frames that had `frame-focus-state' t on the last check.")

  (defvar my/focus-fix-in-progress nil
    "Non-nil while `my/ns-focus-fix' is running, to prevent reentrancy.")

  (defun my/ns-focus-fix ()
    "Select the frame that most recently gained focus.
Diffs `frame-focus-state' against the previous snapshot to find
newly-focused frames, then calls `select-frame' on the one that
just appeared.  Uses `select-frame' rather than
`select-frame-set-input-focus' because the frame already has
OS-level focus; we only need to update Emacs's internal state."
    (when (and (eq initial-window-system 'ns)
               (not my/focus-fix-in-progress))
      (let* ((my/focus-fix-in-progress t)
             (currently-focused (seq-filter #'frame-focus-state (visible-frame-list)))
             (newly-focused (seq-difference currently-focused
                                            my/focus-previous-focused-frames
                                            #'eq)))
        (setq my/focus-previous-focused-frames currently-focused)
        (when (length= newly-focused 1)
          (select-frame (car newly-focused))))))

  (defvar my/after-focus-change-function-orig
    after-focus-change-function)
  (setq after-focus-change-function
        my/after-focus-change-function-orig)
  (add-function :after after-focus-change-function #'my/ns-focus-fix))

;; Replaces `focus-out-hook', obsolete since Emacs 27.1 and, on NS, driven by
;; events the port does not reliably deliver.  Added after the block above,
;; which resets `after-focus-change-function' to its pristine value on reload.
(add-function :after after-focus-change-function
              #'my/save-all-file-buffers-on-defocus)

(setopt desktop-load-locked-desktop 'check-pid)
(setopt desktop-path (list (concat doom-local-dir "state/desktop")))
;; TODO: not good enough, doesn't prioritise visible buffers
;; (setopt desktop-restore-eager 5)
(with-eval-after-load 'desktop
  ;; `uniquify-buffer-name-style' is set above, so saved window states record
  ;; names like "config.el<doom.d>", which fail to match on restore if the
  ;; disambiguating set of buffers differs.  Emacs 31's
  ;; `window-state-normalize-buffer-name' makes `window-state-get' record the
  ;; base name instead.  Bind it only here: other `window-state-get' callers
  ;; (persp-mode, `rotate-windows') round-trip states within one session and
  ;; need the exact buffer back.
  (define-advice desktop-save-frameset
      (:around (orig-fn) my/normalize-uniquify-names)
    (let ((window-state-normalize-buffer-name t))
      (funcall orig-fn)))

  ;; Doom runs `doom-first-file-hook' and `doom-first-buffer-hook' from
  ;; `after-find-file' advice, but not during startup (see `doom-run-hook-on').
  ;; Run them here, as that advice would, so that restored buffers get the
  ;; deferred setup (`envrc-global-mode', `gcmh-mode' and others) before their
  ;; major modes start.  Otherwise, for example, LSP starts without the
  ;; buffer's direnv environment.
  (define-advice desktop-read (:before (&rest _) my/run-doom-first-file-hooks)
    (dolist (hook '(doom-first-file-hook doom-first-buffer-hook))
      (doom-run-hooks hook)
      (set hook nil)))

  ;; `desktop-read' runs from `after-init-hook', where an error ends startup
  ;; before `doom-finalize', leaving Doom's leader keys and other
  ;; `doom-after-init-hook' setup undone.  Depth -100 keeps this outside the
  ;; advice above, so that errors from Doom's deferred setup are caught too.
  (define-advice desktop-read (:around (orig-fn &rest args) my/continue-on-error -100)
    "Call ORIG-FN with ARGS, reporting an error as a warning.
After a failure, turn off `desktop-save-mode' so that the partly restored
session does not replace the saved desktop when Emacs exits."
    (condition-case-unless-debug err
        (apply orig-fn args)
      (error
       (desktop-save-mode -1)
       (display-warning
        'desktop
        (format-message "Desktop restore failed; `desktop-save-mode' is now off: %s"
                        (error-message-string err))
        :error)
       nil)))

  (desktop-save-mode 1))

(keymap-global-set "<f5>" #'repeat)

(defun my/profiler-start-cpu ()
  (interactive)
  (profiler-start 'cpu))
(keymap-global-set "<f7>" #'my/profiler-start-cpu)
(keymap-global-set "<f8>" #'profiler-stop)
(keymap-global-set "S-<f8>" #'profiler-report)

(with-eval-after-load 'rx
  (rx-define my-file-name (+ (not ?/)))

  (setf find-sibling-rules
        `(;; C
          (,(rx (group my-file-name) ".c" string-end)
           ,(rx (backref 1) ".h"))
          (,(rx (group my-file-name) ".h" string-end)
           ,(rx (backref 1) ".c"))
          ;; C++
          (,(rx (group my-file-name) ".cpp" string-end)
           ,(rx (backref 1) ".hpp"))
          (,(rx (group my-file-name) ".hpp" string-end)
           ,(rx (backref 1) ".cpp"))
          ;; Go
          (,(rx (group my-file-name) ".go" string-end)
           ,(rx (backref 1) "_test.go"))
          (,(rx (group my-file-name) "_test.go" string-end)
           ,(rx (backref 1) ".go")))))

;; doom tries to be clever but i think this is the cause of whitespace-mode turning on
;; when i don't want it to
(remove-hook 'after-change-major-mode-hook #'doom-highlight-non-default-indentation-h)

;; non-essential

(require 'cl-lib)
(eval-when-compile (require 'subr-x))

(eval-when-compile
  ;; Support map pattern in pcase
  (require 'map))

(require 's)

(defun my/add-paths-from-my-env-to-exec-path ()
  "Parse the PATH variable from the output of `printenv` and add its paths to `exec-path`."
  (when-let* ((path-line (thread-last (shell-command-to-string "printenv")
                                      (s-lines)
                                      (seq-find (lambda (line) (string-prefix-p "PATH=" line)))))
              (path-value (substring path-line 5))
              (paths (split-string path-value path-separator)))
    (setenv "PATH" path-value)
    (dolist (path paths)
      (add-to-list 'exec-path path))))

(my/add-paths-from-my-env-to-exec-path)

(setf frame-title-format
      '((:eval (if (functionp 'my/tab-bar-tab-name) `(,(my/tab-bar-tab-name) " – ") ""))
        "%b"))

;; Set font to the first good one
;; https://lists.gnu.org/archive/html/bug-gnu-emacs/2022-12/msg00665.html
(ignore-errors
  (when-let* ((monitors (car (display-monitor-attributes-list)))
              (mm-size (map-elt monitors 'mm-size))
              (geometry (map-elt monitors 'geometry))
              (wpix (nth 2 geometry))
              (wmm (nth 0 mm-size))
              (is-retina (>= (/ wpix wmm) 4))
              (goodfonts (list
                          (font-spec :family "Iosevka DWB Term" :weight 'medium
                                     :size (if is-retina 12.0 14.0))
                          (font-spec :family "Iosevka Term SS08" :weight 'medium
                                     :size (if is-retina 12.0 14.0))))
              (goodvarfonts (list
                             (font-spec :family "Helvetica Neue" :weight 'light
                                        :size (if is-retina 13.0 14.0))
                             (font-spec :family "Helvetica Neue" :weight 'light
                                        :size (if is-retina 13.0 14.0))))
              (ffl (font-family-list))
              (matching-font (seq-find
                              #'(lambda (f) (member (symbol-name (font-get f :family))
                                                    ffl))
                              goodfonts))
              (matching-var-font (seq-find
                                  #'(lambda (f) (member (symbol-name (font-get f :family))
                                                        ffl))
                                  goodvarfonts)))
    (setf doom-font matching-font)
    (setf doom-variable-pitch-font matching-var-font)))

(setf doom-big-font-increment 2)

;; macOS tries to set SSH_AUTH_SOCK to something helpful but it really isn't
;; turns out it is quite helpful
;; (when-let* ((home    (getenv "HOME"))
;;             (newsock (concat (file-name-as-directory home) ".gnupg/S.gpg-agent.ssh")))
;;   (when (file-exists-p newsock) (setenv "SSH_AUTH_SOCK" newsock)))

;; add private lib dir to load-path
(add-to-list 'load-path (expand-file-name (concat doom-user-dir "lib")))

;; core emacs remaps
(map!
 :g "s-o" #'find-file
 :g "s-r" #'revert-buffer

 :n "g t" #'+lookup/type-definition
 :n "g T" #'+lookup/type-definition

 :g "<f11>" #'repeat

 :leader

 :desc "Switch buffer"
 "," #'switch-to-buffer

 :desc "Pop to buffer"
 "k" #'pop-to-buffer

 :desc "Rename visited file"
 "f R" #'rename-visited-file)

;; TODO: nice idea but doesn't work
(define-advice find-file (:around (oldfun &rest args) my/pop-to-buffer)
  (cl-flet ((pop-to-buffer-same-window (&rest args) (apply #'pop-to-buffer args)))
    (apply oldfun args)))

(load "my-core-ext.el")

(use-package! posframe)

;; add vendored/custom packages

(require 'fix-doom-popup)

;; (require 'my-eglot-fixes)
;; (my-eglot-fixes-mode)

(require 'my-nix)
(require 'go-ts)

;; (my/if-nix
;;  (my/gimme 'nodejs_20))

(require 'alfred)

(require 'subproject)
;; enabled after projectile so that subprojects are looked at first

;; (require 'lsp-subprojects)
;; (require 'doom-subprojects)
(require 'my-buffer-mgmt)
;; needs add-node-modules-path:
;; (require 'yarn-project)
(require 'evil-little-word)

(require 'switch-to-buffer-history)

;; (require 'project-per-tab)
(require 'frame-project-dedicate)

(require 'raycast-emacs)

(require 'clique)
(require 'clique-doom)

(require 'my-org-jj)

;; Session ID

(defvar-local my/term-session-id nil)
(put 'my/term-session-id 'permanent-local t)

(defvar my/override-term-session-id nil
  "Dynamic variable for desktop restoration")

(defun my/set-new-term-session-id ()
  (setf my/term-session-id
        (or (bound-and-true-p my/override-term-session-id)
            (bound-and-true-p my/term-session-id)
            (thread-last (shell-command-to-string "uuidgen")
                         (replace-regexp-in-string "\n+\\'" "")))))

(defun my/export-term-session-id (aroundfn &rest args)
  (my/set-new-term-session-id)
  (unless my/term-session-id
    (error "expected my/term-session-id to be set by this point honestly"))
  (let ((process-environment (cons
                              (format "TERM_SESSION_ID=emacs-term-%s" my/term-session-id)
                              process-environment)))
    (apply aroundfn args)))

(use-package! visual-fill-column
  :config
  (global-visual-fill-column-mode 1))

;; Workaround for a bug in `+word-wrap-adapt-to-line-numbers-h' (Doom
;; :editor word-wrap, added in doomemacs/modules 56a849d6a3, unreported
;; as of 2026-10-24).
;;
;; That hook runs from `visual-fill-column-mode-hook' and
;; `display-line-numbers-mode-hook' and widens the text area by the
;; width of the line numbers, via `visual-fill-column-extra-text-width'.
;; It measures that width with `line-number-display-width', which
;; reports the width from the last redisplay of the selected window.
;; When a file is first visited, the mode hooks run before the buffer
;; has been displayed, so the width is 0 and the hook leaves the
;; allowance unset.  The text area is then exactly `fill-column' wide,
;; the line numbers take part of it, and anything `fill-column' wide
;; (such as `pretty-tables' tables) wraps at the window edge.
;; `revert-buffer' runs the hooks again while the buffer is displayed,
;; which hides the problem.  The hook also adjusts the selected window,
;; which at that point shows a different buffer.
;;
;; This version calculates the width from the buffer instead, and
;; adjusts only windows showing the buffer; visual-fill-column adjusts
;; the others when the buffer is displayed in them.
(defun my/line-number-columns ()
  "Return the columns `display-line-numbers' needs in the current buffer.
This is the number of digits in the last line number, or
`display-line-numbers-width' if larger, plus the two blanks Emacs
draws around the number.  Emacs sizes the field from the line numbers
that fit in the window, so near the top of a large buffer this can be
a column or so wider than what is drawn."
  (+ 2 (max (or display-line-numbers-width 1)
            (length (number-to-string
                     (line-number-at-pos (point-max)
                                         display-line-numbers-widen))))))

(when (modulep! :editor word-wrap)
  (define-advice +word-wrap-adapt-to-line-numbers-h
      (:override () my/measure-from-buffer)
    "Make room for line numbers in the `visual-fill-column' text area."
    (setq-local visual-fill-column-extra-text-width
                (and (bound-and-true-p display-line-numbers)
                     (cons 0 (my/line-number-columns))))
    (when (bound-and-true-p visual-fill-column-mode)
      (dolist (window (get-buffer-window-list nil nil t))
        (visual-fill-column--adjust-window window)))))

;; (use-package! vundo
;;   :bind (("<f7>" . vundo))
;;   :config (progn
;;             (setq vundo-glyph-alist vundo-unicode-symbols)
;;             (map!
;;              :map vundo-mode-map
;;              "l" #'vundo-forward
;;              "h" #'vundo-backward
;;              "j" #'vundo-next
;;              "k" #'vundo-previous
;;              "<escape>" #'vundo-quit)))

(use-package evil-owl
  :config
  (setf evil-owl-display-method 'posframe
        evil-owl-extra-posframe-args '(:width 50 :height 20 :border-width 2 :border-color "#000000")
        evil-owl-max-string-length 50
        evil-owl-idle-delay 0.1)
  (evil-owl-mode))

(use-package! org-modern)

(use-package! eldoc-box
  :config
  ;; Without this the childframe inherits (fullscreen . fullheight) from
  ;; `default-frame-alist'. On NS, `alter-fullscreen-frames' is `inhibit', so
  ;; `set-frame-size' is ignored for the childframe and it never resizes to fit
  ;; its content. Fixed upstream in casouri/eldoc-box#149; drop this once the
  ;; pin in packages.el is past 2026-09-03.
  (setf (alist-get 'fullscreen eldoc-box-frame-parameters) nil)
  (add-hook 'eldoc-mode-hook #'eldoc-box-hover-at-point-mode)
  (add-hook 'eldoc-box-buffer-setup-hook #'eldoc-box-prettify-ts-errors 0 t)
  (with-eval-after-load 'eglot
    ;; (add-to-list 'eglot-ignored-server-capabilities :hoverProvider)
    (add-hook 'eglot-managed-mode-hook #'eldoc-box-hover-at-point-mode t)))

(with-eval-after-load 'company-box
  ;; Same `fullscreen' inheritance problem as the eldoc-box childframe above:
  ;; without this the completion and doc frames never resize from their
  ;; initial size, and the doc frame shows a single character.
  (setf (alist-get 'fullscreen company-box-frame-parameters) nil))

(use-package! gotest)

(use-package! lilypond-mode
  :config (defalias 'lilypond-mode 'LilyPond-mode)
  :mode ("\\.ly$" . lilypond-mode)
  :commands (lilypond-mode))

;; gptai
(if-let* ((user  "d@dani.cool")
          (entry (car (auth-source-search :max 1
                                          :host "api.openai.com" :user user
                                          :port "https"
                                          :require '(:user :port :secret))))
          (secretf (plist-get entry :secret))
          (secret (if (functionp secretf) (funcall secretf) secretf)))
    (use-package! gptai
      :disabled
      :config
      (setf gptai-username user)
      (setf gptai-model "gpt-4o")
      (setf gptai-api-key secret)))

(use-package chatgpt-shell
  :disabled
  :config
  (add-hook! org-mode
    (with-demoted-errors "chatgpt-shell: %S"
      (require 'ob-chatgpt-shell)
      (ob-chatgpt-shell-setup)))
  :custom
  ((chatgpt-shell-openai-key
    (lambda ()
      (auth-source-pick-first-password :host "api.openai.com")))
   (chatgpt-shell-model-version "gpt-4")))

(use-package org-ai
  :disabled
  :ensure t
  :commands (org-ai-mode
             org-ai-global-mode)
  :init
  (add-hook 'org-mode-hook #'org-ai-mode) ; enable org-ai in org-mode
  (org-ai-global-mode) ; installs global keybindings on C-c M-a
  :config
  (setq org-ai-default-chat-model "gpt-4")
  (org-ai-install-yasnippets))

(use-package! gptel
 :disabled
 :config
 (setq-default
  gptel-backend
  (gptel-make-ollama "Ollama"
                     :host "localhost:11434"
                     :models '("codellama:34b-instruct-q6_K"))))

(map! :leader :prefix ("l" . "LLMs"))

(use-package aidermacs
  :disabled
  :init
  ;; (setopt aidermacs-backend 'vterm)
  :config
  (map!
   :leader
   :desc "Aider"
   :n "l a" #'aidermacs-transient-menu)
  (when (modulep! :ui popup)
    (set-popup-rule!
      (rx string-start "*aidermacs")
      :side 'right :width 101 :vslot 0 :slot 1 :height 0.5
      :select t :quit nil :ttl nil :autosave 'ignore)))

(after! llm
  ;; shut uppppppppp
  (setopt llm-warn-on-nonfree nil))

(use-package ellama
  :commands (ellama-transient-main-menu)
  ;; send last message in chat buffer with C-c C-c
  :hook (org-ctrl-c-ctrl-c-final . ellama-chat-send-last-message)
  :init
  (setopt ellama-auto-scroll t)
  (setopt ellama-sessions-directory (expand-file-name "~/ellama-sessions"))
  (setopt ellama-spinner-enabled t)
  (require 'llm-ollama)
  (setopt ellama-provider
  	  (make-llm-ollama
  	   ;; this model should be pulled to use it
  	   ;; value should be the same as you print in terminal during pull
  	   :chat-model "llama3.3"
  	   :embedding-model "nomic-embed-text"
  	   :default-chat-non-standard-params '(("num_ctx" . 8192))
           ))
  (setopt ellama-summarization-provider
  	  (make-llm-ollama
  	   :chat-model "llama3.3"
  	   :embedding-model "nomic-embed-text"
  	   :default-chat-non-standard-params '(("num_ctx" . 8192))))
  (setopt ellama-coding-provider
  	  (make-llm-ollama
  	   :chat-model "llama3.3"
  	   :embedding-model "nomic-embed-text"
  	   :default-chat-non-standard-params '(("num_ctx" . 8192))))
  :config
  ;; show ellama context in header line in all buffers
  (map!
   :leader
   :desc "Ellama"
   :n "l l" #'ellama-transient-main-menu)
  (ellama-context-header-line-global-mode +1))

(use-package! agent-shell
  :config
  :disabled
  ;; TODO: this doesn't pick up project env vars, of course
  ;; (setopt agent-shell-anthropic-claude-environment
  ;;         nil
  ;;         (agent-shell-make-environment-variables :inherit-env t))
  (setopt agent-shell-session-restore-verbosity 'full)
  (setopt agent-shell-preferred-agent-config '(preselect . claude-code))
  (setopt agent-shell-display-action
          '((display-buffer-in-side-window)
            (side . right)
            (slot . 1)
            (window-width . 101))))

(use-package! norns
  :disabled)
(use-package! combobulate
  :disabled
  :hook (go-ts-mode typescript-ts-base-mode)
  :config
  (map!
   :n "<f7>" #'combobulate

   :map combobulate-key-map

   :n "<up>" #'combobulate-navigate-previous
   :n "<down>" #'combobulate-navigate-next
   :n "<left>" #'combobulate-navigate-up
   :n "<right>" #'combobulate-navigate-down

   :n "M-S-<down>" #'combobulate-drag-down
   :n "M-S-<up>" #'combobulate-drag-up

   "C-c o e" #'combobulate-envelop))

(use-package! copilot
  :disabled
  :config
  (setf copilot-idle-delay 0)
  :bind (:map copilot-completion-map
         ("<tab>" . 'copilot-accept-completion)
         ("TAB" . 'copilot-accept-completion)
         ("C-TAB" . 'copilot-accept-completion-by-word)
         ("C-<tab>" . 'copilot-accept-completion-by-word)
         ("C-j" . 'copilot-next-completion)
         ("C-k" . 'copilot-previous-completion)
         ("<escape>" . 'copilot-clear-overlay)
         :map copilot-mode-map
         ("C-x o" . 'copilot-complete)))

(use-package! forge
  :disabled
  :config
  ;; fuck sake so 1password secret IDs can't contain carets
  ;; so overriding this to not use one
  (defun my/ghub--ident (username package)
    (format "%s---%s" username package))
  (advice-add 'ghub--ident :override #'my/ghub--ident)

  (defun my/forge-mode-p (&rest _)
    (derived-mode-p 'forge-pullreq-mode))

  (when (modulep! :ui popup)
    (set-popup-rule! #'my/forge-mode-p :ignore t)))

(use-package! nushell-ts-mode)

(use-package! auth-source-1password
  :config
  (when (executable-find "op")
    (setf auth-source-1password-vault "Employee")
    (auth-source-1password-enable)))

(use-package unison-ts-mode
  :disabled)
(use-package unison-daemon
  :disabled)

(require 'diff-origin)

(after! vc
  (defun my/vc-dir-diff (dir)
    "Show VC diff restricted to DIR.
Always prompts for directory.
With C-u, prompt for two revisions.
With C-u C-u and jj backend, prompt for one revision and show its changes."
    (interactive (list (read-directory-name "Directory: " default-directory)))
    (let* ((dir (expand-file-name dir))
           (backend (vc-responsible-backend dir))
           (fileset (list backend (list dir)))
           (default-directory (vc-root-dir)))
      (cond
       ((and (equal current-prefix-arg '(16))
             (eq backend 'JJ))
        ;; Pass same revision twice to trigger vc-jj's -r flag
        (let ((rev (my/vc-jj-read-revision "Diff revision: ")))
          (vc-diff-internal nil fileset rev rev)))
       ((equal current-prefix-arg '(4))
        (let ((rev1 (my/vc-jj-read-revision "Older revision: "))
              (rev2 (my/vc-jj-read-revision "Newer revision: ")))
          (vc-diff-internal nil fileset rev1 rev2)))
       (t
        (vc-diff-internal nil fileset nil nil)))))

  (map! :map vc-prefix-map "e" #'my/vc-dir-diff)

  (define-advice vc-diff-internal
      (:filter-args (args) my/better-default-buffer-name)
    "Project-scope vc-diff buffer name"
    (pcase args
      ((seq async vc-fileset rev1 rev2 verbose buffer)
       (list async vc-fileset rev1 rev2 verbose
          (or buffer
              (when-let* ((p (project-current)))
                (format "*vc-diff[%s]*" (project-name p))))))
      (_ args))))

(use-package! vc-jj
  :config
  ;; FIXME: Upstream bug in vc-jj-diff for merge commits.
  ;; https://codeberg.org/emacs-jj-vc/vc-jj.el
  ;;
  ;; When rev1 and rev2 are both nil (e.g. vc-root-diff with no args),
  ;; vc-jj-diff sets rev1 to first_parent(@) and rev2 to @, then runs:
  ;;
  ;;   jj diff -f <first-parent-change-id> -t @
  ;;
  ;; For merge commits, this only diffs against ONE parent, not all of them.
  ;; Plain `jj diff` (or `jj diff -r @`) shows the combined diff against
  ;; all parents, which is the expected behavior.
  ;;
  ;; The comment in vc-jj.el says using first_parent "handles edge cases
  ;; like e.g. multiple parents" but it actually mishandles them by
  ;; discarding all but the first parent.
  ;;
  ;; vc-jj-diff already handles (string= rev1 rev2) by using -r rev1.
  ;; This advice fixes the nil/nil case for merge commits.
  (defun my/vc-jj-diff-fix-merge-commits (orig-fn files &optional rev1 rev2 buffer async)
    "Advice to fix vc-jj-diff for merge commits.
When REV1 and REV2 are both nil, pass \"@\" \"@\" so vc-jj-diff uses
`-r @` instead of `-f <parent> -t @` (which only diffs one parent)."
    (if (and (null rev1) (null rev2))
        (funcall orig-fn files "@" "@" buffer async)
      (funcall orig-fn files rev1 rev2 buffer async)))

  (advice-add 'vc-jj-diff :around #'my/vc-jj-diff-fix-merge-commits)

  ;; FIXME: Upstream mismatch between vc-jj (0.5) and diff-mode.
  ;; https://codeberg.org/emacs-jj-vc/vc-jj.el
  ;;
  ;; With `diff-font-lock-syntax', diff-mode highlights each hunk using the
  ;; full old and new files, which it finds through `diff-vc-revisions'.
  ;; `vc-diff-internal' sets that to the revisions it was given: (REV REV)
  ;; for "jj diff -r REV", and (nil nil) for a working-copy diff, where the
  ;; old side falls back to `vc-working-revision', which vc-jj gives as @.
  ;; Either way diff-mode reads the old file from the new revision, so
  ;; removed lines get no syntax highlighting.  For a working-copy diff it
  ;; also costs three synchronous jj calls per file during font-lock.
  ;;
  ;; These advices give diff-mode the revisions that "jj diff -r" compares.
  ;; They are commit IDs because diff-mode caches file contents by revision
  ;; (`diff--cached-revision-buffers'), and a change ID names new contents
  ;; after a rewrite.  A merge has no single old revision, so its old side
  ;; is highlighted from the hunk text alone.  The revisions are kept apart
  ;; from `diff-vc-revisions' because `my/jj-squash-working-copy-diff-p'
  ;; reads that to recognise working-copy diffs.
  (defvar-local my/vc-jj-diff-syntax-revisions nil
    "Revisions that diff-mode uses for syntax highlighting in this buffer.
A list (OLD NEW) of jj commit IDs that `my/vc-jj-diff-syntax-fontify-hunk'
uses in place of `diff-vc-revisions'.  NEW nil means the working file.
OLD nil means there is no single old revision, and the old side is
highlighted from the hunk text alone.  The value is nil when the
revisions are not known.")

  (defconst my/vc-jj--revision-info-template
    (concat "commit_id ++ \" \" ++ if(current_working_copy, \"t\", \"nil\")"
            " ++ \" \" ++ parents.map(|p| p.commit_id()).join(\" \")"
            " ++ \"\\n\"")
    "jj log template parsed by `my/vc-jj--revision-info'.")

  (defun my/vc-jj--revision-info (rev)
    "Return (COMMIT WORKING-COPY-P PARENTS) for the jj revset REV.
COMMIT is the commit ID of REV, WORKING-COPY-P is non-nil if REV is the
working-copy commit, and PARENTS is a list of the commit IDs of its
parents.  Return nil if REV does not resolve to exactly one commit, or
if jj fails, so that a failure here does not stop the diff."
    (pcase (ignore-errors
             (vc-jj--process-lines nil "log" "--no-graph" "-r" rev
                                   "-T" my/vc-jj--revision-info-template))
      (`(,line)
       (pcase-let ((`(,commit ,working-copy . ,parents)
                    (split-string line " " t)))
         (list commit (equal working-copy "t") parents)))))

  (defun my/vc-jj--syntax-revisions (info)
    "Return `my/vc-jj-diff-syntax-revisions' for a diff of one revision.
INFO describes the revision, as returned by `my/vc-jj--revision-info'.
The old side is the revision's parent.  The new side is the revision,
or the working file if the revision is the working-copy commit."
    (declare (side-effect-free t))
    (pcase-let ((`(,commit ,working-copy-p ,parents) info))
      (list (and (length= parents 1) (car parents))
            (unless working-copy-p commit))))

  (defun my/vc-jj-diff-record-syntax-revisions (orig-fn files &optional rev1 rev2 buffer async)
    "Advice for `vc-jj-diff' that sets `my/vc-jj-diff-syntax-revisions'.
Only diffs of one revision are handled: those where REV1 equals REV2,
which `vc-jj-diff' runs as \"jj diff -r REV1\".  Working-copy diffs
arrive here as \"@\" \"@\" from `my/vc-jj-diff-fix-merge-commits'."
    (let ((info (and rev1 rev2 (string= rev1 rev2)
                     (let ((default-directory
                            (or (and files (vc-jj-root (car files)))
                                default-directory)))
                       (my/vc-jj--revision-info rev1)))))
      (prog1 (funcall orig-fn files rev1 rev2 buffer async)
        (when-let* ((info)
                    (buf (get-buffer (or buffer "*vc-diff*"))))
          (with-current-buffer buf
            (when (derived-mode-p 'diff-mode)
              (setq-local my/vc-jj-diff-syntax-revisions
                          (my/vc-jj--syntax-revisions info))))))))

  ;; Innermost, so that it sees the revisions after
  ;; `my/vc-jj-diff-fix-merge-commits' has replaced nil ones.
  (advice-add 'vc-jj-diff :around #'my/vc-jj-diff-record-syntax-revisions
              '((depth . 100)))

  (defun my/vc-jj-diff-syntax-fontify-hunk (orig-fn beg end old)
    "Advice for `diff-syntax-fontify-hunk' using `my/vc-jj-diff-syntax-revisions'.
If that is non-nil, bind `diff-vc-revisions' to it while ORIG-FN runs.
If it has no old revision, highlight the old side (OLD non-nil) from
the hunk text alone."
    (defvar diff-vc-revisions)
    (defvar diff-font-lock-syntax)
    (if-let* ((revisions my/vc-jj-diff-syntax-revisions))
        (let ((diff-vc-revisions revisions)
              (diff-font-lock-syntax (if (and old (null (car revisions)))
                                         'hunk-only
                                       diff-font-lock-syntax)))
          (funcall orig-fn beg end old))
      (funcall orig-fn beg end old)))

  (advice-add 'diff-syntax-fontify-hunk :around
              #'my/vc-jj-diff-syntax-fontify-hunk)

  ;; FIXME: Upstream bug in vc-jj--deduce-state-from-diff-types (vc-jj 0.5).
  ;; https://codeberg.org/emacs-jj-vc/vc-jj.el
  ;;
  ;; Its cond has no clause for a "jj diff --types" string whose before
  ;; character is "C", so a conflict resolved in the working copy ("CF",
  ;; "CL", "CG") signals an error instead of returning a state. vc-jj-state
  ;; has no condition-case, so this breaks find-file in any repo holding a
  ;; resolved conflict - including any megamerge where two parents touched
  ;; the same file and the merge was resolved in @.
  (defun my/vc-jj-resolved-conflict-state (diff-types)
    "Return `edited' if DIFF-TYPES shows a conflict resolved in the working copy.
DIFF-TYPES is the two-character type string from \"jj diff --types\".
Return nil for every other input so the advised function handles it."
    (declare (side-effect-free t))
    (and diff-types
         (eq ?C (aref diff-types 0))
         (memq (aref diff-types 1) '(?F ?L ?G))
         'edited))

  (advice-add 'vc-jj--deduce-state-from-diff-types :before-until
              #'my/vc-jj-resolved-conflict-state)

  (defun my/vc-jj-revision-completion-table/with-limit (files)
    "Return a completion table for existing revisions of FILES."
    (let* ((log
            (vc-jj--process-lines files "log" "-r" "mine() & trunk()..@" "--no-graph"
                   "-T" "pad_end(6, self.change_id().shortest(3)) ++ \"\\0\" ++ self.description().first_line() ++ \"\\n\"" "--"))
           (revision-descriptions (make-hash-table :test 'equal))
           (revision-ids '()))

      (dolist (line log)
        (let* ((line-parts (string-split line "\0"))
               (changeid (cl-first line-parts))
               (desc (cl-second line-parts)))
          (push (list changeid desc) revision-ids)
          (puthash changeid desc revision-descriptions)))
      
      (let* ((annotate #'(lambda (id)
                           (format " %s"
                                   (propertize (gethash id revision-descriptions)
                                               'face 'completions-annotations)))))
        (lambda (string pred action)
          (if (eq action 'metadata)
              `(metadata . ((display-sort-function . ,#'identity)
                            (annotation-function . ,annotate)))
            (complete-with-action action revision-ids string pred))))))

  (advice-add 'vc-jj-revision-completion-table :override #'my/vc-jj-revision-completion-table/with-limit)

  (defun my/vc-jj-read-revision (&optional prompt)
    "Read a jj revision with completion."
    (completing-read (or prompt "Revision: ")
                     (my/vc-jj-revision-completion-table/with-limit nil)))

  (defun my/vc-jj-double-universal-arg-p ()
    "Return non-nil if current-prefix-arg is C-u C-u (16)."
    (equal current-prefix-arg '(16)))

  (defun my/vc-jj-diff-revision-advice (orig-fn &rest args)
    "Advice for vc-diff: C-u C-u prompts for revision, diffs contextual fileset."
    (if (and (my/vc-jj-double-universal-arg-p)
             (eq (vc-responsible-backend default-directory) 'JJ))
        (let* ((rev (my/vc-jj-read-revision "Diff revision: "))
               (fileset (vc-deduce-fileset t))
               (current-prefix-arg nil))
          (vc-diff-internal nil fileset rev rev))
      (apply orig-fn args)))

  (defun my/vc-jj-root-diff-revision-advice (orig-fn &rest args)
    "Advice for vc-root-diff: C-u C-u prompts for revision, diffs repo root."
    (if (and (my/vc-jj-double-universal-arg-p)
             (eq (vc-responsible-backend default-directory) 'JJ))
        (let* ((rev (my/vc-jj-read-revision "Diff revision: "))
               (rootdir (vc-call-backend 'JJ 'root default-directory))
               (default-directory rootdir)
               (current-prefix-arg nil))
          (vc-diff-internal nil (list 'JJ (list rootdir)) rev rev))
      (apply orig-fn args)))

  (advice-add 'vc-diff :around #'my/vc-jj-diff-revision-advice)
  (advice-add 'vc-root-diff :around #'my/vc-jj-root-diff-revision-advice))

(use-package! my-vc-jj-interdiff
  :commands my/vc-jj-bookmark-interdiff
  :init
  (map! :map vc-prefix-map "b =" #'my/vc-jj-bookmark-interdiff))

;; lib/my-jj-squash.el
(use-package! my-jj-squash
  :commands my/jj-squash-diff
  :init
  (map! :after diff-mode
        :map diff-mode-map
        :localleader
        :desc "Squash into jj change" "s" #'my/jj-squash-diff))

(use-package! majutsu
  :commands (majutsu majutsu-log)
  :init
  (map!
   :leader
   :desc "Jujutsu status"
   "g j" #'majutsu))

(use-package! jj-mode
  :disabled
  :bind
  (:map jj-mode-map
        ("k" . #'jj-goto-prev-changeset)
        ("j" . #'jj-goto-next-changeset)
        ("d" . #'jj-diff)
        ("D" . #'jj-describe))
  :config
  (map!
   (:leader
    :desc "Jujutsu log"
    "g j" #'jj-log)

   (:map jj-mode-map
         "SPC" doom-leader-map
         "C-w" evil-window-map))

  (after! evil
    (evil-set-initial-state 'jj-mode 'emacs))

  ;; (set-popup-rule! '(derived-mode . jj-mode) :ttl nil :side 'right :vslot 0 :slot 0 :select t)
  (when (modulep! :ui popup)
    (set-popup-rule! '(derived-mode . jj-mode) :ignore t)))

(with-eval-after-load 'git-link
  (setopt git-link-consider-ssh-config t))

(use-package! frame-project-dedicate
  :if (display-graphic-p)
  :config
  (map!
   :desc "Switch project frame"
   "s-;" #'frame-project-dedicate-switch
   "s-`" #'frame-project-dedicate-switch

   :leader

   :desc "Adopt buffer"
   "p B" #'frame-project-dedicate-set-honorary-project

   :desc "Switch project frame"
   ";" #'frame-project-dedicate-switch)
  (frame-project-dedicate-mode))

;;;
;;; BETTER WINDOW SIZE PRESERVATION
;;;

(add-to-list 'window-persistent-parameters '(my/window-preserved-size-any-buffer . writable))

(defun my/window-preserve-size-any-buffer (&optional window horizontal preserve)
  "Preserve height of window WINDOW.
WINDOW must be a live window and defaults to the selected one.
Optional argument HORIZONTAL non-nil means preserve the width of
WINDOW.

PRESERVE t means to preserve the current height/width of WINDOW's
body in frame and window resizing operations whenever possible.
The height/width of WINDOW will change only if Emacs has no other
choice.  Resizing a window whose height/width is preserved never
throws an error.

PRESERVE nil means to stop preserving the height/width of WINDOW,
lifting the respective restraint induced by a previous call of
`window-preserve-size' for WINDOW.  Calling `enlarge-window',
`shrink-window', `split-window' or `fit-window-to-buffer' with
WINDOW as argument also removes the respective restraint.

Other values of PRESERVE are reserved for future use."
  (setq window (window-normalize-window window t))
  (let ((p (my/window-preserve-size-orig window horizontal preserve)))
    (set-window-parameter window 'my/window-preserved-size-any-buffer (cdr p))))

(defun my/set-window-preserve-size-any-buffer-data (window data)
  (setq window (window-normalize-window window t))
  (when (equal 3 (length data)) (setq data (cdr data)))
  (set-window-parameter window 'my/window-preserved-size-any-buffer data))

(defun my/window-stop-preserve-size-any-buffer (&optional window _horizontal _preserve)
  "just stop it ok"
  (setq window (window-normalize-window window t))
  (set-window-parameter window 'my/window-preserved-size-any-buffer nil))

(unless (fboundp 'my/window-preserve-size-orig)
  (defalias 'my/window-preserve-size-orig (symbol-function 'window-preserve-size)))

(defun my/window-preserve-size-with-sync (oldfun &optional window horizontal preserve)
  (let ((data (funcall oldfun window horizontal preserve)))
    (my/set-window-preserve-size-any-buffer-data window data)))

(advice-add 'window-preserve-size :around #'my/window-preserve-size-with-sync)

(defun my/window-buffer-change-preserve-size-new-buffer (&optional _frame)
  (let* ((window (selected-window))
         (data (window-parameter window 'my/window-preserved-size-any-buffer)))
    (when (and data (not (equal data '(nil nil))))
      (set-window-parameter window 'window-preserved-size (cons (current-buffer) data)))))

(add-hook 'window-buffer-change-functions #'my/window-buffer-change-preserve-size-new-buffer)

;; (defun fix-terminal-window ()
;;   (interactive)
;;   (display-buffer-in-side-window  (current-buffer) '((side . right)))
;;   ())

;;;
;;; FUNCTIONS
;;;

(defun my/switch-buffer (buffers)
  (let* ((items (mapcar #'buffer-name buffers))
         ;; (histbufs (seq-intersection buffer-name-history buffer-names))
         ;; (items (seq-uniq (append histbufs buffer-names)))
         (buffer (consult--read items
                                :state (consult--buffer-state)
                                :category 'buffer
                                :require-match (confirm-nonexistent-file-or-buffer)
                                :prompt "Switch to buffer: "
                                :history 'buffer-name-history
                                ;; :default (car items)
                                ;; :sort nil
                                )))
    ;; When the buffer does not belong to a source,
    ;; create a new buffer with the name.
    (funcall consult--buffer-display buffer)))

(defun my/vertico-switch-buffer-closest-cliques ()
  (interactive)
  (my/switch-buffer (clique-current-buffer-friends :having 'workspace)))

;; (defun my/switch-term ()
;;   (interactive)
;;   (my/switch-buffer (clique-current-buffer-friends :having '(workspace term))))

(defun my/window-undedicate (&optional win)
  (interactive)
  (set-window-dedicated-p win nil))

(defun my/reset-workspace ()
  (interactive)
  (let ((dir default-directory))
    (unless (magit-toplevel dir)
      (user-error "%s is not a magit repository" dir))
    (magit-status-setup-buffer dir)
    (thread-last
      (clique-current-buffer-friends :having '(tabproject file))
      (seq-filter #'buffer-live-p)
      (seq-do #'kill-buffer))))

(defun my/kill-project-buffers (project &optional interactive)
  "Kill buffers for the specified PROJECT."
  (interactive
   (list (if-let* ((open-projects (doom-open-projects)))
             (completing-read
              "Kill buffers for project: " open-projects
              nil t nil nil
              (if-let* ((project-root (doom-project-root))
                        (project-root (abbreviate-file-name project-root))
                        ((member project-root open-projects)))
                  project-root))
           (message "No projects are open!")
           nil)
         t))
  (when project
    (let ((buffer-list (doom-project-buffer-list project)))
      (require 'dash)
      (setq buffer-list
            (seq-filter #'(lambda (b)
                            (and (buffer-file-name b)
                                 (not (get-buffer-window b))))
                        buffer-list))
      (doom-kill-buffers-fixup-windows buffer-list)
      (doom--message-or-count
       interactive "Killed %d project buffers"
       (- (length buffer-list)
          (length (cl-remove-if-not #'buffer-live-p buffer-list)))))))

(map!
 :leader
 (:prefix "p"
  :desc "Kill project buffers"
  "k" #'my/kill-project-buffers))

(defun my/select-main-window ()
  (interactive)
  (if-let* ((w (window-main-window)))
      (progn
        (evil-force-normal-state)
        (prog1
            (select-window w)
          (evil-force-normal-state)))
    (user-error "No candidate windows")))

(defun my/reveal-in-finder ()
  "Reveal the file visited by the current buffer in the macOS Finder."
  (interactive)
  (if-let* ((file (buffer-file-name)))
      (if (file-remote-p file)
          (user-error "Cannot reveal a remote file in Finder")
        (call-process "open" nil 0 nil "-R" file))
    (user-error "Buffer is not visiting a file")))

(defun my/shorten-absolute-paths-in-buffer (&optional from-pos to-pos)
  "Shorten displayed absolute file paths in the current buffer.
Paths are displayed relative to `default-directory`.
The actual buffer content (the absolute path) remains unchanged."
  (interactive)
  (require 'rx) ; Ensure rx is available
  (let ((base-dir default-directory)
        (from-pos (or from-pos (point-min)))
        (path-regex
         (if (eq system-type 'windows-nt)
             ;; Windows path regex using rx
             (rx word-boundary
                 (char alpha) ":" "\\"
                 (one-or-more (not (char space cntrl ?< ?> ?\" ?| ?? ?* ?:)))
                 (zero-or-more
                  (group "\\"
                         (zero-or-more (not (char space cntrl ?< ?> ?\" ?| ?? ?* ?:)))))
                 word-boundary)
           ;; Unix-like path regex using rx
           (rx "/" (one-or-more (not (char space cntrl ?: ?< ?> ?\" ?\( ?\) ?| ?\' ?? ?* ?\;)))
               (zero-or-more (group "/" (zero-or-more
                                         (not (char space cntrl ?: ?< ?> ?\" ?\( ?\) ?| ?\' ?? ?* ?\;)))))))))
    (save-excursion
      (goto-char from-pos)
      (beginning-of-line)
      (while (re-search-forward path-regex to-pos t)
        (let* ((abs-path (match-string 0))
               (start (match-beginning 0))
               (end (match-end 0)))
          (when (and abs-path
                     (file-name-absolute-p abs-path)
                     (file-exists-p abs-path))
            (let ((rel-path (file-relative-name abs-path base-dir)))
              (when (< (length rel-path) (length abs-path))
                (with-silent-modifications
                  (put-text-property start end 'display rel-path))))))))))

(map!
 :g "C-<escape>" #'my/select-main-window

 (:when (featurep :system 'macos)
   :g "s-k" #'kill-current-buffer
   (:leader
    :desc "Reveal in Finder" "f v" #'my/reveal-in-finder))

 :map evil-window-map
 ("<f6>" #'my/select-main-window))

(after! compile
  (add-to-list 'compilation-environment "TERM=tmux-256color")
  (setopt compilation-max-output-line-length nil)

  (require 'ansi-color)

  (defun my/compilation-setup ()
    (setq-local compilation-scroll-output t)
    (setq-local scroll-conservatively most-positive-fixnum)
    (setq-local scroll-margin 0))
  (add-hook 'compilation-mode-hook #'my/compilation-setup))

;; Here are some additional functions/macros that could help you configure Doom:
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.

;; (use-package! flow-js2-mode)
;; (use-package! window-purpose)


(use-package! literate-calc-mode
  :disabled)

;; eagar-load vterm to load my mappings below
(use-package! vterm
  :disabled
  :config
  (setopt vterm-shell "/bin/zsh --login"))

(defun my/window-resize-to (window size &optional horizontal ignore pixelwise)
  (setq window (window-normalize-window window))
  (let* ((delta (- size (window-size window horizontal pixelwise))))
    (when (not (equal delta 0))
      (window-resize window delta horizontal ignore pixelwise))))

(defun my/window-resize-body-to (window body &optional horizontal ignore pixelwise)
  (setq window (window-normalize-window window))
  (let* ((current (if horizontal (window-body-width window pixelwise) (window-body-height window pixelwise)))
         (delta (- body current)))
    (when (not (equal delta 0))
      (window-resize window delta horizontal ignore pixelwise))))

(defun my/resize-any-buffer-size-preserved-window (&optional window)
  (setq window (window-normalize-window window))
  (let* ((dims (window-parameter window 'my/window-preserved-size-any-buffer)))
    (when dims
      (cl-destructuring-bind (h v) dims
        (when h
          (my/window-resize-to window h t nil t)
          (window-preserve-size window t t))
        (when v
          (my/window-resize-to window v nil nil t)
          (window-preserve-size window nil t))))))

(defun my/resize-any-buffer-size-preserved-windows (frame-or-window)
  (when (equal frame-or-window 'frame)
    (dolist (window (window-list nil 'never-minibuf))
      (my/resize-any-buffer-size-preserved-window window))))

(defun my/window-resize-standard-width (&optional window)
  "Sets WINDOW, which will be the selected window if nil, to the standard width"
  (interactive)
  (my/window-resize-body-to window 101 t))

(defun my/workspace-list-last-first ()
  (let ((ws (+workspace-list))
        (last +workspace--last))
    (if last
        (cons last (remove last ws))
      ws)))

(defun my/workspace/switch-to (index)
  "Switch to a workspace at a given INDEX. A negative number will start from the
end of the workspace list."
  (interactive
   (list (or current-prefix-arg
             (if (modulep! :completion ivy)
                 (ivy-read "Switch to workspace: "
                           (+workspace-list-names)
                           :caller #'+workspace/switch-to
                           :preselect +workspace--last)
               (completing-read "Switch to workspace: "
                                (+workspace-list-names)
                                nil nil nil nil
                                +workspace--last)))))
  (when (and (stringp index)
             (string-match-p "^[0-9]+$" index))
    (setq index (string-to-number index)))
  (condition-case-unless-debug ex
      (let ((names (+workspace-list-names))
            (old-name (+workspace-current-name)))
        (cond ((numberp index)
               (let ((dest (nth index names)))
                 (unless dest
                   (error "No workspace at #%s" (1+ index)))
                 (+workspace-switch dest)))
              ((stringp index)
               (+workspace-switch index t))
              (t
               (error "Not a valid index: %s" index)))
        (unless (called-interactively-p 'interactive)
          (if (equal (+workspace-current-name) old-name)
              (+workspace-message (format "Already in %s" old-name) 'warn)
            (+workspace/display))))
    ('error (+workspace-error (cadr ex) t))))

(with-eval-after-load 'completion-preview
  (let ((map completion-preview-active-mode-map))
    ;; (keymap-set map "C-i" #'completion-preview-insert)
    ;; (keymap-set map "M-i" #'completion-preview-complete)
    (keymap-set map "<up>" #'completion-preview-prev-candidate)
    (keymap-set map "<down>" #'completion-preview-next-candidate))

  ;; not quite good enough for now, going back to company
  (global-completion-preview-mode 0))

(after! compile
  ;; typescript project build support
  (setf compilation-error-regexp-alist-alist
        (assq-delete-all 'my-typescript-build compilation-error-regexp-alist-alist))
  (add-to-list 'compilation-error-regexp-alist-alist
               `(my-typescript-build
                 ,(rx (seq bol (submatch (+ (not (any ?: space)))) ":" (submatch (+ digit)) ":" (submatch (+ digit)) (+ space) "-" (+ space) "error"))
                 1 2 3))
  (add-to-list 'compilation-error-regexp-alist 'my-typescript-build))

(after! ediff
  ;; ediff uses switch-to-buffer all over the place so really doesn't work
  ;; with switch-to-buffer-obey-display-actions. here we advise all ediff commands
  ;; to override the option to nil for the duration.

  (defun my/inhibit-switch-to-buffer-display-actions (orig-fun &rest args)
    (let ((switch-to-buffer-obey-display-actions nil))
      (apply orig-fun args)))

  (mapatoms
   (lambda (sym)
     (when (and (commandp sym)
                (let ((sn (symbol-name sym)))
                  (or (equal "ediff" sn)
                      (string-prefix-p "ediff-" sn))))
       (advice-add sym :around #'my/inhibit-switch-to-buffer-display-actions)))))

(after! elisp-mode
  ;; Emacs 31: use code analysis to fontify symbols by their actual role.
  ;; See Info node `(emacs) Semantic Font Lock'.
  (setopt elisp-fontify-semantically t)

  (defun my/eval-print-last-sexp-pp-advice (orig-fun &rest args)
    (let ((result (apply orig-fun args)))
      (if (not (equal result 'nil))
          (pp result)
        result)))
  (advice-add 'eval-print-last-sexp :around #'my/eval-print-last-sexp-pp-advice))

(after! persp-mode
  (setq persp-add-buffer-on-after-change-major-mode 'free)

  (persp-def-buffer-save/load
   :mode 'vterm-mode :tag-symbol 'def-vterm-buffer
   :save-vars '(major-mode default-directory))

  (add-hook 'persp-activated-functions #'my/resize-any-buffer-size-preserved-windows)

  (defun my/persp-add-current-buffer ()
    (persp-add-buffer (current-buffer) (get-current-persp) nil nil))

  (after! deadgrep
    (add-hook! deadgrep-mode #'my/persp-add-current-buffer))

  (map!
   :leader
   :desc "Switch workspace"
   ";" #'my/workspace/switch-to
   :desc "Switch to last workspace"
   "M-;" #'+workspace/other
   ))

(after! compile

  ;; create a new comint-derived major mode for compilation buffers that
  ;; sets read-only mode, word wrap mode, and forces evil normal state
  (define-derived-mode my/compilation-mode comint-mode "Compilation"
    "Major mode for compilation buffers."
    (setq-local truncate-lines nil)
    (setq-local word-wrap t)
    ;; (+word-wrap-mode 1)
    ;; turns out that setting read-only-mode is what stops regexes from working
    (read-only-mode 1)
    (evil-normal-state))

  ;; always use comint for compilation otherwise my error regexes don't work
  (defun my/compilation-start-args-advice (args)
    (cl-destructuring-bind (command &optional mode &rest r) args
      (if (not mode)
          (append (list command t) r)
        args)))
  ;; (advice-add 'compilation-start :filter-args #'my/compilation-start-args-advice)
  ;; i'm not sure this is good, so here's a snippet to disable it
  ;; (advice-remove 'compilation-start #'my/compilation-start-args-advice)

  (when (modulep! :ui popup)
    (set-popup-rule!
      (rx string-start "*compilation*")
      :side 'right :width 101 :vslot 0 :slot 1 :height 0.5
      :select t :quit nil :ttl 0)))

(after! evil
  (use-package! evil-textobj-tree-sitter :ensure t)

  ;; enable evil in minibuffer
  (setopt evil-want-minibuffer t)

  ;; `evil-local-mode' sets these two buffer-locally for minibuffers, but
  ;; `minibuffer-mode' runs `kill-all-local-variables' on every minibuffer entry.
  ;; Up to Emacs 30 `define-globalized-minor-mode' disabled and re-enabled the local
  ;; mode on a major mode change, which restored them; Emacs 31 calls the turn-on
  ;; function directly, so they stay killed and the minibuffer comes up in normal
  ;; state.  Remove once https://github.com/emacs-evil/evil/issues/2034 is fixed.
  (put 'evil-default-state 'permanent-local t)
  (put 'evil-echo-state 'permanent-local t)

  (setf evil-undo-system 'undo-redo)

  (defun my/evil-update-cursor-color-h (_theme)
    "Store the cursor colour of the theme just enabled, for evil to use.
Doom stores it from `doom-load-theme-hook', but by then other
`enable-theme-functions' (e.g. `ghostel--on-theme-change') may have
selected windows, making evil reapply the previous theme's colour to
the `cursor' face, which Doom then reads back.  Running first, also
for the nested (enable-theme \\='user) call, reads the face before that."
    ;; As in `doom-enable-theme-h', avoid buffer-local face remaps.
    (with-temp-buffer
      (+evil-update-cursor-color-h)))

  (add-hook 'enable-theme-functions #'my/evil-update-cursor-color-h -100)

  (defmacro my/define-and-bind-text-object (key sym desc start-regex end-regex)
    (let ((inner-name (make-symbol (concat "my/evil-i-" sym)))
          (outer-name (make-symbol (concat "my/evil-a-" sym))))
      `(progn
         (evil-define-text-object ,inner-name (count &optional beg end type) ,desc
           (evil-select-paren ,start-regex ,end-regex beg end type count nil))
         (evil-define-text-object ,outer-name (count &optional beg end type) ,desc
           (evil-select-paren ,start-regex ,end-regex beg end type count t))
         (define-key evil-inner-text-objects-map ,key (quote ,inner-name))
         (define-key evil-outer-text-objects-map ,key (quote ,outer-name)))))

  (my/define-and-bind-text-object "l" "line" "Line" "^\\s-*" "\\s-*$")

  ;; still doesn't work, but more cleverly this time
  (evil-define-command my/evil-use-blackhole-register ()
    "Use blackhole register for the next command."
    :keep-visual t
    :repeat ignore
    :suppress-operator t
    (interactive)
    (setq evil-this-register "_"))

  ;; (defun my/evil-use-blackhole-register ()
  ;;   (evil-use-register "_"))

  (defun my/scroll-up-a-bit ()
    (interactive)
    (evil-force-normal-state)
    (evil-scroll-line-up 20))

  (defun my/scroll-down-a-bit ()
    (interactive)
    (evil-scroll-line-down 20))

  (map!
   :desc "use blackhole register"
   :n "-" 'my/evil-use-blackhole-register

   :n "g 2" #'duplicate-dwim
   :n "g A" #'find-sibling-file
   :n "g z" #'exchange-point-and-mark

   :desc "ex"
   :n "RET" #'evil-ex

   :n "<prior>" #'my/scroll-up-a-bit
   :n "<next>" #'my/scroll-down-a-bit

   :desc "window"
   :g "<f6>" 'evil-window-map

   (:mode diff-mode
    :desc "Refresh"
    :n "r" #'revert-buffer
    :desc "Refresh"
    :g "s-r" #'revert-buffer)

   (:mode Info-mode
    :n "m" #'Info-menu
    :n "f" #'link-hint-open-link
    :n "C-i" #'Info-history-forward)))

(after! evil-surround
  (add-to-list 'evil-surround-pairs-alist '(?o . ("{|" . "|}"))))

(after! evil-markdown
  ;; don't clobber gj/gk, argh
  (evil-markdown-set-key-theme (remove 'navigation evil-markdown-key-theme)))

(with-eval-after-load 'markdown-mode
  (setopt markdown-regex-italic "\\b\\(?:^\\|[^\\]\\)\\(?1:\\(?2:[*_]\\)\\(?3:[^ \n	\\]\\|[^ \n	*]\\(?:.\\|\n[^\n]\\)*?[^\\ ]\\)\\(?4:\\2\\)\\)"))

(after! evil-textobj-tree-sitter
  (define-key evil-outer-text-objects-map "f" `("function" . ,(evil-textobj-tree-sitter-get-textobj "function.outer")))
  (define-key evil-inner-text-objects-map "f" `("function" . ,(evil-textobj-tree-sitter-get-textobj "function.inner")))

  (let ((id-query '((go-ts-mode . (([(selector_expression) @id
                                     (identifier) @id
                                     (type_identifier) @id
                                     (nil) @id
                                     (field_declaration name: (_) @id)
                                     (field_declaration type: (_) @id)])))
                    (typescript-ts-mode . (([(member_expression) (identifier)] @id))))))
    (define-key evil-outer-text-objects-map "d" `("iDentifier" . ,(evil-textobj-tree-sitter-get-textobj "id" id-query)))
    (define-key evil-inner-text-objects-map "d" `("iDentifier" . ,(evil-textobj-tree-sitter-get-textobj "id" id-query))))

  (let ((query '((go-ts-mode . (([((keyed_element (_) @keyed))
                                  (((keyed_element (_) ":" (_) @keyed)))])))
                 (tsx-ts-mode . (([(pair key: (_) @keyed)
                                   (pair value: (_) @keyed)]))))))
    (define-key evil-outer-text-objects-map "k" `("keyed" . ,(evil-textobj-tree-sitter-get-textobj "keyed" query)))
    (define-key evil-inner-text-objects-map "k" `("keyed" . ,(evil-textobj-tree-sitter-get-textobj "keyed" query)))))

(after! window-purpose
  (add-to-list 'window-persistent-parameters '(purpose-dedicated . writable))

  (purpose-mode)
  (require 'window-purpose-x)
  (purpose-x-kill-setup)
  ;; (purpose-x-magit-single-off)
  (add-to-list 'purpose-user-mode-purposes '(vterm-mode . terminal))
  (add-to-list 'purpose-user-mode-purposes '(deadgrep-mode . search))
  (purpose-compile-user-configuration)

  (setq persp-window-state-put-function
        #'(lambda (pwc &optional frame rwin)
            (when (or rwin (setq rwin (frame-root-window
                                       (or frame (selected-frame)))))
              (when (fboundp 'window-state-put)
                (window-state-put pwc rwin 'safe)))))

  (defun my/vertico-switch-workspace-buffer-with-purpose ()
    "Switch to another buffer in the same workspace.

Use consult narrowing with another workspace number to open a buffer from that workspace
 BUG but it opens it in the current workspace (ivy also does this, but who cares)"
    (interactive)
    (when-let* ((purpose (purpose-buffer-purpose (current-buffer)))
                (ws-buffers (+workspace-buffer-list (+workspace-current)))
                (buffers
                 (seq-filter
                  (lambda (b) (eq purpose
                                  (purpose-buffer-purpose b)))
                  ws-buffers))
                (items (mapcar #'buffer-name buffers))
                (buffer (consult--read items
                                       :state (consult--buffer-state)
                                       :category 'buffer
                                       :require-match
                                       (confirm-nonexistent-file-or-buffer)
                                       :prompt (format "Switch to buffer (%s:%s): "
                                                       (+workspace-current-name) purpose)
                                       :history 'consult--buffer-history
                                       :default (cdr (seq-intersection consult--buffer-history items))
                                       :sort nil)))
      ;; When the buffer does not belong to a source,
      ;; create a new buffer with the name.
      (funcall consult--buffer-display buffer)))

  (defun my/ivy-switch-buffer-with-purpose (workspace other)
    (let* ((current (not other))
           (purpose (purpose-buffer-purpose (current-buffer)))
           (make-filter (lambda (f)
                          (lambda (b)
                            (let ((buffer (car b)))
                              (when (stringp buffer)
                                (setq buffer (get-buffer buffer)))
                              (and
                               (funcall f b)
                               (eq purpose (purpose-buffer-purpose buffer)))))))
           prompt action filter update unwind)
      (cond ((and workspace current)
             (setq prompt (format "Switch to workspace %s buffer: " purpose)
                   action #'ivy--switch-buffer-action
                   filter (funcall make-filter #'+ivy--is-workspace-other-buffer-p)))
            (workspace
             (setq prompt (format "Switch to workspace %s buffer in other window: " purpose)
                   action #'ivy--switch-buffer-other-window-action
                   filter (funcall make-filter #'+ivy--is-workspace-buffer-p)))
            (current
             (setq prompt (format "Switch to %s buffer: " purpose)
                   action #'ivy--switch-buffer-action))
            ((setq prompt (format "Switch to %s buffer in other window: " purpose)
                   action #'ivy--switch-buffer-other-window-action)))
      (when +ivy-buffer-preview
        (cond ((not (and ivy-use-virtual-buffers
                         (eq +ivy-buffer-preview 'everything)))
               (setq update #'+ivy--switch-buffer-preview
                     unwind #'+ivy--switch-buffer-unwind))
              ((setq update #'+ivy--switch-buffer-preview-all
                     unwind #'+ivy--switch-buffer-unwind))))
      (ivy-read prompt 'internal-complete-buffer
                :action action
                :predicate filter
                :update-fn update
                :unwind unwind
                :preselect (buffer-name (other-buffer (current-buffer)))
                :matcher #'ivy--switch-buffer-matcher
                :keymap ivy-switch-buffer-map
                ;; NOTE A clever disguise, needed for virtual buffers.
                :caller #'ivy-switch-buffer)))

  (defun my/current-workspace-buffers-purpose-source (purpose)
    `(:name ,(+workspace-current-name)
      :state    #'consult--buffer-state
      :items ,(lambda ()
                (when-let* ((ws-buffers (+workspace-buffer-list (+workspace-current)))
                            (buffers
                             (seq-filter
                              (lambda (b) (eq purpose
                                              (purpose-buffer-purpose b)))
                              ws-buffers))))
                (mapcar #'buffer-name buffers))))

  (defun my/ivy-switch-workspace-buffer-with-purpose (&optional arg)
    "Switch to another buffer within the current workspace, with the same purpose as the current buffer.

If ARG (universal argument), open selection in other-window."
    (interactive "P")
    (my/ivy-switch-buffer-with-purpose t arg))

  (map!
   :leader

   (:when (modulep! :completion ivy)
    (:after ivy
     :desc "Switch workspace purpose buffer"
     "," #'my/ivy-switch-workspace-buffer-with-purpose

     (:prefix "b"
      :desc "Switch workspace purpose buffer"
      "b" #'my/ivy-switch-workspace-buffer-with-purpose
      :desc "Switch workspace buffer"
      "w" #'persp-switch-to-buffer)))

   (:when (modulep! :completion vertico)
    (:after vertico
     :desc "Switch workspace purpose buffer"
     "," #'my/vertico-switch-workspace-buffer-with-purpose
     ))

   (:prefix "b"
    :after my-buffer-mgmt
    :desc "Kill other workspace buffers of purpose"
    "K" #'my/kill-other-workspace-buffers-of-purpose)

   (:prefix "w"
    (:prefix (";" . "purpose")
     :desc "Dedicate window to purpose"
     "p" #'purpose-toggle-window-purpose-dedicated
     :desc "Dedicate window to buffer"
     "b" #'purpose-toggle-window-buffer-dedicated))))

(after! deadgrep
  (setq deadgrep-display-buffer-function #'display-buffer))

(after! switch-to-buffer-history
  (switch-to-buffer-history-mode 1))

(after! project
  (defun my/project-try-vc-without-home (dir)
    (not (equal (file-truename dir) (file-truename "~/"))))

  ;; TODO: more general way of ignoring home when finding project
  (advice-add 'project-try-vc :before-while #'my/project-try-vc-without-home))

(after! projectile
  (setf projectile-enable-caching t)
  (setf projectile-file-exists-local-cache-expire (* 5 60))

  (setf projectile-project-root-files-bottom-up
        '(".git" ".hg" ".fslckout" "_FOSSIL_" ".bzr" "_darcs" ".pijul" ".sl" ".jj"))

  (after! subproject
    (add-to-list 'project-find-functions #'subproject-find))
  (add-to-list 'projectile-ignored-projects "~/"))

(after! whitespace
  (map!
   :leader
   :desc "Toggle showing whitespace characters"
   "t W" #'whitespace-mode))


(after! vterm
  (setopt vterm-max-scrollback 50000)

  (add-to-list 'vterm-eval-cmds '("find-file" find-file-other-window))
  (add-hook! vterm-mode #'my/window-undedicate)

  (advice-add 'vterm-mode :around #'my/export-term-session-id)

  (progn
    ;; try to fix the prompt tracking in non-shell buffers
    (defun my/vterm-local-var-setup () 
      (defvar-local my/vterm-in-command-buffer t))

    (add-hook! vterm-mode #'my/vterm-local-var-setup)

    (defun my/vterm-cursor-in-command-buffer-p/can-ignore (fn &rest args)
      (when my/vterm-in-command-buffer (apply fn args)))

    (advice-add 'vterm-cursor-in-command-buffer-p 
                :around #'my/vterm-cursor-in-command-buffer-p/can-ignore))


  (after! desktop
    (defun my/set-vterm-desktop-save-function ()
      (setq-local desktop-save-buffer #'my/vterm-save-desktop-buffer))

    (defun my/vterm-save-desktop-buffer (_desktop-dirname)
      `((default-directory . ,default-directory)
        (my/term-session-id . ,(bound-and-true-p my/term-session-id))))

    (defun my/vterm-restore-desktop-buffer (_file-name buffer-name misc)
      (let ((default-directory (alist-get 'default-directory misc))
            (my/override-term-session-id (alist-get 'my/term-session-id misc)))
        (vterm buffer-name)))

    (add-hook 'vterm-mode-hook #'my/set-vterm-desktop-save-function)
    (add-to-list 'desktop-buffer-mode-handlers
                 '(vterm-mode . my/vterm-restore-desktop-buffer)))

  (defun my/project-vterm ()
    "Open a vterm in the current project."
    (interactive)
    (my/project-vterm-named ""))

  (defun my/vterm-buffer-name (project &optional name)
    (let* ((suffix (if (and name (length> name 0)) (format " %s" name) ""))
           (pn (doom-project-name (project-root project))))
      (format "*vterm %s%s*" pn suffix)))

  (defun my/project-vterm-named (arg)
    "Open a vterm in the current project with a particular name."
    (interactive "MTerminal name: ")
    (let ((vterm-buffer-name (my/vterm-buffer-name (project-current) arg)))
      (vterm)))

  (defun my/rename-vterm-buffer (arg)
    "Rename a vterm buffer to a nice pattern"
    (interactive "MNew name: ")
    (when (not (eq major-mode 'vterm-mode)) (error "not a vterm buffer"))
    (let ((name arg))
      (rename-buffer (my/vterm-buffer-name (project-current) name))))

  (defun my/set-vterm-width ()
    (interactive)
    (my/window-resize-standard-width)
    (my/window-preserve-size-any-buffer nil t t))

  (defun my/vterm-send-c-w ()
    (interactive)
    (vterm-send-key "C-w"))

  (defun my/vterm-send-c-x ()
    (interactive)
    (vterm-send-key "C-x"))

  (map!
   :unless (modulep! :ui workspaces)
   (:leader
    :desc "Open project vterm"
    "o t" #'my/project-vterm)

   :map vterm-mode-map

   :desc "New vterm"
   "C-c n" #'my/project-vterm-named

   :desc "Send Esc"
   :i    "<escape>" #'vterm-send-escape
   :desc "Send Esc"
   :i "C-c C-e" #'vterm-send-escape

   :desc "Normal state"
   "C-c <escape>" #'evil-force-normal-state

   :desc "Find URL"
   "C-c l" #'link-hint-open-link

   :desc "Send C-x"
   :i "C-c C-x" #'my/vterm-send-c-x

   :desc "Go to previous prompt"
   :i "C-c C-p" #'vterm-previous-prompt
   :desc "Go to next prompt"
   :i "C-c C-n" #'vterm-next-prompt

   :desc "Scroll up"
   :i "<prior>" #'my/scroll-up-a-bit
   :desc "Scroll down"
   :i "<next>" #'my/scroll-down-a-bit

   :desc "Send C-w"
   :i "C-c C-w" #'my/vterm-send-c-w
   :desc "window"
   :i "C-c w" 'evil-window-map
   :desc "window"
   :i "C-w" 'evil-window-map

   :desc "Switch buffer"
   :i "C-c ," #'switch-to-buffer

   :desc "Rename buffer"
   "C-c r" #'my/rename-vterm-buffer

   :desc "Clear"
   :i "C-c C-l" #'vterm-clear-scrollback

   :desc "Set standard width"
   "C-c s" #'my/set-vterm-width)

  (defun my/vterm-reenable-mode-line ()
    (hide-mode-line-mode -1)
    (when (fboundp 'doom-modeline-mode)
      (doom-modeline-mode))
    (+word-wrap-mode -1))

  (add-hook! vterm-mode :append #'my/vterm-reenable-mode-line)

  (after! consult
    (setf my/consult-source-vterm-buffer
          `(:name     "vterm Buffer"
            :narrow   ?t
            :default t
            :category buffer
            :face     consult-buffer
            :history  buffer-name-history
            :state    ,#'consult--buffer-state
            :items
            ,(lambda () (consult--buffer-query :sort 'visibility
                                               :as #'buffer-name
                                               :mode 'vterm-mode
                                               :predicate
                                               (lambda (buf)
                                                 (seq-find #'(lambda (pb) (eq (car pb) buf))
                                                           (window-prev-buffers)))))))

    (defun my/consult-term-buffer ()
      (interactive)
      (consult-buffer `(my/consult-source-vterm-buffer ,@consult-buffer-sources)))

    (map!
     :map vterm-mode-map

     :desc "Switch buffer"
     :i "C-c ," #'my/consult-term-buffer)))

;; (require 'gterm nil t)
(with-eval-after-load 'gterm

  (defun my/gterm-send-C-w ()
    (interactive)
    (when-let* (((and gterm--terminal gterm--process gterm--alive))
                (encoded (gterm--send-key gterm--terminal 'key-w 2)))
      (process-send-string gterm--process encoded)))

  (defun my/pop-closest-gterm ()
    (interactive)
    (let* ((buf
            (cl-labels ((gtermp (buf)
                          (buffer-match-p '(derived-mode . gterm-mode) buf))
                        (gterm-project-p (project buf)
                          (and (gtermp buf)
                               (when-let* ((p (buffer-local-value 'gterm-project buf)))
                                 (equal (project-root project)
                                        (project-root p))))))
              (or (seq-find #'gtermp (seq-map #'window-buffer (window-list)))
                  (let* ((project (or (and (fboundp 'frame-project-dedicate--get-frame-project)
                                           (frame-project-dedicate--get-frame-project (selected-frame)))
                                      (project-current))))
                    (car (match-buffers (apply-partially #'gterm-project-p project))))
                  (my/project-gterm)))))

      (unless (eq buf (current-buffer))
        (pop-to-buffer buf))))

  (defun my/switch-window-gterm ()
    (interactive)
    (let* ((cbuf (current-buffer))
           (project-root (when-let* ((p (project-current))) (project-root p))))
      (cl-flet* ((matchp (b) (buffer-match-p
                              `(and (derived-mode . gterm-mode)
                                    ,(lambda (b)
                                       (and (not (eq b cbuf))
                                            (equal project-root
                                                   (when-let*
                                                       ((p (buffer-local-value
                                                            'gterm-project
                                                            b)))
                                                     (project-root p))))))
                              b))
                 (wmatchp (b) (matchp (car b)))
                 (wmatchanyp (bb) (let ((b (car bb)))
                                    (when (buffer-match-p '(derived-mode . gterm-mode) b)
                                      b))))
        (when-let* ((buf (or (when-let* ((l (seq-find #'wmatchp
                                                      (reverse (window-prev-buffers)))))
                               (car l)) 
                             (when-let* ((l (seq-find #'wmatchp (window-next-buffers))))
                               (car l))
                             (when-let* ((l (seq-find #'wmatchanyp
                                                      (reverse (window-prev-buffers)))))
                               (car l))
                             (when-let* ((l (seq-find #'wmatchanyp (window-next-buffers))))
                               (car l))
                             (seq-find #'matchp (buffer-list (selected-frame))))))
          (pop-to-buffer-same-window buf)))))

  (defun my/project-gterm (&optional arg)
    "Open a gterm in the current project."
    (interactive "p")
    (cond
     ((or (null arg) (eq arg 1))
      (my/project-gterm-named))
     ((eq arg 4)
      (if-let* ((project (project-current))
                (root (project-root project)))
          (let* ((default-directory root))
            (my/project-gterm-named))
        (my/project-gterm-named)))
     (t
      (let* ((default-directory (getenv "HOME")))
        (my/project-gterm-named)))))

  (defun my/project-gterm-named (&optional arg)
    "Open a gterm in the current project with a particular name."
    (interactive "MTerminal name: ")
    (gterm :project (or
                     (buffer-local-value 'gterm-project (current-buffer))
                     (project-current))
           :name arg))

  (defun my/rename-gterm-buffer (arg)
    "Rename a gterm buffer to a nice pattern"
    (interactive "MNew name: ")
    (when (not (eq major-mode 'gterm-mode)) (error "not a gterm buffer"))
    (setf gterm-custom-name arg)
    (gterm-update-title))

  (defun my/set-gterm-width ()
    (interactive)
    (my/window-resize-standard-width)
    (my/window-preserve-size-any-buffer nil t t))

  (map!

   :g "C-`" #'my/pop-closest-gterm
   :g "C-~" #'my/project-gterm-named

   (:leader
    :desc "Open project gterm"
    "o t" #'my/project-gterm)
   
   :map gterm-mode-map

   :eni "C-`" #'my/switch-window-gterm
   :eni "C-M-`" #'other-window-backward
   :eni "C-~" #'my/project-gterm-named

   :desc "window"
   :eni "C-w" 'evil-window-map

   :i "C-c C-w" #'my/gterm-send-C-w
   :eni "C-c ," #'switch-to-buffer

   :i "s-v" #'yank

   :desc "New gterm"
   :en "C-c n" #'my/project-gterm-named

   :desc "Rename buffer"
   :eni "C-c r" #'gterm-set-custom-name

   :desc "Find URL"
   :en "C-c l" #'link-hint-open-link)

  (after! consult
    (setf my/consult-source-gterm-buffer
          `(:name     "gterm Buffer"
            :narrow   ?t
            :default t
            :category buffer
            :face     consult-buffer
            :history  buffer-name-history
            :state    ,#'consult--buffer-state
            :items
            ,(lambda () (consult--buffer-query :sort 'visibility
                                               :as #'buffer-name
                                               :mode 'gterm-mode
                                               :predicate
                                               (lambda (buf)
                                                 (seq-find #'(lambda (pb) (eq (car pb) buf))
                                                           (window-prev-buffers)))))))

    (defun my/consult-gterm-buffer ()
      (interactive)
      (consult-buffer `(my/consult-source-gterm-buffer ,@consult-buffer-sources)))

    (map!
     :map gterm-mode-map

     :desc "Switch buffer"
     :i "C-c ," #'my/consult-gterm-buffer))

  (when (modulep! :ui popup)
    (set-popup-rule! '(derived-mode . gterm-mode)
                     :side 'right :width 101 :height 0.5 :vslot 0 :slot 0 :select t :quit nil :ttl nil)))

(use-package ghostel
  :config

  (defvar-local my/ghostel-project nil)
  (defvar-local my/ghostel-custom-name nil)

  (defconst my/ghostel-default-custom-name "main")

  (setopt ghostel-buffer-name-function nil)
  (setopt ghostel-project-buffer-scope 'identity)

  (defun my/ghostel-normalize-custom-name (name)
    "Use the default terminal name when NAME is nil or empty."
    (if (and name (not (string-empty-p name)))
        name
      my/ghostel-default-custom-name))

  (defun my/ghostel-project-root (&optional buffer)
    "Return BUFFER's normalized project root, including after desktop restore."
    (with-current-buffer (or buffer (current-buffer))
      (when-let* ((root (or (alist-get 'project-root ghostel-identity)
                           (and my/ghostel-project
                                (project-root my/ghostel-project)))))
        (ghostel--normalize-root root))))

  (cl-defun my/ghostel-make-buffer-name (&key custom-name project project-root)
    "Make a display name independently of the terminal's identity."
    (or
     (and (or custom-name project project-root)
          (concat ghostel-buffer-name
                  (format "<%s:%s>"
                          (cond (project (project-name project))
                                (project-root
                                 (file-name-nondirectory
                                  (directory-file-name project-root)))
                                (t ":"))
                          (my/ghostel-normalize-custom-name custom-name))))
     ghostel-buffer-name))

  (cl-defun my/ghostel-make-buffer-identity (&key custom-name project project-root)
    "Identify a named terminal by name and optional normalized project root."
    `((kind . term)
      ,@(when-let* ((root (or project-root (and project (project-root project)))))
          `((project-root . ,(ghostel--normalize-root root))))
      (name . ,(my/ghostel-normalize-custom-name custom-name))
      (instance . 1)))

  (cl-defun my/ghostel (&key custom-name project project-root identity)
    (let* ((name (my/ghostel-make-buffer-name
                  :custom-name (or custom-name (alist-get 'name identity))
                  :project project
                  :project-root (or project-root (alist-get 'project-root identity))))
           (identity (or identity
                         (my/ghostel-make-buffer-identity
                          :custom-name custom-name
                          :project project :project-root project-root)))
           (display-action (append display-buffer--same-window-action
                                   '((category . comint))))
           (existing (ghostel--find-buffer-by-identity identity))
           (buffer (or existing
                       (ghostel-create name display-action identity))))
      (when existing
        (unless (buffer-local-value 'ghostel--term existing)
          (user-error "Ghostel buffer %s has no terminal"
                      (buffer-name existing)))
        (pop-to-buffer existing display-action))
      (with-current-buffer buffer
        (setq my/ghostel-custom-name (alist-get 'name identity))
        (when project
          (setq my/ghostel-project project)))
      buffer))

  (defun my/pop-closest-ghostel ()
    (interactive)
    (let* ((buf
            (cl-labels ((ghostelp (buf)
                          (buffer-match-p '(derived-mode . ghostel-mode) buf))
                        (my/ghostel-project-p (project buf)
                          (and project (ghostelp buf)
                               (equal (ghostel--normalize-root (project-root project))
                                      (my/ghostel-project-root buf)))))
              (or (seq-find #'ghostelp (seq-map #'window-buffer (window-list)))
                  (let* ((project (or (and (fboundp 'frame-project-dedicate--get-frame-project)
                                           (frame-project-dedicate--get-frame-project (selected-frame)))
                                      (project-current))))
                    (car (match-buffers (apply-partially #'my/ghostel-project-p project))))
                  (ghostel-project)))))

      (unless (eq buf (current-buffer))
        (pop-to-buffer buf))))

  (defun my/switch-window-ghostel ()
    (interactive)
    (let* ((cbuf (current-buffer))
           (project-root (or (my/ghostel-project-root)
                             (when-let* ((p (project-current)))
                               (ghostel--normalize-root (project-root p))))))
      (cl-flet* ((matchp (b) (buffer-match-p
                              `(and (derived-mode . ghostel-mode)
                                    ,(lambda (b)
                                       (and (not (eq b cbuf))
                                            (equal project-root
                                                   (my/ghostel-project-root b)))))
                              b))
                 (wmatchp (b) (matchp (car b)))
                 (wmatchanyp (bb) (let ((b (car bb)))
                                    (when (buffer-match-p `(and (derived-mode . ghostel-mode)
                                                                ,(lambda (b) (not (eq b cbuf))))
                                                          b)
                                      b))))
        (when-let* ((buf (or (when-let* ((l (seq-find #'wmatchp
                                                      (reverse (window-prev-buffers)))))
                               (car l)) 
                             (when-let* ((l (seq-find #'wmatchp (window-next-buffers))))
                               (car l))
                             (when-let* ((l (seq-find #'wmatchanyp
                                                      (reverse (window-prev-buffers)))))
                               (car l))
                             (when-let* ((l (seq-find #'wmatchanyp (window-next-buffers))))
                               (car l))
                             (seq-find #'matchp (buffer-list (selected-frame))))))
          (pop-to-buffer-same-window buf)))))

  (defun my/project-ghostel (&optional arg)
    "Open a ghostel in the current project."
    (interactive "p")
    (cond
     ((or (null arg) (eq arg 1))
      (my/project-ghostel-named))
     ((eq arg 4)
      (if-let* ((project (project-current))
                (root (project-root project)))
          (let* ((default-directory root))
            (my/project-ghostel-named))
        (my/project-ghostel-named)))
     (t
      (let* ((default-directory (getenv "HOME")))
        (my/project-ghostel-named)))))

  (defun my/project-ghostel-named (&optional arg)
    "Open a ghostel in the current project with a particular name."
    (interactive "MTerminal name: ")
    (let* ((root (my/ghostel-project-root))
           (project (or my/ghostel-project
                        (if root (project-current nil root) (project-current)))))
      (my/ghostel :project project :project-root root :custom-name arg)))

  (defun my/rename-ghostel-buffer (arg)
    "Rename a ghostel buffer to a nice pattern"
    (interactive "MNew name: ")

    (when (not (eq major-mode 'ghostel-mode)) (user-error "not a ghostel buffer"))

    (let* ((custom-name (my/ghostel-normalize-custom-name arg))
           (root (my/ghostel-project-root))
           (identity (copy-alist
                      (or ghostel-identity
                          (my/ghostel-make-buffer-identity
                           :project my/ghostel-project :project-root root))))
           (buffer (current-buffer))
           (name (my/ghostel-make-buffer-name
                  :custom-name custom-name :project my/ghostel-project
                  :project-root root)))
      ;; Preserve the kind, scope, and instance of native Ghostel terminals.
      (setf (alist-get 'name identity) custom-name)
      (when (ghostel--find-buffer-by-identity
             identity (lambda (candidate) (not (eq candidate buffer))))
        (user-error "There is already a terminal named %s" name))

      (rename-buffer name t)
      (setq my/ghostel-custom-name custom-name
            ghostel-identity identity
            ghostel--managed-buffer-name (buffer-name)
            ghostel--initial-name (buffer-name))))

  (defun my/set-ghostel-width ()
    (interactive)
    (my/window-resize-standard-width)
    (my/window-preserve-size-any-buffer nil t t))

  (defun my/ghostel-send-esc ()
    (interactive)
    (ghostel-send-key "escape"))

  (defun my/ghostel-send-C-w ()
    (interactive)
    (ghostel-send-key "w" "ctrl"))

  (map!
   :g "C-`" #'my/pop-closest-ghostel
   :g "C-~" #'my/project-ghostel-named

   (:leader
    :desc "Open project ghostel"
    "o t" #'ghostel-project)
   
   :map ghostel-mode-map

   :eni "C-`" #'my/switch-window-ghostel
   :eni "C-M-`" #'other-window-backward
   :eni "C-~" #'my/project-ghostel-named

   :eni "C-c ," #'switch-to-buffer

   ;; :i "s-v" #'yank

   :desc "New ghostel"
   :en "C-c n" #'my/project-ghostel-named

   :desc "Rename buffer"
   :eni "C-c r" #'my/rename-ghostel-buffer

   :desc "Find URL"
   :eni "C-c l" #'link-hint-open-link)

  (with-eval-after-load 'evil
    (evil-set-initial-state 'ghostel-mode 'insert)
    (map!
     :map ghostel-mode-map

     :i "<escape>" #'my/ghostel-send-esc
     :i "C-c C-<escape>" #'evil-force-normal-state

     :desc "window"
     :i "C-w" evil-window-map

     :i "C-c C-w" #'my/ghostel-send-C-w)))

(use-package ghostel-eshell
  :hook (eshell-load . ghostel-eshell-visual-command-mode))

(use-package ghostel-compile
  :hook (after-init . ghostel-compile-global-mode))

(use-package ghostel-comint
  :hook (after-init . ghostel-comint-global-mode))

(use-package evil-ghostel
  :disabled                             ; not that useful
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode))

(use-package! eat
  :disabled
  :config
  (setopt eat-shell "/bin/zsh -l")
  (setopt eat-semi-char-non-bound-keys
          (cl-pushnew [C-w] eat-semi-char-non-bound-keys :test #'equal))
  (setopt eat-kill-buffer-on-exit t)

  (setq-hook! 'eat-mode-hook
    ;; Don't prompt about dying processes when killing vterm
    confirm-kill-processes nil
    ;; Prevent premature horizontal scrolling
    hscroll-margin 0)

  (advice-add 'eat-mode :around #'my/export-term-session-id)

  (after! desktop
    (defun my/set-eat-desktop-save-function ()
      (setq-local desktop-save-buffer #'my/eat-save-desktop-buffer))

    (defun my/eat-save-desktop-buffer (_desktop-dirname)
      `((default-directory . ,default-directory)
        (my/term-session-id . ,(bound-and-true-p my/term-session-id))))

    (defun my/eat-restore-desktop-buffer (_file-name buffer-name misc)
      (let ((default-directory (alist-get 'default-directory misc))
            (eat-buffer-name buffer-name)
            (my/override-term-session-id (alist-get 'my/term-session-id misc)))
        (eat)))

    (add-hook 'eat-mode-hook #'my/set-eat-desktop-save-function)
    (add-to-list 'desktop-buffer-mode-handlers
                 '(eat-mode . my/eat-restore-desktop-buffer)))

  (defun my/eat-send-c-w ()
    (interactive)
    (eat-term-send-string eat-terminal "\C-w"))

  (defun my/eat-send-escape ()
    (interactive)
    (eat-term-send-string eat-terminal "\e"))

  (defun my/project-eat ()
    "Open an eat terminal in the current project."
    (interactive)
    (my/project-eat-named ""))

  (defun my/eat-buffer-name (project &optional name)
    (let* ((suffix (if (and name (length> name 0)) (format " %s" name) ""))
           (pn (doom-project-name (project-root project))))
      (format "*eat %s%s*" pn suffix)))

  (defun my/project-eat-named (arg)
    "Open a eat in the current project with a particular name."
    (interactive "MTerminal name: ")
    (let ((eat-buffer-name (my/eat-buffer-name (project-current) arg)))
      (eat)))

  (defun my/rename-eat-buffer (arg)
    "Rename a eat buffer to a nice pattern"
    (interactive "MNew name: ")
    (when (not (eq major-mode 'eat-mode)) (error "not a eat buffer"))
    (let ((name arg))
      (rename-buffer (my/eat-buffer-name (project-current) name))))

  (map!
   ;; (:leader
   ;;  :desc "Open project eat terminal"
   ;;  "o t" #'my/project-eat)

   :map eat-mode-map

   :desc "Send C-w"
   :i "C-c C-w" #'my/eat-send-c-w
   :desc "window"
   :i "C-c w" 'evil-window-map
   :desc "window"
   :i "C-w" 'evil-window-map

   :i "<escape>" #'my/eat-send-escape

   :i "<prior>" #'my/scroll-up-a-bit
   :i "<next>" #'my/scroll-down-a-bit

   :desc "Normal state"
   "C-c <escape>" #'evil-force-normal-state

   :desc "New eat terminal"
   "C-c n" #'my/project-eat-named

   :desc "Rename buffer"
   "C-c r" #'my/rename-eat-buffer

   :desc "Switch buffer"
   :ni "C-c ," #'switch-to-buffer

   :desc "Find URL"
   :ni "C-c l" #'link-hint-open-link

   :desc "Paste (yank)"
   :ni "s-v" #'eat-yank))

(use-package! pgmacs
  :disabled
  :config
  (when (modulep! :ui popup)
    (set-popup-rule! '(derived-mode . pgmacs-mode) :ignore t)))

(after! doom-modeline
  (setq doom-modeline-persp-name t)

  (after! window-purpose
    (doom-modeline-def-segment purpose
      "Shows the window's purpose from window-purpose"
      (let ((face (if (doom-modeline--active) 'mode-line 'mode-line-inactive)))
        (concat
         (propertize (purpose--modeline-string)
                     'face face)
         (doom-modeline-spc))))

    (doom-modeline-def-modeline 'my-main
      '(bar workspace-name window-number modals
            matches buffer-info remote-host buffer-position word-count parrot
            selection-info)
      '(objed-state misc-info persp-name purpose battery grip irc mu4e gnus
            github debug repl lsp minor-modes input-method indent-info buffer-encoding
            major-mode process vcs checker))
    (defun my/setup-custom-doom-modeline ()
     (doom-modeline-set-modeline 'my-main 'default))
    (add-hook 'doom-modeline-mode-hook 'my/setup-custom-doom-modeline)))

;; `rotate-windows' is the Emacs 31 replacement for the vendored rotate.el's
;; `rotate-window'; it lives in window-x.el and is autoloaded.  See also
;; `rotate-windows-change-selected' and the `window-layout-*' commands.
(map!
 :leader
 :desc "Rotate windows"
 "w }" #'rotate-windows)

(with-eval-after-load 'transient
  ;; `transient--show' sets `no-other-window' on the window showing the
  ;; menu.  `transient--delete-window' only restores it when that window's
  ;; `quit-restore' type is `other'; otherwise it deletes the window.  When a
  ;; menu is invoked from a side window, it can end up in the frame's main
  ;; window, which can't be deleted.  The error is demoted and the window
  ;; keeps `no-other-window', so windmove and `other-window' skip it.
  (define-advice transient--delete-window (:before () my/restore-no-other-window)
    (when (window-live-p transient--window)
      (set-window-parameter transient--window 'no-other-window
                            (window-parameter transient--window
                                              'prev--no-other-window)))))

(after! magit
  ;; doom sets this to #'+magit-display-buffer-fn, which is a nicer behaviour
  ;; but causes infinite recursion when window-purpose is loaded, for some reason.
  ;; turn on (setq purpose-message-on-p t) to see this in action.
  ;; TODO: investigate this to get the nicer behaviour without the bug.
  (after! window-purpose
    (setq magit-display-buffer-function #'magit-display-buffer-traditional))

  (if (boundp '+magit-auto-revert)
      ;; Prevent Emacs hanging on every frame activation
      ;; https://github.com/doomemacs/doomemacs/issues/8354
      (setopt +magit-auto-revert nil))

  (setq magit-list-refs-sortby "-committerdate")

  (setq git-commit-style-convention-checks
        (cl-remove 'overlong-summary-line git-commit-style-convention-checks))

  (defun my/magit-get-fork-point (from-rev)
     (when-let* ((refs (magit-git-string "merge-base" "--fork-point" from-rev)))
       (car (split-string refs))))

  (defun my/magit-diff-fork-point (rev &optional args files)
    "Show differences between commit and its fork point compared to given revision.

TODO: update following doc

REV-OR-RANGE should be a range or a single revision.  If it is a
revision, then show changes in the working tree relative to that
revision.  If it is a range, but one side is omitted, then show
changes relative to `HEAD'.

If the region is active, use the revisions on the first and last
line of the region as the two sides of the range.  With a prefix
argument, instead of diffing the revisions, choose a revision to
view changes along, starting at the common ancestor of both
revisions (i.e., use a \"...\" range)."
    (interactive (cons
                  (magit-read-branch-or-commit
                   "Diff against fork point from"
                   (magit-ref-abbrev (magit-get-upstream-ref))
                   (magit-get-current-branch))
                  (magit-diff-arguments)))

    (if-let* ((fprev (my/magit-get-fork-point rev)))
        (magit-diff-setup-buffer fprev nil args files)
      (user-error "No fork point found")))

  (transient-append-suffix 'magit-diff "w"
    '("f" "Diff fork point" my/magit-diff-fork-point))

  ;; this might be slow
  ;; (add-hook 'after-save-hook 'magit-after-save-refresh-status t)

  (defun my/magit-last-few-commit-messages ()
    (with-work-buffer
      (when (eql 0
                 (magit-process-git (current-buffer)
                                    (list "log"
                                          "--walk-reflogs"
                                          "-n" "50"
                                          "--format=%s")))
        (goto-char (point-max))
        (move-beginning-of-line nil)
        (let ((out) (done))
          (while (not done)
            (let ((line
                   (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))))
              (unless (or (string= line "") (string= line (car out)))
                (push line out)))
            (when (bobp) (setf done t))
            (forward-line -1))
          out))))

  (defvar my/magit-commit-history nil)

  (defun my/magit-stage-all-and-commit (message)
    (interactive
     (list (let ((my/magit-commit-history (my/magit-last-few-commit-messages)))
             (read-from-minibuffer "Commit message: "
                                   nil nil nil
                                   'my/magit-commit-history))))
    (let ((magit-no-confirm t))
      (magit-stage-modified nil))
    (magit-commit-create (list "-m" message))
    (when (fboundp 'git-gutter:update-all-windows)
      (git-gutter:update-all-windows)))

  (map!
   :map magit-status-mode-map
   (:g "s-r" #'magit-refresh)
   (:n "h" #'magit-section-up)
   (:n "j" #'magit-section-forward)
   (:n "k" #'magit-section-backward)

   :map magit-process-mode-map
   (:n "x" #'magit-process-kill)

   :leader
   (:desc "Magit push"
    "g P" #'magit-push
    :desc "Magit stage all and commit"
    "g C-c" #'my/magit-stage-all-and-commit)))

(after! forge
  (setq forge-topic-list-limit '(1000 . -1)))

(with-eval-after-load 'lsp-mode
  (setopt lsp-idle-delay 1.0)
  (setopt lsp-enable-suggest-server-download nil)
  (setopt lsp-file-watch-threshold 5000)
  ;; (setq-default lsp-enable-file-watchers nil) ;; This causes problems with large repos, but means changing branches is worse
  (setq-default lsp-go-directory-filters ["-vendor" "-manifests"])

  (defun my/lsp-eldoc-compose ()
    "Show every eldoc source at once in lsp-mode buffers, as eglot does.
With the default strategy eldoc shows only the first source that answers,
which is `lsp-eldoc-function', so flymake diagnostics never appear."
    (if lsp-managed-mode
        (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose)
      (kill-local-variable 'eldoc-documentation-strategy)))
  (add-hook 'lsp-managed-mode-hook #'my/lsp-eldoc-compose)

  (lsp-register-custom-settings
   '(("gopls.staticcheck" t t)
     ("gopls.usePlaceholders" t t)
     ("gopls.analyses.fieldalignment" t t)
     ("gopls.analyses.nilness" t t)
     ("gopls.analyses.shadow" t t)
     ("gopls.analyses.unusedparams" t t)
     ("gopls.analyses.unusedwrite" t t)
     ("eslint.useESLintClass" t t)))

  ;; lsp-mode holds back `didChange' for full-sync servers until
  ;; `lsp-debounce-full-sync-notifications-interval' of idle time.  But
  ;; `lsp--send-no-wait' first sends the held-back changes for every server,
  ;; whichever server the message is for.  When a full-sync server shares a
  ;; buffer with an incremental-sync one, the incremental server's
  ;; per-keystroke `didChange' therefore also sends the full buffer to the
  ;; full-sync server on every keystroke.  With ts-ls and type-aware oxlint,
  ;; oxlint ran one slow lint per keystroke, and the diagnostics updated
  ;; once per character for seconds after typing stopped.
  ;;
  ;; This advice sends only the held-back changes for the destination
  ;; server.  It depends on lsp-mode internals as of 10.0.0: the arguments
  ;; of `lsp--send-no-wait', the (WORKSPACE BUFFER DOCUMENT CHANGE) entries
  ;; of `lsp--delayed-requests', and `lsp--not-flushing-delayed-changes'.
  (defun my/lsp-send-delayed-changes-for (proc)
    "Send the delayed `textDocument/didChange' notifications for PROC.
Delayed changes for other servers are left to `lsp--delay-timer'."
    (when-let* ((own (seq-filter (lambda (req)
                                   (eq (lsp--workspace-proc (car req)) proc))
                                 lsp--delayed-requests)))
      (setq lsp--delayed-requests (seq-difference lsp--delayed-requests own #'eq))
      (pcase-dolist (`(,workspace ,buffer ,document ,change) (nreverse own))
        (with-current-buffer buffer
          (with-lsp-workspace workspace
            (lsp-notify "textDocument/didChange"
                        (list :textDocument document
                              :contentChanges (vector change)))
            (lsp-diagnostics--request-pull-diagnostics workspace))))))

  (define-advice lsp--send-no-wait (:around (orig message proc) my/lsp-send-no-wait-flush-own)
    "Around advice for `lsp--send-no-wait'.
Before sending MESSAGE, send only the delayed changes destined for PROC,
rather than those for every server."
    (when (and lsp--not-flushing-delayed-changes
               lsp-flush-delayed-changes-before-next-message)
      (let ((lsp--not-flushing-delayed-changes nil))
        (my/lsp-send-delayed-changes-for proc)))
    (let ((lsp--not-flushing-delayed-changes nil))
      (funcall orig message proc)))

  (define-advice lsp-diagnostics--flymake-update-diagnostics
      (:around (orig-fn &rest args) my/all-workspaces)
    "Call ORIG-FN with ARGS with no current workspace bound.
lsp-mode runs `lsp-diagnostics-updated-hook' with `lsp--cur-workspace'
bound to the server that sent the diagnostics, so `lsp-diagnostics'
returns only that server's diagnostics.  The Flymake report then
replaces the other servers' diagnostics for the buffer, such as tsgo's
type errors whenever oxlint publishes."
    (let ((lsp--cur-workspace nil))
      (apply orig-fn args))))

(after! eglot
  (add-to-list 'eglot-server-programs '(haskell-mode . ("haskell-language-server" "--lsp")))
  (add-to-list 'eglot-server-programs '(lua-mode . ("lua-language-server")))
  (add-to-list 'eglot-server-programs '(swift-mode . ("xcrun" "sourcekit-lsp")))
  (add-to-list 'eglot-server-programs '(nix-mode . ("nixd")))
  (add-to-list 'eglot-server-programs '(nushell-ts-mode . ("nu" "--lsp")))
  (add-to-list 'eglot-server-programs '(unison-ts-mode "127.0.0.1" 5757))

  (after! subproject
    (advice-add 'eglot--current-project
                :around #'subproject-with-allowing-find))

  (setq-default eglot-workspace-configuration
                '((:gopls .
                   ((staticcheck . t)
                    (matcher . "CaseSensitive")))))

  (setf eglot-autoshutdown nil)

  (defun my/eglot-format-buffer-unless-prettier ()
    (when (eglot-managed-p)
      (if (bound-and-true-p prettier-mode)
          (prettier-prettify)
        (eglot-format-buffer))))

  (add-hook 'before-save-hook #'my/eglot-format-buffer-unless-prettier)

  ;; eglot clobbers these, but we want to keep, for example, eslint-flycheck
  (add-to-list 'eglot-stay-out-of 'flymake-diagnostic-functions)
  (defun my/eglot-setup-flymake ()
    (if (eglot-managed-p)
        (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend nil t)
      (remove-hook 'flymake-diagnostic-functions 'eglot-flymake-backend t)))
  (add-hook 'eglot-managed-mode-hook #'my/eglot-setup-flymake)

  (defun my/eglot-disable-when (&rest _)
    (eq major-mode 'json-mode))

  (advice-add 'eglot--maybe-activate-editing-mode :before-until #'my/eglot-disable-when)

  ;; please please just do this please
  (map! :map eglot-mode-map :nv "gD" #'+lookup/references)

  (after! treesit
    (add-to-list 'eglot-server-programs '(go-ts-mode "gopls"))
    (put 'go-ts-mode 'eglot-language-id "go")

    (add-hook! go-ts-mode #'eglot-ensure)
    (add-hook! go-ts-mode (add-hook 'before-save-hook 'eglot-format-buffer -80 t))

    (when-let* ((bin (seq-find #'executable-find '("typescript-language-server"))))
      (add-to-list 'eglot-server-programs `((typescript-ts-mode tsx-ts-mode) ,bin "--stdio")))
    (put 'typescript-ts-mode 'eglot-language-id "typescript")
    (put 'tsx-ts-mode 'eglot-language-id "typescriptreact")

    (add-hook! typescript-ts-mode #'eglot-ensure)
    (add-hook! tsx-ts-mode #'eglot-ensure)

    (when nil
      (dolist (p major-mode-remap-alist)
        (when-let* ((mode (car p))
                    (tsmode (cdr p))
                    (eglotdef (eglot--lookup-mode mode))
                    (definedmodes (car eglotdef))
                    (svr (cdr eglotdef)))
          (unless (and (listp definedmodes) (memq tsmode definedmodes))
            (add-to-list 'eglot-server-programs `(,tsmode . ,svr))))))))

(after! lsp-javascript

  (defun my/lsp-typescript-javascript-tsx-jsx-activate-p (filename &optional _)
    "Don't activate for .js(x) files"
    (not (string-match-p "\\.mjs\\|\\.jsx?\\'" filename)))

  (defun my/lsp-clients-flow-activate-p (_file-name &optional _mode)
    "Don't activate flow for typescript files!!"
    (not (or (derived-mode-p 'typescript-mode) (derived-mode-p 'typescript-tsx-mode))))

  (advice-add 'lsp-typescript-javascript-tsx-jsx-activate-p :after-while #'my/lsp-typescript-javascript-tsx-jsx-activate-p)
  (advice-add 'lsp-clients-flow-activate-p :after-while #'my/lsp-clients-flow-activate-p))

(after! go-mode
  (require 'rx)

  (defvar my/go-test-compilation-error-regexp-alist-alist
    `((my-go-test . (,(rx (: (group "/" (+ (not space)) ".go") ":" (group (+ num)))) 1 2))))

  (defvar my/go-test-compilation-error-regexp-alist '(my-go-test))

  (defun my/go-compilation-start (&rest _args)
    (setq-local compilation-error-regexp-alist my/go-test-compilation-error-regexp-alist)
    (setq-local compilation-error-regexp-alist-alist my/go-test-compilation-error-regexp-alist-alist)
    (setq-local compilation-filter-hook
                (cons #'my/go-compilation-filter compilation-filter-hook)))

  (defun my/go-compilation-filter (&rest _args)
    (my/shorten-absolute-paths-in-buffer compilation-filter-start))

  (defun my/go-test-spawn (fn &rest args)
    (let* ((origstarthook compilation-start-hook)
           (compilation-start-hook (cons #'my/go-compilation-start origstarthook)))
      (apply fn args)))

  (advice-add '+go--spawn :around #'my/go-test-spawn)

  (defun my/go-run-test-args (args)
    `(,(concat (car args) " -test.fullpath")))

  (advice-add '+go--run-tests :filter-args #'my/go-run-test-args))

(after! hl-line
  ;; only highlight current line in active window
  (setq hl-line-sticky-flag nil))

(after! deadgrep
  (map! :map deadgrep-mode-map
        :n
        "g r" 'deadgrep-restart
        "[" 'deadgrep-backward-match
        "]" 'deadgrep-forward-match))

(after! prettier
  (defun my/prettier-ignore-buffer ()
    (let ((hasconfig (when-let* ((fn (buffer-file-name)))
                       (seq-some #'(lambda (cfn) (locate-dominating-file fn cfn))
                                 '(".prettierrc" ".prettierrc.json"
                                   ".prettierrc.yml" ".prettierrc.yaml"
                                   ".prettierrc.json5" ".prettierrc.js"
                                   ".prettierrc.cjs" "prettier.config.js"
                                   "prettier.config.cjs" ".prettierrc.toml")))))
      (or (prettier--in-node-modules-p) (not hasconfig))))

  (add-to-list 'prettier-major-mode-parsers '(typescript-ts-mode typescript))
  (add-to-list 'prettier-major-mode-parsers '(tsx-ts-mode typescript))

  (setopt prettier-pre-warm 'none)
  (setf prettier-mode-ignore-buffer-function #'my/prettier-ignore-buffer)

  (add-to-list 'prettier-major-mode-parsers '(typescript-tsx-mode typescript babel-ts)))

;; Outside `after! prettier' so it runs at startup, triggers the autoload
;; (which in turn runs the `after!' body above), and then activates the
;; globalized mode in existing and future buffers.
(when (fboundp 'global-prettier-mode)
  (global-prettier-mode 1))

(with-eval-after-load 'json-mode
  (with-eval-after-load 'flymake
    (defun my/json-flymake (report-fn &rest _args)
      "Flymake backend that checks the buffer for JSON parse errors.
Uses `json-parse-buffer' and reports any `json-parse-error' to Flymake."
      (save-mark-and-excursion
        (widen)
        (goto-char (point-min))
        (condition-case err
            (progn
              (json-parse-buffer :object-type 'alist)
              (funcall report-fn nil))
          (json-parse-error
           (let* ((pos (nth 1 err))
                  (line (nth 2 err))
                  (col (nth 3 err))
                  (msg "JSON parse error")
                  (region (flymake-diag-region (current-buffer) pos)))
             (funcall report-fn
                      (list (flymake-make-diagnostic (current-buffer)
                                                     (car region)
                                                     (cdr region)
                                                     :error
                                                     msg)))))
          (error
           (funcall report-fn nil)))))

    (defun my/json-flymake-setup ()
      (add-hook 'flymake-diagnostic-functions 'my/json-flymake nil t)
      (flymake-mode))

    (add-hook 'json-mode-hook #'my/json-flymake-setup)))

(after! ace-window
  (setf aw-dispatch-always t))

(progn
  ;; TODO: put this somewhere better
  
  (defun my/resize-window-left (arg)
    (interactive "p")
    (let ((window (selected-window))
          (amt (or arg 1)))
      (if (window-at-side-p window 'right)
          (window-resize window amt t)
        (window-resize window (* -1 amt) t))))

  (defun my/resize-window-right (arg)
    (interactive "p")
    (let ((window (selected-window))
          (amt (or arg 1)))
      (if (window-at-side-p window 'left)
          (window-resize window amt t)
        (window-resize window (* -1 amt) t))))

  (defun my/resize-window-up (arg)
    (interactive "p")
    (let ((window (selected-window))
          (amt (or arg 1)))
      (if (window-at-side-p window 'bottom)
          (window-resize window amt)
        (window-resize window (* -1 amt)))))

  (defun my/resize-window-down (arg)
    (interactive "p")
    (let ((window (selected-window))
          (amt (or arg 1)))
      (if (window-at-side-p window 'top)
          (window-resize window amt)
        (window-resize window (* -1 amt)))))

  (map!
   :map evil-window-map
   ("C-k" #'my/resize-window-up
    "C-j" #'my/resize-window-down
    "C-h" #'my/resize-window-left
    "C-l" #'my/resize-window-right)))

(with-eval-after-load 'rustic
  ;; let eglot do it
  (setopt rustic-format-on-save nil)
  (setopt rustic-format-trigger nil))


(after! literate-calc-mode
  (add-to-list 'auto-mode-alist '("\\.calc\\'" . literate-calc-mode))
  (add-hook! literate-calc-mode (text-scale-increase 5)))

(after! clique
  (after! project-per-tab
    (defclique tabproject
               :pred #'(lambda ()
                         (when-let* ((p (project-current))
                                     (bp (if (featurep 'subproject) (subproject-parent-or-self p) p))
                                     (tp (project-per-tab-project-of-tab)))
                           (equal bp tp)))))

  ;; (map!
  ;;  :leader
  ;;  (:prefix "b"
  ;;   :desc "Reset workspace"
  ;;   "K" #'my/reset-workspace))
  )


(after! dired
  (setf dired-kill-when-opening-new-dired-buffer t)

  (after! imenu
    (defun my/dired-imenu-prev-index-position ()
      "Find the previous file in the buffer."
      (dired-previous-line 1))

    (defun my/dired-imenu-extract-index-name ()
      "Return the name of the file at point."
      (dired-get-filename 'verbatim))

    (defun my/dired-setup-imenu ()
      "Configure imenu for the current dired buffer."
      (set (make-local-variable 'imenu-prev-index-position-function)
           'my/dired-imenu-prev-index-position)
      (set (make-local-variable 'imenu-extract-index-name-function)
           'my/dired-imenu-extract-index-name))

    (add-hook! dired-mode 'my/dired-setup-imenu)))

(after! yarn-project
  (yarn-project-mode 1))

(after! Info-mode
  (map! :mode Info-mode
        (:n "f" #'link-hint-open-link)))

(after! helpful
  (defun my/undedicate-helpful ()
    (when (eq major-mode 'helpful-mode)
      (set-window-dedicated-p nil nil)))

  (when (modulep! :ui popup)
    (unless (boundp '+popup-create-window-hook)
      (setf +popup-create-window-hook '()))
    (add-to-list '+popup-create-window-hook #'my/undedicate-helpful))

  (map! :mode helpful-mode
        (:n "f" #'link-hint-open-link
         :n "C-o" #'previous-buffer)))

(after! evil-little-word
  (map!
   :m "M-W" #'evil-forward-little-word-begin
   :m "M-b" #'evil-backward-little-word-begin
   :m "M-w" #'evil-forward-little-word-end
   :m "M-B" #'evil-backward-little-word-end
   :textobj "M-w" #'evil-a-little-word #'evil-inner-little-word))

(after! consult
  (defun my/consult-buffer-display (buffer norecord)
    (pop-to-buffer buffer nil norecord))

  (setf consult--buffer-display #'my/consult-buffer-display)

  (setopt consult-fd-args '((if (executable-find "fdfind" 'remote) "fdfind" "fd")
                            "--color=never"
                            "--no-require-git"
                            "--full-path"
                            "--ignore-case"
                            "--hidden"
                            "--exclude" ".git"))

  (defun my/consult-project-buffer ()
    (interactive)
    (consult-buffer '(consult-source-project-buffer
                      consult-source-project-recent-file)))

  (map!
   :leader

   :desc "Find file in project"
   "SPC" #'consult-fd

   :desc "Switch to project buffer"
   "k" #'my/consult-project-buffer)

  ;; Fixes query paths so it works better with --full-path - multiple
  ;; queries shouldn't match to parent dirs now.
  (define-advice consult--fd-make-builder (:around (oldfun paths) fix-with-full-path)
    (lambda (input)
      (setq ret (funcall (funcall oldfun paths) input))
      (prog1 ret
        (pcase-let* ((`(,args . ,_hl) ret)
                     (dirpat
                      (format "^(%s).*"
                              (string-join
                               (mapcar
                                (lambda (p) (file-name-as-directory (file-truename p)))
                                paths)
                               "|"))))
          (while-let ((arg (car args))
                      (next (cdr args)))
            (when (string= "--and" arg)
              (setcar next (concat dirpat (car next))))
            (setq args (cdr args)))))))

  (define-advice consult--buffer-preview (:filter-return (fn) fix-buffer-switching)
    (lambda (action cand)
      (let* ((switch-to-buffer-obey-display-actions))
        (funcall fn action cand)))))

(after! vertico
  (setopt vertico-sort-function nil)

  (vertico-multiform-mode)

  (setopt vertico-multiform-commands
          '((execute-extended-command
             (vertico-sort-function . vertico-sort-history-length-alpha)
             (:keymap "X" execute-extended-command-cycle)))))

(after! lispy
  ;; fix where square brackets don't insert themselves in insert mode
  (map!
   :mode lispy-mode
   ;; XXX: i really just want the regular evil [/] submap here
   ;; :n "[" 'lispy-backward
   ;; :n "]" 'lispy-forward
   :i "[" 'lispy-open-square
   :i "]" 'lispy-close-square))

(after! lispyville
  (setf lispyville-key-theme
        '((operators normal)
          c-w
          (prettify insert)
          (atom-movement t)
          slurp/barf-cp
          additional
          additional-motions
          ;; text-objects ;; these appear everywhere, fucksake
          commentary
          (escape insert)
          additional-insert))
  (lispyville-set-key-theme))

(after! doom-subprojects
  (map! :leader :desc "subprojects" "p SPC" subprojects-doom-map))

(after! xwidget
  (cl-defun my/xwidget-webkit-new-session (url &key name prefix title-name-pattern callback)
    "Create a new webkit session buffer with URL."
    (let*
        ((bufname (or name (generate-new-buffer-name (or prefix "*xwidget-webkit*"))))
         (callback (or callback (if title-name-pattern
                                    (lambda (xwidget xwidget-event-type)
                                      (xwidget-webkit-callback xwidget xwidget-event-type)
                                      (when (and (buffer-live-p (xwidget-buffer xwidget))
                                                 (eq xwidget-event-type 'load-changed))
                                        (let ((title (xwidget-webkit-title xwidget)))
                                          (rename-buffer (format title-name-pattern title) t))))
                                  #'xwidget-webkit-callback)))
         xw)
      (with-current-buffer (get-buffer-create bufname)
        (setq xwidget-webkit-last-session-buffer (current-buffer))
        ;; The xwidget id is stored in a text property, so we need to have
        ;; at least character in this buffer.
        ;; Insert invisible url, good default for next `g' to browse url.
        (let ((start (point)))
          (insert url)
          (put-text-property start (+ start (length url)) 'invisible t)
          (setq xw (xwidget-insert
                    start 'webkit bufname
                    (xwidget-window-inside-pixel-width (selected-window))
                    (xwidget-window-inside-pixel-height (selected-window)))))
        (xwidget-put xw 'callback callback)
        (xwidget-webkit-mode)
        (xwidget-webkit-goto-uri (xwidget-webkit-last-session) url)
        (current-buffer)))))

(after! dash-docs
  (setf dash-docs-browser-func #'eww)

  (when (modulep! 'xwidget-internal)
    (require 'xwidget)
    (defun my/dash-docs-xwidget-browse (url)
      (display-buffer (my/xwidget-webkit-new-session url
                                                     :name "*dash-docs*"
                                                     :title-name-pattern "*dash-docs: %s *")))
    (setf dash-docs-browser-func #'my/dash-docs-xwidget-browse))

  (when (modulep! :ui popup)
    (set-popup-rule!
      (rx string-start "*dash-docs")
      :side 'bottom :height 0.4 :select t :ttl 0)))

(after! treesit
  ;; Grammars come from Nix (`treesit-grammars.with-all-grammars' in emacs.nix),
  ;; so `treesit-language-source-alist' is left empty and Emacs never builds
  ;; one.  `treesit-install-language-grammar' still works, but prompts for the
  ;; repository URL rather than reading a recipe from here.

  ;; `treesit-enabled-modes' populates `major-mode-remap-alist' from
  ;; `treesit-major-mode-remap-alist'.  Naming the modes rather than using t
  ;; keeps the set to the ones this config wants.  It has a defcustom `:set'
  ;; function, so it needs `setopt'.
  (setopt treesit-enabled-modes
          '(python-ts-mode
            c-ts-mode
            go-ts-mode
            css-ts-mode
            typescript-ts-mode
            tsx-ts-mode
            js-ts-mode
            yaml-ts-mode))

  ;; Not in `treesit-major-mode-remap-alist': `typescript-tsx-mode' is Doom's,
  ;; and `js-mode' is registered there only under its `javascript-mode' alias.
  (dolist (m '((typescript-tsx-mode . tsx-ts-mode) ; for the benefit of the reverse mapping
               (js-mode . js-ts-mode)))
    (add-to-list 'major-mode-remap-alist m))

  (after! go-ts (my/setup-go-ts-mode)))

(after! flymake
  (after! consult
    (map!
     :leader
     :prefix ("d" . "diagnostics")
     :desc "all diagnostics" "d" #'consult-flymake))

  (after! treesit
    (add-hook 'typescript-ts-base-mode-hook #'flymake-mode))

  (defun my/next-error-with-flymake (orig &rest args)
    (interactive)
    (if (not flymake-mode)
        (apply orig args)
      (call-interactively #'flymake-goto-next-error)))

  (defun my/previous-error-with-flymake (orig &rest args)
    (interactive)
    (if (not flymake-mode)
        (apply orig args)
      (call-interactively #'flymake-goto-prev-error)))

  (advice-add 'next-error :around #'my/next-error-with-flymake)
  (advice-add 'previous-error :around #'my/previous-error-with-flymake)

  (map!
   :leader
   :prefix ("d". "diagnostics")
   :desc "buffer diagnositics" "b" #'flymake-show-buffer-diagnostics
   :desc "project diagnositics" "p" #'flymake-show-project-diagnostics))

(use-package eslint-json-flymake
  :disabled
  :after flymake
  :config
  (setenv "ESLINT_D_PPID" (format "%s" (emacs-pid)))
  (setopt eslint-json-flymake-command '("eslint_d"))

  (add-hook! (typescript-mode typescript-ts-mode typescript-tsx-mode
                              tsx-ts-mode
                              javascript-mode js-ts-mode)
             #'eslint-json-flymake-setup))

(after! flymake-popon
  (global-flymake-popon-mode))

(after! tab-bar
  (tab-bar-mode)
  (tab-rename "home"))

(with-eval-after-load 'embark
  (setopt embark-indicators
          '(embark-minimal-indicator  ; default is embark-mixed-indicator
            embark-highlight-indicator
            embark-isearch-highlight-indicator))
  (with-eval-after-load 'vertico
    (add-to-list 'vertico-multiform-categories '(embark-keybinding grid)))
  (setopt embark-verbose-indicator-display-action
          '(display-buffer-in-side-window (side . bottom))))

(after! avy
  (map!
   :n "C-'" #'avy-goto-char-2
   :n "C-\"" #'avy-goto-char-timer)

  (setopt avy-timeout-seconds 0.2)

  (after! embark
    (defun avy-action-embark (pt)
      (unwind-protect
          (save-excursion
            (goto-char pt)
            (embark-act))
        (select-window
         (cdr (ring-ref avy-ring 0))))
      t)

    (setf (alist-get ?\; avy-dispatch-alist) 'avy-action-embark)))

(after! evil-easymotion
  (map!
   :n "s-<up>" #'evilem-motion-previous-line
   :n "s-<down>" #'evilem-motion-next-line))

(after! calc
  (map!
   :leader
   :desc "calculator"
   "o c" #'calc))

(after! dape
  ;; compiling is a "request", so can take a little while
  (setopt dape-request-timeout 60)

  (defun my/go-test-debug-single ()
    (interactive)
    (require 'which-func)
    (let* ((fn (buffer-file-name))
           (dir (file-name-directory fn))
           (intest (string-suffix-p "_test.go" (or fn "")))
           (func (which-function)))
      (when (not intest)
        (user-error "Not in a go test file."))
      (when (null func)
        (user-error "Not in a go test function."))
      (dape `(modes (go-mode go-ts-mode)
              ensure dape-ensure-command
              fn (dape-config-autoport dape-config-tramp)
              command "dlv"
              command-insert-stderr t
              command-args ("dap" "--listen" "127.0.0.1::autoport")
              command-cwd ,dir
              port :autoport
              :request "launch"
              :mode "test"
              :program "."
              :cwd "."
              :args [,(concat "-test.run=^" func "$")]))))
  (map!
   :map go-mode-map
   :desc "debug single test"
   :leader
   :n "m t d" #'my/go-test-debug-single))

(use-package! buffer-terminator
  :custom
  (buffer-terminator-inactivity-timeout (* (* 60 60) 8)) ; 8 hours

  :config
  (buffer-terminator-mode 1))
  

(use-package! pgmacs
  :disabled
  :config

  (evil-set-initial-state 'pgmacs-mode 'emacs)

  (when (modulep! :ui popup)
    (set-popup-rule! '(derived-mode . pgmacs-mode) :ignore t))
  
  ;; help
  (keymap-unset pgmacs-row-list-map "h")
  (keymap-unset pgmacs-proc-list-map "h")
  
  (dolist (map (list pgmacs-row-list-map/table pgmacs-table-list-map/table))
    (keymap-set map "j" #'next-line)
    (keymap-set map "k" #'previous-line)
    (keymap-set map "J" #'pgmacs--row-as-json)
    (keymap-set map "p" #'pgmacs--yank-row)
    (keymap-set map "Y" #'pgmacs--copy-row)
    (keymap-set map "h" #'pgmacstbl-previous-column)
    (keymap-set map "l" #'pgmacstbl-next-column)
    )

  (keymap-set pgmacs-paginated-map "H" #'pgmacs--paginated-prev)
  (keymap-set pgmacs-paginated-map "L" #'pgmacs--paginated-next))

;; (after! pgmacs
;;   (after! evil-collection
;;     (defun my/evil-collection-pgmacs-setup ()
;;       "Set up `evil' bindings for `pgmacs'"
;;       (evil-set-initial-state 'pgmacs-mode 'normal)

;;       (dolist (m '(pgmacs-row-list-map))
;;         (keymap-unset pgmacs-row-list-map "j")
;;         (keymap-unset pgmacs-row-list-map "k"))
      
;;       (evil-collection-define-key 'normal 'pgmacs-row-list-map
;;         "?" #'evil-ex-search-backward
;;         "h" #'evil-backward-char
;;         "j" #'evil-next-line
;;         "k" #'evil-previous-line
;;         "l" #'evil-forward-char
;;         "H" #'pgmacstbl-previous-column
;;         "L" #'pgmacstbl-next-column
;;         (kbd "S-TAB") #'pgmacstbl-previous-column
;;         (kbd "TAB") #'pgmacstbl-next-column
;;         "i" #'pgmacs--insert-row-empty)

;;       (evil-collection-define-key 'normal 'pgmacs-row-list-map/table
;;         "j" #'evil-next-line
;;         "k" #'evil-previous-line
;;         "J" #'pgmacs--row-as-json
;;         )

;;       (evil-collection-define-key 'normal 'pgmacs-table-list-map/table
;;         "j" #'evil-next-line
;;         "k" #'evil-previous-line
;;         "J" #'pgmacs--row-as-json
;;         ))

;;     ;; (my/evil-collection-pgmacs-setup)
;;     ))

(use-package! monet
  :disabled
  :commands (monet-mode))

(use-package! claude-code
  :disabled
  :commands claude-code-mode
  :bind-keymap
  ("C-c c" . claude-code-command-map) ;; or your preferred key
  ;; Optionally define a repeat map so that "M" will cycle thru Claude auto-accept/plan/confirm modes after invoking claude-code-cycle-mode / C-c M.
  :bind
  (:repeat-map my-claude-code-map ("M" . claude-code-cycle-mode))
  :config
  (setopt claude-code-terminal-backend 'vterm)

  ;; optional IDE integration with Monet
  (add-hook 'claude-code-process-environment-functions #'monet-start-server-function)
  (monet-mode 1)
  (when (modulep! :ui popup)
    (set-popup-rule! (rx string-start "*claude")
      :side 'right :width 101 :vslot 0 :slot 1 :select t :quit nil :ttl nil)))

(use-package! claude-code-ide
  :disabled
  :bind ("C-c C-'" . claude-code-ide-menu) ; Set your favorite keybinding
  :config

  ;; TODO: somehow stop this from happening on claude-code-ide--start-session 
  ;; (local-set-key (kbd "C-<escape>") #'claude-code-ide-send-escape)

  (defun my/claude-code-ide--configure-vterm-buffer/set-non-shell ()
    (setq-local my/vterm-in-command-buffer nil))
  (advice-add 'claude-code-ide--configure-vterm-buffer
              :after #'my/claude-code-ide--configure-vterm-buffer/set-non-shell)

  (defun my/claude-code-ide-notify-message (session-id plist)
    "Display a message when Claude has a pending edit."
    (message "Claude edit in %s%s"
             session-id
             (if (plist-get plist :background)
                 " (background)" "")))

  (add-to-list 'claude-code-ide-notification-functions #'my/claude-code-ide-notify-message)

  (defun my/claude-notification-group-id (notification-id)
    "Build a terminal-notifier group ID from NOTIFICATION-ID."
    (format "emacs-claude-code-ide-%d-%d" (emacs-pid) notification-id))

  (defun my/claude-notify (session-id plist)
    "Show a macOS notification for a Claude edit via terminal-notifier."
    (when (plist-get plist :background)
      (let ((session-info (claude-code-ide-session-info session-id))
            (group (my/claude-notification-group-id (plist-get plist :id)))
            (emacsclient (executable-find "emacsclient")))
        (start-process "claude-notify" nil "terminal-notifier"
                       "-title" "Claude Code"
                       "-message" (format "%s in %s%s"
                                          (capitalize (symbol-name (plist-get plist :type)))
                                          (if-let*
                                              ((name (plist-get session-info :name)))
                                              (format "%s of" name)
                                            "")
                                          (plist-get session-info :project-name))
                       "-group" group
                       "-contentImage"
                       (concat "file://"
                               (expand-file-name
                                (file-name-concat
                                 invocation-directory "../Resources/Emacs.icns")))
                       "-execute" (format "%s -e '(claude-code-ide-focus-notification %d)'"
                                          emacsclient (plist-get plist :id))))))

  (defun my/claude-notify-clear (_session-id plist)
    "Remove a macOS notification for a completed Claude edit."
    (when (plist-get plist :background)
      (let ((group (my/claude-notification-group-id (plist-get plist :id))))
        (start-process "claude-notify-clear" nil "terminal-notifier"
                       "-remove" group))))

  (add-to-list 'claude-code-ide-notification-functions #'my/claude-notify)
  (add-to-list 'claude-code-ide-notification-clear-functions #'my/claude-notify-clear)

  ;; (claude-code-ide-emacs-tools-setup) ; needs web-server, cba yet, let's see
  )

(use-package! bourdet
  :bind-keymap
  (("C-c C-'" . bourdet-command-map))
  
  :config

  (map!
   :leader
   :prefix ("l" . "LLMs")
   :desc "Bourdet"
   :n "a" bourdet-command-map)

  (require 'my-bourdet-extra-renderers)

  (setopt bourdet-notification-types '(permission-request idle done))

  (when (modulep! :ui popup)
    (set-popup-rule! '(derived-mode . bourdet-mode)
                     :side 'right :width 101 :height 0.5 :vslot 0 :slot 1
                     :select t :quit nil :ttl nil))

  (setopt bourdet-stream-partial t)
  (setopt bourdet--sync-custom-title t)
  (setopt bourdet-model-remap nil)

  (when (and (fboundp 'ns-notification-usable-p) (ns-notification-usable-p))
    
    (setq my/bourdet-notification-ids (make-hash-table :test 'equal))

    (defun my/bourdet-notify (session plist)
      "Send a notification for a bourdet event."
      (when-let* ((type (plist-get plist :type))
                  (session-id (plist-get plist :id))
                  (detail (or (plist-get plist :detail) ""))
                  (title (let* ((dir (bourdet-session-cwd session))
                                (project (and dir (project-current nil dir)))
                                (project-name (and project (project-name project)))
                                (session-name (bourdet-session-name session))
                                (parts))
                           (when session-name (push session-name parts))
                           (when project-name (push project-name parts))
                           (if parts (string-join parts ": ") ""))))

        (puthash session-id
                 (ns-notification-notify :title "Bourdet" :subtitle title
                                         :body (or detail type)
                                         :group "emacs-bourdet"
                                         :on-action (lambda (_id _key)
                                                      (bourdet-focus-notification (plist-get plist :id))))
                 my/bourdet-notification-ids)))

    (defun my/bourdet-notify-clear (session plist)
      "Remove the notification for a cleared bourdet event."
      (when-let* ((session-id (plist-get plist :id))
                  (id (gethash session-id my/bourdet-notification-ids)))
        (ns-notification-close id)
        (remhash session-id my/bourdet-notification-ids)))

    (add-hook 'bourdet-notification-functions #'my/bourdet-notify)
    (add-hook 'bourdet-notification-clear-functions #'my/bourdet-notify-clear)))

(use-package! clutch
  :commands (clutch-mode clutch-query-console clutch-query-sqlite-file)
  :config
  (setopt clutch-connect-timeout-seconds 10
          clutch-read-idle-timeout-seconds 30
          clutch-query-timeout-seconds 20
          clutch-jdbc-rpc-timeout-seconds 15
          clutch-jdbc-validate-after-idle-seconds 300)

  (defun my/clutch-result-copy-cell-value ()
    "Copy the full value of the clutch result cell at point to the kill ring.
The value is formatted as `clutch--format-value' formats it for display,
without the CSV/TSV quoting that `clutch-result-copy-dispatch' applies.  A
NULL value is copied as \"NULL\"."
    (interactive)
    (pcase-let ((`(,_ridx ,_cidx ,val) (or (clutch--cell-at-point)
                                            (user-error "No cell at point"))))
      (let ((text (clutch--format-value (clutch-db-require-complete-value val))))
        (kill-new text)
        (message "Copied %d character%s" (length text)
                 (if (= (length text) 1) "" "s")))))

  (map! :leader
        :desc "clutch query console"
        :n "o q" #'clutch-query-console)

  (map! :localleader
        :map clutch-mode-map
        (:prefix ("e" . "execute")
                 "e" #'clutch-execute-dwim
                 "r" #'clutch-execute-region
                 "b" #'clutch-execute-buffer
                 "p" #'clutch-preview-execution-sql)
        (:prefix ("t" . "transaction")
                 "c" #'clutch-commit
                 "r" #'clutch-rollback
                 "a" #'clutch-toggle-auto-commit)
        "c" #'clutch-connect
        "s" #'clutch-switch-schema
        "S" #'clutch-refresh-schema
        "j" #'clutch-jump
        "d" #'clutch-describe-dwim
        "o" #'clutch-act-dwim
        "?" #'clutch-dispatch)

  ;; clutch has no evil support, and evil's normal-state keys hide most of its
  ;; one-letter keys.  In the read-only buffers, clutch's own key is restored
  ;; where evil's key is an editing command (disabled there) or a motion with no
  ;; use in a table.  Otherwise the command moves to another key, so that evil
  ;; motions, search and visual selection keep working.  The `g?' / `C-c ?'
  ;; menus show clutch's own keys.
  (map! :map clutch-result-mode-map
        :n "RET"   #'clutch-result-open-record
        :n "TAB"   #'clutch-result-next-cell
        :n "<tab>" #'clutch-result-next-cell
        :n "gc"     #'clutch-result-goto-column
        :n "{"     #'clutch-result-first-column
        :n "}"     #'clutch-result-last-column
        :n "]]"    #'clutch-result-next-page
        :n "[["    #'clutch-result-prev-page
        :n "zl"    #'clutch-result-scroll-right
        :n "zh"    #'clutch-result-scroll-left
        :n "zf"    #'clutch-result-fullscreen-toggle
        :n "="     #'clutch-result-widen-column
        :n "-"     #'clutch-result-narrow-column
        :n "#"     #'clutch-result-count-total
        :n "s"     #'clutch-result-sort-by-column
        :n "F"     #'clutch-result-filter
        :n "W"     #'clutch-result-apply-filter
        :n "o"     #'clutch-result-view-value
        :n "Y"     #'my/clutch-result-copy-cell-value
        :n "K"     #'clutch-result-column-info
        :n "|"     #'clutch-result-shell-command-on-cell
        :n "E"     #'clutch-result-export
        :n "i"     #'clutch-result-insert-row
        :n "I"     #'clutch-clone-row-to-insert
        :n "g?"    #'clutch-result-dispatch
        ;; These act on the region when it is active.
        :nv "c"    #'clutch-result-copy-dispatch
        :nv "d"    #'clutch-result-delete-rows
        :nv "A"    #'clutch-result-aggregate)

  (map! :map clutch-record-mode-map
        :n "RET" #'clutch-record-toggle-expand
        :n "]]"  #'clutch-record-next-row
        :n "[["  #'clutch-record-prev-row
        :n "o"   #'clutch-record-view-value
        :n "I"   #'clutch-clone-row-to-insert
        :n "g?"  #'clutch-record-dispatch)

  (map! :map clutch-describe-mode-map
        :n "s" #'clutch-object-show-ddl-or-source)

  (map! :map clutch--result-insert-major-mode-map
        :n "RET"   #'clutch-result-insert-submit-field
        :n "TAB"   #'clutch-result-insert-next-field
        :n "<tab>" #'clutch-result-insert-next-field
        :n "ZZ"    #'clutch-result-insert-stage
        :n "ZQ"    #'clutch-result-insert-cancel)

  ;; clutch enables these minor modes from inside commands.  Bindings tied to
  ;; the mode symbol apply at once, without waiting for
  ;; `evil-normalize-keymaps'.
  (evil-define-minor-mode-key 'normal 'clutch-refine-mode
    "m" #'clutch-refine-toggle-row
    "x" #'clutch-refine-toggle-col
    (kbd "RET") #'clutch-refine-confirm)

  (evil-define-minor-mode-key 'normal 'clutch--result-edit-mode
    "ZZ" #'clutch-result-edit-finish
    "ZQ" #'clutch-result-edit-cancel)

  (evil-define-minor-mode-key 'normal 'clutch--result-insert-json-mode
    "ZZ" #'clutch-result-insert-json-finish
    "ZQ" #'clutch-result-insert-json-cancel))

(use-package zig-mode
  :mode ("\\.\\(zig\\|zon\\)\\'" . zig-mode))

(use-package pretty-tables-for-markdown
  :hook (markdown-ts-mode-hook . pretty-tables-for-markdown-mode))

(use-package pretty-tables-for-org
  :hook (org-mode-hook . pretty-tables-for-org-mode))

(defun my/editing-area-window (&rest _)
  "Return the most recently used live window that is not a side window.
Suitable as a `some-window' action alist entry: `get-mru-window' happily
returns a side window, which is rarely where you want to land."
  (car (sort (seq-remove (lambda (w) (window-parameter w 'window-side))
                         (window-list nil 'never-minibuf))
             :key #'window-use-time :lessp #'>)))

;; trad emacs buffer display setup
(unless (modulep! :ui popup)
  ;; left top right bottom
  (setopt window-sides-slots '(3 2 3 2))
  (setopt window-min-width 101)

  (setopt
   display-buffer-alist

   `(((or
       (category . comint)
       (category . terminal)
       (derived-mode . vterm-mode)
       (derived-mode . gterm-mode)
       (derived-mode . ghostel-mode)
       (derived-mode . compilation-mode)
       (derived-mode . cider-repl-mode)
       ,(rx bol "*vterm"))

      display-buffer-in-side-window
      (side . right)
      (slot . -1)
      (window-width . 101))

     ((derived-mode . bourdet-mode)
      (display-buffer-in-side-window)
      (side . right)
      (slot . 1)
      (window-width . 101))

     ;; Emacs 31 routes xref jumps through `display-buffer' under this category.
     ;; Land them in the editing area, so jumping from a terminal or compilation
     ;; side window doesn't replace that window's buffer.
     ((category . xref-jump)
      (display-buffer-reuse-window
       display-buffer-use-some-window)
      (some-window . my/editing-area-window))

     ((or
       (category . help)
       (derived-mode . help-mode)
       (derived-mode . helpful-mode)
       (derived-mode . Info-mode)
       (derived-mode . profiler-report-mode))
      (display-buffer-reuse-mode-window
       display-buffer-in-side-window)
      (side . bottom)))))

(require 'inheritenv)
(defmacro my/enable-git (&rest body)
  `(with-environment-variables (("gitforceinjj" "1"))
     (inheritenv ,@body)))

(defmacro my/enable-git-in (fn)
  `(define-advice ,fn (:around (oldfun) my/enable-git)
     (my/enable-git (funcall oldfun))))

(with-eval-after-load 'browse-at-remote
  (my/enable-git-in browse-at-remote-get-url))

;;; doom modules config

;; popup currently disabled, i think it's not helpful on balance
;; see above for trad config
(when (modulep! :ui popup)
  (defun my/disable-popup-close-on-esc ()
    (remove-hook 'doom-escape-hook #'+popup-close-on-escape-h))

  (add-hook! +popup-mode :append #'my/disable-popup-close-on-esc)

  ;; disable modeline management by popup module
  (remove-hook '+popup-buffer-mode-hook #'+popup-set-modeline-on-enable-h)

  (setq +popup-defaults
        (list :side   'bottom
              :height #'+popup-shrink-to-fit
              :width  100
              :quit   t
              :modeline t
              :select t
              :ttl    5))

  (after! vterm
    (set-popup-rule!
     '(or . ((derived-mode . vterm-mode) "^\\*vterm"))
     :side 'right :width 101 :height 0.5 :vslot 0 :slot 0 :select t :quit nil :ttl nil))

  (after! eat
    (defun my/eat-buffer-p (bn &rest _)
      (when-let* ((buffer (window-normalize-buffer bn)))
        (with-current-buffer buffer
          (derived-mode-p 'eat-mode))))
    (set-popup-rule! #'my/eat-buffer-p
                     :side 'right :width 101 :vslot 0 :slot 0 :select t :quit nil :ttl nil))

  (defun my/compilation-buffer-p (bn &rest _)
    (let ((buffer (window-normalize-buffer bn)))
      (when buffer
        (with-current-buffer buffer
          (derived-mode-p 'compilation-mode)))))

  (set-popup-rule!
   #'my/compilation-buffer-p
   :side 'right :width 81 :modeline t :select t :ttl 0)

  (set-popup-rule! '(derived-mode . diff-mode) :height 0.5))

(when (modulep! :editor word-wrap)
  (add-hook! (prog-mode text-mode) #'+word-wrap-mode))

;; this looks like it's crashing emacs on startup. dunno why
;;(when (modulep! :editor word-wrap)
;;  (+global-word-wrap-mode 1))

;; after popup setup
(when (boundp 'project-per-tab-mode)
  (project-per-tab-mode)
  (after! tab-bar
    (map!
     :desc "Switch tab"
     "s-;" #'tab-switch

     :leader
     :desc "Switch tab"
     ";" #'tab-switch)))

;;; 
;;; EXPERIMENTS
;;; 

;; (progn
;;   (use-package! bourdet
;;     :bind-keymap (("C-c C-'" . bourdet-command-map))
;;     :config
;;     (setopt bourdet--sync-custom-title t)
;;     (setopt bourdet-stream-partial t)
;;     (set-popup-rule! '(derived-mode . bourdet-mode)
;;       :side 'right :width 101 :height 0.5 :vslot 0 :slot 1
;;       :select t :quit nil :ttl nil)))


;;;
;;; DIAGNOSTICS
;;;

;; Line-number flicker investigation.
;;
;; Observation: during a flicker the numbers shown are correct for the buffer,
;; so `display-line-numbers' really does evaluate to truthy in that buffer at
;; that moment — this is a real state change, not a redisplay artifact.
;;
;; The previous `display-warning'-based watcher was too easy to miss: warnings
;; can be dismissed, buried, or suppressed, and a two-event flicker (on → off
;; within one command) can flash through without a surviving log.  The version
;; below writes every event directly to `my/line-numbers-log-file' so traces
;; are lossless and tailable from another terminal:
;;
;;     tail -f ~/dln-trace.log
;;
;; Enable with `M-x my/watch-line-numbers-mode'.  It is enabled at the bottom
;; of this block by default; toggle off when finished.

(defvar my/line-numbers-log-file
  (expand-file-name "dln-trace.log" "~")
  "Path to the line-numbers diagnostic log file.")

(defun my/line-numbers--log (fmt &rest args)
  "Append a timestamped line to `my/line-numbers-log-file'."
  (condition-case err
      (write-region
       (concat (format-time-string "%FT%T.%3N ")
               (apply #'format fmt args)
               "\n")
       nil my/line-numbers-log-file t 0)
    (error (message "my/line-numbers log error: %S" err))))

(defun my/line-numbers--buffer-context ()
  "Return a short string describing the current buffer's dln state."
  (format "buf=%S mode=%S dln=%S type=%S local-dln=%S local-type=%S mode-on=%S"
          (buffer-name)
          major-mode
          (bound-and-true-p display-line-numbers)
          (bound-and-true-p display-line-numbers-type)
          (local-variable-p 'display-line-numbers)
          (local-variable-p 'display-line-numbers-type)
          (bound-and-true-p display-line-numbers-mode)))

(defun my/line-numbers--variable-watcher (sym val op where)
  "Log every set of a watched display-line-numbers variable.
SYM is the variable symbol, VAL the new value, OP the operation,
WHERE the buffer for buffer-local sets or nil for default sets."
  (when (eq op 'set)
    (let ((ctx (cond
                ((null where) "DEFAULT")
                ((buffer-live-p where)
                 (with-current-buffer where
                   (format "local buf=%S mode=%S" (buffer-name) major-mode)))
                (t (format "%S" where)))))
      (my/line-numbers--log "VAR %s <- %S (%s)\n%s"
                            sym val ctx (backtrace-to-string)))))

(defun my/line-numbers--mode-before (&optional arg)
  "Log entry to `display-line-numbers-mode' with ARG."
  (my/line-numbers--log "MODE-BEFORE arg=%S %s"
                        arg (my/line-numbers--buffer-context)))

(defun my/line-numbers--mode-after (&rest _)
  "Log exit from `display-line-numbers-mode'."
  (my/line-numbers--log "MODE-AFTER  %s"
                        (my/line-numbers--buffer-context)))

(defun my/line-numbers--turn-on-before (&rest _)
  "Log entry to `display-line-numbers--turn-on'."
  (my/line-numbers--log "TURN-ON-BEFORE %s"
                        (my/line-numbers--buffer-context)))

(defun my/line-numbers--turn-on-after (&rest _)
  "Log exit from `display-line-numbers--turn-on'."
  (my/line-numbers--log "TURN-ON-AFTER  %s"
                        (my/line-numbers--buffer-context)))

(defun my/line-numbers--post-command-scan ()
  "Log any displayed non-code buffer whose `display-line-numbers' is truthy."
  (dolist (w (window-list-1 nil nil t))
    (when-let* ((buf (window-buffer w))
                ((buffer-live-p buf)))
      (with-current-buffer buf
        (when (and (bound-and-true-p display-line-numbers)
                   (not (derived-mode-p 'prog-mode 'text-mode 'conf-mode)))
          (my/line-numbers--log "POST-CMD non-code buffer shows dln: cmd=%S %s"
                                this-command (my/line-numbers--buffer-context)))))))

(defun my/line-numbers--focus-change ()
  "Log focus state transitions and the selected buffer's dln state."
  (my/line-numbers--log "FOCUS state=%S %s"
                        (frame-focus-state)
                        (my/line-numbers--buffer-context)))

(defun my/line-numbers--set-window-margins-advice (window &rest args)
  "Log calls to `set-window-margins' with WINDOW and ARGS."
  (when (window-live-p window)
    (let ((buf (window-buffer window)))
      (my/line-numbers--log "SET-MARGINS win=%S buf=%S args=%S\n%s"
                            window (buffer-name buf) args
                            (backtrace-to-string)))))

(defun my/line-numbers--set-window-buffer-advice (window buffer &rest _)
  "Log calls to `set-window-buffer' with WINDOW and BUFFER."
  (my/line-numbers--log "SET-WIN-BUFFER win=%S buf=%S\n%s"
                        window
                        (if (bufferp buffer) (buffer-name buffer) buffer)
                        (backtrace-to-string)))

(defun my/line-numbers--window-conf-change ()
  "Log window-configuration-change events."
  (my/line-numbers--log "WINDOW-CONF-CHANGE frame=%S windows=%S"
                        (selected-frame)
                        (mapcar (lambda (w)
                                  (list (buffer-name (window-buffer w))
                                        (window-margins w)))
                                (window-list-1 nil nil t))))

(defvar my/line-numbers--poll-timer nil
  "Handle for the poll timer used by the watcher.")

(defvar my/line-numbers--last-poll-state nil
  "Last recorded window state from the poll timer, for change detection.")

(defun my/line-numbers--poll ()
  "Scan every window; log any transition in dln-truthiness or margins."
  (let ((now (mapcar (lambda (w)
                       (let ((buf (window-buffer w)))
                         (list w
                               (buffer-name buf)
                               (with-current-buffer buf
                                 (bound-and-true-p display-line-numbers))
                               (window-margins w))))
                     (window-list-1 nil nil t))))
    (unless (equal now my/line-numbers--last-poll-state)
      (my/line-numbers--log "POLL-CHANGE prev=%S now=%S"
                            my/line-numbers--last-poll-state now)
      (setq my/line-numbers--last-poll-state now))))

(define-minor-mode my/watch-line-numbers-mode
  "Write line-number state changes to `my/line-numbers-log-file'."
  :global t
  :lighter " WatchLN"
  (cond
   (my/watch-line-numbers-mode
    (my/line-numbers--log "=== watcher ENABLED ===")
    (add-variable-watcher 'display-line-numbers
                          #'my/line-numbers--variable-watcher)
    (add-variable-watcher 'display-line-numbers-type
                          #'my/line-numbers--variable-watcher)
    (advice-add 'display-line-numbers-mode :before
                #'my/line-numbers--mode-before)
    (advice-add 'display-line-numbers-mode :after
                #'my/line-numbers--mode-after)
    (when (fboundp 'display-line-numbers--turn-on)
      (advice-add 'display-line-numbers--turn-on :before
                  #'my/line-numbers--turn-on-before)
      (advice-add 'display-line-numbers--turn-on :after
                  #'my/line-numbers--turn-on-after))
    (add-hook 'post-command-hook #'my/line-numbers--post-command-scan)
    (add-function :after after-focus-change-function
                  #'my/line-numbers--focus-change)
    (advice-add 'set-window-margins :before
                #'my/line-numbers--set-window-margins-advice)
    (advice-add 'set-window-buffer :before
                #'my/line-numbers--set-window-buffer-advice)
    (add-hook 'window-configuration-change-hook
              #'my/line-numbers--window-conf-change)
    (setq my/line-numbers--last-poll-state nil)
    (setq my/line-numbers--poll-timer
          (run-with-timer 0 0.02 #'my/line-numbers--poll)))
   (t
    (my/line-numbers--log "=== watcher DISABLED ===")
    (remove-variable-watcher 'display-line-numbers
                             #'my/line-numbers--variable-watcher)
    (remove-variable-watcher 'display-line-numbers-type
                             #'my/line-numbers--variable-watcher)
    (advice-remove 'display-line-numbers-mode #'my/line-numbers--mode-before)
    (advice-remove 'display-line-numbers-mode #'my/line-numbers--mode-after)
    (when (fboundp 'display-line-numbers--turn-on)
      (advice-remove 'display-line-numbers--turn-on
                     #'my/line-numbers--turn-on-before)
      (advice-remove 'display-line-numbers--turn-on
                     #'my/line-numbers--turn-on-after))
    (remove-hook 'post-command-hook #'my/line-numbers--post-command-scan)
    (remove-function after-focus-change-function
                     #'my/line-numbers--focus-change)
    (advice-remove 'set-window-margins
                   #'my/line-numbers--set-window-margins-advice)
    (advice-remove 'set-window-buffer
                   #'my/line-numbers--set-window-buffer-advice)
    (remove-hook 'window-configuration-change-hook
                 #'my/line-numbers--window-conf-change)
    (when (timerp my/line-numbers--poll-timer)
      (cancel-timer my/line-numbers--poll-timer))
    (setq my/line-numbers--poll-timer nil))))

(defun my/force-line-numbers-off ()
  (interactive)
  (add-hook 'doom-switch-buffer-hook
            (defun my/suppress-line-numbers-in-special-buffers-h ()
              (unless (derived-mode-p 'prog-mode 'text-mode 'conf-mode)
                (display-line-numbers-mode -1)))))

;; (my/watch-line-numbers-mode 1)

;; END DIAGNOSTICS

;;;
;;; LINE-NUMBERS FLICKER WORKAROUND
;;;

;; Targets a redisplay bug on macOS NS where a non-code buffer renders a
;; line-number margin whose state appears to leak from another visible
;; code-buffer window.  The lisp variables stay nil throughout; the bad
;; state persists across non-command redisplay passes (`force-window-update',
;; `redisplay', idle timers) and only clears when the next command-driven
;; redisplay runs.
;;
;; The diagnostic watcher above fully suppresses it.  Its dominant
;; between-flicker effect is a `post-command-hook' that walks every live
;; window and momentarily selects each one's buffer.  That is apparently
;; enough to keep the per-window display state from going stale.  This
;; mitigation is the same action, stripped of the watcher's logging,
;; advice, and timers.

(defun my/line-numbers--null-watcher (&rest _)
  "No-op variable watcher."
  nil)

(define-minor-mode my/line-numbers-flicker-workaround-mode
  "Mitigate the line-number margin flicker via a null variable watcher."
  :global t
  (if my/line-numbers-flicker-workaround-mode
      (add-variable-watcher 'display-line-numbers
                            #'my/line-numbers--null-watcher)
    (remove-variable-watcher 'display-line-numbers
                             #'my/line-numbers--null-watcher)))

;; (my/line-numbers-flicker-workaround-mode 1)

(load (concat doom-user-dir "config-local.el") t)

(with-eval-after-load 'server
  (setopt server-window #'pop-to-buffer)
  (when (not (server-running-p server-name))
    (server-start)))
