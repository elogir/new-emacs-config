;;; init-dev.el --- Projects, building, diagnostics, git -*- lexical-binding: t; -*-

;;; Projects & building

(defvar my/project-commands (make-hash-table :test 'equal)
  "Last command per (KIND . PROJECT-ROOT), see `my/project-run-cached'.")

(defun my/project-run-cached (kind prompt default reprompt)
  "Run a KIND command from the project root in a `ghostel-compile' buffer.
The command is remembered per project and KIND.  Ask for it with PROMPT,
seeded with the last one or DEFAULT, the first time or when REPROMPT."
  (let* ((default-directory (project-root (project-current t)))
         (key (cons kind default-directory))
         (last (gethash key my/project-commands))
         (command (if (or reprompt (not last))
                      (read-shell-command prompt (or last default))
                    last)))
    (puthash key command my/project-commands)
    (ghostel-compile command)))

(defun my/project-compile (&optional prompt)
  "Compile the current project with its last compile command.
With prefix argument PROMPT, edit the command first."
  (interactive "P")
  (my/project-run-cached 'compile "Compile command: " compile-command prompt))

(defun my/project-run (&optional prompt)
  "Run the current project with its last run command.
With prefix argument PROMPT, edit the command first."
  (interactive "P")
  (my/project-run-cached 'run "Run command: " nil prompt))

(use-package project
  :ensure nil
  :custom
  (project-switch-commands
   '((project-find-file "Find file" "f")
     (project-dired "Dired" "d")
     (ghostel-project "Terminal" "t")
     (magit-project-status "Magit" "m")
     (consult-ripgrep "Ripgrep" "s")))
  :bind
  (:map prog-mode-map
        ("C-c C-c" . my/project-compile)
        ("C-c C-v" . my/project-run)))

(use-package ansi-color
  :ensure nil
  :hook (compilation-filter . ansi-color-compilation-filter))

(use-package compile
  :ensure nil
  :custom
  ;; Follow output as it streams (also honoured by `ghostel-compile').
  (compilation-scroll-output t))

;;; Diagnostics

(use-package flymake
  :ensure nil
  :bind
  (([remap next-error] . flymake-goto-next-error)
   ([remap previous-error] . flymake-goto-prev-error)))

;;; Git

(use-package magit
  :bind ("C-x g" . magit-status)
  :config
  ;; Snapshot uncommitted work to refs/wip/* before Magit changes the
  ;; worktree or index; recover with M-x magit-wip-log.
  (magit-wip-mode 1))

;; Syntax-highlighted Magit diffs through delta (needs the `delta'
;; binary: brew install git-delta).  Staging still works as usual.
(use-package magit-delta
  :if (executable-find "delta")
  :hook (magit-mode . magit-delta-mode)
  :config
  ;; Own added/removed backgrounds instead of delta's defaults (whose red
  ;; is too dark), keeping its syntax colours: green #3fb950 and red
  ;; #f85149 mixed into the theme's background (#1d1f21) at 22% for
  ;; lines and 50% for the changed words.
  (setq magit-delta-delta-args
        `("--max-line-distance" "0.6"
          "--true-color" ,(if xterm-color--support-truecolor "always" "never")
          "--color-only"
          "--plus-style" "syntax #244129"
          "--plus-emph-style" "syntax #2e6c38"
          "--minus-style" "syntax #4d2a2a"
          "--minus-emph-style" "syntax #8a3835")))

;; TODO/FIXME comments as a section in the Magit status buffer
;; (needs `rg').  Only "KEYWORD:" or "KEYWORD(who):" forms count.
(use-package magit-todos
  :after magit
  :config (magit-todos-mode 1))

;; Uncommitted changes in the fringe of file buffers and in Dired.
;; C-x v [ / ] move between hunks, C-x v * shows one, C-x v n reverts
;; it, C-x v S stages it.
(use-package diff-hl
  :demand t
  :hook ((magit-post-refresh . diff-hl-magit-post-refresh)
         (dired-mode . diff-hl-dired-mode))
  :config
  ;; Thin bars instead of blocks filling the whole fringe: a 3-pixel
  ;; bar (one 1 bit per pixel, leftmost first) repeated down the line,
  ;; and a small wedge where lines were deleted.
  (define-fringe-bitmap 'my/diff-hl-bar [#b11100000] nil nil '(center t))
  (define-fringe-bitmap 'my/diff-hl-delete
    [#b10000000 #b11000000 #b11100000 #b11110000] nil nil 'bottom)
  (setq diff-hl-fringe-bmp-function
        (lambda (type _pos)
          (if (eq type 'delete) 'my/diff-hl-delete 'my/diff-hl-bar)))
  ;; doom-themes also paints these faces' background, which fills the
  ;; fringe whatever the bitmap; keep only the foreground colour.
  (custom-theme-set-faces
   'user
   '(diff-hl-insert ((t :background unspecified)))
   '(diff-hl-change ((t :background unspecified)))
   '(diff-hl-delete ((t :background unspecified))))
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1))             ; update as you type, not on save

;; Step through a file's history: M-x git-timemachine.
(use-package git-timemachine
  :commands git-timemachine)

;; GitLens-style blame: author, date and commit message at the end of
;; the current line after a short pause.  Off by default: C-c b toggles
;; it everywhere, M-x blamer-mode in one buffer.
(use-package blamer
  :bind (("C-c b" . global-blamer-mode)
         ("C-c B" . my/show-line-commit))
  :custom
  (blamer-idle-time 0.2)
  ;; "Async" here means starting a separate Emacs process for each git
  ;; call, two per line change, which is most of the delay.  Run git
  ;; directly instead: a one-line blame is usually instant.
  (blamer-enable-async-execution-p nil)
  (blamer-min-offset 40)                ; columns of code before it starts
  (blamer-type 'visual)                 ; current line only
  (blamer-show-avatar-p nil)
  (blamer-max-commit-message-length 100) ; default 30 cuts most titles
  ;; Click the blame text to open its commit.  Bound on the press, not
  ;; the release: by the release Emacs has moved point, and blamer
  ;; removes its text when point lands on another line.  The release is
  ;; then swallowed so it doesn't move point back in the old window.
  (blamer-bindings '(("<down-mouse-1>" . my/blamer-show-commit)
                     ("<mouse-1>" . ignore)))
  :config
  (defun my/magit-show-commit-if-real (hash)
    "Show commit HASH in Magit, unless it is the all-zero uncommitted one."
    (if (or (null hash) (string-match-p "\\`0+\\'" hash))
        (user-error "This line isn't committed yet")
      (magit-show-commit hash)))

  (defun my/blamer-show-commit (commit-info)
    "Open the commit in blamer's COMMIT-INFO in Magit."
    (my/magit-show-commit-if-real (plist-get commit-info :commit-hash)))

  (defun my/show-line-commit ()
    "Open the commit that last changed the current line in Magit."
    (interactive)
    (require 'magit)
    (let* ((file (or buffer-file-name (user-error "Not visiting a file")))
           (line (line-number-at-pos))
           (blame (magit-git-string "blame" "--porcelain"
                                    "-L" (format "%d,%d" line line)
                                    "--" (file-name-nondirectory file))))
      (my/magit-show-commit-if-real (car (split-string (or blame ""))))))

  ;; Theme's comment colour instead of blamer's fixed blue.
  (custom-theme-set-faces
   'user
   '(blamer-face ((t :foreground unspecified :background unspecified
                     :inherit font-lock-comment-face :italic t)))))

;; Ediff: buffers side by side (Emacs calls that a horizontal split),
;; control panel in the same frame instead of a separate one.
(use-package ediff
  :ensure nil
  :custom
  (ediff-split-window-function #'split-window-horizontally)
  (ediff-window-setup-function #'ediff-setup-windows-plain))

;; Ediff hunks: old (A) in red, new (B, and C in Magit's 3-way stage
;; view) in green.  Foreground left alone so syntax colours show
;; through.  Set in the `user' theme so it survives theme switches.
(let ((red   '((current . "#4b1818") (fine . "#8b2525") (other . "#331515")))
      (green '((current . "#1a3d1a") (fine . "#2e6b2e") (other . "#153015"))))
  (apply #'custom-theme-set-faces 'user
         (mapcan
          (lambda (buf)
            (let ((colours (if (equal buf "A") red green)))
              (mapcar
               (lambda (kind)
                 (let ((bg (alist-get (if (memq kind '(even odd)) 'other kind)
                                      colours)))
                   `(,(intern (format "ediff-%s-diff-%s" kind buf))
                     ((t :background ,bg :foreground unspecified
                         :inherit nil :extend t)))))
               '(current fine even odd))))
          '("A" "B" "C"))))

(use-package forge
  :after magit
  :config
  ;; Draft pull-requests: hidden from lists by default, toggled with -d
  ;; in N m f (`forge-topics-menu').
  (defvar my/forge-hide-draft-pullreqs t
    "When non-nil, hide draft pull-requests in Forge topic lists.")

  (defvar my/forge--refreshing nil
    "Non-nil while a Magit or Forge buffer is being redrawn.")

  ;; Filter only while a buffer is redrawn (status sections, topic list
  ;; buffers), not every `forge--list-topics' call: completion uses it
  ;; too, and drafts should still be reachable by `forge-visit-pullreq'
  ;; and `forge-checkout-pullreq'.
  (define-advice magit-refresh-buffer (:around (fn &rest args) my/forge-drafts)
    (let ((my/forge--refreshing t))
      (apply fn args)))

  (define-advice forge--list-topics (:filter-return (topics) my/hide-drafts)
    (if (and my/forge--refreshing my/forge-hide-draft-pullreqs)
        (seq-remove (lambda (topic)
                      (and (forge-pullreq-p topic) (oref topic draft-p)))
                    topics)
      topics))

  (transient-define-suffix my/forge-toggle-draft-pullreqs ()
    "Toggle whether draft pull-requests are shown, then refresh."
    :transient t
    :description
    (lambda ()
      (concat "drafts "
              (propertize (if my/forge-hide-draft-pullreqs "hidden" "shown")
                          'face 'transient-value)))
    (interactive)
    (setq my/forge-hide-draft-pullreqs (not my/forge-hide-draft-pullreqs))
    (forge-refresh-buffer))
  ;; Menu-only: keep it out of M-x.
  (put 'my/forge-toggle-draft-pullreqs
       'completion-predicate #'transient--suffix-only)

  (with-eval-after-load 'forge-topics
    (transient-append-suffix 'forge-topics-menu "-s"
      '("-d" my/forge-toggle-draft-pullreqs)))

  ;; The zml org rejects classic personal access tokens but accepts
  ;; OAuth App tokens, which is what the gh CLI holds.  Ask gh, so there
  ;; is no token to copy into ~/.authinfo or keep in sync; fall back to
  ;; auth-source when gh is missing or logged out.
  (define-advice ghub--token (:before-until (host &rest _) gh-cli)
    "Use `gh auth token' for github.com."
    (when (equal host "api.github.com")
      (ignore-errors
        (car (process-lines "gh" "auth" "token" "--hostname" "github.com"))))))

(use-package gptel-commit
  :after git-commit
  :custom
  (gptel-commit-use-claude-code t)
  (gptel-commit-prompt
   "You are an expert at writing Git commits. Your job is to write a short clear commit message that summarizes the changes.

If you can accurately express the change in just the subject line, don't include anything in the message body. Only use the body when it is providing *useful* information.

Don't repeat information from the subject line in the message body.

Only return the commit message in your response. Do not include any additional meta-commentary about the task. Do not include the raw diff output in the commit message.

Follow good Git style:

- Separate the subject from the body with a blank line
- Try to limit the subject line to 50 characters
- Capitalize the subject line
- Do not end the subject line with any punctuation
- Use the imperative mood in the subject line
- Wrap the body at 72 characters
- Keep the body short and concise (omit it entirely if not useful)

Also follow previous commits style
Never mention that it's written by an AI, nor mention Claude
")
  :bind (:map git-commit-mode-map
              ("C-c g" . gptel-commit)
              ("C-c G" . gptel-commit-rationale)))

;;; Code review notes

(use-package review-notes
  :ensure nil
  :commands (my/review-start my/review-comment my/review-end))

(provide 'init-dev)
;;; init-dev.el ends here
