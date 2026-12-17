;;; init-core.el --- Built-in defaults, environment, global keys -*- lexical-binding: t; -*-

;;; Environment

;; A GUI Emacs (or the daemon) does not inherit the login shell's PATH.
(use-package exec-path-from-shell
  :if (or (display-graphic-p) (daemonp))
  :config (exec-path-from-shell-initialize))

;; Some tools insist on DISPLAY; only fill it in, never override a real one.
(unless (getenv "DISPLAY")
  (setenv "DISPLAY" ":0"))

;;; Personal keymaps

(defvar-keymap my/help-map :doc "Personal help commands, under C-h d.")
(keymap-set help-map "d" my/help-map)

(defvar-keymap my/open-map :doc "Things to open, under C-c o.")
(keymap-global-set "C-c o" my/open-map)

(defun my/open-emacs-config ()
  "Open the Emacs configuration file."
  (interactive)
  (find-file user-init-file))

(keymap-set my/help-map "c" #'my/open-emacs-config)

;;; Defaults

(use-package emacs
  :ensure nil
  :custom
  (use-short-answers t)
  (isearch-lazy-count t)
  (display-line-numbers-type 'relative)
  (window-sides-vertical t)
  (save-interprogram-paste-before-kill t)
  (help-window-select t)
  (reb-re-syntax 'string)
  (ffap-machine-p-known 'reject)
  (redisplay-skip-fontification-on-input t)
  (backup-directory-alist `((".*" . ,temporary-file-directory)))
  (auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))
  :bind
  (("C-x K" . kill-current-buffer)
   ("C-x O" . other-frame)
   ([remap list-buffers] . ibuffer)
   ("M-<tab>" . nil)
   ("C-M-i" . nil)
   ("C-z" . nil))
  :hook
  (after-save . executable-make-buffer-file-executable-if-script-p)
  :config
  (which-key-mode 1)
  (electric-pair-mode 1)
  (delete-selection-mode 1)
  (global-auto-revert-mode 1)
  (global-visual-line-mode 1)
  (global-so-long-mode 1)
  (xterm-mouse-mode 1)
  (repeat-mode 1)
  (global-display-line-numbers-mode 1)

  ;; Plain variables, not options: `setq' rather than :custom.
  (setq read-process-output-max (* 4 1024 1024)
        eshell-banner-message ""
        bidi-inhibit-bpa t)
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)
  (put 'erase-buffer 'disabled nil))

(defun my/disable-line-numbers ()
  "Disable `display-line-numbers-mode' in the current buffer."
  (display-line-numbers-mode -1))

;;; Persistence

(use-package savehist
  :ensure nil
  :config (savehist-mode 1))

(use-package saveplace
  :ensure nil
  :preface
  (defun my/recenter-after-save-place (&rest _)
    "Recenter point after `save-place' restores position."
    (when buffer-file-name (ignore-errors (recenter))))
  :config
  (save-place-mode 1)
  (advice-add 'save-place-find-file-hook :after #'my/recenter-after-save-place))

;;; Credentials

(use-package auth-source
  :ensure nil
  :custom
  (auth-sources '("~/.authinfo")))

;;; Remote files

(use-package tramp
  :ensure nil
  :custom
  (tramp-verbose 1)
  (tramp-auto-save-directory "~/tmp/tramp-autosave/")
  ;; Inline method: reuses the one connection instead of shelling out to
  ;; scp for every file above `tramp-copy-size-limit'.
  (tramp-default-method "ssh")
  ;; Let ~/.ssh/config own multiplexing.  Tramp otherwise injects its own
  ;; -o ControlMaster/-o ControlPath and we lose ControlPersist.
  (tramp-use-ssh-controlmaster-options nil)
  ;; auth-source lookups run on every completion candidate.
  (tramp-completion-use-auth-sources nil)
  ;; No .#lock round-trips on remote files.
  (remote-file-name-inhibit-locks t)
  ;; Default is 10s, which re-stats constantly over a high-latency link.
  (remote-file-name-inhibit-cache 60)
  :config
  (setq vc-ignore-dir-regexp
        (format "\\(%s\\)\\|\\(%s\\)"
                vc-ignore-dir-regexp
                tramp-file-name-regexp))
  ;; NOTE: `tramp-direct-async-process' is deliberately NOT enabled.  It
  ;; bypasses tramp's remote shell wrapper and hands sshd a POSIX string,
  ;;   cd DIR && ( env VAR=v ... cmd )
  ;; which sshd runs through the *login* shell.  Every host in
  ;; ~/.ssh/config now runs fish, and fish reads "( ... )" as command
  ;; substitution rather than a subshell, so this dies with
  ;;   fish: command substitutions not allowed here
  ;; before the command ever runs.  Only re-enable it, per-host via a
  ;; :machine criterion, for a host whose login shell is POSIX.
  )

(provide 'init-core)
;;; init-core.el ends here
