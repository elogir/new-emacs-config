;;; init-terminal.el --- Ghostel terminals and Claude Code -*- lexical-binding: t; -*-

;;; Ghostel

(use-package ghostel
  :vc (:url "https://github.com/dakra/ghostel"
            :lisp-dir "lisp"
            :rev :newest)
  :preface
  ;; Declare so the `let's below bind dynamically even though ghostel
  ;; is not loaded yet when this file is read.
  (defvar ghostel-buffer-name)

  (defun my/ghostel-local (&optional arg)
    "Start or switch to a ghostel terminal on the local machine.
Unlike `ghostel', a remote (TRAMP) `default-directory' does not spawn a
remote shell: the terminal starts in `default-directory' when it is
already local and in \"~/\" otherwise.  These buffers use their own
`*ghostel-local*' slot so they never collide with a remote terminal.
ARG follows `ghostel''s prefix conventions."
    (interactive "P")
    (require 'ghostel)
    (let ((default-directory (if (file-remote-p default-directory)
                                 (expand-file-name "~/")
                               default-directory))
          (ghostel-buffer-name "*ghostel-local*"))
      (ghostel arg)))

  (defun my/ghostel-remote (dir &optional arg)
    "Start or switch to a ghostel terminal on a remote host.
DIR is read with TRAMP completion starting at \"/ssh:\", so TAB
completes methods, hosts from your ssh config, and remote paths; a
method/host with no path lands in the remote home directory.  Each
remote gets its own `*ghostel@METHOD:HOST*' slot.  ARG follows
`ghostel''s prefix conventions."
    (interactive (list (read-file-name "Ghostel on remote directory: " "/ssh:")
                       current-prefix-arg))
    (require 'ghostel)
    (unless (file-remote-p dir)
      (user-error "Not a remote (TRAMP) directory: %s" dir))
    (let ((default-directory
           (if (string-empty-p (file-remote-p dir 'localname))
               (concat dir "~/")
             (file-name-as-directory dir)))
          (ghostel-buffer-name
           (format "*ghostel@%s*" (string-trim (file-remote-p dir) "/" ":"))))
      (ghostel arg)))

  (defun my/ghostel-copy-mode-copy-stay ()
    "Copy the active region in copy mode without exiting copy mode."
    (interactive)
    (if (use-region-p)
        (let ((text (ghostel--clean-copy-text
                     (buffer-substring (region-beginning) (region-end)))))
          (kill-new text)
          (deactivate-mark)
          (message "Copied to kill ring"))
      (message "No region selected")))

  (defun my/ghostel-copy-mode-paste-and-exit ()
    "Exit copy mode and paste the most recent kill into the terminal."
    (interactive)
    (ghostel-readonly-exit)
    (ghostel-yank))
  :hook (ghostel-mode . my/disable-line-numbers)
  :bind
  (:map my/open-map
        ("t" . my/ghostel-local)
        ("r" . my/ghostel-remote)
        :map ghostel-readonly-mode-map
        ("M-w" . my/ghostel-copy-mode-copy-stay)
        ("C-w" . my/ghostel-copy-mode-copy-stay)
        ("C-y" . my/ghostel-copy-mode-paste-and-exit))
  :config
  ;; nil: every host in ~/.ssh/config has a permanent install in
  ;; ~/.local/share/ghostel sourced from its login-shell rc, so there is
  ;; nothing to push at launch.  Set back to t (or a shell list) for a
  ;; host that has not been set up.
  (setq ghostel-tramp-shell-integration nil)
  ;; Ask for fish by name: $SHELL, ghostel's default, is fixed at login on
  ;; macOS and keeps the pre-chsh shell until the next one.  Remote
  ;; terminals detect the login shell themselves via `getent passwd'.
  (setq ghostel-shell (or (executable-find "fish") ghostel-shell))
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))
  (add-to-list 'ghostel-eval-cmds '("open-local" my/ghostel-open-local))
  ;; The shells' `e' and `d' send absolute paths ($PWD); resolve them on
  ;; the host the terminal is on rather than on this machine.
  (setf (alist-get "find-file" ghostel-eval-cmds nil nil #'equal) '(my/ghostel-find-file)
        (alist-get "dired" ghostel-eval-cmds nil nil #'equal) '(my/ghostel-dired)))

;;; Opening terminal files in Emacs

;; `ghostel_cmd find-file' / `dired' (the shells' `e' and `d') land here.

(defun my/ghostel-find-file (&rest files)
  "Visit FILES, each resolved with `my/ghostel--anchor-file'."
  (dolist (file files)
    (find-file (my/ghostel--anchor-file file))))

(defun my/ghostel-dired (dir)
  "Open DIR in dired, resolved with `my/ghostel--anchor-file'."
  (dired (my/ghostel--anchor-file dir)))

;;; Opening terminal files on this machine

;; `ghostel_cmd open-local FILE' (aliased `o' in the shells) from any
;; terminal, local or remote, opens FILE with the desktop's opener here.

(defvar my/ghostel-open-local-directory (expand-file-name "~/Downloads/")
  "Where `my/ghostel-open-local' drops remote files before opening them.")

(defun my/ghostel--anchor-file (file)
  "Return FILE resolved against the terminal's `default-directory'.
A relative FILE is expanded against it.  An absolute FILE with no
remote part gets the directory's TRAMP prefix -- `expand-file-name'
would otherwise leave \"/tmp/x\" pointing at the local machine even
when the terminal is on a remote host."
  (let ((remote (file-remote-p default-directory)))
    (cond ((file-remote-p file) file)
          ((not (file-name-absolute-p file))
           (expand-file-name file default-directory))
          (remote (concat remote file))
          (t (expand-file-name file)))))

(defun my/ghostel--open-local-file (file)
  "Hand local FILE to the desktop opener: `open' on macOS, else `xdg-open'."
  (let ((default-directory (expand-file-name "~/")))
    (call-process (if (eq system-type 'darwin) "open" "xdg-open")
                  nil 0 nil (expand-file-name file))))

(defun my/ghostel--scp-filter (proc chunk)
  "Keep scp output in PROC's buffer and mirror its progress meter.
scp redraws the meter in place with \\r, so the last \\r/\\n-separated
piece of CHUNK is the current state; show it when it carries a percentage."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (goto-char (point-max))
      (insert chunk)))
  (let ((line (car (last (split-string chunk "[\r\n]+" t)))))
    (when (and line (string-match-p "[0-9]+%" line))
      ;; Collapse scp's column padding so the line fits the echo area.
      (message "ghostel: %s" (string-trim (replace-regexp-in-string "[ \t]+" " " line))))))

(defun my/ghostel--scp-then (file callback)
  "Copy remote TRAMP FILE into `my/ghostel-open-local-directory' with scp.
Runs asynchronously so a multi-GB profile does not freeze Emacs
\(this is called from inside the terminal's VT parser).  scp gets a
pty so it prints its progress meter, which `my/ghostel--scp-filter'
relays to the echo area.  CALLBACK receives the local path once scp
exits successfully."
  (let* ((v (tramp-dissect-file-name file))
         (method (tramp-file-name-method v))
         (user (tramp-file-name-user v))
         (host (tramp-file-name-host v))
         (port (tramp-file-name-port v))
         (localname (tramp-file-name-localname v))
         (dest (expand-file-name (file-name-nondirectory localname)
                                 my/ghostel-open-local-directory))
         (buf (generate-new-buffer " *ghostel-scp*"))
         ;; Run scp on this machine, not through TRAMP on the remote.
         (default-directory (expand-file-name "~/")))
    (unless (member method '("ssh" "scp" "sshx" "scpx"))
      (user-error "my/ghostel-open-local: cannot scp over TRAMP method %S" method))
    (make-directory my/ghostel-open-local-directory t)
    (message "ghostel: fetching %s -> %s ..." file (abbreviate-file-name dest))
    (make-process
     :name "ghostel-scp"
     :buffer buf
     ;; pty: scp only draws its progress meter when stderr is a tty.
     ;; BatchMode: fail fast instead of waiting on a password prompt
     ;; nobody can answer.
     :connection-type 'pty
     :command `("scp" "-o" "BatchMode=yes" ,@(and port (list "-P" port))
                ;; Modern scp (OpenSSH >= 9) speaks SFTP, so the remote
                ;; path is taken literally: no shell quoting wanted here.
                ,(concat (and user (concat user "@")) host ":" localname)
                ,dest)
     :filter #'my/ghostel--scp-filter
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (let* ((out (with-current-buffer buf (buffer-string)))
                (last-line (car (last (split-string out "[\r\n]+" t)))))
           (kill-buffer buf)
           (if (and (eq (process-status proc) 'exit)
                    (zerop (process-exit-status proc)))
               (progn (message "ghostel: fetched %s" (abbreviate-file-name dest))
                      (funcall callback dest))
             (message "ghostel: scp of %s failed: %s" file
                      (or last-line "(no output)")))))))))

(defun my/ghostel-open-local (&rest files)
  "Open FILES on this machine; whitelisted for `ghostel_cmd open-local'.
Each FILE is resolved against the terminal's `default-directory'
\(see `my/ghostel--anchor-file'), so from a remote terminal `o
/tmp/x.nsys-rep' fetches that host's /tmp/x.nsys-rep.  Remote files
are copied with scp into `my/ghostel-open-local-directory'
\(overwriting a same-named file, progress in the echo area) and
opened when the copy is done; local files open immediately."
  (dolist (file files)
    (let ((file (my/ghostel--anchor-file file)))
      (if (file-remote-p file)
          (my/ghostel--scp-then file #'my/ghostel--open-local-file)
        (my/ghostel--open-local-file file)))))

;;; Claude Code

(use-package monet
  :vc (:url "https://github.com/stevemolitor/monet" :rev :newest)
  :demand t)

;; (use-package claude-code
;;   ;; To try a local checkout: replace :vc with
;;   ;;   :ensure nil :load-path "~/Documents/claude-code.el"
;;   :vc (:url "https://github.com/elogir/claude-code.el.git" :rev :newest)
;;   :after monet
;;   :preface
;;   (defun my/claude-display-right (buffer)
;;     "Display Claude BUFFER in a regular window on the right."
;;     (display-buffer buffer '((display-buffer-in-direction)
;;                              (direction . right)
;;                              (window-width . 90))))
;;   :custom
;;   (claude-code-display-buffer-on-send nil)
;;   (claude-code-terminal-backend 'ghostel)
;;   (claude-code-term-name "xterm-ghostty")
;;   (claude-code-display-window-fn #'my/claude-display-right)
;;   (claude-code-voice-auto-send 'delay)
;;   :bind-keymap ("C-M-c" . claude-code-command-map)
;;   :bind (("M-z" . claude-code-send-command)
;;          ("<f12>" . claude-code-voice-hold))
;;   :config
;;   (add-hook 'claude-code-process-environment-functions
;;             #'monet-start-server-function)
;;   (monet-mode 1)
;;   (claude-code-mode 1))

;;; agent-shell — ACP agents in a native Emacs buffer (no terminal)
;; Quiet startup: no banner, no capability/model/command listings, and
;; no routine agent log lines.  Failures and real notices still show.
(defvar my/agent-shell-hidden-startup-sections
  '("starting" "agent_capabilities" "auth_status_update"
    "available_commands_update" "available_config_options"
    "available_models" "available_modes"
    "set-model" "set-session-mode" "set-config-options")
  "Startup section ids that agent-shell should not print.")

(defun my/agent-shell--hide-startup-sections (orig &rest args)
  "Call ORIG with ARGS unless it prints a hidden startup section."
  (unless (member (plist-get args :block-id)
                  my/agent-shell-hidden-startup-sections)
    (apply orig args)))

(defun my/agent-shell-quiet-notices (notice)
  "Drop routine session-creation log lines from agent NOTICE."
  (let ((text (alist-get :text notice)))
    (unless (or (string-prefix-p "[session/" text)
                (string-prefix-p "Unexpected case: {\"type\":\"system\"" text))
      text)))

(use-package agent-shell
  :vc (:url "https://github.com/xenodium/agent-shell" :rev "main")
  :defer t
  :hook (agent-shell-mode . my/disable-line-numbers)
  :custom
  (agent-shell-preferred-agent-config 'claude-code)
  (agent-shell-show-welcome-message nil)
  (agent-shell-header-style 'text)
  (agent-shell-notice-filter-function #'my/agent-shell-quiet-notices)
  :config
  (advice-add 'agent-shell--update-bootstrapping-fragment :around
              #'my/agent-shell--hide-startup-sections))

;; M-z: ask the agent about the selection (or current file) from the minibuffer.
;; C-u M-z: add the selection (or current file) to the shell's prompt,
;; no minibuffer, no focus change.
(defun my/agent-shell--region-or-file-context (shell-buffer)
  "Return the region as agent context, else a mention of the visited file.
Return nil when there is neither."
  (let ((agent-cwd (with-current-buffer shell-buffer (agent-shell-cwd))))
    (cond
     ((use-region-p)
      (agent-shell--get-region-context :deactivate t :agent-cwd agent-cwd))
     ((buffer-file-name)
      (agent-shell--get-files-context :files (list (buffer-file-name))
                                      :agent-cwd agent-cwd)))))

(defun my/agent-shell-ask-about-region (&optional add-only)
  "Send the region (or current file) plus a minibuffer question to the agent.
Queues if the agent is busy.

With prefix ADD-ONLY, insert the region (or current file) into the
shell's prompt without asking for a question, submitting, or focusing
the shell."
  (interactive "P")
  (require 'agent-shell)
  (let* ((shell-buffer (agent-shell--shell-buffer :no-create t))
         (context (my/agent-shell--region-or-file-context shell-buffer)))
    (if add-only
        (progn
          (unless context (user-error "No region or file to add"))
          (agent-shell-insert :text context :shell-buffer shell-buffer
                              :no-focus t)
          (message "Added context to %s" (buffer-name shell-buffer)))
      (let ((question (with-current-buffer shell-buffer
                        (agent-shell--prompt-queue-read))))
        (when (string-empty-p (string-trim question))
          (user-error "No prompt given"))
        (agent-shell-prompt-queue
         (if context (concat context "\n\n" question) question))))))

(keymap-global-set "M-z" #'my/agent-shell-ask-about-region)

(provide 'init-terminal)
;;; init-terminal.el ends here
