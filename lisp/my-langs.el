;;; my-langs.el --- Language configurations -*- lexical-binding: t; -*-

;;; Eglot (built-in)

(use-package eglot
  :ensure nil
  :bind (:map eglot-mode-map
	      ("M-RET" . eglot-code-actions)
	      ("C-=" . #'eglot-momentary-inlay-hints))
  :custom
  ;; zls is launched through `bazel run', which must analyse and build
  ;; //:completion before the server ever answers `initialize'.  Cold, that
  ;; blows well past eglot's 30s default and eglot SIGKILLs the process.
  (eglot-connect-timeout 300)
  :hook
  (eglot-managed-mode . (lambda ()
                          (eglot-inlay-hints-mode -1)
                          (eglot-semantic-tokens-mode -1)))
  (c-ts-mode . my/maybe-eglot)
  (c++-ts-mode . my/maybe-eglot)
  (python-ts-mode . my/maybe-eglot)
  (zig-ts-mode . my/maybe-eglot)
  (bazel-mode . my/maybe-eglot)
  :config
  ;; Homebrew's clangd: Xcode's comes first on PATH and is older.
  (add-to-list 'eglot-server-programs
               '((c-mode c-ts-mode c++-mode c++-ts-mode)
                 . ("/opt/homebrew/opt/llvm/bin/clangd")))
  (add-to-list 'eglot-server-programs '(python-base-mode . ("ruff" "server")))
  (add-to-list 'eglot-server-programs
               `(zig-ts-mode . ,(lambda (&optional _interactive _project)
                                  (let* ((proj (project-current))
                                         (root (and proj (project-root proj)))
                                         (local (and root (expand-file-name "tools/zls.sh" root))))
                                    (unless (and local (file-executable-p local))
                                      (error "zls.sh not found at %s" local))
                                    (list local)))))
  (add-to-list 'eglot-server-programs '(bazel-mode . ("bazel-lsp")))
  (add-to-list 'eglot-server-programs '(v-mode . ("vls"))))

;;; C/C++

;; Tree-sitter modes, so the eglot hooks above fire.
(dolist (remap '((c-mode . c-ts-mode)
                 (c++-mode . c++-ts-mode)
                 (c-or-c++-mode . c-or-c++-ts-mode)))
  (add-to-list 'major-mode-remap-alist remap))

(defvar my/bazel-compdb-commands (make-hash-table :test 'equal)
  "Last `bazel-compdb' command run in each project root.")

(defun my/bazel-compdb (&optional prompt)
  "Regenerate compile_commands.json for clangd in the current Bazel project.
Runs ~/.local/bin/bazel-compdb from the project root, asking for the
command the first time in each project or with prefix argument PROMPT.
clangd picks up the new database by itself."
  (interactive "P")
  (let* ((default-directory (project-root (project-current t)))
         (last (gethash default-directory my/bazel-compdb-commands))
         (command (if (or prompt (not last))
                      (read-shell-command "Run: " (or last "bazel-compdb --build //..."))
                    last)))
    (puthash default-directory command my/bazel-compdb-commands)
    (ghostel-compile command)))

;;; Python

;; (use-package flymake-ruff
;;   :hook (python-mode . flymake-ruff-load))

;;; Zig

(use-package zig-ts-mode
  :vc (:url "https://codeberg.org/meow_king/zig-ts-mode")
  :mode ("\\.zig\\'" . zig-ts-mode))

;;; Bazel

(use-package bazel
  :bind (:map bazel-mode-map
	      ("C-c C-c" . my-project-compile-project)
	      ("C-c C-v" . my-project-run-project))
  :mode ("\\.bazel\\'" . bazel-mode))

;;; V

(use-package v-mode
  :vc (:url "https://github.com/elogir/v-mode")
  :mode ("\\(\\.v?v\\|\\.vsh\\)$" . v-mode))

;;; Markdown

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map ("C-c C-e" . markdown-do)))

;;; Cuda

;; (use-package cuda-mode)

;;; Metal

;; Its own mode so the c++-mode -> c++-ts-mode remap skips it: clangd
;; can't parse Metal.
(define-derived-mode metal-mode c++-mode "Metal")
(add-to-list 'auto-mode-alist '("\\.metal\\'" . metal-mode))

;;; Compilation

(use-package ansi-color
  :ensure nil
  :hook (compilation-filter . ansi-color-compilation-filter))

(provide 'my-langs)
;;; my-langs.el ends here
