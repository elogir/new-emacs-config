;;; init-langs.el --- Language modes and LSP -*- lexical-binding: t; -*-

;;; Eglot

(defun my/maybe-eglot ()
  "Start eglot only for local files."
  (unless (file-remote-p default-directory)
    (eglot-ensure)))

(defun my/eglot-quiet ()
  "Turn off inlay hints and semantic tokens in eglot-managed buffers."
  (eglot-inlay-hints-mode -1)
  ;; Emacs 31+.
  (when (fboundp 'eglot-semantic-tokens-mode)
    (eglot-semantic-tokens-mode -1)))

(defun my/clangd ()
  "Return the clangd to run: Homebrew's on macOS, where Xcode's older one
comes first on PATH, otherwise whichever is on PATH."
  (let ((brew "/opt/homebrew/opt/llvm/bin/clangd"))
    (if (file-executable-p brew) brew "clangd")))

(defun my/zls (&optional _interactive _project)
  "Return the project's tools/zls.sh, which wraps zls for Bazel."
  (let* ((proj (project-current))
         (root (and proj (project-root proj)))
         (local (and root (expand-file-name "tools/zls.sh" root))))
    (unless (and local (file-executable-p local))
      (error "zls.sh not found at %s" local))
    (list local)))

(use-package eglot
  :ensure nil
  :bind (:map eglot-mode-map
              ("M-RET" . eglot-code-actions)
              ("C-=" . eglot-momentary-inlay-hints))
  :custom
  ;; zls is launched through `bazel run', which must analyse and build
  ;; //:completion before the server ever answers `initialize'.  Cold, that
  ;; blows well past eglot's 30s default and eglot SIGKILLs the process.
  (eglot-connect-timeout 300)
  :hook
  (eglot-managed-mode . my/eglot-quiet)
  ((c-ts-mode c++-ts-mode python-ts-mode zig-ts-mode bazel-mode) . my/maybe-eglot)
  :config
  (add-to-list 'eglot-server-programs
               `((c-mode c-ts-mode c++-mode c++-ts-mode) . (,(my/clangd))))
  (add-to-list 'eglot-server-programs '(python-base-mode . ("ruff" "server")))
  (add-to-list 'eglot-server-programs '(zig-ts-mode . my/zls))
  (add-to-list 'eglot-server-programs '(bazel-mode . ("bazel-lsp")))
  (add-to-list 'eglot-server-programs '(v-mode . ("vls"))))

;;; C/C++

;; Tree-sitter modes, so the eglot hooks above fire.
(dolist (remap '((c-mode . c-ts-mode)
                 (c++-mode . c++-ts-mode)
                 (c-or-c++-mode . c-or-c++-ts-mode)))
  (add-to-list 'major-mode-remap-alist remap))

(use-package c-ts-mode
  :ensure nil
  :custom (c-ts-mode-indent-offset 4))

;;; Metal

;; Its own mode so the c++-mode -> c++-ts-mode remap skips it: clangd
;; can't parse Metal.
(define-derived-mode metal-mode c++-mode "Metal")
(add-to-list 'auto-mode-alist '("\\.metal\\'" . metal-mode))

;;; Zig

(use-package zig-ts-mode
  :vc (:url "https://codeberg.org/meow_king/zig-ts-mode")
  :mode ("\\.zig\\'" . zig-ts-mode))

;;; Bazel

(defun my/bazel-compdb (&optional prompt)
  "Regenerate compile_commands.json for clangd in the current Bazel project.
Runs ~/.local/bin/bazel-compdb from the project root, asking for the
command the first time in each project or with prefix argument PROMPT.
clangd picks up the new database by itself."
  (interactive "P")
  (my/project-run-cached 'compdb "Run: " "bazel-compdb --build //..." prompt))

(use-package bazel
  :mode ("\\.bazel\\'" . bazel-mode)
  :bind (:map bazel-mode-map
              ("C-c C-c" . my/project-compile)
              ("C-c C-v" . my/project-run)))

;;; V

(use-package v-mode
  :vc (:url "https://github.com/elogir/v-mode")
  :mode ("\\(\\.v?v\\|\\.vsh\\)$" . v-mode))

;;; Markdown

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :custom (markdown-command "multimarkdown")
  :bind (:map markdown-mode-map ("C-c C-e" . markdown-do)))

(provide 'init-langs)
;;; init-langs.el ends here
