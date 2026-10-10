;;; init-ui.el --- Theme, mode line, visuals, windows -*- lexical-binding: t; -*-

;;; Theme & mode line

(use-package doom-themes
  :preface
  (defvar my/mode-line-inactive-darken 0.25
    "How much to darken the theme's `mode-line-inactive' background.")
  (defvar my/mode-line-inactive--applied nil
    "Last colour `my/darken-inactive-mode-line' installed, to stay idempotent.")
  (defun my/darken-inactive-mode-line (&rest _)
    "Darken `mode-line-inactive' so unfocused windows recede.
Takes whatever colour the current theme set and darkens it by
`my/mode-line-inactive-darken'."
    (let ((bg (face-attribute 'mode-line-inactive :background nil t)))
      (when (and (stringp bg)
                 (not (equal bg my/mode-line-inactive--applied)))
        (setq my/mode-line-inactive--applied
              (doom-darken bg my/mode-line-inactive-darken))
        (set-face-background 'mode-line-inactive
                             my/mode-line-inactive--applied))))
  :config
  ;; Added before `load-theme' so enabling a theme re-derives the colour.
  (add-hook 'enable-theme-functions #'my/darken-inactive-mode-line)
  (load-theme 'doom-tomorrow-night t)
  (doom-themes-org-config))

;; Icons need their font: M-x nerd-icons-install-fonts on a new machine.
(use-package nerd-icons)

(use-package doom-modeline
  :init (doom-modeline-mode 1))

;;; Startup screen

(use-package dashboard
  :custom
  (dashboard-banner-logo-title "Welcome home")
  (dashboard-startup-banner 'logo)
  (dashboard-center-content t)
  (dashboard-vertically-center-content t)
  ;; For frames opened later with emacsclient.
  (initial-buffer-choice (lambda () (get-buffer-create dashboard-buffer-name)))
  :config (dashboard-setup-startup-hook))

;;; Visual aids

(use-package colorful-mode
  :custom
  (colorful-use-prefix t)
  (colorful-only-strings 'only-prog)
  (css-fontify-colors nil)
  :config (global-colorful-mode 1))

(use-package indent-bars
  :custom
  (indent-bars-prefer-character t)
  (indent-bars-no-stipple-char ?│)
  (indent-bars-color '("gray50" :blend 0.3))
  (indent-bars-color-by-depth nil)
  (indent-bars-highlight-current-depth '(:blend 0.5))
  (indent-bars-no-descend-lists t)
  (indent-bars-treesit-support t)
  (indent-bars-treesit-ignore-blank-lines-types '("module"))
  (indent-bars-treesit-scope '((python function_definition class_definition for_statement
                                       if_statement with_statement while_statement)))
  (indent-bars-treesit-wrap '((c argument_list parameter_list init_declarator parenthesized_expression)))
  :hook ((python-ts-mode yaml-mode zig-ts-mode) . indent-bars-mode))

(use-package dimmer
  :config
  (dimmer-configure-which-key)
  (dimmer-mode 1))

(use-package winpulse
  :vc (:url "https://github.com/xenodium/winpulse" :rev :newest)
  :custom (winpulse-brightness 3)
  :config (winpulse-mode +1))

(use-package ultra-scroll
  :config (ultra-scroll-mode t))

;;; Windows

(defun my/window-narrower () "Shrink the window by 5 columns." (interactive) (shrink-window-horizontally 5))
(defun my/window-wider () "Grow the window by 5 columns." (interactive) (enlarge-window-horizontally 5))
(defun my/window-shorter () "Shrink the window by 5 lines." (interactive) (shrink-window 5))
(defun my/window-taller () "Grow the window by 5 lines." (interactive) (enlarge-window 5))

(use-package winner
  :ensure nil
  ;; Must record from startup, not from the first undo.
  :demand t
  :bind
  (("C-c <left>" . winner-undo)
   ("C-c <right>" . winner-redo)
   ("C-S-<left>" . my/window-narrower)
   ("C-S-<right>" . my/window-wider)
   ("C-S-<down>" . my/window-shorter)
   ("C-S-<up>" . my/window-taller))
  :config (winner-mode 1))

(use-package spatial-window
  :vc (:url "https://github.com/lewang/spatial-window")
  :preface
  (defun my/other-window-or-select ()
    "Use `other-window' with 2 windows, `spatial-window-select' otherwise."
    (interactive)
    (if (= (count-windows) 2)
        (other-window 1)
      (spatial-window-select)))
  :custom (spatial-window-overlay-delay 3)
  :bind ("C-x o" . my/other-window-or-select))

(use-package transpose-frame
  :bind ("C-x M-o" . transpose-frame))

(provide 'init-ui)
;;; init-ui.el ends here
