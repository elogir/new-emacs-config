;;; init-completion.el --- Minibuffer and in-buffer completion -*- lexical-binding: t; -*-

;;; Minibuffer

(use-package vertico
  :init (vertico-mode))

(use-package marginalia
  :init (marginalia-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package consult
  :bind
  (([remap goto-line] . consult-goto-line)
   ([remap switch-to-buffer] . consult-buffer)
   ([remap imenu] . consult-imenu)
   ("M-g M-i" . consult-imenu-multi)
   ("C-c s" . consult-ripgrep)
   ("C-c x" . consult-flymake)))

;;; In-buffer

(use-package corfu
  :init (global-corfu-mode)
  :bind ("M-`" . completion-at-point))

;;; Snippets

(use-package yasnippet
  ;; Not deferred: snippets must be live for `yasnippet-capf' before the
  ;; first explicit expansion.
  :demand t
  :bind
  (("C-c SPC" . yas-expand)
   :map yas-minor-mode-map
   ("<tab>" . nil))
  :config (yas-global-mode 1))

(use-package yasnippet-capf
  :after yasnippet
  :config (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(provide 'init-completion)
;;; init-completion.el ends here
