;;; init-editing.el --- Editing commands, undo, formatting -*- lexical-binding: t; -*-

;;; Line movement

(use-package doom-text
  :ensure nil
  :preface
  (defun my/duplicate-line ()
    "Duplicate the current line and jump to the end of the copy's code."
    (interactive)
    (duplicate-line)
    (forward-line)
    (doom/forward-to-last-non-comment-or-eol))
  :bind
  (("C-a" . doom/backward-to-bol-or-indent)
   ("C-e" . doom/forward-to-last-non-comment-or-eol)
   ([remap move-beginning-of-line] . doom/backward-to-bol-or-indent)
   ([remap beginning-of-visual-line] . doom/backward-to-bol-or-indent)
   ([remap move-end-of-line] . doom/forward-to-last-non-comment-or-eol)
   ([remap end-of-visual-line] . doom/forward-to-last-non-comment-or-eol)
   ("C-|" . my/duplicate-line)))

(use-package crux
  :bind
  (("M-o" . crux-smart-open-line-above)
   ("C-o" . crux-smart-open-line)
   ("C-x C-o" . crux-transpose-windows)))

(use-package move-text
  :preface
  (defun my/reindent-after-move (&rest _)
    "Reindent the moved region, or the current line, keeping the mark state."
    (let ((deactivate deactivate-mark))
      (if (region-active-p)
          (indent-region (region-beginning) (region-end))
        (indent-region (line-beginning-position) (line-end-position)))
      (setq deactivate-mark deactivate)))
  :bind
  (("M-p" . move-text-up)
   ("M-n" . move-text-down))
  :config
  (advice-add 'move-text-up :after #'my/reindent-after-move)
  (advice-add 'move-text-down :after #'my/reindent-after-move))

(use-package multiple-cursors)

(use-package noccur)

;;; Undo

(use-package undo-fu
  :bind
  (([remap undo] . undo-fu-only-undo)
   ([remap undo-redo] . undo-fu-only-redo)))

(use-package undo-fu-session
  :config (undo-fu-session-global-mode 1))

(use-package vundo
  :bind ("C-x u" . vundo))

;;; Formatting

(use-package apheleia
  :config
  (apheleia-global-mode 1)
  (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff))
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)))

;; M-q fills; pressing it again unfills.
(use-package unfill
  :bind ([remap fill-paragraph] . unfill-toggle))

(provide 'init-editing)
;;; init-editing.el ends here
