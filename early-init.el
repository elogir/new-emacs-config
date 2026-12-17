;;; early-init.el --- -*- lexical-binding: t; -*-

;;; Garbage collection — relax during startup, restore after init

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 1)

(defun my/gc-after-focus-change ()
  "Run GC when the frame loses focus."
  (run-with-idle-timer
   5 nil
   (lambda () (unless (frame-focus-state) (garbage-collect)))))

(defun my/restore-gc-defaults ()
  "Restore sane GC values once startup is done."
  (run-with-idle-timer
   1 nil
   (lambda ()
     (setq gc-cons-threshold (* 100 1024 1024)
           gc-cons-percentage 0.1)
     (add-function :after after-focus-change-function
                   #'my/gc-after-focus-change))))

(add-hook 'after-init-hook #'my/restore-gc-defaults)

;;; Native compilation

(setq native-comp-async-report-warnings-errors 'silent)

;;; Frame & UI — set before the first frame exists to avoid a resize flash

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)

(setq frame-inhibit-implied-resize t
      inhibit-x-resources t
      server-client-instructions nil
      ring-bell-function #'ignore
      inhibit-startup-screen t)

;; Nordwand Mono is the default.  Where it isn't installed, fall back to
;; Adwaita Mono (Linux) or its Nerd Font build (Mac).  :family (unlike
;; :font) falls back quietly when nothing matches.
(setq face-font-family-alternatives
      (cons '("Nordwand Mono" "Adwaita Mono" "AdwaitaMono Nerd Font Mono")
            face-font-family-alternatives))
(internal-set-alternative-font-family-alist face-font-family-alternatives)
(set-face-attribute 'default nil
                    :family "Nordwand Mono"
                    ;; macOS points render smaller than Linux ones.
                    :height (if (eq system-type 'darwin) 120 100))

;;; early-init.el ends here
