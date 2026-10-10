;;; init.el --- -*- lexical-binding: t; -*-

;; Layout:
;;   early-init.el   GC, frame parameters, font — before the first frame
;;   init.el         this file: package setup, then load each module
;;   lisp/init-*.el  configuration, one topic per file
;;   site-lisp/      standalone libraries (no configuration side effects)

;;; Packages

(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t))

;; Install anything missing on first start, so a fresh clone on a new
;; machine bootstraps itself.  Built-ins opt out with `:ensure nil'.
(setq use-package-always-ensure t)

;; Customize writes machine-local state (installed packages, safe
;; themes...).  It lives outside git; real settings go in the modules.
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror 'nomessage)

;;; Modules

(dolist (dir '("lisp" "site-lisp"))
  (add-to-list 'load-path (locate-user-emacs-file dir)))

(require 'init-core)
(require 'init-completion)
(require 'init-ui)
(require 'init-editing)
(require 'init-dev)
(require 'init-terminal)
(require 'init-langs)

;;; init.el ends here
