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

;;; Diagnostics

(use-package flymake
  :ensure nil
  :bind
  (([remap next-error] . flymake-goto-next-error)
   ([remap previous-error] . flymake-goto-prev-error)))

;;; Git

(use-package magit
  :bind ("C-x g" . magit-status))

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
