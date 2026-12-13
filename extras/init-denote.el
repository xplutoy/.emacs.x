;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2025-04-17 16:22:55

;;; Commentary:

;;

;;; Code:

(use-package denote
  :bind (("C-c n g" . denote-grep)
	 ("C-c n n" . denote-open-or-create)
	 ("C-c n l" . denote-link-or-create)
	 ("C-c n r" . denote-rename-file))
  :custom
  (denote-directory org-directory)
  (denote-prompts '(subdirectory title keywords template))
  (denote-known-keywords '("life" "study" "career" "ai" "robot"))
  (denote-date-prompt-use-org-read-date t)
  (denote-org-store-link-to-heading nil)
  (denote-dired-directories-include-subdirectories t)
  :config
  (denote-rename-buffer-mode +1)
  (add-hook 'dired-mode-hook #'denote-dired-mode-in-directories)
  (add-hook 'context-menu-functions #'denote-context-menu))

(use-package denote-org)

(use-package denote-journal
  :bind ("C-c n j" . denote-journal-new-or-existing-entry)
  :hook (calendar-mode . denote-journal-calendar-mode)
  :custom
  (denote-journal-interval 'weekly)
  (denote-journal-title-format "%Y-%m-%d %A"))

(use-package denote-sequence
  :bind ("C-c n s" . denote-sequence))

(use-package consult-denote
  :bind (("C-c n f" . consult-denote-find)
	 ("C-c n g" . consult-denote-grep))
  :config
  (when (executable-find "rg")
    (setopt consult-denote-grep-command 'consult-ripgrep))
  (consult-denote-mode +1))

(provide 'init-denote)
;;; init-denote.el ends here
