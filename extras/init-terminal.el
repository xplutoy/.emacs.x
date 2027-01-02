;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-09-06 09:56:22

;;; Commentary:

;;

;;; Code:

(use-package eat
  :disabled t
  :bind ("C-S-t" . eat-project)
  :hook ((eshell-load . eat-eshell-mode)
	 (eshell-load . eat-eshell-visual-command-mode)
	 (eshell-mode . mode-line-invisible-mode))
  :init (setopt eat-kill-buffer-on-exit t))

(use-package ghostel
  :bind (("C-S-t" . ghostel)
	 :map project-prefix-map
	 ("t" . ghostel-project)
	 :map ghostel-semi-char-mode-map
	 ("M-o" . nil)
	 ("M-s" . nil))
  :hook ((ghostel-mode . mode-line-invisible-mode)
	 (after-init   . ghostel-comint-global-mode)
	 (after-init   . ghostel-compile-global-mode)
	 (eshell-load  . ghostel-eshell-visual-command-mode))
  :config
  (setopt ghostel-shell (or (executable-find "pwsh") (getenv "SHELL")))
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)))

(provide 'init-terminal)
;;; init-terminal.el ends here
