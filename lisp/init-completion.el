;;; -*- lexical-binding: t -*-

;; Author:  yangxue <yangxue.cs@foxmail.com>
;; Created: 2024-07-05 12:00:21
;; License: GPLv3

;;; Commentary:

;;

;;; Code:

(use-package vertico
  :hook ((after-init . vertico-mode)
	 (minibuffer-setup-hook . vertico-repeat-save))
  :bind (("M-r" . vertico-repeat)
	 :map vertico-map
	 ("RET" . vertico-directory-enter)
	 ("DEL" . vertico-directory-delete-char)
	 ("M-q" . vertico-quick-insert))
  :config
  (vertico-indexed-mode +1)
  (vertico-multiform-mode +1))

(use-package corfu
  :hook ((prog-mode text-mode) . corfu-mode)
  :config
  (setopt corfu-auto t)
  (corfu-indexed-mode +1)
  (keymap-set corfu-map "M-q" #'corfu-quick-complete))

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package embark
  :bind (("C-." . embark-act)
	 ("M-." . embark-dwim))
  :custom
  (prefix-help-command #'embark-prefix-help-command))

(use-package consult
  :bind (("C-x b"   . consult-buffer)
	 ("C-x f"   . consult-recent-file)
	 ("C-x 4 b" . consult-buffer-other-window)
	 ("C-x 5 b" . consult-buffer-other-frame)
	 ("C-x p b" . consult-project-buffer)
	 ("C-x r b" . consult-bookmark)
	 ("C-x t b" . consult-buffer-other-tab)
	 ("C-x M-:" . consult-complex-command)
	 ("M-X"     . consult-mode-command)
	 ("M-y"     . consult-yank-pop)
	 ("M-s g"   . yx/consult-grep)
	 ("M-s f"   . yx/consult-find)
	 ("M-s l"   . consult-line)
	 ("M-s L"   . consult-line-multi)
	 ("M-s k"   . consult-keep-lines)
	 ("M-s K"   . consult-focus-lines)
	 ("M-g i"   . consult-imenu)
	 ("M-g g"   . consult-goto-line)
	 ("M-g o"   . consult-outline)
	 ("M-g a"   . consult-org-agenda)
	 ("M-'"     . consult-register-store)
	 ("M-g '"   . consult-register)
	 ("M-g M-'" . consult-register-load)
	 ("M-g m"   . consult-mark)
	 ("M-g M-m" . consult-global-mark))
  :config
  (setq consult-preview-key nil)
  (consult-customize
   consult-line consult-line-multi :preview-key 'any)
  (with-eval-after-load 'org
    (keymap-set org-mode-map "M-g o" #'consult-org-heading))
  (setq xref-show-xrefs-function #'consult-xref)
  (setq	xref-show-definitions-function #'consult-xref)
  :preface
  (defun yx/consult-grep ()
    "Search with git-grep in a Git repository, ripgrep if available,
or fall back to consult-grep."
    (interactive)
    (cond
     ((and (executable-find "git")
	   (locate-dominating-file default-directory ".git"))
      (call-interactively #'consult-git-grep))
     ((executable-find "rg")
      (call-interactively #'consult-ripgrep))
     (t
      (call-interactively #'consult-grep))))
  (defun yx/consult-find ()
    "Find files with fd when available, otherwise use find."
    (interactive)
    (if (or (executable-find "fd")
	    (executable-find "fdfind"))
	(call-interactively #'consult-fd)
      (call-interactively #'consult-find))))

(use-package embark-consult
  :after (embark consult))

(use-package consult-dir
  :bind (("C-x C-d" . consult-dir)
	 :map vertico-map
	 ("C-x C-d" . consult-dir)
	 ("C-x C-j" . consult-dir-jump-file)))

(use-package orderless
  :init
  (setq completion-styles '(orderless basic))
  (setq completion-category-overrides '((file (styles partial-completion)))))

(use-package hotfuzz
  :init
  (push 'hotfuzz completion-styles))

(use-package cape
  :bind ("C-c p" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file))


(provide 'init-completion)
;;; init-completion.el ends here
