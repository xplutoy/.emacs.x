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
  :init
  (setopt corfu-auto t)
  (corfu-indexed-mode +1)
  (keymap-set corfu-map "M-q" #'corfu-quick-complete))

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package embark
  :bind (("C-." . embark-act)
	 ("C-;" . embark-dwim))
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  (with-eval-after-load 'flyspell
    (keymap-unset flyspell-mode-map "C-." nil)))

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
	 ("M-s g"   . consult-ripgrep)
	 ("M-s G"   . consult-git-grep)
	 ("M-g f"   . consult-find)
	 ("M-s l"   . consult-line)
	 ("M-s M-l" . consult-line-multi)
	 ("M-s k"   . consult-keep-lines)
	 ("M-s M-k" . consult-focus-lines)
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
    (keymap-set org-mode-map "M-g h" #'consult-org-heading))
  (setq xref-show-xrefs-function #'consult-xref)
  (setq	xref-show-definitions-function #'consult-xref))

(use-package embark-consult)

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


(provide 'init-completion)
;;; init-completion.el ends here
