;;; -*- lexical-binding: t -*-

;; Author:  yangxue <yangxue.cs@foxmail.com>
;; Created: 2024-07-05 11:59:57
;; License: GPLv3

;;; Commentary:

;;

;;; Code:

(which-function-mode +1)
(show-paren-mode +1)
(electric-pair-mode +1)
(electric-indent-mode +1)

(add-hook 'prog-mode-hook #'hs-minor-mode)
(add-hook 'prog-mode-hook #'word-wrap-whitespace-mode)
(add-hook 'prog-mode-hook #'delete-trailing-whitespace-mode)
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'prog-mode-hook #'flyspell-prog-mode)

(with-eval-after-load 'eshell
  (defun yx/eshell-init-h ()
    (eshell-hist-mode +1)
    (mode-line-invisible-mode +1)
    (keymap-local-set "C-l" #'eshell-clear))
  (add-hook 'eshell-mode-hook #'yx/eshell-init-h)
  (push 'eshell-rebind eshell-modules-list))

(with-eval-after-load 'comint
  (keymap-set comint-mode-map "S-<return>" #'comint-accumulate))

(define-skeleton yx/el-header  ""
  nil
  ";;; -*- lexical-binding: t -*-" \n \n
  ";; Author:  " (user-full-name) \n
  ";; Created: " (format-time-string "%F %T") \n \n
  ";;; Commentary:\n\n;; " @ _ \n \n
  ";;; Code:" \n \n
  "(provide '" (file-name-base (buffer-file-name)) ")" \n
  ";;; " (file-name-nondirectory (buffer-file-name)) " ends here")

(define-auto-insert "\\.el$" #'yx/el-header)

(with-eval-after-load 'eglot
  (fset #'jsonrpc--log-event #'ignore)
  (keymap-set eglot-mode-map "C-c e r" #'eglot-rename)
  (keymap-set eglot-mode-map "C-c e f" #'eglot-format)
  (keymap-set eglot-mode-map "C-c e a" #'eglot-code-actions)
  (keymap-set eglot-mode-map "C-c e h" #'eglot-help-at-point))

(with-eval-after-load 'flymake
  (keymap-set flymake-mode-map "M-g p" #'flymake-goto-prev-error)
  (keymap-set flymake-mode-map "M-g n" #'flymake-goto-next-error)
  (keymap-set flymake-mode-map "C-c l d" #'flymake-show-buffer-diagnostics))

(when (executable-find "ctags")
  ;; "Universal Ctags can write etags-format TAGS files."
  (setopt etags-regen-program "ctags"))
(etags-regen-mode +1)

;;; Ide+

(use-package magit
  :bind (("C-c v" . magit-file-dispatch))
  :custom
  (magit-save-repository-buffers 'dontask)
  (magit-diff-refine-hunk t)
  (magit-bury-buffer-function #'magit-restore-window-configuration)
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1))

(use-package buffer-env
  :unless yx/winp
  :hook ((comint-mode . buffer-env-update)
	 (hack-local-variables . buffer-env-update))
  :custom
  (buffer-env-script-name '(".envrc" ".venv/bin/activate")))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package idle-highlight-mode
  :hook (prog-mode . idle-highlight-mode))

;;; Langs

;; python
(with-eval-after-load 'python
  (add-to-list 'project-vc-extra-root-markers "pyproject.toml")
  (add-to-list 'python-shell-completion-native-disabled-interpreters "python"))
(add-hook 'python-base-mode-hook #'eglot-ensure)

;; c/cpp
(c-set-offset 'innamespace 0)
(add-hook 'c-ts-base-mode-hook #'eglot-ensure)

(provide 'init-programming)
;;; init-programming.el ends here
