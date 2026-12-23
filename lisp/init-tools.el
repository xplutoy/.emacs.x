;;; -*- lexical-binding: t -*-

;; Author:  yangxue.cs@foxmail.com
;; Created: 2024-07-19 09:52:58
;; License: GPLv3

;;; Commentary:

;;

;;; Code:

(use-package no-littering
  :demand
  :config
  (with-eval-after-load 'recentf
    (add-to-list 'recentf-exclude no-littering-var-directory))
  (defalias 'nol-expand-etc #'no-littering-expand-etc-file-name)
  (defalias 'nol-expand-var #'no-littering-expand-var-file-name)
  (no-littering-theme-backups))

(use-package expreg
  :bind (("C-M-=" . expreg-expand)
	 ("C-M--" . expreg-contract)))

(use-package easy-kill
  :bind (([remap kill-ring-save] . easy-kill)
	 ([remap mark-sexp] . easy-mark)))

(use-package speedrect
  :hook (after-init . speedrect-mode))

(use-package vundo
  :bind ("C-_" . vundo))

;;; Misc

(use-package olivetti
  :hook ((Man-mode
	  Info-mode
	  org-mode
	  org-agenda-mode
	  eww-mode) . olivetti-mode)
  :init
  (setq olivetti-mode-map nil)
  (setq olivetti-mode-on-hook nil))

(use-package xutil
  :ensure nil
  :bind (("C-^" . xutil-top-join-line)
	 ("C-g" . xutil-keyboard-quit)
	 ("C-:" . xutil-viper-ex)
	 ("C-c <up>" . xutil-move-region-up)
	 ("C-c <down>" . xutil-move-region-down)
	 ("C-x 1" . xutil-toggle-delete-other-windows)
	 ("C-x k" . xutil-kill-current-buffer)
	 ("C-x K" . xutil-delete-this-file)
	 ("C-x C-n" . xutil-narrow-or-widen-dwim)
	 ("M-;" . xutil-comment-dwim)
	 ("M-o" . xutil-quick-window-jump)
	 ("M-s M-h" . xutil-toggle-highlight-at-point)
	 ("M-s r" . xutil-replace-symbol-at-point)
	 ("M-s / g" . xutil-github-search))
  :init
  (setq xutil-http-proxy-port 10800)
  (xutil-http-proxy-mode +1)
  (xutil-hl-todo-mode +1))

(use-package gnus
  :ensure nil
  :config
  (setopt smtpmail-smtp-user user-mail-address)
  (setopt smtpmail-smtp-server "smtp.qq.com")
  (setopt smtpmail-smtp-service 465)
  (setopt smtpmail-stream-type 'tls)
  (setopt gnus-home-directory (nol-expand-var "gnus"))
  (setopt gnus-directory (expand-file-name "news" gnus-home-directory))
  (setopt gnus-select-method '(nntp "news.gmane.io"))
  (setopt gnus-secondary-select-methods
	  `((nnimap "foxmail.cs"
		    (nnimap-user ,user-mail-address)
		    (nnimap-address "imap.qq.com"))))
  (add-hook 'gnus-group-mode-hook #'gnus-topic-mode))


(provide 'init-tools)
;;; init-tools.el ends here
