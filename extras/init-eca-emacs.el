;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-14 18:29:37

;;; Commentary:

;;

;;; Code:

(use-package eca
  :bind (("C-z e w" . eca-workspaces)
	 ("C-z e m" . eca-transient-menu)
	 ("C-z e e" . eca-chat-toggle-window)))

(provide 'init-eca-emacs)
;;; init-eca-emacs.el ends here
