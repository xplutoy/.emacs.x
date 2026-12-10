;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-10 05:28:07

;;; Commentary:

;;

;;; Code:

(use-package evil
  :init
  (setq evil-respect-visual-line-mode t)
  (setq evil-want-abbrev-expand-on-insert-exit t)
  (setq evil-want-keybinding nil)
  (setq evil-undo-system 'undo-redo)
  (setq evil-disable-insert-state-bindings t))

(provide 'init-evil)
;;; init-evil.el ends here
