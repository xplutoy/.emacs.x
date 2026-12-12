;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-10 05:28:07

;;; Commentary:

;;

;;; Code:

(use-package evil
  :custom
  (evil-default-state 'emacs)
  (evil-motion-state-modes nil)
  (evil-respect-visual-line-mode t)
  (evil-want-abbrev-expand-on-insert-exit t)
  (evil-want-keybinding nil)
  (evil-undo-system 'undo-redo)
  (evil-symbol-word-search t)
  (evil-disable-insert-state-bindings t)
  :config
  (evil-set-leader 'normal (kbd "SPC"))
  (evil-set-initial-state 'prog-mode 'normal))

(provide 'init-evil)
;;; init-evil.el ends here
