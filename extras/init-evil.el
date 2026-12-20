;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-10 05:28:07

;;; Commentary:

;;;; Minimal-interference Evil: Vim only in `prog-mode'; otherwise native Emacs. Insert state and Normal-state C-e/M-./C-r/C-. follow Emacs; toggle via C-z SPC.

;;

;;; Code:

(use-package evil
  :init
  (setq evil-toggle-key "C-z z")
  (setq evil-default-state 'emacs)
  (setq evil-motion-state-modes nil)
  (setq evil-insert-state-modes nil)
  (setq evil-respect-visual-line-mode t)
  (setq evil-want-abbrev-expand-on-insert-exit t)
  (setq evil-want-keybinding nil)
  (setq evil-undo-system 'undo-redo)
  (setq evil-symbol-word-search t)
  (setq evil-disable-insert-state-bindings t)
  (evil-mode +1)
  :config
  (evil-set-initial-state 'prog-mode 'normal)
  (evil-set-leader '(normal visual) (kbd "SPC"))
  (evil-define-key '(normal visual) 'global
    (kbd "M-.") nil
    (kbd "C-.") nil
    (kbd "C-r") nil
    (kbd "C-y") nil
    (kbd "C-e") #'move-end-of-line
    ;; file / dired / buffer
    (kbd "<leader> x d") #'dired
    (kbd "<leader> x j") #'dired-jump
    (kbd "<leader> f f") #'find-file
    (kbd "<leader> b b") #'ibuffer
    (kbd "<leader> b k") #'kill-current-buffer
    (kbd "<leader> b s") #'save-buffer
    (kbd "<leader> SPC") #'consult-buffer
    ;; magit
    (kbd "<leader> g g") #'magit-status
    (kbd "<leader> g l") #'magit-log-current
    (kbd "<leader> g d") #'magit-diff-buffer-file
    ;; project
    (kbd "<leader> p b") #'consult-project-buffer
    (kbd "<leader> p p") #'project-switch-project
    (kbd "<leader> p f") #'project-find-file
    (kbd "<leader> p k") #'project-kill-buffers
    (kbd "<leader> p d") #'project-dired
    ;; help
    (kbd "<leader> h m") #'describe-mode
    (kbd "<leader> h f") #'describe-function
    (kbd "<leader> h v") #'describe-variable
    (kbd "<leader> h k") #'describe-key)
  )

(provide 'init-evil)
;;; init-evil.el ends here
