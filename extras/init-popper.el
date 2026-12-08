;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-08-29 18:27:37

;;; Commentary:

;;

;;; Code:

(use-package popper
  :bind (("M-`"   . popper-toggle)
	 ("C-`"   . popper-cycle)
	 ("C-M-`" . popper-toggle-type))
  :custom
  (popper-reference-buffers
   '("\\*Messages\\*$"
     "\\*Warnings\\*$"
     "\\*Ibuffer\\*$"
     "Output\\*$"
     "\\*Backtrace\\*$"
     "\\*Apropos\\*$"
     "^\\*eldoc.*\\*$"
     "\\*[Wo]*Man.*\\*$"
     "\\*Customize Option.*\\*$"
     "\\*Async Shell Command\\*"
     "\\*Calendar\\*$"
     "^\\*Process List\\*$" process-menu-mode
     "^\\*.*eshell.*\\*.*$" eshell-mode
     "^\\*.*shell.*\\*.*$" shell-mode
     "^\\*.*terminal.*\\*.*$" term-mode
     "^\\*ghostel\\*$" ghostel-mode
     "\\*eat\\*" eat-mode
     "\\*Agenda Commands\\*"
     "\\*Org Select\\*"
     "\\*Capture\\*" "^CAPTURE-.*\\.org*"
     "\\*Embark \\(Collect\\|Live\\):.*\\*$"
     "^\\*eldoc.*\\*$"
     help-mode
     grep-mode
     occur-mode
     bookmark-bmenu-mode
     flymake-diagnostics-buffer-mode
     inferior-python-mode
     comint-mode
     compilation-mode))
  ;; (popper-group-function #'popper-group-by-project)
  :init
  (setopt popper-window-height
	  (lambda (win) (let ((desired-height (floor (/ (frame-height) 3))))
		     (fit-window-to-buffer win desired-height desired-height))))
  (popper-mode +1)
  (popper-echo-mode +1))

(provide 'init-popper)
;;; init-popper.el ends here
