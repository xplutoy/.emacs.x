;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-11-28 11:55:38

;;; Commentary:

;;

;;; Code:

(use-package wizard
  :vc (:url "https://github.com/jamescherti/wizard.el"
	    :rev :newest))

(wizard-hl-todo-mode 1)
(keymap-global-set "C-c r" #'wizard-replace-symbol-at-point)
(keymap-global-set "M-s h h" #'wizard-toggle-highlight-at-point)

(provide 'init-wizard)
;;; init-wizard.el ends here
