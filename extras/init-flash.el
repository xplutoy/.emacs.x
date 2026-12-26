;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-12 18:24:33

;;; Commentary:

;;

;;; Code:

(use-package flash
  :init
  (setopt flash-autojump t)
  (setopt flash-min-pattern-length 2)
  (keymap-global-set "M-g j" #'flash-jump)
  (flash-isearch-mode +1))

(provide 'init-flash)
;;; init-flash.el ends here
