;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-12 18:24:33

;;; Commentary:

;;

;;; Code:

(use-package flash
  :custom
  (flash-autojump t)
  (flash-min-pattern-length 2)
  :config
  (keymap-global-set "M-g j" #'flash-jump)
  (flash-isearch-mode +1))

(provide 'init-flash)
;;; init-flash.el ends here
