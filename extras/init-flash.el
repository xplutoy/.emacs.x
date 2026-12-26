;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-12 18:24:33

;;; Commentary:

;;

;;; Code:

(use-package flash
  :bind ("M-g j" . flash-jump)
  :config
  (setopt flash-autojump t)
  (setopt flash-min-pattern-length 2)
  (flash-isearch-mode +1))

(provide 'init-flash)
;;; init-flash.el ends here
