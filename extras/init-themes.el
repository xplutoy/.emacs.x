;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2025-03-30 01:22:58

;;; Commentary:

;;

;;; Code:

(use-package ef-themes
  :custom
  (ef-themes-mixed-fonts t)
  (ef-themes-variable-pitch-ui t))

(use-package doric-themes)

(use-package catppuccin-theme
  :custom
  ;; (catppuccin-flavor 'latte)
  (catppuccin-italic-comments t)
  (catppuccin-dark-line-numbers-background t))

(provide 'init-themes)
;;; init-themes.el ends here
