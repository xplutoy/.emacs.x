;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-25 00:29:43

;;; Commentary:

;;

;;; Code:

(use-package dumb-jump
  :init
  (setq dumb-jump-prefer-searcher 'rg)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate 80))

(provide 'init-dumb-jump)
;;; init-dumb-jump.el ends here
