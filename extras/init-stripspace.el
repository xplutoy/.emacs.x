;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-24 19:13:30

;;; Commentary:

;;

;;; Code:

(use-package stripspace
  :hook ((prog-mode text-mode conf-mode) . stripspace-local-mode)
  :custom
  (stripspace-only-if-initially-clean t))

(provide 'init-stripspace)
;;; init-stripspace.el ends here
