;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-13 16:24:00

;;; Commentary:

;;

;;; Code:

(use-package howm
  :demand t
  :init
  (require 'howm-org)
  (setq howm-keyword-case-fold-search t)
  (setq howm-directory (expand-file-name "howms" org-directory)))

(provide 'init-howm)
;;; init-howm.el ends here
