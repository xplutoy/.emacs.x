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
  (setq howm-follow-theme t)
  (setq howm-keyword-case-fold-search t)
  (setq howm-refresh-after-save nil)
  (setq howm-directory (expand-file-name "memo" org-directory))
  (add-hook 'org-mode-hook #'howm-mode))

(provide 'init-howm)
;;; init-howm.el ends here
