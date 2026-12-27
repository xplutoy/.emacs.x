;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-27 14:04:11

;;; Commentary:

;;

;;; Code:

(use-package diredfl
  :after dired
  :init (diredfl-global-mode +1))

(use-package dired-subtree
  :after dired
  :bind (:map dired-mode-map
	      ("<tab>" . #'dired-subtree-toggle))
  )

(provide 'init-diredfl)
;;; init-diredfl.el ends here
