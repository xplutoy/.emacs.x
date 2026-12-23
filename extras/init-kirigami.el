;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-08-29 17:29:39

;;; Commentary:

;;

;;; Code:

(use-package kirigami
  :custom
  (kirigami-show-menu-bar t)
  (kirigami-show-context-menu t)
  :init
  (kirigami-global-mode +1)
  (keymap-global-set "C-c z" #'kirigami-toggle-fold))


(provide 'init-kirigami)
;;; init-kirigami.el ends here
