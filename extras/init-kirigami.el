;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-08-29 17:29:39

;;; Commentary:

;;

;;; Code:

(use-package kirigami
  :bind ("C-c z" . kirigami-toggle-fold)
  :custom
  (kirigami-show-menu-bar t)
  (kirigami-show-context-menu t)
  :config
  (kirigami-global-mode +1))


(provide 'init-kirigami)
;;; init-kirigami.el ends here
