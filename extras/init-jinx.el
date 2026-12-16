;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-16 19:59:56

;;; Commentary:

;;

;;; Code:

(use-package jinx
  :hook (emacs-startup . global-jinx-mode)
  :bind (("M-$" . jinx-correct)
	 ("C-M-$" . jinx-languages))
  :init (setopt jinx-languages "en_US"))

(provide 'init-jinx)
;;; init-jinx.el ends here
