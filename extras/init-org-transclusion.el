;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-13 12:44:17

;;; Commentary:

;;

;;; Code:

(use-package org-transclusion
  :bind (("C-c n t" . org-transclusion-add)
	 ("C-c n T" . org-transclusion-make-from-link)
	 ("C-c n m" . org-transclusion-transient-menu)))

(provide 'init-org-transclusion)
;;; init-org-transclusion.el ends here
