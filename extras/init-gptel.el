;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2025-03-07 21:29:09

;;; Commentary:

;;

;;; Code:

(use-package gptel
  :bind (("C-c g r" . gptel-rewrite)
	 ("C-c <return>" . gptel-send)
	 ("C-c C-<return>" . gptel-menu))
  :init
  (setopt gptel-default-mode 'org-mode)
  (setopt gptel-curl-extra-args '("-y60"))
  (when yx/winp
    (setopt gptel-use-curl nil))

  (gptel-make-deepseek "DeepSeek"
    :stream t
    :key 'gptel-api-key)
  (setopt gptel-mode 'deepseek-flash)
  (setopt gptel-backend (gptel-get-backend "DeepSeek"))

  (add-hook 'gptel-mode-hook #'gptel-highlight-mode)
  (add-hook 'gptel-post-response-functions #'gptel-end-of-response))

(provide 'init-gptel)
;;; init-gptel.el ends here
