;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-09-11 09:00:01

;;; Commentary:

;;

;;; Code:

(use-package pyim
  :custom
  (default-input-method "pyim")
  (pyim-enable-shortcode nil)
  (pyim-candidates-search-buffer-p nil)
  (pyim-english-input-switch-functions '(pyim-probe-auto-english
					 pyim-probe-program-mode
					 pyim-probe-org-speed-commands
					 pyim-probe-org-structure-template))
  (pyim-punctuation-half-width-functions '(pyim-probe-punctuation-line-beginning
					   pyim-probe-punctuation-after-punctuation))
  :config
  ;; (use-package pyim-basedict)
  ;; (pyim-basedict-enable)
  (pyim-default-scheme 'xiaohe-shuangpin)
  (keymap-global-set "M-i" #'pyim-convert-string-at-point)
  (with-eval-after-load 'evil
    (push 'pyim-probe-evil-normal-mode pyim-english-input-switch-functions))
  (add-to-list 'pyim-dicts `(:name "rime-ice" :file ,(nol-expand-etc "rime-ice.pyim"))))

(provide 'init-pyim)
;;; init-pyim.el ends here
