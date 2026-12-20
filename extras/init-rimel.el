;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-05 09:49:34

;;; Commentary:

;;

;;; Code:


(use-package rimel
  :init
  (setq default-input-method "rimel")
  (setq liberime-auto-build t)
  (setq liberime-user-data-dir (nol-expand-etc "rime"))
  (setq rimel-schema "double_pinyin_flypy")
  (setq rimel-disable-predicates '(rimel-predicate-prog-in-code-p
				   rimel-predicate-after-alphabet-char-p
				   rimel-predicate-current-uppercase-letter-p
				   rimel-predicate-org-in-src-block-p))
  (rimel-regexp-mode 1)
  (add-to-list 'rimel-keymap '("M-n" . "<next>"))
  (add-to-list 'rimel-keymap '("M-p" . "<prior>"))
  (keymap-global-set "M-i" #'rimel-convert-string-at-point)
  (with-eval-after-load 'evil
    (push 'rimel-predicate-evil-mode-p rimel-disable-predicates)))

(provide 'init-rimel)
;;; init-rimel.el ends here
