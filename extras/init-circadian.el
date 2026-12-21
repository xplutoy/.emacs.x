;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-21 21:21:46

;;; Commentary:

;;

;;; Code:

(use-package circadian
  :init
  (setq circadian-themes '((:sunrise . modus-operandi)
                           (:sunset  . modus-vivendi)))
  (circadian-setup))

(provide 'init-circadian)
;;; init-circadian.el ends here
