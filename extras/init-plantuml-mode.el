;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-27 06:10:14

;;; Commentary:

;;

;;; Code:

(use-package plantuml-mode
  :custom
  (plantuml-default-exec-mode 'jar)
  (plantuml-jar-path org-plantuml-jar-path)
  :config
  (unless (file-exists-p plantuml-jar-path)
    (plantuml-download-jar))
  (with-eval-after-load 'org
    (add-to-list 'org-src-lang-modes '("plantuml" . plantuml))))

(use-package graphviz-dot-mode)

(provide 'init-plantuml-mode)
;;; init-plantuml-mode.el ends here
