;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2026-12-23 21:41:58

;;; Commentary:

;;

;;; Code:

(use-package agent-shell
  :bind ("C-z h" . agent-shell)
  :custom
  (agent-shell-preferred-agent-config 'deepseek)
  (agent-shell-deepseek-default-config-options '(("model" . "[\"qwen4-max\",\"qwen4-max\"]")
                                                 ("reasoning_effort" . "high"))))

(provide 'init-agent-shell)
;;; init-agent-shell.el ends here
