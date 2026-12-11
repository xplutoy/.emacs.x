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
  ;; (setopt gptel-log-level 'debug)
  (setopt gptel-curl-extra-args '("-y60"))
  (when yx/winp
    (setopt gptel-use-curl nil))

  (gptel-make-deepseek "DeepSeek"
    :key 'gptel-api-key
    :stream t)

  (gptel-make-openai "Qwen"
    :host "llm-zmu9b4f753o1fdzp.cn-beijing.maas.aliyuncs.com"
    :endpoint "/compatible-mode/v1/chat/completions"
    :key 'gptel-api-key
    :stream t
    :models '(qwen4-max))

  ;; (setopt gptel-mode 'deepseek-flash)
  ;; (setopt gptel-backend (gptel-get-backend "DeepSeek"))
  (setopt gptel-mode 'qwen4-max)
  (setopt gptel-backend (gptel-get-backend "Qwen"))

  (add-hook 'gptel-mode-hook #'gptel-highlight-mode)
  (add-hook 'gptel-post-response-functions #'gptel-end-of-response))

(use-package gptel-agent
  :vc ( :url "https://github.com/karthink/gptel-agent"
	:rev :newest)
  :bind ("C-c g g" . gptel-agent)
  :config (gptel-agent-update))

(provide 'init-gptel)
;;; init-gptel.el ends here
