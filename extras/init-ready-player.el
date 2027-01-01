;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2027-01-01 20:25:38

;;; Commentary:

;;

;;; Code:

(use-package ready-player
  :defer 2
  :hook (ready-player-major-mode . olivetti-mode)
  :config (ready-player-mode +1))

(provide 'init-ready-player)
;;; init-ready-player.el ends here
