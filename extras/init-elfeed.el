;;; -*- lexical-binding: t -*-

;; Author:  xplutoyz
;; Created: 2025-03-07 21:21:36

;;; Commentary:

;;

;;; Code:

(use-package elfeed
  :hook (elfeed-show-mode . olivetti-mode)
  :custom
  (elfeed-curl-timeout 5)
  (elfeed-feeds '(("https://planet.emacslife.com/atom.xml")
		  ("https://towardsdatascience.com/feed")
		  ("https://www.cppstories.com/index.xml")
		  ("https://federicosarrocco.com/rss.xml")
		  ("https://eli.thegreenplace.net/feeds/all.atom.xml")
		  ("https://spaces.ac.cn/feed")
		  ("https://neozhaoliang.github.io/atom.xml")
		  ("https://johncarlosbaez.wordpress.com/feed/")
		  ("https://lilianweng.github.io/index.xml")
		  ("https://rss.arxiv.org/rss/cs.RO" :no-update t)
		  ("https://rss.arxiv.org/rss/cs.CV" :no-update t)
		  ("https://manateelazycat.github.io/feed.xml" :title "LazyCat")
		  ("https://www.ruanyifeng.com/blog/atom.xml")
		  ("https://www.jamescherti.com/feed/")))
  :config
  (when yx/winp
    (setopt elfeed-use-curl nil))
  (defun yx/elfeed-show-quit ()
    "Kill current elfeed-entry buffer and switch to elfeed-search buffer."
    (interactive)
    (when (derived-mode-p 'elfeed-show-mode)
      (kill-buffer (current-buffer))
      (switch-to-buffer (get-buffer "*elfeed-search*") nil t)))

  (keymap-set elfeed-show-mode-map "q" #'yx/elfeed-show-quit))


(provide 'init-elfeed)
;;; init-elfeed.el ends here
