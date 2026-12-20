;;; -*- lexical-binding: t -*-

;; Author:  yangxue <yangxue.cs@foxmail.com>
;; Created: 2024-07-05 11:18:22
;; License: GPLv3

;;; Commentary:

;;

;;; Code:

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(abbrev-mode t)
 '(auto-revert-avoid-polling t)
 '(auto-revert-verbose nil)
 '(auto-save-visited-interval 15)
 '(backward-delete-char-untabify-method 'hungry)
 '(bibtex-align-at-equal-sign t)
 '(bibtex-dialect 'biblatex)
 '(bidi-paragraph-direction 'left-to-right)
 '(c-default-style
   '((c-mode . "linux") (c++-mode . "linux") (java-mode . "java") (awk-mode . "awk") (other . "gnu")))
 '(c-ts-indent-offset 8)
 '(c-ts-mode-indent-style 'linux)
 '(calendar-date-style 'iso)
 '(calendar-week-start-day 1)
 '(comint-scroll-to-bottom-on-input t)
 '(compilation-auto-jump-to-first-error t)
 '(compilation-scroll-output 'first-error)
 '(completion-auto-select 'second-tab)
 '(completion-eager-display t)
 '(completion-pcm-leading-wildcard t)
 '(completions-group t)
 '(completions-sort 'historical)
 '(cua-rectangle-mark-key [C-S-return])
 '(delete-by-moving-to-trash t)
 '(delete-old-versions t)
 '(dired-auto-revert-buffer 'dired-directory-changed-p)
 '(dired-clean-confirm-killing-deleted-buffers nil)
 '(dired-dwim-target t)
 '(dired-kill-when-opening-new-dired-buffer t)
 '(dired-mouse-drag-files t)
 '(dired-movement-style 'cycle)
 '(display-line-numbers-width 4)
 '(ediff-split-window-function 'split-window-horizontally)
 '(ediff-window-setup-function 'ediff-setup-windows-plain)
 '(eglot-autoshutdown t)
 '(eglot-events-buffer-config '(:size 0 :format short))
 '(eglot-extend-to-xref t)
 '(eglot-report-progress nil)
 '(eglot-sync-connect nil)
 '(eldoc-help-at-pt t)
 '(elisp-fontify-semantically t)
 '(enable-recursive-minibuffers t)
 '(epa-file-cache-passphrase-for-symmetric-encryption t)
 '(epa-keys-select-method 'minibuffer)
 '(epg-pinentry-mode 'loopback)
 '(eshell-history-isearch 'dwim)
 '(fast-but-imprecise-scrolling t)
 '(ffap-machine-p-known 'reject)
 '(fill-column 100)
 '(flymake-fringe-indicator-position 'right-fringe)
 '(flyspell-issue-message-flag nil)
 '(flyspell-issue-welcome-flag nil)
 '(frame-resize-pixelwise t)
 '(gdb-many-windows t)
 '(gdb-restore-window-configuration-after-quit t)
 '(global-auto-revert-non-file-buffers t)
 '(global-hl-line-sticky-flag 'window)
 '(gnus-interactive-exit nil)
 '(gnus-read-newsrc-file nil)
 '(gnus-save-newsrc-file nil)
 '(gnus-use-dribble-file nil)
 '(grep-use-headings t)
 '(gud-highlight-current-line t)
 '(help-window-keep-selected t)
 '(help-window-select t)
 '(hs-show-indicators t)
 '(hscroll-margin 2)
 '(ibuffer-default-sorting-mode 'major-mode)
 '(ibuffer-human-readable-size t)
 '(ibuffer-show-empty-filter-groups nil)
 '(imenu-flatten 'prefix)
 '(inhibit-startup-buffer-menu t)
 '(inhibit-startup-screen t)
 '(initial-major-mode 'text-mode)
 '(initial-scratch-message nil)
 '(isearch-allow-motion t)
 '(isearch-allow-scroll 'unlimited)
 '(isearch-lazy-count t)
 '(isearch-motion-changes-direction t)
 '(isearch-yank-on-move 'shift)
 '(ispell-dictionary "en_US")
 '(ispell-following-word t)
 '(ispell-quietly t)
 '(jit-lock-defer-time 0)
 '(kill-buffer-quit-windows t)
 '(kill-region-dwim 'emacs-word)
 '(line-move-visual nil)
 '(mail-user-agent 'gnus-user-agent)
 '(message-confirm-send t)
 '(message-directory "~/.Mail/")
 '(message-send-mail-function 'smtpmail-send-it)
 '(minibuffer-visible-completions t)
 '(mode-line-collapse-minor-modes t)
 '(modus-themes-bold-constructs t)
 '(modus-themes-italic-constructs t)
 '(modus-themes-mixed-fonts t)
 '(modus-themes-variable-pitch-ui t)
 '(mouse-wheel-progressive-speed nil)
 '(mouse-wheel-tilt-scroll t)
 '(org-M-RET-may-split-line nil)
 '(org-agenda-inhibit-startup t)
 '(org-agenda-remove-tags t)
 '(org-agenda-show-future-repeats 'next)
 '(org-agenda-skip-deadline-if-done t)
 '(org-agenda-skip-scheduled-if-deadline-is-shown t)
 '(org-agenda-skip-scheduled-if-done t)
 '(org-agenda-skip-timestamp-if-deadline-is-shown t)
 '(org-agenda-skip-timestamp-if-done t)
 '(org-agenda-span 'day)
 '(org-agenda-start-with-follow-mode t)
 '(org-agenda-start-with-log-mode 'only)
 '(org-blank-before-new-entry '((heading) (plain-list-item)))
 '(org-cite-export-processors '((t basic "numeric" "numeric")))
 '(org-crypt-key nil)
 '(org-cycle-include-plain-lists 'integrate)
 '(org-cycle-separator-lines -1)
 '(org-export-dispatch-use-expert-ui t)
 '(org-export-use-babel nil)
 '(org-export-with-broken-links 'mark)
 '(org-fontify-done-headline nil)
 '(org-fontify-quote-and-verse-blocks t)
 '(org-fontify-whole-heading-line t)
 '(org-footnote-auto-adjust t)
 '(org-footnote-section nil)
 '(org-goto-interface 'outline-path-completion)
 '(org-hide-emphasis-markers t)
 '(org-id-link-to-org-use-id 'create-if-interactive)
 '(org-image-max-width 0.85)
 '(org-insert-heading-respect-content t)
 '(org-latex-compiler "xelatex")
 '(org-log-done 'time)
 '(org-log-into-drawer t)
 '(org-modules '(ol-eww ol-info))
 '(org-outline-path-complete-in-steps nil)
 '(org-pretty-entities t)
 '(org-pretty-entities-include-sub-superscripts nil)
 '(org-preview-latex-default-process 'xelatex)
 '(org-refile-targets '((nil :maxlevel . 2)))
 '(org-refile-use-outline-path 'file)
 '(org-reverse-note-order t)
 '(org-special-ctrl-a/e t)
 '(org-special-ctrl-k t)
 '(org-startup-folded 'show2levels)
 '(org-startup-truncated nil)
 '(org-startup-with-latex-preview t)
 '(org-support-shift-select t)
 '(org-tags-column 0)
 '(org-todo-keywords
   '((sequence "TODO(t!)" "NEXT(n!)" "WAIT(w@/!)" "|" "DONE(d!)" "PEND(p!)" "CANC(c@/!)")))
 '(org-use-speed-commands t)
 '(org-use-tag-inheritance "^@")
 '(org-yank-adjusted-subtrees t)
 '(package-check-signature nil)
 '(package-install-upgrade-built-in t)
 '(prettify-symbols-unprettify-at-point 'right-edge)
 '(project-mode-line t)
 '(project-vc-extra-root-markers '(".dir-locals.el"))
 '(project-vc-ignores '(".venv" ".vscode" ".git" "build"))
 '(python-indent-guess-indent-offset-verbose nil)
 '(python-shell-dedicated 'project)
 '(quit-restore-window-no-switch t)
 '(read-extended-command-predicate 'command-completion-default-include-p)
 '(read-mail-command 'gnus)
 '(reb-re-syntax 'string)
 '(recentf-auto-cleanup 300)
 '(recentf-max-saved-items 200)
 '(recentf-show-messages nil)
 '(remote-file-name-inhibit-auto-save t)
 '(remote-file-name-inhibit-auto-save-visited t)
 '(remote-file-name-inhibit-locks t)
 '(repeat-exit-timeout 2.0)
 '(require-final-newline t)
 '(ring-bell-function 'ignore)
 '(save-interprogram-paste-before-kill t)
 '(save-place-autosave-interval 60)
 '(scroll-conservatively 20)
 '(scroll-down-aggressively 0.01)
 '(scroll-error-top-bottom t)
 '(scroll-margin 3)
 '(scroll-preserve-screen-position 1)
 '(scroll-up-aggressively 0.01)
 '(sentence-end-double-space nil)
 '(set-mark-command-repeat-pop t)
 '(shell-kill-buffer-on-exit t)
 '(show-paren-context-when-offscreen t)
 '(speedbar-prefer-window t)
 '(switch-to-buffer-obey-display-actions t)
 '(switch-to-prev-buffer-skip 'this)
 '(tab-always-indent 'complete)
 '(tab-bar-close-button-show nil)
 '(tab-bar-show 1)
 '(tab-line-close-button-show 'selected)
 '(tags-revert-without-query t)
 '(track-eol t)
 '(tramp-use-scp-direct-remote-copying t)
 '(treesit-enabled-modes t)
 '(use-dialog-box nil)
 '(use-package-always-defer t)
 '(use-package-always-ensure t)
 '(use-package-expand-minimally t)
 '(use-package-vc-prefer-newest t)
 '(use-short-answers t)
 '(vc-auto-revert-mode t)
 '(vc-dir-auto-hide-up-to-date t)
 '(vc-follow-symlinks t)
 '(vc-handled-backends '(Git))
 '(version-control t)
 '(view-lossage-auto-refresh t)
 '(view-read-only t)
 '(winner-boring-buffers
   '("*Completions*" "*Help*" "*Buffer List*" "*Compile-Log*" "*Messages*" "*Backtrace*"))
 '(winner-boring-buffers-regexp "^magit")
 '(word-wrap-by-category t)
 '(xref-history-storage 'xref-window-local-history))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(org-level-1 ((t (:overline t :weight extrabold :height 1.2))))
 '(org-level-2 ((t (:weight bold :height 1.15))))
 '(org-level-3 ((t (:weight semibold :height 1.1))))
 '(org-level-4 ((t (:weight medium :height 1.05))))
 '(org-quote ((t (:inherit org-block :slant italic)))))

;;; Build-in

(defconst yx/macp   (eq system-type 'darwin))
(defconst yx/winp   (eq system-type 'windows-nt))

(setopt user-full-name "xplutoyz")
(setopt user-mail-address "yangxue.cs@foxmail.com")

(setopt epa-file-encrypt-to user-mail-address)

(setopt auth-sources `("~/.authinfo"
		       "~/.authinfo.gpg"
		       ,(expand-file-name ".authinfo.gpg" user-emacs-directory)))

(setopt display-buffer-alist '(("\\`\\*\\(Org Links\\|Compile-Log\\)\\*\\'"
				(display-buffer-no-window)
				(allow-no-window . t))))

(windmove-default-keybindings 'control)
(windmove-swap-states-default-keybindings '(control shift))

(defun yx/text-mode-init-h()
  (setq-local line-spacing 2)
  (variable-pitch-mode +1)
  (word-wrap-whitespace-mode +1)
  (visual-wrap-prefix-mode +1))
(add-hook 'text-mode-hook #'yx/text-mode-init-h)

(defun yx/global-minor-mode-init-h ()
  "Toggle frequently used global minor modes."

  (which-key-mode +1)
  (global-completion-preview-mode +1)
  (global-prettify-symbols-mode +1)
  (global-so-long-mode +1)
  (mouse-shift-adjust-mode +1)
  (context-menu-mode +1)
  (global-goto-address-mode +1)
  (repeat-mode +1)
  (winner-mode +1)
  (save-place-mode +1)
  (auto-save-visited-mode +1)
  (global-auto-revert-mode +1)
  (midnight-mode +1)
  (recentf-mode +1)
  (savehist-mode +1)
  (cua-selection-mode +1)
  (window-divider-mode +1)
  (global-hl-line-mode +1)
  (pixel-scroll-precision-mode +1)
  (toggle-indicate-empty-lines +1))

(add-hook 'after-init-hook #'yx/global-minor-mode-init-h)

;;; Keybindings

(keymap-global-unset "C-z")
(keymap-global-unset "<pinch>")
(keymap-global-unset "C-<wheel-up>")
(keymap-global-unset "C-<wheel-down>")

(keymap-global-set "C-/"      #'undo-only)
(keymap-global-set "M-0"      #'delete-window)
(keymap-global-set "M-1"      #'delete-other-windows)
(keymap-global-set "M-["      #'scroll-other-window-down)
(keymap-global-set "M-]"      #'scroll-other-window)

(keymap-global-set "C-M-/"    #'hippie-expand)
(keymap-global-set "C-c a"    #'org-agenda)
(keymap-global-set "C-c c"    #'org-capture)
(keymap-global-set "C-c l"    #'org-store-link)
(keymap-global-set "C-c d"    #'duplicate-dwim)
(keymap-global-set "C-c s"    #'scratch-buffer)
(keymap-global-set "C-c h"    #'hs-toggle-hiding)

(keymap-global-set "C-x C-b"  #'ibuffer)

(let ((trans-keys '(("C-；" . "C-;")
		    ("C-。" . "C-.")
		    ("C-：" . "C-:")
		    ("C-，" . "C-,")
		    ("M-；" . "M-;")
		    ("M-。" . "M-.")
		    ("M-：" . "M-:")
		    ("M-，" . "M-,"))))
  (dolist (keys trans-keys)
    (keymap-set key-translation-map (car keys) (cdr keys))))

(with-eval-after-load 'flyspell
  (keymap-unset flyspell-mode-map "C-.")
  (keymap-unset flyspell-mode-map "C-,")
  (keymap-unset flyspell-mode-map "C-;")
  (keymap-unset flyspell-mode-map "C-M-i")
  (keymap-unset flyspell-mode-map "C-c $"))

(keymap-global-set "<f8>" #'speedbar-window)
(with-eval-after-load 'speedbar
  (keymap-set speedbar-mode-map "q" #'delete-window)
  (keymap-set speedbar-mode-map "TAB" #'speedbar-toggle-line-expansion))

(with-eval-after-load 'isearch
  (keymap-substitute isearch-mode-map #'isearch-delete-char #'isearch-del-char))

(use-package mode-line-invisible-mode
  :ensure nil
  :hook (help-mode term-mode shell-mode eshell-mode comint-mode eat-mode ghostel-mode))

;;; UI

(dolist (charset '(han cjk-misc))
  (set-fontset-font t charset (font-spec :family yx/font-cn :height 1.0)))

(load-theme 'modus-operandi t)

(setopt nobreak-char-display nil)
(setopt mode-line-end-spaces '(:eval (if (display-graphic-p) " 　" "-%-")))
(setopt frame-title-format '(buffer-file-name "%f" ("%b")))

;;; System

(require 'server)
(or (server-running-p) (server-start))

(defun yx/exec-path-and-PATH-update (paths)
  "Update `exec-path' and `PATH' environment variable."
  (setopt exec-path (append
		     (mapcar #'expand-file-name paths) exec-path))
  (setenv "PATH" (string-join exec-path path-separator)))

(when yx/macp
  (yx/exec-path-and-PATH-update `("~/.local/bin"
				  "/Library/TeX/texbin"
				  ,(concat (invocation-directory) "bin"))))

(when yx/winp
  (w32-register-hot-key [s-])
  (w32-register-hot-key [H-])
  (setopt w32-pipe-read-delay 0)
  (setopt w32-get-true-file-attributes nil)
  (setopt w32-pipe-buffer-size  (* 64 1024))
  (yx/exec-path-and-PATH-update '("C:\\msys64\\ucrt64\\bin"
				  "C:\\msys64\\usr\\bin")))

;;; Extras

(require 'package)
(require 'use-package-ensure)

(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

(add-to-list 'load-path (locate-user-emacs-file "lisp"))
(add-to-list 'load-path (locate-user-emacs-file "extras"))

;;;; core
(require 'init-tools)
(require 'init-completion)
(require 'init-writing)
(require 'init-programing)

;;;; extras
(require 'init-gcmh)
(require 'init-gptel)
(require 'init-denote)
(require 'init-howm)
(require 'init-color-rg)
(require 'init-ultra-scroll)
(require 'init-spacious-padding)
(require 'init-elfeed)
(require 'init-kirigami)
(require 'init-casual)
(require 'init-popper)
(require 'init-terminal)
(require 'init-diff-hl)
(require 'init-pyim)
(require 'init-org-transclusion)
(require 'init-org-modern)
(require 'init-valign)
(require 'init-flash)

(load (locate-user-emacs-file "user-config.el") :noerror)
