;;; init-global-config.el --- -*- lexical-binding: t -*-
;;
;; Filename: init-global-config.el
;; Description: Initialize Global Configurations
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; This file initializes global configurations.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(eval-when-compile
  (require 'init-const))

(dolist (dir (list vm/state-directory
                   vm/backup-directory
                   vm/auto-save-directory
                   vm/url-directory))
  (make-directory dir t))

(use-package bookmark
  :straight nil
  :custom
  (bookmark-default-file vm/bookmark-file))

(use-package sudo-edit
  :commands (sudo-edit))

;; Unbind unneeded keys
(global-set-key (kbd "M-z") nil)
(global-set-key (kbd "M-m") nil)
(global-set-key (kbd "C-x C-z") nil)
;; Truncate lines
(global-set-key (kbd "C-x C-l") #'toggle-truncate-lines)
;; Adjust font size like web browsers
(global-set-key (kbd "C-=") #'text-scale-increase)
(global-set-key (kbd "C-+") #'text-scale-increase)
(global-set-key (kbd "C--") #'text-scale-decrease)
;; Move up/down paragraph
(global-set-key (kbd "M-n") #'forward-paragraph)
(global-set-key (kbd "M-p") #'backward-paragraph)

;; Trim trailing whitespace only on edited lines to keep diffs clean.
(use-package ws-butler
  :diminish
  :hook ((prog-mode text-mode conf-mode) . ws-butler-mode))

;; Replace selection on insert
(delete-selection-mode 1)
;; Delete region without adding to kill ring (for backspace on selection)
(setq delete-active-region t)

;; Delete functions that don't touch kill ring
(defun vm/delete-word (arg)
  "Delete forward ARG words without adding to kill ring."
  (interactive "p")
  (delete-region (point) (progn (forward-word arg) (point))))

(defun vm/backward-delete-word (arg)
  "Delete backward ARG words without adding to kill ring."
  (interactive "p")
  (delete-region (point) (progn (backward-word arg) (point))))

(global-set-key (kbd "M-d") #'vm/delete-word)
(global-set-key (kbd "M-DEL") #'vm/backward-delete-word)

;; Disable shift-select (Shift+movement extending region)
(setq shift-select-mode nil)

;; Enable electric-pair-mode to wrap selections with pairs
(electric-pair-mode 1)

;; Repeat-mode allows repeating multi-key commands (e.g. C-x o o o)
(repeat-mode 1)

;; Map Alt key to Meta
(setq x-alt-keysym 'meta)

(use-package recentf
  :straight nil
  :hook (after-init . recentf-mode)
  :custom
  (recentf-save-file vm/recentf-file)
  (recentf-auto-cleanup 'never)
  (recentf-max-saved-items 200)
  (recentf-exclude (list (regexp-quote (expand-file-name package-user-dir))
                         (regexp-quote vm/state-directory)
                         ".cache"
                         ".cask"
                         ".elfeed"
                         "cache"
                         "ido.*"
                         "persp-confs"
                         "COMMIT_EDITMSG\\'"))
  :config
  (run-at-time nil (* 5 60) 'recentf-cleanup))

(use-package saveplace
  :straight nil
  :init
  (save-place-mode 1)
  :custom
  (save-place-file vm/save-place-file))

;; Save minibuffer history between sessions
(use-package savehist
  :straight nil
  :init
  (savehist-mode 1)
  :custom
  (savehist-file vm/savehist-file)
  (savehist-additional-variables '(search-ring regexp-search-ring))
  (savehist-autosave-interval 60))

;; Set history-length longer
(setq-default history-length 500)

(setq auto-save-file-name-transforms `((".*" ,vm/auto-save-directory t))
      auto-save-list-file-prefix (expand-file-name ".saves-" vm/auto-save-directory)
      backup-directory-alist `(("." . ,vm/backup-directory))
      backup-by-copying t
      version-control t
      delete-old-versions t
      kept-new-versions 20
      kept-old-versions 5
      url-cookie-file vm/url-cookie-file)

;; Ask before killing emacs
(setq confirm-kill-emacs 'y-or-n-p)

;; Confirm before terminating active subprocesses when closing Emacs.
(setq confirm-kill-processes t)

;; Turn Off Cursor Alarms
(setq ring-bell-function 'ignore)

;; Show Keystrokes in Progress Instantly
(setq echo-keystrokes 0.1)

;; Keep lock files enabled so concurrent Emacs sessions cannot silently
;; overwrite one another's work.
(setq-default create-lockfiles t)

;; Better Compilation
(setq-default compilation-always-kill t) ; kill compilation process before starting another
(setq-default compilation-ask-about-save nil) ; save all buffers on `compile'
(setq-default compilation-scroll-output t)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;; Move Custom-Set-Variables to Different File
(setq custom-file vm/custom-file)
(load custom-file 'noerror)

;; Mitigate slowness due to extremely long lines.
(global-so-long-mode 1)

;; Add a newline automatically at the end of the file upon save.
(setq require-final-newline t)

;; Enable `erase-buffer' function
(put 'erase-buffer 'disabled nil)

;; Default .args, .in, .out files to text-mode
(add-to-list 'auto-mode-alist '("\\.in\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\.out\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\.args\\'" . text-mode))

(provide 'init-global-config)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-global-config.el ends here
