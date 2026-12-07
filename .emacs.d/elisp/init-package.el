;;; init-package.el --- -*- lexical-binding: t -*-
;;
;; Filename: init-package.el
;; Description: Initialize Package Management using straight.el
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; This file initializes straight.el package manager with use-package
;; integration. All packages are managed through straight.el for
;; reproducible builds and better version control.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

;; Work around straight.el autoload cache bug (see #5476) which can evaluate
;; cached autoloads without lexical-binding and trigger errors like
;; "Symbol's value as variable is void: symbol".
(setq straight-cache-autoloads nil)

(eval-and-compile
  (setq use-package-expand-minimally t
        use-package-enable-imenu-support t))

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Tell straight.el which packages are provided by Emacs itself.  Registering
;; these before any third-party recipe prevents dependencies from replacing
;; the built-in copies.
(dolist (pkg '(use-package bind-key project flymake xref eldoc eglot jsonrpc
               external-completion org which-key))
  (straight-use-package `(,pkg :type built-in)))

(require 'use-package)
(setq straight-use-package-by-default t)

;; Load shell environment early so `executable-find' works during init.
(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :custom
  (exec-path-from-shell-variables
   '("PATH" "MANPATH" "SSH_AUTH_SOCK" "GOOGLE_APPLICATION_CREDENTIALS"))
  :config
  (when (or (daemonp) (memq window-system '(mac ns)))
    (exec-path-from-shell-initialize)))

;; Keep package state files out of ~/.emacs.d root.
(use-package no-littering
  :demand t
  :init
  (setq no-littering-etc-directory (expand-file-name "etc/" user-emacs-directory)
        no-littering-var-directory (expand-file-name "var/" user-emacs-directory)))

(use-package diminish)

;; Helper function to update straight packages
(defun straight-update-all ()
  "Update, rebuild, and freeze all straight.el packages."
  (interactive)
  (straight-pull-all)
  (straight-rebuild-all)
  (straight-freeze-versions))

(provide 'init-package)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-package.el ends here
