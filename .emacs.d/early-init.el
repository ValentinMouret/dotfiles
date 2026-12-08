;;; early-init.el --- -*- lexical-binding: t -*-
;;
;; Filename: early-init.el
;; Description: Early initialization
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; This file is run before init.el.
;; Draws inspiration from:
;; - https://github.com/jamescherti/minimal-emacs.d
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

;; Disable package.el to avoid conflicts with straight.el
(setq package-enable-at-startup nil)

;; Increase the garbage collection threshold to speed up initialization.
(defvar vm/gc-cons-threshold (* 64 1024 1024)
  "The value of `gc-cons-threshold' after Emacs startup.")

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

(defun vm/restore-gc-threshold-after-startup ()
  "Restore the normal GC threshold after initialization."
  (setq gc-cons-threshold vm/gc-cons-threshold
        gc-cons-percentage 0.1))

(add-hook 'emacs-startup-hook #'vm/restore-gc-threshold-after-startup)

;; Prefer loading newer compiled files
(setq load-prefer-newer t)

;; Increase how much is read from processes in a single chunk (default is 4kb).
(setq read-process-output-max (* 1024 1024))

;; Disable UI chrome before the initial frame is created to avoid flicker.
(unless (eq system-type 'darwin)
  (push '(menu-bar-lines . 0) default-frame-alist))
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(ns-transparent-titlebar . t) default-frame-alist)
(push '(ns-appearance . dark) default-frame-alist)
(push '(font . "JetBrainsMono Nerd Font-14") default-frame-alist)

(setq inhibit-startup-message t)

;; Reduce rendering/line scan work by not rendering cursors or regions in
;; non-focused windows.
(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

;; Disable warnings from the legacy advice API. They aren't useful.
(setq ad-redefinition-action 'accept)
(add-to-list 'warning-suppress-types '(lexical-binding))

;; Declared by ffap.
(defvar ffap-machine-p-known)

;; Don't ping things that look like domain names.
(setq ffap-machine-p-known 'reject)

;; Font compacting can be very resource-intensive, especially when rendering
;; icon fonts. This will increase memory usage.
(setq inhibit-compacting-font-caches t)

;; Allow for shorter responses: "y" for yes and "n" for no.
(setq use-short-answers t)
(defalias #'view-hello-file #'ignore)  ; Never show the hello file

(add-to-list 'load-path (expand-file-name "elisp" user-emacs-directory))

(provide 'early-init)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; early-init.el ends here
