;;; init-editor.el --- -*- lexical-binding: t -*-
;;
;; Filename: init-editor.el
;; Description: Configures the editor part of Emacs.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(eval-when-compile
  (require 'init-const))

(unless *sys/mac?*
  (menu-bar-mode -1))

(setq mac-left-option-modifier  'meta
      mac-left-command-modifier 'meta
      mac-right-option-modifier nil)

(global-prettify-symbols-mode 1)

(defun add-pretty-lambda ()
  "Make some word or string show as pretty Unicode symbols.  See https://unicodelookup.com for more."
  (setq prettify-symbols-alist
        '(("lambda" . 955)
          ("delta" . 120517)
          ("epsilon" . 120518)
          ("->" . 8594)
          ("<=" . 8804)
          (">=" . 8805))))
(add-hook 'prog-mode-hook #'add-pretty-lambda)
(add-hook 'org-mode-hook #'add-pretty-lambda)

;; Show line numbers.
(column-number-mode)
(global-display-line-numbers-mode t)

(defun vm/disable-line-numbers ()
  "Disable line numbers in the current buffer."
  (display-line-numbers-mode -1))

;; Disable line numbers for some modes.
(dolist (mode '(org-mode-hook
                term-mode-hook
                shell-mode-hook
                eshell-mode-hook
                eat-mode-hook))
  (add-hook mode #'vm/disable-line-numbers))

(when (member "JetBrainsMono Nerd Font" (font-family-list))
  (set-frame-font "JetBrainsMono Nerd Font 14" nil t))
(setq font-use-system-font t)
(setq mac-allow-anti-aliasing t)  ; For macOS
(setq x-use-underline-position-properties nil)
(setq x-underline-at-descent-line t)

(setq-default indent-tabs-mode nil
              tab-width 2)

(require 'uniquify)

(setq uniquify-buffer-name-style 'forward)

;; Shows a list of buffers
(global-set-key (kbd "C-x C-b") 'ibuffer)

(defun reset-buffer-width ()
  "Reset the width of single buffers based on the screen resolution."
  (interactive)
  (let* ((px (and (display-graphic-p) (display-pixel-width)))
         (ratio (if (and (numberp px) (> px 1500)) 0.6 0.8)))
    (setq olivetti-body-width ratio)))

(use-package olivetti
  :init
  (reset-buffer-width)
  (defun vm/olivetti-managed-buffer-p (&optional buffer)
    "Return non-nil when BUFFER should be managed by `adjust-window-width'."
    (with-current-buffer (or buffer (current-buffer))
      (and (not (minibufferp))
           (not (string-prefix-p " " (buffer-name)))
           (not (frame-parent (window-frame)))
           (or (buffer-file-name)
               (derived-mode-p 'magit-mode 'prog-mode 'text-mode 'conf-mode)))))
  (defun adjust-window-width ()
    (if (and (vm/olivetti-managed-buffer-p)
             (one-window-p))
        (olivetti-mode 1)
      (when (bound-and-true-p olivetti-mode)
        (olivetti-mode -1))))
  :config
  (add-hook 'window-configuration-change-hook #'adjust-window-width))

(use-package golden-ratio
  :diminish
  :custom
  (golden-ratio-exclude-modes '(olivetti-mode
                                dired-sidebar-mode
                                imenu-list-major-mode
                                which-key-mode
                                lv-mode
                                ediff-mode))
  (golden-ratio-exclude-buffer-regexp '("\\`\\*which-key\\*\\'"
                                        "\\` \\*transient\\*\\'"
                                        "\\`\\*eldoc\\*\\'"
                                        "\\`\\*Embark"))
  :config
  (add-to-list 'golden-ratio-inhibit-functions
               (lambda () (bound-and-true-p popper-popup-status)))
  (add-to-list 'golden-ratio-inhibit-functions
               (lambda () (and (fboundp 'dirvish-curr) (dirvish-curr))))
  (golden-ratio-mode 1))

(use-package popper
  :bind (("M-o"   . popper-toggle)
         ("C-M-o" . popper-cycle)
         ("C-c w" . popper-toggle-type)
         ("C-c W" . popper-kill-latest-popup))
  :custom
  (popper-echo-dispatch-actions t)
  :init
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "\\*Warnings\\*"
          "Output\\*$"
          "\\*Async Shell Command\\*"
          "\\*eldoc\\*"
          help-mode
          helpful-mode
          compilation-mode
          flymake-diagnostics-buffer-mode
          eat-mode))
  (popper-mode +1)
  (popper-echo-mode +1))

(setq split-height-threshold nil)  ; Disable horizontal splitting
(setq split-width-threshold 0)     ; Enable vertical splitting regardless of window width

;; Optional: Make 'split-window-sensibly the preferred function
(setq split-window-preferred-function 'split-window-sensibly)

;; Undo/redo window layout changes with C-c <left> / C-c <right>.
(winner-mode 1)

(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode 1))

(use-package activities
  :init
  (activities-mode)
  (activities-tabs-mode)
  :bind
  (("C-c A d" . activities-define)
   ("C-c A D" . activities-discard)
   ("C-c A n" . activities-new)
   ("C-c A a" . activities-resume)
   ("C-c A s" . activities-suspend)
   ("C-c A k" . activities-kill)
   ("C-c A RET" . activities-switch)
   ("C-c A b" . activities-switch-buffer)
   ("C-c A g" . activities-revert)
   ("C-c A l" . activities-list))
  :custom
  ;; Keep tabs invisible; switch activities via C-c A commands.
  (tab-bar-show nil))

(blink-cursor-mode -1)

(use-package ef-themes
  :defer t
  :bind
  (("<f5>" . ef-themes-rotate)
   ("C-<f5>" . ef-themes-select)
   ("M-<f5>" . ef-themes-load-random))
  :config
  (setq ef-themes-mixed-fonts t)
  (setq ef-themes-italic-constructs t))

(provide 'init-editor)

;;; init-editor ends here
