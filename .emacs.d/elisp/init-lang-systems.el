;;; init-lang-systems.el --- Rust, Go, C, Zig -*- lexical-binding: t; -*-

;;; Commentary:
;; Systems programming languages: Rust, Go, C, Zig.

;;; Code:

;;;; Rust

(use-package rust-mode
  :commands rust-run)

(with-eval-after-load 'rust-ts-mode
  (define-key rust-ts-mode-map (kbd "C-c C-c") #'rust-run))

(add-hook 'rust-ts-mode-hook #'vm/eglot-ensure-file-buffer)
(add-hook 'rust-ts-mode-hook #'subword-mode)

;;;; Go

(use-package go-ts-mode
  :straight nil
  :mode "\\.go\\'"
  :hook ((go-ts-mode . vm/eglot-ensure-file-buffer)
         (go-ts-mode . subword-mode)))

;;;; C

(add-hook 'c-mode-hook #'vm/eglot-ensure-file-buffer)
(add-hook 'c-mode-hook #'subword-mode)

;;;; Zig

(use-package zig-mode
  :mode "\\.zig\\'"
  :hook (zig-mode . vm/eglot-ensure-file-buffer))

(provide 'init-lang-systems)
;;; init-lang-systems.el ends here
