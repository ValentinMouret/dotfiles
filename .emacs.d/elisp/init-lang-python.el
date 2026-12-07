;;; init-lang-python.el --- Python stack -*- lexical-binding: t; -*-

;;; Commentary:
;; Python configuration using Eglot (`ty') and Apheleia (`ruff').

;;; Code:

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("ty" "server"))))

(use-package python
  :straight nil
  :hook ((python-mode . subword-mode)
         (python-ts-mode . subword-mode)
         (python-mode . vm/eglot-ensure-file-buffer)
         (python-ts-mode . vm/eglot-ensure-file-buffer)))

(provide 'init-lang-python)
;;; init-lang-python.el ends here
