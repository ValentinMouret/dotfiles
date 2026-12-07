;;; init-eglot.el --- Eglot language-server integration -*- lexical-binding: t; -*-

;;; Commentary:
;; Eglot language-server integration and asynchronous formatting.

;;; Code:

(defun vm/eglot-rename-with-default (original &optional newname)
  "Call ORIGINAL with NEWNAME, defaulting to the symbol at point."
  (interactive
   (let ((symbol (thing-at-point 'symbol t)))
     (list (read-string
            (format "Rename `%s' to: " (or symbol ""))
            symbol nil symbol))))
  (funcall original newname))

(defun vm/eglot-ensure-file-buffer ()
  "Start Eglot for an ordinary file-visiting buffer.
Magit binds `buffer-file-name' while constructing revision buffers, so
also exclude buffers carrying Magit's separate file-name metadata."
  (when (and buffer-file-name
             (not (bound-and-true-p magit-buffer-file-name)))
    (eglot-ensure)))

(use-package eglot
  :straight nil
  ;; Load outside transient mode setup so Eglot can install its global
  ;; `after-change-major-mode-hook' reliably.
  :demand t
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 200000 :format short))
  (eglot-sync-connect 3)
  :bind
  (:map eglot-mode-map
        ("C-h ." . eldoc-doc-buffer))
  :config
  (setq-default eglot-workspace-configuration
                '(:gopls (:usePlaceholders t
                                           :staticcheck t
                                           :completeUnimported t
                                           :features (:organizeImports t))
                         :typescript (:format (:enable :json-false))
                         :javascript (:format (:enable :json-false))))

  (unless (advice-member-p #'vm/eglot-rename-with-default 'eglot-rename)
    (advice-add 'eglot-rename :around #'vm/eglot-rename-with-default)))

;; Optional JSON-RPC booster when `emacs-lsp-booster' is installed on PATH.
(use-package eglot-booster
  :straight (:type git :host github :repo "jdtsmith/eglot-booster")
  :if (executable-find "emacs-lsp-booster")
  :after eglot
  :config
  (eglot-booster-mode))

(use-package consult-eglot
  :after (consult eglot)
  :bind (:map eglot-mode-map
              ("M-g s" . consult-eglot-symbols)))

(defun vm/apheleia-ruff-command ()
  "Return the nearest `.venv/bin/ruff' for the current buffer, or \"ruff\"."
  (or (when-let* ((root (locate-dominating-file
                         default-directory ".venv/bin/ruff"))
                  (bin (expand-file-name ".venv/bin/ruff" root))
                  ((file-executable-p bin)))
        bin)
      "ruff"))

;; Unified asynchronous format-on-save across languages.
(use-package apheleia
  :diminish
  :hook (after-init . apheleia-global-mode)
  :config
  (setf (alist-get 'terraform-auto apheleia-formatters)
        '((if (executable-find "tofu") "tofu" "terraform") "fmt" "-"))
  (setf (alist-get 'terraform-mode apheleia-mode-alist) 'terraform-auto)
  (setf (alist-get 'terraform-ts-mode apheleia-mode-alist) 'terraform-auto)
  (setf (alist-get 'hcl-ts-mode apheleia-mode-alist) 'hclfmt)
  (setf (alist-get 'ruff apheleia-formatters)
        '((vm/apheleia-ruff-command) "format"
          "--silent"
          (apheleia-formatters-fill-column "--line-length")
          "--stdin-filename" filepath
          "-"))
  (setf (alist-get 'ruff-isort apheleia-formatters)
        '((vm/apheleia-ruff-command) "check"
          "-n"
          "--select" "I"
          "--fix" "--fix-only"
          "--stdin-filename" filepath
          "-"))
  (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff))
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)))

;; Eldoc configuration - use buffer window for reliable documentation display
(use-package eldoc
  :straight nil
  :config
  ;; Enable eldoc in programming modes
  (add-hook 'prog-mode-hook #'eldoc-mode)
  ;; Use buffer window instead of echo area for full documentation
  (setq eldoc-display-functions '(eldoc-display-in-buffer))
  (setq eldoc-echo-area-use-multiline-p nil))

(provide 'init-eglot)
;;; init-eglot.el ends here
