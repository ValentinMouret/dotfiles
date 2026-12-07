;;; init-lang-infra.el --- Nix, Shell, Docker, Terraform, YAML, SQL, Markdown -*- lexical-binding: t; -*-

;;; Commentary:
;; Infrastructure, shell, data formats, and miscellaneous languages.

;;; Code:

;;;; Nix

(use-package nix-mode
  :mode "\\.nix\\'"
  :hook (nix-mode . vm/eglot-ensure-file-buffer))

;;;; Shell

(setq-default sh-basic-offset 2)
(setq-default sh-indentation 2)

(use-package flymake-shellcheck
  :commands flymake-shellcheck-load
  :hook ((sh-mode . flymake-shellcheck-load)
         (bash-ts-mode . flymake-shellcheck-load)))

(use-package nushell-mode
  :mode "\\.nu\\'")

;;;; Docker

(use-package dockerfile-mode
  :mode "\\(?:Dockerfile\\|\\.dockerfile\\)\\'")

(use-package flymake-hadolint
  :hook ((dockerfile-mode . flymake-hadolint-setup)
         (dockerfile-mode . flymake-mode)))

;;;; Terraform / HCL

(use-package hcl-ts-mode
  :straight nil
  :commands (hcl-ts-mode terraform-ts-mode)
  :hook (terraform-ts-mode . vm/eglot-ensure-file-buffer))

(use-package hcl-mode
  :mode "\\.hcl\\'")

(use-package terraform-mode
  :mode (("\\.tf\\'" . terraform-mode)
         ("\\.tfvars\\'" . terraform-mode)
         ("\\.tftest\\.hcl\\'" . terraform-mode)
         ("\\.tofu\\'" . terraform-mode))
  :hook (terraform-mode . vm/eglot-ensure-file-buffer))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((terraform-mode terraform-ts-mode) . ("terraform-ls" "serve"))))

;;;; YAML / SQL / Markdown / Misc

(use-package yaml-ts-mode
  :straight nil
  :mode "\\.ya?ml\\'")

(setq sql-product 'postgres)

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.mdx\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init
  (setq markdown-command "multimarkdown")
  :config
  (setq markdown-fontify-code-blocks-natively t)
  (setq markdown-enable-math t))

(use-package haskell-mode
  :mode "\\.l?hs\\'")

(use-package janet-mode
  :mode "\\.janet\\'")

(provide 'init-lang-infra)
;;; init-lang-infra.el ends here
