;;; init-treesit.el --- Tree-sitter and structural editing -*- lexical-binding: t; -*-

;;; Commentary:
;; Tree-sitter and structural editing.

;;; Code:

(require 'treesit)

(defconst vm/treesit-language-sources
  '((bash . ("https://github.com/tree-sitter/tree-sitter-bash" "v0.23.3"))
    (c . ("https://github.com/tree-sitter/tree-sitter-c" "v0.23.4"))
    (css . ("https://github.com/tree-sitter/tree-sitter-css" "v0.20.0"))
    (go . ("https://github.com/tree-sitter/tree-sitter-go" "v0.20.0"))
    (hcl . ("https://github.com/tree-sitter-grammars/tree-sitter-hcl" "v1.1.0"))
    (html . ("https://github.com/tree-sitter/tree-sitter-html" "v0.20.1"))
    (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript" "v0.20.1" "src"))
    (java . ("https://github.com/tree-sitter/tree-sitter-java" "v0.23.5" "src"))
    (json . ("https://github.com/tree-sitter/tree-sitter-json" "v0.20.2"))
    (markdown . ("https://github.com/ikatyang/tree-sitter-markdown" "v0.7.1"))
    (python . ("https://github.com/tree-sitter/tree-sitter-python" "v0.20.4"))
    (rust . ("https://github.com/tree-sitter/tree-sitter-rust" "v0.21.2"))
    (toml . ("https://github.com/tree-sitter/tree-sitter-toml" "v0.5.1"))
    (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.20.3" "tsx/src"))
    (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.20.3" "typescript/src"))
    (yaml . ("https://github.com/ikatyang/tree-sitter-yaml" "v0.5.0")))
  "Pinned Tree-sitter grammar recipes for this configuration.")

;; Configure tree-sitter to find grammars installed by Nix
(setq treesit-extra-load-path
      (list
       ;; Prefer the pinned local grammars over system-wide copies.
       (expand-file-name "tree-sitter" user-emacs-directory)
       ;; Main Nix store paths where grammars might be found
       "/run/current-system/sw/lib"
       (expand-file-name "~/.nix-profile/lib")
       ;; For Nix Darwin - use dynamic user detection
       (expand-file-name (concat "/etc/profiles/per-user/" (user-login-name) "/lib"))))

;; Create the local directory for fallback.
(make-directory (expand-file-name "tree-sitter" user-emacs-directory) t)

(dolist (grammar vm/treesit-language-sources)
  (add-to-list 'treesit-language-source-alist grammar))

(dolist (mapping '((python-mode . python-ts-mode)
                   (css-mode . css-ts-mode)
                   (typescript-mode . typescript-ts-mode)
                   (js-mode . js-ts-mode)
                   (sh-mode . bash-ts-mode)
                   (rust-mode . rust-ts-mode)
                   (json-mode . json-ts-mode)
                   (java-mode . java-ts-mode)
                   (hcl-mode . hcl-ts-mode)
                   (terraform-mode . terraform-ts-mode)))
  (setf (alist-get (car mapping) major-mode-remap-alist) (cdr mapping)))

(defun vm/treesit-install-grammars ()
  "Install any configured Tree-sitter grammars that are currently missing."
  (interactive)
  (let (installed)
    (dolist (grammar vm/treesit-language-sources)
      (unless (treesit-language-available-p (car grammar))
        (treesit-install-language-grammar (car grammar))
        (push (car grammar) installed)))
    (if installed
        (message "Installed Tree-sitter grammars: %s"
                 (mapconcat #'symbol-name (nreverse installed) ", "))
      (message "All configured Tree-sitter grammars are already installed"))))

(defun vm/bootstrap-editor-assets ()
  "Explicitly install optional fonts and missing Tree-sitter grammars."
  (interactive)
  (unless (member "Symbols Nerd Font Mono" (font-family-list))
    (nerd-icons-install-fonts t))
  (vm/treesit-install-grammars))

(use-package combobulate
  :config
  ;; Unbind some keys that clash with combobulate
  (global-unset-key (kbd "C-M-d"))
  (global-unset-key (kbd "C-M-e"))

  :bind
  (:map combobulate-key-map
   ("C-M-d" . combobulate-navigate-down)
   ("C-S-n" . combobulate-navigate-next)
   ("C-S-p" . combobulate-navigate-previous)
   ("C-S-f" . combobulate-navigate-down)
   ("C-S-b" . combobulate-navigate-up))

  :custom
  ;; You can customize Combobulate's key prefix here.
  ;; Note that you may have to restart Emacs for this to take effect!
  (combobulate-key-prefix "C-c o")
  :hook ((css-mode css-ts-mode
          html-mode html-ts-mode mhtml-mode sgml-mode
          json-mode json-ts-mode
          js-mode js-ts-mode js-jsx-mode
          typescript-mode typescript-ts-mode tsx-ts-mode
          python-mode python-ts-mode
          yaml-mode yaml-ts-mode
          toml-ts-mode conf-toml-mode
          go-mode go-ts-mode)
         . combobulate-mode))

(provide 'init-treesit)
;;; init-treesit.el ends here
