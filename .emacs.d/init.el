;;; init.el --- -*- lexical-binding: t -*-
;;
;; Filename: init.el
;; Description: File launched by Emacs on every startup.
;; Author: Valentin Mouret
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; It sets up package management (`straight.el' + built-in `use-package'),
;; core editor ergonomics, completion, Org, Eglot/Tree-sitter, and
;; stack-grouped language modules.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(require 'init-const)
(require 'init-package)
(require 'init-global-config)

(use-package envrc
  :hook (after-init . envrc-global-mode))

(require 'init-completion)
(require 'init-org)
(require 'init-editor)
(require 'init-tools)
(require 'init-treesit)
(require 'init-eglot)
(require 'init-magit)

;; Language stacks
(require 'init-lang-jvm)
(require 'init-lang-web)
(require 'init-lang-systems)
(require 'init-lang-python)
(require 'init-lang-infra)

(require 'init-maintenance)

(add-to-list 'custom-theme-load-path (expand-file-name "themes" user-emacs-directory))
(load-theme 'openai-inspired t)

(put 'narrow-to-region 'disabled nil)

(provide 'init)
;;; init.el ends here
