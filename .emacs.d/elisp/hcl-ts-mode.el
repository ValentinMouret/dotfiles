;;; hcl-ts-mode.el --- Tree-sitter support for HCL and Terraform -*- lexical-binding: t; -*-

;;; Commentary:
;; Minimal, idiomatic Tree-sitter major modes for HCL and Terraform using the
;; `hcl' grammar (tree-sitter-grammars/tree-sitter-hcl).

;;; Code:

(require 'treesit)

(defcustom hcl-ts-mode-indent-offset 2
  "Number of spaces for each indentation step in `hcl-ts-mode'."
  :type 'integer
  :safe #'integerp
  :group 'hcl)

(defvar hcl-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?# "< b" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?- "_" table)
    table)
  "Syntax table for `hcl-ts-mode'.")

(defvar hcl-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'hcl
   :feature 'comment
   '((comment) @font-lock-comment-face)

   :language 'hcl
   :feature 'string
   '((string_lit) @font-lock-string-face
     (quoted_template_start) @font-lock-string-face
     (quoted_template_end) @font-lock-string-face
     (template_literal) @font-lock-string-face
     (heredoc_start) @font-lock-string-face
     (heredoc_identifier) @font-lock-delimiter-face)

   :language 'hcl
   :feature 'keyword
   '(["for" "in" "if" "else" "endif" "endfor"] @font-lock-keyword-face
     (block (identifier) @font-lock-keyword-face))

   :language 'hcl
   :feature 'constant
   '((bool_lit) @font-lock-constant-face
     (null_lit) @font-lock-constant-face)

   :language 'hcl
   :feature 'number
   '((numeric_lit) @font-lock-number-face)

   :language 'hcl
   :feature 'function
   '((function_call (identifier) @font-lock-function-call-face))

   :language 'hcl
   :feature 'property
   '((attribute (identifier) @font-lock-property-name-face)
     (get_attr (identifier) @font-lock-property-use-face))

   :language 'hcl
   :feature 'variable
   '((variable_expr (identifier) @font-lock-variable-use-face))

   :language 'hcl
   :feature 'operator
   '(["=" ":" "=>" "?" "+" "-" "*" "/" "%" "==" "!=" "<" "<=" ">" ">=" "&&" "||" "!"]
     @font-lock-operator-face)

   :language 'hcl
   :feature 'bracket
   '(["{" "}" "[" "]" "(" ")"] @font-lock-bracket-face)

   :language 'hcl
   :feature 'delimiter
   '(["," "." (ellipsis)
      (template_interpolation_start) (template_interpolation_end)
      (template_directive_start) (template_directive_end)
      (strip_marker)]
     @font-lock-delimiter-face))
  "Tree-sitter font-lock settings for `hcl-ts-mode'.")

(defvar hcl-ts-mode--indent-rules
  `((hcl
     ((node-is "block_end") parent-bol 0)
     ((node-is "object_end") parent-bol 0)
     ((node-is "tuple_end") parent-bol 0)
     ((node-is ")") parent-bol 0)
     ((parent-is "heredoc_template") no-indent 0)
     ((parent-is "block") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "body") parent-bol 0)
     ((parent-is "object") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "tuple") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "for_tuple_expr") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "for_object_expr") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "function_call") parent-bol hcl-ts-mode-indent-offset)
     ((parent-is "function_arguments") parent-bol 0)
     (no-node parent-bol 0)))
  "Tree-sitter indentation rules for `hcl-ts-mode'.")

(defun hcl-ts-mode--block-name (node)
  "Return a concise label for a Tree-sitter `block' NODE."
  (let ((parts nil))
    (dolist (child (treesit-node-children node t))
      (when (member (treesit-node-type child) '("identifier" "string_lit"))
        (push (string-trim (treesit-node-text child t) "\"" "\"") parts)))
    (mapconcat #'identity (nreverse parts) " ")))

(defun hcl-ts-mode--setup ()
  "Configure Tree-sitter features for HCL and Terraform buffers."
  (when (treesit-ready-p 'hcl)
    (treesit-parser-create 'hcl)
    (setq-local comment-start "# ")
    (setq-local comment-end "")
    (setq-local comment-start-skip "\\(?:#+\\|//+\\|/\\*+\\)\\s-*")
    (setq-local indent-tabs-mode nil)
    (setq-local treesit-font-lock-settings hcl-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment string)
                  (keyword constant number)
                  (function property variable)
                  (operator bracket delimiter)))
    (setq-local treesit-simple-indent-rules hcl-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp (rx bos "block" eos))
    (setq-local treesit-defun-name-function #'hcl-ts-mode--block-name)
    (setq-local treesit-simple-imenu-settings
                '(("Block" "\\`block\\'" nil hcl-ts-mode--block-name)))
    (treesit-major-mode-setup)))

;;;###autoload
(define-derived-mode hcl-ts-mode prog-mode "HCL"
  "Major mode for editing HCL files, powered by Tree-sitter."
  :syntax-table hcl-ts-mode--syntax-table
  (hcl-ts-mode--setup))

;;;###autoload
(define-derived-mode terraform-ts-mode hcl-ts-mode "Terraform"
  "Major mode for editing Terraform/OpenTofu files, powered by Tree-sitter.")

(provide 'hcl-ts-mode)
;;; hcl-ts-mode.el ends here
