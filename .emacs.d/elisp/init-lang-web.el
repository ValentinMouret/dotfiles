;;; init-lang-web.el --- TypeScript, JavaScript, HTML, CSS, Elm -*- lexical-binding: t; -*-

;;; Commentary:
;; Web stack: TypeScript/TSX, JavaScript, HTML/templates, JSON, Elm.

;;; Code:

(use-package web-mode
  :mode
  ("\\.phtml\\'" "\\.tpl\\.php\\'" "\\.[agj]sp\\'" "\\.as[cp]x\\'"
   "\\.erb\\'" "\\.mustache\\'" "\\.djhtml\\'" "\\.[t]?html?\\'"))

(use-package json-ts-mode
  :straight nil
  :mode "\\.json\\'")

(defun vm/typescript-organize-imports ()
  "Ask Eglot to organize imports when an action is available."
  (when-let ((server (and (fboundp 'eglot-current-server)
                          (eglot-current-server))))
    (condition-case error-data
        (when-let ((action (car (eglot-code-actions
                                 nil nil "source.organizeImports" nil))))
          (eglot-execute server action))
      (error
       (display-warning
        'vm/typescript
        (format "Could not organize imports in %s: %s"
                (buffer-name) (error-message-string error-data))
        :warning)))))

(defun vm/typescript-mode-setup ()
  "Configure navigation and import organization in a TypeScript buffer."
  (add-hook 'before-save-hook #'vm/typescript-organize-imports nil t)
  (subword-mode 1))

(use-package typescript-ts-mode
  :straight nil
  :mode (("\\.ts\\'" . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode))
  :custom
  (typescript-indent-level 2)
  (indent-tabs-mode nil)
  :hook ((typescript-ts-mode . vm/typescript-mode-setup)
         (typescript-ts-mode . vm/eglot-ensure-file-buffer)
         (tsx-ts-mode . vm/typescript-mode-setup)
         (tsx-ts-mode . vm/eglot-ensure-file-buffer)))

(add-hook 'js-ts-mode-hook #'subword-mode)

(use-package elm-mode
  :mode "\\.elm\\'"
  :hook ((elm-mode . subword-mode)
         (elm-mode . vm/eglot-ensure-file-buffer)))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(elm-mode . ("elm-language-server"))))

(provide 'init-lang-web)
;;; init-lang-web.el ends here
