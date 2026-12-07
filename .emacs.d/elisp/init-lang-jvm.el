;;; init-lang-jvm.el --- Clojure, Java, Scala, and Lisp stacks -*- lexical-binding: t; -*-

;;; Commentary:
;; JVM languages (Clojure, Java, Scala) and Common Lisp / Paredit.

;;; Code:

(require 'init-const)

;;;; Lisp & Paredit

(use-package paredit
  :diminish
  :config
  (show-paren-mode t)
  :hook
  ((emacs-lisp-mode
    lisp-mode
    clojure-mode
    clojure-ts-mode
    slime-repl-mode
    cider-repl-mode) . enable-paredit-mode))

(use-package slime
  :commands slime
  :custom
  (inferior-lisp-program "sbcl"))

;;;; Clojure

(defun vm/clojure-lsp-contact (_interactive)
  "Return the project-local Clojure LSP command for Eglot."
  (list (or (executable-find "clojure-lsp")
            (user-error "Install clojure-lsp or provide it through envrc"))))

(with-eval-after-load 'eglot
  ;; Resolve clojure-lsp inside the current buffer so envrc can select a
  ;; project-specific executable.
  (setf (alist-get '(clojure-mode clojurescript-mode clojurec-mode clojure-ts-mode)
                   eglot-server-programs nil nil #'equal)
        #'vm/clojure-lsp-contact))

(defun vm/clojure-disable-corfu-auto-doc ()
  "Prevent ambiguous CIDER Java docs from opening the minibuffer."
  (setq-local corfu-popupinfo-delay nil))

(defun vm/clojure-eglot-navigation-only ()
  "Keep Eglot navigation in Clojure buffers, but let CIDER own completion."
  (when (derived-mode-p 'clojure-mode 'clojure-ts-mode)
    (remove-hook 'completion-at-point-functions
                 #'eglot-completion-at-point t)))

(add-hook 'eglot-managed-mode-hook #'vm/clojure-eglot-navigation-only)

(use-package clojure-mode
  :mode (("\\.clj\\'" . clojure-mode)
         ("\\.cljs\\'" . clojurescript-mode)
         ("\\.cljc\\'" . clojurec-mode)
         ("\\.edn\\'" . clojure-mode))
  :hook ((clojure-mode . vm/eglot-ensure-file-buffer)
         (clojure-mode . vm/clojure-disable-corfu-auto-doc)
         (clojure-ts-mode . vm/eglot-ensure-file-buffer)
         (clojure-ts-mode . vm/clojure-disable-corfu-auto-doc))
  :config
  (setq clojure-align-forms-automatically t))

(use-package cider
  :commands (cider cider-connect cider-jack-in)
  :bind (("<f12>" . cider-jack-in-babashka))
  :init
  ;; Prefer clojure-lsp's cross-language xref results when Eglot is active,
  ;; while retaining CIDER as the fallback when no language server is running.
  (setq cider-xref-fn-depth 90)
  :config
  (setq cider-repl-pop-to-buffer-on-connect t
        cider-show-error-buffer t
        cider-auto-select-error-buffer t
        cider-repl-history-file vm/cider-history-file
        cider-repl-wrap-history t)

  (defun cider-jack-in-babashka (&optional project-dir)
    "Start a Babashka nREPL and connect CIDER to it."
    (interactive)
    (let ((project-dir (or project-dir
                           (when (project-current)
                             (project-root (project-current)))
                           default-directory)))
      (nrepl-start-server-process
       project-dir
       "bb --nrepl-server 0"
       (lambda (server-buffer)
         (cider-nrepl-connect
          (list :repl-buffer server-buffer
                :repl-type 'clj
                :host (plist-get nrepl-endpoint :host)
                :port (plist-get nrepl-endpoint :port)
                :project-dir project-dir
                :session-name "babashka"
                :repl-init-function (lambda ()
                                      (setq-local cljr-suppress-no-project-warning t
                                                  cljr-suppress-middleware-warnings t)
                                      (rename-buffer "*babashka-repl*"))))))))
  :hook
  ((cider-mode . clj-refactor-mode)))

(use-package clj-refactor
  :commands clj-refactor-mode
  :defer t
  :diminish clj-refactor-mode)

;;;; Java

(add-hook 'java-mode-hook #'subword-mode)
(add-hook 'java-ts-mode-hook #'subword-mode)

(use-package eglot-java
  :hook (java-ts-mode . eglot-java-mode)
  :bind (:map eglot-java-mode-map
              ("C-c l n" . eglot-java-file-new)
              ("C-c l r" . eglot-java-run-main)
              ("C-c l t" . eglot-java-run-test)
              ("C-c l b" . eglot-java-project-build-task))
  :config
  (setf (alist-get 'java-ts-mode eglot-server-programs)
        'eglot-java--eclipse-contact))

;;;; Scala

(defun vm/scala-metals-contact (_interactive)
  "Return the Metals command for Eglot."
  (list (or (executable-find "metals-emacs")
            (executable-find "metals")
            (user-error "Install Metals and put `metals-emacs` or `metals` on PATH"))
        :initializationOptions
        '(:isHttpEnabled t)))

(defun vm/scala-line-opens-indentation-block-p ()
  "Return non-nil when the current Scala line opens an indented block."
  (save-excursion
    (end-of-line)
    (skip-chars-backward " \t")
    (or (looking-back "\\(?:=\\|=>\\)\\s-*" (line-beginning-position))
        (looking-back
         "\\_<\\(?:then\\|else\\|do\\|try\\|catch\\|finally\\|match\\)\\_>\\s-*"
         (line-beginning-position)))))

(defun vm/scala-newline-dwim ()
  "Insert a newline without letting `scala-mode' reindent the previous line."
  (interactive)
  (let ((indent (save-excursion
                  (back-to-indentation)
                  (+ (current-column)
                     (if (vm/scala-line-opens-indentation-block-p)
                         tab-width
                       0)))))
    (newline)
    (indent-to indent)))

(defun vm/scala-mode-setup ()
  "Configure Scala buffers."
  ;; Metals 1.6.6 can mistake Emacs's short-lived .# lock symlinks for
  ;; Scala sources and throw from its macOS file-watcher callback.
  (setq-local create-lockfiles nil)
  (subword-mode 1)
  (electric-indent-local-mode -1))

(use-package sbt-mode
  :commands (sbt-start sbt-command sbt-do-compile sbt-do-run sbt-do-test)
  :bind ((:map sbt:mode-map
               ("C-c l c" . sbt-command)
               ("C-c l b" . sbt-do-compile)
               ("C-c l r" . sbt-do-run)
               ("C-c l t" . sbt-do-test)))
  :config
  ;; `sbt-mode' reads commands via minibuffer completion; keep SPACE inserting SPACE.
  (substitute-key-definition 'minibuffer-complete-word
                             'self-insert-command
                             minibuffer-local-completion-map))

(use-package scala-mode
  :interpreter ("scala" . scala-mode)
  :bind (:map scala-mode-map
              ("RET" . vm/scala-newline-dwim)
              ("C-c l s" . sbt-start)
              ("C-c l c" . sbt-command)
              ("C-c l b" . sbt-do-compile)
              ("C-c l r" . sbt-do-run)
              ("C-c l t" . sbt-do-test))
  :hook ((scala-mode . vm/scala-mode-setup)
         (scala-mode . vm/eglot-ensure-file-buffer)))

(with-eval-after-load 'eglot
  (setf (alist-get 'scala-mode eglot-server-programs)
        #'vm/scala-metals-contact))

(provide 'init-lang-jvm)
;;; init-lang-jvm.el ends here
