;;; init-tools.el --- Editor tools and interactive utilities -*- lexical-binding: t; -*-

;;; Commentary:
;; Editor tools and interactive utilities.

;;; Code:

(require 'init-const)

;; crux: https://github.com/bbatsov/crux
;; Provides useful replacement of functions.
(use-package crux
  :bind
  (("C-a" . crux-move-beginning-of-line)
   ("C-x 4 t" . crux-transpose-windows)
   ("C-x K" . crux-kill-other-buffers)
   ("C-k" . crux-smart-kill-line))
  :config
  (crux-with-region-or-buffer indent-region)
  (crux-with-region-or-buffer untabify)
  (crux-with-region-or-point-to-eol kill-ring-save)
  (defalias 'rename-file-and-buffer #'crux-rename-file-and-buffer))

(use-package flyspell
  :straight nil
  :diminish
  :if (executable-find "aspell")
  :hook ((latex-mode markdown-mode org-mode outline-mode text-mode)
         . flyspell-mode)
  :custom
  (flyspell-issue-message-flag nil)
  (ispell-program-name "aspell")
  (ispell-extra-args
   '("--sug-mode=ultra" "--lang=en_UK" "--camel-case")))

(global-set-key (kbd "C-x e") #'emoji-insert)

(use-package dired
  :straight nil
  :bind
  (("C-x C-j" . dired-jump))
  :custom
  ;; Always delete and copy recursively
  (dired-listing-switches "-lah")
  (insert-directory-program "/bin/ls")
  (dired-recursive-deletes 'always)
  (dired-recursive-copies 'always)
  ;; Reuse a single Dired buffer when navigating directories
  (dired-kill-when-opening-new-dired-buffer t)
  ;; Auto refresh Dired, but be quiet about it
  (global-auto-revert-non-file-buffers t)
  (auto-revert-verbose nil)
  ;; Quickly copy/move file in Dired
  (dired-dwim-target t)
  ;; Move files to trash when deleting
  (delete-by-moving-to-trash t)
  ;; Detect external file changes and auto refresh file
  (auto-revert-use-notify t)
  (auto-revert-interval 3)
  :config
  (global-auto-revert-mode 1))

(use-package dirvish
  :init
  (dirvish-override-dired-mode)
  :custom
  (dirvish-attributes
   '(nerd-icons file-time file-size collapse subtree-state vc-state git-msg))
  (dirvish-subtree-state-style 'nerd)
  (dirvish-mode-line-format
   '(:left (sort symlink) :right (omit yank index)))
  :bind
  (:map dirvish-mode-map
        ("TAB" . dirvish-subtree-toggle)
        ("a"   . dirvish-quick-access)
        ("f"   . dirvish-file-info-menu)
        ("y"   . dirvish-yank-menu)
        ("N"   . dirvish-narrow)
        ("^"   . dirvish-history-last)
        ("h"   . dirvish-history-jump)
        ("s"   . dirvish-quicksort)
        ("v"   . dirvish-vc-menu)
        ("M-f" . dirvish-history-go-forward)
        ("M-b" . dirvish-history-go-backward)
        ("M-l" . dirvish-ls-switches-menu)
        ("M-m" . dirvish-mark-menu)
        ("M-t" . dirvish-layout-toggle)))

(defun kill-missing-file-buffers ()
  "Kill unmodified buffers visiting files that no longer exist on disk."
  (interactive)
  (let ((killed 0))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when-let ((file (buffer-file-name)))
          (when (and (not (file-exists-p file))
                     (not (buffer-modified-p)))
            (kill-buffer buffer)
            (setq killed (1+ killed))))))
    (message "Killed %d buffers visiting deleted files" killed)))

(global-set-key (kbd "C-c r") #'revert-buffer-quick)
(global-set-key (kbd "C-c K") #'kill-missing-file-buffers)

(use-package expreg
  :bind (("C-M-=" . expreg-expand))
  :config
  (defvar-keymap vm/expreg-repeat-map
    :repeat t
    "=" #'expreg-expand
    "-" #'expreg-contract))

(use-package avy
  :bind (("C-c j" . avy-goto-char-timer)
         ("M-g l" . avy-goto-line)
         :map isearch-mode-map
         ("C-c j" . avy-isearch))
  :custom
  ;; Bépo home-row keys
  (avy-keys '(?a ?u ?i ?e ?t ?s ?r ?n ?c ?d))
  (avy-timeout-seconds 0.3)
  (avy-all-windows t)
  :config
  (defun vm/avy-action-embark (pt)
    "Run `embark-act' at PT without moving point."
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (embark-act))
      (select-window
       (cdr (ring-ref avy-ring 0))))
    t)

  ;; Avoid collisions with Bépo home-row `avy-keys' (?t, ?n, ?i)
  (setq avy-dispatch-alist
        '((?. . vm/avy-action-embark)
          (?x . avy-action-kill-move)
          (?X . avy-action-kill-stay)
          (?v . avy-action-teleport)
          (?m . avy-action-mark)
          (?w . avy-action-copy)
          (?y . avy-action-yank)
          (?Y . avy-action-yank-line)
          (?z . avy-action-zap-to-char))))

(use-package nerd-icons
  :commands nerd-icons-install-fonts)

(use-package doom-modeline
  :init
  (doom-modeline-mode 1)
  :custom
  (doom-modeline-major-mode-icon t)
  (doom-modeline-major-mode-color-icon t)
  (doom-modeline-icon t)
  (doom-modeline-unicode-fallback t)
  (doom-modeline-height 15))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package which-key
  :straight nil
  :init (which-key-mode)
  :diminish which-key-mode
  :config (setq which-key-idle-delay 0.3))

;; Configure project.el with consult-ripgrep and Magit dispatch.
(use-package project
  :straight nil
  :custom
  (project-list-file vm/project-list-file)
  (project-switch-commands
   '((project-find-file "Find file" ?f)
     (consult-ripgrep "Ripgrep" ?g)
     (magit-project-status "Magit" ?m)
     (project-find-dir "Find directory" ?d)
     (eat-project "Terminal" ?t)
     (compile-multi "Compile" ?c)
     (project-eshell "Eshell" ?e)))
  :bind (("C-c f" . project-find-file)
         :map project-prefix-map
         ("g" . consult-ripgrep)
         ("m" . magit-project-status)
         ("t" . eat-project)
         ("c" . compile-multi))
  :bind-keymap
  ("C-c p" . project-prefix-map))

(defun vm/compile-multi-package-json-tasks ()
  "Generate `compile-multi' tasks from `package.json' in `default-directory'."
  (when (file-exists-p "package.json")
    (let* ((runner (cond ((or (file-exists-p "bun.lock")
                              (file-exists-p "bun.lockb")) "bun run")
                         ((file-exists-p "pnpm-lock.yaml") "pnpm run")
                         ((file-exists-p "yarn.lock") "yarn")
                         (t "npm run")))
           (pkg (with-temp-buffer
                  (insert-file-contents "package.json")
                  (ignore-errors (json-parse-buffer :object-type 'alist))))
           (scripts (alist-get 'scripts pkg)))
      (mapcar (lambda (entry)
                (let ((name (symbol-name (car entry))))
                  (cons (format "pkg:%s" name)
                        (format "%s %s" runner name))))
              scripts))))

(use-package compile-multi
  :bind (("C-c x" . compile-multi))
  :custom
  (compile-multi-default-directory
   (lambda ()
     (if-let ((proj (project-current)))
         (project-root proj)
       default-directory)))
  :config
  (push `((file-exists-p "package.json")
          ,#'vm/compile-multi-package-json-tasks)
        compile-multi-config)
  (push `((file-exists-p "pyproject.toml")
          ("pytest" . "uv run pytest")
          ("ruff:check" . "uv run ruff check ."))
        compile-multi-config)
  (push `((file-exists-p "gradlew")
          ("gradle:test" . "./gradlew test")
          ("gradle:build" . "./gradlew build"))
        compile-multi-config)
  (push `((file-exists-p "go.mod")
          ("go:test" . "go test ./...")
          ("go:build" . "go build ./..."))
        compile-multi-config)
  (push `((file-exists-p "Cargo.toml")
          ("cargo:test" . "cargo test")
          ("cargo:check" . "cargo check"))
        compile-multi-config))

(use-package consult-compile-multi
  :after (consult compile-multi)
  :config
  (consult-compile-multi-mode 1))

(use-package eat
  :straight (eat :type git
                 :host codeberg
                 :repo "akib/emacs-eat"
                 :files ("*.el" ("term" "term/*.el") "*.texi"
                         "*.ti" ("terminfo/e" "terminfo/e/*")
                         ("terminfo/65" "terminfo/65/*")
                         ("integration" "integration/*")
                         (:exclude ".dir-locals.el" "*-tests.el")))
  :commands (eat eat-project eat-other-window)
  :custom
  (eat-kill-buffer-on-exit t)
  (eat-term-name "xterm-256color")
  :hook (eshell-load . eat-eshell-mode))

(use-package multiple-cursors
  :bind
  ("C-t" . set-rectangular-region-anchor)
  ("C-z" . mc/mark-next-like-this))

(defun vm/dired-sidebar-normalize-windows (&rest _)
  "Normalize the frame after hiding the Dired sidebar."
  (when (one-window-p)
    (delete-other-windows)))

(defun vm/dired-sidebar-jump-to-sidebar ()
  "Jump to the leftmost window (typically the sidebar)."
  (interactive)
  (select-window (frame-first-window)))

(defun vm/dired-sidebar-jump-to-main ()
  "Jump from sidebar to the main editing window."
  (interactive)
  (other-window 1))

(use-package dired-sidebar
  :bind (("C-c t" . dired-sidebar-toggle-sidebar)
         :map dired-sidebar-mode-map
         ("C-c C-k" . vm/dired-sidebar-jump-to-main))
  :commands (dired-sidebar-toggle-sidebar)
  :custom
  (dired-sidebar-theme 'nerd)
  (dired-sidebar-width 35)
  (dired-sidebar-should-follow-file nil)
  :config
  (unless (advice-member-p #'vm/dired-sidebar-normalize-windows
                           'dired-sidebar-hide-sidebar)
    (advice-add 'dired-sidebar-hide-sidebar
                :after #'vm/dired-sidebar-normalize-windows)))

(use-package imenu-list
  :bind ("C-c I" . imenu-list-smart-toggle)
  :custom
  (imenu-list-focus-after-activation t)
  (imenu-list-auto-resize t)
  (imenu-list-position 'left)
  (imenu-list-size 30))

;; AI
(use-package gptel
  :bind (("C-c ." . gptel-menu))
  :config
  (gptel-make-openai "lmstudio"
    :stream t
    :protocol "http"
    :host "localhost:1234"
    :models '(lmstudio))

  (gptel-make-openai "OpenAI"
    :stream t
    :key (auth-source-pick-first-password :host "openai.com"))

  (gptel-make-anthropic "Claude"
    :stream t
    :key (auth-source-pick-first-password :host "anthropic.com")))

;; Run Emacs in server mode.
;; This allows other programs to use it using the `EDITOR' environment variable.
(unless (or noninteractive
            (and (fboundp 'server-running-p) (server-running-p))
            (daemonp)
            (boundp 'server-process))
  (server-start))

;; Visual undo tree using Emacs's built-in undo system.
(use-package vundo
  :bind ("C-x u" . vundo)
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))

(use-package helpful
  ;; Note that the built-in `describe-function' includes both functions
  ;; and macros. `helpful-function' is functions only, so we provide
  ;; `helpful-callable' as a drop-in replacement.
  :commands (helpful-callable helpful-variable helpful-key helpful-command)
  :bind (("C-h f" . helpful-callable)
         ("C-h v" . helpful-variable)
         ("C-h k" . helpful-key)
         ("C-h x" . helpful-command)))

(use-package visual-regexp
  :commands (vr/replace vr/query-replace))

(use-package symbol-overlay
  :diminish
  :bind (("M-i" . symbol-overlay-put)
         ("M-I" . symbol-overlay-remove-all)))

(use-package casual
  :init
  (global-set-key (kbd "C-c c") #'casual-editkit-main-tmenu)
  (with-eval-after-load 'dired
    (define-key dired-mode-map (kbd "C-o") #'casual-dired-tmenu))
  (with-eval-after-load 'ibuffer
    (define-key ibuffer-mode-map (kbd "C-o") #'casual-ibuffer-tmenu))
  (define-key isearch-mode-map (kbd "C-o") #'casual-isearch-tmenu)
  (with-eval-after-load 'bookmark
    (define-key bookmark-bmenu-mode-map (kbd "C-o") #'casual-bookmarks-tmenu))
  (with-eval-after-load 'info
    (define-key Info-mode-map (kbd "C-o") #'casual-info-tmenu)))

(use-package claude-code-ide
  :straight (:type git :host github :repo "manzaltu/claude-code-ide.el")
  :bind ("C-c C-'" . claude-code-ide-menu)
  :config
  (claude-code-ide-emacs-tools-setup))

(use-package pimacs
  :straight (:type git :host github :repo "ananthakumaran/pimacs.el")
  :commands (pimacs-chat
             pimacs-resume
             pimacs-send-region
             pimacs-send-filename
             pimacs-doctor)
  :bind (("C-c P c" . pimacs-chat)
         ("C-c P r" . pimacs-resume)
         ("C-c P s" . pimacs-send-region)
         ("C-c P f" . pimacs-send-filename)))

(provide 'init-tools)
;;; init-tools.el ends here
