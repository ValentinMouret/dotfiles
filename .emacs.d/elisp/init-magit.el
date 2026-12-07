;;; init-magit.el --- -*- lexical-binding: t -*-
;;
;; Filename: init-magit.el
;; Description: Initialize Magit
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; This initializes magit
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(defun my/magit-diff-reference-revision ()
  "Return the old side revision for the diff at point, if it is a commit."
  (when (derived-mode-p 'magit-diff-mode)
    (pcase-let ((`((,old-rev ,_) ,_) (magit-diff-visit--sides)))
      (and (stringp old-rev)
           (not (string-prefix-p "{" old-rev))
           (magit-rev-verify old-rev)))))

(defun my/magit-diff-visit-worktree-file-with-diff-hl ()
  "Visit the worktree file and pin `diff-hl' to the diff's base revision."
  (interactive)
  (let ((reference-revision (my/magit-diff-reference-revision)))
    (magit-diff-visit-worktree-file)
    (when buffer-file-name
      (unless (bound-and-true-p diff-hl-mode)
        (diff-hl-mode 1))
      (if reference-revision
          (setq-local diff-hl-reference-revision reference-revision)
        (kill-local-variable 'diff-hl-reference-revision))
      (diff-hl-update))))

(defun my/diff-hl-reset-buffer-reference ()
  "Reset the buffer-local `diff-hl' reference revision."
  (interactive)
  (kill-local-variable 'diff-hl-reference-revision)
  (when (bound-and-true-p diff-hl-mode)
    (diff-hl-update)))

(defun my/diff-hl-thick-fringe-bitmap (_type _position)
  "Use a solid bar for every `diff-hl' fringe marker."
  'filled-rectangle)

(use-package magit
  :init
  (setq auth-sources '("~/.authinfo.gpg" "~/.authinfo" "~/.netrc"))
  :bind
  (:map magit-diff-mode-map
        ("C-j" . my/magit-diff-visit-worktree-file-with-diff-hl)
        ("C-<return>" . my/magit-diff-visit-worktree-file-with-diff-hl)
        :map magit-revision-mode-map
        ("C-j" . my/magit-diff-visit-worktree-file-with-diff-hl)
        ("C-<return>" . my/magit-diff-visit-worktree-file-with-diff-hl))
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-fetch-arguments '("--prune"))
  (magit-diff-refine-hunk 'all)
  :config
  (defun magit-log-follow-current-file ()
    "A wrapper around `magit-log-buffer-file' with `--follow' argument."
    (interactive)
    (magit-log-buffer-file t)))

(use-package magit-delta
  :if (executable-find "delta")
  :after magit
  :hook (magit-mode . magit-delta-mode)
  :config
  ;; `magit-delta' requires `xterm-color', so truecolor support is known here.
  (setq magit-delta-delta-args
        `("--no-gitconfig"
          "--max-line-distance" "0.6"
          "--true-color" ,(if (bound-and-true-p xterm-color--support-truecolor)
                              "always"
                            "never")
          "--color-only")))

(use-package diff-hl
  :hook ((after-init . global-diff-hl-mode)
         (dired-mode . diff-hl-dired-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :custom
  (diff-hl-disable-on-remote t)
  (diff-hl-fringe-bmp-function #'my/diff-hl-thick-fringe-bitmap)
  :custom-face
  (diff-hl-insert
   ((t (:inherit success :foreground unspecified :background unspecified))))
  (diff-hl-delete
   ((t (:inherit error :foreground unspecified :background unspecified))))
  (diff-hl-change
   ((t (:inherit warning :foreground unspecified :background unspecified))))
  :config
  (diff-hl-flydiff-mode 1))

(use-package forge
  :after magit)

(use-package git-timemachine
  :bind ("C-c g t" . git-timemachine))

(use-package git-link
  :bind (("C-c g l" . git-link)
         ("C-c g c" . git-link-commit))
  :custom
  ;; Permalinks pinned to commit SHA so links don't rot when branches change.
  (git-link-use-commit t))

(provide 'init-magit)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-magit.el ends here
