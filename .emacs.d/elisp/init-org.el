;;; init-org.el --- Org and personal knowledge management -*- lexical-binding: t; -*-

;;; Commentary:
;; Org and personal knowledge management.

;;; Code:

(require 'init-const)

(use-package org
  :straight nil
  :bind
  (("C-c a" . org-agenda)
   :map org-mode-map
   ("C-c C-," . vm/org-insert-src-block)
   ("C-c C-;" . vm/org-insert-quote-block)
   ("C-c n I" . org-id-get-create)
   ("C-S-n" . org-forward-heading-same-level)
   ("C-S-p" . org-backward-heading-same-level)
   ("C-S-f" . org-down-element)
   ("C-S-b" . org-up-element))
  :custom
  (org-directory vm/notes-directory)
  (org-agenda-start-with-log-mode t)
  (org-log-done 'time)
  (org-log-into-drawer nil)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-id-track-globally t)
  (org-id-link-to-org-use-id 'create-if-interactive)
  (org-id-locations-file vm/org-id-locations-file)
  :config
  (require 'org-id)

  (defun vm/notes-file-p (file)
    "Return non-nil when FILE lives under `vm/notes-directory'."
    (and file
         (file-exists-p file)
         (file-in-directory-p (file-truename file)
                              (file-truename vm/notes-directory))))

  (defun vm/org-notes-files ()
    "Return all Org files under `vm/notes-directory'."
    (when (file-directory-p vm/notes-directory)
      (directory-files-recursively vm/notes-directory "\\.org\\'")))

  (defun vm/org-id-rebuild-locations ()
    "Rebuild Org ID locations for every note."
    (interactive)
    (let ((files (vm/org-notes-files)))
      (setq org-id-extra-files files)
      (org-id-update-id-locations files t)
      (message "Rebuilt org-id locations for %d files" (length files))))

  (defun vm/org-insert-src-block (lang)
    "Insert an org-mode source code block."
    (interactive
     (list (completing-read "Language: "
                            '("python" "typescript" "javascript" "emacs-lisp"
                              "bash" "sh" "go" "rust" "sql" "json" "yaml"
                              "markdown" "html" "css" "java" "scala" "clojure"
                              "elm")
                            nil nil nil nil "python")))
    (insert (format "#+begin_src %s\n\n#+end_src" lang))
    (forward-line -1))

  (defun vm/org-insert-quote-block ()
    "Insert an org-mode quote block."
    (interactive)
    (insert "#+begin_quote\n\n#+end_quote")
    (forward-line -1))

  (defun vm/org-refresh-agenda-files ()
    "Keep `org-agenda-files' aligned with the local notes structure."
    (interactive)
    (let* ((notes vm/notes-directory)
           (journal (expand-file-name "Journal" notes))
           (directories nil)
           files)
      (setq org-directory notes)
      (when (file-directory-p notes)
        (push notes directories))
      (when (file-directory-p journal)
        (push journal directories))
      (dolist (dir (nreverse directories))
        (dolist (file (directory-files dir t org-agenda-file-regexp))
          (when (file-readable-p file)
            (push (file-truename file) files))))
      (setq org-agenda-files (delete-dups (nreverse files)))))

  (defun vm/file-tracked-p (file files)
    "Return non-nil when FILE refers to one of FILES."
    (seq-some (lambda (known-file)
                (file-equal-p file known-file))
              files))

  (defun vm/org-maybe-refresh-agenda-files ()
    "Refresh `org-agenda-files' when visiting an untracked note."
    (when-let ((file (buffer-file-name)))
      (when (and (vm/notes-file-p file)
                 (not (vm/file-tracked-p file org-agenda-files)))
        (vm/org-refresh-agenda-files))))

  (vm/org-refresh-agenda-files)
  (add-hook 'org-mode-hook #'vm/org-maybe-refresh-agenda-files)
  (setq org-todo-keywords
        ;; The pipe `|' signifies that entries to the right are completed states.
        '((sequence "BACKLOG(b)" "TODO(t)" "ACTIVE(a)" "|" "DONE(d!)")))

  (require 'org-habit)
  (add-to-list 'org-modules 'org-habit)

  (setq org-habit-graph-column 60))

(use-package org-roam
  :after org
  :init
  (setq org-roam-v2-ack t)
  (setq org-roam-directory (file-truename vm/notes-directory))
  (setq org-roam-dailies-directory "Journal")

  :custom
  (org-roam-db-location vm/org-roam-db-file)
  (org-roam-completion-everywhere t)
  (org-roam-dailies-capture-templates '(("d" "default" entry
                                         "* %?"
                                         :target (file+head "%<%Y-%m-%d>.org"
                                                            "#+title: %<%Y-%m-%d>\n"))))
  (org-roam-capture-templates '(("n" "default note" plain "%?"
                                 :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                                                    "#+title: ${title}\n")
                                 :unnarrowed t)
                                ("m" "meeting" plain "* Attendees: %^{Attendees}\n\n%?"
                                 :if-new (file+head "meetings/%<%Y%m%d%H%M%S>-${slug}.org"
                                                    "#+title: ${title}\n#+filetags: :meeting:\n")
                                 :unnarrowed t)
                                ("p" "person" plain "%?"
                                 :if-new (file+head "people/%<%Y%m%d%H%M%S>-${slug}.org"
                                                    "#+title: ${title}\n#+filetags: :person:\n:PROPERTIES:\n:Job: %^{Job}\n:Links: %^{Links}\n:END:")
                                 :unnarrowed t)))

  :bind
  (("C-c n l" . org-roam-buffer-toggle)
   ("C-c n f" . org-roam-node-find)
   ("C-c n i" . org-roam-node-insert))
  :config
  (org-roam-db-autosync-mode))

(autoload 'org-roam-dailies-goto-today "org-roam-dailies" nil t)
(bind-key* "C-c n d" #'org-roam-dailies-goto-today)

(use-package consult-org-roam
  :after (consult org-roam)
  :diminish
  :custom
  (consult-org-roam-grep-func #'consult-ripgrep)
  (consult-org-roam-buffer-narrow-key ?r)
  (consult-org-roam-buffer-after-buffers t)
  :bind
  (("C-c n s" . consult-org-roam-search)
   ("C-c n b" . consult-org-roam-backlinks)
   ("C-c n F" . consult-org-roam-forward-links))
  :config
  (consult-org-roam-mode 1))

(use-package org-modern
  :after org
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda)))

(use-package org-appear
  :after org
  :hook (org-mode . org-appear-mode)
  :custom
  (org-appear-autoemphasis t)
  (org-appear-autolinks t)
  (org-appear-autosubmarkers t))

(use-package org-super-agenda
  :after org
  :custom
  (org-super-agenda-groups
   '((:name "Today"
      :time-grid t
      :scheduled today
      :deadline today
      :order 1)
     (:name "Active"
      :todo "ACTIVE"
      :order 2)
     (:name "Due soon"
      :deadline future
      :order 3)
     (:name "Overdue"
      :deadline past
      :order 4)
     (:name "Habits"
      :habit t
      :order 5)
     (:name "Todo"
      :todo "TODO"
      :order 6)
     (:name "Backlog"
      :todo "BACKLOG"
      :order 7)
     (:name "Done"
      :todo "DONE"
      :order 8)
     (:name "Other"
      :anything t
      :order 9)))
  :config
  (org-super-agenda-mode))

;; EmacSQL's builtin SQLite backend installs a GC finalizer which calls
;; `emacsql-close'.  Packages such as org-roam also close their
;; connections explicitly, so the finalizer would attempt to close the
;; already-closed handle and raise "finalizer failed: (wrong-type-argument
;; sqlitep nil)".  Guard the call so the finalizer becomes a no-op on
;; closed connections.
(with-eval-after-load 'emacsql-sqlite-builtin
  (cl-defmethod emacsql-close :around ((connection emacsql-sqlite-builtin-connection))
    (when (oref connection handle)
      (cl-call-next-method))))

(provide 'init-org)
;;; init-org.el ends here
