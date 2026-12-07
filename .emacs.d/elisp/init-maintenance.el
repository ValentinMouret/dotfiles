;;; init-maintenance.el --- Cache inspection and pruning -*- lexical-binding: t; -*-

;;; Commentary:
;; Explicit, confirm-before-delete maintenance commands for generated state.

;;; Code:

(require 'cl-lib)
(require 'init-const)
(require 'seq)

(defun vm/path-size (path)
  "Return the recursive size of PATH in bytes."
  (cond
   ((file-regular-p path)
    (file-attribute-size (file-attributes path)))
   ((file-directory-p path)
    (cl-loop for file in (directory-files-recursively path "." t)
             when (file-regular-p file)
             sum (file-attribute-size (file-attributes file))))
   (t 0)))

(defun vm/cache-report ()
  "Display the sizes of the main generated-state directories."
  (interactive)
  (let ((buffer (get-buffer-create "*Emacs Cache Report*"))
        (paths `(("Straight" . ,(expand-file-name "straight/" user-emacs-directory))
                 ("JDT workspaces" . ,vm/eglot-java-cache-directory)
                 ("Backups" . ,vm/backup-directory)
                 ("Auto-saves" . ,vm/auto-save-directory))))
    (with-current-buffer buffer
      (setq buffer-read-only nil)
      (erase-buffer)
      (insert "Generated Emacs state\n\n")
      (dolist (entry paths)
        (insert (format "%-16s %8s  %s\n"
                        (car entry)
                        (file-size-human-readable (vm/path-size (cdr entry)))
                        (cdr entry))))
      (goto-char (point-min))
      (special-mode))
    (display-buffer buffer)))

(defun vm/prune-straight-state ()
  "Prune unused Straight build state and offer to trash unused repositories."
  (interactive)
  (unless (featurep 'straight)
    (user-error "Straight is not loaded"))
  (when (yes-or-no-p
         "Prune Straight state not used by the current configuration? ")
    (straight-prune-build)
    ;; Straight asks separately before moving each unused repository to Trash.
    (straight-remove-unused-repos)
    (message "Pruned unused Straight state")))

(defun vm/eglot-java-active-cache-directories ()
  "Return JDT workspace directories used by running Java processes."
  (delete-dups
   (delq nil
         (mapcar
          (lambda (process)
            (when-let* ((command (process-command process))
                        (data-args (member "-data" command))
                        (directory (cadr data-args)))
              (when (file-directory-p directory)
                (file-truename directory))))
          (process-list)))))

(defun vm/prune-eglot-java-caches ()
  "Select and move inactive Eclipse JDT workspace caches to Trash."
  (interactive)
  (let* ((root vm/eglot-java-cache-directory)
         (active (vm/eglot-java-active-cache-directories))
         (directories
          (when (file-directory-p root)
            (seq-filter
             (lambda (directory)
               (and (file-directory-p directory)
                    (not (seq-some
                          (lambda (active-directory)
                            (file-equal-p directory active-directory))
                          active))))
             (directory-files root t directory-files-no-dot-files-regexp))))
         (choices
          (mapcar
           (lambda (directory)
             (cons (format "%s (%s)"
                           (file-name-nondirectory (directory-file-name directory))
                           (file-size-human-readable (vm/path-size directory)))
                   directory))
           directories)))
    (if (null choices)
        (message "No inactive JDT workspace caches found")
      (let* ((selected-labels
              (completing-read-multiple
               "Delete inactive JDT caches: " choices nil t))
             (selected (mapcar (lambda (label) (alist-get label choices nil nil #'equal))
                               selected-labels)))
        (when (and selected
                   (yes-or-no-p
                    (format "Move %d selected JDT cache%s to Trash? "
                            (length selected)
                            (if (= (length selected) 1) "" "s"))))
          (dolist (directory selected)
            (delete-directory directory t t))
          (message "Moved %d inactive JDT cache%s to Trash"
                   (length selected)
                   (if (= (length selected) 1) "" "s")))))))

(provide 'init-maintenance)
;;; init-maintenance.el ends here
