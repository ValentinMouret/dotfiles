;;; init-const.el --- -*- lexical-binding: t -*-
;;
;; Filename: init-const.el
;; Description: Initialize Constants
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; This initializes constants.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(setq user-full-name "Valentin Mouret")
(setq user-mail-address "valentin.mouret@hey.com")

(defconst vm/notes-directory
  (expand-file-name "~/Notes")
  "Root directory for personal notes.")

(defconst vm/state-directory
  (expand-file-name "var/" user-emacs-directory)
  "Directory for mutable Emacs state.")

(defconst vm/backup-directory
  (expand-file-name "backups/" vm/state-directory)
  "Directory for backup files.")

(defconst vm/auto-save-directory
  (expand-file-name "auto-save/" vm/state-directory)
  "Directory for auto-save files.")

(defconst vm/bookmark-file
  (expand-file-name "bookmarks" vm/state-directory)
  "File for bookmark data.")

(defconst vm/custom-file
  (expand-file-name "custom-set-variables.el" vm/state-directory)
  "File for customize state.")

(defconst vm/cider-history-file
  (expand-file-name "cider-history" vm/state-directory)
  "File for CIDER REPL history.")

(defconst vm/org-id-locations-file
  (expand-file-name "org-id-locations.eld" vm/state-directory)
  "File for Org ID locations.")

(defconst vm/org-roam-db-file
  (expand-file-name "org-roam.db" vm/state-directory)
  "File for the Org-roam database.")

(defconst vm/project-list-file
  (expand-file-name "projects.eld" vm/state-directory)
  "File for project.el known projects.")

(defconst vm/recentf-file
  (expand-file-name "recentf" vm/state-directory)
  "File for recent files.")

(defconst vm/savehist-file
  (expand-file-name "history" vm/state-directory)
  "File for minibuffer history.")

(defconst vm/save-place-file
  (expand-file-name "places" vm/state-directory)
  "File for save-place data.")

(defconst vm/eglot-java-cache-directory
  (expand-file-name "eglot-java-eclipse-jdt-cache/" user-emacs-directory)
  "Directory containing per-project Eclipse JDT workspaces.")

(defconst vm/url-directory
  (expand-file-name "url/" vm/state-directory)
  "Directory for URL package state.")

(defconst vm/url-cookie-file
  (expand-file-name "cookies" vm/url-directory)
  "File for URL cookie storage.")

(defconst *sys/linux?*
  (eq system-type 'gnu/linux)
  "Are we running on a GNU/Linux system?")

(defconst *sys/mac?*
  (eq system-type 'darwin)
  "Are we running on a Mac system?")

(provide 'init-const)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-const.el ends here
