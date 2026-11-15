;;; oh-my-github.el --- Oh My GitHub is a delightful, open source tool for managing your GitHub repositories/gists. -*- lexical-binding: t -*-

;; Copyright (C) 2022 Jiacai Liu

;; Author: Jiacai Liu <jiacai2050@gmail.com>
;; Version: 1.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: GitHub
;; URL: https://github.com/jiacai2050/oh-my-github

;;; License
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.

;;; This file is NOT part of GNU Emacs

;;; Commentary:
;;
;; See documentation in README.org or visit homepage

;;; Code:

(require 'omg-dyn)
(require 'tabulated-list)
(require 'seq)
(require 'omg-core)
(require 'omg-commit)
(require 'omg-discussion)
(require 'omg-gist)
(require 'omg-pull)
(require 'omg-release)
(require 'omg-repo)
(require 'omg-trending)
(require 'omg-whoami)

;;  Public main API

(defvar omg--already-setup nil)

(defun omg--discover-token ()
  "Try to discover GitHub token from various sources."
  (or omg-token
      (getenv "GITHUB_TOKEN")
      (getenv "GH_TOKEN")
      (when (executable-find "gh")
        (let ((gh-token (string-trim (shell-command-to-string "gh auth token 2>/dev/null"))))
          (unless (string-empty-p gh-token)
            gh-token)))
      (when omg-username
        (when-let* ((found (nth 0 (auth-source-search
                                   :host "api.github.com"
                                   :user (format "%s^omg" omg-username))))
                    (pwd (auth-info-password found)))
          pwd))))

(defun omg--discover-username ()
  "Try to discover GitHub username."
  (or omg-username
      (when-let ((user (omg--execute "config" "github.user")))
        (unless (string-empty-p user) user))
      (when (executable-find "gh")
        (let ((user (string-trim (shell-command-to-string "gh api user -q .login 2>/dev/null"))))
          (unless (string-empty-p user) user)))))

;;;###autoload
(defun omg-setup (&optional token)
  "Setup oh-my-github."
  (unless omg--already-setup
    (unless omg-username
      (setq omg-username (omg--discover-username)))

    (let ((resolved-token (or token (omg--discover-token))))
      (if (or (null resolved-token) (string-empty-p resolved-token))
          (error "GitHub token not found. Please set `omg-token', $GITHUB_TOKEN, or login with `gh auth login'")
        (omg-dyn-setup (expand-file-name omg-db-file)
                       resolved-token
                       omg-http-timeout)
        (setq omg--already-setup t)))))

(defun omg-ensure-setup ()
  "Ensure omg is initialized."
  (unless omg--already-setup
    (omg-setup)))

;;;###autoload
(defun omg-teardown ()
  "Teardown omg."
  (when (omg-dyn-teardown)
    (setq omg--already-setup nil)))

(defun omg--refresh-active-buffers ()
  "Refresh any active omg buffer in the current Emacs session."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'omg-repo-mode 'omg-gist-mode)
        (tabulated-list-revert)))))

;;;###autoload
(defun omg-sync ()
  "Sync GitHub repositories/gists into local database."
  (interactive)
  (omg-ensure-setup)
  (let* ((buf (get-buffer-create omg--log-buf-name))
         (sync-proc (make-pipe-process :name "omg-sync"
                                       :coding 'utf-8-emacs-unix
                                       :filter (lambda (proc output)
                                                 (omg--log "[omg-sync] %s\n" output)
                                                 (when (string-match-p omg--pipe-eof output)
                                                   (delete-process proc)
                                                   (message "✓ [OMG] Synchronization completed successfully!")
                                                   (omg--refresh-active-buffers)))
                                       :buffer buf)))
    (omg-dyn-sync sync-proc)
    (message (format "Start syncing repositories/gists in background. Check %s buffer for progress."
                     omg--log-buf-name))))

;;;###autoload
(defun omg ()
  "Unified entry dispatch for Oh My GitHub."
  (interactive)
  (omg-ensure-setup)
  (let* ((prompt (concat (propertize "Oh My GitHub" 'face 'bold)
                         " — [s]tarred repos  [r]epos  [g]ist-starred  [c]reated-gists  [t]rendings  [w]hoami  [S]ync  [q]uit: "))
         (choice (read-char-choice prompt '(?s ?r ?g ?c ?t ?w ?S ?q ?\C-g))))
    (pcase choice
      (?s (omg-repo-list-starred))
      (?r (omg-repo-list-created))
      (?g (omg-gist-list-starred))
      (?c (omg-gist-list-created))
      (?t (omg-trending-list))
      (?w (omg-whoami))
      (?S (omg-sync))
      ((or ?q ?\C-g) (message "Quit OMG.")))))

(provide 'omg)

;; Local Variables:
;; coding: utf-8
;; End:

;;; omg.el ends here
