;;; devsy.el --- Emacs interface for devsy and devpod workspaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee

;; Author: Tim Lee <hwiorn@gmail.com>
;; Maintainer: Tim Lee <hwiorn@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes, containers, tramp
;; URL: https://github.com/hwiorn/emacs-devsy.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:
;; `emacs-devsy.el' provides a pure built-in Emacs interface for `devsy'
;; (and legacy `devpod') devcontainer workspaces:
;;
;; - Multi-view dashboard (`M-x devsy') with a pinned top command bar
;;   (auto-hidden when Transient is open), Workspaces/Providers/Contexts/
;;   Snapshots views, and Dired-style multi-marking for bulk cleanup.
;; - Seamless TRAMP integration: custom `/devsy:' and `/devpod:' methods,
;;   transparent `tramp-rpc' (`/rpc:<ws>.devsy:') bridging with automatic
;;   fallback, `/ssh:<ws>.devsy:' support, and dynamic host completion
;;   for `devsy', `devpod', `ssh', and `rpc'.
;; - Remote switching & A -> B workspace migration via devsy snapshots
;;   (with recreate + source cleanup fallback).
;; - Zero required external dependencies, with built-in optional support
;;   for Evil, Consult, Embark, Marginalia, vterm, and eat.

;;; Code:

(require 'devsy-auth)
(require 'devsy-backend)
(require 'devsy-tramp)
(require 'devsy-devcontainer)
(require 'devsy-ui)
(require 'devsy-integrations)

(defcustom devsy-auto-enable-tramp t
  "When non-nil, register TRAMP methods and completions on package load."
  :type 'boolean
  :group 'devsy)

(when devsy-auto-enable-tramp
  (devsy-tramp-enable))

;;;; Top-Level Interactive Commands

;;;###autoload
(defun devsy ()
  "Open the `*devsy*' workspace dashboard."
  (interactive)
  (let ((buf (devsy-ui--ensure-buffer)))
    (pop-to-buffer buf)
    (devsy-ui-refresh)))

;;;###autoload
(defun devsy-open (&optional transport)
  "Select a workspace and open its root directory via TRAMP.
Optional TRANSPORT overrides `devsy-tramp-transport'."
  (interactive)
  (let ((ws (devsy-integrations-read-workspace "Open workspace: ")))
    (devsy-tramp-open-dired ws transport)))

;;;###autoload
(defun devsy-open-rpc ()
  "Select a workspace and open it via `tramp-rpc' (`/rpc:<ws>.<domain>:')."
  (interactive)
  (devsy-open 'rpc))

;;;###autoload
(defun devsy-open-ssh ()
  "Select a workspace and open it via OpenSSH (`/ssh:<ws>.<domain>:')."
  (interactive)
  (devsy-open 'ssh))

;;;###autoload
(defun devsy-open-project ()
  "Select a workspace and run `project-find-file' over TRAMP."
  (interactive)
  (let ((ws (devsy-integrations-read-workspace "Open project in workspace: ")))
    (devsy-tramp-open-project ws)))

;;;###autoload
(defun devsy-shell ()
  "Select a workspace and open an interactive shell inside it."
  (interactive)
  (let ((ws (devsy-integrations-read-workspace "Shell in workspace: ")))
    (devsy-tramp-shell ws)))

;;;###autoload
(defun devsy-switch-provider ()
  "Switch the active devsy/devpod provider."
  (interactive)
  (let ((prov (devsy-integrations-read-provider "Switch provider: ")))
    (devsy-backend-use-provider prov)))

;;;###autoload
(defun devsy-switch-context ()
  "Switch the active devsy/devpod context."
  (interactive)
  (devsy-ui-switch-context))

;;;###autoload
(defun devsy-migrate-workspace ()
  "Migrate a workspace from Provider A to Provider B with sync and cleanup.
Supports `snapshot', `git-sync' (push then pull), `auto', and `recreate'.
Asks explicit confirmation before removing the old workspace and residuals."
  (interactive)
  (let* ((ws (devsy-integrations-read-workspace "Workspace to migrate: "))
         (target (devsy-integrations-read-provider
                  (format "Target provider for `%s': " (devsy-workspace-id ws))
                  (devsy-workspace-backend ws)))
         (strategy (intern (completing-read "Sync strategy: "
                                            '("auto" "snapshot" "git-sync" "recreate")
                                            nil t nil nil "auto")))
         (allow-dirty (devsy-ui--confirm-git-sync-clean ws strategy))
         (on-behind (devsy-ui--resolve-git-behind ws strategy))
         (res (devsy-backend-migrate-workspace ws target
                                               :strategy strategy
                                               :source-action 'keep
                                               :allow-dirty allow-dirty
                                               :on-behind on-behind))
         (snap-id (plist-get res :snapshot-id)))
    (message "Migrated `%s' -> `%s' via %s"
             (devsy-workspace-id ws) target (plist-get res :strategy))
    (when (yes-or-no-p
           (format "Delete old workspace `%s', its volumes, residual snapshot, and TRAMP cache? "
                   (devsy-workspace-id ws)))
      (devsy-backend-cleanup-workspace ws t snap-id)
      (devsy-tramp-cleanup-workspace ws)
      (message "Cleaned up old workspace `%s' and residual files"
               (devsy-workspace-id ws)))))

;;;###autoload
(defun devsy-copy-workspace ()
  "Copy a workspace to the same or another provider without touching the source."
  (interactive)
  (let* ((ws (devsy-integrations-read-workspace "Workspace to copy: "))
         (src-id (devsy-workspace-id ws))
         (src-prov (devsy-workspace-provider ws))
         (target (devsy-integrations-read-provider
                  (format "Target provider for copy of `%s' (current %s): " src-id src-prov)
                  (devsy-workspace-backend ws)))
         (new-id (read-string "New workspace ID: " (format "%s-copy" src-id)))
         (strategy (intern (completing-read "Copy strategy: "
                                            '("auto" "snapshot" "git-sync" "recreate")
                                            nil t nil nil "auto")))
         (allow-dirty (devsy-ui--confirm-git-sync-clean ws strategy))
         (on-behind (devsy-ui--resolve-git-behind ws strategy))
         (res (devsy-backend-copy-workspace ws new-id
                                            :target-provider target
                                            :strategy strategy
                                            :allow-dirty allow-dirty
                                            :on-behind on-behind)))
    (message "Copied `%s' -> `%s' on `%s' via %s (source kept intact)"
             src-id (plist-get res :target-id)
             (if (string-empty-p target) src-prov target)
             (plist-get res :strategy))))

;;;###autoload
(defun devsy-cleanup-workspaces ()
  "Open `*devsy*' and flag all stopped workspaces for cleanup."
  (interactive)
  (devsy)
  (devsy-ui-flag-stopped-workspaces))

;;;###autoload
(defun devsy-devcontainer ()
  "Open the `devcontainer.json' management Transient menu."
  (interactive)
  (call-interactively #'devsy-devcontainer-transient))

(provide 'devsy)
;;; devsy.el ends here
