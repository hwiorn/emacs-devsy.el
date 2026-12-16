;;; devsy-integrations.el --- Optional Evil, Consult, Embark, and completion support -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, convenience

;;; Commentary:
;; Zero-dependency optional integrations for:
;; - Rich completion metadata (`devsy-workspace', `devsy-provider',
;;   `devsy-context', `devsy-snapshot') with Marginalia-compatible annotations.
;; - Evil mode keybindings in `devsy-mode' (`with-eval-after-load 'evil').
;; - Embark target action keymaps (`with-eval-after-load 'embark').
;; - Consult buffer source & interactive workspace switcher
;;   (`with-eval-after-load 'consult').

;;; Code:

(require 'cl-lib)
(require 'devsy-backend)
(require 'devsy-tramp)
(require 'devsy-ui)

;;;; Completion Metadata & Annotated Readers

(defun devsy-integrations--workspace-completion-table (workspaces)
  "Build a completion table for WORKSPACES with `devsy-workspace' metadata."
  (let ((by-id (make-hash-table :test 'equal)))
    (dolist (ws workspaces)
      (puthash (devsy-workspace-id ws) ws by-id))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata
            (category . devsy-workspace)
            (annotation-function
             . ,(lambda (cand)
                  (when-let* ((ws (gethash cand by-id)))
                    (format "  %-10s %-14s %s"
                            (or (devsy-workspace-status ws) "")
                            (or (devsy-workspace-provider ws) "")
                            (or (devsy-workspace-source ws) ""))))))
        (complete-with-action action (hash-table-keys by-id) string pred)))))

(defun devsy-integrations--provider-completion-table (providers)
  "Build a completion table for PROVIDERS with `devsy-provider' metadata."
  (let ((by-name (make-hash-table :test 'equal)))
    (dolist (p providers)
      (puthash (devsy-provider-name p) p by-name))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata
            (category . devsy-provider)
            (annotation-function
             . ,(lambda (cand)
                  (when-let* ((p (gethash cand by-name)))
                    (format "  %-8s %s"
                            (if (devsy-provider-default-p p) "[active]" "")
                            (or (devsy-provider-source p) ""))))))
        (complete-with-action action (hash-table-keys by-name) string pred)))))

(defun devsy-integrations-read-workspace (&optional prompt backend)
  "Prompt with PROMPT for a workspace on BACKEND with `devsy-workspace' metadata."
  (let* ((bk (or backend (devsy-backend-active)))
         (workspaces (devsy-backend-list-workspaces bk))
         (table (devsy-integrations--workspace-completion-table workspaces))
         (choice (completing-read (or prompt "Workspace: ") table nil t)))
    (or (cl-find choice workspaces :key #'devsy-workspace-id :test #'string=)
        (user-error "Workspace `%s' not found" choice))))

(defun devsy-integrations-read-provider (&optional prompt backend)
  "Prompt with PROMPT for a provider on BACKEND with `devsy-provider' metadata."
  (let* ((bk (or backend (devsy-backend-active)))
         (providers (devsy-backend-list-providers bk))
         (table (devsy-integrations--provider-completion-table providers)))
    (completing-read (or prompt "Provider: ") table nil nil)))

;;;; Evil Integration (Zero-Dep, Optional)

(declare-function evil-set-initial-state "evil")
(declare-function evil-define-key* "evil")

(with-eval-after-load 'evil
  (evil-set-initial-state 'devsy-mode 'normal)
  (evil-define-key* 'normal devsy-mode-map
    (kbd "RET") #'devsy-ui-act-primary
    "o" #'devsy-ui-act-primary
    "r" #'devsy-ui-open-rpc
    "h" #'devsy-ui-open-ssh
    "p" #'devsy-ui-open-project
    "t" #'devsy-ui-open-shell
    "w" #'devsy-ui-copy-tramp-path
    "+" #'devsy-up-transient
    "a" #'devsy-ui-add-provider
    "c" #'devsy-ui-create-item
    "D" #'devsy-devcontainer-transient
    "s" #'devsy-ui-stop-at-point
    "l" #'devsy-ui-logs-at-point
    "e" #'devsy-ui-exec-at-point
    "i" #'devsy-ui-describe-at-point
    "m" #'devsy-ui-mark
    "d" #'devsy-ui-flag-delete
    "u" #'devsy-ui-unmark
    "U" #'devsy-ui-unmark-all
    "x" #'devsy-ui-execute-marked
    "K" #'devsy-cleanup-transient
    "M" #'devsy-migrate-transient
    "Y" #'devsy-copy-transient
    "S" #'devsy-ui-create-snapshot-at-point
    "R" #'devsy-ui-rebuild-at-point
    "F" #'devsy-ui-forward-port-at-point
    "N" #'devsy-ui-rename-at-point
    "O" #'devsy-ui-set-option
    "!" #'devsy-ui-run-custom-command
    "P" #'devsy-ui-switch-provider
    "C" #'devsy-ui-switch-context
    "T" #'devsy-ui-switch-transport
    "B" #'devsy-ui-switch-backend
    "1" #'devsy-ui-view-workspaces
    "2" #'devsy-ui-view-providers
    "3" #'devsy-ui-view-contexts
    "4" #'devsy-ui-view-snapshots
    (kbd "TAB") #'devsy-ui-next-view
    "gr" #'devsy-ui-refresh-async
    "?" #'devsy-dispatch
    "q" #'quit-window))

;;;; Embark Integration (Zero-Dep, Optional)

(defun devsy-integrations--workspace-by-id (id)
  "Look up workspace struct by ID across active backend."
  (or (cl-find id (devsy-backend-list-workspaces nil t)
               :key #'devsy-workspace-id :test #'string=)
      (make-devsy-workspace :id id :backend (devsy-backend-active))))

(defun devsy-embark-open (id)
  "Embark action: open workspace ID via default TRAMP transport."
  (interactive "sWorkspace: ")
  (devsy-tramp-open-dired (devsy-integrations--workspace-by-id id)))

(defun devsy-embark-open-rpc (id)
  "Embark action: open workspace ID via `tramp-rpc'."
  (interactive "sWorkspace: ")
  (devsy-tramp-open-dired (devsy-integrations--workspace-by-id id) 'rpc))

(defun devsy-embark-open-ssh (id)
  "Embark action: open workspace ID via `/ssh:'."
  (interactive "sWorkspace: ")
  (devsy-tramp-open-dired (devsy-integrations--workspace-by-id id) 'ssh))

(defun devsy-embark-open-project (id)
  "Embark action: open workspace ID with `project-find-file'."
  (interactive "sWorkspace: ")
  (devsy-tramp-open-project (devsy-integrations--workspace-by-id id)))

(defun devsy-embark-shell (id)
  "Embark action: open shell in workspace ID."
  (interactive "sWorkspace: ")
  (devsy-tramp-shell (devsy-integrations--workspace-by-id id)))

(defun devsy-embark-copy-path (id)
  "Embark action: copy TRAMP path for workspace ID."
  (interactive "sWorkspace: ")
  (devsy-tramp-copy-path (devsy-integrations--workspace-by-id id)))

(defun devsy-embark-stop (id)
  "Embark action: stop workspace ID."
  (interactive "sWorkspace: ")
  (let* ((ws (devsy-integrations--workspace-by-id id))
         (bk (devsy-workspace-backend ws)))
    (devsy-backend-run-async bk (devsy-backend-build-args bk 'workspace-stop id))
    (message "Stopping workspace `%s'..." id)))

(defun devsy-embark-delete (id)
  "Embark action: delete workspace ID after confirmation."
  (interactive "sWorkspace: ")
  (when (yes-or-no-p (format "Delete workspace `%s'? " id))
    (let* ((ws (devsy-integrations--workspace-by-id id))
           (bk (devsy-workspace-backend ws)))
      (devsy-backend-run-sync bk (devsy-backend-build-args bk 'workspace-delete id '(:force t)))
      (devsy-backend-clear-cache)
      (message "Deleted workspace `%s'" id))))

(defun devsy-embark-migrate (id)
  "Embark action: migrate workspace ID asynchronously to another provider."
  (interactive "sWorkspace: ")
  (let* ((ws (devsy-integrations--workspace-by-id id))
         (target (devsy-integrations-read-provider
                  (format "Migrate `%s' -> target provider: " id)
                  (devsy-workspace-backend ws))))
    (message "Migrating `%s' -> `%s' in background..." id target)
    (devsy-backend-migrate-workspace-async
     ws target :strategy 'auto
     :callback (lambda (ok _res)
                 (message (if ok "Migrated `%s' -> `%s'" "Migration of `%s' -> `%s' failed")
                          id target)))))

(defun devsy-embark-copy-workspace (id)
  "Embark action: copy workspace ID asynchronously (keeping source intact)."
  (interactive "sWorkspace: ")
  (let* ((ws (devsy-integrations--workspace-by-id id))
         (target (devsy-integrations-read-provider
                  (format "Copy `%s' -> target provider: " id)
                  (devsy-workspace-backend ws)))
         (new-id (read-string "New workspace ID: " (format "%s-copy" id))))
    (message "Copying `%s' -> `%s' on `%s' in background..." id new-id target)
    (devsy-backend-copy-workspace-async
     ws new-id :target-provider target :strategy 'auto
     :callback (lambda (ok _res)
                 (message (if ok "Copied `%s' -> `%s' on `%s'" "Copy of `%s' -> `%s' on `%s' failed")
                          id new-id target)))))

(defun devsy-embark-use-provider (provider-name)
  "Embark action: switch active provider to PROVIDER-NAME."
  (interactive "sProvider: ")
  (devsy-backend-use-provider provider-name))

(defvar-keymap devsy-embark-workspace-map
  :doc "Embark action keymap for `devsy-workspace' targets."
  "o" #'devsy-embark-open
  "r" #'devsy-embark-open-rpc
  "h" #'devsy-embark-open-ssh
  "p" #'devsy-embark-open-project
  "t" #'devsy-embark-shell
  "w" #'devsy-embark-copy-path
  "s" #'devsy-embark-stop
  "M" #'devsy-embark-migrate
  "Y" #'devsy-embark-copy-workspace
  "d" #'devsy-embark-delete)

(defvar-keymap devsy-embark-provider-map
  :doc "Embark action keymap for `devsy-provider' targets."
  "RET" #'devsy-embark-use-provider
  "u" #'devsy-embark-use-provider)

(defvar embark-keymap-alist)
(defvar embark-general-map)
(with-eval-after-load 'embark
  (set-keymap-parent devsy-embark-workspace-map embark-general-map)
  (set-keymap-parent devsy-embark-provider-map embark-general-map)
  (add-to-list 'embark-keymap-alist '(devsy-workspace . devsy-embark-workspace-map))
  (add-to-list 'embark-keymap-alist '(devsy-provider . devsy-embark-provider-map)))

;;;; Consult Integration (Zero-Dep, Optional)

;;;###autoload
(defvar devsy-consult-workspace-source
  `(:name "Devsy Workspaces"
    :narrow ?w
    :category devsy-workspace
    :items ,(lambda ()
              (mapcar #'devsy-workspace-id (devsy-backend-list-workspaces-cached nil)))
    :action ,#'devsy-embark-open)
  "Consult buffer source for devsy/devpod workspaces.
Add to `consult-buffer-sources' to jump to workspaces from `consult-buffer'.")

(declare-function consult--read "consult")

;;;###autoload
(defun consult-devsy-workspaces ()
  "Jump to a devsy/devpod workspace using Consult (or `completing-read')."
  (interactive)
  (let* ((workspaces (devsy-backend-list-workspaces))
         (table (devsy-integrations--workspace-completion-table workspaces))
         (choice (if (fboundp 'consult--read)
                     (consult--read table
                                    :prompt "Devsy workspace: "
                                    :category 'devsy-workspace
                                    :require-match t
                                    :sort nil)
                   (completing-read "Devsy workspace: " table nil t))))
    (devsy-embark-open choice)))

(provide 'devsy-integrations)
;;; devsy-integrations.el ends here
