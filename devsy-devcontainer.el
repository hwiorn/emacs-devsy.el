;;; devsy-devcontainer.el --- Manage and edit devcontainer.json for emacs-devsy.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, containers, files

;;; Commentary:
;; Provides Emacs-native management and structured editing for
;; `devcontainer.json' files (`.devcontainer/devcontainer.json' or
;; `.devcontainer.json'), plus `devsy template' and `devsy feature' helpers:
;; - Locate, inspect, open, and scaffold `devcontainer.json'.
;; - Edit common fields (`image', `remoteUser', `forwardPorts',
;;   `postCreateCommand', `remoteEnv', `features', `mounts') with
;;   pretty-printed JSON persistence.
;; - Apply OCI devcontainer templates (`devsy template apply') and check
;;   outdated features (`devsy feature outdated').

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'transient)
(require 'devsy-backend)

;;;; Locating & Reading devcontainer.json

(defun devsy-devcontainer-find-file (&optional dir)
  "Locate `devcontainer.json' starting from DIR (or `default-directory').
Checks `.devcontainer/devcontainer.json' and `.devcontainer.json' upward."
  (let* ((start (expand-file-name (or dir default-directory)))
         (root (locate-dominating-file
                start
                (lambda (d)
                  (or (file-exists-p (expand-file-name ".devcontainer/devcontainer.json" d))
                      (file-exists-p (expand-file-name ".devcontainer.json" d)))))))
    (when root
      (let ((nested (expand-file-name ".devcontainer/devcontainer.json" root))
            (top (expand-file-name ".devcontainer.json" root)))
        (if (file-exists-p nested) nested top)))))

(defun devsy-devcontainer-default-path (&optional dir)
  "Return default creation path `.devcontainer/devcontainer.json' under DIR."
  (expand-file-name ".devcontainer/devcontainer.json"
                    (expand-file-name (or dir default-directory))))

(defun devsy-devcontainer-strip-jsonc (text)
  "Strip `//' and `/* ... */' comments and trailing commas from JSONC TEXT."
  (let ((out (replace-regexp-in-string "/\\*\\(.\\|\n\\)*?\\*/" "" text)))
    (setq out (replace-regexp-in-string "^[ \t]*//.*$" "" out))
    (setq out (replace-regexp-in-string ",\\([ \t\r\n]*[}\\]]\\)" "\\1" out))
    out))

(defun devsy-devcontainer-read (file)
  "Parse `devcontainer.json' FILE into a hash-table preserving `{}' and `[]'."
  (unless (file-exists-p file)
    (user-error "File does not exist: %s" file))
  (with-temp-buffer
    (insert-file-contents file)
    (let* ((clean (devsy-devcontainer-strip-jsonc (buffer-string)))
           (parsed (json-parse-string clean
                                      :object-type 'hash-table
                                      :array-type 'array
                                      :null-object :null
                                      :false-object :false)))
      (unless (hash-table-p parsed)
        (user-error "Invalid devcontainer.json structure in %s" file))
      parsed)))

(defun devsy-devcontainer-write (file data)
  "Write hash-table DATA as pretty-printed JSON to FILE."
  (make-directory (file-name-directory file) t)
  (let ((json-encoding-pretty-print t)
        (json-encoding-default-indentation "  "))
    (with-temp-file file
      (insert (json-encode data))
      (insert "\n")))
  file)

(defun devsy-devcontainer-set-field (file key value)
  "Set top-level KEY (string or symbol) to VALUE in `devcontainer.json' FILE."
  (let ((data (devsy-devcontainer-read file))
        (k (if (symbolp key) (symbol-name key) key)))
    (puthash k value data)
    (devsy-devcontainer-write file data)))

(defun devsy-devcontainer-add-port (file port)
  "Add numeric PORT to `forwardPorts' in `devcontainer.json' FILE."
  (let* ((data (devsy-devcontainer-read file))
         (existing (gethash "forwardPorts" data))
         (ports (if (vectorp existing) (append existing nil) nil))
         (num (if (stringp port) (string-to-number port) port)))
    (unless (> num 0)
      (user-error "Invalid port number: %S" port))
    (unless (member num ports)
      (puthash "forwardPorts" (vconcat ports (list num)) data)
      (devsy-devcontainer-write file data))))

(defun devsy-devcontainer-add-env (file name value)
  "Add or update NAME=VALUE in `remoteEnv' of `devcontainer.json' FILE."
  (let* ((data (devsy-devcontainer-read file))
         (env (let ((cur (gethash "remoteEnv" data)))
                (if (hash-table-p cur) cur (make-hash-table :test 'equal)))))
    (puthash name value env)
    (puthash "remoteEnv" env data)
    (devsy-devcontainer-write file data)))

(defun devsy-devcontainer-add-feature (file feature-ref &optional options)
  "Add devcontainer FEATURE-REF with optional OPTIONS hash-table to FILE."
  (let* ((data (devsy-devcontainer-read file))
         (features (let ((cur (gethash "features" data)))
                     (if (hash-table-p cur) cur (make-hash-table :test 'equal)))))
    (puthash feature-ref (or options (make-hash-table :test 'equal)) features)
    (puthash "features" features data)
    (devsy-devcontainer-write file data)))

;;;; Interactive Commands

(defun devsy-devcontainer--require-file ()
  "Return current project's `devcontainer.json' or prompt to create one."
  (or (devsy-devcontainer-find-file)
      (if (yes-or-no-p "No devcontainer.json found. Create `.devcontainer/devcontainer.json'? ")
          (devsy-devcontainer-init default-directory)
        (user-error "No devcontainer.json found"))))

;;;###autoload
(defun devsy-devcontainer-init (&optional dir name image)
  "Create a starter `.devcontainer/devcontainer.json' in DIR with NAME and IMAGE."
  (interactive
   (list default-directory
         (read-string "Container name: "
                      (file-name-nondirectory (directory-file-name default-directory)))
         (read-string "Base image: " "mcr.microsoft.com/devcontainers/base:ubuntu")))
  (let* ((file (devsy-devcontainer-default-path dir))
         (cfg (make-hash-table :test 'equal)))
    (puthash "name" (or name "dev-workspace") cfg)
    (puthash "image" (or image "mcr.microsoft.com/devcontainers/base:ubuntu") cfg)
    (puthash "features" (make-hash-table :test 'equal) cfg)
    (puthash "forwardPorts" (vector) cfg)
    (puthash "remoteEnv" (make-hash-table :test 'equal) cfg)
    (puthash "postCreateCommand" "" cfg)
    (devsy-devcontainer-write file cfg)
    (message "Created %s" file)
    file))

;;;###autoload
(defun devsy-devcontainer-open ()
  "Open the current project's `devcontainer.json' in Emacs."
  (interactive)
  (find-file (devsy-devcontainer--require-file)))

(defun devsy-devcontainer-edit-image (image)
  "Set the `image' field in `devcontainer.json' to IMAGE."
  (interactive
   (let* ((file (devsy-devcontainer--require-file))
          (cur (or (gethash "image" (devsy-devcontainer-read file)) "")))
     (list (read-string "Base image: " cur))))
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-set-field file "image" image)
    (message "Updated image -> %s in %s" image file)))

(defun devsy-devcontainer-edit-remote-user (user)
  "Set the `remoteUser' field in `devcontainer.json' to USER."
  (interactive
   (let* ((file (devsy-devcontainer--require-file))
          (cur (or (gethash "remoteUser" (devsy-devcontainer-read file)) "vscode")))
     (list (read-string "Remote user: " cur))))
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-set-field file "remoteUser" user)
    (message "Updated remoteUser -> %s in %s" user file)))

(defun devsy-devcontainer-edit-post-create (command)
  "Set `postCreateCommand' in `devcontainer.json' to COMMAND."
  (interactive
   (let* ((file (devsy-devcontainer--require-file))
          (cur (or (gethash "postCreateCommand" (devsy-devcontainer-read file)) "")))
     (list (read-string "postCreateCommand: " (if (stringp cur) cur "")))))
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-set-field file "postCreateCommand" command)
    (message "Updated postCreateCommand in %s" file)))

(defun devsy-devcontainer-prompt-add-port (port)
  "Prompt for PORT and append it to `forwardPorts' in `devcontainer.json'."
  (interactive "nForward port: ")
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-add-port file port)
    (message "Added port %d to %s" port file)))

(defun devsy-devcontainer-prompt-add-env (name value)
  "Prompt for NAME and VALUE and add to `remoteEnv' in `devcontainer.json'."
  (interactive "sEnv var name: \nsEnv var value: ")
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-add-env file name value)
    (message "Set remoteEnv %s=%s in %s" name value file)))

(defun devsy-devcontainer-prompt-add-feature (feature-ref)
  "Prompt for FEATURE-REF (OCI reference) and add to `features'."
  (interactive "sFeature OCI ref (e.g. ghcr.io/devcontainers/features/node:1): ")
  (let ((file (devsy-devcontainer--require-file)))
    (devsy-devcontainer-add-feature file feature-ref)
    (message "Added feature %s to %s" feature-ref file)))

(defun devsy-devcontainer-apply-template (template-ref)
  "Apply an OCI devcontainer TEMPLATE-REF using `devsy template apply'."
  (interactive "sTemplate OCI ref (e.g. ghcr.io/devcontainers/templates/go:latest): ")
  (let ((bk (devsy-backend-active)))
    (unless (eq bk 'devsy)
      (user-error "Templates require the `devsy' backend"))
    (devsy-backend-run-async bk (list "template" "apply" template-ref) "*devsy-template*")
    (pop-to-buffer "*devsy-template*")))

(defun devsy-devcontainer-check-outdated-features ()
  "Check outdated devcontainer features using `devsy feature outdated'."
  (interactive)
  (let ((bk (devsy-backend-active)))
    (unless (eq bk 'devsy)
      (user-error "Feature checks require the `devsy' backend"))
    (devsy-backend-run-async bk (list "feature" "outdated") "*devsy-features*")
    (pop-to-buffer "*devsy-features*")))

;;;###autoload (autoload 'devsy-devcontainer-transient "devsy-devcontainer" nil t)
(transient-define-prefix devsy-devcontainer-transient ()
  "Manage and edit `devcontainer.json' for the current project."
  [["File & Scaffold"
    ("o" "Open devcontainer.json" devsy-devcontainer-open)
    ("n" "Init new devcontainer.json" devsy-devcontainer-init)
    ("T" "Apply OCI template (devsy)" devsy-devcontainer-apply-template)]
   ["Edit Config"
    ("i" "Set base image" devsy-devcontainer-edit-image)
    ("u" "Set remoteUser" devsy-devcontainer-edit-remote-user)
    ("c" "Set postCreateCommand" devsy-devcontainer-edit-post-create)
    ("p" "Add forwardPort" devsy-devcontainer-prompt-add-port)
    ("e" "Set remoteEnv" devsy-devcontainer-prompt-add-env)]
   ["Features"
    ("f" "Add feature (OCI ref)" devsy-devcontainer-prompt-add-feature)
    ("O" "Check outdated features" devsy-devcontainer-check-outdated-features)]])

(provide 'devsy-devcontainer)
;;; devsy-devcontainer.el ends here
