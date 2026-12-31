;;; claude-code-ide-mcp-editor-tools.el --- MCP tools about the editor's state  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: ai, claude, mcp

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The tools of the VS Code extension that this package lacked, under the
;; names the extension gives them: getOpenEditors, getLatestSelection,
;; getWorkspaceFolders, checkDocumentDirty and saveDocument.  They are
;; registered while `claude-code-ide-enable-editor-tools' is non-nil.

;;; Code:

(require 'cl-lib)
(require 'json)

(declare-function claude-code-ide-mcp-session-project-dir "claude-code-ide-mcp" (session))

(defvar claude-code-ide-mcp--latest-selections)

(defcustom claude-code-ide-enable-editor-tools nil
  "Whether to register the tools on open buffers and on the latest selection.
The CLI offers few tools of an IDE to the model, and calls some itself,
by the names the VS Code extension gives them.  When non-nil, the ones on
the editor's state are there for it: getOpenEditors, getLatestSelection,
getWorkspaceFolders, checkDocumentDirty and saveDocument."
  :type 'boolean
  :group 'claude-code-ide)

(defconst claude-code-ide-mcp-editor-tools--maximum-editors 10
  "Number of buffers getOpenEditors returns at most.")

(defun claude-code-ide-mcp-editor-tools--text (text)
  "Return a tool result that consists of TEXT."
  (list `((type . "text") (text . ,text))))

(defun claude-code-ide-mcp-editor-tools--path (arguments)
  "Return the file of ARGUMENTS, those of a tool, or signal that it lacks."
  (or (alist-get 'filePath arguments)
      (signal 'mcp-error '("Missing required parameter: filePath"))))

(defun claude-code-ide-mcp-handle-get-open-editors (_arguments &optional _session)
  "Return the buffers the user sees in a buffer list, most recent first."
  (let ((editors
         (cl-loop with count = 0
                  for buffer in (buffer-list)
                  for file = (buffer-file-name buffer)
                  while (< count claude-code-ide-mcp-editor-tools--maximum-editors)
                  unless (string-prefix-p " " (buffer-name buffer))
                  do (cl-incf count)
                  and collect `((name . ,(buffer-name buffer))
                                ,@(when file `((filePath . ,file)))
                                (isDirty . ,(if (buffer-modified-p buffer) t :json-false))))))
    (claude-code-ide-mcp-editor-tools--text
     (json-encode `((editors . ,(vconcat editors)))))))

(defun claude-code-ide-mcp-handle-get-latest-selection (_arguments &optional session)
  "Return the last region SESSION was told about, or an empty object."
  (let ((selection (and session (gethash session claude-code-ide-mcp--latest-selections))))
    (claude-code-ide-mcp-editor-tools--text (if selection (json-encode selection) "{}"))))

(defun claude-code-ide-mcp-handle-get-workspace-folders (_arguments &optional session)
  "Return the project directory of SESSION, the way VS Code does."
  (let* ((directory (and session (claude-code-ide-mcp-session-project-dir session)))
         (path (and directory (expand-file-name directory)))
         (folders (and path
                       ;; A path that starts with a drive needs the slash
                       ;; that ends the empty host of the URI
                       `(((uri . ,(concat (if (string-prefix-p "/" path) "file://" "file:///")
                                          path))
                          (name . ,(file-name-nondirectory (directory-file-name path))))))))
    (claude-code-ide-mcp-editor-tools--text
     (json-encode `((folders . ,(vconcat folders)))))))

(defun claude-code-ide-mcp-handle-check-document-dirty (arguments &optional _session)
  "Return whether the file of ARGUMENTS has a buffer, and unsaved changes."
  (let ((buffer (find-buffer-visiting (claude-code-ide-mcp-editor-tools--path arguments))))
    (claude-code-ide-mcp-editor-tools--text
     (json-encode `((isDirty . ,(if (and buffer (buffer-modified-p buffer)) t :json-false))
                    (exists . ,(if buffer t :json-false)))))))

(defun claude-code-ide-mcp-handle-save-document (arguments &optional _session)
  "Save the buffer that visits the file of ARGUMENTS."
  (let* ((path (claude-code-ide-mcp-editor-tools--path arguments))
         (buffer (or (find-buffer-visiting path)
                     (signal 'mcp-error (list (format "No buffer visiting %s" path))))))
    (with-current-buffer buffer
      (save-buffer))
    (claude-code-ide-mcp-editor-tools--text "SAVED")))

(defconst claude-code-ide-mcp-editor-tools--tools
  (let ((no-arguments '((type . "object") (properties . :json-empty) (required . [])))
        (file-argument (lambda (description)
                         `((type . "object")
                           (properties . ((filePath . ((type . "string")
                                                       (description . ,description)))))
                           (required . ["filePath"])))))
    `(("getOpenEditors" claude-code-ide-mcp-handle-get-open-editors
       "List open buffers (max 10, MRU first).  Each entry: {name, filePath?, isDirty}."
       ,no-arguments)
      ("getLatestSelection" claude-code-ide-mcp-handle-get-latest-selection
       "Return the most recent non-empty selection observed in this session."
       ,no-arguments)
      ("getWorkspaceFolders" claude-code-ide-mcp-handle-get-workspace-folders
       "List the project root(s) attached to this session."
       ,no-arguments)
      ("checkDocumentDirty" claude-code-ide-mcp-handle-check-document-dirty
       "Check whether the buffer visiting a file has unsaved changes."
       ,(funcall file-argument "Path to the file to check"))
      ("saveDocument" claude-code-ide-mcp-handle-save-document
       "Save the buffer visiting a file to disk."
       ,(funcall file-argument "Path to the file to save"))))
  "The tools, as (NAME HANDLER DESCRIPTION SCHEMA).")

(defun claude-code-ide-mcp-editor-tools-alist (kind)
  "Return an alist from the name of each tool to its KIND.
KIND is `handler', `description' or `schema'.  The alist is empty unless
`claude-code-ide-enable-editor-tools' is non-nil."
  (when claude-code-ide-enable-editor-tools
    (let ((index (cl-position kind '(handler description schema))))
      (mapcar (lambda (tool) (cons (car tool) (nth index (cdr tool))))
              claude-code-ide-mcp-editor-tools--tools))))

(provide 'claude-code-ide-mcp-editor-tools)

;;; claude-code-ide-mcp-editor-tools.el ends here
