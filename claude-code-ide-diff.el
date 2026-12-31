;;; claude-code-ide-diff.el --- Review file changes in one diff buffer  -*- lexical-binding: t; -*-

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

;; The CLI asks the IDE to show each file change it wants permission for.
;; With `claude-code-ide-diff-viewer' set to `diff-mode', the change is
;; one `diff-mode' buffer in a bar at the top of the frame, instead of an
;; ediff session that takes the whole frame.
;;
;; The bar is there only while its session is in front: while the selected
;; window of a visible frame shows the session's terminal, or the diff.
;; It spans the frame, so that the terminal keeps its width.  Frame focus
;; does not count, or switching between applications would resize the
;; terminal back and forth.

;;; Code:

(require 'cl-lib)
(require 'diff)
(require 'diff-mode)

(declare-function claude-code-ide-mcp-complete-deferred "claude-code-ide-mcp" (session tool-name result &optional unique-key))
(declare-function claude-code-ide-mcp-session-active-diffs "claude-code-ide-mcp" (session))
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide-mcp--cleanup-diff "claude-code-ide-mcp-handlers" (tab-name session))

(defcustom claude-code-ide-diff-viewer 'ediff
  "How to show the file changes that wait for a permission.
With `ediff' (default), each one starts an ediff session, which asks
whether to accept the changes when it ends.  With `diff-mode', it is a
unified diff at the top of the frame, shown only while the terminal of
its instance is selected; see `claude-code-ide-diff-review-mode' for the
keys that answer.  An answer given in the terminal closes either.

`claude-code-ide-use-ide-diff' turns both off."
  :type '(choice (const :tag "Ediff session" ediff)
                 (const :tag "One diff buffer" diff-mode))
  :group 'claude-code-ide)

(defcustom claude-code-ide-diff-max-height 0.4
  "Largest share of the frame's height that the diff of a change takes.
Applies when `claude-code-ide-diff-viewer' is `diff-mode'."
  :type 'float
  :group 'claude-code-ide)

(defvar-local claude-code-ide-diff--session nil
  "Session that asked for the change in this buffer.")

(defvar-local claude-code-ide-diff--tab-name nil
  "Name the CLI gave to the change in this buffer.")

(defvar-local claude-code-ide-diff--new-content nil
  "Contents that the file of this buffer would get.")

(defvar claude-code-ide-diff--buffers nil
  "Buffers of the changes that wait for an answer.")

;;; Windows

(defun claude-code-ide-diff--front-frame (buffer)
  "Return the visible frame where the session of diff BUFFER is in front.
That frame's selected window shows the session's terminal or BUFFER.  The
terminal is the session's own buffer, since its name may follow a title."
  (when-let* ((session (buffer-local-value 'claude-code-ide-diff--session buffer))
              (terminal (claude-code-ide-mcp-session-buffer session)))
    (cl-find-if (lambda (frame)
                  (and (eq (frame-visible-p frame) t)
                       (memq (window-buffer (frame-selected-window frame))
                             (list terminal buffer))))
                (frame-list))))

(defun claude-code-ide-diff--fit (window)
  "Fit WINDOW to its diff, within `claude-code-ide-diff-max-height'."
  (fit-window-to-buffer window (floor (* claude-code-ide-diff-max-height
                                         (frame-height (window-frame window))))))

(defun claude-code-ide-diff--hide (buffer &optional frame)
  "Delete the bars that show diff BUFFER, except in FRAME."
  (dolist (window (get-buffer-window-list buffer nil t))
    (when (and (window-parameter window 'claude-code-ide-diff)
               (not (eq (window-frame window) frame)))
      (delete-window window))))

(defun claude-code-ide-diff--show (buffer frame)
  "Show diff BUFFER in a bar at the top of FRAME, unless FRAME shows it.
The bar is not selected."
  (unless (get-buffer-window buffer frame)
    (let ((display-buffer-overriding-action
           '((display-buffer-in-side-window)
             (side . top)
             (slot . 0)
             (window-height . claude-code-ide-diff--fit)
             (window-parameters . ((claude-code-ide-diff . t))))))
      (with-selected-frame frame
        (display-buffer buffer)))))

(defun claude-code-ide-diff--set-pending (buffers)
  "Make BUFFERS the pending diffs, whose windows are followed until answered."
  (setq claude-code-ide-diff--buffers buffers)
  (dolist (hook '(window-selection-change-functions window-buffer-change-functions))
    (if buffers
        (add-hook hook #'claude-code-ide-diff--sync)
      (remove-hook hook #'claude-code-ide-diff--sync))))

(defun claude-code-ide-diff--sync (&rest _)
  "Show each pending diff while its session is in front, and hide it elsewhere."
  (with-demoted-errors "Claude diff display: %S"
    (claude-code-ide-diff--set-pending
     (cl-remove-if-not #'buffer-live-p claude-code-ide-diff--buffers))
    (dolist (buffer claude-code-ide-diff--buffers)
      (let ((frame (claude-code-ide-diff--front-frame buffer)))
        (claude-code-ide-diff--hide buffer frame)
        (when frame
          (claude-code-ide-diff--show buffer frame))))))

(defun claude-code-ide-diff-close (buffer)
  "Delete the windows made for diff BUFFER, then kill it."
  (claude-code-ide-diff--set-pending (remq buffer claude-code-ide-diff--buffers))
  (when (buffer-live-p buffer)
    (claude-code-ide-diff--hide buffer)
    (kill-buffer buffer)))

;;; Contents

(defun claude-code-ide-diff--render-new-file (file content)
  "Return a unified diff that creates FILE with CONTENT."
  (let* ((complete (string-suffix-p "\n" content))
         (lines (split-string (if complete (substring content 0 -1) content) "\n")))
    (concat (format "--- /dev/null\n+++ %s\n" file)
            (unless (string-empty-p content)
              (concat (format "@@ -0,0 +1,%d @@\n" (length lines))
                      (mapconcat (lambda (line) (concat "+" line "\n")) lines "")
                      (unless complete
                        "\\ No newline at end of file\n"))))))

(defun claude-code-ide-diff--render (file content)
  "Return a unified diff from FILE, which may not exist, to CONTENT."
  (if (not (file-exists-p file))
      (claude-code-ide-diff--render-new-file file content)
    (let ((new (generate-new-buffer " *claude-code-ide-diff new*"))
          ;; Else the diff would replace the user's own *Diff*
          (output (generate-new-buffer " *claude-code-ide-diff*")))
      (unwind-protect
          (progn
            (with-current-buffer new
              (insert content))
            (diff-no-select file new '("-u") t output)
            (with-current-buffer output
              (buffer-string)))
        (kill-buffer new)
        (kill-buffer output)))))

;;; Answers

(defun claude-code-ide-diff--answer (accept)
  "Accept the change in the current buffer when ACCEPT, else reject it."
  (let ((session claude-code-ide-diff--session)
        (tab-name claude-code-ide-diff--tab-name))
    (unless session
      (user-error "Not a Claude diff buffer"))
    (claude-code-ide-mcp-complete-deferred
     session "openDiff"
     (list `((type . "text") (text . ,(if accept "FILE_SAVED" "DIFF_REJECTED")))
           `((type . "text") (text . ,(if accept claude-code-ide-diff--new-content tab-name))))
     tab-name)
    (claude-code-ide-mcp--cleanup-diff tab-name session)
    (message "Claude diff %s." (if accept "accepted" "rejected"))))

(defun claude-code-ide-diff-accept ()
  "Let Claude Code make the change that this buffer shows."
  (interactive)
  (claude-code-ide-diff--answer t))

(defun claude-code-ide-diff-reject ()
  "Refuse the change that this buffer shows."
  (interactive)
  (claude-code-ide-diff--answer nil))

(defvar claude-code-ide-diff-review-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'claude-code-ide-diff-accept)
    (define-key map (kbd "RET") #'claude-code-ide-diff-accept)
    (define-key map (kbd "C-c C-k") #'claude-code-ide-diff-reject)
    (define-key map (kbd "q") #'claude-code-ide-diff-reject)
    map)
  "Keymap of `claude-code-ide-diff-review-mode'.")

(define-minor-mode claude-code-ide-diff-review-mode
  "Answer the permission request for the change that this buffer shows.

\\{claude-code-ide-diff-review-mode-map}"
  :lighter " ClaudeDiff")

;;; Tool

(defun claude-code-ide-diff-handle-open-diff (arguments &optional session)
  "Show the change of ARGUMENTS in a diff buffer, for SESSION to answer.
A replacement for `claude-code-ide-mcp-handle-open-diff', which takes the
same ARGUMENTS."
  (let ((file (alist-get 'old_file_path arguments))
        (content (alist-get 'new_file_contents arguments))
        (tab-name (alist-get 'tab_name arguments)))
    (unless (and file content tab-name)
      (signal 'mcp-error '("Missing required parameters for openDiff")))
    (unless session
      (signal 'mcp-error '("No active MCP session found")))
    (claude-code-ide-mcp--cleanup-diff tab-name session)
    ;; Two sessions of a project may use the same tab name
    (let ((diff (claude-code-ide-diff--render file content))
          (buffer (generate-new-buffer (format "*claude-diff: %s*" tab-name))))
      (with-current-buffer buffer
        (insert diff)
        (diff-mode)
        (setq buffer-read-only t
              claude-code-ide-diff--session session
              claude-code-ide-diff--tab-name tab-name
              claude-code-ide-diff--new-content content)
        (goto-char (point-min))
        (claude-code-ide-diff-review-mode 1))
      (puthash tab-name
               `((review-buffer . ,buffer)
                 (session . ,session)
                 (created-at . ,(current-time)))
               (claude-code-ide-mcp-session-active-diffs session))
      (claude-code-ide-diff--set-pending (cons buffer claude-code-ide-diff--buffers))
      (claude-code-ide-diff--sync)
      `((deferred . t)
        (unique-key . ,tab-name)))))

(provide 'claude-code-ide-diff)

;;; claude-code-ide-diff.el ends here
