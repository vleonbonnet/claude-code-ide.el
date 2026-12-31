;;; claude-code-ide-desktop.el --- Reopen conversations with the desktop  -*- lexical-binding: t; -*-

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

;; `desktop.el' can bring a terminal back, but not what ran in it.  With
;; `claude-code-ide-desktop-save' on, the desktop file keeps the identifier
;; and the directory of each conversation in a ghostel terminal, and
;; `claude-code-ide-desktop-restore' resumes that very conversation.  The
;; command line is not kept: it holds the port of a server that is gone,
;; and may continue whatever conversation is the latest by then.

;;; Code:

(require 'cl-lib)

(defvar claude-code-ide--session)
(defvar claude-code-ide-cli-extra-flags)
(defvar claude-code-ide-conversation-id)
(defvar claude-code-ide-inhibit-display)
(defvar claude-code-ide-prompt-for-instance-name)
(defvar claude-code-ide-terminal-backend)
(defvar desktop-save-buffer)
(defvar ghostel--managed-buffer-name)
(defvar project-find-functions)

(declare-function claude-code-ide "claude-code-ide" ())
(declare-function ghostel-desktop--shield-replay "ext:ghostel-desktop" (buf))
(declare-function ghostel-desktop-restore-buffer "ext:ghostel-desktop" (file-name buffer-name misc))

(defcustom claude-code-ide-desktop-save nil
  "Whether `desktop-save-mode' keeps the conversations of new terminals.
It applies to the ghostel backend.  To resume them, let
`claude-code-ide-desktop-restore' handle the terminals of the desktop
file, which leaves those without a conversation to ghostel:

  (with-eval-after-load \\='ghostel
    (setf (alist-get \\='ghostel-mode desktop-buffer-mode-handlers)
          #\\='claude-code-ide-desktop-restore))"
  :type 'boolean
  :group 'claude-code-ide)

(defcustom claude-code-ide-desktop-conversation-function
  #'claude-code-ide-desktop--conversation-id
  "Function that returns the identifier of a terminal's conversation, or nil.
It is called in the terminal, without arguments.  The default knows only
the conversation the terminal was started with, and that one only with
`claude-code-ide-name-conversations' or after a restore."
  :type 'function
  :group 'claude-code-ide)

(defcustom claude-code-ide-desktop-resume-function #'claude-code-ide-desktop--resume
  "Function that resumes a conversation and returns its terminal.
It is called with the identifier of the conversation and the directory it
runs in, and starts a new instance."
  :type 'function
  :group 'claude-code-ide)

(defun claude-code-ide-desktop--conversation-id ()
  "Return the identifier this terminal was started with, or nil."
  claude-code-ide-conversation-id)

(defun claude-code-ide-desktop--resume (id directory)
  "Resume the conversation ID in DIRECTORY and return its terminal.
The CLI finds a conversation by the directory it starts in, so it has to
be DIRECTORY, whatever project is around it."
  (let* ((default-directory directory)
         (project-find-functions (list (lambda (_directory) (cons 'transient directory))))
         (claude-code-ide-cli-extra-flags
          (concat claude-code-ide-cli-extra-flags " --resume " (shell-quote-argument id)))
         (buffer (claude-code-ide)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq claude-code-ide-conversation-id id)))
    buffer))

(defun claude-code-ide-desktop--save (_directory)
  "Return what the desktop file keeps of this terminal."
  (list :version 1
        :frontend 'claude-code-ide
        :directory default-directory
        :session-id (funcall claude-code-ide-desktop-conversation-function)))

(defun claude-code-ide-desktop-setup-terminal ()
  "Have the desktop file keep this new terminal's conversation, if wanted.
See `claude-code-ide-desktop-save'."
  (when (and claude-code-ide-desktop-save
             (derived-mode-p 'ghostel-mode))
    (setq-local desktop-save-buffer #'claude-code-ide-desktop--save)))

(defun claude-code-ide-desktop--running (id)
  "Return the live terminal that runs the conversation ID, or nil."
  (cl-find-if (lambda (buffer)
                (with-current-buffer buffer
                  (and claude-code-ide--session
                       (process-live-p (get-buffer-process buffer))
                       (equal id (funcall claude-code-ide-desktop-conversation-function)))))
              (buffer-list)))

(defun claude-code-ide-desktop--start (id directory)
  "Resume the conversation ID in DIRECTORY without a window or a prompt."
  (let ((claude-code-ide-inhibit-display t)
        (claude-code-ide-prompt-for-instance-name nil)
        (claude-code-ide-terminal-backend 'ghostel)
        (current-prefix-arg nil)
        (enable-local-variables :safe)
        (enable-local-eval nil))
    (funcall claude-code-ide-desktop-resume-function id directory)))

;;;###autoload
(defun claude-code-ide-desktop-restore (file name data)
  "Resume the conversation that the desktop file describes with DATA.
A handler for `desktop-buffer-mode-handlers', which calls it with the
FILE, the NAME and the DATA of a buffer.  Returns the terminal that runs
the conversation already, or a new one, which desktop puts into its
window.  DATA of another ghostel terminal goes to ghostel's handler."
  (require 'claude-code-ide)
  (require 'ghostel-desktop)
  (if (not (eq (plist-get data :frontend) 'claude-code-ide))
      (ghostel-desktop-restore-buffer file name data)
    (let ((id (plist-get data :session-id))
          (directory (plist-get data :directory)))
      (unless (and (equal (plist-get data :version) 1)
                   (stringp id)
                   (not (string-empty-p id)))
        (error "No exact Claude conversation ID was saved"))
      (unless (and (stringp directory)
                   (not (file-remote-p directory))
                   (file-directory-p directory))
        (error "Claude directory unavailable: %s" directory))
      (let ((buffer (or (claude-code-ide-desktop--running id)
                        (claude-code-ide-desktop--start id directory))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (rename-buffer name t)
            ;; Else the title would not rename it anymore
            (setq-local ghostel--managed-buffer-name (buffer-name))
            ;; Point, mark and the read-only state of the old terminal do
            ;; not belong to the new one
            (ghostel-desktop--shield-replay buffer)))
        buffer))))

(provide 'claude-code-ide-desktop)

;;; claude-code-ide-desktop.el ends here
