;;; claude-code-ide-reflow.el --- Repaint conversations at a new width  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: ai, claude, terminals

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

;; When the width of its terminal changes, Claude Code repaints the rows
;; on the screen with hard line breaks.  The scrollback keeps the breaks of
;; the old width, and gets a second copy of the conversation's end.
;;
;; `claude-code-ide-reflow-mode' has Claude Code repaint the whole
;; conversation instead.  It gives the terminal as many rows as the
;; conversation needs, up to the 2048 the CLI accepts, waits for the
;; repaint in a buffer that is not displayed, and clears the scrollback
;; only once every record of the old conversation is found in the new one,
;; in order.  Otherwise the scrollback stays.  Input cancels the repaint
;; before it reaches the CLI, and nothing waits for the CLI.
;;
;; It also resizes the terminal less: rows only grow, and
;; `claude-code-ide-reflow-width' can keep the width.
;;
;; It needs the ghostel backend, 0.65 or later.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar ghostel--cursor-pos)
(defvar ghostel--force-next-redraw)
(defvar ghostel--given-size)
(defvar ghostel--input-mode)
(defvar ghostel--pending-redraw)
(defvar ghostel--process)
(defvar ghostel--redraw-timer)
(defvar ghostel--rendered-font)
(defvar ghostel--resize-function)
(defvar ghostel--term)
(defvar ghostel--term-cols)
(defvar ghostel--term-rows)
(defvar claude-code-ide-reflow-mode)
(defvar desktop-minor-mode-handlers)

(declare-function ghostel--alt-screen-p "ext:ghostel-module" (term))
(declare-function ghostel--anchor-window "ext:ghostel" (&optional window force following))
(declare-function ghostel--anchored-windows "ext:ghostel" (&optional buffer all-frames))
(declare-function ghostel--apply-cursor-style "ext:ghostel" ())
(declare-function ghostel--cell-height "ext:ghostel" ())
(declare-function ghostel--cell-pixel-scale "ext:ghostel" ())
(declare-function ghostel--get-render-window "ext:ghostel" (buffer))
(declare-function ghostel--mode-enabled "ext:ghostel-module" (term mode))
(declare-function ghostel--redraw "ext:ghostel-module" (term &optional full force-sync))
(declare-function ghostel--redraw-now "ext:ghostel" (buffer &optional force))
(declare-function ghostel--schedule-link-detection "ext:ghostel" ())
(declare-function ghostel--set-size "ext:ghostel-module" (term rows cols &optional cell-w cell-h pixel-scale))
(declare-function ghostel--set-size-with-cell-dims "ext:ghostel" (term rows cols))
(declare-function ghostel--terminal-live-p "ext:ghostel" ())
(declare-function ghostel--write-vt "ext:ghostel-module" (term bytes))
(declare-function ghostel-window-size "ext:ghostel" ())

;;; Customization

(defcustom claude-code-ide-reflow-terminals nil
  "Whether new terminals repaint their conversation at each new width.
When non-nil, the terminals of the ghostel backend start with
`claude-code-ide-reflow-mode', which replaces what
`claude-code-ide-prevent-reflow-glitch' does for them.  Needs Ghostel
0.65 or later."
  :type 'boolean
  :group 'claude-code-ide)

(defcustom claude-code-ide-reflow-width nil
  "Number of columns that reflowing terminals keep, or nil.
When nil (default), a terminal takes the width of its windows, and each
change repaints the conversation.  Otherwise it keeps the width it starts
with, whatever its windows, until `claude-code-ide-reflow-fit-width'; a
narrower window cuts the rows at its right edge.  The width is this
number, or what this function returns for the terminal's buffer; if that
is nil, it is the width the terminal has when it starts."
  :type '(choice (const :tag "Follow the windows" nil)
                 (integer :tag "Columns")
                 (function :tag "Function of the terminal's buffer"))
  :group 'claude-code-ide)

(defvar claude-code-ide-reflow-fit-width-functions nil
  "Functions that fit terminals this Emacs shows but does not run.
`claude-code-ide-reflow-fit-width' calls them with the window, whose
buffer is current and is no reflowing terminal, until one returns
non-nil.  A package that shows here the terminals of another Emacs can
have that Emacs call `claude-code-ide-reflow-set-width'.")

(defcustom claude-code-ide-reflow-timeout 3.0
  "Seconds that a repaint of the whole conversation may take at most."
  :type 'number
  :group 'claude-code-ide)

(defcustom claude-code-ide-reflow-poll-delay 0.05
  "Seconds between two looks at a repaint."
  :type 'number
  :group 'claude-code-ide)

(defcustom claude-code-ide-reflow-log nil
  "Whether to record each repaint in the buffer *Claude reflow log*.
A record holds the size, the outcome and the times of the steps, but no
text of the conversation.  The buffer is not displayed, and keeps the last
200 records; a slow repaint is also reported in the echo area."
  :type 'boolean
  :group 'claude-code-ide)

(defconst claude-code-ide-reflow--max-rows 2048
  "Largest number of rows Claude Code accepts; above it, it keeps its size.")

(defconst claude-code-ide-reflow--sentinel "¤"
  "Mark on the last row of the tall terminal, which the repaint erases.")

;;; State

(defvar-local claude-code-ide-reflow--width nil
  "Columns this terminal keeps whatever its windows, or nil to follow them.")

(defvar-local claude-code-ide-reflow--timer nil
  "Timer that applies the size once a burst of window changes is over.")

(defvar-local claude-code-ide-reflow--state nil
  "The repaint under way in this terminal, a plist, or nil.")

(defvar-local claude-code-ide-reflow--retry nil
  "The repaint owed to this terminal, a plist, or nil.
It holds the remaining attempts, the display's tick when it settled, and
the timer.")

;;; Log

(defconst claude-code-ide-reflow--log-limit 200
  "Number of records the log keeps.")

(defconst claude-code-ide-reflow--slow 0.5
  "Seconds from which a repaint is reported in the echo area.")

(defun claude-code-ide-reflow--log (started details)
  "Record a repaint that began at STARTED, with the plist DETAILS.
See `claude-code-ide-reflow-log'."
  (when claude-code-ide-reflow-log
    (let ((elapsed (- (float-time) started)))
      (with-current-buffer (get-buffer-create "*Claude reflow log*")
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert (format "%s %.1fms %S\n" (format-time-string "%FT%T")
                          (* 1000 elapsed) details))
          (forward-line (- claude-code-ide-reflow--log-limit))
          (delete-region (point-min) (point))
          (goto-char (point-max)))
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)
        (when (>= elapsed claude-code-ide-reflow--slow)
          (message "Claude reflow: %.3fs; details in %s" elapsed (buffer-name)))))))

(defun claude-code-ide-reflow--report (state outcome)
  "Log the OUTCOME of STATE, without text of the conversation."
  (claude-code-ide-reflow--log
   (plist-get state :started)
   (list :buffer (buffer-name) :from (plist-get state :from)
         :to (plist-get state :target) :outcome outcome
         :steps (plist-get state :steps)
         :max-step-ms (plist-get state :max-step-ms)
         :publish-copy-ms (plist-get state :publish-copy-ms)
         :publish-render-ms (plist-get state :publish-render-ms)
         :publish-decoration-ms (plist-get state :publish-decoration-ms)
         :unmatched-record (plist-get state :unmatched-record)
         :error (plist-get state :error))))

;;; Size

(defun claude-code-ide-reflow--rows (rows)
  "Return the rows this terminal takes for windows ROWS tall.
On the primary screen it keeps its rows when ROWS is fewer: each resize
makes the CLI redraw, and a frame taller than the terminal then leaves a
copy in the scrollback.  Fullscreen programs lay out to the window."
  (if (and ghostel--term ghostel--term-rows
           (not (ghostel--alt-screen-p ghostel--term)))
      (max rows ghostel--term-rows)
    rows))

(defun claude-code-ide-reflow--cols (cols)
  "Return the columns this terminal takes for windows COLS wide."
  (or claude-code-ide-reflow--width cols))

(defun claude-code-ide-reflow--window-size ()
  "Return the size, (ROWS . COLS), of this terminal's windows, or nil."
  (when-let* ((size (ghostel-window-size)))
    (cons (max 1 (cdr size)) (max 1 (car size)))))

(defun claude-code-ide-reflow--target-size ()
  "Return the size, (ROWS . COLS), this terminal takes for its windows, or nil."
  (when-let* ((size (claude-code-ide-reflow--window-size)))
    (cons (claude-code-ide-reflow--rows (car size))
          (claude-code-ide-reflow--cols (cdr size)))))

(defun claude-code-ide-reflow--apply-size (rows cols)
  "Resize the terminal to ROWS and COLS the way `ghostel--adjust-size' does."
  (ghostel--set-size-with-cell-dims ghostel--term rows cols)
  (setq ghostel--force-next-redraw t)
  (ghostel--redraw-now (current-buffer)))

(defun claude-code-ide-reflow--fix-width ()
  "Give this new terminal the width of `claude-code-ide-reflow-width'."
  (when (and claude-code-ide-reflow-width ghostel--term)
    (let ((cols (or (if (functionp claude-code-ide-reflow-width)
                        (funcall claude-code-ide-reflow-width (current-buffer))
                      claude-code-ide-reflow-width)
                    ghostel--term-cols)))
      (setq claude-code-ide-reflow--width cols)
      (unless (eql cols ghostel--term-cols)
        (claude-code-ide-reflow--apply-size ghostel--term-rows cols)))))

;;; Transcript

(defun claude-code-ide-reflow--normalize (text)
  "Return TEXT without the spaces that depend on the width."
  (replace-regexp-in-string (concat "[[:space:]" (string #xa0) "]+") "" text))

(defun claude-code-ide-reflow--ui-start ()
  "Return the start of the live input or question, or nil if there is none.
A question may be taller than the screen, so its footer identifies it, and
its selected choice locates the rule above it.  A quote in the
conversation starts with \"> \" too: only a rule above makes it an input.
The rule may hold the title of the conversation, near its end."
  (save-excursion
    (goto-char (point-max))
    (let ((grid-start (save-excursion (forward-line (- ghostel--term-rows)) (point)))
          (rule "^\\(?:[─-]\\{3,\\}\\|─\\{3,\\} .+ ─+\\)[ \t]*$")
          start)
      (cond
       ((and (re-search-backward "^Enter to select .*Esc to cancel[ \t]*$" grid-start t)
             (string-blank-p (buffer-substring-no-properties (line-end-position) (point-max))))
        (when (and (re-search-backward "^> [0-9]+\\. " nil t)
                   (re-search-backward rule nil t))
          (setq start (line-beginning-position))))
       (t
        (goto-char (point-max))
        (when (re-search-backward (concat "^\\(?:❯\\|>[ " (string #xa0) "]\\)") grid-start t)
          (beginning-of-line)
          (unless (looking-at-p "^> [0-9]+\\. ")
            (forward-line -1)
            (when (looking-at-p rule)
              (setq start (point)))))))
      (when start
        (goto-char start)
        ;; The activity indicator above it is not conversation either
        (when (re-search-backward "^[✢✳✶✻✽✴*·] .+… ([0-9]" (min start grid-start) t)
          (setq start (line-beginning-position)))
        start))))

(defun claude-code-ide-reflow--table ()
  "Consume a whole box table at point and return its rows, or nil.
A row is one string, with a separator between cells, so that a missing or
moved cell shows.  A damaged or unknown layout returns nil, without moving
point."
  (let ((start (point)) (case-fold-search nil) width columns cells records done invalid)
    (when (looking-at "[ \t]*┌─+\\(?:┬─+\\)*┐[ \t]*$")
      (setq width (length (split-string (match-string-no-properties 0) "┬")))
      (forward-line 1)
      (while (and (not done) (not invalid) (< (point) (point-max)))
        (cond
         ((looking-at "[ \t]*│\\(.*\\)│[ \t]*$")
          (setq columns (split-string (match-string-no-properties 1) "│" nil))
          (if (/= (length columns) width)
              (setq invalid t)
            (setq columns (mapcar #'claude-code-ide-reflow--normalize columns)
                  cells (if cells (cl-mapcar #'concat cells columns) columns))))
         ((or (looking-at "[ \t]*└─+\\(?:┴─+\\)*┘[ \t]*$")
              (looking-at "[ \t]*├─+\\(?:┼─+\\)*┤[ \t]*$"))
          (let* ((border (match-string-no-properties 0))
                 (bottom (string-match-p "└" border)))
            (if (or (not cells) (/= width (length (split-string border "[┼┴]"))))
                (setq invalid t)
              (push (concat "\x1e" (mapconcat #'identity cells "\x1f") "\x1e") records)
              (setq cells nil
                    done bottom))))
         (t (setq invalid t)))
        (forward-line 1))
      (if (and done (not invalid))
          (nreverse records)
        (goto-char start)
        nil))))

(defun claude-code-ide-reflow--records (begin end &optional limit)
  "Return the records of the conversation from BEGIN to END, in order.
A record is a row of text or of a table, and does not depend on the
width.  With LIMIT, stop reading once LIMIT records were read; a table may
add its other rows beyond it."
  (save-excursion
    (save-restriction
      (narrow-to-region begin end)
      (goto-char (point-min))
      (let ((count 0) records)
        (while (and (< (point) (point-max))
                    (not (and limit (>= count limit))))
          (if-let* ((table (claude-code-ide-reflow--table)))
              (dolist (row table)
                (push row records)
                (cl-incf count))
            (let ((row (claude-code-ide-reflow--normalize
                        (buffer-substring-no-properties (point) (line-end-position)))))
              (unless (string-empty-p row)
                (push row records)
                (cl-incf count)))
            (forward-line 1)))
        (nreverse records)))))

(defun claude-code-ide-reflow--history (&optional limit)
  "Return the records of the conversation above the live input, or nil.
With LIMIT, stop reading once LIMIT records were read."
  (when-let* ((end (claude-code-ide-reflow--ui-start)))
    (claude-code-ide-reflow--records (point-min) end limit)))

(defun claude-code-ide-reflow--fits-p (cols)
  "Return whether this conversation surely fits the row limit at COLS."
  (let ((limit (- claude-code-ide-reflow--max-rows 3)) (rows 0))
    (and (save-excursion
           (goto-char (point-min))
           (forward-line (1+ limit))
           (= (point) (point-max)))
         (save-excursion
           (goto-char (point-min))
           (while (and (< (point) (point-max)) (<= rows limit))
             (setq rows (+ rows (max 1 (ceiling
                                        (string-width (buffer-substring-no-properties
                                                       (point) (line-end-position)))
                                        (max 1 cols)))))
             (forward-line 1))
           (<= rows limit)))))

(defun claude-code-ide-reflow--scrollback-p ()
  "Return non-nil when this buffer holds more than the screen."
  (save-excursion
    (goto-char (point-min))
    (forward-line ghostel--term-rows)
    (< (point) (point-max))))

(defun claude-code-ide-reflow--images-p ()
  "Return non-nil when the terminal draws images, which are not records."
  (text-property-not-all (point-min) (point-max) 'ghostel-kitty nil))

(defun claude-code-ide-reflow--row (offset)
  "Return the text of the screen's row that is OFFSET rows above the last."
  (save-excursion
    (goto-char (point-max))
    (forward-line (- -1 offset))
    (buffer-substring-no-properties (point) (line-end-position))))

;;; Staging
;;
;; The native renderer draws the terminal into a private buffer while its
;; own buffer keeps the old text.  The private one owns neither the
;; process nor the hooks of the terminal.

(defconst claude-code-ide-reflow--stage-variables
  '(ghostel--term ghostel--process ghostel--term-rows ghostel--term-cols
                  ghostel--cursor-pos ghostel--cursor-char-pos ghostel--cursor-style
                  ghostel--cursor-blinking ghostel--rendered-font ghostel--query-font-cache
                  ghostel-glyph-scale-floor
                  default-directory face-remapping-alist line-spacing)
  "Variables of the native renderer, copied into a staging buffer.")

(defun claude-code-ide-reflow--make-stage ()
  "Return a staging buffer with this terminal's renderer state and text."
  (let* ((source (current-buffer))
         (locals (mapcar (lambda (symbol) (cons symbol (symbol-value symbol)))
                         claude-code-ide-reflow--stage-variables))
         (stage (generate-new-buffer " *Claude reflow staging*")))
    (with-current-buffer stage
      (buffer-disable-undo)
      (insert-buffer-substring source)
      (dolist (binding locals)
        (set (make-local-variable (car binding)) (cdr binding))))
    stage))

(defun claude-code-ide-reflow--render-stage (state)
  "Draw the terminal of STATE into its staging buffer."
  (let ((started (float-time)))
    (with-current-buffer (plist-get state :stage)
      (let* ((probe (font-at 0 (selected-window) (propertize " " 'face 'default)))
             (font (if (fontp probe 'font-object) probe
                     (let ((value (face-attribute 'default :font)))
                       (and (fontp value 'font-object) value))))
             (inhibit-read-only t)
             (inhibit-modification-hooks t)
             (inhibit-redisplay t)
             (gc-cons-threshold most-positive-fixnum))
        ;; The window it measures in shows another buffer: without this, it
        ;; would drop its font metrics each time
        (setq ghostel--rendered-font font)
        (ghostel--redraw ghostel--term nil t)))
    (setf (plist-get state :steps) (1+ (or (plist-get state :steps) 0))
          (plist-get state :max-step-ms)
          (max (or (plist-get state :max-step-ms) 0)
               (* 1000 (- (float-time) started))))))

(defun claude-code-ide-reflow--set-size (state rows cols)
  "Resize the current buffer's terminal to ROWS and COLS, with STATE's cells."
  (ghostel--set-size ghostel--term rows cols
                     (plist-get state :cell-width) (plist-get state :cell-height)
                     (plist-get state :pixel-scale)))

(defun claude-code-ide-reflow--size-stage (state rows cols)
  "Give the terminal of STATE ROWS and COLS, and draw it."
  (with-current-buffer (plist-get state :stage)
    (claude-code-ide-reflow--set-size state rows cols))
  (claude-code-ide-reflow--render-stage state))

(defun claude-code-ide-reflow--prepare-stage (state)
  "Ask for the tall repaint of STATE, with the old screen in the scrollback."
  (claude-code-ide-reflow--render-stage state)
  (with-current-buffer (plist-get state :stage)
    (ghostel--write-vt ghostel--term
                       (concat (format "\e[%d;1H" ghostel--term-rows)
                               (make-string ghostel--term-rows ?\n)
                               (format "\e[%d;%dH" (1+ (cdr ghostel--cursor-pos))
                                       (1+ (car ghostel--cursor-pos))))))
  (setf (plist-get state :protected) t)
  (when (< (plist-get state :cols) (cdr (plist-get state :from)))
    (claude-code-ide-reflow--size-stage state (car (plist-get state :target))
                                        (plist-get state :cols)))
  (with-current-buffer (plist-get state :stage)
    (setf (plist-get state :nudged)
          (and ghostel--cursor-pos (>= (cdr ghostel--cursor-pos) (1- ghostel--term-rows))))
    (when (plist-get state :nudged)
      (ghostel--write-vt ghostel--term "\e[A")))
  (claude-code-ide-reflow--size-stage state claude-code-ide-reflow--max-rows
                                      (plist-get state :cols))
  (with-current-buffer (plist-get state :stage)
    (when (plist-get state :nudged)
      (ghostel--write-vt ghostel--term "\e[B"))
    (ghostel--write-vt ghostel--term
                       (format "\e7\e[%d;1H%s\e8" claude-code-ide-reflow--max-rows
                               claude-code-ide-reflow--sentinel))))

(defun claude-code-ide-reflow--complete-p (state)
  "Return whether the repaint of STATE holds every old record, in order."
  (with-current-buffer (plist-get state :stage)
    (save-excursion
      (goto-char (point-max))
      (forward-line (- ghostel--term-rows))
      (let* ((begin (point))
             (end (or (claude-code-ide-reflow--ui-start) (point-max)))
             (grid (mapconcat #'identity
                              (claude-code-ide-reflow--records begin (max begin end)) ""))
             (history (plist-get state :history))
             (position 0)
             (index 0))
        (setf (plist-get state :unmatched-record) nil)
        (and history
             (cl-every (lambda (row)
                         (cl-incf index)
                         (if-let* ((match (string-search row grid position)))
                             (progn (setq position (+ match (length row))) t)
                           (setf (plist-get state :unmatched-record) index)
                           nil))
                       history))))))

(defun claude-code-ide-reflow--replace-with-stage (stage)
  "Replace the text that differs from STAGE, so that other markers stay."
  (let* ((case-fold-search nil)
         (begin (point-min))
         (end (point-max))
         (source-begin (with-current-buffer stage (point-min)))
         (source-end (with-current-buffer stage (point-max)))
         (comparison (compare-buffer-substrings (current-buffer) begin end
                                                stage source-begin source-end))
         (prefix (if (zerop comparison) (- end begin) (1- (abs comparison)))))
    (unless (zerop comparison)
      (setq begin (+ begin prefix)
            source-begin (+ source-begin prefix))
      (let* ((old (reverse (buffer-substring-no-properties begin end)))
             (new (with-current-buffer stage
                    (reverse (buffer-substring-no-properties source-begin source-end))))
             (comparison (compare-strings old nil nil new nil nil))
             (suffix (if (eq comparison t) (min (length old) (length new))
                       (1- (abs comparison))))
             (end (- end suffix)))
        ;; Markers at the end of the text go to the end of the new one, and
        ;; those within it to its start
        (save-excursion
          (goto-char end)
          (insert-before-markers (with-current-buffer stage
                                   (buffer-substring source-begin (- source-end suffix))))
          (delete-region begin end))))))

(defun claude-code-ide-reflow--publish (state)
  "Show the staging buffer of STATE, which has the normal size, in this one."
  (let* ((stage (plist-get state :stage))
         (variables '(ghostel--term-rows ghostel--term-cols ghostel--cursor-pos
                                         ghostel--cursor-char-pos ghostel--cursor-style
                                         ghostel--cursor-blinking))
         (values (with-current-buffer stage
                   (mapcar (lambda (symbol) (cons symbol (symbol-value symbol))) variables)))
         (window (ghostel--get-render-window (current-buffer)))
         (started (float-time))
         (inhibit-read-only t)
         (inhibit-modification-hooks t)
         (inhibit-redisplay t)
         (gc-cons-threshold most-positive-fixnum))
    (claude-code-ide-reflow--replace-with-stage stage)
    (setf (plist-get state :publish-copy-ms) (* 1000 (- (float-time) started)))
    (dolist (binding values)
      (set (car binding) (cdr binding)))
    (setq ghostel--pending-redraw t
          ghostel--force-next-redraw t)
    (if window
        (progn
          (setq started (float-time))
          ;; Staging skips the adjustments of glyphs, which need a window
          (with-selected-window window
            (ghostel--redraw ghostel--term t t))
          (setf (plist-get state :publish-render-ms) (* 1000 (- (float-time) started)))
          (setq ghostel--pending-redraw nil
                ghostel--force-next-redraw nil
                started (float-time))
          (ghostel--apply-cursor-style)
          (ghostel--schedule-link-detection)
          (dolist (anchored (plist-get state :anchored))
            (when (and (window-live-p anchored)
                       (eq (window-buffer anchored) (current-buffer)))
              (ghostel--anchor-window anchored t)))
          (setf (plist-get state :publish-decoration-ms) (* 1000 (- (float-time) started))))
      (setq ghostel--rendered-font nil))))

(defun claude-code-ide-reflow--dispose-stage (state)
  "Kill the staging buffer of STATE, without releasing the terminal it draws."
  (when-let* ((stage (plist-get state :stage))
              ((buffer-live-p stage)))
    (with-current-buffer stage
      (setq ghostel--term nil
            ghostel--process nil
            buffer-file-name nil)
      (set-buffer-modified-p nil))
    (kill-buffer stage)))

;;; Repaint

(defconst claude-code-ide-reflow--advice
  '((ghostel--redraw-now :after claude-code-ide-reflow--retry-after-redraw)
    (ghostel--on-user-input :before claude-code-ide-reflow--before-input))
  "Advice as (FUNCTION WHERE ADVICE), present while a terminal reflows.
Ghostel has no hook for either.")

(defun claude-code-ide-reflow--install ()
  "Take over the resizes, the redraws and the input of this terminal."
  (setq-local ghostel--resize-function #'claude-code-ide-reflow--resize)
  (add-hook 'ghostel-inhibit-redraw-functions #'claude-code-ide-reflow--defer-redraw nil t)
  (add-hook 'kill-buffer-hook #'claude-code-ide-reflow--on-kill nil t)
  (pcase-dolist (`(,function ,where ,advice) claude-code-ide-reflow--advice)
    (advice-add function where advice)))

(defun claude-code-ide-reflow--uninstall ()
  "Give the resizes, the redraws and the input of this terminal back."
  (when (eq (bound-and-true-p ghostel--resize-function) #'claude-code-ide-reflow--resize)
    (kill-local-variable 'ghostel--resize-function))
  (remove-hook 'ghostel-inhibit-redraw-functions #'claude-code-ide-reflow--defer-redraw t)
  (remove-hook 'kill-buffer-hook #'claude-code-ide-reflow--on-kill t)
  (unless (cl-some (lambda (buffer)
                     (and (not (eq buffer (current-buffer)))
                          (or (buffer-local-value 'claude-code-ide-reflow-mode buffer)
                              (buffer-local-value 'claude-code-ide-reflow--state buffer))))
                   (buffer-list))
    (pcase-dolist (`(,function ,_where ,advice) claude-code-ide-reflow--advice)
      (advice-remove function advice))))

(defun claude-code-ide-reflow--defer-redraw (_buffer)
  "Keep the text of this terminal unchanged during a repaint."
  (and claude-code-ide-reflow--state t))

(defun claude-code-ide-reflow--stop-timer ()
  "Forget the size that waits for the windows to settle."
  (when claude-code-ide-reflow--timer
    (cancel-timer claude-code-ide-reflow--timer)
    (setq claude-code-ide-reflow--timer nil)))

(defun claude-code-ide-reflow--settle-stage (state outcome target)
  "Bring the terminal of STATE to the size TARGET after OUTCOME.
Return the outcome, which is `unverified' instead of `repainted' unless
the repaint is complete: only then is the old scrollback cleared."
  (claude-code-ide-reflow--render-stage state)
  (when (and (eq outcome 'repainted)
             (not (and (claude-code-ide-reflow--complete-p state)
                       (with-current-buffer (plist-get state :stage)
                         (and (not (ghostel--alt-screen-p ghostel--term))
                              (not (ghostel--mode-enabled ghostel--term 2026)))))))
    (setq outcome 'unverified))
  (with-current-buffer (plist-get state :stage)
    (cond
     ((eq outcome 'repainted)
      (ghostel--write-vt ghostel--term "\e[3J"))
     ((ghostel--alt-screen-p ghostel--term))
     ;; Nothing was repainted yet: only the mark has to go
     ((equal (claude-code-ide-reflow--row 0) claude-code-ide-reflow--sentinel)
      (ghostel--write-vt ghostel--term
                         (format "\e7\e[%d;1H\e[2K\e8" claude-code-ide-reflow--max-rows)))
     (t (ghostel--write-vt ghostel--term "\e[H\e[J"))))
  (claude-code-ide-reflow--size-stage state (car target) (cdr target))
  outcome)

(defun claude-code-ide-reflow--finish (buffer state outcome)
  "Finish the repaint STATE of BUFFER with OUTCOME, at its latest size.
Does nothing when BUFFER has another repaint by now."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq state claude-code-ide-reflow--state)
        (when-let* ((timer (plist-get state :poll-timer)))
          (cancel-timer timer))
        (claude-code-ide-reflow--stop-timer)
        (let ((target (or (claude-code-ide-reflow--target-size)
                          (plist-get state :target)))
              (started (float-time))
              ready)
          (setf (plist-get state :target) target)
          (when (and (eq outcome 'repainted)
                     (not (eql (cdr target) (plist-get state :cols))))
            (setq outcome 'superseded))
          (unwind-protect
              (condition-case err
                  (when (and ghostel--term (ghostel--terminal-live-p))
                    (setq outcome (claude-code-ide-reflow--settle-stage state outcome target)
                          ready t))
                (error (setq outcome 'error)
                       (setf (plist-get state :error) (error-message-string err))))
            (setq claude-code-ide-reflow--state nil)
            (unless claude-code-ide-reflow-mode
              (claude-code-ide-reflow--uninstall))
            (when ghostel--redraw-timer
              (cancel-timer ghostel--redraw-timer)
              (setq ghostel--redraw-timer nil))
            (condition-case err
                (when (and ghostel--term (ghostel--terminal-live-p))
                  (when (and (not ready)
                             (plist-get state :protected)
                             (not (ghostel--alt-screen-p ghostel--term)))
                    (ghostel--write-vt ghostel--term "\e[H\e[J"))
                  (claude-code-ide-reflow--set-size state (car target) (cdr target))
                  ;; `ghostel--set-size-with-cell-dims' notes it for
                  ;; `ghostel-terminal-size'
                  (setq ghostel--given-size (cons (cdr target) (car target)))
                  (if ready
                      (claude-code-ide-reflow--publish state)
                    (setq ghostel--force-next-redraw t)
                    (ghostel--redraw-now buffer t)))
              (error (setq outcome 'error)
                     (setf (plist-get state :error) (error-message-string err))))
            (claude-code-ide-reflow--dispose-stage state)
            (setf (plist-get state :max-step-ms)
                  (max (or (plist-get state :max-step-ms) 0)
                       (* 1000 (- (float-time) started))))
            (claude-code-ide-reflow--report state outcome)
            (claude-code-ide-reflow--owe-retry outcome state)))))))

(defun claude-code-ide-reflow--cancel (reason)
  "Cancel this terminal's repaint for REASON, which keeps the scrollback."
  (when claude-code-ide-reflow--state
    (claude-code-ide-reflow--finish
     (current-buffer) claude-code-ide-reflow--state reason)))

(defun claude-code-ide-reflow--poll-outcome (state)
  "Return the outcome of STATE as its staging buffer shows it, or nil."
  (with-current-buffer (plist-get state :stage)
    (cond
     ((ghostel--alt-screen-p ghostel--term) 'screen-changed)
     ((equal (claude-code-ide-reflow--row 0) claude-code-ide-reflow--sentinel) nil)
     ((ghostel--mode-enabled ghostel--term 2026) nil)
     ((not (string-blank-p (concat (claude-code-ide-reflow--row 1)
                                   (claude-code-ide-reflow--row 2))))
      'overflow)
     ((claude-code-ide-reflow--complete-p state) 'repainted)
     (t 'unverified))))

(defun claude-code-ide-reflow--poll-later (state)
  "Look at the repaint STATE of the current buffer in a moment."
  (setf (plist-get state :poll-timer)
        (run-with-timer (max 0.01 claude-code-ide-reflow-poll-delay)
                        nil #'claude-code-ide-reflow--poll (current-buffer) state)))

(defun claude-code-ide-reflow--poll (buffer state)
  "Draw what the CLI repainted of STATE in BUFFER, and finish it once done."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq state claude-code-ide-reflow--state)
        (condition-case err
            (let ((outcome (cond
                            ((not (ghostel--terminal-live-p)) 'dead)
                            ((>= (float-time) (plist-get state :deadline)) 'timeout)
                            (t (claude-code-ide-reflow--render-stage state)
                               (claude-code-ide-reflow--poll-outcome state)))))
              (if outcome
                  (claude-code-ide-reflow--finish buffer state outcome)
                (claude-code-ide-reflow--poll-later state)))
          (error (setf (plist-get state :error) (error-message-string err))
                 (claude-code-ide-reflow--finish buffer state 'error)))))))

(defun claude-code-ide-reflow--obstacle (state window)
  "Return why the repaint of STATE cannot start, or nil if it can.
WINDOW is the one the terminal is measured in.  Sets the records of STATE."
  (cond
   ((not (claude-code-ide-reflow--fits-p (plist-get state :cols))) 'oversized)
   ((memq ghostel--input-mode '(copy emacs)) 'read-only-mode)
   ((eq ghostel--input-mode 'line) 'line-mode)
   ((claude-code-ide-reflow--images-p) 'graphics)
   ((not window) 'hidden)
   ((ghostel--mode-enabled ghostel--term 2026) 'not-ready)
   ((not (setf (plist-get state :history) (claude-code-ide-reflow--history))) 'not-ready)))

(defun claude-code-ide-reflow--start (rows cols &optional retrying)
  "Repaint this terminal's conversation at ROWS and COLS, without waiting.
Return `pending', nil when there is no scrollback to repaint, or why it
stays as it is.  RETRYING keeps the count of attempts of the request that
this one repeats."
  (setq rows (max 1 rows)
        cols (max 1 cols))
  (claude-code-ide-reflow--cancel 'superseded)
  (unless retrying
    (claude-code-ide-reflow--forget-retry))
  (let* ((window (ghostel--get-render-window (current-buffer)))
         (state (list :started (float-time) :from (cons ghostel--term-rows ghostel--term-cols)
                      :target (cons rows cols) :cols cols :steps 0 :max-step-ms 0
                      :history nil :unmatched-record nil
                      :stage nil :anchored nil :deadline nil
                      :cell-width nil :cell-height nil :pixel-scale nil
                      :poll-timer nil :nudged nil :protected nil :error nil
                      :publish-copy-ms nil :publish-render-ms nil :publish-decoration-ms nil))
         (outcome (when (and (not (ghostel--alt-screen-p ghostel--term))
                             (claude-code-ide-reflow--scrollback-p))
                    (or (claude-code-ide-reflow--obstacle state window) 'pending))))
    (if (not (eq outcome 'pending))
        (progn
          (claude-code-ide-reflow--apply-size rows cols)
          (claude-code-ide-reflow--report state outcome)
          (claude-code-ide-reflow--owe-retry outcome state)
          outcome)
      (with-selected-window window
        (setf (plist-get state :cell-width) (default-font-width)
              (plist-get state :cell-height) (ghostel--cell-height)
              (plist-get state :pixel-scale) (ghostel--cell-pixel-scale)))
      (setf (plist-get state :anchored) (ghostel--anchored-windows (current-buffer) t)
            (plist-get state :deadline) (+ (float-time) claude-code-ide-reflow-timeout)
            (plist-get state :stage) (claude-code-ide-reflow--make-stage))
      (setq claude-code-ide-reflow--state state)
      (claude-code-ide-reflow--install)
      (condition-case err
          (progn
            (claude-code-ide-reflow--prepare-stage state)
            (claude-code-ide-reflow--poll-later state)
            'pending)
        (error (setf (plist-get state :error) (error-message-string err))
               (claude-code-ide-reflow--finish (current-buffer) state 'error)
               'error)))))

;;; Retries
;;
;; A repaint that failed for a passing reason is owed.  It is tried again
;; once the terminal changed, shows an input, and stayed the same for
;; 0.3 s, at most three times for each request.

(defun claude-code-ide-reflow--forget-retry ()
  "Cancel and forget the repaint that is owed, if any."
  (when-let* ((timer (plist-get claude-code-ide-reflow--retry :timer)))
    (cancel-timer timer))
  (setq claude-code-ide-reflow--retry nil))

(defun claude-code-ide-reflow--digest (records)
  "Return a digest of RECORDS, which does not reveal their text."
  (secure-hash 'sha1 (mapconcat #'identity records "\n")))

(defun claude-code-ide-reflow--verdict (state)
  "Return why the repaint of STATE was incomplete, or nil.
It is a list (COLS INDEX DIGEST): INDEX is that of the first record not
found, and DIGEST that of the records up to it."
  (when-let* ((index (plist-get state :unmatched-record))
              (history (plist-get state :history))
              ((<= index (length history))))
    (list (plist-get state :cols) index
          (claude-code-ide-reflow--digest (seq-take history index)))))

(defun claude-code-ide-reflow--verdict-stands-p (verdict cols)
  "Return whether a repaint at COLS would be incomplete as VERDICT says.
The same records repaint the same way, so it would unless one changed."
  (and verdict
       (eql cols (nth 0 verdict))
       (let ((records (claude-code-ide-reflow--history (nth 1 verdict))))
         (and (>= (length records) (nth 1 verdict))
              (equal (claude-code-ide-reflow--digest (seq-take records (nth 1 verdict)))
                     (nth 2 verdict))))))

(defun claude-code-ide-reflow--retry-ready-p ()
  "Return non-nil when the repaint that is owed can start."
  (and claude-code-ide-reflow-mode
       ghostel--term
       (not claude-code-ide-reflow--state)
       (not claude-code-ide-reflow--timer)
       (ghostel--terminal-live-p)
       (not (memq ghostel--input-mode '(copy emacs line)))
       (ghostel--get-render-window (current-buffer))
       (not (ghostel--alt-screen-p ghostel--term))
       (not (ghostel--mode-enabled ghostel--term 2026))
       (not (claude-code-ide-reflow--images-p))
       (claude-code-ide-reflow--ui-start)
       t))

(defun claude-code-ide-reflow--owe-retry (outcome &optional state)
  "Owe another repaint if OUTCOME, that of STATE, is a passing one."
  (if (and claude-code-ide-reflow-mode
           (memq outcome '(not-ready hidden read-only-mode line-mode input
                                     superseded timeout unverified)))
      (progn
        (unless claude-code-ide-reflow--retry
          (setq claude-code-ide-reflow--retry
                (list :remaining 3 :tick nil :ready nil :timer nil :ticket nil :verdict nil)))
        (when-let* ((timer (plist-get claude-code-ide-reflow--retry :timer)))
          (cancel-timer timer))
        (setf (plist-get claude-code-ide-reflow--retry :tick) (buffer-chars-modified-tick)
              (plist-get claude-code-ide-reflow--retry :ready) (claude-code-ide-reflow--retry-ready-p)
              (plist-get claude-code-ide-reflow--retry :timer) nil
              (plist-get claude-code-ide-reflow--retry :ticket) nil
              (plist-get claude-code-ide-reflow--retry :verdict)
              (and (eq outcome 'unverified) (claude-code-ide-reflow--verdict state))))
    (claude-code-ide-reflow--forget-retry)))

(defun claude-code-ide-reflow--retry-after-redraw (buffer &rest _)
  "Schedule the repaint owed to BUFFER once its terminal shows no change.
Runs within a redraw, so it neither resizes nor waits."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((retry claude-code-ide-reflow--retry)
                  ((> (plist-get retry :remaining) 0))
                  ((not claude-code-ide-reflow--state)))
        (let ((ready (claude-code-ide-reflow--retry-ready-p)))
          (when (or (not (eql (buffer-chars-modified-tick) (plist-get retry :tick)))
                    (not (eq ready (plist-get retry :ready))))
            (when-let* ((timer (plist-get retry :timer)))
              (cancel-timer timer))
            (setf (plist-get retry :tick) (buffer-chars-modified-tick)
                  (plist-get retry :ready) ready
                  (plist-get retry :timer) nil
                  (plist-get retry :ticket) nil)
            (when ready
              ;; The identity of the ticket makes older timers harmless
              (let ((ticket (list (buffer-chars-modified-tick))))
                (setf (plist-get retry :ticket) ticket
                      (plist-get retry :timer)
                      (run-with-timer 0.3 nil #'claude-code-ide-reflow--retry-fire
                                      buffer retry ticket))))))))))

(defun claude-code-ide-reflow--retry-fire (buffer retry ticket)
  "Repaint BUFFER if RETRY is still owed and TICKET is its latest one."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and ticket
                 (eq retry claude-code-ide-reflow--retry)
                 (eq ticket (plist-get retry :ticket)))
        (setf (plist-get retry :timer) nil
              (plist-get retry :ticket) nil)
        (when (and (> (plist-get retry :remaining) 0)
                   (eql (buffer-chars-modified-tick) (plist-get retry :tick))
                   (claude-code-ide-reflow--retry-ready-p))
          (when-let* ((size (claude-code-ide-reflow--target-size))
                      ;; The CLI's own repaint after a failed one changes the
                      ;; terminal, but not the records that were missing
                      ((not (claude-code-ide-reflow--verdict-stands-p
                             (plist-get retry :verdict) (cdr size)))))
            (cl-decf (plist-get retry :remaining))
            (claude-code-ide-reflow--start (car size) (cdr size) t)))))))

;;; Resizes and input

(defun claude-code-ide-reflow--settled (buffer)
  "Give the terminal of BUFFER the size of its windows, which has settled.
A new width repaints its conversation."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq claude-code-ide-reflow--timer nil)
      (when-let* (((and ghostel--term ghostel--process (ghostel--terminal-live-p)))
                  (size (claude-code-ide-reflow--target-size))
                  (rows (car size))
                  (cols (cdr size)))
        (cond (claude-code-ide-reflow--state
               (setf (plist-get claude-code-ide-reflow--state :target) (cons rows cols))
               (unless (eql cols (plist-get claude-code-ide-reflow--state :cols))
                 (claude-code-ide-reflow--cancel 'superseded)))
              ((and (eql rows ghostel--term-rows) (eql cols ghostel--term-cols)))
              ((and claude-code-ide-reflow-mode
                    (not (eql cols ghostel--term-cols)))
               (claude-code-ide-reflow--start rows cols))
              (t (claude-code-ide-reflow--apply-size rows cols)))))))

(defun claude-code-ide-reflow--resize (size)
  "Give the terminal SIZE, (COLS . ROWS), which its windows ask for.
Ghostel calls this instead of resizing the terminal.  A new width waits
until the windows settle; `claude-code-ide-reflow--rows' and
`claude-code-ide-reflow--cols' may keep the terminal larger."
  (let ((rows (cdr size))
        (cols (claude-code-ide-reflow--cols (car size))))
    (cond
     ((or claude-code-ide-reflow--state
          claude-code-ide-reflow--timer
          (and (not (eql cols ghostel--term-cols))
               (not (ghostel--alt-screen-p ghostel--term))))
      (claude-code-ide-reflow--stop-timer)
      (setq claude-code-ide-reflow--timer
            (run-with-timer 0.15 nil #'claude-code-ide-reflow--settled (current-buffer))))
     ((and (eql rows ghostel--term-rows) (eql cols ghostel--term-cols)))
     ((/= (claude-code-ide-reflow--rows rows) rows))
     (t (claude-code-ide-reflow--apply-size rows cols)))))

(defun claude-code-ide-reflow--before-input (&rest _)
  "Give the terminal its normal size back before input reaches the CLI."
  (claude-code-ide-reflow--cancel 'input)
  (when-let* ((timer (plist-get claude-code-ide-reflow--retry :timer)))
    (cancel-timer timer)
    (setf (plist-get claude-code-ide-reflow--retry :timer) nil
          (plist-get claude-code-ide-reflow--retry :ticket) nil)))

(defun claude-code-ide-reflow--stop ()
  "Cancel the timers and the repaint of this terminal."
  (claude-code-ide-reflow--stop-timer)
  (claude-code-ide-reflow--cancel 'stopped)
  (claude-code-ide-reflow--forget-retry))

(defun claude-code-ide-reflow--on-kill ()
  "Leave nothing of this terminal behind, which is being killed."
  (claude-code-ide-reflow--stop)
  (claude-code-ide-reflow--uninstall))

;;; Mode and commands

(define-minor-mode claude-code-ide-reflow-mode
  "Repaint this terminal's conversation when its width changes.
Rows only grow, and `claude-code-ide-reflow-width' may keep the width.
See `claude-code-ide-reflow-terminals', which enables it in new
terminals."
  :lighter nil
  (cond
   ((not claude-code-ide-reflow-mode)
    (claude-code-ide-reflow--stop)
    (claude-code-ide-reflow--uninstall))
   ((derived-mode-p 'ghostel-mode)
    (claude-code-ide-reflow--install))
   (t
    (setq claude-code-ide-reflow-mode nil)
    (user-error "Not a Ghostel terminal"))))

;; New terminals enable the mode themselves.  A buffer that stands in for a
;; terminal would refuse it, which ends the restoration of all buffers.
(add-to-list 'desktop-minor-mode-handlers '(claude-code-ide-reflow-mode . ignore))

(defun claude-code-ide-reflow-setup-terminal ()
  "Reflow this new terminal if `claude-code-ide-reflow-terminals' says so."
  (when (and claude-code-ide-reflow-terminals
             (derived-mode-p 'ghostel-mode)
             (boundp 'ghostel--resize-function))
    (claude-code-ide-reflow-mode 1)
    (claude-code-ide-reflow--fix-width)))

;;;###autoload
(defun claude-code-ide-reflow-buffer ()
  "Repaint the whole conversation of this terminal at its present size.
It needs a terminal of the ghostel backend."
  (interactive)
  (unless (and (derived-mode-p 'ghostel-mode) ghostel--term)
    (user-error "Not a Ghostel terminal"))
  (let ((outcome (claude-code-ide-reflow--start ghostel--term-rows ghostel--term-cols)))
    (message "%s" (pcase outcome
                    ('pending "Claude reflow started; history remains visible while it repaints")
                    ('nil "No scrollback to re-render")
                    (_ (format "Claude reflow skipped (%s); history preserved" outcome))))))

(defun claude-code-ide-reflow-set-width (cols)
  "Give this terminal COLS columns, and keep them whatever its windows.
A conversation that fits is repainted.  A terminal that no window shows
takes the width once one does."
  (unless (and claude-code-ide-reflow-mode ghostel--term)
    (user-error "Not a reflowing Claude terminal"))
  (setq claude-code-ide-reflow--width (max 1 cols))
  (claude-code-ide-reflow--settled (current-buffer)))

;;;###autoload
(defun claude-code-ide-reflow-fit-width (&optional window)
  "Give the terminal that WINDOW shows the width of WINDOW, and keep it.
WINDOW defaults to the selected window.  A conversation that fits is
repainted.  See `claude-code-ide-reflow-width'.  The terminal may run in
another Emacs: see `claude-code-ide-reflow-fit-width-functions'."
  (interactive)
  (let ((window (or window (selected-window))))
    (with-current-buffer (window-buffer window)
      (cond
       ((and claude-code-ide-reflow-mode ghostel--term)
        (claude-code-ide-reflow-set-width
         (car (window-adjust-process-window-size-smallest ghostel--process (list window))))
        (message "Claude terminal width: %d columns" claude-code-ide-reflow--width))
       ((run-hook-with-args-until-success
         'claude-code-ide-reflow-fit-width-functions window))
       (t (user-error "Not a reflowing Claude terminal"))))))

(provide 'claude-code-ide-reflow)

;;; claude-code-ide-reflow.el ends here
