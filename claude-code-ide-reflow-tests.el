;;; claude-code-ide-reflow-tests.el --- Tests for the reflow  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Valentin Leon <valentin@leon.click>

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Test suite for claude-code-ide-reflow.el using ERT
;;
;; Run tests with:
;;   `emacs -batch -L . -l ert -l claude-code-ide-reflow-tests.el -f ert-run-tests-batch-and-exit'
;;
;; They run apart from claude-code-ide-tests.el, which replaces ghostel by
;; a mock: most of these need the real one on the load path, and are
;; skipped without it.  Its native module, if the environment variable
;; GHOSTEL_MODULE_DIR says where it is, runs two more.  No test starts the
;; CLI: a model of its screen answers the resizes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'claude-code-ide-reflow)

(defvar ghostel--cursor-char-pos)
(defvar ghostel--cursor-pos)
(defvar ghostel--given-size)
(defvar ghostel--resize-function)
(defvar ghostel--term)
(defvar ghostel--term-cols)
(defvar ghostel--term-rows)
(defvar ghostel-inhibit-redraw-functions)
(defvar ghostel-module-auto-install)
(defvar ghostel-module-directory)
(defvar native-comp-jit-compilation)

(declare-function ghostel--adjust-size "ext:ghostel" (window &optional force))
(declare-function ghostel--init-buffer "ext:ghostel" (buffer &optional rows cols no-process))
(declare-function ghostel--redraw "ext:ghostel-module" (term &optional full force-sync))
(declare-function ghostel--write-vt "ext:ghostel-module" (term bytes))
(declare-function ghostel-terminal-size "ext:ghostel" ())

(setq native-comp-jit-compilation nil
      ghostel-module-auto-install nil
      ghostel-module-directory (getenv "GHOSTEL_MODULE_DIR"))
(require 'ghostel nil t)

(defvar claude-code-ide-reflow-tests--log nil
  "Details of the repaints reported in the current test, newest first.")

(dolist (symbol claude-code-ide-reflow--stage-variables)
  (unless (boundp symbol)
    (set symbol nil)))

(defun claude-code-ide-reflow-tests--lines (text)
  "Return the rows of TEXT."
  (split-string (string-remove-suffix "\n" text) "\n" nil))

(defun claude-code-ide-reflow-tests--grid (lines rows)
  "Return the text of a screen with LINES, filled up to ROWS."
  (concat (mapconcat #'identity (append lines (make-list (max 0 (- rows (length lines))) "")) "\n") "\n"))

(defmacro claude-code-ide-reflow-tests--with-terminal (&rest body)
  "Run BODY in a terminal whose screen and CLI are a model.
BODY sees `source', its buffer, and `model', a plist: :rows, :cols,
:history and :grid are the size, the scrollback and the screen; :paint is
the text the CLI repaints next, :alt the alternate screen and :sync an
open synchronized frame.  `clock' is the time, `window-size' what the
windows ask for, `scheduled' and `canceled' hold the timers, and `writes'
the control sequences, newest first."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (featurep 'ghostel))
     (let* ((model (list :rows 4 :cols 75 :cursor 1 :history "oldest heading\nsecond heading\n"
                         :grid (concat "last visible reply\n────────\n>" (string #xa0) " \nfooter\n")))
            (clock 10.0) (window-size nil) (scheduled nil) (canceled nil) (writes nil)
            (claude-code-ide-reflow-tests--log nil)
            (source (generate-new-buffer " *reflow test source*")))
       (unwind-protect
           (cl-labels
               ((render (_term &rest _)
                  (when-let* ((paint (plist-get model :paint)))
                    (setf (plist-get model :grid)
                          (claude-code-ide-reflow-tests--grid (claude-code-ide-reflow-tests--lines paint) (plist-get model :rows))
                          (plist-get model :cursor) (1- (length (claude-code-ide-reflow-tests--lines paint)))
                          (plist-get model :paint) nil))
                  (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                    (erase-buffer)
                    (insert (plist-get model :history) (plist-get model :grid)))
                  (setq ghostel--term-rows (plist-get model :rows)
                        ghostel--term-cols (plist-get model :cols)
                        ghostel--cursor-pos (cons 0 (plist-get model :cursor))
                        ghostel--cursor-char-pos (point-max))
                  t)
                (resize (_term rows cols &rest _)
                  (let* ((lines (claude-code-ide-reflow-tests--lines (plist-get model :grid)))
                         (used (max rows (1+ (plist-get model :cursor)))))
                    (when (and (> (length lines) used) (cl-every #'string-empty-p (nthcdr used lines)))
                      (setq lines (seq-take lines used)))
                    (when (> (length lines) rows)
                      (let ((excess (- (length lines) rows)))
                        (setf (plist-get model :history)
                              (concat (plist-get model :history)
                                      (mapconcat #'identity (seq-take lines excess) "\n") "\n"))
                        (setq lines (nthcdr excess lines))))
                    (setf (plist-get model :grid) (claude-code-ide-reflow-tests--grid lines rows)
                          (plist-get model :rows) rows (plist-get model :cols) cols
                          (plist-get model :cursor) (min (plist-get model :cursor) (1- rows)))))
                (write-vt (_term text)
                  (push text writes)
                  (cond
                   ((equal text "\e[3J") (setf (plist-get model :history) ""))
                   ((equal text "\e[H\e[J")
                    (setf (plist-get model :grid) (make-string (plist-get model :rows) ?\n)
                          (plist-get model :cursor) 0))
                   ((string-match-p "\n" text)
                    (setf (plist-get model :history)
                          (concat (plist-get model :history) (plist-get model :grid))
                          (plist-get model :grid) (make-string (plist-get model :rows) ?\n)))
                   ((or (string-match-p "¤" text) (string-match-p "\\[2K" text))
                    (let ((lines (claude-code-ide-reflow-tests--lines (plist-get model :grid))))
                      (setf (car (last lines)) (if (string-match-p "¤" text) "¤" ""))
                      (setf (plist-get model :grid) (claude-code-ide-reflow-tests--grid lines (plist-get model :rows)))))
                   ((equal text "\e[A") (cl-decf (plist-get model :cursor)))
                   ((equal text "\e[B") (cl-incf (plist-get model :cursor)))))
                (publish (state)
                  (let ((text (with-current-buffer (plist-get state :stage) (buffer-string))))
                    (let ((inhibit-read-only t)) (erase-buffer) (insert text))
                    (setq ghostel--term-rows (plist-get model :rows)
                          ghostel--term-cols (plist-get model :cols)))))
             (cl-letf (((symbol-function 'float-time) (lambda (&rest _) clock))
                       ((symbol-function 'run-with-timer)
                        (lambda (delay repeat function &rest args)
                          (let ((timer (list delay repeat function args))) (push timer scheduled) timer)))
                       ((symbol-function 'cancel-timer) (lambda (timer) (push timer canceled)))
                       ((symbol-function 'accept-process-output) (lambda (&rest _) (ert-fail "Blocking process wait")))
                       ((symbol-function 'sit-for) (lambda (&rest _) (ert-fail "Blocking redisplay wait")))
                       ((symbol-function 'ghostel--terminal-live-p) (lambda () t))
                       ((symbol-function 'ghostel--alt-screen-p) (lambda (_) (plist-get model :alt)))
                       ((symbol-function 'ghostel--mode-enabled) (lambda (&rest _) (plist-get model :sync)))
                       ((symbol-function 'ghostel--get-render-window) (lambda (_) (selected-window)))
                       ((symbol-function 'ghostel--anchored-windows) (lambda (&rest _) nil))
                       ((symbol-function 'default-font-width) (lambda () 1))
                       ((symbol-function 'ghostel--cell-height) (lambda () 1))
                       ((symbol-function 'ghostel--cell-pixel-scale) (lambda () 1))
                       ((symbol-function 'ghostel--redraw) #'render)
                       ((symbol-function 'ghostel--set-size) #'resize)
                       ((symbol-function 'ghostel--set-size-with-cell-dims) #'resize)
                       ((symbol-function 'ghostel--write-vt) #'write-vt)
                       ((symbol-function 'ghostel--redraw-now) (lambda (buffer &rest _) (with-current-buffer buffer (render nil))))
                       ((symbol-function 'claude-code-ide-reflow--publish) #'publish)
                       ((symbol-function 'claude-code-ide-reflow--window-size) (lambda () window-size))
                       ((symbol-function 'claude-code-ide-reflow--log)
                        (lambda (_started details) (push details claude-code-ide-reflow-tests--log))))
               (unwind-protect
                   (with-current-buffer source
                     (setq major-mode 'ghostel-mode)
                     (setq-local ghostel--term 'fake-terminal ghostel--process 'fake-process
                                 ghostel--input-mode 'semi-char ghostel--redraw-timer nil)
                     (render nil)
                     ,@body)
                 (with-current-buffer source (claude-code-ide-reflow-mode -1)))))
         (when (buffer-live-p source)
           (kill-buffer source))))))

(defconst claude-code-ide-reflow-tests--table-narrow
  (concat "  Release checks, part by part.\n"
          "  ┌─────────┬──────────┬──────────┐\n"
          "  │ Part    │ Checked  │ Result   │\n"
          "  ├─────────┼──────────┼──────────┤\n"
          "  │ Import  │ nightly  │ failed   │\n"
          "  │ wizard  │ job      │ twice    │\n"
          "  ├─────────┼──────────┼──────────┤\n"
          "  │ Manual  │          │ never    │\n"
          "  │         │          │ built    │\n"
          "  └─────────┴──────────┴──────────┘\n")
  "A table as the CLI draws it in a narrow terminal.")

(defconst claude-code-ide-reflow-tests--table-wide
  (concat "  Release checks, part by part.\n"
          "  ┌───────────────┬─────────────┬──────────────┐\n"
          "  │ Part          │ Checked     │ Result       │\n"
          "  ├───────────────┼─────────────┼──────────────┤\n"
          "  │ Import wizard │ nightly job │ failed twice │\n"
          "  ├───────────────┼─────────────┼──────────────┤\n"
          "  │ Manual        │             │ never built  │\n"
          "  └───────────────┴─────────────┴──────────────┘\n")
  "The same table in a wider terminal.")

(defconst claude-code-ide-reflow-tests--picker
  (concat "──────────────────────────────────────────────────────\n"
          "←  [ ] File names [ ] Checks [ ] Release √ Submit →\n\n"
          "│ How should the tool name its files?\n\n"
          "> 1. After the version (Recommended)\n"
          "     One file for each release.\n"
          "  2. After the date\n"
          "     One file for each day.\n"
          "──────────────────────────────────────────────────────\n"
          "  3. Chat about this\n\n"
          "Enter to select · Tab/Arrow keys to navigate · Esc to cancel\n")
  "A question of the CLI, taller than a small screen.")

(defun claude-code-ide-reflow-tests--records (text)
  "Return the records of TEXT."
  (with-temp-buffer
    (insert text)
    (claude-code-ide-reflow--records (point-min) (point-max))))

(ert-deftest claude-code-ide-reflow-test-reflow-is-nonblocking-and-hidden ()
  "A repaint starts at once, and changes nothing the user sees."
  (claude-code-ide-reflow-tests--with-terminal
   (let ((before (buffer-string)))
     (should (eq (claude-code-ide-reflow--start 4 80) 'pending))
     (should (equal (buffer-string) before))
     (should (= ghostel--term-rows 4))
     (should (= ghostel--term-cols 75))
     (should (= (plist-get model :rows) 2048))
     (should scheduled)
     (should (eq (cadr (nth 3 (car scheduled))) claude-code-ide-reflow--state))
     (should (claude-code-ide-reflow--defer-redraw source))
     (should-not (get-buffer-window (plist-get claude-code-ide-reflow--state :stage) t)))))

(ert-deftest claude-code-ide-reflow-test-question-boundary-outside-live-grid ()
  "A question taller than the screen is found by its footer."
  (with-temp-buffer
    (setq-local ghostel--term-rows 4)
    (insert "oldest reply\n" claude-code-ide-reflow-tests--table-narrow claude-code-ide-reflow-tests--picker)
    (should (equal (claude-code-ide-reflow--history)
                   (claude-code-ide-reflow-tests--records
                    (concat "oldest reply\n" claude-code-ide-reflow-tests--table-narrow))))))

(ert-deftest claude-code-ide-reflow-test-input-boundary-requires-a-fence ()
  "The conversation ends at an input box, not at a quote."
  (dolist (caret (list "❯ " "> " (concat ">" (string #xa0))))
    ;; The CLI writes the title of a named conversation in the rule above
    (dolist (rule '("────────" "──────── A title: 1-2 words ─"))
      (with-temp-buffer
        (setq-local ghostel--term-rows 20)
        (insert "oldest reply\n✶ Thinking… (10s · ↓ 42 tokens)\n  ⎿  Tip: transient\n\n"
                rule "\n" caret "\n────────\nfooter\n")
        (should (equal (claude-code-ide-reflow--history) '("oldestreply"))))))
  (with-temp-buffer
    (setq-local ghostel--term-rows 20)
    (insert "quoted output\n> not an input box\n")
    (should-not (claude-code-ide-reflow--history))
    (insert "--- a/file ---\n> not an input box\n")
    (should-not (claude-code-ide-reflow--history))))

(ert-deftest claude-code-ide-reflow-test-tables-compare-cells-across-widths ()
  "A table has the same records at any width, unless a cell changed."
  (should (equal (claude-code-ide-reflow-tests--records claude-code-ide-reflow-tests--table-narrow)
                 (claude-code-ide-reflow-tests--records claude-code-ide-reflow-tests--table-wide)))
  (dolist (change '(("nightly job" . "nightly run") ("never built" . "") ("Import wizard" . "Manual")))
    (should-not (equal (claude-code-ide-reflow-tests--records claude-code-ide-reflow-tests--table-narrow)
                       (claude-code-ide-reflow-tests--records
                        (string-replace (car change) (cdr change) claude-code-ide-reflow-tests--table-wide))))))

(ert-deftest claude-code-ide-reflow-test-incomplete-tables-stay-literal ()
  "A table without its end is compared as plain rows."
  (let* ((text (string-replace "└─────────┴──────────┴──────────┘" "" claude-code-ide-reflow-tests--table-narrow))
         (records (claude-code-ide-reflow-tests--records text)))
    (should (seq-some (lambda (row) (string-prefix-p "┌" row)) records))
    (should-not (seq-some (lambda (row) (string-prefix-p "\x1e" row)) records))))

(ert-deftest claude-code-ide-reflow-test-picker-resize-clears-only-covered-transcript ()
  "The scrollback is cleared only when the repaint holds all of it."
  (dolist (drop-oldest '(nil t))
    (claude-code-ide-reflow-tests--with-terminal
     (setf (plist-get model :rows) 20 (plist-get model :cols) 74
           (plist-get model :grid) (concat claude-code-ide-reflow-tests--table-narrow claude-code-ide-reflow-tests--picker))
     (render nil)
     (should (eq (claude-code-ide-reflow--start 62 114) 'pending))
     (setf (plist-get model :paint)
           (concat (if drop-oldest "second heading\n" "oldest heading\nsecond heading\n")
                   claude-code-ide-reflow-tests--table-wide claude-code-ide-reflow-tests--picker))
     (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
     (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome)
                 (if drop-oldest 'unverified 'repainted)))
     (should (eq (and (member "\e[3J" writes) t) (not drop-oldest)))
     (should (string-match-p "oldest heading" (buffer-string)))
     (should (= ghostel--term-rows 62))
     (should (= ghostel--term-cols 114)))))

(ert-deftest claude-code-ide-reflow-test-coverage-does-not-deduplicate-real-repetitions ()
  "A reply that occurs twice has to be repainted twice."
  (with-temp-buffer
    (setq-local ghostel--term-rows 2048)
    (insert "repeated reply\n")
    (let ((state (list :stage (current-buffer) :history '("repeatedreply" "repeatedreply") :unmatched-record nil)))
      (should-not (claude-code-ide-reflow--complete-p state))
      (should (= (plist-get state :unmatched-record) 2)))))

(ert-deftest claude-code-ide-reflow-test-deferred-repaint-at-unchanged-width ()
  "A repaint that could not start is done once the input shows."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (setf (plist-get model :grid) "loading UI\n\n\n\n")
   (render nil)
   (should (eq (claude-code-ide-reflow--start 4 80) 'not-ready))
   (should claude-code-ide-reflow--retry)
   (should-not scheduled)
   (setf (plist-get model :grid) (concat "last visible reply\n────────\n>" (string #xa0) " \nfooter\n"))
   (render nil)
   (claude-code-ide-reflow--retry-after-redraw source)
   (let ((timer (plist-get claude-code-ide-reflow--retry :timer)))
     (should timer)
     (claude-code-ide-reflow--retry-after-redraw source)
     (should (eq timer (plist-get claude-code-ide-reflow--retry :timer))))
   (setq window-size '(4 . 80))
   (claude-code-ide-reflow--retry-fire source claude-code-ide-reflow--retry
                                       (plist-get claude-code-ide-reflow--retry :ticket))
   (should claude-code-ide-reflow--state)
   (should (= (plist-get claude-code-ide-reflow--retry :remaining) 2))
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should-not claude-code-ide-reflow--retry)))

(ert-deftest claude-code-ide-reflow-test-retry-budget-and-stale-callbacks ()
  "A request is tried again three times, by its own timers only."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (claude-code-ide-reflow--owe-retry 'unverified)
   (setq window-size '(4 . 80))
   (let ((retry claude-code-ide-reflow--retry) (attempts 0))
     (cl-letf (((symbol-function 'claude-code-ide-reflow--start)
                (lambda (_rows _cols retrying)
                  (should retrying)
                  (cl-incf attempts)
                  (claude-code-ide-reflow--owe-retry 'unverified))))
       (dotimes (_ 5)
         (render nil)
         (claude-code-ide-reflow--retry-after-redraw source)
         (claude-code-ide-reflow--retry-fire source retry (plist-get retry :ticket)))
       (should (= attempts 3))
       (should-not (plist-get retry :timer))
       (claude-code-ide-reflow--forget-retry)
       (claude-code-ide-reflow--owe-retry 'unverified)
       (claude-code-ide-reflow--retry-fire source retry '(stale-ticket))
       (should (= attempts 3)))
     (claude-code-ide-reflow-mode -1)
     (should-not claude-code-ide-reflow--retry))))

(ert-deftest claude-code-ide-reflow-test-unverified-verdict-waits-for-transcript-change ()
  "An incomplete repaint is not repeated while its records are the same."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (setf (plist-get model :history) "oldest heading\nstale stamp\nsecond heading\n")
   (render nil)
   (should (eq (claude-code-ide-reflow--start 4 80) 'pending))
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'unverified))
   (should (= (plist-get (car claude-code-ide-reflow-tests--log) :unmatched-record) 2))
   (let ((retry claude-code-ide-reflow--retry))
     (setq window-size '(4 . 80))
     ;; Claude repaints its input box once the transaction restored the size.
     (setf (plist-get model :grid) (concat "last visible reply\n────────\n>" (string #xa0) " \nfooter\n"))
     (render nil)
     (claude-code-ide-reflow--retry-after-redraw source)
     (should (plist-get retry :ticket))
     (claude-code-ide-reflow--retry-fire source retry (plist-get retry :ticket))
     (should-not claude-code-ide-reflow--state)
     (should (= (plist-get retry :remaining) 3))
     (should (eq retry claude-code-ide-reflow--retry))
     (should (equal (seq-take (plist-get retry :verdict) 2) '(80 2)))
     (setf (plist-get model :history)
           (string-replace "oldest heading" "oldest heading, edited" (plist-get model :history)))
     (render nil)
     (claude-code-ide-reflow--retry-after-redraw source)
     (claude-code-ide-reflow--retry-fire source retry (plist-get retry :ticket))
     (should claude-code-ide-reflow--state)
     (should (= (plist-get retry :remaining) 2)))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-copy-mode-exit-retries-without-new-output ()
  "Leaving copy mode is enough for the repaint that is owed."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (setq ghostel--input-mode 'copy)
   (claude-code-ide-reflow--owe-retry 'read-only-mode)
   (claude-code-ide-reflow--retry-after-redraw source)
   (should-not scheduled)
   (setq ghostel--input-mode 'semi-char)
   (claude-code-ide-reflow--retry-after-redraw source)
   (let ((timer (plist-get claude-code-ide-reflow--retry :timer)))
     (should timer)
     (claude-code-ide-reflow--before-input)
     (should (memq timer canceled))
     (should-not (plist-get claude-code-ide-reflow--retry :timer)))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-old-picker-footer-does-not-hide-new-replies ()
  "A question answered long ago does not end the conversation."
  (with-temp-buffer
    (setq-local ghostel--term-rows 2048)
    (insert "older reply\n" claude-code-ide-reflow-tests--picker
            "newer reply\n────────\n> new prompt\n────────\n")
    (should (member "newerreply" (claude-code-ide-reflow--history)))))

(ert-deftest claude-code-ide-reflow-test-rescheduled-and-input-canceled-tickets-are-inert ()
  "Newer output and input make the timers before them harmless."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (claude-code-ide-reflow--owe-retry 'unverified)
   (setq window-size '(4 . 80))
   (render nil)
   (claude-code-ide-reflow--retry-after-redraw source)
   (let* ((retry claude-code-ide-reflow--retry) (old (plist-get retry :ticket)))
     (render nil)
     (claude-code-ide-reflow--retry-after-redraw source)
     (let ((new (plist-get retry :ticket)))
       (should-not (eq old new))
       (claude-code-ide-reflow--retry-fire source retry old)
       (should-not claude-code-ide-reflow--state)
       (should (eq new (plist-get retry :ticket)))
       (claude-code-ide-reflow--before-input)
       (claude-code-ide-reflow--retry-fire source retry new)
       (should-not claude-code-ide-reflow--state)))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-reflow-rejects-partial-history-with-blank-tail ()
  "Blank rows at the end do not prove that a repaint is complete."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (let ((state claude-code-ide-reflow--state))
     (setf (plist-get model :paint) "second heading\nlast visible reply\n")
     (claude-code-ide-reflow--poll source state)
     (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'unverified))
     (should-not (member "\e[3J" writes))
     (should (string-match-p "oldest heading" (buffer-string)))
     (should (string-match-p "last visible reply" (buffer-string)))
     (should-not claude-code-ide-reflow--state)
     (should-not (buffer-live-p (plist-get state :stage))))))

(ert-deftest claude-code-ide-reflow-test-reflow-checks-the-old-visible-reply-too ()
  "What was on the screen has to be repainted as well."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "oldest heading\nsecond heading\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'unverified))
   (should (string-match-p "last visible reply" (buffer-string)))
   (should-not (member "\e[3J" writes))))

(ert-deftest claude-code-ide-reflow-test-completeness-check-has-no-regexp-size-limit ()
  "A record of 100,000 characters is found."
  (with-temp-buffer
    (setq-local ghostel--term-rows 2048)
    (let* ((history (make-string 100000 ?x))
           (state (list :stage (current-buffer) :history (list history))))
      (insert history (make-string 2048 ?\n))
      (should (claude-code-ide-reflow--complete-p state))
      (setf (plist-get state :history) (list (concat history "missing")))
      (should-not (claude-code-ide-reflow--complete-p state)))))

(ert-deftest claude-code-ide-reflow-test-publish-keeps-markers-in-unchanged-text ()
  "Markers outside the text that changed stay on their characters."
  (with-temp-buffer
    (let ((stage (generate-new-buffer " *replacement test*"))
          (prefix (make-string 100000 ?p)))
      (unwind-protect
          (progn
            (insert prefix "old body\ntail")
            (let ((before (copy-marker 50000)) (after (copy-marker (- (point-max) 3))))
              (with-current-buffer stage (insert prefix "new longer body\ntail"))
              (claude-code-ide-reflow--replace-with-stage stage)
              (should (= (marker-position before) 50000))
              (should (equal (buffer-substring-no-properties after (point-max)) "ail"))
              (should (string-suffix-p "new longer body\ntail" (buffer-string)))))
        (kill-buffer stage)))))

(ert-deftest claude-code-ide-reflow-test-reflow-clears-only-verified-history ()
  "A complete repaint replaces the scrollback, once."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'repainted))
   (should (equal (seq-filter (lambda (text) (equal text "\e[3J")) writes) '("\e[3J")))
   (should (= ghostel--term-rows 4))
   (should (= ghostel--term-cols 80))
   (should (string-match-p "oldest heading" (buffer-string)))))

(ert-deftest claude-code-ide-reflow-test-repaint-can-insert-rows-without-invalidating-history ()
  "A repaint may hold more than the old conversation."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'repainted))
   (should (member "\e[3J" writes))))

(ert-deftest claude-code-ide-reflow-test-reordered-history-is-not-a-complete-repaint ()
  "The old records have to come in their order."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "second heading\noldest heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'unverified))
   (should-not (member "\e[3J" writes))))

(ert-deftest claude-code-ide-reflow-test-reflow-hard-deadline-even-during-sync-output ()
  "A repaint ends at its deadline, whatever the CLI does."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :sync) t)
   (setq clock 13.01)
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'timeout))
   (should (= (plist-get model :rows) 4))
   (should-not claude-code-ide-reflow--state)
   (should-not (member "\e[3J" writes))))

(ert-deftest claude-code-ide-reflow-test-input-cancels-before-the-first-poll ()
  "Input finds the terminal at its normal size."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (claude-code-ide-reflow--before-input)
   (should (= (plist-get model :rows) 4))
   (should-not claude-code-ide-reflow--state)
   (should-not (member "\e[3J" writes))
   (should (string-match-p "last visible reply" (buffer-string)))))

(ert-deftest claude-code-ide-reflow-test-manual-request-installs-and-removes-display-guards ()
  "Without the mode, a terminal is taken over for one repaint."
  (claude-code-ide-reflow-tests--with-terminal
   (should-not claude-code-ide-reflow-mode)
   (claude-code-ide-reflow--start 4 80)
   (should (memq #'claude-code-ide-reflow--defer-redraw ghostel-inhibit-redraw-functions))
   (should (eq ghostel--resize-function #'claude-code-ide-reflow--resize))
   (claude-code-ide-reflow--cancel 'stopped)
   (should-not (memq #'claude-code-ide-reflow--defer-redraw ghostel-inhibit-redraw-functions))
   (should-not ghostel--resize-function)))

(ert-deftest claude-code-ide-reflow-test-ghostel-hands-window-resizes-to-the-reflow ()
  "Ghostel leaves the resizes to the mode, which waits with a new width."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (should (eq ghostel--resize-function #'claude-code-ide-reflow--resize))
   (let ((desired '(75 . 6)))
     (cl-letf (((symbol-function 'window-buffer) (lambda (&optional _) source))
               ((symbol-function 'window-old-body-pixel-height) #'ignore)
               ((symbol-function 'ghostel--window-anchored-p) #'ignore)
               ((symbol-function 'ghostel-window-size) (lambda () desired)))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-rows 6))
       (should-not claude-code-ide-reflow--timer)
       (setq desired '(80 . 6))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-cols 75))
       (should (eq (nth 2 claude-code-ide-reflow--timer) #'claude-code-ide-reflow--settled))))
   (claude-code-ide-reflow-mode -1)
   (should-not ghostel--resize-function)))

(ert-deftest claude-code-ide-reflow-test-shorter-window-keeps-primary-rows ()
  "Rows grow with the window, and shrink only on the alternate screen."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (let ((desired '(75 . 6)) (resizes 0))
     (cl-letf* ((resize-function (symbol-function 'ghostel--set-size-with-cell-dims))
                ((symbol-function 'ghostel--set-size-with-cell-dims)
                 (lambda (&rest args) (cl-incf resizes) (apply resize-function args)))
                ((symbol-function 'window-buffer) (lambda (&optional _) source))
                ((symbol-function 'window-old-body-pixel-height) #'ignore)
                ((symbol-function 'ghostel--window-anchored-p) #'ignore)
                ((symbol-function 'ghostel-window-size) (lambda () desired)))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-rows 6))
       (should (= resizes 1))
       (setq desired '(75 . 3))
       (ghostel--adjust-size 'fake-window)
       (ghostel--adjust-size 'fake-window t)
       (should (= ghostel--term-rows 6))
       (should (= resizes 1))
       (should-not claude-code-ide-reflow--timer)
       (setq desired '(75 . 6))
       (ghostel--adjust-size 'fake-window t)
       (should (= resizes 1))
       (setq desired '(75 . 8))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-rows 8))
       (setf (plist-get model :alt) t)
       (setq desired '(75 . 3))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-rows 3))))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-width-change-keeps-taller-rows ()
  "A new width keeps the rows of a terminal taller than its window."
  (claude-code-ide-reflow-tests--with-terminal
   (setf (plist-get model :rows) 6)
   (render nil)
   (setq window-size '(3 . 80))
   (should (equal (claude-code-ide-reflow--target-size) '(6 . 80)))
   (claude-code-ide-reflow--settled source)
   (should (= ghostel--term-rows 6))
   (should (= ghostel--term-cols 80))
   (claude-code-ide-reflow-mode 1)
   (setq window-size '(3 . 70))
   (claude-code-ide-reflow--settled source)
   (should (equal (plist-get claude-code-ide-reflow--state :target) '(6 . 70)))
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'repainted))
   (should (= ghostel--term-rows 6))
   (should (= ghostel--term-cols 70))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-fixed-width-ignores-window-columns ()
  "A terminal with a fixed width follows only the rows of its windows."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (setq-local claude-code-ide-reflow--width 75)
   (let ((desired '(40 . 6)))
     (cl-letf (((symbol-function 'window-buffer) (lambda (&optional _) source))
               ((symbol-function 'window-old-body-pixel-height) #'ignore)
               ((symbol-function 'ghostel--window-anchored-p) #'ignore)
               ((symbol-function 'ghostel-window-size) (lambda () desired)))
       (ghostel--adjust-size 'fake-window)
       (should (= ghostel--term-cols 75))
       (should (= ghostel--term-rows 6))
       (should-not claude-code-ide-reflow--timer)))
   (setq window-size '(3 . 90))
   (should (equal (claude-code-ide-reflow--target-size) '(6 . 75)))
   (claude-code-ide-reflow--settled source)
   (should (= ghostel--term-cols 75))
   (should-not claude-code-ide-reflow--state)
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-fit-width-takes-the-window-width ()
  "The command repaints at the window's width, which then stays."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (setq-local claude-code-ide-reflow--width 75)
   (setq window-size '(4 . 120))
   (cl-letf (((symbol-function 'window-buffer) (lambda (&optional _) source))
             ((symbol-function 'window-adjust-process-window-size-smallest)
              (lambda (_process windows) (should (equal windows '(fake-window))) '(60 . 4))))
     (claude-code-ide-reflow-fit-width 'fake-window))
   (should (= claude-code-ide-reflow--width 60))
   (should (equal (plist-get claude-code-ide-reflow--state :target) '(4 . 60)))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-set-width-stays ()
  "A width that is set repaints the terminal, now or once a window shows it."
  (claude-code-ide-reflow-tests--with-terminal
   (should-error (claude-code-ide-reflow-set-width 60) :type 'user-error)
   (claude-code-ide-reflow-mode 1)
   (setq window-size nil)
   (claude-code-ide-reflow-set-width 60)
   (should (= claude-code-ide-reflow--width 60))
   (should (= ghostel--term-cols 75))
   (setq window-size '(4 . 120))
   (claude-code-ide-reflow--settled source)
   (should (equal (plist-get claude-code-ide-reflow--state :target) '(4 . 60)))
   (claude-code-ide-reflow-set-width 90)
   (should (= claude-code-ide-reflow--width 90))
   (claude-code-ide-reflow-mode -1)))

(ert-deftest claude-code-ide-reflow-test-fit-width-of-another-emacs ()
  "The command leaves a terminal that runs elsewhere to the hook."
  (let* ((calls nil)
         (answer t)
         (claude-code-ide-reflow-fit-width-functions
          (list (lambda (window)
                  (push (cons window (current-buffer)) calls)
                  answer))))
    (with-temp-buffer
      (let ((buffer (current-buffer)))
        (cl-letf (((symbol-function 'window-buffer) (lambda (&optional _) buffer)))
          (claude-code-ide-reflow-fit-width 'fake-window)
          (should (equal calls (list (cons 'fake-window buffer))))
          (setq answer nil)
          (should-error (claude-code-ide-reflow-fit-width 'fake-window) :type 'user-error))))))

(ert-deftest claude-code-ide-reflow-test-kill-cancels-every-owned-timer ()
  "Killing a terminal leaves no timer and no staging buffer."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (claude-code-ide-reflow--start 4 80)
   (let* ((state claude-code-ide-reflow--state) (poll (plist-get state :poll-timer))
          (debounce (run-with-timer 0.15 nil #'ignore)))
     (setq claude-code-ide-reflow--timer debounce)
     (claude-code-ide-reflow--on-kill)
     (should (memq poll canceled))
     (should (memq debounce canceled))
     (should-not claude-code-ide-reflow--timer)
     (should-not claude-code-ide-reflow--state)
     (should-not (buffer-live-p (plist-get state :stage))))))

(ert-deftest claude-code-ide-reflow-test-newest-size-wins-at-publication ()
  "A size that changed during the repaint supersedes it."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (setq window-size '(5 . 66))
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'superseded))
   (should (= ghostel--term-rows 5))
   (should (= ghostel--term-cols 66))
   (should-not (member "\e[3J" writes))))

(ert-deftest claude-code-ide-reflow-test-stale-poll-cannot-finish-a-new-transaction ()
  "The timer of an older repaint does not touch a newer one."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (let ((old claude-code-ide-reflow--state))
     (claude-code-ide-reflow--cancel 'superseded)
     (setf (plist-get model :grid) (concat "last visible reply\n────────\n>" (string #xa0) " \nfooter\n"))
     (render nil)
     (claude-code-ide-reflow--start 4 82)
     (let ((new claude-code-ide-reflow--state) (count (length writes)))
       (should new)
       (claude-code-ide-reflow--poll source old)
       (should (eq new claude-code-ide-reflow--state))
       (should (length= writes count))))))

(ert-deftest claude-code-ide-reflow-test-oversized-history-is-never-grown ()
  "A conversation beyond the row limit is only resized."
  (claude-code-ide-reflow-tests--with-terminal
   (setf (plist-get model :history) (concat "oldest heading\n" (make-string 3200 ?\n)))
   (render nil)
   (should (eq (claude-code-ide-reflow--start 4 80) 'oversized))
   (should (= (plist-get model :rows) 4))
   (should (>= (count-lines (point-min) (point-max)) 3200))
   (should-not claude-code-ide-reflow--state)
   (should-not scheduled)))

(ert-deftest claude-code-ide-reflow-test-narrowing-row-budget-is-conservative ()
  "The rows a conversation needs are counted at the new width."
  (claude-code-ide-reflow-tests--with-terminal
   (let ((inhibit-read-only t))
     (erase-buffer)
     (dotimes (_ 100) (insert (make-string 40 ?x) "\n")))
   (should (claude-code-ide-reflow--fits-p 75))
   (should-not (claude-code-ide-reflow--fits-p 1))))

(ert-deftest claude-code-ide-reflow-test-mode-disable-disposes-the-transaction ()
  "Turning the mode off ends the repaint and its hooks."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow-mode 1)
   (claude-code-ide-reflow--start 4 80)
   (let ((stage (plist-get claude-code-ide-reflow--state :stage)))
     (claude-code-ide-reflow-mode -1)
     (should-not claude-code-ide-reflow--state)
     (should-not (buffer-live-p stage))
     (should-not (memq #'claude-code-ide-reflow--defer-redraw ghostel-inhibit-redraw-functions))
     (should (= (plist-get model :rows) 4)))))

(ert-deftest claude-code-ide-reflow-test-stage-error-restores-the-normal-size ()
  "An error during a repaint gives the terminal its size back."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (cl-letf (((symbol-function 'claude-code-ide-reflow--render-stage) (lambda (_) (error "Synthetic renderer failure"))))
     (claude-code-ide-reflow--poll source claude-code-ide-reflow--state))
   (should (= (plist-get model :rows) 4))
   (should-not claude-code-ide-reflow--state)
   (should (eq (plist-get (car claude-code-ide-reflow-tests--log) :outcome) 'error))))

(ert-deftest claude-code-ide-reflow-test-publish-moves-markers-in-changed-text ()
  "Markers in the text that changed stay before it, and those after it after it."
  (dolist (case '(("0123old!89" "0123newlonger89" (1 2 3 4 5 5 5 5 14 15 16))
                  ;; Rows only added, and only removed
                  ("0189" "01new89" (1 2 6 7 8))
                  ("01old89" "0189" (1 2 3 3 3 3 4 5))
                  ("same" "same" (1 2 3 4 5))))
    (pcase-let ((`(,old ,new ,positions) case)
                (stage (generate-new-buffer " *replacement test*")))
      (unwind-protect
          (with-temp-buffer
            (insert old)
            (goto-char (point-min))
            (let ((markers (mapcar #'copy-marker (number-sequence (point-min) (point-max)))))
              (with-current-buffer stage
                (insert (propertize new 'face 'bold)))
              (claude-code-ide-reflow--replace-with-stage stage)
              (should (equal (buffer-string) new))
              (should (= (point) (point-min)))
              (should (equal (mapcar #'marker-position markers) positions))))
        (kill-buffer stage)))))

(ert-deftest claude-code-ide-reflow-test-notes-the-size-ghostel-was-given ()
  "`ghostel-terminal-size' tells the new size after a repaint."
  (claude-code-ide-reflow-tests--with-terminal
   (setq ghostel--given-size '(75 . 4))
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "oldest heading\nsecond heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (should (equal (ghostel-terminal-size) '(80 . 4)))))

(ert-deftest claude-code-ide-reflow-test-images-keep-the-history ()
  "A conversation with images is not repainted, as they are not compared."
  (claude-code-ide-reflow-tests--with-terminal
   (cl-letf* ((render (symbol-function 'ghostel--redraw))
              ((symbol-function 'ghostel--redraw)
               (lambda (&rest args)
                 (apply render args)
                 (put-text-property (point-min) (1+ (point-min)) 'ghostel-kitty t))))
     (ghostel--redraw nil)
     (should (eq (claude-code-ide-reflow--start 4 80) 'graphics))
     (should-not claude-code-ide-reflow--state))))

(ert-deftest claude-code-ide-reflow-test-advice-follows-the-terminals ()
  "Ghostel is advised only while a terminal reflows."
  (claude-code-ide-reflow-tests--with-terminal
   (cl-flet ((advised ()
               (cl-loop for (function _ advice) in claude-code-ide-reflow--advice
                        count (advice-member-p advice function))))
     (let ((second (generate-new-buffer " *reflow test second*")))
       (unwind-protect
           (progn
             (should (= (advised) 0))
             (claude-code-ide-reflow-mode 1)
             (with-current-buffer second
               (setq major-mode 'ghostel-mode)
               (claude-code-ide-reflow-mode 1))
             (should (= (advised) 2))
             (claude-code-ide-reflow-mode -1)
             (should (= (advised) 2))
             (kill-buffer second)
             (should (= (advised) 0))
             ;; One repaint without the mode
             (claude-code-ide-reflow--start 4 80)
             (should (= (advised) 2))
             (claude-code-ide-reflow--before-input)
             (should (= (advised) 0)))
         (when (buffer-live-p second)
           (kill-buffer second)))))))

(ert-deftest claude-code-ide-reflow-test-mode-needs-ghostel ()
  "The mode refuses a buffer that is not a Ghostel terminal."
  (with-temp-buffer
    (should-error (claude-code-ide-reflow-mode 1) :type 'user-error)
    (should-not claude-code-ide-reflow-mode)
    (should-error (claude-code-ide-reflow-buffer) :type 'user-error)
    (should-error (claude-code-ide-reflow-fit-width) :type 'user-error)))

(ert-deftest claude-code-ide-reflow-test-new-terminal-setup ()
  "A new terminal reflows on demand, and takes the width of the option."
  (dolist (case `((nil 75 nil)
                  (90 90 90)
                  (,(lambda (buffer) (and (buffer-live-p buffer) 60)) 60 60)
                  ;; It keeps the width it started with
                  (ignore 75 75)))
    (pcase-let ((`(,claude-code-ide-reflow-width ,cols ,width) case))
      (claude-code-ide-reflow-tests--with-terminal
       (let ((claude-code-ide-reflow-terminals nil))
         (claude-code-ide-reflow-setup-terminal)
         (should-not claude-code-ide-reflow-mode)
         (should-not claude-code-ide-reflow--width))
       (let ((claude-code-ide-reflow-terminals t))
         (claude-code-ide-reflow-setup-terminal)
         (should claude-code-ide-reflow-mode)
         (should (eql claude-code-ide-reflow--width width))
         (should (= ghostel--term-cols cols)))))))

(ert-deftest claude-code-ide-reflow-test-log ()
  "The log is off by default, and keeps a bounded number of records."
  (let ((name "*Claude reflow log*")
        (claude-code-ide-reflow-log nil)
        (inhibit-message t))
    (unwind-protect
        (progn
          (claude-code-ide-reflow--log (float-time) '(:outcome repainted))
          (should-not (get-buffer name))
          (setq claude-code-ide-reflow-log t)
          (dotimes (n (+ claude-code-ide-reflow--log-limit 2))
            (claude-code-ide-reflow--log (float-time) (list :outcome 'repainted :steps n)))
          (with-current-buffer name
            (should buffer-read-only)
            (should (= (count-lines (point-min) (point-max)) claude-code-ide-reflow--log-limit))
            (goto-char (point-min))
            (should (looking-at-p ".*(:outcome repainted :steps 2)$"))
            (goto-char (point-max))
            (forward-line -1)
            (should (looking-at-p (format ".*:steps %d)$" (1+ claude-code-ide-reflow--log-limit))))))
      (when (get-buffer name)
        (kill-buffer name)))))

(ert-deftest claude-code-ide-reflow-test-log-holds-no-text ()
  "What is logged of a repaint does not quote the conversation."
  (claude-code-ide-reflow-tests--with-terminal
   (claude-code-ide-reflow--start 4 80)
   (setf (plist-get model :paint) "second heading\nlast visible reply\n")
   (claude-code-ide-reflow--poll source claude-code-ide-reflow--state)
   (let ((details (car claude-code-ide-reflow-tests--log)))
     (should (eq (plist-get details :outcome) 'unverified))
     (should (= (plist-get details :unmatched-record) 1))
     (should-not (string-match-p "heading\\|visible" (format "%S" details))))))

(ert-deftest claude-code-ide-reflow-test-native-staging-preserves-the-old-viewport ()
  "The native module draws a repaint without touching the terminal's text."
  (skip-unless (and (fboundp 'ghostel--new) (featurep 'ghostel-module)))
  (with-temp-buffer
    (ghostel--init-buffer (current-buffer) 8 40)
    (ghostel--write-vt ghostel--term
                       (concat "oldest native marker\r\n"
                               (mapconcat (lambda (n) (format "native row %d" n)) (number-sequence 1 20) "\r\n")
                               "\r\nlatest visible reply\r\n────────\r\n>" (string #xa0) " \r\n"))
    (let ((inhibit-read-only t) (inhibit-modification-hooks t)) (ghostel--redraw ghostel--term t t))
    (let* ((before (buffer-string))
           (state (list :stage (claude-code-ide-reflow--make-stage)
                        :cell-width 1 :cell-height 1 :pixel-scale 1 :steps 0 :max-step-ms 0 :anchored nil
                        :from '(8 . 40) :target '(8 . 42) :cols 42 :protected nil :nudged nil)))
      (unwind-protect
          (progn
            (should (string-match-p "oldest native marker" before))
            (claude-code-ide-reflow--prepare-stage state)
            (should (equal (buffer-string) before))
            (should (= ghostel--term-rows 8))
            (with-current-buffer (plist-get state :stage)
              (ghostel--write-vt ghostel--term "\e[H\e[Jpartial repaint\r\n"))
            (claude-code-ide-reflow--render-stage state)
            (with-current-buffer (plist-get state :stage) (ghostel--write-vt ghostel--term "\e[H\e[J"))
            (claude-code-ide-reflow--size-stage state 8 42)
            (claude-code-ide-reflow--publish state)
            (should (= ghostel--term-rows 8))
            (should (= ghostel--term-cols 42))
            (should (string-match-p "oldest native marker" (buffer-string)))
            (should (string-match-p "latest visible reply" (buffer-string))))
        (claude-code-ide-reflow--dispose-stage state)))))

(ert-deftest claude-code-ide-reflow-test-native-question-repaint-publishes-one-table ()
  "A question repainted by the native module leaves one copy of its table."
  (skip-unless (and (fboundp 'ghostel--new) (featurep 'ghostel-module)))
  (with-temp-buffer
    (ghostel--init-buffer (current-buffer) 20 74)
    (ghostel--write-vt ghostel--term
                       (string-replace "\n" "\r\n"
                                       (concat "oldest native reply\n" claude-code-ide-reflow-tests--table-narrow
                                               claude-code-ide-reflow-tests--picker)))
    (let ((inhibit-read-only t) (inhibit-modification-hooks t)) (ghostel--redraw ghostel--term t t))
    (let* ((history (claude-code-ide-reflow--history))
           (state (list :stage (claude-code-ide-reflow--make-stage)
                        :history history :unmatched-record nil :cell-width 1 :cell-height 1 :pixel-scale 1
                        :steps 0 :max-step-ms 0 :anchored nil :from '(20 . 74) :target '(62 . 114)
                        :cols 114 :protected nil :nudged nil)))
      (unwind-protect
          (progn
            (should history)
            (claude-code-ide-reflow--prepare-stage state)
            (with-current-buffer (plist-get state :stage)
              (ghostel--write-vt ghostel--term
                                 (concat "\e[H\e[J"
                                         (string-replace "\n" "\r\n"
                                                         (concat "oldest native reply\n"
                                                                 claude-code-ide-reflow-tests--table-wide
                                                                 claude-code-ide-reflow-tests--picker)))))
            (claude-code-ide-reflow--render-stage state)
            (should (claude-code-ide-reflow--complete-p state))
            (with-current-buffer (plist-get state :stage) (ghostel--write-vt ghostel--term "\e[3J"))
            (claude-code-ide-reflow--size-stage state 62 114)
            (claude-code-ide-reflow--publish state)
            (should (string-match-p "oldest native reply" (buffer-string)))
            (should (= (cl-count ?┌ (buffer-string)) 1))
            (should (= ghostel--term-rows 62))
            (should (= ghostel--term-cols 114)))
        (claude-code-ide-reflow--dispose-stage state)))))

(provide 'claude-code-ide-reflow-tests)

;;; claude-code-ide-reflow-tests.el ends here
