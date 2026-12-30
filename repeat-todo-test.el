;;; repeat-todo-test.el --- Tests for repeat-todo -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT test suite for `repeat-todo'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'org-agenda)
(require 'repeat-todo)
(require 'time-date)

;;; Test helpers

(defmacro repeat-todo-test--with-pinned-date (date-string &rest body)
  "Run BODY with `current-time' and `org-today' pinned to DATE-STRING.
DATE-STRING must start with \"YYYY-MM-DD\" and is interpreted at
local noon so calendar-day tests pass in every timezone."
  (declare (indent 1) (debug t))
  (let ((parsed-sym (make-symbol "parsed"))
        (time-sym (make-symbol "pinned-time"))
        (days-sym (make-symbol "pinned-days")))
    `(let* ((,parsed-sym (org-parse-time-string ,date-string))
            (,time-sym (encode-time (list 0 0 12
                                          (decoded-time-day ,parsed-sym)
                                          (decoded-time-month ,parsed-sym)
                                          (decoded-time-year ,parsed-sym)
                                          nil -1 nil)))
            (,days-sym (time-to-days ,time-sym))
            (org-extend-today-until 0))
       (cl-letf (((symbol-function 'current-time) (lambda () ,time-sym))
                 ((symbol-function 'org-today) (lambda () ,days-sym)))
         ,@body))))

(defmacro repeat-todo-test--with-mode (&rest body)
  "Run BODY with `repeat-todo-mode' enabled, restoring prior state afterward."
  (declare (indent 0) (debug t))
  (let ((prev-sym (make-symbol "prev-mode")))
    `(let ((,prev-sym repeat-todo-mode))
       (unwind-protect
           (progn
             (repeat-todo-mode 1)
             ,@body)
         (repeat-todo-mode (if ,prev-sym 1 -1))))))

(defun repeat-todo-test--run-done (org-text pinned-date &optional extra-fn)
  "Insert ORG-TEXT in a temporary Org buffer, mark TODO done at PINNED-DATE.
Return the resulting SCHEDULED property string.  If EXTRA-FN is
non-nil, call it in the Org buffer right before `org-todo'
returns and return its result instead."
  (repeat-todo-test--with-mode
    (repeat-todo-test--with-pinned-date pinned-date
      (with-temp-buffer
        (org-mode)
        (insert org-text)
        (goto-char (point-min))
        (let ((org-log-done nil)
              (org-log-repeat nil))
          (org-todo "DONE"))
        (if extra-fn
            (funcall extra-fn)
          (org-entry-get (point-min) "SCHEDULED"))))))

;;; Pure parser tests

(ert-deftest repeat-todo-test-parse-property-valid ()
  "Valid keywords, day names, numbers, and separators parse canonically."
  (dolist (case '(("weekday" . (1 2 3 4 5))
                  ("weekdays" . (1 2 3 4 5))
                  ("Weekdays" . (1 2 3 4 5))
                  ("weekend" . (6 7))
                  ("weekends" . (6 7))
                  ("1 3 5" . (1 3 5))
                  ("0" . (7))
                  ("7" . (7))
                  ("0 7" . (7))
                  ("m" . (1))
                  ("mo" . (1))
                  ("mon" . (1))
                  ("monday" . (1))
                  ("M" . (1))
                  ("t" . (2))
                  ("tu" . (2))
                  ("tue" . (2))
                  ("tues" . (2))
                  ("Tuesday" . (2))
                  ("w" . (3))
                  ("we" . (3))
                  ("wed" . (3))
                  ("weds" . (3))
                  ("Wednesday" . (3))
                  ("r" . (4))
                  ("R" . (4))
                  ("th" . (4))
                  ("Th" . (4))
                  ("thu" . (4))
                  ("thur" . (4))
                  ("thurs" . (4))
                  ("Thursday" . (4))
                  ("f" . (5))
                  ("fr" . (5))
                  ("fri" . (5))
                  ("Friday" . (5))
                  ("sa" . (6))
                  ("sat" . (6))
                  ("Saturday" . (6))
                  ("su" . (7))
                  ("sun" . (7))
                  ("Sunday" . (7))
                  ("m t w r f sa su" . (1 2 3 4 5 6 7))
                  ("M, W, F" . (1 3 5))
                  ("M\tTh\nSa" . (1 4 6))
                  ("  Sunday, Tuesday, Monday  " . (1 2 7))
                  ("weekdays sat" . (1 2 3 4 5 6))
                  ("M 3 f" . (1 3 5))
                  ("M M 1" . (1))))
    (should (equal (repeat-todo--parse-property (car case))
                   (cdr case)))))

(ert-deftest repeat-todo-test-parse-property-invalid ()
  "Blank, non-string, ambiguous, or malformed property values return nil."
  (dolist (bad '(nil "" "   " "," ", , " "8" "-1" "00" "01" "07" "+1" "1a"
                     "s" "S" "tomato" "foo" "myweekdays" "M 8" "M bogus"
                     "M S" "1 foo" 123))
    (should-not (repeat-todo--parse-property bad))))

;;; Pure day-offset and repeater predicate tests

(ert-deftest repeat-todo-test-days-until-allowed ()
  "Offset calculation handles 0-shift, wraparound, and invalid inputs safely."
  (should (= 0 (repeat-todo--days-until-allowed 2 '(1 2 3 4 5))))
  (should (= 2 (repeat-todo--days-until-allowed 6 '(1 2 3 4 5))))
  (should (= 1 (repeat-todo--days-until-allowed 7 '(1 2 3 4 5))))
  (should (= 5 (repeat-todo--days-until-allowed 1 '(6 7))))
  (should (= 0 (repeat-todo--days-until-allowed 6 '(6 7))))
  (should (= 6 (repeat-todo--days-until-allowed 1 '(7))))
  (should (= 1 (repeat-todo--days-until-allowed 2 '(1 3 5))))
  ;; Invalid inputs must return nil rather than looping or wrapping modulo 7.
  (should-not (repeat-todo--days-until-allowed 6 nil))
  (should-not (repeat-todo--days-until-allowed 6 '(8)))
  (should-not (repeat-todo--days-until-allowed 6 '(0 -1 8 99)))
  (should-not (repeat-todo--days-until-allowed 0 '(1 2 3)))
  (should-not (repeat-todo--days-until-allowed 8 '(1 2 3))))

(ert-deftest repeat-todo-test-daily-repeater-p ()
  "Only daily (`1d') repeaters match, case-sensitively."
  (dolist (ok '("+1d" "++1d" ".+1d" "+1d/2d" "++1d/3d" ".+1d/2w"))
    (should (repeat-todo--daily-repeater-p ok)))
  (dolist (no '(nil "" "+1D" "++1D" ".+1d/2W" "+2d" "++2d" "+1w" "+1m" "+1h"
                    "+0d" "+01d"))
    (should-not (repeat-todo--daily-repeater-p no))))

;;; End-to-end Org repeat integration tests

(ert-deftest repeat-todo-test-weekdays-repeaters ()
  "Weekdays repeat skips weekend for `++1d', `.+1d', `+1d', and `.+1d/2d'."
  (dolist (rep '("++1d" ".+1d" "+1d" ".+1d/2d"))
    ;; Friday -> Monday (skips Sat/Sun).
    (should (equal (repeat-todo-test--run-done
                    (format "* TODO Task\nSCHEDULED: <2026-03-06 Fri %s>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                            rep)
                    "2026-03-06")
                   (format "<2026-03-09 Mon %s>" rep)))
    ;; Monday -> Tuesday (already allowed).
    (should (equal (repeat-todo-test--run-done
                    (format "* TODO Task\nSCHEDULED: <2026-03-02 Mon %s>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                            rep)
                    "2026-03-02")
                   (format "<2026-03-03 Tue %s>" rep)))))

(ert-deftest repeat-todo-test-overdue-catch-up-and-cumulative ()
  "Overdue `++1d' catches up past today onto Monday; `+1d' advances to Thu."
  ;; Overdue Wed ++1d completed on Fri -> Org catches up to Sat -> Mon.
  (should (equal (repeat-todo-test--run-done
                  "* TODO Catchup\nSCHEDULED: <2026-03-04 Wed ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                  "2026-03-06")
                 "<2026-03-09 Mon ++1d>"))
  ;; Overdue Wed +1d completed on Fri -> Org advances +1d to Thu (allowed).
  (should (equal (repeat-todo-test--run-done
                  "* TODO Cumulative\nSCHEDULED: <2026-03-04 Wed +1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                  "2026-03-06")
                 "<2026-03-05 Thu +1d>")))

(ert-deftest repeat-todo-test-weekends-and-custom-days ()
  "Weekends and custom day lists (including `Th' and `7') advance accurately."
  ;; Saturday -> Sunday (weekends).
  (should (equal (repeat-todo-test--run-done
                  "* TODO Walk\nSCHEDULED: <2026-03-07 Sat ++1d>\n:PROPERTIES:\n:REPEAT: weekend\n:END:\n"
                  "2026-03-07")
                 "<2026-03-08 Sun ++1d>"))
  ;; Sunday -> next Saturday (weekends).
  (should (equal (repeat-todo-test--run-done
                  "* TODO Walk\nSCHEDULED: <2026-03-08 Sun ++1d>\n:PROPERTIES:\n:REPEAT: weekends\n:END:\n"
                  "2026-03-08")
                 "<2026-03-14 Sat ++1d>"))
  ;; Custom `M Th': Mon -> Thu (verifies `Th' is Thursday, not Tuesday).
  (should (equal (repeat-todo-test--run-done
                  "* TODO Mail\nSCHEDULED: <2026-03-02 Mon ++1d>\n:PROPERTIES:\n:REPEAT: M Th\n:END:\n"
                  "2026-03-02")
                 "<2026-03-05 Thu ++1d>"))
  ;; Single day `7' (Sunday only): Sun -> next Sun.
  (should (equal (repeat-todo-test--run-done
                  "* TODO Review\nSCHEDULED: <2026-03-08 Sun ++1d>\n:PROPERTIES:\n:REPEAT: 7\n:END:\n"
                  "2026-03-08")
                 "<2026-03-15 Sun ++1d>")))

(ert-deftest repeat-todo-test-preserves-midnight-ranges-and-delays ()
  "Legitimate `00:00', time ranges, delay cookies, and `<...>--<...>' stay intact."
  ;; Midnight 00:00 must not be stripped.
  (should (equal (repeat-todo-test--run-done
                  "* TODO Midnight\nSCHEDULED: <2026-03-06 Fri 00:00 ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                  "2026-03-06")
                 "<2026-03-09 Mon 00:00 ++1d>"))
  ;; Time range and warning/delay cookie preserved.
  (should (equal (repeat-todo-test--run-done
                  "* TODO Standup\nSCHEDULED: <2026-03-06 Fri 09:00-10:30 ++1d -2d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                  "2026-03-06")
                 "<2026-03-09 Mon 09:00-10:30 ++1d -2d>"))
  ;; Active timestamp range shifts both endpoints so it never inverts.
  (should (equal (repeat-todo-test--run-done
                  "* TODO Range\nSCHEDULED: <2026-03-06 Fri +1d>--<2026-03-07 Sat +1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                  "2026-03-06"
                  (lambda ()
                    (goto-char (point-min))
                    (forward-line 1)
                    (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
                 "SCHEDULED: <2026-03-09 Mon +1d>--<2026-03-10 Tue +1d>")))

(ert-deftest repeat-todo-test-dst-boundaries ()
  "DST spring-forward and fall-back transitions preserve calendar day and time."
  (let ((orig-tz (getenv "TZ")))
    (unwind-protect
        (progn
          (setenv "TZ" "America/Los_Angeles")
          ;; Spring-forward weekend (2026-03-08 is 23-hour day).
          (should (equal (repeat-todo-test--run-done
                          "* TODO Spring\nSCHEDULED: <2026-03-06 Fri 09:00 ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                          "2026-03-06")
                         "<2026-03-09 Mon 09:00 ++1d>"))
          ;; Fall-back weekend (2026-11-01 is 25-hour day) including 00:00.
          (should (equal (repeat-todo-test--run-done
                          "* TODO Fall date-only\nSCHEDULED: <2026-10-30 Fri ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                          "2026-10-30")
                         "<2026-11-02 Mon ++1d>"))
          (should (equal (repeat-todo-test--run-done
                          "* TODO Fall midnight\nSCHEDULED: <2026-10-30 Fri 00:00 ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                          "2026-10-30")
                         "<2026-11-02 Mon 00:00 ++1d>")))
      (setenv "TZ" orig-tz))))

(ert-deftest repeat-todo-test-invalid-repeat-warns-without-clobbering ()
  "Malformed `:REPEAT:' emits a warning and keeps Org's repeated date."
  (dolist (bad '("8" "bogus" "M 8" ", ,"))
    (let (warnings)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type message &optional level _buffer-name)
                   (push (list type message level) warnings))))
        (should (equal (repeat-todo-test--run-done
                        (format "* TODO Invalid\nSCHEDULED: <2026-03-06 Fri ++1d>\n:PROPERTIES:\n:REPEAT: %s\n:END:\n"
                                bad)
                        "2026-03-06")
                       "<2026-03-07 Sat ++1d>"))
        (should (= 1 (length warnings)))
        (should (eq 'repeat-todo (nth 0 (car warnings))))
        (should (eq :warning (nth 2 (car warnings))))))))

(ert-deftest repeat-todo-test-non-daily-and-deadline-only-no-op ()
  "Non-daily repeaters and DEADLINE-only entries are left untouched with no warning."
  (let (warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest args) (push args warnings))))
      ;; DEADLINE-only repeating task must not fabricate a SCHEDULED timestamp.
      (should-not (repeat-todo-test--run-done
                   "* TODO Deadline only\nDEADLINE: <2026-03-06 Fri ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
                   "2026-03-06"))
      ;; Weekly repeater with invalid :REPEAT: must not touch or warn.
      (should (equal (repeat-todo-test--run-done
                      "* TODO Weekly\nSCHEDULED: <2026-03-07 Sat ++1w>\n:PROPERTIES:\n:REPEAT: bogus\n:END:\n"
                      "2026-03-07")
                     "<2026-03-14 Sat ++1w>"))
      ;; Uppercase +1D is ignored cleanly.
      (with-temp-buffer
        (org-mode)
        (insert "* TODO Upper\nSCHEDULED: <2026-03-07 Sat +1D>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n")
        (goto-char (point-min))
        (should-not (repeat-todo-adjust)))
      (should-not warnings))))

(ert-deftest repeat-todo-test-logging-and-agenda ()
  "Repeat adjustment preserves `org-log-repeat' without reschedule logs and works via Agenda."
  (repeat-todo-test--with-mode
    (repeat-todo-test--with-pinned-date "2026-03-06"
      (let* ((tmp (make-temp-file "repeat-todo-agenda-" nil ".org"))
             (org-agenda-files (list tmp))
             (org-log-repeat 'time)
             (org-log-reschedule 'time)
             (org-log-into-drawer t))
        (unwind-protect
            (progn
              (with-current-buffer (find-file-noselect tmp)
                (org-mode)
                (insert "* TODO Agenda Task\n"
                        "SCHEDULED: <2026-03-06 Fri .+1d>\n"
                        ":PROPERTIES:\n"
                        ":REPEAT: weekdays\n"
                        ":END:\n")
                (save-buffer))
              (org-agenda-list nil "2026-03-06" 'day)
              (with-current-buffer org-agenda-buffer-name
                (goto-char (point-min))
                (re-search-forward "Agenda Task")
                (org-agenda-todo "DONE"))
              (with-current-buffer (find-file-noselect tmp)
                (goto-char (point-min))
                (should (equal (org-entry-get nil "SCHEDULED")
                               "<2026-03-09 Mon .+1d>"))
                (should (org-entry-get nil "LAST_REPEAT"))
                (should-not (string-match-p "Rescheduled from"
                                            (buffer-string)))))
          (when-let* ((abuf (get-buffer org-agenda-buffer-name)))
            (kill-buffer abuf))
          (when-let* ((fbuf (get-file-buffer tmp)))
            (with-current-buffer fbuf (set-buffer-modified-p nil))
            (kill-buffer fbuf))
          (when (file-exists-p tmp)
            (delete-file tmp)))))))

(ert-deftest repeat-todo-test-pom-and-guards ()
  "POM honors positions, cross-buffer markers, body point, and safely skips invalid targets."
  ;; Position at another heading in same buffer.
  (with-temp-buffer
    (org-mode)
    (insert "* TODO First\nSCHEDULED: <2026-03-07 Sat ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
            "* TODO Second\nSCHEDULED: <2026-03-07 Sat ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\nBody line.\n")
    (goto-char (point-min))
    (re-search-forward "Body line")
    (let ((second-body (point)))
      (goto-char (point-min))
      (should (repeat-todo-adjust second-body))
      ;; Only Second shifted; point remained on First.
      (should (= (point) (point-min)))
      (should (equal (org-entry-get (point-min) "SCHEDULED")
                     "<2026-03-07 Sat ++1d>"))
      (should (equal (org-entry-get second-body "SCHEDULED")
                     "<2026-03-09 Mon ++1d>"))))
  ;; Marker in another buffer while current buffer is fundamental-mode.
  (let ((org-buf (generate-new-buffer " *repeat-todo-test*"))
        marker)
    (unwind-protect
        (progn
          (with-current-buffer org-buf
            (org-mode)
            (insert "* TODO Remote\nSCHEDULED: <2026-03-07 Sat ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n")
            (setq marker (copy-marker (point-min))))
          (with-temp-buffer
            (should (repeat-todo-adjust marker)))
          (with-current-buffer org-buf
            (should (equal (org-entry-get (point-min) "SCHEDULED")
                           "<2026-03-09 Mon ++1d>"))))
      (when (markerp marker) (set-marker marker nil))
      (when (buffer-live-p org-buf) (kill-buffer org-buf))))
  ;; Dead/unset marker, before-first-heading, EOF without newline, lowercase scheduled.
  (should-not (repeat-todo-adjust (make-marker)))
  (let ((dead-buf (generate-new-buffer " *repeat-todo-dead*"))
        dead-marker)
    (with-current-buffer dead-buf
      (insert "* TODO Dead\n")
      (setq dead-marker (copy-marker (point-min))))
    (kill-buffer dead-buf)
    (should-not (repeat-todo-adjust dead-marker)))
  (with-temp-buffer
    (org-mode)
    (insert "Preamble before heading\n* TODO Heading\n")
    (goto-char (point-min))
    (should-not (repeat-todo-adjust)))
  (with-temp-buffer
    (org-mode)
    (insert "* TODO SCHEDULED: <2026-03-07 Sat +1d>")
    (goto-char (point-min))
    (should-not (repeat-todo-adjust)))
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Lower\nscheduled: <2026-03-07 Sat +1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n")
    (goto-char (point-min))
    (should-not (repeat-todo-adjust))))

(ert-deftest repeat-todo-test-selective-inheritance ()
  "Property lookup respects `org-use-property-inheritance' and `:REPEAT: nil' opt-out."
  (with-temp-buffer
    (org-mode)
    (insert "* Parent\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n"
            "** TODO Child\nSCHEDULED: <2026-03-07 Sat ++1d>\n"
            "** TODO OptOut\nSCHEDULED: <2026-03-07 Sat ++1d>\n:PROPERTIES:\n:REPEAT: nil\n:END:\n")
    (goto-char (point-min))
    (re-search-forward "\\*\\* TODO Child")
    (let ((child-pos (line-beginning-position)))
      (re-search-forward "\\*\\* TODO OptOut")
      (let ((optout-pos (line-beginning-position)))
        ;; Inheritance off -> Child untouched.
        (let ((org-use-property-inheritance nil))
          (should-not (repeat-todo-adjust child-pos))
          (should (equal (org-entry-get child-pos "SCHEDULED")
                         "<2026-03-07 Sat ++1d>")))
        ;; Inheritance on -> Child inherits weekdays, OptOut stays untouched.
        (let ((org-use-property-inheritance t))
          (should (repeat-todo-adjust child-pos))
          (should (equal (org-entry-get child-pos "SCHEDULED")
                         "<2026-03-09 Mon ++1d>"))
          (should-not (repeat-todo-adjust optout-pos))
          (should (equal (org-entry-get optout-pos "SCHEDULED")
                         "<2026-03-07 Sat ++1d>")))))))

(ert-deftest repeat-todo-test-minor-mode-toggle ()
  "Enabling and disabling `repeat-todo-mode' registers and removes the Org hook."
  (let ((prev repeat-todo-mode))
    (unwind-protect
        (progn
          (repeat-todo-mode -1)
          (should-not repeat-todo-mode)
          (should-not (memq #'repeat-todo-adjust org-todo-repeat-hook))
          ;; Disabled mode must not shift on org-todo.
          (repeat-todo-test--with-pinned-date "2026-03-06"
            (with-temp-buffer
              (org-mode)
              (insert "* TODO Disabled\nSCHEDULED: <2026-03-06 Fri ++1d>\n:PROPERTIES:\n:REPEAT: weekdays\n:END:\n")
              (goto-char (point-min))
              (let ((org-log-done nil)
                    (org-log-repeat nil))
                (org-todo "DONE"))
              (should (equal (org-entry-get (point-min) "SCHEDULED")
                             "<2026-03-07 Sat ++1d>"))))
          (repeat-todo-mode 1)
          (should repeat-todo-mode)
          (should (memq #'repeat-todo-adjust org-todo-repeat-hook))
          (repeat-todo-mode -1)
          (should-not repeat-todo-mode)
          (should-not (memq #'repeat-todo-adjust org-todo-repeat-hook)))
      (repeat-todo-mode (if prev 1 -1)))))

(provide 'repeat-todo-test)
;;; repeat-todo-test.el ends here
