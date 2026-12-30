;;; repeat-todo.el --- Day-of-week repeaters for Org mode -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, calendar, convenience
;; URL: https://github.com/cashpw/repeat-todo
;; SPDX-License-Identifier: GPL-3.0-or-later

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

;; Restrict daily-repeating Org mode SCHEDULED tasks to specific days of the
;; week by setting a `:REPEAT:' property on a heading.
;;
;; Enable `repeat-todo-mode' and give a heading a daily repeater ("+1d",
;; "++1d", ".+1d", or habit range ".+1d/2d") along with a `:REPEAT:' property
;; such as "weekdays", "weekends", "M W F", or "1 3 5":
;;
;;   * TODO Water the flowers
;;   SCHEDULED: <2026-03-06 Fri ++1d>
;;   :PROPERTIES:
;;   :REPEAT: weekdays
;;   :END:
;;
;; When Org repeats the entry after it is marked done, `repeat-todo-adjust'
;; runs on `org-todo-repeat-hook' and shifts the SCHEDULED timestamp forward to
;; the next allowed day of the week when the repeated date lands on a
;; disallowed day.

;;; Code:

(require 'calendar)
(require 'org)
(require 'subr-x)
(require 'time-date)

(defgroup repeat-todo nil
  "Day-of-week repeaters for Org mode TODOs."
  :group 'org
  :prefix "repeat-todo-")

(defcustom repeat-todo-property "REPEAT"
  "Org property name specifying allowed repeat days of the week.
When a heading has a daily-repeating SCHEDULED timestamp (\"+1d\",
\"++1d\", \".+1d\", or a habit range such as \".+1d/2d\"), the
value of this property controls which days of the week the
repeated date may land on.  Property inheritance follows
`org-use-property-inheritance' via selective lookup.

Accepted property values are whitespace- or comma-separated
combinations of:

- \"weekday\" or \"weekdays\": Monday through Friday
- \"weekend\" or \"weekends\": Saturday and Sunday
- Day names or abbreviations (case-insensitive):
  \"m\"/\"mo\"/\"mon\"/\"monday\",
  \"t\"/\"tu\"/\"tue\"/\"tues\"/\"tuesday\",
  \"w\"/\"we\"/\"wed\"/\"weds\"/\"wednesday\",
  \"r\"/\"th\"/\"thu\"/\"thur\"/\"thurs\"/\"thursday\",
  \"f\"/\"fr\"/\"fri\"/\"friday\",
  \"sa\"/\"sat\"/\"saturday\",
  \"su\"/\"sun\"/\"sunday\"
- Day numbers: \"1\" (Monday) through \"7\" (Sunday), with \"0\"
  also accepted for Sunday

If a non-blank property value contains any unrecognized token,
`repeat-todo-adjust' emits a warning and leaves the timestamp
unchanged."
  :group 'repeat-todo
  :type 'string
  :safe #'stringp)

(defun repeat-todo--parse-property (value)
  "Parse property VALUE into a sorted list of ISO weekdays (1-7).
Monday is 1 and Sunday is 7 (\"0\" is normalized to 7).  Tokens
may be separated by whitespace or commas.  Return nil if VALUE is
not a string, is blank, or contains any unrecognized token."
  (when-let* ((tokens (and (stringp value)
                           (split-string value "[ \t\n\r,]+" t))))
    (let (days invalid)
      (dolist (token tokens)
        (if-let* ((mapped
                   (pcase (downcase token)
                     ((or "weekday" "weekdays") '(1 2 3 4 5))
                     ((or "weekend" "weekends") '(6 7))
                     ((or "1" "m" "mo" "mon" "monday") '(1))
                     ((or "2" "t" "tu" "tue" "tues" "tuesday") '(2))
                     ((or "3" "w" "we" "wed" "weds" "wednesday") '(3))
                     ((or "4" "r" "th" "thu" "thur" "thurs" "thursday")
                      '(4))
                     ((or "5" "f" "fr" "fri" "friday") '(5))
                     ((or "6" "sa" "sat" "saturday") '(6))
                     ((or "0" "7" "su" "sun" "sunday") '(7)))))
            (dolist (day mapped)
              (push day days))
          (setq invalid t)))
      (unless invalid
        (sort (delete-dups days) #'<)))))

(defun repeat-todo--days-until-allowed (iso-weekday allowed-days)
  "Return days (0-6) from ISO-WEEKDAY until the next day in ALLOWED-DAYS.
ISO-WEEKDAY must be an integer from 1 (Monday) to 7 (Sunday).
Return nil if ISO-WEEKDAY is out of range or ALLOWED-DAYS
contains no valid day number."
  (when (and (integerp iso-weekday) (<= 1 iso-weekday 7))
    (let (best)
      (dolist (day allowed-days)
        (when (and (integerp day) (<= 1 day 7))
          (let ((delta (mod (- day iso-weekday) 7)))
            (when (or (null best) (< delta best))
              (setq best delta)))))
      best)))

(defun repeat-todo--daily-repeater-p (repeater)
  "Return non-nil if REPEATER is a daily (1-day) Org repeater string."
  (and (stringp repeater)
       (let ((case-fold-search nil))
         (string-match-p
          "\\`[.+]?\\+1d\\(?:/[0-9]+[hdwmy]\\)?\\'"
          repeater))))

(defun repeat-todo--shift-timestamp-at-point (delta)
  "Shift the Org timestamp at point forward by DELTA calendar days.
Return non-nil if the timestamp was shifted."
  (when (org-at-timestamp-p 'lax)
    ;; Use `org-timestamp-change' instead of `org-schedule' to stay DST-safe,
    ;; preserve time/range/delay formatting, and avoid reschedule logs.
    (let ((org-clock-adjust-closest nil))
      (org-timestamp-change delta 'day))
    t))

;;;###autoload
(defun repeat-todo-adjust (&optional pom)
  "Advance a daily-repeating SCHEDULED timestamp at POM to an allowed weekday.
POM may be nil (use point), a buffer position, or a marker.  This
function is added to `org-todo-repeat-hook' by `repeat-todo-mode'
and runs regardless of whether `repeat-todo-mode' is enabled.

Only a SCHEDULED planning timestamp with a daily repeater (\"+1d\",
\"++1d\", \".+1d\", or a habit range such as \".+1d/2d\") is
adjusted.  If the repeated date already falls on an allowed day
from `repeat-todo-property', do nothing.  Return non-nil if a
timestamp was shifted, nil otherwise."
  (when (or (not (markerp pom))
            (and (buffer-live-p (marker-buffer pom))
                 (marker-position pom)))
    (org-with-point-at (or pom (point))
      (save-match-data
        (when (and (derived-mode-p 'org-mode)
                   (not (org-before-first-heading-p)))
          ;; `org-todo-repeat-hook' may leave point at the repeated timestamp.
          (org-back-to-heading t)
          (let ((case-fold-search nil))
            (when-let* (((zerop (forward-line 1)))
                        ((bolp))
                        ((not (eobp)))
                        ((looking-at-p org-planning-line-re))
                        ((re-search-forward org-scheduled-time-regexp
                                            (line-end-position) t))
                        (ts-beg (1- (match-beginning 1)))
                        (ts-inner (match-string-no-properties 1))
                        ((repeat-todo--daily-repeater-p
                          (org-get-repeat (match-string-no-properties 0))))
                        (raw (org-entry-get nil repeat-todo-property 'selective))
                        ((stringp raw))
                        ((not (string-blank-p raw)))
                        (allowed
                         (or (repeat-todo--parse-property raw)
                             (progn
                               ;; `org-auto-repeat-maybe' overwrites echo-area
                               ;; `message' right after `org-todo-repeat-hook'.
                               (display-warning
                                'repeat-todo
                                (format "Ignoring invalid %s property: %S"
                                        repeat-todo-property raw)
                                :warning)
                               nil)))
                        (decoded (org-parse-time-string ts-inner))
                        (year (decoded-time-year decoded))
                        (month (decoded-time-month decoded))
                        (day (decoded-time-day decoded))
                        (dow (calendar-day-of-week (list month day year)))
                        ;; `calendar-day-of-week' uses 0 for Sunday;
                        ;; normalize to ISO 1-7.
                        (iso-dow (if (zerop dow) 7 dow))
                        (delta (repeat-todo--days-until-allowed
                                iso-dow allowed))
                        ((> delta 0)))
              (goto-char ts-beg)
              (when (repeat-todo--shift-timestamp-at-point delta)
                ;; Shift trailing `--<...>' endpoint so active ranges
                ;; never invert.
                (goto-char ts-beg)
                (skip-chars-forward "^>\n")
                (when (looking-at-p ">--<")
                  (forward-char 3)
                  (repeat-todo--shift-timestamp-at-point delta))
                t))))))))

;;;###autoload
(define-minor-mode repeat-todo-mode
  "Adjust daily-repeating Org mode SCHEDULED tasks by day of week.
When enabled, `repeat-todo-adjust' runs on `org-todo-repeat-hook'
so headings with a daily repeater (\"+1d\", \"++1d\", \".+1d\", or
a habit range) and a `repeat-todo-property' property advance to
the next allowed day of the week."
  :global t
  :group 'repeat-todo
  (if repeat-todo-mode
      (add-hook 'org-todo-repeat-hook #'repeat-todo-adjust)
    (remove-hook 'org-todo-repeat-hook #'repeat-todo-adjust)))

(provide 'repeat-todo)
;;; repeat-todo.el ends here
