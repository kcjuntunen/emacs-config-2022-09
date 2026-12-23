;;; 22.allocations.el --- FasTrack allocations in org-agenda  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  K. C. Juntunen

;; Author: K. C. Juntunen <k.c.juntunen@yorkwwt.com>
;; Keywords: calendar, outlines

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

;; Work-only.  Runs the resource-allocations query against the
;; generalhospital database (see 21.york-db.el) and writes the open
;; (not completed) allocations to allocations.org in `org-directory',
;; which makes it one of the agenda files.  Each day gets a total entry
;; plus one entry per request, dated with an active timestamp so it
;; shows on that day in the agenda.
;;
;; The export first runs in the background when the first agenda is
;; built (it needs the passphrase for authinfo.gpg), then every 30
;; minutes; open agendas are rebuilt after each one.  Run
;; `kc/allocations-refresh' to refresh by hand.
;;
;; The file is regenerated each time, so don't take notes in it.

;;; Code:

(require 'org)
(require 'seq)
(require 'subr-x)

(defvar at-work)   ; defined in early-init.el
(declare-function york-db-query-async "21.york-db")
(declare-function org-agenda-redo "org-agenda")

(defvar kc/allocations-resource-key 15
	"Resource key (resource_master.Key1) whose allocations to export.")

(defvar kc/allocations-days-back 5
	"How many days of past allocations to export.")

(defvar kc/allocations-days-ahead 14
	"How many days of upcoming allocations to export.")

(defvar kc/allocations-refresh-interval (* 30 60)
	"Seconds between background refreshes.")

(defvar kc/allocations--timer nil
	"Timer that refreshes the allocations.")

(defconst kc/allocations--query
	"SELECT
  DATE_FORMAT(ra.AllocationDateTime, '%%Y-%%m-%%d') AS allocated,
  SUM(ra.AllocatedMinutes) AS minutes,
  ra.RequestNbr AS request,
  GROUP_CONCAT(DISTINCT CONCAT_WS(':', ra.PhaseNbr, ra.TaskNbr)
    ORDER BY CAST(ra.TaskNbr AS INT) SEPARATOR ';') AS tasks,
  GROUP_CONCAT(DISTINCT t.Description
    ORDER BY CAST(t.TaskNbr AS INT) SEPARATOR '; ') AS descriptions,
  cr.Status AS status,
  cr.ClientAccount AS client,
  cr.TradingPartnerAccount AS partner,
  IF (t.IsTaskCompletedInd='N',(SELECT IF(COUNT(0) > 0,'WIP','TODO') END FROM status WHERE RequestNbr=ra.RequestNbr AND PhaseNbr=ra.PhaseNbr AND TaskNbr=ra.TaskNbr),'DONE')  AS todo
FROM resource_allocations ra
LEFT JOIN clientrequests cr ON ra.RequestNbr = cr.RequestNbr
LEFT JOIN tasks t ON ra.RequestNbr = t.RequestNbr
  AND ra.PhaseNbr = t.PhaseNbr AND ra.TaskNbr = t.TaskNbr
WHERE ra.ResourceKey = %d
  AND ra.AllocationDateTime BETWEEN (CURDATE() - INTERVAL %d DAY)
                                AND (CURDATE() + INTERVAL %d DAY)
GROUP BY DATE(ra.AllocationDateTime), ra.RequestNbr
ORDER BY DATE(ra.AllocationDateTime), ra.RequestNbr"
	"Allocations query; format args are resource key, days back, days ahead.
Same as the one in the Allocations subtree, except that it uses
CURDATE so whole days are included at both ends.  The columns are
read by position in `kc/allocations--write'.")

(defun kc/allocations-file ()
	"Return the Org file the allocations are written to."
	(expand-file-name "allocations.org" org-directory))

(defun kc/allocations--add-to-agenda ()
	"Make sure the allocations file is in the variable `org-agenda-files'."
	(let ((file (kc/allocations-file)))
		(when (and (listp org-agenda-files)
						(file-exists-p file)
						;; file-equal-p, not member: Windows paths can differ in
						;; case ("C:/" vs "c:/") and still be the same file.
						(not (seq-some (lambda (f) (file-equal-p f file)) org-agenda-files)))
			(setq org-agenda-files (append org-agenda-files (list file))))))

(defun kc/allocations--redo-agendas ()
	"Rebuild every open agenda buffer, so it shows the new allocations.
Rebuild a shown agenda in its window: when an agenda doesn't fit its
window, `org-agenda-list' recenters it in the selected window, which
fails if that window shows another buffer.  The error comes before the
agenda gets its `org-redo-cmd' properties, after which \\`g' does nothing."
	(dolist (buf (buffer-list))
		(when (eq (buffer-local-value 'major-mode buf) 'org-agenda-mode)
			(if-let* ((win (get-buffer-window buf)))
					(with-selected-window win
						(org-agenda-redo))
				(with-current-buffer buf
					(org-agenda-redo))))))

(defun kc/allocations--duration (minutes)
	"Format MINUTES as H:MM, the way Org writes efforts."
	(format "%d:%02d" (/ minutes 60) (% minutes 60)))

(defun kc/allocations--short-duration (minutes)
	"Format MINUTES as 45m or 1h15m for headings.
Not H:MM: the agenda would read that as a time of day."
	(let ((h (/ minutes 60)) (m (% minutes 60)))
		(cond ((zerop h) (format "%dm" m))
			((zerop m) (format "%dh" h))
			(t (format "%dh%02dm" h m)))))

(defun kc/allocations--stamp (date)
	"Return an active Org timestamp for DATE, a YYYY-MM-DD string."
	(let ((d (parse-time-string date)))
		(format-time-string
			"<%Y-%m-%d %a>"
			(encode-time (list 0 0 12 (nth 3 d) (nth 4 d) (nth 5 d))))))

(defun kc/allocations--write (rows file)
	"Write allocation ROWS to FILE as Org."
	(with-temp-file file
		(insert "#+title: Allocations\n"
			;; "allocations" fills the agenda's category column.
			"#+category: alloc\n"
			"#+startup: overview\n"
			"# Generated by kc/allocations-refresh; changes will be lost.\n"
			(format "# Updated %s\n" (format-time-string "%Y-%m-%d %H:%M")))
		(dolist (day (seq-group-by #'car rows))
			(let* ((date (car day))
							(stamp (kc/allocations--stamp date))
							(entries (cdr day))
							(total (apply #'+ (mapcar (lambda (r) (string-to-number (nth 1 r)))
																	entries))))
				(insert (format "\n* Allocated %s (%d request%s)\n%s\n"
									(kc/allocations--short-duration total)
									(length entries) (if (= (length entries) 1) "" "s")
									stamp))
				(pcase-dolist (`(,_ ,minutes ,request ,tasks ,descriptions ,status ,client ,partner ,todo)
												entries)
					(let ((minutes (string-to-number minutes)))
						(insert (format "** %s [%s] %s %s — %s / %s\n"
											todo
											(kc/allocations--short-duration minutes)
											request
											(or descriptions "(no description)")
											(or client "?") (or partner "?"))
							":PROPERTIES:\n"
							(format ":Effort: %s\n" (kc/allocations--duration minutes))
							(format ":REQUEST: %s\n" request)
							(format ":TASKS: %s\n" (or tasks ""))
							(format ":STATUS: %s\n" (or status ""))
							":END:\n"
							stamp "\n")))))))

(defun kc/allocations--revert-buffer (file)
	"Reload FILE's buffer, if it is visited and unmodified.
The agenda reads visited files from their buffers, so a stale buffer
would hide the new allocations."
	(let ((buf (find-buffer-visiting file)))
		(when (and buf (not (buffer-modified-p buf)))
			(with-current-buffer buf
				;; Not preserve-modes: Org rereads #+category etc. only when
				;; the mode starts.
				(revert-buffer t t)))))

(defun kc/allocations-refresh ()
	"Export open allocations to Org in the background."
	(interactive)
	(let ((interactive-p (called-interactively-p 'interactive)))
		(if (not (file-directory-p org-directory))
			(message "Allocations: %s doesn't exist" org-directory)
			(condition-case err
				(york-db-query-async
					(format kc/allocations--query
						kc/allocations-resource-key
						kc/allocations-days-back
						kc/allocations-days-ahead)
					(lambda (rows)
						(let ((file (kc/allocations-file)))
							;; `kc/allocations--write' reads the columns by position.
							(kc/allocations--write
								(mapcar (lambda (row) (mapcar #'cdr row)) rows)
								file)
							(kc/allocations--revert-buffer file)
							(kc/allocations--add-to-agenda)
							(kc/allocations--redo-agendas)
							(when interactive-p
								(message "Allocations refreshed"))))
					(lambda (output)
						(message "Allocations: %s" output)))
				;; No credentials in authinfo.
				(user-error (message "Allocations: %s" (error-message-string err)))))))

(defun kc/allocations--start ()
	"Start refreshing the allocations, now and every so often.
Run once, from the first agenda: the query needs the database password
from authinfo.gpg, so don't ask for the passphrase until the
allocations are wanted."
	(remove-hook 'org-agenda-mode-hook #'kc/allocations--start)
	(when (timerp kc/allocations--timer)
		(cancel-timer kc/allocations--timer))
	(setq kc/allocations--timer
		(run-at-time 0 kc/allocations-refresh-interval
			#'kc/allocations-refresh)))

(when at-work
	;; Show the last export until the first refresh replaces it.
	(kc/allocations--add-to-agenda)
	(add-hook 'org-agenda-mode-hook #'kc/allocations--start))

(provide '22.allocations)
;;; 22.allocations.el ends here
