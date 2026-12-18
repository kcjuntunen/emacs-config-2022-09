;;; 28.repo-status.el --- Git status of every repo under ~/source  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  K. C. Juntunen

;; Author: K. C. Juntunen <k.c.juntunen@yorkwwt.com>
;; Keywords: vc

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

;; M-x kc/repo-status finds the Git repos under `kc/repo-status-root'
;; and runs "git status --short --branch" in each, a few at a time.  The
;; *Repo Status* buffer lists every repo straight away and fills each in
;; as its git finishes, as `find-dired' does.  With a prefix argument it
;; asks for the folder.
;;
;; Repos with changes, or ahead of or behind their upstream, are named in
;; the warning face with their changed files listed under them; clean
;; repos are dimmed.  Ahead/behind is against the last fetch: nothing
;; here contacts a remote.
;;
;; In that buffer:
;;   RET  Magit status of the repo at point
;;   d    Dired on it
;;   n p  next / previous repo
;;   c    hide or show clean repos
;;   g    run it again
;;   q    quit

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)

(declare-function magit-status "magit-status" (&optional directory cache))
(declare-function evil-set-initial-state "evil-core" (mode state))

(defvar kc/repo-status-root
	(if (eq system-type 'windows-nt)
			;; Emacs's ~ is %APPDATA% here, not the user profile.
			(expand-file-name "source" (getenv "USERPROFILE"))
		(expand-file-name "~/source"))
	"Folder that `kc/repo-status' searches for Git repos.")

(defvar kc/repo-status-depth 3
	"How many folders below `kc/repo-status-root' to look for repos.")

(defvar kc/repo-status-max-processes 8
	"How many git processes `kc/repo-status' runs at once.")

(defvar kc/repo-status-hide-clean nil
	"Non-nil to hide clean repos when the buffer is created.")

(defvar-local kc/repo-status--root nil)
(defvar-local kc/repo-status--queue nil "Repos whose git hasn't started.")
(defvar-local kc/repo-status--running nil "Live git processes.")
(defvar-local kc/repo-status--total 0)
(defvar-local kc/repo-status--done 0)
(defvar-local kc/repo-status--dirty 0)
(defvar-local kc/repo-status--width 0 "Width of the repo name column.")
(defvar-local kc/repo-status--started nil)
(defvar-local kc/repo-status--elapsed nil "Seconds taken, once finished.")

(defun kc/repo-status--git ()
	"Return the git program to run."
	(or (bound-and-true-p vc-git-program) "git"))

(defun kc/repo-status--find-repos (dir depth)
	"Return the Git repos at or below DIR, at most DEPTH folders down.
Doesn't look inside a repo for more repos."
	(if (file-exists-p (expand-file-name ".git" dir))
			(list (file-name-as-directory dir))
		(when (> depth 0)
			(mapcan (lambda (sub)
								(when (file-directory-p sub)
									(kc/repo-status--find-repos sub (1- depth))))
							(directory-files dir t "\\`[^.]" t)))))

(defun kc/repo-status--name (repo)
	"Return REPO's name, relative to the root folder."
	(directory-file-name (file-relative-name repo kc/repo-status--root)))

(defun kc/repo-status--format (repo output ok)
	"Return REPO's section of the buffer, from git's OUTPUT.
OK is non-nil if git succeeded.  Counts the repo if it has changes."
	(let* ((lines (split-string (or output "") "[\r\n]+" t))
				 (branch (and lines (string-prefix-p "## " (car lines))
											(substring (pop lines) 3)))
				 (off-upstream (and branch
														(string-match-p "\\[\\(?:ahead\\|behind\\)" branch)))
				 (clean (and ok (null lines) (not off-upstream)))
				 (text (concat
								(propertize (string-pad (kc/repo-status--name repo)
																				kc/repo-status--width)
														'face (cond ((not ok) 'error)
																				(clean 'shadow)
																				(t 'warning)))
								"  "
								(propertize (or branch "") 'face (and clean 'shadow))
								"\n"
								(mapconcat (lambda (line) (concat "    " line "\n")) lines))))
		(unless clean
			(cl-incf kc/repo-status--dirty))
		(propertize text
								'kc/repo repo
								'invisible (and clean 'kc/repo-status-clean))))

(defun kc/repo-status--replace (repo text)
	"Replace REPO's section of the buffer with TEXT."
	(save-excursion
		(goto-char (point-min))
		(when-let* ((match (text-property-search-forward 'kc/repo repo t)))
			(let ((inhibit-read-only t))
				(delete-region (prop-match-beginning match) (prop-match-end match))
				(goto-char (prop-match-beginning match))
				(insert text)))))

(defun kc/repo-status--filter (proc string)
	"Collect git's output STRING on PROC."
	(process-put proc 'kc/output (concat (process-get proc 'kc/output) string)))

(defun kc/repo-status--sentinel (proc _event)
	"Show PROC's repo once its git has finished, and start the next one."
	(let ((buf (process-buffer proc)))
		(when (and (not (process-live-p proc)) (buffer-live-p buf))
			(with-current-buffer buf
				;; A run that `g' replaced is no longer in the list.
				(when (memq proc kc/repo-status--running)
					(setq kc/repo-status--running (delq proc kc/repo-status--running))
					(cl-incf kc/repo-status--done)
					(kc/repo-status--replace
					 (process-get proc 'kc/repo)
					 (kc/repo-status--format (process-get proc 'kc/repo)
																	 (process-get proc 'kc/output)
																	 (and (eq (process-status proc) 'exit)
																				(zerop (process-exit-status proc)))))
					(kc/repo-status--next)
					(kc/repo-status--maybe-finish)
					(force-mode-line-update))))))

(defun kc/repo-status--next ()
	"Start git on the next queued repo, if any."
	(when-let* ((repo (pop kc/repo-status--queue)))
		(let* ((default-directory repo)
					 (proc (make-process
									:name "repo-status"
									:buffer (current-buffer)
									:command (list (kc/repo-status--git)
																 ;; Don't take index.lock from Visual Studio.
																 "--no-optional-locks"
																 "-c" "core.quotepath=false"
																 "status" "--short" "--branch")
									:connection-type 'pipe
									:coding 'utf-8
									:noquery t
									:filter #'kc/repo-status--filter
									:sentinel #'kc/repo-status--sentinel)))
			(process-put proc 'kc/repo repo)
			(push proc kc/repo-status--running))))

(defun kc/repo-status--maybe-finish ()
	"Note the time taken, if every repo is done."
	(when (and (null kc/repo-status--queue) (null kc/repo-status--running))
		(setq kc/repo-status--elapsed
					(float-time (time-since kc/repo-status--started)))
		(message "Repo status: %d of %d repos with changes (%.1fs)"
						 kc/repo-status--dirty kc/repo-status--total
						 kc/repo-status--elapsed)))

(defun kc/repo-status--stop ()
	"Kill any git still running for this buffer."
	(let ((procs kc/repo-status--running))
		(setq kc/repo-status--running nil
					kc/repo-status--queue nil)
		(mapc #'delete-process procs)))

(defun kc/repo-status--start ()
	"List the repos under `kc/repo-status--root' and start their git."
	(kc/repo-status--stop)
	(let* ((root kc/repo-status--root)
				 (repos (sort (kc/repo-status--find-repos root kc/repo-status-depth)
											(lambda (a b) (string< (downcase a) (downcase b)))))
				 (inhibit-read-only t))
		(setq default-directory root
					kc/repo-status--queue repos
					kc/repo-status--total (length repos)
					kc/repo-status--done 0
					kc/repo-status--dirty 0
					kc/repo-status--started (current-time)
					kc/repo-status--elapsed nil
					kc/repo-status--width
					(apply #'max 0 (mapcar (lambda (repo)
																	 (string-width (kc/repo-status--name repo)))
																 repos)))
		(erase-buffer)
		(dolist (repo repos)
			(insert (propertize (concat (string-pad (kc/repo-status--name repo)
																							kc/repo-status--width)
																	"  …\n")
													'face 'shadow
													'kc/repo repo)))
		(goto-char (point-min))
		(dotimes (_ kc/repo-status-max-processes)
			(kc/repo-status--next))
		(kc/repo-status--maybe-finish)))

(defun kc/repo-status--header ()
	"Return the header line: the root folder and progress."
	(concat " " (abbreviate-file-name kc/repo-status--root) "   "
					(if kc/repo-status--elapsed
							(format "%d repos, %d with changes, %.1fs"
											kc/repo-status--total kc/repo-status--dirty
											kc/repo-status--elapsed)
						(format "running: %d of %d done, %d with changes"
										kc/repo-status--done kc/repo-status--total
										kc/repo-status--dirty))
					(if (memq 'kc/repo-status-clean buffer-invisibility-spec)
							"   (clean hidden)"
						"")))

(defun kc/repo-status--repo-at-point ()
	"Return the repo on this line."
	(or (get-text-property (point) 'kc/repo)
			(and (> (point) (point-min))
					 (get-text-property (1- (point)) 'kc/repo))
			(user-error "No repo here")))

(defun kc/repo-status--move (forward)
	"Go to the start of the next visible repo, or the previous if not FORWARD."
	(let ((pos (point)))
		(while (and (setq pos (if forward
															(next-single-property-change pos 'kc/repo)
														(previous-single-property-change pos 'kc/repo)))
								(or (null (get-text-property pos 'kc/repo))
										(invisible-p pos))))
		(if pos
				(goto-char pos)
			(message "No more repos"))))

(defun kc/repo-status-next (&optional n)
	"Go to the Nth next repo."
	(interactive "p")
	(dotimes (_ (abs n))
		(kc/repo-status--move (> n 0))))

(defun kc/repo-status-previous (&optional n)
	"Go to the Nth previous repo."
	(interactive "p")
	(kc/repo-status-next (- n)))

(defun kc/repo-status-magit ()
	"Show Magit's status of the repo at point (Dired without Magit)."
	(interactive)
	(let ((repo (kc/repo-status--repo-at-point)))
		(if (fboundp 'magit-status)
				(magit-status repo)
			(dired repo))))

(defun kc/repo-status-dired ()
	"Open the repo at point in Dired."
	(interactive)
	(dired (kc/repo-status--repo-at-point)))

(defun kc/repo-status-toggle-clean ()
	"Hide or show the repos with nothing to report."
	(interactive)
	(if (memq 'kc/repo-status-clean buffer-invisibility-spec)
			(remove-from-invisibility-spec 'kc/repo-status-clean)
		(add-to-invisibility-spec 'kc/repo-status-clean))
	(force-mode-line-update))

(defvar-keymap kc/repo-status-mode-map
	:parent special-mode-map
	"RET" #'kc/repo-status-magit
	"d" #'kc/repo-status-dired
	"n" #'kc/repo-status-next
	"p" #'kc/repo-status-previous
	"c" #'kc/repo-status-toggle-clean)

(define-derived-mode kc/repo-status-mode special-mode "Repo-Status"
	"Git status of each repo under a folder, filled in as git finishes.
\\{kc/repo-status-mode-map}"
	(setq-local revert-buffer-function
							(lambda (&rest _) (kc/repo-status--start)))
	(setq-local header-line-format '(:eval (kc/repo-status--header)))
	(setq-local truncate-lines t)
	;; The default, t, would hide clean repos whatever the toggle says.
	(setq buffer-invisibility-spec
				(and kc/repo-status-hide-clean (list 'kc/repo-status-clean))))

;; Evil's normal state would take RET, n, p, d, c, g and q.
(with-eval-after-load 'evil
	(evil-set-initial-state 'kc/repo-status-mode 'emacs))

(defun kc/repo-status (&optional root)
	"Show the Git status of every repo under ROOT, filled in as git finishes.
ROOT defaults to `kc/repo-status-root'; with a prefix argument, ask."
	(interactive
	 (list (if current-prefix-arg
						 (read-directory-name "Repos under: " kc/repo-status-root nil t)
					 kc/repo-status-root)))
	(let ((buf (get-buffer-create "*Repo Status*")))
		(with-current-buffer buf
			(unless (derived-mode-p 'kc/repo-status-mode)
				(kc/repo-status-mode))
			(setq kc/repo-status--root
						(file-name-as-directory (expand-file-name (or root kc/repo-status-root))))
			(kc/repo-status--start))
		(pop-to-buffer-same-window buf)))

(provide 'repo-status)
;;; 28.repo-status.el ends here
