;;; emacs-config.el --- General GNU Emacs settings.   -*- lexical-binding: t; -*-

;; Copyright (C) 2022  K. C. Juntunen

;; Author: K. C. Juntunen <k.c.juntunen@yorkwwt.com>
;; Keywords: lisp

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

;; 

;;; Code:
(defun kc/set-up-emacs ()
	(setq-default blink-cursor-delay .2
								blink-cursor-interval .2
								blink-cursor-blinks 10000
								custom-file "~/.personal.el"
								tab-width 2
								fill-column 78
								column-number-mode t
								delete-by-moving-to-trash t
								vc-follow-symlinks t
								ring-bell-function 'ignore
								indent-tabs-mode t
								scroll-step 1
								sentence-end-double-space nil
								scroll-margin 0
								scroll-conservatively 100000
								scroll-preserve-screen-position 1
								show-paren-delay 0
								make-backup-files nil
								auto-save-default nil
								;; initial-frame-alist
								;; '((top . 1) (left . -1920) (width . 85) (height . 55))
								inhibit-startup-screen t)
	(blink-cursor-mode)
	(savehist-mode t)
	(electric-pair-mode t)
	(delete-selection-mode t)
	(global-auto-revert-mode t)
	(prefer-coding-system 'utf-8)
	(set-language-environment 'utf-8)
	(add-hook 'prog-mode-hook 'display-line-numbers-mode)
	(add-hook 'text-mode-hook 'flyspell-mode)
	(add-hook 'text-mode-hook 'display-line-numbers-mode)
	(if at-work
			(add-hook 'text-mode-hook 'auto-fill-mode)
		(add-hook 'text-mode-hook 'visual-line-mode))
	(global-set-key (kbd "C-c d") 'ediff-buffers)
	(if (not kc/quiet-message)
			(message "kc/set-up-emacs has been executed")))

;; This is here so PLINK can find my private key.
(when (not at-work)
	(eval-after-load "tramp"
		'(setf (cadr (assq 'tramp-login-args (cdr (assoc "plink" tramp-methods))))
					 '(("-l" "%u") ("-P" "%p") ("-i ~/.ssh/id_rsa.ppk")
						 ("-ssh") ("-t") ("%h") ("\"")
						 ("env 'TERM=dumb' 'PROMPT_COMMAND=' 'PS1=#$ '") ("/bin/sh") ("\"")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; simple package config
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun kc/save-org-buffers--transclusion-safe-p ()
	"Non-nil unless org-transclusion is on but its save hooks are gone.
Live-sync removes `org-transclusion-before-save-buffer' from the
buffer-local `before-save-hook'.  Saving then would write the
transcluded text inline in place of its #+transclude: keyword."
	(or (not (bound-and-true-p org-transclusion-mode))
			(memq 'org-transclusion-before-save-buffer before-save-hook)))

(defun kc/save-org-buffers ()
	(message "Saving Org buffers @ %s" (format-time-string "%H:%M:%S"))
	(save-some-buffers t
										 (lambda ()
											 (let* ((year (format-time-string "%Y"))
															(searchstring (format ".*org/%s.*" year)))
												 (and (eq major-mode 'org-mode)
															(string-match-p searchstring buffer-file-name)
															(or (kc/save-org-buffers--transclusion-safe-p)
																	(progn
																		(message "Not auto-saving %s: transclusion save hooks are off (live-sync?)"
																						 (buffer-name))
																		nil)))))))

(defun kc/fix-windows-paths-on-yank (orig-fun &rest args)
  (let* ((raw (current-kill 0 t))
         (text (car (split-string raw "\n" nil "\""))))
    (cond
     ((string-match-p "^\\([A-Z]:\\|\\\\\\).*" text)
      (let* ((converted (replace-regexp-in-string "\\\\" "/" text)))
        (kill-new converted)
        (apply orig-fun args)
        (kill-new raw)))
     (t
      (apply orig-fun args)))))

(if (not (eq system-type 'windows-nt))
		(message "Don't have to worry about a broken OS.")
	(message "Bad OS. Deploying data loss prevention measures.")
	(run-with-idle-timer 30 t #'kc/save-org-buffers)
	(add-function :after after-focus-change-function #'kc/save-org-buffers))

(defun kc/extract-unique-matches (regexp)
  "Extract all matches for REGEXP in current buffer into *Rx-Matches*, deduped."
  (interactive "sRegexp: ")
  (let ((out (get-buffer-create "*Rx-Matches*")))
    (with-current-buffer out
      (erase-buffer))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (let ((m (match-string 0)))   ;; capture in source buffer
          (with-current-buffer out
            (goto-char (point-max))
            (insert m "\n")))))
    (with-current-buffer out
      (goto-char (point-min))
      (delete-duplicate-lines (point-min) (point-max)))
    (pop-to-buffer out)))

(when (and (executable-find "hunspell")
					 (string-equal system-type "darwin"))
	(setq ispell-program-name "hunspell")
	(setq ispell-dictionary "en_US")
	(setenv "DICPATH" (concat (getenv "HOME") "/Library/Spelling")))

(when (and (executable-find "hunspell")
					 (string-equal system-type "windows-nt"))
	(setenv "DICTIONARY" "en_US")
	(setenv "DICPATH" "C:/Users/k.c.juntunen/Documents/Spelling")
	(require 'ispell)
	(setq ispell-program-name "hunspell")
	(setq ispell-dictionary "en_US")
	(setq ispell-hunspell-dict-paths-alist
				'(("en_US" "C:/Users/k.c.juntunen/Documents/Spelling/en_US.aff"))))

(setq package-gnupg-directory
      "c:/Users/k.c.juntunen/.gnupg")

;; Override if Emacs still computed a bad path
(setq package--gnupg-dir package-gnupg-directory)
(kc/set-up-emacs)

(global-hl-line-mode)

;; Follow a project's .editorconfig (indent style and size, line
;; endings, final newline).  Language servers like csharp-ls read the
;; same file, so Emacs and their edits agree.
(editorconfig-mode 1)
;; With evil loaded, editorconfig also sets `evil-shift-width', which
;; isn't marked safe, so Emacs asks before applying any of the settings.
(put 'evil-shift-width 'safe-local-variable #'integerp)

(defun kc/update-location ()
  "Asynchronously set `calendar-latitude' and `calendar-longitude'."
  (interactive)
  (let* ((cli (executable-find "CoreLocationCLI"))
         (ip-cmd "curl -sf --max-time 5 https://ipinfo.io/loc | tr ',' ' '")
         (cmd (if cli
                  (format "%s --format '%%latitude %%longitude' 2>/dev/null || %s"
                          (shell-quote-argument cli) ip-cmd)
                ip-cmd))
         (buf (generate-new-buffer " *location*")))
    (make-process
     :name "location"
     :buffer buf
     :command (list "sh" "-c" cmd)
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (let* ((out (string-trim
                      (with-current-buffer (process-buffer proc)
                        (buffer-string))))
                (parts (split-string out)))
           (if (and (= (length parts) 2)
                    (string-match-p "\\`-?[0-9.]+\\'" (car parts))
                    (string-match-p "\\`-?[0-9.]+\\'" (cadr parts)))
               (progn
                 (setq calendar-latitude (string-to-number (car parts))
                       calendar-longitude (string-to-number (cadr parts)))
                 (message "Location: %.4f, %.4f"
                          calendar-latitude calendar-longitude))
             (message "Could not determine location (got: %S)" out))
           (kill-buffer (process-buffer proc))))))))

(kc/update-location)

(provide 'emacs-config)
;;; emacs-config.el ends here
