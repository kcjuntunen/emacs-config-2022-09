;; -*- lexical-binding: t; -*-
(setq utf-translate-cjk-mode nil) ; disable CJK coding/encoding (Chinese/Japanese/Korean characters)
(set-language-environment 'utf-8)
(set-keyboard-coding-system 'utf-8-mac) ; For old Carbon emacs on OS X only
(setq locale-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-selection-coding-system
 (if (eq system-type 'windows-nt)
		 'utf-16-le  ;; https://rufflewind.com/2014-07-20/pasting-unicode-in-emacs-on-windows
	 'utf-8))
(prefer-coding-system 'utf-8)
;; New files get LF, not Windows' CRLF (see .gitattributes).
(setq-default buffer-file-coding-system 'utf-8-unix)

(when (or (eq system-type 'windows-nt) (eq system-type 'msdos))
	(when at-work
		;; PATH comes from Windows (user PATH, set up 2026-11-05).  Windows
		;; puts the machine PATH first, and that has System32 (find.exe) and
		;; C:/Program Files/Git, so programs where the copy matters are
		;; pinned here instead.
		(setq find-program "C:/Users/k.c.juntunen/opt/PortableGit/usr/bin/find.exe"
					grep-program "C:/Users/k.c.juntunen/opt/PortableGit/bin/rg.exe"
					magit-git-executable "C:/Users/k.c.juntunen/opt/PortableGit/bin/git.exe"
					vc-git-program "C:/Users/k.c.juntunen/opt/PortableGit/bin/git.exe"
					diff-command "C:/Users/k.c.juntunen/opt/PortableGit/bin/git.exe diff --no-index")
		;; EPG ignores `epg-gpg-program' unless it was set through Customize
		;; (`setq' and `setopt' don't count) and falls back to the first gpg
		;; on PATH: Git's MSYS gpg, which can't handle c:/ paths.
		(customize-set-variable
		 'epg-gpg-program
		 "C:/Users/k.c.juntunen/opt/gnupg-portable-win32-2.4.3-12/app/bin/gpg.exe"))
	(when (not at-work)
		;; (setenv "PATH" (concat "C:/Users/k.c.juntunen/bin/PortableGit/usr/bin" (getenv "PATH")))
		(setq find-program "c:/\"Program Files\"/Git/usr/bin/find.exe"
					grep-program "c:/ProgramData/chocolatey/bin/rg.exe")))

;; Org's capture menu and capture buffers open full-width at the bottom of
;; the frame, whatever windows are open: `below' split the selected window,
;; so a narrow or short window gave a menu too small to read.  *Capture*
;; shows while a template's prompts are answered; CAPTURE-<file> is the
;; capture itself.
(add-to-list 'display-buffer-alist
						 '("\\`\\*Org Select\\*\\'"
							 (display-buffer-in-direction)
							 (direction . bottom)
							 (window-height . fit-window-to-buffer)))

(add-to-list 'display-buffer-alist
						 '("\\`\\(?:CAPTURE-\\|\\*Capture\\*\\)"
							 (display-buffer-in-direction)
							 (direction . bottom)
							 (window-height . 0.4)))

(when (eq system-type 'windows-nt)
	(setq explicit-shell-file-name "C:/Windows/System32/WindowsPowerShell/v1.0/powershell.exe"
				explicit-powershell.exe-args '("-InputFormat" "Text")))

(defun find-first-non-ascii-char ()
  "Find the first non-ascii character from point onwards."
  (interactive)
  (let (point)
    (save-excursion
      (setq point
            (catch 'non-ascii
              (while (not (eobp))
                (or (eq (char-charset (following-char))
                        'ascii)
                    (throw 'non-ascii (point)))
                (forward-char 1)))))
    (if point
        (goto-char point)
      (message "No non-ascii characters."))))

(defvar-local my-minibuffer-font-remap-cookie nil
  "The current face remap of `my-minibuffer-set-font'.")

(defface my-minibuffer-default
  '((t :height 0.8))
  "Face for the minibuffer and the Completions.")

(defun my-minibuffer-set-font ()
  (setq-local my-minibuffer-font-remap-cookie
              (face-remap-add-relative 'default 'my-minibuffer-default)))

(use-package sparkweather
	:vc (:url "https://github.com/aglet/sparkweather" :rev :newest)
	:ensure t
	:after calendar
	:config
	(setq
		sparkweather-temperature-unit 'fahrenheit
		sparkweather-time-windows
		'(("Lunch" 12 13)
			 ("Commute" 16 17))))

(add-hook 'minibuffer-mode-hook #'my-minibuffer-set-font)

(provide 'win-config)
