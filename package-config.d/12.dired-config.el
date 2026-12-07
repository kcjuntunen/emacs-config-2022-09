;; -*- lexical-binding: t; -*-
(require 'dired)

(if (eq system-type 'windows-nt)
		(message "dired-async is broken in Windows")
	(require-package 'async)
	(require 'dired-async)
	(dired-async-mode 1))

(add-hook 'dired-mode-hook
					(lambda ()
						(dired-hide-details-mode)
						;; (hl-line-mode 1)
						(when (display-graphic-p)
							(text-scale-decrease 1))
						(if (not (or (string-equal (buffer-name) "workarea")
										(string-equal (buffer-name) "fastrack")))
								t
							(auto-revert-mode 1)
							(dired-sort-toggle))))

(if (not (string-equal system-type "darwin"))
		(setq dired-listing-switches "-alhGF --dired --group-directories-first")
	(setq dired-listing-switches "-alh"))
;; (setq dired-listing-switches "-alF --group-directories-first")

;; When gzip fails on a file (e.g. a name Windows can't pass to it),
;; `dired-compress-file' assumes the old `compress' ran and returns
;; FILE.z, which doesn't exist.  `dired-compress' then reverts the
;; buffer mid-walk, the walk restarts from the top with the marks on the
;; new names, and Z compresses and uncompresses the same files forever.
;; Report the failure instead.
(defun kc/dired-compress-file-check (orig file)
	"Return nil if ORIG claims to have made FILE.z but didn't."
	(let ((new (funcall orig file)))
		(if (and new
						 (string= new (concat file ".z"))
						 (not (file-exists-p new)))
				(progn (dired-log "Failed to compress %s\n" file) nil)
			new)))

(with-eval-after-load 'dired-aux
	(advice-add 'dired-compress-file :around #'kc/dired-compress-file-check))

;;; Zip and 7z on Windows

;; Emacs can't pass non-ASCII names on a Windows command line intact, so
;; with 7-Zip no file name goes on it: `c' hands 7za the marked files in
;; a UTF-8 list file and writes the archive under a temporary ASCII name,
;; and `Z' passes the 8.3 short names of the archive and the folder.

(defvar kc/7za-program "C:/Users/k.c.juntunen/opt/7z2606-extra/x64/7za.exe"
	"Standalone 7-Zip, used by Dired for .zip and .7z files.")

(defconst kc/7za-archive-regexp "\\.\\(?:7z\\|zip\\)\\'")

(defun kc/7za-usable-p (file)
	(and (eq system-type 'windows-nt)
			 (file-executable-p kc/7za-program)
			 (not (file-remote-p file))
			 (let (case-fold-search) (string-match-p kc/7za-archive-regexp file))))

(defun kc/7za-short-name (file)
	(or (w32-short-file-name file) file))

(defun kc/7za-run (dir &rest args)
	"Run 7za in DIR with ARGS; signal an error showing its output on failure."
	(with-current-buffer (get-buffer-create " *7za output*")
		(erase-buffer)
		(let* ((default-directory (file-name-as-directory (kc/7za-short-name dir)))
					 (status (apply #'call-process kc/7za-program nil t nil
													"-bso0" "-bsp0" "-y" args)))
			(unless (eql status 0)
				(error "7za failed (%s): %s" status (string-trim (buffer-string)))))))

(defun kc/dired-7za-compress-to (orig)
	"Make .zip and .7z archives with 7za; leave other formats to ORIG."
	(let* ((in-files (dired-get-marked-files nil nil nil nil t))
				 (out-file (expand-file-name (read-file-name "Compress to: "))))
		(if (not (kc/7za-usable-p out-file))
				(cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) out-file)))
					(funcall orig))
			(when (or (not (file-exists-p out-file))
								(y-or-n-p (format "%s exists, overwrite?"
																	(abbreviate-file-name out-file))))
				(let* ((out-dir (file-name-directory out-file))
							 (tmp (expand-file-name (concat (make-temp-name "kc-7za-")
																							(file-name-extension out-file t))
																			(kc/7za-short-name out-dir)))
							 (list-file (make-temp-file "kc-7za-" nil ".txt")))
					(unwind-protect
							(progn
								(let ((coding-system-for-write 'utf-8-unix))
									(write-region (mapconcat #'file-relative-name in-files "\n")
																nil list-file nil 'silent))
								(kc/7za-run default-directory "a" "-scsUTF-8" tmp
														(concat "@" (kc/7za-short-name list-file)))
								(rename-file tmp out-file t))
						(delete-file list-file)
						(when (file-exists-p tmp) (delete-file tmp)))
					(dired-add-file out-file)
					(message (ngettext "Compressed %d file to %s" "Compressed %d files to %s"
														 (length in-files))
									 (length in-files) (file-name-nondirectory out-file))))
			(dired-post-do-command))))

(defun kc/dired-7za-compress-file (orig file)
	"Extract .zip and .7z archives with 7za; leave other files to ORIG."
	(if (not (kc/7za-usable-p file))
			(funcall orig file)
		(let ((out-dir (file-name-as-directory (file-name-sans-extension file))))
			(make-directory out-dir t)
			(kc/7za-run (file-name-directory file) "x" "-aoa"
									(concat "-o" (kc/7za-short-name out-dir))
									(kc/7za-short-name file))
			out-dir)))

;; Without 7-Zip, fall back to Windows' bundled bsdtar, which reads and
;; writes both formats (-a picks the format from the suffix) but crashes
;; on some names and only gets names in the ANSI code page.  Use its full
;; path, because Git's GNU tar comes first on `exec-path' and can't.
;; When extracting, %o is a folder named after the archive; bsdtar won't
;; create it, so cmd's mkdir does (quietly, if it exists).
(when (eq system-type 'windows-nt)
	(with-eval-after-load 'dired-aux
		(advice-add 'dired-do-compress-to :around #'kc/dired-7za-compress-to)
		(advice-add 'dired-compress-file :around #'kc/dired-7za-compress-file)
		(let* ((bsdtar (shell-quote-argument
										(expand-file-name "System32/tar.exe" (getenv "SystemRoot"))))
					 (pack (concat bsdtar " -a -cf %o %i"))
					 (unpack (concat "mkdir %o 2>nul & " bsdtar " -xf %i -C %o")))
			(dolist (re '("\\.zip\\'" "\\.7z\\'"))
				(setf (alist-get re dired-compress-files-alist nil nil #'equal) pack)
				(setf (alist-get re dired-compress-file-suffixes nil nil #'equal)
							(list "" unpack))))))

(defun kc/vpn-active-p ()
	"Return non-nil if VPN-looking interface has IPV4 address."
	(seq-some (lambda (iface)
							(string-match-p
								(rx bos (or "tun" "tap" "wg" "ppp" "utun" "ipsec" "cscotun" "gpd" "ifx"))
								(car iface)))
		(network-interface-list nil 'ipv4)))

(defvar kc/network-drives nil
  "Drive letters that are network mounts, e.g. (\"Z:\" \"Y:\").")

(defun kc/detect-network-drives ()
  "Return mapped network drive letters from `net use`."
  (when (eq system-type 'windows-nt)
    (with-temp-buffer
      (ignore-errors (call-process "net" nil t nil "use"))
      (goto-char (point-min))
      (let (drives)
        (while (re-search-forward "\\b\\([A-Za-z]:\\)\\s-+\\\\\\\\" nil t)
          (push (upcase (match-string 1)) drives))
        drives))))

(setq kc/network-drives (kc/detect-network-drives))

;; Windows-only; keeps the byte compiler quiet on macOS and Linux.
(declare-function w32-shell-execute "w32fns.c")

(defvar kc/dired-terminal-mac-app "Terminal"
	"The macOS app `kc/dired-terminal' opens, as `open -a' names it.")

(defvar kc/dired-terminal-linux-programs
	'("x-terminal-emulator" "gnome-terminal" "konsole" "xfce4-terminal" "xterm")
	"Terminals `kc/dired-terminal' tries on Linux, after $TERMINAL.")

(defun kc/dired-terminal ()
	"Open a new terminal window in the directory at point.
On a directory line, that's the directory; anywhere else, it's the
directory the Dired buffer is showing.  Like \\`E' (`dired-do-open')
on a directory, but for a shell instead of a file manager.

Windows opens PowerShell; macOS opens `kc/dired-terminal-mac-app';
Linux opens $TERMINAL, or the first of `kc/dired-terminal-linux-programs'
that's installed."
	(interactive)
	(let* ((file (dired-get-filename nil t))
				 (default-directory
					(file-name-as-directory
					 (if (and file (file-directory-p file)) file default-directory))))
		(when (file-remote-p default-directory)
			(user-error "Can't open a local terminal on a remote directory"))
		(pcase system-type
			('windows-nt
			 ;; ShellExecute starts the program in `default-directory', so the
			 ;; path never has to be quoted onto a command line.
			 (w32-shell-execute "open" "powershell.exe" "-NoLogo"))
			('darwin
			 ;; Given a folder, `open -a' starts the terminal app's new window there.
			 (call-process "open" nil 0 nil "-a" kc/dired-terminal-mac-app
										 (expand-file-name default-directory)))
			(_
			 ;; Terminals start their shell in the directory they're run from.
			 (let ((term (seq-find #'executable-find
														 (delq nil (cons (getenv "TERMINAL")
																						 kc/dired-terminal-linux-programs)))))
				 (unless term
					 (user-error "No terminal found; set $TERMINAL"))
				 (call-process term nil 0 nil))))))

;; P for "prompt": a command prompt here.  It was `dired-do-print'.
(define-key dired-mode-map (kbd "P") #'kc/dired-terminal)

(defun kc/network-dir-p (dir)
  (let ((dir (expand-file-name dir)))
    (or (file-remote-p dir)                  ; TRAMP
        (string-prefix-p "//" dir)           ; UNC
        (seq-some (lambda (d) (string-prefix-p d dir t))
                  kc/network-drives))))      ; mapped drives

(defun kc/maybe-nerd-icons-dired ()
	(let ((want (and (display-graphic-p)
								(not (and (kc/network-dir-p default-directory)
											 (kc/vpn-active-p)))
								(< (save-restriction (widen)
										 (count-lines (point-min) (point-max)))
									1000))))
		(unless (eq want (bound-and-true-p nerd-icons-dired-mode))
			(nerd-icons-dired-mode (if want 1 -1)))))

(use-package nerd-icons
  :ensure t)

(use-package nerd-icons-dired
	:vc (:url "https://github.com/rainstormstudio/nerd-icons-dired" :rev :newest)
	:ensure t
	:config
	(let ((nerd-font (if (eq system-type 'windows-nt) "Monaspace Radon NF Medium" "JetBrainsMono Nerd Font")))
		(setq nerd-icons-font-family nerd-font)
		;; Point the icon ranges straight at the symbols font, so Emacs doesn't search
		(set-fontset-font t '(#xe000 . #xf8ff)   nerd-font)
		(set-fontset-font t '(#xf0000 . #xfffff) nerd-font)

		;; Windows: keep font caches instead of compacting them (big help there)
		(setq inhibit-compacting-font-caches t))
	(add-hook 'dired-after-readin-hook #'kc/maybe-nerd-icons-dired))

(provide 'dired-config)
