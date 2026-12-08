;;; 27.print-config.el --- Printing on the work machine.  -*- lexical-binding: t; -*-

;;; Commentary:

;; Windows has no lpr, so Emacs writes print jobs straight to
;; `printer-name' / `ps-printer-name'.  Left unset, it writes to the
;; default printer's port, which for a network (WSD) printer is not
;; writable: Emacs treats the port name as a file in c:/ and fails with
;; "Permission denied".
;;
;; Instead, send jobs to the printer's local share.  The spooler passes
;; the raw data through to the printer, which understands both plain
;; text and PostScript.  The printer must be shared under
;; `kc/print-share-name' (Printer properties > Sharing).

;;; Code:

(defvar ps-printer-name)

(when (and at-work (eq system-type 'windows-nt))
	(defvar kc/print-share-name "HP477"
		"Share name of the printer Emacs prints to.")

	(let ((share (concat "//localhost/" kc/print-share-name)))
		(setq printer-name share
					ps-printer-name share)))

;;; 27.print-config.el ends here
