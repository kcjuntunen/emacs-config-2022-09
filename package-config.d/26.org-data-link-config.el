;;; 26.org-data-link-config.el --- Org links to data: URIs.  -*- lexical-binding: t; -*-

;;; Commentary:

;; Pasting HTML that holds images (`yank-media', see
;; 25.org-yank-html-config.el) gives links like
;; [[data:image/png;base64,...]], with the whole image in the link.
;; Org has no "data" link type, so it read those as fuzzy (internal)
;; links: no export showed them as images, and neither did the buffer.
;; This adds the type:
;; - HTML export writes an <img> with the data URI.
;; - Org-derived exports (ox-pandoc's docx, ...) get a file: link to a
;;   decoded copy of the image, which pandoc embeds.
;; - `org-link-preview' (C-c C-x C-v) shows the image in the buffer.
;; - `C-c C-o' opens the decoded copy.
;; Decoded copies are cached in `kc/org-data-link-directory', named by a
;; hash of the link, so the .org file stays self-contained.
;;
;; Pasting a clipboard image with `yank-media' (C-c C-x y) also embeds it
;; as a data: link, in place of Org's own handler, which attaches a file.

;;; Code:

(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-link-preview-file "ol" (ov path link))
(declare-function org-link-preview-region "ol" (&optional include-linked refresh beg end))
(declare-function org-export-derived-backend-p "ox" (backend &rest backends))
(declare-function url-unhex-string "url-util" (str &optional allow-newlines))

(defvar kc/org-data-link-directory
	(expand-file-name "org-data-links/" temporary-file-directory)
	"Where images decoded from data: links are written.")

(defun kc/org-data-link--decode (path)
	"Return the bytes in the data: link PATH (the part after \"data:\").
Return nil when PATH is malformed."
	(when-let* ((comma (string-search "," path)))
		(let ((meta (substring path 0 comma))
					(payload (substring path (1+ comma))))
			(if (string-suffix-p ";base64" meta)
					(ignore-errors (base64-decode-string payload))
				(require 'url-util)
				(url-unhex-string payload)))))

(defun kc/org-data-link-file (path)
	"Write the image in the data: link PATH to a file and return its name.
The extension follows the image's actual format, which may differ from
the declared MIME type (Outlook labels GIFs image/png).  Return nil when
PATH is not an image."
	(when-let* (((string-match "\\`image/\\([^;,+]+\\)" path))
							(subtype (match-string 1 path))
							(bytes (kc/org-data-link--decode path)))
		(let* ((ext (pcase (image-type-from-data bytes)
									('nil subtype)
									('jpeg "jpg")
									(type (symbol-name type))))
					 (file (expand-file-name (concat (sha1 path) "." ext)
																	 kc/org-data-link-directory)))
			(unless (file-exists-p file)
				(make-directory kc/org-data-link-directory t)
				(let ((coding-system-for-write 'no-conversion))
					(write-region bytes nil file nil 'silent)))
			file)))

(defun kc/org-data-link-export (path desc backend &optional _info)
	"Export the data: link PATH with description DESC for BACKEND.
HTML gets an <img>; Org-derived backends (ox-pandoc) get a file: link
to a decoded copy.  Others get their default."
	(require 'ox)
	(cond
	 ((org-export-derived-backend-p backend 'html)
		(format "<img src=\"data:%s\" alt=\"%s\" />"
						(string-replace "\"" "%22" path)
						(string-replace "\"" "&quot;" (or desc ""))))
	 ((org-export-derived-backend-p backend 'org)
		(when-let* ((file (kc/org-data-link-file path)))
			(format "[[file:%s]]" file)))))

(defun kc/org-data-link-preview (ov path link)
	"Show the image in the data: link PATH in overlay OV for LINK.
The `:preview' function for data: links."
	(when-let* ((file (kc/org-data-link-file path)))
		(org-link-preview-file ov file link)))

(defun kc/org-data-link-follow (path _arg)
	"Open a decoded copy of the image in the data: link PATH."
	(find-file (or (kc/org-data-link-file path)
								 (user-error "Not an image data: link"))))

(defun kc/org-yank-image-as-data (mimetype data)
	"Insert the clipboard image DATA, of type MIMETYPE, as a data: link.
A `yank-media' handler.  The link is labelled with the image's actual
format, and is previewed in a graphical frame."
	(let* ((bytes (if (multibyte-string-p data)
										(encode-coding-string data 'emacs-internal)
									data))
				 (mime (pcase (image-type-from-data bytes)
								 ('nil (symbol-name mimetype))
								 ('svg "image/svg+xml")
								 (type (format "image/%s" type))))
				 (start (point)))
		(insert "[[data:" mime ";base64," (base64-encode-string bytes t) "]]")
		(when (display-graphic-p)
			(org-link-preview-region nil nil start (point)))))

(defun kc/org-register-yank-image-as-data ()
	"Let `yank-media' paste images into this Org buffer as data: links."
	(when (fboundp 'yank-media-handler)
		(yank-media-handler "image/.*" #'kc/org-yank-image-as-data)))

(add-hook 'org-mode-hook #'kc/org-register-yank-image-as-data)

(with-eval-after-load 'ol
	(org-link-set-parameters "data"
													 :export #'kc/org-data-link-export
													 :preview #'kc/org-data-link-preview
													 :follow #'kc/org-data-link-follow))

(provide 'org-data-link-config)
;;; 26.org-data-link-config.el ends here
