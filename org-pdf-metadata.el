;;; org-pdf-metadata.el --- Apply PDF TOC, metadata, and page labels from Org subtrees -*- lexical-binding: t; -*-

;; Author: Your Name
;; Version: 1.5
;; Package-Requires: ((emacs "27.1") (org "9.3"))
;; Keywords: outlines, files, pdf, org

;;; Commentary:

;; Apply PDF metadata (Title, Author), Bookmark outlines (`pdftk'), and
;; logical `/PageLabels' (`qpdf') directly from Org mode subtrees.
;;
;; External System Dependencies:
;;   - `pdftk' (e.g., `pdftk-java'):
;;     Dumps existing PDF Info dictionaries and injects updated Title,
;;     Author, and Bookmark outline trees (`update_info_utf8').
;;   - `qpdf' (version 11.0+ required for `--json' and `--update-from-json'):
;;     Injects logical `/PageLabels' (such as Roman numerals `i, ii' for
;;     front matter followed by Arabic numerals `1, 2' for main content).

;;   Optional cover-creation tools, used by `my/org-subtree-add-pdf-cover' (tested on listed versions):
;;   - `img2pdf' (version 0.5+):
;;     Produces a PDF file from a list of raster images.
;;   - `pdfinfo' (`poppler-utils' version 24+): Gets information of PDF documents
;;   - `dwebp' (`webp' version 1.3.2+): Decodes WebP image files to PNG format
;;
;; Commands:
;;   - `my/org-subtree-apply-pdf-metadata':
;;     Update the PDF associated with the book subtree at point (works at any
;;     nesting depth and inherits properties like `:PDF_AUTHOR:' from parent
;;     collection headings).  Use `C-u' to re-prompt for saved properties.
;;   - `my/org-buffer-apply-all-pdf-metadata':
;;     Batch-update every book subtree defining `:PDF_FILE:' in the current
;;     buffer (or active region).

;;; Code:

(require 'org)
(require 'json)
(require 'mupdf-jump)

(defgroup org-pdf-metadata nil
  "Apply and extract PDF metadata, bookmarks, and page labels from Org mode."
  :group 'org
  :prefix "org-pdf-metadata-")

(defcustom org-pdf-metadata-backup 'once
  "Whether to back up target PDFs before modifying them.
- `once': Create a `.bak' copy only if one does not already exist (preserves
  the pristine original across multiple edits).
- `always': Overwrite the `.bak' copy before every update.
- nil: Do not create backups."
  :type '(choice (const :tag "Once (preserve pristine original)" once)
                 (const :tag "Always (overwrite backup on each run)" always)
                 (const :tag "Never" nil))
  :group 'org-pdf-metadata)

(defun my/pdf--maybe-backup (pdf-path)
  "Create a `.bak' copy of PDF-PATH according to `org-pdf-metadata-backup'."
  (when org-pdf-metadata-backup
    (let ((backup-path (concat pdf-path ".bak")))
      (when (or (eq org-pdf-metadata-backup 'always)
                (not (file-exists-p backup-path)))
        (copy-file pdf-path backup-path t t)))))

;;;###autoload
(defun my/org-subtree-open-pdf ()
  "Open the current subtree's `:PDF_FILE:' using `my/mupdf-jump-global'.
If `:PDF_FILE:' is unset or the target file does not exist, prompt for a
PDF file, save it to `:PDF_FILE:' on the book root heading, and open it.
If point is on a chapter heading with a trailing page number, pre-select
that chapter in the completion list."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))
  (let* ((raw-here (when (org-at-heading-p)
                     (string-trim (substring-no-properties (org-get-heading t t t t)))))
         (chapter-title (when (and raw-here
                                   (string-match "^\\(.*?\\)\\s-+\\([0-9]+\\)$" raw-here))
                          (match-string 1 raw-here))))
    (save-excursion
      (my/pdf--goto-book-root)
      (let* ((prop-file (org-entry-get nil "PDF_FILE" t))
             (pdf-path
              (if (and prop-file (file-exists-p (expand-file-name prop-file)))
                  (expand-file-name prop-file)
                (let ((chosen (read-file-name
                               (if prop-file
                                   (format "PDF not found (%s); select PDF file: " prop-file)
                                 "Target PDF file: ")
                               (when prop-file (file-name-directory prop-file))
                               nil t nil
                               (lambda (f)
                                 (or (file-directory-p f)
                                     (string-suffix-p ".pdf" f t))))))
                  (org-set-property "PDF_FILE" chosen)
                  (expand-file-name chosen)))))
        (my/mupdf-jump-global pdf-path chapter-title)))))

(defun my/pdf--parse-page-labels (spec)
  "Convert a shorthand string SPEC like \"0:r, 1:D:1\" into a PDF /Nums vector."
  (let ((rules (split-string spec "," t "[ \t\n\r]+"))
        (nums '()))
    (dolist (rule rules)
      (let* ((parts (split-string rule ":" t "[ \t]+"))
             (idx   (string-to-number (nth 0 parts)))
             (style (nth 1 parts))
             (start (when (nth 2 parts) (string-to-number (nth 2 parts))))
             (dict  `((/S . ,(concat "/" style)))))
        (when start
          (setq dict (append dict `((/St . ,start)))))
        (setq nums (append nums (list idx dict)))))
    (vconcat nums)))

(defun my/pdf--apply-page-labels-qpdf (pdf-path label-spec)
  "Inject /PageLabels defined by LABEL-SPEC into PDF-PATH using qpdf."
  (unless (executable-find "qpdf")
    (user-error "qpdf executable not found in PATH"))
  (let ((tmp-json (make-temp-file "qpdf-labels-" nil ".json"))
        (tmp-pdf  (make-temp-file "qpdf-out-" nil ".pdf"))
        (tmp-err  (make-temp-file "qpdf-err-" nil ".txt"))
        (nums-vec (my/pdf--parse-page-labels label-spec)))
    (unwind-protect
        (progn
          (unless (zerop (call-process "qpdf" nil `(:file ,tmp-json) nil
                                       "--json" pdf-path))
            (error "qpdf --json failed on %s" pdf-path))

          (let ((labels-json (json-serialize `((/Nums . ,nums-vec)))))
            (with-temp-file tmp-json
              (insert-file-contents tmp-json)
              ;; Remove any pre-existing "/PageLabels": { ... } entry using balanced sexp parsing
              (goto-char (point-min))
              (while (re-search-forward "\"/PageLabels\"[ \t\n\r]*:[ \t\n\r]*" nil t)
                (let ((beg (match-beginning 0)))
                  (forward-sexp) ; jumps cleanly over the entire { ... } dictionary
                  (when (looking-at "[ \t\n\r]*,")
                    (goto-char (match-end 0)))
                  (delete-region beg (point))))
              ;; Locate the unique "/Pages": key in the root /Catalog dictionary
              (goto-char (point-min))
              (unless (re-search-forward "\"/Pages\"[ \t\n\r]*:" nil t)
                (error "Could not find \"/Pages\" key in %s" tmp-json))
              (goto-char (match-beginning 0))
              (insert (format "\"/PageLabels\": %s,\n      " labels-json))))

          (unless (zerop (call-process "qpdf" nil `(:file ,tmp-err) nil
                                       pdf-path
                                       (concat "--update-from-json=" tmp-json)
                                       tmp-pdf))
            (error "qpdf --update-from-json failed: %s"
                   (with-temp-buffer
                     (insert-file-contents tmp-err)
                     (string-trim (buffer-string)))))
          (rename-file tmp-pdf pdf-path t))
      (when (file-exists-p tmp-json) (delete-file tmp-json))
      (when (file-exists-p tmp-pdf)  (delete-file tmp-pdf))
      (when (file-exists-p tmp-err)  (delete-file tmp-err)))))

(defun my/pdf--goto-book-root ()
  "Move point to the root heading of the current PDF book subtree.
If an ancestor (or current heading) has `:PDF_FILE:' set, jump to the
nearest heading defining `:PDF_FILE:'.  Otherwise, if the current heading
ends with a page number (meaning point is on a chapter heading), move up
one level to the book's parent heading."
  (org-back-to-heading t)
  (let ((found nil))
    (save-excursion
      (while (and (not found)
                  (if (org-entry-get nil "PDF_FILE" nil)
                      (setq found (point))
                    (org-up-heading-safe)))))
    (if found
        (goto-char found)
      (when (string-match-p "\\s-+[0-9]+$" (string-trim (org-get-heading t t t t)))
        (org-up-heading-safe)))))

(defun my/pdf--read-metadata (pdf-path)
  "Dump metadata from PDF-PATH via `pdftk' and return a plist.
Keys are `:title', `:author', and `:bookmarks' (a list of (LEVEL TITLE PAGE))."
  (unless (executable-find "pdftk")
    (user-error "pdftk executable not found in PATH"))
  (let* ((raw (shell-command-to-string
               (format "pdftk %s dump_data_utf8" (shell-quote-argument (expand-file-name pdf-path)))))
         (title (when (string-match "InfoBegin\nInfoKey: Title\nInfoValue: \\(.*\\)" raw)
                  (match-string 1 raw)))
         (author (when (string-match "InfoBegin\nInfoKey: Author\nInfoValue: \\(.*\\)" raw)
                   (match-string 1 raw)))
         (bookmarks '())
         (pos 0))
    (while (string-match
            "BookmarkBegin\nBookmarkTitle: \\(.*\\)\nBookmarkLevel: \\([0-9]+\\)\nBookmarkPageNumber: \\([0-9]+\\)"
            raw pos)
      (setq pos (match-end 0))
      (push (list (string-to-number (match-string 2 raw))
                  (match-string 1 raw)
                  (string-to-number (match-string 3 raw)))
            bookmarks))
    (list :title title
          :author author
          :bookmarks (nreverse bookmarks))))

;;;###autoload
(defun my/org-import-pdf-bookmarks (pdf-file &optional shift)
  "Extract metadata and bookmarks from PDF-FILE into an Org subtree at point.
If point is currently on an Org heading, attaches `:PROPERTIES:' to that
heading and inserts child chapters underneath it; otherwise creates a new
top-level heading.  SHIFT is subtracted from each bookmark's physical page
number (so round-tripping with `:PDF_SHIFT:' reproduces the original pages)."
  (interactive
   (list (read-file-name "Import bookmarks from PDF: " nil nil t nil
                         (lambda (f)
                           (or (file-directory-p f)
                               (string-suffix-p ".pdf" f t))))
         (read-number "Page shift to record in :PDF_SHIFT: (e.g. 0 or 1): " 0)))
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))

  (let* ((pdf-path  (expand-file-name pdf-file))
         (shift     (or shift 0))
         (meta      (my/pdf--read-metadata pdf-path))
         (title     (or (plist-get meta :title)
                        (file-name-base pdf-path)))
         (author    (or (plist-get meta :author) ""))
         (bookmarks (plist-get meta :bookmarks)))
    (when (null bookmarks)
      (user-error "No bookmarks found in %s" (file-name-nondirectory pdf-path)))

    ;; Ensure we are positioned on a book container heading
    (if (org-at-heading-p)
        (org-back-to-heading t)
      (unless (bolp) (insert "\n"))
      (insert (format "* %s\n" title))
      (forward-line -1)
      (org-back-to-heading t))

    (let ((base-level (org-outline-level)))
      ;; Populate properties drawer on the book heading
      (org-set-property "PDF_FILE" (abbreviate-file-name pdf-path))
      (org-set-property "PDF_SHIFT" (number-to-string shift))
      (org-set-property "PDF_TITLE" title)
      (unless (string-empty-p author)
        (org-set-property "PDF_AUTHOR" author))

      ;; Move past the property drawer (and any existing content) to insert children
      (org-end-of-meta-data t)
      (unless (bolp) (insert "\n"))

      (dolist (bm bookmarks)
        (let* ((bm-lvl  (nth 0 bm))
               (bm-ttl  (nth 1 bm))
               (bm-page (max 0 (- (nth 2 bm) shift)))
               (stars   (make-string (+ base-level bm-lvl) ?*)))
          (insert (format "%s %s %d\n" stars bm-ttl bm-page))))

      (message "Imported %d bookmarks from %s (shift: %+d)."
               (length bookmarks)
               (file-name-nondirectory pdf-path)
               shift))))

;;;###autoload
(defun my/org-subtree-apply-pdf-metadata (&optional force-prompt)
  "Apply PDF metadata, TOC bookmarks (pdftk), and page labels (qpdf) from subtree.
Supports books nested at any Org heading depth within collection trees.
Reads :PDF_FILE:, :PDF_SHIFT:, :PDF_TITLE:, :PDF_AUTHOR:, and :PDF_PAGE_LABELS:
\(inheriting shared properties from parent collection headings).
Prompts for missing values and saves them back to the book's root heading.
With prefix argument FORCE-PROMPT (C-u), re-prompts for all values."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))
  (unless (executable-find "pdftk")
    (user-error "pdftk executable not found in PATH"))

  (save-excursion
    (my/pdf--goto-book-root)

    (let* ((prop-file   (org-entry-get nil "PDF_FILE" t))
           (prop-shift  (org-entry-get nil "PDF_SHIFT" t))
           (prop-title  (org-entry-get nil "PDF_TITLE" t))
           (prop-author (org-entry-get nil "PDF_AUTHOR" t))
           (prop-labels (org-entry-get nil "PDF_PAGE_LABELS" t))

           ;; 1. Resolve PDF_FILE
           (pdf-file
            (if (and prop-file (not force-prompt) (file-exists-p (expand-file-name prop-file)))
                prop-file
              (let ((chosen (read-file-name "Target PDF file: "
                                            (when prop-file (file-name-directory prop-file))
                                            nil t
                                            (when prop-file (file-name-nondirectory prop-file))
                                            (lambda (f)
                                              (or (file-directory-p f)
                                                  (string-suffix-p ".pdf" f t))))))
                (org-set-property "PDF_FILE" chosen)
                chosen)))

           (pdf-path (expand-file-name pdf-file))

           ;; 2. Resolve PDF_SHIFT
           (shift
            (if (and prop-shift (not force-prompt))
                (string-to-number prop-shift)
              (let ((val (read-number "Page number shift: "
                                      (if prop-shift (string-to-number prop-shift) 0))))
                (org-set-property "PDF_SHIFT" (number-to-string val))
                val)))

           ;; Peek at existing PDF metadata only if Title or Author need prompting
           (pdf-meta (when (or force-prompt (null prop-title) (null prop-author))
                       (my/pdf--read-metadata pdf-path)))

           ;; 3. Resolve PDF_TITLE
           (title
            (if (and prop-title (not force-prompt))
                prop-title
              (let* ((default-ttl (or prop-title
                                      (plist-get pdf-meta :title)
                                      (org-get-heading t t t t)))
                     (val (read-string "PDF Title: " default-ttl)))
                (org-set-property "PDF_TITLE" val)
                val)))

           ;; 4. Resolve PDF_AUTHOR
           (author
            (if (and prop-author (not force-prompt))
                prop-author
              (let* ((default-auth (or prop-author
                                       (plist-get pdf-meta :author)
                                       ""))
                     (val (read-string "PDF Author: " default-auth)))
                (org-set-property "PDF_AUTHOR" val)
                val)))

           ;; 5. Resolve PDF_PAGE_LABELS
           (page-labels
            (if (and prop-labels (not force-prompt))
                prop-labels
              (let ((val (string-trim
                          (read-string "Page labels (e.g. 0:r, 1:D:1 or empty to skip): "
                                       (or prop-labels "")))))
                (org-set-property "PDF_PAGE_LABELS" val)
                val)))

           (root-level (org-outline-level))
           (entries '())
           (min-level nil))

      (org-map-entries
       (lambda ()
         (let ((org-level (org-outline-level)))
           (when (> org-level root-level)
             (let ((raw-heading (string-trim (org-get-heading t t t t))))
               (if (string-match "^\\(.*?\\)\\s-+\\([0-9]+\\)$" raw-heading)
                   (let ((h-title (match-string 1 raw-heading))
                         (page (+ (string-to-number (match-string 2 raw-heading)) shift)))
                     (when (or (null min-level) (< org-level min-level))
                       (setq min-level org-level))
                     (push (list org-level h-title page) entries))
                 (message "Skipping heading without trailing page number: %s" raw-heading))))))
       nil 'tree)

      (setq entries (nreverse entries))
      (when (null entries)
	(user-error "No child headings with trailing page numbers found in subtree"))
      (let ((tmp-meta (make-temp-file "pdftk-meta-" nil ".txt"))
	    (tmp-out  (make-temp-file "pdftk-out-" nil ".pdf"))
	    (toc-blocks
	     (mapconcat
	      (lambda (item)
		(let* ((org-lvl (nth 0 item))
		       (h-title (nth 1 item))
		       (page    (nth 2 item))
		       (pdf-lvl (1+ (- org-lvl min-level))))
		  (format "BookmarkBegin\nBookmarkTitle: %s\nBookmarkLevel: %d\nBookmarkPageNumber: %d"
			  h-title pdf-lvl page)))
	      entries
	      "\n")))
	(unwind-protect
	    (progn
	      (unless (zerop (call-process "pdftk" nil `(:file ,tmp-meta) nil
					   pdf-path "dump_data_utf8"))
		(error "Failed to dump metadata from %s" pdf-path))
	      (with-temp-file tmp-meta
		(insert-file-contents tmp-meta)
		(goto-char (point-min))
		(delete-matching-lines "^Bookmark")
		(goto-char (point-min))
		(while (re-search-forward "^InfoBegin\nInfoKey: Title\nInfoValue: .\n" nil t)
		  (replace-match ""))
		(goto-char (point-min))
		(while (re-search-forward "^InfoBegin\nInfoKey: Author\nInfoValue: .\n" nil t)
		  (replace-match ""))
		(goto-char (point-max))
		(unless (bolp) (insert "\n"))
		(when (not (string-empty-p title))
		  (insert (format "InfoBegin\nInfoKey: Title\nInfoValue: %s\n" title)))
		(when (not (string-empty-p author))
		  (insert (format "InfoBegin\nInfoKey: Author\nInfoValue: %s\n" author)))
		(insert toc-blocks "\n"))
	      (unless (zerop (call-process "pdftk" nil nil nil
					   pdf-path "update_info_utf8" tmp-meta
					   "output" tmp-out))
		(error "pdftk failed to update metadata"))

	      ;; Back up the original PDF safely before overwriting it
              (my/pdf--maybe-backup pdf-path)
	      
	      (rename-file tmp-out pdf-path t)
	      (when (and page-labels (not (string-empty-p page-labels)))
		(my/pdf--apply-page-labels-qpdf pdf-path page-labels))
	      (message "Updated %s (%d bookmarks, shift %+d%s)."
		       (file-name-nondirectory pdf-path)
		       (length entries)
		       shift
		       (if (and page-labels (not (string-empty-p page-labels)))
			   (format ", labels: %s" page-labels)
			 "")))
	  (when (file-exists-p tmp-meta) (delete-file tmp-meta))
	  (when (file-exists-p tmp-out)  (delete-file tmp-out)))))))

;;;###autoload
(defun my/org-buffer-apply-all-pdf-metadata ()
  "Batch-update every PDF book subtree defining `:PDF_FILE:' in buffer or region.
If a region is active, only processes books within the active region;
otherwise processes the entire Org buffer."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))
  (let ((scope (if (use-region-p) 'region nil))
	(updated 0)
	(failed 0))
    (org-map-entries
     (lambda ()
       (let ((book-name (org-get-heading t t t t)))
	 (condition-case err
	     (progn
	       (my/org-subtree-apply-pdf-metadata)
	       (setq updated (1+ updated)))
	   (error
	    (setq failed (1+ failed))
	    (message "Error updating '%s': %s" book-name (error-message-string err))))))
     "PDF_FILE={.+}"
     scope)
    (message "Batch PDF update complete: %d succeeded, %d failed." updated failed)))

;;;###autoload
(defun my/org-subtree-restore-pdf-backup ()
  "Restore the current subtree's `:PDF_FILE:' from its `.bak' backup."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))
  (save-excursion
    (my/pdf--goto-book-root)
    (let ((pdf-file (org-entry-get nil "PDF_FILE" t)))
      (unless pdf-file
        (user-error "No :PDF_FILE: property found for this subtree"))
      (let* ((pdf-path    (expand-file-name pdf-file))
             (backup-path (concat pdf-path ".bak")))
        (unless (file-exists-p backup-path)
          (user-error "No backup file found at %s" backup-path))
        (when (yes-or-no-p (format "Restore %s from %s? "
                                   (file-name-nondirectory pdf-path)
                                   (file-name-nondirectory backup-path)))
          (copy-file backup-path pdf-path t t)
          (message "Restored %s from backup." (file-name-nondirectory pdf-path)))))))

(defun my/pdf--get-page-size-pts (pdf-path)
  "Return the first page dimensions of PDF-PATH as \"WIDTHptxHEIGHTpt\"."
  (unless (executable-find "pdfinfo")
    (user-error "pdfinfo executable not found in PATH (install poppler-utils)"))
  (let ((info (shell-command-to-string
               (format "pdfinfo %s" (shell-quote-argument pdf-path)))))
    (if (string-match "Page size:[ \t]+\\([0-9.]+\\)[ \t]+x[ \t]+\\([0-9.]+\\)[ \t]+pts" info)
        (format "%sptx%spt" (match-string 1 info) (match-string 2 info))
      (error "Could not determine page size from pdfinfo for %s" pdf-path))))

(defun my/pdf--shift-page-labels-for-cover (label-spec)
  "Prepend `0:r' and increment existing physical page indices in LABEL-SPEC by 1."
  (if (or (null label-spec) (string-empty-p (string-trim label-spec)))
      "0:r, 1:D:1"
    (let* ((rules (split-string label-spec "," t "[ \t\n\r]+"))
           (shifted
            (mapcar (lambda (rule)
                      (let* ((parts (split-string rule ":" t "[ \t]+"))
                             (idx   (1+ (string-to-number (nth 0 parts))))
                             (rest  (cdr parts)))
                        (mapconcat #'identity (cons (number-to-string idx) rest) ":")))
                    rules)))
      (concat "0:r, " (mapconcat #'identity shifted ", ")))))

(defun my/pdf--find-default-cover (pdf-path)
  "Look for a single `cover.{webp,png,jpg,jpeg}' file in PDF-PATH's directory.
Returns the full path if exactly one match is found, otherwise nil."
  (let* ((dir (file-name-directory pdf-path))
         (matches (directory-files dir t "\\`cover\\.\\(webp\\|png\\|jpe?g\\)\\'" t)))
    (when (= (length matches) 1)
      (car matches))))

;;;###autoload
(defun my/org-subtree-add-pdf-cover (&optional force-prompt)
  "Prepend a cover image (WebP, PNG, or JPEG) as page 1 of the subtree's PDF.
Automatically uses `cover.{webp,png,jpg,jpeg}' in the target PDF's directory
when present; otherwise prompts for an image file (or with prefix argument
FORCE-PROMPT).  Matches the PDF's exact page dimensions via `img2pdf',
backs up the original PDF, increments `:PDF_SHIFT:' by 1, updates
`:PDF_PAGE_LABELS:', and re-applies bookmarks and metadata."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be run inside an Org buffer"))
  (unless (executable-find "img2pdf")
    (user-error "img2pdf executable not found in PATH"))
  (unless (executable-find "qpdf")
    (user-error "qpdf executable not found in PATH"))

  (save-excursion
    (my/pdf--goto-book-root)
    (let ((pdf-file (org-entry-get nil "PDF_FILE" t)))
      (unless pdf-file
        (user-error "No :PDF_FILE: property found for this subtree"))
      (let* ((pdf-path    (expand-file-name pdf-file))
             (pdf-dir     (file-name-directory pdf-path))
             (auto-cover  (unless force-prompt (my/pdf--find-default-cover pdf-path)))
             (img-path    (expand-file-name
                           (or auto-cover
                               (read-file-name "Cover image file (WebP/PNG/JPG): "
                                               pdf-dir nil t nil
                                               (lambda (f)
                                                 (or (file-directory-p f)
                                                     (string-match-p "\\.\\(webp\\|png\\|jpe?g\\)\\'" f)))))))
             (is-webp     (string-match-p "\\.webp\\'" img-path))
             (tmp-cover   (make-temp-file "pdf-cover-" nil ".pdf"))
             (tmp-merged  (make-temp-file "pdf-merged-" nil ".pdf"))
             (tmp-png     (when is-webp (make-temp-file "pdf-cover-" nil ".png"))))
        (when (and is-webp (not (executable-find "dwebp")))
          (user-error "dwebp executable not found in PATH (install webp)"))
        (unwind-protect
            (progn
              (message "Adding cover from %s..." (file-name-nondirectory img-path))
              (redisplay t)

              ;; 1. Convert image to a single-page PDF matching target dimensions
              (let ((page-size  (my/pdf--get-page-size-pts pdf-path))
                    (img-source img-path))
                (when is-webp
                  (unless (zerop (call-process "dwebp" nil nil nil
                                               img-path "-o" tmp-png))
                    (error "dwebp failed to decode %s" img-path))
                  (setq img-source tmp-png))
                (unless (zerop (call-process "img2pdf" nil nil nil
                                             "--pagesize" page-size
                                             "-o" tmp-cover
                                             img-source))
                  (error "img2pdf failed to create cover PDF from %s" img-source)))

              ;; 2. Prepend cover onto target PDF
              (unless (zerop (call-process "qpdf" nil nil nil
                                           "--empty" "--pages"
                                           tmp-cover pdf-path
                                           "--" tmp-merged))
                (error "qpdf failed to prepend cover to %s" pdf-path))

              ;; 3. Back up pristine PDF and replace with cover-prepended PDF
              (my/pdf--maybe-backup pdf-path)
              (rename-file tmp-merged pdf-path t)

              ;; 4. Increment :PDF_SHIFT: and update :PDF_PAGE_LABELS: in Org drawer
              (let* ((cur-shift  (string-to-number (or (org-entry-get nil "PDF_SHIFT" t) "0")))
                     (new-shift  (1+ cur-shift))
                     (cur-labels (org-entry-get nil "PDF_PAGE_LABELS" t))
                     (new-labels (my/pdf--shift-page-labels-for-cover cur-labels)))
                (org-set-property "PDF_SHIFT" (number-to-string new-shift))
                (org-set-property "PDF_PAGE_LABELS" new-labels))

              ;; 5. Re-apply metadata, shifted bookmarks, and updated page labels
              (my/org-subtree-apply-pdf-metadata))

          (when (file-exists-p tmp-cover)  (delete-file tmp-cover))
          (when (file-exists-p tmp-merged) (delete-file tmp-merged))
          (when (and tmp-png (file-exists-p tmp-png)) (delete-file tmp-png)))))))

(defvar org-pdf-metadata-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c m s") #'my/org-subtree-apply-pdf-metadata)
    (define-key map (kbd "C-c m b") #'my/org-buffer-apply-all-pdf-metadata)
    (define-key map (kbd "C-c m o") #'my/org-subtree-open-pdf)
    (define-key map (kbd "C-c m i") #'my/org-import-pdf-bookmarks)
    (define-key map (kbd "C-c m r") #'my/org-subtree-restore-pdf-backup)
    (define-key map (kbd "C-c m c") #'my/org-subtree-add-pdf-cover)

    map)
  "Keymap for `org-pdf-metadata-mode'.")

;;;###autoload
(define-minor-mode org-pdf-metadata-mode
  "Minor mode providing keybindings for applying PDF metadata from Org subtrees.

\\{org-pdf-metadata-mode-map}"
  :lighter " PDF-Meta"
  :keymap org-pdf-metadata-mode-map
  (unless (derived-mode-p 'org-mode)
    (setq org-pdf-metadata-mode nil)
    (user-error "org-pdf-metadata-mode can only be enabled in Org buffers")))

;;;###autoload
(defun my/org-pdf-metadata-maybe-enable ()
  "Enable `org-pdf-metadata-mode' when visiting a `*.pdf-metadata.org' file."
  (when (and buffer-file-name
             (string-match-p "\\.pdf-metadata\\.org\\'" buffer-file-name)
             (derived-mode-p 'org-mode))
    (org-pdf-metadata-mode 1)))

;;;###autoload
(add-hook 'find-file-hook #'my/org-pdf-metadata-maybe-enable)


(provide 'org-pdf-metadata)
;;; org-pdf-metadata.el ends here
