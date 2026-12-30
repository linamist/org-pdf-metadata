;;; mupdf-jump.el --- Jump directly to PDF bookmarks in MuPDF -*- lexical-binding: t; -*-

;;; https://share.google/aimode/ppWl9oTEqLEwRJOLI
;;; https://share.google/aimode/8gNn64h9BLWOYlPV8

;; Author: Your Name
;; Version: 1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: files, pdf, mupdf

;;; Commentary:

;; Provides `my/mupdf-jump-global', which extracts a PDF's outline tree using
;; `mutool' and opens the selected bookmark page directly in `mupdf'.
;;
;; External System Dependencies:
;;   - `mutool' (from `mupdf-tools'): extracts the PDF bookmark outline.
;;   - `mupdf': opens the PDF directly at the chosen physical page number.

;;; Code:

;;; mupdf-jump.el --- Jump directly to PDF bookmarks in MuPDF -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function vertico--goto "ext:vertico" (index))
(declare-function vertico--exhibit "ext:vertico" ())

(defvar my/current-pdf-alist nil
  "Global storage map to safely cache the active PDF bookmark pairs.")

(defun my/get-pdf-bookmarks (file-path)
  "Extract structural bookmarks from FILE-PATH using mutool.
Returns a completion table sorted chronologically with nested tree structures."
  (unless (executable-find "mutool")
    (user-error "mutool executable not found in PATH"))
  (let* ((file-abs (expand-file-name file-path))
         (raw-outline (shell-command-to-string
                       (format "mutool show %s outline" (shell-quote-argument file-abs))))
         (lines (split-string raw-outline "\n" t))
         (candidates nil))
    (dolist (line lines)
      (when (string-match "^\\([| \t-]*\\)\"\\([^\"]+\\)\"[ \t]+#page=\\([0-9]+\\)" line)
        (let* ((indent-str (match-string 1 line))
               (title (match-string 2 line))
               (page (match-string 3 line))
               (clean-indent (replace-regexp-in-string "[- ]" "" indent-str))
               (depth (length clean-indent))
               (prefix (if (> depth 0)
                           (concat (make-string (* 2 (1- depth)) ?\s) "↳ ")
                         ""))
               (display-key (format "%s%s (Page %s)" prefix title page)))
          (push (cons display-key page) candidates))))

    (setq my/current-pdf-alist (nreverse candidates))

    (if (null my/current-pdf-alist)
        nil
      (lambda (string pred action)
        (if (eq action 'metadata)
            `(metadata (display-sort-function . ,#'identity))
          (complete-with-action action my/current-pdf-alist string pred))))))

;;;###autoload
(defun my/mupdf-jump-global (file &optional default-title)
  "Interactively select a PDF file and one of its bookmarks chronologically.
When DEFAULT-TITLE is non-nil, pre-select the matching bookmark row in Vertico
while preserving its exact position in the outline."
  (interactive "fSelect PDF file: ")
  (unless (executable-find "mupdf")
    (user-error "mupdf executable not found in PATH"))
  (let ((table (my/get-pdf-bookmarks file)))
    (if (null table)
        (progn
          (message "No bookmarks found. Opening file natively.")
          (call-process "mupdf" nil 0 nil (expand-file-name file)))
      (let* ((target-idx
              (when (and default-title (not (string-empty-p default-title)))
                (cl-position-if
                 (lambda (pair)
                   (string-match-p
                    (concat "\\(?:^\\|↳ \\)" (regexp-quote default-title) " (Page [0-9]+)$")
                    (car pair)))
                 my/current-pdf-alist)))
             (choice
              (if (and target-idx (fboundp 'vertico--goto))
                  (minibuffer-with-setup-hook
                      (lambda ()
                        (run-at-time 0 nil
                                     (lambda ()
                                       (when (bound-and-true-p vertico--input)
                                         (vertico--goto target-idx)
                                         (vertico--exhibit)))))
                    (completing-read "Jump to bookmark: " table nil t))
                (completing-read "Jump to bookmark: " table nil t)))
             (target-page (cdr (assoc choice my/current-pdf-alist))))
        (call-process "mupdf" nil 0 nil (expand-file-name file) target-page)
        (message "Opening at page %s" target-page)))))

(provide 'mupdf-jump)
;;; mupdf-jump.el ends here
