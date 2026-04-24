;;; ox-yazenn-book.el --- Books of Zenn.dev Backend for Org Export Engine -*- lexical-binding: t; -*-

;; Copyright (C) 2025,2026  Masanao Igarashi

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;; Author: Masanao Igarashi <syoux2@gmail.com>
;; Keywords: org, markdown, zenn
;; Version: 0.0
;; URL: https://github.com/msnoigrs/ox-yazenn
;; Package-Requires: ((emacs "30.1") (org "9.7"))

;;; Commentary:
;; This library implements a Book Markdown backend available in Zenn.dev for
;; Org exporter.

;;; Code:

(require 'org-macs)
(require 'cl-lib)
(require 'ox-yazenn-conf)
(require 'ox-yazenn-pporg)
(require 'ox-yazenn-chapter)


;;; Define Backend

(org-export-define-backend 'yazennb
  '((babel-call . ignore)
    (bold . ignore)
    (center-block . ignore)
    (clock . ignore)
    (code . ignore)
    (diary-sexp . ignore)
    (drawer . ignore)
    (dynamic-block . ignore)
    (entity . ignore)
    (example-block . ignore)
    (export-block . ignore)
    (fixed-width . ignore)
    (footnote-definition . ignore)
    (footnote-reference . ignore)
    (headline . ignore)
    (horizontal-rule . ignore)
    (inline-babel-call . ignore)
    (inline-src-block . ignore)
    (inlinetask . ignore)
    (italic . ignore)
    (citation . ignore)
    (citation-reference . ignore)
    (item . ignore)
    (keyword . ignore)
    (latex-environment . ignore)
    (latex-fragment . ignore)
    (line-break . ignore)
    (link . ignore)
    (node-property . ignore)
    (inner-template . ignore)
    (template . org-yazenn-book-template)
    (paragraph . ignore)
    (plain-list . ignore)
    (planning . ignore)
    (property-drawer . ignore)
    (quote-block . ignore)
    (radio-target . ignore)
    (section . ignore)
    (special-block . ignore)
    (src-block . ignore)
    (statistics-cookie . ignore)
    (strike-through . ignore)
    (subscript . ignore)
    (superscript . ignore)
    (table . ignore)
    (table-cell . ignore)
    (table-row . ignore)
    (target . ignore)
    (timestamp . ignore)
    (underline . ignore)
    (verbatim . ignore)
    (verse-block . ignore))
  :menu-entry
  '(?z "Export to MD available in Zenn.dev"
       ((?B "As YAML buffer for Book" org-yazenn-book-export-as-yaml)
        (?b "As MD files and config.yaml for Book" org-yazenn-book-export-to-zenn-book)))
  :options-alist
  '((:keywords "KEYWORDS" nil nil space) ;; for topics
    (:yazenn-book-summary "ZENN_SUMMARY" nil nil newline)
    (:yazenn-book-published "ZENN_PUBLISHED" nil org-yazenn-book-published) ;; true or false
    (:yazenn-book-price "ZENN_PRICE" nil org-yazenn-book-price) ;; 200-5000 unit 100
    (:yazenn-book-toc-depth "ZENN_TOC_DEPTH" nil nil)
    (:yazenn-book-chapters "ZENN_CHAPTERS" nil nil space)
    (:yazenn-with-published nil nil org-yazenn-book-with-published)))



;;; Internal functions

;;;; Template

(defun org-yazenn-book--config-yaml (info)
  "Return a contents of config.yaml for Zenn Book available in Zenn.dev.
INFO is a plist used as a communication channel."
  (let* ((title (org-export-data (plist-get info :title) info))
         (title (if (plist-get info :with-smart-quotes)
                    (org-export-activate-smart-quotes output :utf-8 info title)
                  title))
         (title (if (org-string-nw-p title) title "unnamed"))
         (summary (plist-get info :yazenn-book-summary))
         (summary (or (org-string-nw-p summary) "ZENN_SUMMARY keyword not found."))
         (keywords (plist-get info :keywords))
         (keywords (if (org-string-nw-p keywords)
                       (org-yazenn--keywords keywords) ""))
         (price (plist-get info :yazenn-book-price))
         (price (or (org-string-nw-p price) "0"))
         (tocdepth (plist-get info :yazenn-book-toc-depth)) ;; 0-3 default 2
         (published (plist-get info :yazenn-book-published))
         (published (not (member published '(nil "" "nil" "false"))))
         (chapters (plist-get info :yazenn-book-chapters))
         (chapters (if (org-string-nw-p chapters)
                       (split-string chapters "[[:space:]]+")
                     (org-element-map (plist-get info :parse-tree) 'headline
                       (lambda (h)
                         (when (= (org-element-property :level h) 1)
                           (org-element-property :EXPORT_FILE_NAME h)))))))
         ;; (published-at (plist-get info :zenn-article-published-at)))

    ;; プロパティに :ZENN_FREE: true/false

    (concat
     "title: \"" title
     "\"\nsummary: \"" summary
     "\"\ntopics: [" keywords "]"
     "\npublished: " (if published "true" "false")
     "\nprice: " price
     (when tocdepth
       (concat "\ntoc_depth: " tocdepth))
     ;; (when published-at
     ;;   (concat "\npublished_at: " published-at))
     (when chapters
       (concat "\nchapters:\n"
               (mapconcat (lambda (k) (concat "  - " k)) chapters "\n")))
     "\n")))


;;; Transcode Functions

;;; Template

(defun org-yazenn-book-template (contents info)
  "Return complete document string after Markdown conversion.
CONTENTS is the transcoded contents string.  INFO is a plist used
as a communication channel."
  (let* ((with-published (plist-get info :yazenn-with-published))
         (with-published (not (member with-published '(nil "" "nil" "false")))))
    (if with-published
      (let* ((published (plist-get info :yazenn-book-published))
             (published (not (member published '(nil "" "nil" "false")))))
        (if published
          (concat
           (org-yazenn-book--config-yaml info)
           contents) ""))
      (concat
       (org-yazenn-book--config-yaml info)
       contents))))



;;; End-user functions

;;;###autoload
(defun org-yazenn-book-export-as-yaml
  (&optional async subtreep visible-only body-only ext-plist)
  "Export current buffer to a YAML buffer.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting buffer should be accessible
through the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

When optional argument BODY-ONLY is non-nil, strip title and
table of contents from output.

EXT-PLIST, when provided, is a property list with external
parameters overriding Org default settings, but still inferior to
file-local settings.

Export is done in a buffer named \"*Org Zenn for Book Config Export*\",
which will be displayed when `org-export-show-temporary-export-buffer'
is non-nil."
  (interactive)
  (org-export-to-buffer 'yazennb "*Org Zenn for Book Config Export*"
    async subtreep visible-only body-only ext-plist (lambda () (text-mode))))


;;;###autoload
(defun org-yazenn-book-export-to-yaml
  (&optional async _subtreep _visible-only _body-only ext-plist pub-dir)
  "Export current buffer to a YAML file for Zenn Book.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting file should be accessible through
the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

When optional argument BODY-ONLY is non-nil, strip title and
table of contents from output.

EXT-PLIST, when provided, is a property list with external
parameters overriding Org default settings, but still inferior to
file-local settings.

PUB-DIR is the publishing directory.

Return output file's name."
  (interactive)
  (let ((file (org-export-output-file-name ".yaml" nil pub-dir)))
    (org-export-to-file 'yazennb file async nil nil nil ext-plist)))


(defun org-yazenn-book-export-to-zenn-book
    (&optional async _subtreep _visible-only _body-only ext-plist pub-dir)
    "Export current buffer to Zenn Book available in Zenn.dev.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting file should be accessible through
the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

When optional argument BODY-ONLY is non-nil, strip title and
table of contents from output.

EXT-PLIST, when provided, is a property list with external
parameters overriding Org default settings, but still inferior to
file-local settings.

PUB-DIR is the publishing directory."
  (interactive)
  (let* ((pubdir (or pub-dir
                     (let ((visited-file (buffer-file-name (buffer-base-buffer))))
                       (when visited-file
                         (concat (file-name-as-directory
                                  (file-name-directory visited-file))
                                 (file-name-sans-extension
                                  (file-name-nondirectory visited-file)))))))
         (bookslug (file-name-nondirectory pubdir))
         (ext-plist (org-combine-plists `(:yazenn-book-slug ,bookslug) ext-plist))
         (output (org-export-as 'yazennpporg nil nil nil ext-plist)))
    (when output
      (unless (or (not pubdir) (file-exists-p pubdir)) (make-directory pubdir))
      (message "%s" output)
      (with-temp-buffer
        (let ((inhibit-modification-hooks t)
              (org-mode-hook nil)   ;Don't run any Org mode hook functions
              (org-inhibit-startup t)) ;Don't run any Org buffer startup functions
          (org-mode))
        (insert output)
        (goto-char (point-min))
        (org-yazenn-book-export-to-yaml async nil nil nil ext-plist pubdir)
        (goto-char (point-min))
        (goto-char (re-search-forward "^*"))
        (set-mark (line-beginning-position))
        (goto-char (point-max))
        (org-map-entries (lambda ()
                           (deactivate-mark)
                           (org-yazenn-chapter-export-to-md async t nil nil ext-plist pubdir))
                         "+LEVEL=1+EXPORT_FILE_NAME<>\"\"" 'region-start-level)
        (when (org-export--copy-to-kill-ring-p) (org-kill-new output))))))


;;;###autoload
(defun org-yazenn-book-publish-to-zenn-book (plist filename pub-dir)
  "Publish an Org file to Zenn Book available in Zenn.dev.

FILENAME is the filename of the Org file to be published.  PLIST
is the property list for the given project.  PUB-DIR is the
publishing directory.

Return output file name."
  (let ((org-inhibit-startup t))
    (let* ((bookslug (file-name-sans-extension (file-name-nondirectory filename)))
           (pubdir (file-name-concat pub-dir bookslug))
           (ext-plist (org-combine-plists plist `(:yazenn-book-slug ,bookslug)))
           (output (with-temp-buffer
                     (let ((buffer-file-conding-system 'utf-8)
                           (inhibit-modification-hooks t)
                           (org-mode-hook nil)   ;Don't run any Org mode hook functions
                           (org-inhibit-startup t)) ;Don't run any Org buffer startup functions
                       (org-mode))
                     (insert-file-contents-literally filename nil nil nil)
                     (org-export-as 'yazennpporg nil nil nil ext-plist))))
      (when (org-string<> output "")
        (unless (or (not pubdir) (file-exists-p pubdir)) (make-directory pubdir))
        (with-temp-buffer
          (let ((buffer-file-conding-system 'utf-8)
                (inhibit-modification-hooks t)
                (org-mode-hook nil)   ;Don't run any Org mode hook functions
                (org-inhibit-startup t)) ;Don't run any Org buffer startup functions
            (org-mode)
            (transient-mark-mode))
          (insert output)
          (org-yazenn-book-export-to-yaml nil nil nil nil ext-plist pubdir)
          (goto-char (point-min))
          (goto-char (re-search-forward "^*"))
          (set-mark (line-beginning-position))
          (goto-char (point-max))
          (org-map-entries (lambda ()
                             (deactivate-mark)
                             (org-yazenn-chapter-export-to-md nil t nil nil ext-plist pubdir))
                           "+LEVEL=1+EXPORT_FILE_NAME<>\"\"" 'region-start-level))
        (when (org-export--copy-to-kill-ring-p) (org-kill-new output))))))


;;; provide

(provide 'ox-yazenn-book)

;;; ox-yazenn-book.el ends here
