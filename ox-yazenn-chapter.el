;;; ox-yazenn-chapter.el --- a Chapter Markdown Backend for Org Export Engine -*- lexical-binding: t; -*-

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
(require 'ox-yazenn-md)


;;; Define Backend

(org-export-define-derived-backend 'yazennc 'yazennmd
  :menu-entry
  '(?z "Export to MD available in Zenn.dev"
       ((?C "As MD buffer for Book Chapter" org-yazenn-chapter-export-as-md)
        (?c "As MD file for Book Chapter " org-yazenn-chapter-export-to-md)))
  :translate-alist
  '((node-property . org-yazenn-chapter-node-property)
    (template . org-yazenn-chapter-template))
  :filters-alist
  '((:filter-parse-tree . org-yazenn-chapter--set-front-matter))
  :options-alist
  '((:yazenn-book-published "ZENN_PUBLISHED" nil org-yazenn-book-published) ;; true or false
    (:yazenn-chapter-free "ZENN_FREE" nil nil nil)
    (:yazenn-with-published nil nil org-yazenn-book-with-published)))



;;; Internal functions

;;;; Template

(defun org-yazenn-chapter--front-matter (info)
  "Return a front matter for Markdown for book chapter available in Zenn.dev.
INFO is a plist used as a communication channel."
  (let* ((title (org-export-data (plist-get info :title) info))
         (title (if (plist-get info :with-smart-quotes)
                    (org-export-activate-smart-quotes output :utf-8 info title)
                  title))
         (title (if (org-string-nw-p title) title "unnamed chapter"))
         (freep (not (member (plist-get info :yazenn-chapter-free) '(nil "" "nil" "false")))))
    (concat
     "---\n"
     "title: \"" title "\""
     (when freep "\nfree: true")
     "\n---\n")))



;;; Filter Functions

;;;; Parse-Tree

(defun org-yazenn-chapter--set-front-matter (tree _backend info)
  "Set up information for front matter.

TREE is the parse tree being exported.  BACKEND is the export
back-end used.  INFO is a plist used as a communication channel."
  (plist-put info :yazenn-chapter-free (org-entry-get nil "ZENN_FREE" 'selective))
  tree)



;;; Transcode Functions

;;;; Node-Property

(defun org-yazenn-chapter-node-property (node-property contents info)
  "Transcode a NODE-PROPERTY element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (let ((key (org-element-property :key node-property)))
    (if (member key '("ZENN_FREE", "EXPORT_FILE_NAME"))
        ""
      (org-yazenn-md-node-property(node-property contents info)))))


;;;; Template

(defun org-yazenn-chapter-template (contents info)
  "Return complete document string after Markdown conversion.
CONTENTS is the transcoded contents string.  INFO is a plist used
as a communication channel."
  (let* ((with-published (plist-get info :zenn-with-published))
         (with-published (not (member with-published '(nil "" "nil" "false")))))
    (if with-published
      (let* ((published (plist-get info :zenn-book-published))
             (published (not (member published '(nil "" "nil" "false")))))
        (if published
          (concat
           (org-yazenn-chapter--front-matter info)
           contents) ""))
      (concat
       (org-yazenn-chapter--front-matter info)
       contents))))



;;; End-user functions

;;;###autoload
(defun org-yazenn-chapter-export-as-md
  (&optional async subtreep visible-only body-only ext-plist)
  "Export current buffer to a Markdown buffer.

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

Export is done in a buffer named \"*Org MD Zenn Export*\", which will
be displayed when `org-export-show-temporary-export-buffer' is
non-nil."
  (interactive)
  (org-export-to-buffer 'yazennc "*Org MD Zenn for Book Chapter Export*"
    async subtreep visible-only body-only ext-plist (lambda () (markdown-mode))))

;;;###autoload
(defun org-yazenn-chapter-convert-region-to-md ()
  "Assume the current region has Org syntax, and convert it to Markdown.
This can be used in any buffer.  For example, you can write an
itemized list in Org syntax in a Markdown buffer and use this command
to convert it."
  (interactive)
  (org-export-replace-region-by 'yazennc))

(defalias 'org-export-region-to-yazennc #'org-yazenn-chapter-convert-region-to-md)

;;;###autoload
(defun org-yazenn-chapter-export-to-md
  (&optional async subtreep visible-only body-only ext-plist pub-dir)
  "Export current buffer to a Markdown file available in Zenn.dev.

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
  (let ((file (org-export-output-file-name ".md" subtreep pub-dir)))
    (org-export-to-file 'yazennc file
      async subtreep visible-only body-only ext-plist)))


;;; provide

(provide 'ox-yazenn-chapter)

;;; ox-yazenn-chapter.el ends here
