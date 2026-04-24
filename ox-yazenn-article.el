;;; ox-yazenn-article.el --- Articles of Zenn.dev Backend for Org Export Engine -*- lexical-binding: t; -*-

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
;; This library implements a Article Markdown backend available in Zenn.dev for
;; Org exporter.

;;; Code:

(require 'org-macs)
(require 'cl-lib)
(require 'ox-yazenn-conf)
(require 'ox-yazenn-md)


;;; Define Backend

(org-export-define-derived-backend 'yazenna 'yazennmd
  :menu-entry
  '(?z "Export to MD available in Zenn.dev"
       ((?A "As MD buffer for Articles" org-yazenn-article-export-as-md)
        (?a "As MD file for Articles " org-yazenn-article-export-to-md)))
  :translate-alist
  '((template . org-yazenn-article-template))
  :options-alist
  '((:keywords "KEYWORDS" nil nil space) ;; for topics
    (:yazenn-article-emoji "ZENN_EMOJI" nil org-yazenn-article-emoji)
    (:yazenn-article-type "ZENN_TYPE" nil org-yazenn-article-type) ;; tech or idea
    (:yazenn-article-published "ZENN_PUBLISHED" nil org-yazenn-article-published) ;; true or false
    ;; yyyy-MM-dd or yyyy-MM-dd hh:mm JST
    (:yazenn-article-published-at "ZENN_PUBLISHED_AT" nil org-yazenn-article-published-at)
    (:yazenn-with-published nil nil org-yazenn-article-with-published)))


;;; Transcode Functions

;;;; Template

(defun org-yazenn-article--front-matter (info)
  "Return a front matter for Markdown for article available in Zenn.dev.
INFO is a plist used as a communication channel."
  (let* ((title (org-export-data (plist-get info :title) info))
         (title (if (plist-get info :with-smart-quotes)
                    (org-export-activate-smart-quotes output :utf-8 info title)
                  title))
         (title (or (org-string-nw-p title) "タイトル"))
         (emoji (plist-get info :yazenn-article-emoji))
         (emoji (if (org-string-nw-p emoji) emoji "🔖"))
         (type (plist-get info :yazenn-article-type))
         (type (if (string= type "idea") "idea" "tech"))
         (keywords (plist-get info :keywords))
         (keywords (if (org-string-nw-p keywords)
                       (org-yazenn--keywords keywords) ""))
         (published (plist-get info :yazenn-article-published))
         (published (not (member published '(nil "" "nil" "false"))))
         (published-at (plist-get info :yazenn-article-published-at)))

    (concat
     "---\n"
     "title: \"" title
     "\"\nemoji: \"" emoji
     "\"\ntype: \"" type
     "\"\ntopics: [" keywords "]"
     "\npublished: " (if published "true" "false")
     (when published-at
       (concat "\npublished_at: " published-at))
     "\n---\n")))


(defun org-yazenn-article-template (contents info)
  "Return complete document string after Markdown conversion.
CONTENTS is the transcoded contents string.  INFO is a plist used
as a communication channel."
  (let* ((with-published (plist-get info :yazenn-with-published))
         (with-published (not (member with-published '(nil "" "nil" "false")))))
    (if with-published
      (let* ((published (plist-get info :yazenn-article-published))
             (published (not (member published '(nil "" "nil" "false")))))
        (if published
          (concat
           (org-yazenn-article--front-matter info)
           contents) ""))
      (concat
       (org-yazenn-article--front-matter info)
       contents))))



;;; End-user functions

;;;###autoload
(defun org-yazenn-article-export-as-md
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

Export is done in a buffer named \"*Org MD Zenn for Articles Export*\",
which will be displayed when `org-export-show-temporary-export-buffer'
is non-nil."
  (interactive)
  (org-export-to-buffer 'yazenna "*Org MD Zenn for Articles Export*"
    async subtreep visible-only body-only ext-plist (lambda () (markdown-mode))))

;;;###autoload
(defun org-yazenn-article-convert-region-to-md ()
  "Assume the current region has Org syntax, and convert it to Markdown.
This can be used in any buffer.  For example, you can write an
itemized list in Org syntax in a Markdown buffer and use this command
to convert it."
  (interactive)
  (org-export-replace-region-by 'yazenna))

(defalias 'org-export-region-to-yazenna #'org-yazenn-article-convert-region-to-md)

;;;###autoload
(defun org-yazenn-article-export-to-md
  (&optional async subtreep visible-only body-only ext-plist)
  "Export current buffer to a Markdown for articles available in Zenn.dev.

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

Return output file's name."
  (interactive)
  (let ((file (org-export-output-file-name ".md" subtreep)))
    (org-export-to-file 'yazenna file
      async subtreep visible-only body-only ext-plist)))


;;;###autoload
(defun org-yazenn-article-publish-to-md (plist filename pub-dir)
  "Publish an Org file to Markdown for articles available in Zenn.dev.

FILENAME is the filename of the Org file to be published.  PLIST
is the property list for the given project.  PUB-DIR is the
publishing directory.

Return output file name."
  ;; 出力結果が空だった場合、ファイル自体を作成しないように改変。
  (unless (or (not pub-dir) (file-exists-p pub-dir)) (make-directory pub-dir t))
  (let ((org-inhibit-startup t))
    (org-with-file-buffer filename
      ;;(org-export-get-environment 'yazenna)
      (let* ((file (org-export-output-file-name ".md" nil pub-dir))
             (ext-plist
              (org-combine-plists
	           plist
	           ;; Add `org-publish--store-crossrefs' and
	           ;; `org-publish-collect-index' to final output filters.
	           ;; The latter isn't dependent on `:makeindex', since we
	           ;; want to keep it up-to-date in cache anyway.
	           `(:crossrefs
	             ,(org-publish-cache-get-file-property
	               ;; Normalize file names in cache.
	               (file-truename filename) :crossrefs nil t)
	             :filter-final-output
	             (org-publish--store-crossrefs
	              org-publish-collect-index
	              ,@(plist-get plist :filter-final-output))
                 :output-file ,file)))
             (output (org-export-as 'yazenna nil nil nil ext-plist))
             (encoding (or org-export-coding-system buffer-file-coding-system)))
        (when (org-string<> output "")
          (if (not (file-writable-p file)) (error "Output file not writable")
            (progn
              (with-temp-buffer
                (insert output)
                (let ((coding-system-for-write encoding))
                  (write-region nil nil file)))
              (when (and (org-export--copy-to-kill-ring-p) (org-string-nw-p output))
                (org-kill-new output)))))))))


;;; provide

(provide 'ox-yazenn-article)

;;; ox-yazenn-article.el ends here
