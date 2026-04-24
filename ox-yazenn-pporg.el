;;; ox-yazenn-pporg.el --- Preprocessing Org Backend to export Books of Zenn.dev -*- lexical-binding: t; -*-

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

;;; Code:

(require 'org-macs)
(require 'url-util)
(require 'ox-yazenn-conf)
(require 'ox-yazenn-md)



;;; Define Backend

(org-export-define-backend 'yazennpporg
  '((babel-call . org-yazenn-pporg-identity)
    (bold . org-yazenn-pporg-identity)
    (center-block . org-yazenn-pporg-identity)
    (clock . org-yazenn-pporg-identity)
    (code . org-yazenn-pporg-identity)
    (diary-sexp . org-yazenn-pporg-identity)
    (drawer . org-yazenn-pporg-identity)
    (dynamic-block . org-yazenn-pporg-identity)
    (entity . org-yazenn-pporg-identity)
    (example-block . org-yazenn-pporg-identity)
    (export-block . org-yazenn-pporg-identity)
    (fixed-width . org-yazenn-pporg-identity)
    (footnote-definition . ignore)
    (footnote-reference . org-yazenn-pporg-identity)
    (headline . org-yazenn-pporg-headline)
    (horizontal-rule . org-yazenn-pporg-identity)
    (inline-babel-call . org-yazenn-pporg-identity)
    (inline-src-block . org-yazenn-pporg-identity)
    (inlinetask . org-yazenn-pporg-identity)
    (italic . org-yazenn-pporg-identity)
    (citation . org-yazenn-pporg-identity)
    (citation-reference . org-yazenn-pporg-identity)
    (item . org-yazenn-pporg-identity)
    (keyword . org-yazenn-pporg-keyword)
    (latex-environment . org-yazenn-pporg-identity)
    (latex-fragment . org-yazenn-pporg-identity)
    (line-break . org-yazenn-pporg-identity)
    (link . org-yazenn-pporg-link)
    (node-property . org-yazenn-pporg-identity)
    (inner-template . org-yazenn-pporg-inner-template)
    (template . org-yazenn-pporg-template)
    (paragraph . org-yazenn-pporg-identity)
    (plain-list . org-yazenn-pporg-identity)
    (planning . org-yazenn-pporg-identity)
    (property-drawer . org-yazenn-pporg-property-drawer)
    (quote-block . org-yazenn-pporg-identity)
    (radio-target . org-yazenn-pporg-identity)
    (section . org-yazenn-pporg-identity)
    (special-block . org-yazenn-pporg-identity)
    (src-block . org-yazenn-pporg-identity)
    (statistics-cookie . org-yazenn-pporg-identity)
    (strike-through . org-yazenn-pporg-identity)
    (subscript . org-yazenn-pporg-identity)
    (superscript . org-yazenn-pporg-identity)
    (table . org-yazenn-pporg-identity)
    (table-cell . org-yazenn-pporg-identity)
    (table-row . org-yazenn-pporg-identity)
    (target . org-yazenn-pporg-identity)
    (timestamp . org-yazenn-pporg-identity)
    (underline . org-yazenn-pporg-identity)
    (verbatim . org-yazenn-pporg-identity)
    (verse-block . org-yazenn-pporg-identity))
  ;; :menu-entry
  ;; '(?z "Export to MD available in Zenn.dev"
  ;;      ((?O "As Org buffer" org-yazenn-pporg-export-as-org)
  ;;       (?o "As Org file" org-yazenn-pporg-export-to-org)))
  :filters-alist '((:filter-options . (org-yazenn-pporg--set-with-properties))
                   (:filter-parse-tree . (org-yazenn-pporg--add-missing-sections
                                          org-yazenn-pporg--set-slugs)))
  :options-alist
  '((:yazenn-book-format-slug-function nil nil org-yazenn-book-format-slug-function)))


;;; Internal functions

;;;; Link

(defun org-yazenn-pporg--get-toplevel-headline (headline level)
  "Obtains the top level headline to which HEADLINE and LEVEL belogns."
  (let ((h headline)
        (num level))
    (while (> num 1)
      (setq h (org-element-lineage h 'headline))
      (setq num (1- num)))
    h))


(defun org-yazenn-pporg--get-toplevel-headline-element (element info)
  "Obtains the top level headline to which ELEMENT belogns.
INFO is a plist used as a communication channel."
  (let* ((h (if (org-element-type-p element 'headline) element
              (org-element-lineage element 'headline)))
         (level (org-export-get-relative-level h info)))
    (if (> level 1)
        (org-yazenn-pporg--get-toplevel-headline h level)
      h)))


(defun org-yazenn-pporg--title-anchor (headline info)
  "Generate anchor ID string for Zenn.dev from HEADLINE title.
INFO is a plist used as a communication channel."
  (let ((fallbackp (org-export-low-level-p headline info)))
    (if fallbackp ""
      ;; Headline text
      (org-yazenn--title-anchor
       (org-yazenn--build-title headline info fallbackp)))))


(defun org-yazenn-pporg-chapter-url (headline username bookslug)
  "Generate a URL for Zenn.dev corresponding to the HEADLINE.
USERNAME and BOOKSLUG string are required."
  (if (and username bookslug)
      (let ((slug (org-element-property :EXPORT_FILE_NAME headline)))
        (concat "https://zenn.dev/" username "/books/" bookslug "/viewer/" slug))
    ""))


;;; Transcode Functions

(defun org-yazenn-pporg-identity (blob contents _info)
  "Transcode BLOB element or object back into Org syntax.
CONTENTS is its contents, as a string or nil.  INFO is ignored."
  (let ((case-fold-search t))
    (replace-regexp-in-string
     "^[ \t]*#\\+attr_[-_a-z0-9]+:\\(?: .*\\)?\n" ""
     (org-export-expand blob contents t))))


;;;; Property-Drawer

(defun org-yazenn-pporg-property-drawer (property-drawer contents _info)
  "Transcode a PROPERTY-DRAWER element from Org to Org.
CONTENTS holds the contents of the drawer.  INFO is a plist
holding contextual information."
  (if (org-string-nw-p contents)
      (let ((h (org-element-lineage property-drawer 'headline)))
        (if h (org-element-put-property h :has_property_drawer t))
        (concat ":PROPERTIES:\n" contents ":END:"))))


;;;; Headline

(defun org-yazenn-pporg-headline (headline contents info)
  "Transcode HEADLINE element back into Org syntax.
CONTENTS is its contents, as a string or nil.  INFO is ignored."
  (unless (org-element-property :footnote-section-p headline)
    (unless (plist-get info :with-todo-keywords)
      (org-element-put-property headline :todo-keyword nil))
    (unless (plist-get info :with-tags)
      (org-element-put-property headline :tags nil))
    (unless (plist-get info :with-priority)
      (org-element-put-property headline :priority nil))
    (org-element-put-property headline :level
			      (org-export-get-relative-level headline info))
    (let* ((pdrawerp (org-element-property :has_property_drawer headline))
           (fname (org-element-property :EXPORT_FILE_NAME headline))
           )
      (if (and (not pdrawerp) fname)
          (let ((pre-blank (or (org-element-property :pre-blank headline) 0)))
            (org-element-put-property headline :pre-blank 0)
            (org-element-headline-interpreter
             headline
             (concat
              ":PROPERTIES:\n:EXPORT_FILE_NAME: " fname "\n:END:\n"
              (make-string (1+ pre-blank) ?\n) contents)))
        (org-element-headline-interpreter headline contents)))))


;;;; Keyword

(defun org-yazenn-pporg-keyword (keyword _contents _info)
  "Transcode KEYWORD element back into Org syntax.
CONTENTS is nil.  INFO is ignored."
  (let ((key (org-element-property :key keyword)))
    (unless (member key '("TITLE" "OPTIONS" "EXPORT_FILE_NAME"))
      ;; 上記に羅列されているキーワードは除去される。
      ;; それ以外はキーワードのキーが小文字になって出力される。
      (org-element-keyword-interpreter keyword nil))))


;;;; Link

;; heading -> *heading表示文字列 リンク文字列
;; リンク文字列は
;; 別headingの場合
;; level1 https://zenn.dev/アカウント名/books/本slug/viewer/level1 slug
;; level2以上 https://zenn.dev/アカウント名/books/本slug/viewer/level1 slug#anchor文字列
;; 同じheadingの場合は *heading表示文字列
;;
;; ディスクリプションは、titleのみ org-export-get-alt-title
;; heading表示文字列
;; anchor文字列
;; level1 slug 全level1headingに対して作る必要あり

(defun org-yazenn-pporg-link (link desc info)
  "Transcode LINK object back into Org syntax.
DESC is the description of the link, as a string, or nil.
INFO is a plist containing current export state."
  (let ((type (org-element-property :type link)))
    (cond
     ((member type '("custom-id" "id" "fuzzy"))
      (let ((destination (if (string= type "fuzzy")
                             (org-export-resolve-fuzzy-link link info)
                           (org-export-resolve-id-link link info))))
        (pcase (org-element-type destination)
          ('plain-text
           (org-element-link-interpreter link desc))
          ('headline
           (let ((level (org-export-get-relative-level destination info))
                 (description
	              (cond ((org-string-nw-p desc))
                        ((org-trim
                          (org-export-data
                           (org-element-property :title destination) info)))))
                 (bookslug (plist-get info :yazenn-book-slug)))
             (if (= level 1)
                 (format "[[%s][%s]]"
                         (org-yazenn-pporg-chapter-url
                          destination
                          org-yazenn-zenndev-username bookslug) description)
               (let ((dest-headline
                      (org-yazenn-pporg--get-toplevel-headline-element
                       destination info))
                     (link-headline
                      (org-yazenn-pporg--get-toplevel-headline-element link info)))
                 (if (equal dest-headline link-headline)
                     ;; 同じファイル
                     (format "[[*%s]]" description)
                   ;; 別のファイル
                   (format "[[%s#%s][%s]]"
                           (org-yazenn-pporg-chapter-url
                            dest-headline org-yazenn-zenndev-username bookslug)
                           (org-yazenn-pporg--title-anchor destination info)
                           description))))))
          (_
           (let ((destination (org-element-lineage destination 'headline))
                 (level (org-export-get-relative-level destination info))
                 (description
	              (cond ((org-string-nw-p desc))
                        ((org-trim
                          (org-export-data
                           (org-element-property :title destination) info)))))
                 (bookslug (plist-get info :yazenn-book-slug)))
             (if (= level 1)
                 (format "[[%s][%s]]"
                         (org-yazenn-pporg-chapter-url
                          destination org-yazenn-zenndev-username bookslug)
                         description)
               (let ((dest-headline
                      (org-yazenn-pporg--get-toplevel-headline-element
                       destination info))
                     (link-headline
                      (org-yazenn-pporg--get-toplevel-headline-element link info)))
                 (if (equal dest-headline link-headline)
                     ;; 同じファイル
                     (format "[[*%s][%s]]" description description)
                   ;; 別のファイル
                   (format "[[%s#%s][%s]]"
                           (org-yazenn-pporg-chapter-url dest-headline org-yazenn-zenndev-username bookslug)
                           (org-yazenn-pporg--title-anchor destination info)
                           description)))))))))
     (t
      (org-element-link-interpreter link desc)))))


;;;; Template

(defun org-yazenn-pporg-template (contents info)
  "Return Org document template with document keywords.
CONTENTS is the transcoded contents string.  INFO is a plist used
as a communication channel."
  (concat
   (let ((title (or (org-export-data (plist-get info :title) info)
                    (plist-get info :input-file)
                    (buffer-name (buffer-base-buffer))
                    "untitled")))
     (concat "#+title: " title "\n"))
   "#+export_file_name: config\n"
   (org-element-normalize-string
    (mapconcat #'identity
	           (org-element-map (plist-get info :parse-tree) 'keyword
		         (lambda (k)
		           (and (string-equal (org-element-property :key k) "OPTIONS")
			            (concat "#+options: "
				                (org-element-property :value k)))))
	           "\n"))
   contents))



;;; Filter Functions

;;;; Options

(defun org-yazenn-pporg--set-with-properties (exp-plist _backend)
  "Force :with-properties to be t.
EXP-PLIST is a plist containing export options.  BACKEND is the
export backend currently used."
  (let ((exp-plist (plist-put exp-plist :with-properties t)))
    exp-plist))


;;;; Parse-Tree

(defun org-yazenn-pporg--add-missing-sections (tree _backend _info)
  "Ensure each headline has an associated section.

TREE is the parse tree being exported.

Footnotes relative to the headline are inserted in the section,
using `org-yazenn-pporg-section'.  However, this function is not called if
the headline doesn't contain any section in the first place, so
we make sure it is always called."
  (org-element-map tree 'headline
    (lambda (h)
      (let ((first-child (car (org-element-contents h)))
	        (new-section (org-element-create 'section)))
	    (pcase (org-element-type first-child)
	      (`section nil)
	      (`nil (org-element-adopt h new-section))
	      (_ (org-element-insert-before new-section first-child))))))
  tree)


(defun org-yazenn-pporg--set-slugs (tree _backend info)
  "Set a slug string for each headline.
TREE is the parse tree being exported.  INFO is a plist containing
current export state."
  (let ((cnt 0)
        (slugfunc (plist-get info :yazenn-book-format-slug-function)))
    (org-element-map tree 'headline
      (lambda (h)
        (when (= (org-element-property :level h) 1)
          (let* ((n (number-to-string (cl-incf cnt)))
                 (bookslug (plist-get info :yazenn-book-slug))
                 (orig (org-element-property :EXPORT_FILE_NAME h))
                 (title (org-export-data (org-element-property :title h) info))
                 (slug (funcall slugfunc n bookslug title orig)))
            (org-element-put-property h :EXPORT_FILE_NAME slug))
            ))))
  tree)


;;; End-user functions

;;;###autoload
(defun org-yazenn-pporg-export-as-org
    (&optional async subtreep visible-only body-only ext-plist)
  "Export current buffer to an Org buffer.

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

When optional argument BODY-ONLY is non-nil, strip document
keywords from output.

EXT-PLIST, when provided, is a property list with external
parameters overriding Org default settings, but still inferior to
file-local settings.

Export is done in a buffer named \"*Org ORG Export*\", which will
be displayed when `org-export-show-temporary-export-buffer' is
non-nil."
  (interactive)
  (org-export-to-buffer 'yazennpporg "*Org Pre MD Zenn Export*"
    async subtreep visible-only body-only ext-plist (lambda () (org-mode))))


;;;###autoload
(defun org-yazenn-pporg-export-to-org
    (&optional async subtreep visible-only body-only ext-plist)
  "Export current buffer to an Org file.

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

When optional argument BODY-ONLY is non-nil, strip document
keywords from output.

EXT-PLIST, when provided, is a property list with external
parameters overriding Org default settings, but still inferior to
file-local settings.

Return output file name."
  (interactive)
  (let ((outfile (org-export-output-file-name ".org" subtreep)))
    (org-export-to-file 'yazennpporg outfile
      async subtreep visible-only body-only ext-plist)))


;;; provide

(provide 'ox-yazenn-pporg)

;;; ox-yazenn-pporg.el ends here
