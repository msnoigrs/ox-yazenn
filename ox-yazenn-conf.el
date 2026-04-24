;;; ox-yazenn-conf.el --- Configuration of Zenn.dev Backend for Org Export Engine -*- lexical-binding: t; -*-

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
;; This library implements a Markdown backend available in Zenn.dev for
;; Org exporter.

;;; Code:

(require 'ox)


;;; User-Configurable Variables

(defgroup org-export-yazenn nil
  "Options for exporting Org mode files to Markdown available in Zenn.dev."
  :tag "Org Export MD available in Zenn.dev"
  :group 'org-export)


(defcustom org-yazenn-zenndev-username nil
  "User NAME for Zenn.dev site."
  :group 'org-export-yazenn
  :type 'string)


(defcustom org-yazenn-headline-spacing '(1 . 1)
  "Number of blank lines inserted around headlines.

This variable can be set to a cons cell.  In that case, its car
represents the number of blank lines present before headline
contents whereas its cdr reflects the number of blank lines after
contents.

A nil value replicates the number of blank lines found in the
original Org buffer at the same place."
  :group 'org-export-yazenn
  :type '(choice
	  (const :tag "Replicate original spacing" nil)
	  (cons :tag "Set a uniform spacing"
		(integer :tag "Number of blank lines before contents")
		(integer :tag "Number of blank lines after contents"))))


(defcustom org-yazenn-headline-style 'atx
  "Style used to format headlines.
This variable can be set to either `atx', `setext', or `mixed'.

Mixed style uses Setext style markup for the first two headline levels
and uses ATX style markup for the remaining four levels."
  :group 'org-export-yazenn
  :type '(choice
	  (const :tag "Use \"atx\" style" atx)
	  (const :tag "Use \"Setext\" style" setext)
      (const :tag "Use \"mixed\" style" mixed)))


(defcustom org-yazenn-preserve-filling t
  "When non-nil, text filling done in Org will be retained in Markdown."
  :group 'org-export-yazenn
  :type 'boolean)


(defcustom org-yazenn-paragraph-spacing 1
  "Number of white lines between paragraphs.
If the value is an integer, add this number of blank lines
between contiguous paragraphs.  If is it the symbol `auto', keep
the same number of blank lines as in the original document."
  :group 'org-export-yazenn
  :type '(choice
	  (integer :tag "Number of blank lines")
	  (const :tag "Preserve original spacing" auto)))


;;;; Footnotes

(defcustom org-yazenn-toplevel-hlevel 1
  "Heading level to use for level 1 Org headings in markdown export.

If this is 1, headline levels will be preserved on export.  If this is
2, top level Org headings will be exported to level 2 markdown
headings, level 2 Org headings will be exported to level 3 markdown
headings, and so on.

Incrementing this value may be helpful when creating markdown to be
included into another document or application that reserves top-level
headings for its own use."
  :group 'org-export-yazenn
  :type 'integer)


;;;; Drawers

(defcustom org-yazenn-format-drawer-function (lambda (_name contents) contents)
  "Function called to format a drawer in Markdown code.

The function must accept two parameters:
  NAME      the drawer name, like \"LOGBOOK\"
  CONTENTS  the contents of the drawer.

The function should return the string to be exported.

For example, the variable could be set to the following function
in order to mimic default behaviour:

\(defun org-yazenn-format-drawer-default \(name contents\)
  \"Format a drawer element for Markdown export.\"
  contents\)"
  :group 'org-export-yazenn
  :type 'function)


;;;; Inlinetasks

(defcustom org-yazenn-format-inlinetask-function nil
  "Function called to format an inlinetask in Markdown code.

The function must accept six parameters:
  TODO      the todo keyword, as a string
  TODO-TYPE the todo type, a symbol among `todo', `done' and nil.
  PRIORITY  the inlinetask priority, as a string
  NAME      the inlinetask name, as a string.
  TAGS      the inlinetask tags, as a list of strings.
  CONTENTS  the contents of the inlinetask, as a string.

The function should return the string to be exported."
  :group 'org-export-yazenn
  :type 'function)


;;;; Links :: Inline images

;; https://zenn.dev/zenn/articles/deploy-github-images
(defcustom org-yazenn-inline-image-rules
  `(("file" . ,(regexp-opt '(".jpeg" ".jpg" ".png" ".gif" ".webp")))
    ("http" . ,(regexp-opt '(".jpeg" ".jpg" ".png" ".gif" ".webp")))
    ("https" . ,(regexp-opt '(".jpeg" ".jpg" ".png" ".gif" ".webp"))))
  "Rules characterizing image files that can be inlined into Markdown.
A rule consists in an association whose key is the type of link
to consider, and value is a regexp that will be matched against
link's path."
  :group 'org-export-yazenn
  :type '(alist :key-type (string :tag "Type")
		:value-type (regexp :tag "Path")))


(defcustom org-yazenn-special-link-alist '(("github.com" . "")
                                           ("www.youtubu.com" . "")
                                           ("x.com" . "")
                                           ("twitter.com" . "")
                                           ("gist.github.com" . "gist")
									       ("codepen.io" . "codepen")
									       ("www.slideshare.net" . "slideshare")
                                           ("speakerdeck.com" . "speakerdeck")
									       ("www.docswell.com" . "docswell")
                                           ("jsfiddle.net" . "jsfiddle")
                                           ("codesandbox.io" . "codesandbox")
                                           ("stackblitz.com" . "stackblitz")
                                           ("www.figma.com" . "figma")
                                           ("blueprintue.com" . "blueprintue"))
  "Alist of embed url list available in Zenn.dev.

The key is a string to host of url.  The value are a string to correspoinding
string.  An Empty string is specified, then it is represented as is."
  :group 'org-export-yazenn
  :type 'alist)


;;;; for Article

(defcustom org-yazenn-article-emoji "🔖"
  "Emoji used as an eye-catcher in an article.  Only one character."
  :group 'org-export-yazenn
  :type 'string)


(defcustom org-yazenn-article-type "tech"
  "Type of article to be specified for front matter.  `tech' or `idea'."
  :group 'org-export-yazenn
  :type 'string)


(defcustom org-yazenn-article-published t
  "Non-nil means the article is set to be published."
  :group 'org-export-yazenn
  :type 'boolean)


(defcustom org-yazenn-article-published-at nil
  "Non-nil means to set the time at which the article will be published."
  :group 'org-export-yazenn
  :type 'string)


(defcustom org-yazenn-article-with-published nil
  "Non-nil means output availability is determined according to ZENN_PUBLISHED."
  :group 'org-export-yazenn
  :type 'boolean)


;;;; for Book

(defcustom org-yazenn-book-published t
  "Non-nil means the book is set to be published."
  :group 'org-export-yazenn
  :type 'boolean)


(defcustom org-yazenn-book-price 0
  "Set the Price.  If you want to charge a fee, set this between 200 and 5000.
0 meeans free."
  :group 'org-export-yazenn
  :type 'integer)


(defcustom org-yazenn-book-with-published nil
  "Non-nil means output availability is determined according to ZENN_PUBLISHED."
  :group 'org-export-yazenn
  :type 'boolean)


(defcustom org-yazenn-book-format-slug-function (lambda (n bookslug _title fname)
                                                  (cond (fname fname)
                                                        (t (concat bookslug "_" n))))
  "Function called to format a slug for chapter.

The function must accept three parameters:
  N         chapter index string.
  BOOKSLUG  the slug of this book.
  TITLE     headline title with level 1.
  FNAME     EXPORT_FILE_NAME property value.

The function should return the string to be exported."
  :group 'org-export-yazenn
  :type 'function)

;;; provide

(provide 'ox-yazenn-conf)

;;; ox-yazenn-conf.el ends here
