;;; ox-yazenn-md.el --- Markdown Backend available in Zenn.dev for Org Export Engine -*- lexical-binding: t; -*-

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

(require 'org-macs)
(require 'cl-lib)
(require 'url-util)
(require 'ox-yazenn-conf)


;;; Variables

(defconst org-yazenn-anchor-allowed-chars
  (url--allowed-chars
   (append '(?! ?' ?\( ?\) ?*)
           url-unreserved-chars))) ;; ?- ?_ ?. ?~


;;; Define Backend

(org-export-define-backend 'yazennmd
  '((bold . org-yazenn-md-bold)
    (center-block . org-yazenn-md-center-block)
    (clock . org-yazenn-md-clock)
    (code . org-yazenn-md-code)
    (drawer . org-yazenn-md-drawer)
    (dynamic-block . org-yazenn-md-dynamic-block)
    (entity . org-yazenn-md-entity)
    (example-block . org-yazenn-md-example-block)
    (export-block . org-yazenn-md-export-block)
    (export-snippet . org-yazenn-md-export-snippet)
    (fixed-width . org-yazenn-md-fixed-width-block)
    (footnote-reference . org-yazenn-md-footnote-reference)
    (headline . org-yazenn-md-headline)
    (horizontal-rule . org-yazenn-md-horizontal-rule)
    (inlinetask . org-yazenn-md-inlinetask)
    (inner-template . org-yazenn-md-inner-template)
    (italic . org-yazenn-md-italic)
    (item . org-yazenn-md-item)
    (keyword . org-yazenn-md-keyword)
    (latex-environment . org-yazenn-md-latex-environment)
    (latex-fragment . org-yazenn-md-latex-fragment)
    (line-break . org-yazenn-md-line-break)
    (link . org-yazenn-md-link)
    (node-property . org-yazenn-md-node-property)
    (paragraph . org-yazenn-md-paragraph)
    (plain-list . org-yazenn-md-plain-list)
    (plain-text . org-yazenn-md-plain-text)
    (planning . org-yazenn-md-planning)
    (property-drawer . org-yazenn-md-property-drawer)
    (quote-block . org-yazenn-md-quote-block)
    (radio-target . org-yazenn-md-radio-target)
    (section . org-yazenn-md-section)
    (special-block . org-yazenn-md-special-block)
    (src-block . org-yazenn-md-src-block)
    (statistics-cookie . org-yazenn-md-statistics-cookie)
    (strike-through . org-yazenn-md-strike-through)
    (subscript . org-yazenn-md-subscript)
    (superscript . org-yazenn-md-superscript)
    (table . org-yazenn-md-table)
    (table-cell . org-yazenn-md-table-cell)
    (table-row . org-yazenn-md-table-row)
    (target . org-yazenn-md-target)
    (template . org-yazenn-md-template)
    (timestamp . org-yazenn-md-timestamp)
    (underline . org-yazenn-md-underline)
    (verbatim . org-yazenn-md-verbatim)
    (verse-block . org-yazenn-md-verse-block)
    )
  ;; :menu-entry
  ;; '(?z "Export to MD available in Zenn.dev"
  ;;      ((?Z "As MD buffer" org-yazenn-md-export-as-markdown)
  ;;       (?z "As MD file" org-yazenn-md-export-to-markdown)))
  :options-alist
  '((:yazenn-format-drawer-function nil nil org-yazenn-format-drawer-function)
    (:yazenn-format-inlinetask-function nil nil org-yazenn-format-inlinetask-function)
    (:yazenn-headline-style nil nil org-yazenn-headline-style)
    (:yazenn-headline-spacing nil nil org-yazenn-headline-spacing)
    (:yazenn-inline-image-rules nil nil org-yazenn-inline-image-rules)
    (:yazenn-paragraph-spacing nil nil org-yazenn-paragraph-spacing)
    (:yazenn-preserve-filling "PRESERVE_FILLING" nil org-yazenn-preserve-filling)
    (:yazenn-special-link-alist nil nil org-yazenn-special-link-alist)
    (:yazenn-toplevel-hlevel nil nil org-yazenn-toplevel-hlevel))
  :filters-alist '((:filter-headline . org-yazenn-md-filter-headline-blank-lines)
                   (:filter-parse-tree . (org-yazenn-md-filter-plain-list-spacing
                                          org-yazenn-md-filter-paragraph-spacing))))



;;; Internal functions

(defun org-yazenn--keywords (str)
  "Format the string for the topics in front matter.  STR is a input string."
  (let ((spslt (split-string str "[[:space:]]+"))
        (cmslt (split-string str ",[[:space:]]+")))
    (cond
     ((and (= (length spslt) 1) (= (length cmslt) 1))
      (let ((ret (car spslt)))
        (if (string-match "\\`\".*\"\\'" ret) ret (format "\"%s\"" ret))))
     ((= (length cmslt) 1) ;; space separated
      (if (string-match "\\`\".*\"\\'" (car spslt))
          (mapconcat
           (function
            (lambda (s) s))
           spslt ", ")
        (mapconcat
         (function
          (lambda (s) (format "\"%s\"" s)))
          spslt ", ")))
     (t ;; comma separated
      (if (string-match "\\`\".*\"\\'" (car cmslt))
          (mapconcat
           (function
            (lambda (s) s))
           cmslt ", ")
        (mapconcat
         (function
          (lambda (s) (format "\"%s\"" s)))
          cmslt ", "))))))


(defun org-yazenn--code-markup (text)
  "Format code TEXT markup."
  (format (cond ((not (string-match "`" text)) "`%s`")
		        ((or (string-prefix-p "`" text)
		             (string-suffix-p "`" text))
		         "`` %s ``")
		        (t "``%s``"))
	      text))


(defun org-yazenn--headline-title (style level title)
  "Generate a headline title in the preferred Markdown headline style.
STYLE is the preferred style (`atx' or `setext').  LEVEL is the
header level.  TITLE is the headline title.  TAGS are the tags set on
the section."
  ;; Use "Setext" style
  (if (and (memq style '(setext mixed)) (< level 3))
      (let* ((underline-char (if (= level 1) ?= ?-))
             (underline (concat (make-string (string-width title) underline-char)
				                "\n")))
        (concat title "\n" underline "\n"))
    ;; Use "Atx" style
    (let ((level-mark (make-string level ?#)))
      (concat level-mark " " title "\n\n"))))


(defun org-yazenn--footnote-formatted (footnote _info)
  "Formats a single footnote entry FOOTNOTE.
FOOTNOTE is a cons cell of the form (number . definition).
INFO is a plist with contextual information."
  (let ((fn-num (car footnote))
        (fn-text (cdr footnote)))
    (concat (format "[^%s]:" fn-num) " " fn-text "\n")))


(defun org-yazenn--footnote-section (info)
  "Format the footnote section.
INFO is a plist used as a communication channel."
  (let* ((fn-alist (org-export-collect-footnote-definitions info))
         (fn-alist (cl-loop for (n _type raw) in fn-alist collect
                            (cons n (org-trim (org-export-data raw info)))))
         (headline-style (plist-get info :yazenn-headline-style))
         (section-title (org-export-translate "Footnotes" :default info)))
    (when fn-alist
      (format "%s%s"
              (org-yazenn--headline-title headline-style (plist-get info :yazenn-toplevel-hlevel) section-title)
              (mapconcat (lambda (fn) (org-yazenn--footnote-formatted fn info))
                         fn-alist
                         "\n")))))


;; TODO あらかじめ全ヘッドラインを走査して、被っている場合の考慮をすべきか
;; https://zenn.dev/k_kuroguro/articles/759fefb5b07667
(defun org-yazenn--title-anchor (title)
  "Generate anchor ID string for Zenn.dev.
TITLE is headline title."
  (replace-regexp-in-string
   "[\(\)]" "\\\\\\&"
   (url-hexify-string
    (replace-regexp-in-string "[[:blank:]]+" "-"
                              (downcase
                               (replace-regexp-in-string
                                "\\$[^[:blank:]$]+\\$" "" title))
                              org-yazenn-anchor-allowed-chars))))



;;; Transcode Functions

;;;; Bold

(defun org-yazenn-md-bold (_bold contents _info)
  "Transcode BOLD object into Markdown format.
CONTENTS is the text within bold markup.  INFO is a plist used as
a communication channel."
  (if (string-match "\\`\\(\\*\\{2\\}\\)\\([^\000]*\\)\\1\\'" contents)
      (format "**\\*%s\\***" (match-string 2 contents))
    (format "**%s**" contents)))


;;;; Center Block

(defun org-yazenn-md-center-block (_center-block contents _info)
  "Transcode a CENTER-BLOCK element from Org to Markdown.
CONTENTS holds the contents of the center block.  INFO is a plist
holding contextual information."
  contents)


;;;; Clock

(defun org-yazenn-md-clock (clock _contents _info)
  "Transcode a CLOCK object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (concat org-clock-string " "
		  (org-timestamp-translate (org-element-property :value clock))
		  (let ((time (org-element-property :duration clock)))
			(and time
				 (concat " => "
						 (apply 'format
								"%2s:%02s"
								(org-split-string time ":")))))))


;;;; Code

(defun org-yazenn-md-code (code _contents _info)
  "Transcode a CODE object from Org to Markdown.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  (org-yazenn--code-markup (org-element-property :value code)))


;;;; Drawer

(defun org-yazenn-md-drawer (drawer contents info)
  "Transcode a DRAWER element from Org to Markdown.
CONTENTS holds the contents of the block.  INFO is a plist
holding contextual information."
  (funcall (plist-get info :yazenn-format-drawer-function)
	   (org-element-property :drawer-name drawer)
	   contents))


;;;; Dynamic Block

(defun org-yazenn-md-dynamic-block (_dynamic-block contents _info)
  "Transcode a DYNAMIC-BLOCK element from Org to Markdown.
CONTENTS holds the contents of the block.  INFO is a plist
holding contextual information."
  contents)


;;;; Entity

(defun org-yazenn-md-entity (entity _contents _info)
  "Transcode an ENTITY object from Org to Markdown.
CONTENTS are the definition itself.  INFO is a plist holding
contextual information."
  (let ((ent (org-element-property :latex entity)))
    (if (org-element-property :latex-math-p entity)
        (format "$%s$" ent)
      (org-element-property :utf-8 entity))))


;;;; Example Block

(defun org-yazenn-md-example-block (example-block _contents info)
  "Transcode EXAMPLE-BLOCK element into Markdown format.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  ;; indent blockは使わない
  ;; (concat "\n"
  ;;         (replace-regexp-in-string
  ;;          "^" "    "
  ;;          (org-remove-indentation
  ;;           (org-export-format-code-default example-block info)))))
  (let ((value (org-string-nw-p (org-element-property :value example-block))))
    (when value
        (concat "```\n" value "```"))))


;;;; Export Block

(defun org-yazenn-md-export-block (export-block _contents _info)
  "Transcode a EXPORT-BLOCK element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (when (member (org-element-property :type export-block) '("MD" "MARKDOWN" "ZENN"))
    (org-element-property :value export-block)))


;;;; Export Snippet

(defun org-yazenn-md-export-snippet (export-snippet _contents _info)
  "Transcode a EXPORT-SNIPPET object from Org to Markdown available in Zenn.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (when (eq (org-export-snippet-backend export-snippet) 'zenn)
    (org-element-property :value export-snippet)))


;;;; Fixed-Width Block

(defun org-yazenn-md-fixed-width-block (fixed-width-block _contents info)
  "Transcode FIXED-WIDTH-BLOCK element into Markdown format.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  ;; indent blockは使わない
  ;; (concat "\n"
  ;;         (replace-regexp-in-string
  ;;          "^" "    "
  ;;          (org-remove-indentation
  ;;           (org-export-format-code-default example-block info)))))
  (let ((value (org-string-nw-p (org-element-property :value fixed-width-block))))
    (when value
        (concat "```\n" value "\n```"))))


;;;; Footnote Reference

(defun org-yazenn-md-footnote-reference (footnote-reference _contents info)
  "Transcode a FOOTNOTE-REFERENCE element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (format "[^%s]" (org-export-get-footnote-number footnote-reference info)))


;;;; Headline

(defun org-yazenn--build-title (element info fallbackp &optional notags)
  "Format ELEMENT title and return it.

ELEMENT is either an `headline' or `inlinetask' element.  INFO is
a plist used as a communication channel.

If optional argument NOTAGS is non-nil, no tags will be added to
the title.

If FALLBACKP is not nil, returns the title for fallback."
  (let* ((headlinep (org-element-type-p element 'headline))
         (numbers
          ;; Numberring is specific to headlines.
          (and headlinep (org-export-numbered-headline-p element info)
               ;; All tests passed: build numbering string.
               (concat
                (mapconcat #'number-to-string
                           (org-export-get-headline-number element info) ".")
                " ")))
         (text
          (org-trim
           (org-export-data (org-element-property :title element) info)))
         (todo
          (and (plist-get info :with-todo-keywords)
               (let ((todo (org-element-property :todo-keyword element)))
                 (and todo (concat (org-export-data todo info) " ")))))
         (tags
          (and (not notags)
               (plist-get info :with-tags)
               (let ((tag-list (org-export-get-tags element info)))
                 (and tag-list
                      (concat "　" (org-make-tag-string tag-list))))))
         (priority
          (and (plist-get info :with-priority)
               (let ((char (org-element-property :priority element)))
                 (and char (format "[#%c] " char))))))
    (if fallbackp
        (let ((bullet
	           (if (org-export-numbered-headline-p element info)
		           (concat (number-to-string
			                (car (last (org-export-get-headline-number
				                        element info))))
			               ".")
                 "-")))
          (concat bullet (make-string (- 4 (length bullet)) ?\s) todo priority text tags))
      (concat numbers todo priority text tags))))


(defun org-yazenn-md-headline (headline contents info)
  "Transcode HEADLINE element into Markdown format.
CONTENTS is the headline contents.  INFO is a plist used as
a communication channel."
  (unless (org-element-property :footnote-section-p headline)
    (let* ((style (plist-get info :yazenn-headline-style))
           (level (+ (org-export-get-relative-level headline info)
                     (1- (plist-get info :yazenn-toplevel-hlevel))))
           (fallbackp (or (org-export-low-level-p headline info)
                          (not (memq style '(atx mixed setext)))
                          (and (memq style '(atx mixed))
                               (> level 6))
	                      (and (eq style 'setext)
                               (> level 2))))
           ;; Headline text
	       (heading (org-yazenn--build-title headline info fallbackp)))
      (if fallbackp
          (concat heading "\n\n"
	              (and contents (replace-regexp-in-string "^" "    " contents)))
        (let* (;; Blank lines between headline and its contents.
               ;; `org-yazenn-headline-spacing', when set, overwrites
               ;; original buffer's spacing.
               (headline-spacing (plist-get info :yazenn-headline-spacing))
               (pre-blanks
                (make-string
                 (if headline-spacing (car headline-spacing)
                   (org-element-property :pre-blank headline)) ?\n)))
	      (concat pre-blanks
                  (org-yazenn--headline-title style level heading) contents))))))


;;;; Horizontal Rule

(defun org-yazenn-md-horizontal-rule (_horizontal-rule _contents _info)
  "Transcode HORIZONTAL-RULE element into Markdown format.
CONTENTS is the horizontal rule contents.  INFO is a plist used
as a communication channel."
  "---")


;;;; Inlinetask

(defun org-yazenn-md-inlinetask (inlinetask contents info)
  "Transcode an INLINETASK element from Org to Markdown.
CONTENTS holds the contents of the block.  INFO is a plist
holding contextual information."
  (let ((title (org-export-data (org-element-property :title inlinetask) info))
		(todo (and (plist-get info :with-todo-keywords)
				   (let ((todo (org-element-property :todo-keyword inlinetask)))
					 (and todo (org-export-data todo info)))))
		(todo-type (org-element-property :todo-type inlinetask))
		(tags (and (plist-get info :with-tags)
				   (org-export-get-tags inlinetask info)))
		(priority (and (plist-get info :with-priority)
					   (org-element-property :priority inlinetask))))
    ;; If `org-yazenn-format-inlinetask-function' is provided, call it
    ;; with appropriate arguments.
    (if (functionp org-yazenn-format-inlinetask-function)
		(funcall org-yazenn-format-inlinetask-function
				 todo todo-type priority title tags contents)
      ;; Otherwise, use a default template.
       (let ((full-title
			  (concat
			   (when todo (format "%s" todo))
			   (when priority (format "\#%c " priority))
			   title
			   (when tags (format ":%s:"
								  (mapconcat 'identity tags ":"))))))
		 (format (concat "> %s\n\n"
						 "> %s\n")
				 full-title contents)))))


;;;; Inner template

(defun org-yazenn-md-inner-template (contents info)
  "Return complete document string after Markdown conversion.
CONTENTS is the transcoded contents string.  INFO is a plist
holding export options."
  (org-element-normalize-string
   (concat
	;; 1. Document's body.
	contents
    "\n"
	;; 2. Footnote definitions.
    (org-yazenn--footnote-section info))))


;;;; Italic

(defun org-yazenn-md-italic (_italic contents _info)
  "Transcode ITALIC from Org to Markdown.
CONTENTS is the text with italic markup.  INFO is a plist holding
contextual information."
  (if (string-match "\\`\\(_\\{1\\}\\)\\([^\000]*\\)\\1\\'" contents)
      (format "_\\_%s\\__" (match-string 2 contents))
  (format "_%s_" contents)))


;;;; Item

(defun org-yazenn--indent-string (s width)
  "Indent string S by WIDTH white spaces.
Empty lines are not indented."
  (when (stringp s)
    (replace-regexp-in-string
     "\\(^\\)\\(?:.*\\S-\\)" (make-string width ? ) s nil nil 1)))


(defun org-yazenn-md--checkbox (item _info)
  "Return checkbox string for ITEM or nil.
INFO is a plist used as a communication channel."
  (cl-case (org-element-property :checkbox item)
	(on "[X] ")
	(off "[ ] ")
	(trans "🔳 ")))


(defun org-yazenn-md-item (item contents info)
  "Transcode ITEM element into Markdown format.
CONTENTS is the item contents.  INFO is a plist used as
a communication channel."
  (let* ((checkbox (org-yazenn-md--checkbox item info))
		 (list-type (org-element-property :type (org-element-parent item)))
		 (tag (let ((tag (org-element-property :tag item)))
	            (and tag (format "**%s:** "(org-export-data tag info)))))
		 (bullet
		  (org-list-bullet-string
		   (cond
			((eq list-type 'ordered)
			 ;; Return correct number for ITEM, paying attention to
			 ;; counters.
			 (let* ((struct (org-element-property :structure item))
					(bul (org-element-property :bullet item))
					(num (number-to-string
						  (car (last (org-list-get-item-number
									  (org-element-begin item)
									  struct
									  (org-list-prevs-alist struct)
									  (org-list-parents-alist struct)))))))
			   (replace-regexp-in-string "[0-9]+" num bul)))
			(t "-"))))
		 (width (string-width bullet))
         (contents (org-yazenn--indent-string contents width)))
    (concat bullet checkbox tag (org-trim contents))))


;;;; Keyword

(defun org-yazenn-md-keyword (keyword _contents _info)
  "Transcode a KEYWORD element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (pcase (org-element-property :key keyword)
    ((or "MARKDOWN" "MD" "ZENN") (org-element-property :value keyword))))


;;;; Latex Environment

(defun org-yazenn-md-latex-environment (latex-environment _contents info)
  "Transcode a LATEX-ENVIRONMENT element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (when (plist-get info :with-latex)
    (concat "$$\n\n"
            (org-remove-indentation (org-element-property :value latex-environment))
            "\n$$\n")))


;;;; Latex Fragment

(defun org-yazenn-md-latex-fragment (latex-fragment _contents info)
  "Transcode a LATEX-FRAGMENT object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (let* ((prev-element (org-export-get-previous-element latex-fragment info))
         (prevln (if prev-element "\n" ""))
         (value (org-element-property :value latex-fragment)))
    (cond
     ((string-match "\\`\\(\\$\\{2\\}\\)\\([^\000]*\\)\\1\\'" value)
      (format (concat prevln "$$\n%s\n$$\n") (org-trim (match-string 2 value))))
     ((string-match "\\`\\(\\$\\{1\\}\\)\\([^\000]*\\)\\1\\'" value)
      (format "$%s$" (org-trim (match-string 2 value))))
     ((string-match "\\`\\\\(\\([^\000]*\\)\\\\)\\'" value)
      (format "$%s$" (org-trim (match-string 1 value))))
     ((string-match "\\`\\\\\\[\\([^\000]*\\)\\\\\\]\\'" value)
      (format (concat prevln "\n$$\n\n%s\n\n$$\n\n") (org-trim (match-string 1 value))))
     (t value))))


;;;; Line Break

(defun org-yazenn-md-line-break (_line-break _contents _info)
  "Transcode LINE-BREAK object into Markdown format.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  "  \n")


;;;; Link

(defun org-yazenn-md-inline-image-p (link info)
  "Non-nil when LINK is meant to appear as an image.
INFO is a plist used as a communication channel.  LINK is an
inline image when it has no description and targets an image
file (see `org-yazenn-inline-image-rules' for more information), or
if its description is a single link targeting an image file."
  (if (not (org-element-contents link))
      (org-export-inline-image-p
       link (plist-get info :yazenn-inline-image-rules))
    (not
     (let ((link-count 0))
       (org-element-map (org-element-contents link)
		   (cons 'plain-text org-element-all-objects)
		 (lambda (obj)
		   (cl-case (org-element-type obj)
			 (plain-text (not (org-yazenn-string-image-p obj)))
			 (link (if (= link-count 1) t
					 (cl-incf link-count)
					 (not (org-export-inline-image-p
						   obj (plist-get info :yazenn-inline-image-rules)))))
			 (otherwise t)))
         info t)))))


(defun org-yazenn-string-image-p (s)
  "Non-nil when S is meant to appear as an image."
  (if (and (string-prefix-p "/images/" s)
           (string-match
            (regexp-opt '(".jpeg" ".jpg" ".png" ".gif" ".webp")) s)) t
    (let* ((url (url-generic-parse-url s))
           (schema (url-type url))
           (filename (url-filename url)))
      (and
       (or (string= schema "https")
           (string= schema "http"))
       (string-match
        (regexp-opt '(".jpeg" ".jpg" ".png" ".gif" ".webp")) filename)))))


(defun org-yazenn-md-resolve-article-link (username file search)
  "Generate a URL for Zenn.dev another Org files.
SEARCH is search string.  FILE is a Org file.
USERNAME string are required.

This function allows resolving external links with a search
option, e.g.,

  [[file:file.org::*heading][description]]"
  (if username
      (if (file-exists-p file)
          (let ((slug (file-name-sans-extension (file-name-nondirectory file))))
            (if search
                (let ((heading
                       (with-current-buffer (find-file-noselect file)
                         (let ((inhibit-modification-hooks t)
                               (org-mode-hook nil)
                               (org-inhibit-start t))
                           (org-mode))
                         (org-with-point-at 1
                           (let ((org-link-search-must-match-exact-headline t))
                             (condition-case err
                                 (org-link-search search nil t)
                               (error
                                (error "%s for %s::%s" (error-message-string err) file search)))
                             (if (org-at-heading-p)
                                 (org-element-property :title (org-element-at-point))
                               nil))))))
                  (if heading
                      (let ((anchor (org-yazenn--title-anchor heading)))
                        (concat "https://zenn.dev/" username "/articles/" slug "#" anchor))
                    (concat "https://zenn.dev/" username "/articles/" slug)))
              (concat "https://zenn.dev/" username "/articles/" slug)))
        ;; not exists
        (concat file search))
    ;; username is not specified
    (concat file search)))


(defun org-yazenn-md-link (link desc info)
  "Transcode LINK object into Markdown format.
DESC is the description part of the link, or the empty string.
INFO is a plist holding contextual information.  See
`org-export-data'."
  ;; httpsとき、org-element-contentsは[]の２つ目の中が取得できるっぽい。
  ;; radioのとき、見えてるままの文字列が取得できるっぽい。
  ;; (勝手にリンクになるやつ) asciiの範囲は取得できるけど、
  ;; 日本語文字は取得できない
  ;; (let ((contents (org-element-contents link)))
  ;;   (when contents
  ;;     (message "link %s %s" (org-element-property :type link) (org-export-data contents info))))
  (let* ((link-org-files-as-otherpage
	      (lambda (raw-path search-option)
	        ;; Treat links to `file.org' as links to another article url.
            (let* ((url (url-generic-parse-url raw-path))
                   (schema (url-type url))
                   (filename (url-filename url))
                   (orgp (and
                          (or (not schema) (string= schema "file"))
                          (string= ".org" (downcase (file-name-extension filename "."))))))
              (if orgp
                  (org-yazenn-md-resolve-article-link org-yazenn-zenndev-username
                                                      filename
                                                      search-option)
                raw-path))))
	     (type (org-element-property :type link))
	     (raw-path (org-element-property :path link))
         (search-option (org-element-property :search-option link))
	     (path (cond
		        ((string= type "file")
		         (org-export-file-uri (funcall link-org-files-as-otherpage raw-path search-option)))
		        (t (concat type ":" raw-path))))
         (attributes-plist
		  (org-combine-plists
		   ;; Extract attributes from parent's paragraph.  HACK: Only
		   ;; do this for the first link in parent (inner image link
		   ;; for inline images).  This is needed as long as
		   ;; attributes cannot be set on a per link basis.
		   (let* ((parent (org-element-parent-element link))
				  (link (let ((container (org-element-parent link)))
						  (if (and (org-element-type-p container 'link)
								   (org-yazenn-md-inline-image-p link info))
							  container
							link))))
			 (and (eq link (org-element-map parent 'link #'identity info t))
				  (org-export-read-attribute :attr_zenn parent)))
		   ;; Also add attributes from link itself.
		   (org-export-read-attribute :attr_zenn link))))
    (cond
     ;; Link type is handled by a special function.
     ((org-export-custom-protocol-maybe link desc 'md info))
     ((member type '("custom-id" "id" "fuzzy"))
      (let ((destination (if (string= type "fuzzy")
			                 (org-export-resolve-fuzzy-link link info)
			               (org-export-resolve-id-link link info))))
	    (pcase (org-element-type destination)
	      (`plain-text ;; [[file:///xxx]]など
	       (let ((path (funcall link-org-files-as-otherpage destination)))
             (if (not desc) (format "<%s>" path)
	           (format "[%s](%s)" desc path))))
	      (`headline
           (let ((description
                  (cond ((org-string-nw-p desc))
                        ((org-yazenn--build-title destination info nil)))))
	         (format "[%s](#%s)" description (org-yazenn--title-anchor description))))
	      (_ ;; paragraph table etc.
	       (let* ((destination (org-element-lineage destination 'headline))
                  (description
	               (cond ((org-string-nw-p desc))
                         ((org-yazenn--build-title destination info nil)))))
             (if description
	             (format "[%s](#%s)"
                         raw-path
		                 (org-yazenn--title-anchor description))
               raw-path))))))
     ((org-yazenn-md-inline-image-p link info)
      (let* ((path (cond ((not (string-equal type "file"))
			              (concat type ":" raw-path))
			             (t raw-path)))
	         (caption (org-export-data
		               (org-export-get-caption
		                (org-element-parent-element link))
		               info))
             (alt (or (plist-get attributes-plist :alt) ""))
             (width (or (plist-get attributes-plist :width) ""))
             (width (if (org-string-nw-p width)
                        (concat " =" width "x") ""))
             (href (let* ((obj (org-element-contents link)))
                     (when obj (org-export-data obj info))))
             (captionline (if (org-string-nw-p caption)
                              (format "*%s*\n" caption)
                            "")))
        (if (org-string-nw-p href)
            (format "[![%s](%s%s)](%s)\n%s" alt href width path captionline)
            (format "![%s](%s%s)\n%s" alt path width captionline))))
     ((or (string= type "radio") (string= type "coderef"))
      (let* ((destination (org-element-lineage
                           (org-export-resolve-radio-link link info) 'headline))
             (anchor (org-yazenn--build-title destination info nil)))
	    (format "[%s](#%s)" desc (org-yazenn--title-anchor anchor))))
     (t
      (let* ((next-element (org-export-get-next-element link info))
             (next-string (when (org-element-type-p next-element 'plain-text)
                            (org-string-nw-p next-element)))
             (prev-element (org-export-get-previous-element link info))
             (parent-element (org-element-parent-element link))
             (singlep (and (org-element-type-p parent-element 'paragraph)
                           (not prev-element)
                           (not next-string))))
        (cond
         (desc (format "[%s](%s)" desc path))
         (singlep (let* ((url (url-generic-parse-url path))
                         (httpsp (string= (url-type url) "https"))
                         (host (url-host url))
                         (splink
                          (cdr (assoc-string host (plist-get info :yazenn-special-link-alist))))
                         (cardp (string-match "_" (url-filename url))))
                    (cond
                     ((not splink)
                      (if cardp (format "@[card](%s)" path)
                        path)) ;; TODO
                     ((string= splink "slideshare")
                      (let ((filename (url-filename url)))
                        (if (string-match "\\`/slideshow/embed_code/key/\\(.*\\)\\'" filename)
                            (format "@[%s](%s)" splink (match-string 1 filename))
                          path)))
                     ((string= splink "speakerdeck")
                      (let ((filename (url-filename url)))
                        (if (string-match "\\`/player/\\(.*\\)\\'" filename)
                            (format "@[%s](%s)" splink (match-string 1 filename))
                          path)))
                     ((string= splink "") path)
                     (t (if httpsp (format "@[%s](%s)" splink path)
                          (format "<%s>" path))))))
         (t (format "<%s>" path))))))))


;;;; Node Property

(defun org-yazenn-md-node-property (node-property _contents _info)
  "Transcode a NODE-PROPERTY element into Markdown syntax.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (format "%s:%s"
          (org-element-property :key node-property)
          (let ((value (org-element-property :value node-property)))
            (if value (concat " " value) ""))))


;;;; Paragraph

(defun org-yazenn-md-paragraph (_paragraph contents info)
  "Transcode PARAGRAPH element into Markdown format.
CONTENTS is the paragraph contents.  INFO is a plist used as
a communication channel."
  (if (member (plist-get info :yazenn-preserve-filling) '(nil "" "nil" "false"))
      (cond
       ;; 画像のキャプション行保全
       ((string-match "^!\\[.*\\]\([^\000]*\)\n\*[^\000]*\*\n" contents) contents)
       (t
        (let* ((ret
                (replace-regexp-in-string
                 "\\([[:multibyte:]]\\)[[:blank:]]*\n[[:blank:]]*\\([[:multibyte:]]\\)" "\\1\\2"
                 contents))
               (ret
                (replace-regexp-in-string
                 "\\([[:multibyte:]]\\)[[:blank:]]*\n[[:blank:]]*\\([[:unibyte:]]\\)" "\\1\\2"
                 ret))
               (ret
                (replace-regexp-in-string
                 "\\([[:unibyte:]]\\)[[:blank:]]*\n[[:blank:]]*\\([[:multibyte:]]\\)" "\\1\\2"
                 ret))
               (ret
                (concat
                 (let ((lines (split-string ret "\n+[[:space:]\t\r\n]*")))
                   (mapconcat
                    (function
                     (lambda (x)
                       (if (string= x "$$") "\n$$\n"
                         (setq x (replace-regexp-in-string "^#+[[:space:]]" "\\\\\\&" x)))
                       ))
                    lines "\n")))))
          ret)))
    (concat
     (let ((lines (split-string contents "\n+[[:space:]\t\r\n]*")))
       (mapconcat
        (function
         (lambda (x)
           (if (string= x "$$") "\n$$\n"
             (setq x (replace-regexp-in-string "^#+[[:space:]]" "\\\\\\&" x)))
           ))
        lines "\n")))
    ))


;;;; Plain List

(defun org-yazenn-md-plain-list (_plain-list contents _info)
  "Transcode PLAIN-LIST element into Markdown format.
CONTENTS is the plain-list contents.  INFO is a plist used as
a communication channel."
  contents)


;;;; Plain Text

(defun org-yazenn-md-plain-text (text info)
  "Transcode a TEXT string into Markdown format.
TEXT is the string to transcode.  INFO is a plist holding
contextual information."
  (when (plist-get info :with-smart-quotes)
    (setq text (org-export-activate-smart-quotes text :utf-8 info)))

  ;; The below series of replacements in `text' is order sensitive.

  ;; Protect \
  (setq text (replace-regexp-in-string "\\\\" "\\\\\\&" text))

  ;; Protect `x` -> \`x\`
  (when (string-match "\\([`]+\\)\\([^\000]*\\)\\1" text)
    (setq text
          (let* ((escaped
                  (replace-regexp-in-string "`" "\\\\\\\\`"
                                            (match-string 1 text)))
                 (contents (match-string 2 text))
                 (rtext (concat escaped contents escaped)))
            (replace-regexp-in-string "\\([`]+\\)\\([^\000]*\\)\\1" rtext text))))

  ;; Protect <x> -> \<x\>
  (when (string-match "\\([<]+\\)\\([^\000]*\\)\\([>]+\\)" text)
    (setq text
          (let* ((llength (length (match-string 1 text)))
                 (rlength (length (match-string 3 text)))
                 (escapedlen (min llength rlength))
                 (llength (max 0 (- llength escapedlen)))
                 (rlength (max 0 (- rlength escapedlen)))
                 (lescaped (replace-regexp-in-string "<" "\\\\\\\\<" (make-string escapedlen ?<)))
                 (rescaped (replace-regexp-in-string ">" "\\\\\\\\>" (make-string escapedlen ?>)))
                 (lstr (make-string llength ?<))
                 (rstr (make-string rlength ?>))
                 (contents (match-string 2 text))
                 (rtext (concat lescaped lstr contents rstr rescaped)))
            (replace-regexp-in-string "\\([<]+\\)\\([^\000]*\\)\\([>]+\\)" rtext text))))

  ;; Protect []( -> \[](
  (setq text (replace-regexp-in-string "\\(\\[.*\\][\\(]\\)"  "\\\\\\1" text))

  ;; Return value.
  text)


;;;; Planning

(defun org-yazenn-md-planning (planning _contents _info)
  "Transcode a PLANNING element from Org to Markdown.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  (mapconcat
   'identity
   (delq nil
	 (list (let ((closed (org-element-property :closed planning)))
		     (when closed
		       (concat org-closed-string " "
			           (org-timestamp-translate closed))))
	       (let ((deadline (org-element-property :deadline planning)))
		     (when deadline
		       (concat org-deadline-string " "
			           (org-timestamp-translate deadline))))
	       (let ((scheduled (org-element-property :scheduled planning)))
		     (when scheduled
		       (concat org-scheduled-string " "
			           (org-timestamp-translate scheduled))))))
   " "))


;;;; Property Drawer

(defun org-yazenn-md-property-drawer (_property-drawer contents _info)
  "Transcode a PROPERTY-DRAWER element into Markdown format.
CONTENTS holds the contents of the drawer.  INFO is a plist
holding contextual information."
  (and (org-string-nw-p contents)
       (replace-regexp-in-string "^" "    " contents)))


;;;; Quote Block

(defun org-yazenn-md-quote-block (quote-block contents _info)
  "Transcode a QUOTE-BLOCK element from Org to Markdown.
CONTENTS holds the contents of the block.  INFO is a plist
holding contextual information."
  (let* ((attributes
		  (org-export-read-attribute :attr_zenn quote-block))
         (title (plist-get attributes :title))
		 (type
          (car (member (plist-get attributes :type)
                       '("message" "alert" "details")))))
    (when (org-string-nw-p contents)
      (if type
	      (let ((colons
                 (if (string-match ".*\\(^:\\{3,\\}\\)[^\000]*\\1\n.*" contents)
                     (concat (match-string 1 contents) ":") ":::")))
	        (pcase type
              ("message"
               (concat colons "message\n" contents colons))
              ("alert"
               (concat colons "message alert\n" contents colons))
              ("details"
               (concat colons "details " (or title "") "\n" contents colons))))
        (replace-regexp-in-string
         "^" "> "
         (replace-regexp-in-string "\n\\'" "" contents))))))


;;;; Radio Target

(defun org-yazenn-md-radio-target (_radio-target contents _info)
  "Transcode a RADIO-TARGET object from Org to Markdown.
CONTENTS is the contents of the target.  INFO is a plist holding
contextual information."
  (format "**%s**" contents))


;;;; Section

(defun org-yazenn-md-section (_section contents _info)
  "Transcode a SECTION element from Org to Markdown.
CONTENTS holds the contents of the section.  INFO is a plist
holding contextual information."
  contents)


;;;; Special Block

(defun org-yazenn-md-special-block (special-block contents _info)
  "Transcode a SPECIAL-BLOCK element from Org to Markdown.
CONTENTS holds the contents of the block.  INFO is a plist
holding contextual information."
  (let* ((attributes
		  (org-export-read-attribute :attr_zenn special-block))
         (title (plist-get attributes :title))
		 (type
          (car (member (org-element-property :type special-block)
                       '("message" "alert" "details")))))
    (when (org-string-nw-p contents)
      (if type
	      (let ((colons
                 (if (string-match ".*\\(^:\\{3,\\}\\)[^\000]*\\1\n.*" contents)
                     (concat (match-string 1 contents) ":") ":::")))
            (pcase type
              ("message"
               (concat colons "message\n" contents colons))
              ("alert"
               (concat colons "message alert\n" contents colons))
              ("details"
               (concat colons "details " (or title "") "\n" contents colons))))
        (replace-regexp-in-string
         "^" "> "
         (replace-regexp-in-string "\n\\'" "" contents))))))


;;;; Src Block

(defun org-yazenn-md-src-block (src-block _contents _info)
  "Transcode a SRC-BLOCK element from Org to Markdown.
CONTENTS holds the contents of the item.  INFO is a plist holding
contextual information."
  (let ((value (org-string-nw-p (org-element-property :value src-block))))
    (when value
      (let* ((lang (or (org-element-property :language src-block) ""))
             ;; (body (org-export-format-code-default src-block info))
		     ;; (value (org-remove-indentation value)
		     (attributes
			  (org-export-read-attribute :attr_zenn src-block))
             (caption (plist-get attributes :caption))
		     (diff
              (if (member (plist-get attributes :diff) '(nil "" "nil" "false")) nil t))
             (srclabel
              (concat (if diff "diff " "") lang
                      (if (org-string-nw-p caption) (concat ":" caption) ""))))
        (concat "```" srclabel "\n" value "```")))))


;;;; Statistics Cookie

(defun org-yazenn-md-statistics-cookie (statistics-cookie _contents _info)
  "Transcode a STATISTICS-COOKIE object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (org-element-property :value statistics-cookie))


;;;; Strike-Through

(defun org-yazenn-md-strike-through (_strike-through contents _info)
  "Transcode STRIKE-THROUGH from Org to Markdown.
CONTENTS is the text with strike-through markup.  INFO is a plist
holding contextual information."
  (if (string-match "\\`\\(~\\{2\\}\\)\\([^\000]*\\)\\1\\'" contents)
      (format "~~+%s+~~" (match-string 2 contents))
    (format "~~%s~~" contents)))


;;;; Subscript

(defun org-yazenn-md-subscript (_subscript contents _info)
  "Transcode a SUBSCRIPT object from Org to Markdown.
CONTENTS is the contents of the object.  INFO is a plist holding
contextual information."
  (format "$_{%s}$" contents))


;;;; Superscript

(defun org-yazenn-md-superscript (_superscript contents _info)
  "Transcode a SUPERSCRIPT object from Org to Markdown.
CONTENTS is the contents of the object.  INFO is a plist holding
contextual information."
  (format "$^{%s}$" contents))


;;;; Table
(defun org-yazenn-md-table (table contents info)
  "Transcode TABLE element into Markdown format.

CONTENTS is contents of the table.  INFO is a plist holding
contextual information."
  contents)


;;;; Table-Cell

(defun org-yazenn-md--table-cell-width (table-cell info)
  "Return width of TABLE-CELL.

INFO is a plist used as a communication channel.

Width of a cell is determined either by a width cookie in the
same column as the cell, or by the maximum cell's length in that
column."
  (let* ((row (org-element-parent table-cell))
	 (table (org-element-parent row))
	 (col (let ((cells (org-element-contents row)))
		(- (length cells) (length (memq table-cell cells)))))
	 (cache
	  (or (plist-get info :yazenn-table-cell-width-cache)
	      (plist-get (setq info
			       (plist-put info :yazenn-table-cell-width-cache
					  (make-hash-table :test 'equal)))
			 :yazenn-table-cell-width-cache)))
	 (key (cons table col)))
    (or (gethash key cache)
	(puthash
	 key
	 (let ((cookie-width (org-export-table-cell-width table-cell info)))
	   (or cookie-width
	       (let ((contents-width
		      (let ((max-width 0))
			(org-element-map table 'table-row
			  (lambda (row)
			    (setq max-width
				  (max (string-width
					(org-export-data
					 (org-element-contents
					  (elt (org-element-contents row) col))
					 info))
				       max-width)))
			  info)
			max-width)))
		 (cond ((not cookie-width) contents-width)
		       (t cookie-width)))))
	 cache))))


(defun org-yazenn--justify-lines (s text-width how)
  "Justify all lines in string S.
TEXT-WIDTH is an integer specifying maximum length of a line.
HOW determines the type of justification: it can be `left',
`right', `full' or `center'."
  (with-temp-buffer
    (insert s)
    (goto-char (point-min))
    (let ((fill-column text-width)
	  ;; Disable `adaptive-fill-mode' so it doesn't prevent
	  ;; filling lines matching `adaptive-fill-regexp'.
	  (adaptive-fill-mode nil))
      (while (< (point) (point-max))
	(justify-current-line how)
	(forward-line)))
    (buffer-string)))


(defun org-yazenn-md-table-cell (table-cell contents info)
  "Transcode TABLE-CELL element into Markdown format.

CONTENTS is content of the cell.  INFO is a plist used as a
communication channel."
  (let ((width (org-yazenn-md--table-cell-width table-cell info)))
    ;; Align contents correctly within the cell.
    (let* ((indent-tabs-mode nil)
	   (data
	    (if contents
	      (org-yazenn--justify-lines
	       contents width
	       (org-export-table-cell-alignment table-cell info)) "\\")))
      (setq contents
            (concat data
                    (make-string (max 0 (- width (string-width data))) ? ))))

    ;; Return cell.
    (concat (format " %s " contents)
			(when (org-export-get-next-element table-cell info) "|"))))


;;;; Table-Row

(defun org-yazenn-md-table-row (table-row contents info)
  "Transcode TABLE-ROW element into Markdown format.

CONTENTS is cell contents of TABLE-ROW.  INFO is a plist used as a
communication channel."
  (let ((borders (org-export-table-cell-borders
                  (org-element-map table-row 'table-cell 'identity info t)
                  info)))
    (if (not (and (memq 'bottom borders) (memq 'top borders)))
        (let* ((row-number (org-export-table-row-number table-row info)))
          (concat
           "|" contents "|\n"
           (when (= 0 row-number)
             (let* ((alignment-cache (plist-get info :table-cell-alignment-cache))
                    (table (org-export-get-parent-table table-row))
                    (align-vector (gethash table alignment-cache))
                    (colidx -1))
               (concat
                "| "
                (mapconcat 'identity
                           (mapcar
                            (lambda (table-cell)
                              (if align-vector
                                  (let ((align (aref align-vector (cl-incf colidx))))
                                    (concat
                                     (if (member align '(left center)) ":" "-")
                                     (make-string
                                      (max 1 (-
                                              (string-width table-cell) 4)) ?-)
                                     (if (member align '(right center)) ":" "-")))
                                (make-string
                                      (max 3 (-
                                              (string-width table-cell) 2)) ?-)))
                            (split-string contents "|")) " | ")
              " |\n")))))
      nil
      )))


;;;; Target

(defun org-yazenn-md-target (target _contents _info)
  "Transcode a TARGET object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (format "%s" (org-element-property :value target)))


;;;; Template

(defun org-yazenn-md-template (contents _info)
  "Return complete document string after Markdown conversion.
CONTENTS is the transcoded contents string.  INFO is a plist used
as a communication channel."
  contents)


;;;; Timestamp

(defun org-yazenn-md-timestamp (timestamp _contents info)
  "Transcode a TIMESTAMP object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
  (org-yazenn-md-plain-text (org-timestamp-translate timestamp) info))


;;;; Underline

(defun org-yazenn-md-underline (_underline contents _info)
  "Transcode UNDERLINE from Org to Markdown.
CONTENTS is the text with underline markup.  INFO is a plist
holding contextual information."
  contents)


;;;; Verbatim

(defun org-yazenn-md-verbatim (verbatim _contents _info)
  "Transcode a VERBATIM object from Org to Markdown.
CONTENTS is nil.  INFO is a plist used as a communication
channel."
  (org-yazenn--code-markup (org-element-property :value verbatim)))


;;;; Verse Block

(defun org-yazenn-md-verse-block (_verse-block contents _info)
  "Transcode a VERSE-BLOCK element from Org to Markdown.
CONTENTS is verse block contents.  INFO is a plist holding
contextual information."
  (let ((lines (split-string contents "\n")))
    (cond ((> (length lines) 0)
           (mapconcat
            (function (lambda (x) (if (> (string-width x) 0)
                                      (concat "> " x "\n") ""))) lines "")))))



;;; Filter Functions

(defun org-yazenn-md-filter-headline-blank-lines (headline _back-end info)
  "Filter controlling number of blank lines around headline.

HEADLINE is a string representing a transcoded headline.
BACK-END is symbol specifying back-end used for export.  INFO is
plist containing the communication channel.

This function only applies to `yazennmd' back-end.  See
`org-yazenn-headline-spacing' for information."
  (let ((headline-spacing (plist-get info :yazenn-headline-spacing)))
    (if (not headline-spacing) headline
      (let ((blanks (make-string (cdr headline-spacing) ?\n)))
        (replace-regexp-in-string "\n\\(?:\n[ \t]*\\)*\\'" blanks headline)))))


(defun org-yazenn-md-filter-paragraph-spacing (tree _back-end info)
  "Filter controlling number of blank lines between paragraphs.

TREE is the parse tree.  BACK-END is the symbol specifying
back-end used for export.  INFO is a plist used as
a communication channel.

See `org-yazenn-paragraph-spacing' for information."
  (let ((paragraph-spacing (plist-get info :yazenn-paragraph-spacing)))
    (when (wholenump paragraph-spacing)
      (org-element-map tree 'paragraph
        (lambda (p)
		  (when (org-element-type-p (org-export-get-next-element p info)
				                    '(paragraph plain-list))
		    (org-element-put-property
		     p :post-blank paragraph-spacing))))))
    tree)


(defun org-yazenn-md-filter-plain-list-spacing (tree _back-end _info)
  "Filter controlling number of blank lines between paragraphs.

TREE is the parse tree.  BACK-END is the symbol specifying
back-end used for export.  INFO is a plist used as
a communication channel."
  (org-element-map tree 'plain-list
    (lambda (p)
	  (org-element-put-property
	   p :post-blank 1)))
  tree)


;;; End-user functions

;;;###autoload
(defun org-yazenn-md-export-as-markdown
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
  (org-export-to-buffer 'yazenn "*Org MD Zenn Export*"
    async subtreep visible-only body-only ext-plist (lambda () (text-mode))))

;;;###autoload
(defun org-yazenn-md-convert-region-to-md ()
  "Assume the current region has Org syntax, and convert it to Markdown.
This can be used in any buffer.  For example, you can write an
itemized list in Org syntax in a Markdown buffer and use this command
to convert it."
  (interactive)
  (org-export-replace-region-by 'yazennmd))

(defalias 'org-export-region-to-yazennmd #'org-yazenn-md-convert-region-to-md)

;;;###autoload
(defun org-yazenn-md-export-to-markdown
  (&optional async subtreep visible-only body-only ext-plist)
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

Return output file's name."
  (interactive)
  (let ((file (org-export-output-file-name ".md" subtreep)))
    (org-export-to-file 'yazennmd file
      async subtreep visible-only body-only ext-plist)))

;;; provide

(provide 'ox-yazenn-md)

;;; ox-yazenn-md.el ends here
