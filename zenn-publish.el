;;; zenn-publish.el --- Export Markdown for Zenn.dev -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; HOME="home directory" /c/emacs/bin/emacs.exe --batch --no-init-file --load zenn-publish.el --funcall org-publish
;; HOME="home directory" /c/emacs/bin/emacs.exe --batch --no-init-file --load zenn-publish.el --eval "(org-publish "zenn" t)"

(setq
 package-enable-at-startup nil
 package-quickstart nil)
(setq make-backup-files nil)
(setq auto-save-default nil)
(setq auto-save-list-file-prefix nil)
(setq create-lockfiles nil)
(prefer-coding-system 'utf-8-dos)
(set-default-coding-systems 'utf-8)

(setq default-directory "~/")

(setq load-path
      (cons (expand-file-name (file-name-concat user-emacs-directory "elisp")) load-path))
(setq load-path
      (cons (expand-file-name (file-name-concat user-emacs-directory "elpaca/builds/kanji-mode")) load-path))

;; (require 'org)
(require 'ox-publish)
(require 'ox-yazenn-article)
(require 'ox-yazenn-book)

;; (setq my-working-directory (file-name-concat user-emacs-directory "zennd/"))
(setq my-working-directory "Org原稿があるディレクトリ")
(setq my-target-directory "Zenn CLIが参照するディレクトリ")
(setq org-yazenn-zenndev-username "Zenn.devのユーザーID")


;; チャプター文字列から、slug文字列を自動生成するための設定
(require 'kanji-mode)
(require 'cl-lib)
(require 'dash)
(setq *km:kakasi-executable* (locate-file "kakasi.exe" exec-path))
(setq org-yazenn-book-format-slug-function
      (lambda (_n _bookslug title _fname)
        (let ((slug-trim-chars '(
                                 768 ; U+0300 COMBINING GRAVE ACCENT
                                 769 ; U+0301 COMBINING ACUTE ACCENT
                                 770 ; U+0302 COMBINING CIRCUMFLEX ACCENT
                                 771 ; U+0303 COMBINING TILDE
                                 772 ; U+0304 COMBINING MACRON
                                 774 ; U+0306 COMBINING BREVE
                                 775 ; U+0307 COMBINING DOT ABOVE
                                 776 ; U+0308 COMBINING DIAERESIS
                                 777 ; U+0309 COMBINING HOOK ABOVE
                                 778 ; U+030A COMBINING RING ABOVE
                                 779 ; U+030B COMBINING DOUBLE ACUTE ACCENT
                                 780 ; U+030C COMBINING CARON
                                 795 ; U+031B COMBINING HORN
                                 803 ; U+0323 COMBINING DOT BELOW
                                 804 ; U+0324 COMBINING DIAERESIS BELOW
                                 805 ; U+0325 COMBINING RING BELOW
                                 807 ; U+0327 COMBINING CEDILLA
                                 813 ; U+032D COMBINING CIRCUMFLEX ACCENT BELOW
                                 814 ; U+032E COMBINING BREVE BELOW
                                 816 ; U+0330 COMBINING TILDE BELOW
                                 817 ; U+0331 COMBINING MACRON BELOW
                                 )))
        (cl-flet* ((nonspacing-mark-p (char) (memq char slug-trim-chars))
                   (strip-nonspacing-marks (s)
                     (string-glyph-compose
                      (apply #'string
                             (seq-remove #'nonspacing-mark-p
                                         (string-glyph-decompose s)))))
                   (cl-replace (title pair)
                     (replace-regexp-in-string (car pair) (cdr pair) title)))
          (let* ((pairs `(("[^[:alnum:][:digit:]]" . "_")
                          ("__*" . "-")
                          ("^_" . "")
                          ("_$" . "")))
                 (slug (-reduce-from #'cl-replace (km:all->romaji (strip-nonspacing-marks title)) pairs))
                 (slug (truncate-string-to-width (concat slug (make-string (max 0 (- 12 (length slug))) ?_)) 50)))
               (downcase slug))))))


;; Org原稿があるディレクトリにcd
(cd my-working-directory)

(setq org-publish-timestamp-directory (file-name-concat my-working-directory ".org-timestamps/"))
;; 常にキャッシュを全削除したから生成するなら、コメントアウト
;; (org-publish-remove-all-timestamps)

;; nil にするとtimestampをチェックせずに生成する
;; (setq org-publish-use-timestamps-flag nil)

(setq org-publish-project-alist
      `(;;("zenn" :components ("articles"))
        ("zenn" :components ("articles" "books"))
        ("articles"
         :base-directory "./orga"
         :recursive nil
         :publishing-function org-yazenn-article-publish-to-md
         ;; :publishing-directory "./articles"
         :publishing-directory ,(file-name-concat my-target-directory "articles")
         :with-author nil
         :with-creater nil
         :with-toc nil
         :section-numbers nil
         :yazenn-with-published t)
        ("books"
         :base-directory "./orgb"
         :recursive nil
         :publishing-function org-yazenn-book-publish-to-zenn-book
         ;; :publishing-directory "./books"
         :publishing-directory ,(file-name-concat my-target-directory "books")
         :with-author nil
         :with-creator nil
         :with-toc nil
         :section-numbers nil
         :yazenn-with-published t)))

;; (org-publish-all t)
;; (message "Build complete!")

;;; zenn-publish.el ends here
