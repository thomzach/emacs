
(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (("C-c n n" . denote-open-or-create)
   ("C-c n r" . denote-rename-file)
   ("C-c n l" . denote-link-or-create)
   ("C-c n b" . denote-backlinks)
   ("C-c n d" . denote-dired)
   ("C-c n g" . denote-grep)
   )
  :config
  (setq denote-directory (expand-file-name "~/org/denote/"))
)

(use-package denote-journal
  :ensure t
  ;; Bind those to some key for your convenience.
  :commands ( denote-journal-new-entry
              denote-journal-new-or-existing-entry
              denote-journal-link-or-create-entry )
  :hook (calendar-mode . denote-journal-calendar-mode)
  :bind
  (("C-c n d" . denote-journal-new-or-existing-entry))
  :custom
  (denote-journal-interval 'monthly)
  :config
  ;; Use the "journal" subdirectory of the `denote-directory'.  Set this
  ;; to nil to use the `denote-directory' instead.
  (setq denote-journal-directory
        (expand-file-name "journal/monthly" denote-directory))
  ;; Default keyword for new journal entries. It can also be a list of
  ;; strings.
  (setq denote-journal-keyword "journal")
  ;; Read the doc string of `denote-journal-title-format'.
  (setq denote-journal-title-format "%B %Y"))

;; (use-package denote-agenda
;;   :defer nil
;;   :config
;;   ;; (setq denote-agenda-include-regexp
;;   ;;       "_\\(project\\|meetings\\|feature\\)")
;;   (setq denote-agenda-include-regexp
;;         "_\\(journal\\)")
;;   (denote-agenda-insinuate))

;; (use-package howm
;;   :ensure t
;;   :defer nil
;;   :custom
;;   (howm-directory "~/howm")
;;   (howm-file-name-format "%Y/%m/%Y-%m-%d-%H%M%S.org")

;;   ;; ;; Use org-mode for all howm files
;;   ;; (howm-view-use-grep t)

;;   :config
;;   (add-to-list 'auto-mode-alist
;;                (cons (concat (regexp-quote howm-directory) "/.*\\.org$")
;;                      'org-mode)))


(require 'howm-org)
(use-package howm
  :ensure t
  :init
  ;;
  ;; Options: Remove the leading ";" in the following lines if you like.
  ;;
  ;; Format
  ;(require 'howm-markdown) ;; Write notes in markdown-mode. (*1)
  ;; (require 'howm-org) ;; Write notes in Org-mode. (*2)
  ;;
  ;; Preferences
  (setq howm-directory "~/howm") ;; Where to store the files?
  (setq howm-follow-theme t) ;; Use your Emacs theme colors. (*3)
  ;;
  ;; Performance
  ;(setq howm-menu-expiry-hours 1) ;; Cache menu N hours. (*4)
                                        ;(setq howm-menu-refresh-after-save nil) ;; Speed up note saving. (*5)
  (setq howm-view-title-header "*")
  )

(provide 'zt-notes)
