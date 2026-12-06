(use-package git-link
  :config
  (global-set-key (kbd "C-c g l") 'git-link)
  )

(use-package magit
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

;; (use-package git-gutter
;;   :defer nil
;;   :config
;;   (setq git-gutter:modified-sign "|")
;;   (setq git-gutter:added-sign "|")
;;   (setq git-gutter:deleted-sign "|")
;;   (global-git-gutter-mode t)
;;   )

;;emacs solo buffer gutter?

(use-package diff-hl
  :defer nil
  :hook
  (after-init . global-diff-hl-mode)
  (after-init . diff-hl-flydiff-mode)
  (magit-post-refresh . diff-hl-magit-post-refresh)
  (dired-mode . diff-hl-dired-mode)
  :custom
  (diff-hl-update-async 'thread)
  (diff-hl-flydiff-delay 0.5)
  (diff-hl-global-modes '(not
			  image-mode
			  pdf-view-mode
			  nov-mode))
  )

(provide 'zt-git)
