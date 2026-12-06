(use-package git-link
  :ensure t  
  :config
  (global-set-key (kbd "C-c g l") 'git-link)
  )

(use-package magit
  :ensure t  
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))


(use-package diff-hl
  :ensure t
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
