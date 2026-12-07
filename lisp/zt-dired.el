(define-key dired-mode-map (kbd "b") 'dired-up-directory)

(setq dired-listing-switches "-alh --group-directories-first")

(provide 'zt-dired)
