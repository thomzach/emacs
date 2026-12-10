;;; -*- lexical-binding: t; -*-
(use-package expreg
  :ensure t
  :bind (
   ("M-'" . expreg-expand)
   ("M-\"" . expreg-contract)
         ))

(global-set-key (kbd "M-i") 'imenu)

(use-package move-text
  :ensure t
  :bind
  ("M-P" . move-text-up)
  ("M-N" . move-text-down)
  )

(use-package multiple-cursors
  :ensure t
  :config
  (setq mc/always-run-for-all t)
  :bind
  (
   ("C-S-c C-S-c" . mc/edit-lines)
   ("C->" . mc/mark-next-like-this) ;ctrl + shift + >
   ("C-<" . mc/mark-previous-like-this)
   ("C-M->" . mc/skip-to-next-like-this)
   ("C-M-<" . mc/skip-to-previous-like-this)
   ("C-c C->" . mc/mark-all-dwim)
   ("C-c C-<" . mc/mark-all-like-this)
   ))


(use-package flyspell
  :ensure nil
  :init
  (setq flyspell-mode-map nil)
  (add-hook 'prog-mode-hook #'flyspell-prog-mode)
  (add-hook 'org-mode-hook #'flyspell-mode)
  :config

  ;; Optional: make incorrect words underlined with a red wavy line
  (set-face-attribute 'flyspell-incorrect nil
                      :underline '(:color "red" :style wave))

  ;; Optional: set Aspell path (Windows + MinGW example)
  (setq ispell-program-name "C:/msys64/mingw64/bin/aspell.exe")
  (setq ispell-dictionary "english"))

(add-hook 'before-save-hook 'delete-trailing-whitespace)

(provide 'zt-editing)
