(use-package pulsar
  :ensure t
  :bind
  ( :map global-map
    ("C-x l" . pulsar-pulse-line) ; overrides `count-lines-page'
    ("C-x L" . pulsar-highlight-permanently-dwim)) ; or use `pulsar-highlight-temporarily-dwim'
  :init
  (pulsar-global-mode 1)
  :config
  (setq pulsar-delay 0.055)
  (setq pulsar-iterations 5)
  (setq pulsar-face 'pulsar-green)
  (setq pulsar-region-face 'pulsar-green)
  (setq pulsar-highlight-face 'pulsar-green))


(use-package perspective
  :ensure t
  :bind
  ("C-x C-b" . persp-ibuffer)         ; or use a nicer switcher, see below
  :custom
  (persp-mode-prefix-key (kbd "C-x x"))  ; pick your own prefix key here
  :init
  (persp-mode))

;; TODO move to zt-window.el
(use-package perfect-margin
  :ensure t
  :config
  (setq perfect-margin-visible-width 150)
  (perfect-margin-mode t))


;; TODO compile
(setq compilation-always-kill t)
(setq compilation-scroll-output t)
(setq ansi-color-for-compilation-mode t)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)


(provide 'zt-window)
