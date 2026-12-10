(set-default-coding-systems 'utf-8)
;; Keybinds
(define-key global-map (kbd "M-o") #'other-window)
(define-key global-map (kbd "C-,") #'duplicate-dwim)
(define-key global-map (kbd "C-x C-b") #'ibuffer)
(define-key global-map (kbd "<f5>") #'compile)
;; (define-key global-map (kbd "M-O") #'other-frame)
;; (define-key global-map (kbd "M-g r") #'recentf)
;; (define-key global-map (kbd "M-s g") #'grep)
;; (define-key global-map (kbd "M-s f") #'find-name-dired)
;; (define-key global-map (kbd "RET") #'newline-and-indent)
;; (define-key global-map (kbd "C-z") nil)
(define-key global-map (kbd "C-x C-z") nil)
(define-key global-map (kbd "C-x C-k RET") nil)
(define-key global-map (kbd "C-M-z") #'delete-pair)
(define-key global-map (kbd "C-M-.") #'rg-dwim-project-dir)
(define-key global-map (kbd "C-c o") #'occur)

(global-set-key (kbd "C-1") 'delete-other-windows)
(global-set-key (kbd "C-2") 'split-window-below)
(global-set-key (kbd "C-3") 'split-window-right)

;; (setq cursor-type 'bar)

;; Default modes
(select-frame-set-input-focus (selected-frame))
(blink-cursor-mode 0)
(global-auto-revert-mode 1)
(recentf-mode 1)
(repeat-mode 1)
(savehist-mode 1)
(save-place-mode 1)
(winner-mode)
(tooltip-mode nil)
(xterm-mouse-mode 1)
(file-name-shadow-mode 1) ; allows us to type a new path without having to delete the current one

; Pastes over highlighed text
(use-package delsel
  :ensure nil
  :config
  (delete-selection-mode 1))

;; Custom settings
(setq treesit-font-lock-level 4)
(setq completion-ignore-case t)
(setq delete-by-moving-to-trash t)
(setq ispell-dictionary "en_US")
(setq xref-search-program 'ripgrep)
(setq grep-command "rg -nS --no-heading ")
(setq windmove-default-keybindings 'shift)
(setq comp-async-report-warnings-errors nil)
(setq framemove-hook-into-windmove t)
(setq ad-redefinition-action 'accept)
(setq visible-bell nil)
(setq global-auto-revert-non-file-buffers t)
(setq auto-save-default t)
(setq column-number-mode t)

(setq kill-region-dwim 'emacs-word)
(setq kill-do-not-save-duplicates t)
(setq global-auto-revert-non-file-buffers t)

(setq create-lockfiles nil)
(setq make-backup-files nil)

(setq line-number-mode t)
(setq display-fill-column-indicator-warning nil) ; EMACS-31
(setq history-length 300)

;; (savehist-save-minibuffer-history t)    ; t is default
;;   (savehist-additional-variables
;;    '(kill-ring                            ; clipboard
;;      register-alist                       ; macros
;;      mark-ring global-mark-ring           ; marks
;;      search-ring regexp-search-ring))     ; searches


(setq frame-resize-pixelwise t)

(setq find-ls-option '("-exec ls -ldh {} +" . "-ldh"))  ; find-dired results with human readable sizes

(setq global-goto-address-mode t)                            ;     C-c RET on URLs open in default browser

(setq bookmark-file (expand-file-name "cache/bookmarks" user-emacs-directory))
(setq project-list-file (expand-file-name "cache/projects" user-emacs-directory))
(setq recentf-save-file (expand-file-name "cache/recentf" user-emacs-directory))
(setq transient-history-file (expand-file-name "cache/transient/history.el" user-emacs-directory))
(setq transient-levels-file (expand-file-name "cache/transient/levels.el" user-emacs-directory))
(setq transient-values-file (expand-file-name "cache/transient/values.el" user-emacs-directory))
(setq url-configuration-directory (expand-file-name "cache/url/" user-emacs-directory))


(setq pixel-scroll-precision-mode t)
(setq pixel-scroll-precision-use-momentum nil)

(setq ring-bell-function 'ignore)

(setq recentf-max-saved-items 300) ; default is 20
(setq recentf-max-menu-items 15)
(setq recentf-exclude (list "^/\\(?:ssh\\|su\\|sudo\\)?:"))

;; Tramp
(setq remote-file-name-inhibit-delete-by-moving-to-trash t)
(setq remote-file-name-inhibit-auto-save t)
(setq remote-file-name-inhibit-locks t)
(setq remote-file-name-inhibit-auto-save-visited t)
(setq tramp-copy-size-limit (* 2 1024 1024)) ;; 2MB
(setq tramp-use-scp-direct-remote-copying t)
(setq tramp-verbose 2)

(setq tab-always-indent t)
(setq tab-width 4)


(setq treesit-auto-install-grammar t) ; EMACS-31
(setq treesit-enabled-modes t)        ; EMACS-31
(setq truncate-lines t)
(setq undo-limit (* 13 160000))
(setq undo-strong-limit (* 13 240000))
(setq undo-outer-limit (* 13 24000000))

(setq grep-command "rg -nS --no-heading ")
(setq grep-find-ignored-directories
      '("SCCS" "RCS" "CVS" "MCVS" ".src" ".svn" ".jj" ".git" ".hg" ".bzr" "_MTN" "_darcs" "{arch}" "node_modules" "build" "dist"))

(use-package display-line-numbers
  :ensure nil
  :config
  (setq display-line-numbers-type t)
  (setq display-line-numbers-width 4)
  (setq display-line-numbers-widen t)
  (add-hook 'prog-mode-hook #'display-line-numbers-mode)
  (add-hook 'text-mode-hook #'display-line-numbers-mode))

;; So eshell git commands open an instance of THIS config of Emacs
(setenv "GIT_EDITOR" (format "emacs --init-dir=%s " (shell-quote-argument user-emacs-directory)))
(setenv "JJ_EDITOR" (format "emacs --init-dir=%s " (shell-quote-argument user-emacs-directory)))
(setenv "EDITOR" (format "emacs --init-dir=%s " (shell-quote-argument user-emacs-directory)))
(setenv "PAGER" "cat")
;; So rebase from eshell opens with a bit of syntax highlight
(add-to-list 'auto-mode-alist '("/git-rebase-todo\\'" . conf-mode))

;; Runs 'private.el' after Emacs inits
(add-hook 'after-init-hook
          (lambda ()
            (let ((private-file (expand-file-name "private.el" user-emacs-directory)))
              (when (file-exists-p private-file)
                (load private-file)))))


(use-package which-key
  :ensure nil
  :config
  (which-key-mode 1)
  (setq which-key-idle-delay 0.1))

(use-package rg
  :ensure t
  :config
  (rg-enable-default-bindings)
  :custom
  (rg-ignore-case 'smart)
  (rg-command-line-flags '("--no-ignore")))

(use-package savehist
  :ensure nil
  :config
  (savehist-mode 1)
  (setq savehist-additional-variables
	'(kill-ring                            ; clipboard
	  register-alist                       ; macros
	  mark-ring global-mark-ring           ; marks
	  search-ring regexp-search-ring))     ; searches
  (setq savehist-file (expand-file-name "cache/history" user-emacs-directory)))

(use-package saveplace
  :ensure nil
  :config
  (setq save-place-file (expand-file-name "cache/saveplace" user-emacs-directory))
  (setq save-place-limit 600))

;; We want auto-save, but no #file# cluterring, so everything goes under our config cache/
(make-directory (expand-file-name "cache/auto-saves/" user-emacs-directory) t)
(setq auto-save-list-file-prefix (expand-file-name "cache/auto-saves/sessions/" user-emacs-directory)
      auto-save-file-name-transforms `((".*" ,(expand-file-name "cache/auto-saves/" user-emacs-directory) t)))


(provide 'zt-essentials)
