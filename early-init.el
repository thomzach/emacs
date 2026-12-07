;;; -*- lexical-binding: t; -*-
(setq frame-resize-pixelwise t
      frame-inhibit-implied-resize 'force
      frame-title-format '("%b")
      ring-bell-function 'ignore
      use-dialog-box t ; only for mouse events, which I seldom use
      use-file-dialog nil
      use-short-answers t
      inhibit-splash-screen t
      inhibit-startup-screen t
      inhibit-x-resources t
      inhibit-startup-echo-area-message user-login-name ; read the docstring
      inhibit-startup-buffer-menu t)

(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(tooltip-mode -1)

;; https://github.com/protesilaos/dotfiles/blob/master/emacs/.emacs.d/early-init.el
;; Temporarily increase the garbage collection threshold.  These
;; changes help shave off about half a second of startup time.  The
;; `most-positive-fixnum' is DANGEROUS AS A PERMANENT VALUE.  See the
;; `emacs-startup-hook' a few lines below for what I actually use.
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.5)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 100 1024 1024)
                  gc-cons-percentage 0.1)))

(setq package-enable-at-startup t)

(setq user-lisp-directory (locate-user-emacs-file "lisp/"))

(add-hook 'after-init-hook (lambda () (set-frame-name "Home")))

(add-to-list 'default-frame-alist
             '(background-color . "#1e1e2e"))
(add-to-list 'initial-frame-alist
             '(background-color . "#1e1e2e"))
