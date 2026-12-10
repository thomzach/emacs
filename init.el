;;; -*- lexical-binding: t; -*-
(setq make-backup-files nil)
(setq backup-inhibited nil) ; Not sure if needed, given `make-backup-files'
(setq create-lockfiles nil)

;; Make native compilation silent.
(when (native-comp-available-p)
  (setq native-comp-async-report-warnings-errors 'silent))

(setq custom-file (make-temp-file "emacs-custom-"))

(mapc
 (lambda (string)
   (add-to-list 'load-path (locate-user-emacs-file string)))
 '("lisp" ))

;; Runs 'private.el' after Emacs inits
(add-hook 'after-init-hook
          (lambda ()
            (let ((private-file (expand-file-name "private.el" user-emacs-directory)))
              (when (file-exists-p private-file)
                (load private-file)))))

(require 'package)

(setq package-archives
      '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
        ("gnu-elpa-devel" . "https://elpa.gnu.org/devel/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")))

;; Highest number gets priority (what is not mentioned has priority 0)
(setq package-archive-priorities
      '(("gnu-elpa" . 3)
        ("melpa" . 2)
        ("nongnu" . 1)))

(setq custom-safe-themes t)

(defun zt/monitor-width ()
  (let* ((attrs (frame-monitor-attributes))
         (geom  (alist-get 'geometry attrs)))
    (nth 2 geom)))

(defvar zt/default-font
  (if (>= (zt/monitor-width) 3840)
      ;; "Sarasa Mono SC-20"
    ;; "Sarasa Mono SC-12")
      "Iosevka NF-20"
    "Iosevka NF-12")
  "My preferred default font for graphical Emacs frames.")

(when (display-graphic-p)
  (set-frame-font zt/default-font nil t))

(defun zt/set-default-font (frame)
  (with-selected-frame frame
    (when (display-graphic-p)
      (set-frame-font zt/default-font nil t))))

(add-hook 'after-make-frame-functions #'zt/set-default-font)


(require 'zt-themes)
(require 'zt-essentials)
(require 'zt-ai)
(require 'zt-git)
(require 'zt-completion)
(require 'zt-diff)
(require 'zt-editing)
(require 'zt-eglot)
(require 'zt-minibuffer)
(require 'zt-notes)
(require 'zt-org)
(require 'zt-projects)
(require 'zt-treesit)
(require 'zt-dired)
(require 'zt-window)

(let ((user-bin "C:/Users/zthomas/bin")
      (mingw64 "C:/msys64/mingw64/bin")
      (msys2 "C:/msys64/usr/bin")
      (ucrt64 "C:/msys64/ucrt64/bin")
      (clangd "C:/Users/zthomas/bin/clangd_21.1.8/bin")
      (python " C:/Users/zthomas/AppData/Local/Microsoft/WindowsApp"))
  ;; Add to Emacs exec-path
  ;; (add-to-list 'exec-path python)
  ;; (add-to-list 'exec-path mingw64)
  ;; ;; (add-to-list 'exec-path msys2)
  (add-to-list 'exec-path user-bin)
  (add-to-list 'exec-path clangd)
  ;; (add-to-list 'exec-path ucrt64)
  ;; ;; Prepend to PATH environment variable
  ;; (setenv "PATH" (concat mingw64 ";" ucrt64 ";" python ";" (getenv "PATH")))
  )
