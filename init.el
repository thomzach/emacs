(setq make-backup-files nil)
(setq backup-inhibited nil) ; Not sure if needed, given `make-backup-files'
(setq create-lockfiles nil)

;; Make native compilation silent.
(when (native-comp-available-p)
  (setq native-comp-async-report-warnings-errors 'silent))

(setq custom-file (make-temp-file "emacs-custom-"))

;; (mapc
;;  (lambda (string)
;;    (add-to-list 'load-path (locate-user-emacs-file string)))
;;  '("prot-lisp" "prot-emacs-modules"))

(mapc
 (lambda (string)
   (add-to-list 'load-path (locate-user-emacs-file string)))
 '("lisp" ))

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
(require 'zt-git)
