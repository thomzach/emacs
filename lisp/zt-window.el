;; ;;; │ EMACS-SOLO-ACE-WINDOW
;; ;;
;; ;;  Based on: https://www.reddit.com/r/emacs/comments/1h0zjvq/comment/m0uy3bo/?context=3
;; ;;
;; ;;  TODO: implement ace-swap like feature
;; (use-package emacs-solo-ace-window
;;   :ensure nil
;;   :straight nil
;;   :no-require t
;;   :defer t
;;   :init
;;   (defvar emacs-solo-ace-window/quick-window-overlays nil
;;     "List of overlays used to temporarily display window labels.")

;;   (defun emacs-solo-ace-window/quick-window-jump ()
;;     "Jump to a window by typing its assigned character label.
;; Windows are labeled starting from the top-left window and proceeding top to bottom, then left to right."
;;     (interactive)
;;     (let* ((window-list (emacs-solo-ace-window/get-windows))
;;            (window-keys (seq-take '("1" "2" "3" "4" "5" "6" "7" "8")
;;                                   (length window-list)))
;;            (window-map (cl-pairlis window-keys window-list)))
;;       (emacs-solo-ace-window/add-window-key-overlays window-map)
;;       (let ((key (read-key (format "Select window [%s]: " (string-join window-keys ", ")))))
;;         (emacs-solo-ace-window/remove-window-key-overlays)
;;         (if-let* ((selected-window (cdr (assoc (char-to-string key) window-map))))
;;             (select-window selected-window)
;;           (message "No window assigned to key: %c" key)))))

;;   (defun emacs-solo-ace-window/get-windows ()
;;     "Return a list of windows in the current frame, ordered from top to bottom, left to right."
;;     (sort (window-list nil 'no-mini)
;;           (lambda (w1 w2)
;;             (let ((edges1 (window-edges w1))
;;                   (edges2 (window-edges w2)))
;;               (or (< (car edges1) (car edges2)) ; Compare top edges
;;                   (and (= (car edges1) (car edges2)) ; If equal, compare left edges
;;                        (< (cadr edges1) (cadr edges2))))))))

;;   (defun emacs-solo-ace-window/add-window-key-overlays (window-map)
;;     "Add temporary overlays to windows with their assigned key labels from WINDOW-MAP."
;;     (setq emacs-solo-ace-window/quick-window-overlays nil)
;;     (dolist (entry window-map)
;;       (let* ((key (car entry))
;;              (window (cdr entry))
;;              (start (window-start window))
;;              (overlay (make-overlay start start (window-buffer window))))
;;         (overlay-put overlay 'after-string
;;                      (propertize (format " [%s] " key)
;;                                  'face '(:foreground "#c3e88d"
;;                                                      :background "#232635"
;;                                                      :weight bold
;;                                                      :height default)))
;;         (overlay-put overlay 'window window)
;;         (push overlay emacs-solo-ace-window/quick-window-overlays))))

;;   (defun emacs-solo-ace-window/remove-window-key-overlays ()
;;     "Remove all temporary overlays used to display key labels in windows."
;;     (mapc 'delete-overlay emacs-solo-ace-window/quick-window-overlays)
;;     (setq emacs-solo-ace-window/quick-window-overlays nil))

;;   (global-set-key (kbd "M-O") #'emacs-solo-ace-window/quick-window-jump))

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
