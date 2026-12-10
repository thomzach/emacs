
;; (use-package eglot
;;   :defer nil
;;   :hook
;;   ((c-mode . eglot-ensure)
;;    (c-ts-mode . eglot-ensure)
;;    (c++-mode . eglot-ensure)
;;    (c++-ts-mode . eglot-ensure))

;;   :bind
;;   (:map eglot-mode-map
;;         ("C-c h" . eglot-inlay-hints-mode))

;;   :config
;;   (add-to-list 'eglot-server-programs
;;    '((c-mode c-ts-mode c++-mode c++-ts-mode) .
;;      ("clangd"
;;       "--background-index"
;;       "--clang-tidy"
;;       "--completion-style=detailed"
;;       "--header-insertion=never"
;;       "--query-driver=C:/NXP/S32DS.3.6.1/S32DS/build_tools/gcc_v10.2/gcc-10.2-arm32-eabi/bin/arm-none-eabi-gcc.exe"))))


(use-package eglot
  :hook
  ((c-mode . eglot-ensure)
   (c-ts-mode . eglot-ensure)
   (c++-mode . eglot-ensure)
   (c++-ts-mode . eglot-ensure))

  :bind
  (:map eglot-mode-map
        ("C-c h" . eglot-inlay-hints-mode))

  :config
  (defun my-project-compile-db ()
    (let* ((root (project-root (project-current)))
           (dbs (directory-files-recursively
                 root
                 "^compile_commands\\.json$")))
      (completing-read
       "Compilation database: "
       dbs nil t)))

  (defun my-clangd-command (_interactive)
    (list
     "clangd"
     "--background-index"
     "--clang-tidy"
     "--completion-style=detailed"
     "--header-insertion=never"
     (concat "--compile-commands-dir="
             (file-name-directory
              (my-project-compile-db)))
     "--query-driver=C:/NXP/S32DS.3.6.1/S32DS/build_tools/gcc_v10.2/gcc-10.2-arm32-eabi/bin/arm-none-eabi-gcc.exe"))

  (setf (alist-get
         '(c-mode c-ts-mode c++-mode c++-ts-mode)
         eglot-server-programs
         nil nil #'equal)
        #'my-clangd-command))


(add-hook 'c-ts-mode-hook
          (lambda ()
            (message "C-TS HOOK FIRED")))

(add-hook 'c-ts-mode-hook #'eglot-ensure)

(defun zt/generate-compile-commands ()
  (interactive)
  (let* ((project-root (project-root (project-current t)))
         (app-dirs
          (seq-filter
           #'file-directory-p
           (directory-files project-root t "^App")))
         (selected-dir
          (completing-read
           "App directory: "
           (mapcar #'file-name-nondirectory app-dirs)
           nil t))
         (build-dir
          (expand-file-name selected-dir project-root)))
    (let ((default-directory build-dir))
      (compile
       "python -m compiledb make -j14 -Bn main-build && cmd /c copy /Y compile_commands.json ..\\compile_commands.json"))))
;; (compile "python -m compiledb make -j14 -Bn main-build && copy /Y compile_commands.json ..\\compile_commands.json")

(remove-hook 'xref-backend-functions #'etags--xref-backend)

(use-package clang-format
  :ensure t)

(provide 'zt-eglot)
