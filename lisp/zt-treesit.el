;;; │ TOML-TS-MODE
(use-package toml-ts-mode
  :ensure toml-ts-mode
  :mode "\\.toml\\'"
  :defer t
  :config
  (add-to-list 'treesit-language-source-alist '(toml "https://github.com/ikatyang/tree-sitter-toml" "master" "src")))

;;; │ MARKDOWN-TS-MODE - EMACS-31
;;  As I first proposed here:
;;  https://lists.gnu.org/archive/html/emacs-devel/2025-02/msg00810.html
(use-package markdown-ts-mode
  :ensure nil
  :mode "\\.md\\'"
  :defer t
  :config
  ;; (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
  (add-to-list 'treesit-language-source-alist '(markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src"))
  (add-to-list 'treesit-language-source-alist '(markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")))


;;; │ YAML-TS-MODE
(use-package yaml-ts-mode
  :ensure yaml-ts-mode
  :mode "\\.ya?ml\\'"
  :defer t
  :config
  (add-to-list 'treesit-language-source-alist '(yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "master" "src")))

;;; │ DOCKERFILE-TS-MODE
(use-package dockerfile-ts-mode
  :ensure dockerfile-ts-mode
  :mode "\\Dockerfile.*\\'"
  :defer t
  :config
  (add-to-list 'treesit-language-source-alist '(dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile" "main" "src")))

(use-package c-ts-mode
  :mode "\\.c\\'"
  :defer t
  :config
  (add-to-list 'treesit-language-source-alist '(c "https://github.com/tree-sitter/tree-sitter-c.git" "master" "src"))
  (setq c-ts-mode-indent-style 'bsd)
  (setq c-ts-mode-indent-offset 4)
  (setq hide-ifdef-shadow t)
  (hide-ifdef-mode 1)
  (setq-default electric-indent-inhibit t)
  (add-hook 'c-ts-mode-hook
            (lambda ()
              (setq indent-tabs-mode t))))

(use-package cmake-ts-mode
  :mode ("CMakeLists\\.txt\\'" "\\.cmake\\'")
  :config
  (add-to-list
   'treesit-language-source-alist
   '(cmake
     "https://github.com/uyha/tree-sitter-cmake"
     "master"
     "src")))

;; (use-package c++-ts-mode
;;   :straight nil
;;   :mode "\\.cpp\\'"
;;   :defer t
;;   :config
;;   (add-to-list 'treesit-language-source-alist '(cpp "https://github.com/tree-sitter/tree-sitter-cpp.git" "master" "src")))


(add-to-list 'treesit-extra-load-path "C:/Users/zthomas/Languages")
;; https://github.com/emacs-tree-sitter/tree-sitter-langs

(provide 'zt-treesit)
