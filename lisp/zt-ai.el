
;; (use-package aider
;;   :straight (:host github :repo "tninja/aider.el" :files ("aider.el"))
;;   :config
;;   ;; For claude-3-5-sonnet
;;   (setq aider-args '("--model" "ollama_chat/deepseek-r1:7b"))
;;   (setenv "OLLAMA_API_BASE" "http://127.0.0.1:11434")
;;   ;; Or chatgpt model
;;   ;; (setq aider-args '("--model" "o3-mini"))
;;   ;; (setenv "OPENAI_API_KEY" <your-openai-api-key>)
;;   ;; Or use your personal config file
;;   ;; (setq aider-args `("--config" ,(expand-file-name "~/.aider.conf.yml")))
;;   ;; ;;
;;   ;; Optional: Set a key binding for the transient menu
;;   (global-set-key (kbd "C-c a") 'aider-transient-menu))


;; (use-package copilot
;;   :straight (:host github :repo "copilot-emacs/copilot.el" :files ("*.el"))
;;   :ensure t
;;   :config
;;   ;; (add-hook 'prog-mode-hook 'copilot-mode)
;;   (define-key copilot-completion-map (kbd "<tab>") 'copilot-accept-completion)
;;   (define-key copilot-completion-map (kbd "TAB") 'copilot-accept-completion))

;; (setq copilot-server-executable
;;      "C:/Users/zthomas/AppData/Roaming/npm/copilot-language-server.cmd")
;; ;; C:\Program Files\nodejs\node.exe
;; (add-to-list 'exec-path "C:/Program Files/nodejs/")
;; (setenv "PATH" (concat "C:/Program Files/nodejs/;" (getenv "PATH")))

(use-package eca
  :straight (:host github
             :repo "editor-code-assistant/eca-emacs"
             :files ("*.el"))
  )

(use-package copilot-chat
  :straight (:host github :repo "chep/copilot-chat.el" :files ("*.el"))
  :after (request org markdown-mode))

(use-package agent-shell
  :custom
  (agent-shell-opencode-default-model-id "github-copilot/claude-haiku-5.5")
  (agent-shell-agent-configs
   '(agent-shell-opencode-make-agent-config))
  (agent-shell-default-agent
   #'agent-shell-start-opencode-agent))

(provide 'zt-ai)
