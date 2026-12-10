(use-package agent-shell
  :ensure t
  :custom
  (agent-shell-opencode-default-model-id "github-copilot/claude-haiku-5.5")
  (agent-shell-agent-configs
   '(agent-shell-opencode-make-agent-config))
  (agent-shell-default-agent
   #'agent-shell-start-opencode-agent))

(provide 'zt-ai)
