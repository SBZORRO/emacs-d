(use-package acp)
(use-package shell-maker)
(use-package agent-shell
  :custom
  (agent-shell-agent-configs '(agent-shell-openai-make-codex-config))
  (agent-shell-preferred-agent-config 'codex))
(setq agent-shell-openai-authentication
      (agent-shell-openai-make-authentication :login t))
