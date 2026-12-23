;; -*- lexical-binding: t; -*-

(use-package agent-shell
  :straight t
  :commands (agent-shell agent-shell-switch-buffer agent-shell-quick-prompt
             agent-shell-prompt-compose agent-shell-send-dwim)

  :custom
  (agent-shell-preferred-agent-config 'codex)
  (agent-shell-openai-default-model-id "gpt-6.3-astra")
  (agent-shell-openai-default-config-options '(("reasoning_effort" . "medium")))
  (agent-shell-highlight-blocks t)
  (agent-shell-show-welcome-message nil))

(defvar agent-shell-prefer-viewport-interaction)

(defun bristle-agent-shell-viewport ()
  "Open the project agent in its viewport for this invocation."
  (interactive)
  (require 'agent-shell)
  (let ((agent-shell-prefer-viewport-interaction t))
    (agent-shell)))

(defun bristle-agent-shell-select-session ()
  "Open a separate shell and pick a new or saved project session."
  (interactive)
  (agent-shell '(4)))

(provide 'init-agent-shell)
