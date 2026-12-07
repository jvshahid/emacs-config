(straight-use-package '(acp :repo "xenodium/acp.el" :host github))
(straight-use-package '(agent-shell :repo "xenodium/agent-shell" :host github))
(straight-use-package '(agent-shell-manager :repo "jvshahid/agent-shell-manager" :host github))

;; --- agent-shell + pi integration ---
(with-eval-after-load 'agent-shell
  ;; Make pi the default for `M-x agent-shell'
  (setq agent-shell-preferred-agent-config
        (agent-shell-pi-make-agent-config))

  ;; Prefer resuming existing sessions
  (setq agent-shell-prefer-session-resume t
        agent-shell-session-strategy 'prompt)

  ;; Steer mid-turn prompts by default and queue them with the override.
  (setq agent-shell-busy-submit-default-function #'agent-shell-busy-submit-steer
        agent-shell-busy-submit-override-function #'agent-shell-busy-submit-queue)

  ;; Automatically send current file + region when sending code
  (setq agent-shell-context-sources '(files region error line)))

(defhydra agent-shell-hydra (global-map "C-c c")
  ("t" #'agent-shell-manager-toggle)
  ("s" #'agent-shell-send-dwim))

;; --- agent-shell end ---
