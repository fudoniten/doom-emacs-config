;;; site.d/agent-shell.el -*- lexical-binding: t; -*-
;; agent-shell entry points.

;;; Code:

;; `agent-shell-opencode-start-agent' has no autoload cookie in the
;; agent-shell Nix builds, so binding it directly gives "commandp" errors
;; until something else loads agent-shell.  This wrapper loads it first.
(defun my/agent-shell-opencode ()
  "Start an OpenCode agent shell, loading agent-shell if needed."
  (interactive)
  (require 'agent-shell)
  (call-interactively #'agent-shell-opencode-start-agent))

(provide 'agent-shell-config)
;;; agent-shell.el ends here
