;;; site.d/agent-shell.el -*- lexical-binding: t; -*-
;; agent-shell entry points.

;;; Code:

;; agent-shell comes from Nix, and Doom only loads autoloads for the
;; packages it installs itself, so none of agent-shell's commands exist
;; until it is loaded: `C-c a a' and `C-c a o' failed with "commandp".
;; `:commands' gives the entry points their autoloads.
(use-package agent-shell
  :commands (agent-shell agent-shell-new-shell))

;; `agent-shell-opencode-start-agent' lives in agent-shell-opencode.el,
;; which agent-shell requires; loading agent-shell first covers it, and
;; also covers versions where it has no autoload cookie of its own.
(defun my/agent-shell-opencode ()
  "Start an OpenCode agent shell, loading agent-shell if needed."
  (interactive)
  (require 'agent-shell)
  (call-interactively #'agent-shell-opencode-start-agent))

(provide 'agent-shell-config)
;;; agent-shell.el ends here
