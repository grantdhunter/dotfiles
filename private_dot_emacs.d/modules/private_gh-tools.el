;;; gh-tools.el --- Tools and utilities -*- lexical-binding: t; -*-

;;; Commentary:
;; Dired, terminal, Kubernetes, AI assistants, and other tools.

;;; Code:

;;; Dired - file manager
(use-package dired
  :ensure nil
  :straight (:type built-in)
  :commands (dired)
  :hook
  ((dired-mode . dired-hide-details-mode)
   (dired-mode . hl-line-mode))
  :config
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq delete-by-moving-to-trash t)
  (setq dired-dwim-target t))

(use-package dired-subtree
  :after dired
  :bind
  (:map dired-mode-map
        ("<tab>" . dired-subtree-toggle)
        ("TAB" . dired-subtree-toggle)
        ("<backtab>" . dired-subtree-remove)
        ("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil))


;;; Project
(use-package projectile)

;;; Terminal
(use-package ghostel
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ("M-<backspace>" . ghostel-backward-kill-word)
         ;; ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (defun ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

;;; Kubernetes
(use-package kubernetes
  :commands (kubernetes-overview)
  :config
  (setq kubernetes-poll-frequency 3600
        kubernetes-redraw-frequency 3600))



;;; AI assistants
(use-package shell-maker)

(use-package acp
  :straight (:type git
                   :host github
                   :repo "xenodium/acp.el"))


(use-package agent-shell
  :config
  (add-to-list 'exec-path "~/.opencode/bin")
  :custom
  (agent-shell-file-completion-enabled t)
  (agent-shell-preferred-agent-config (agent-shell-pi-make-agent-config))
  
  
  (agent-shell-display-action '((display-buffer-in-side-window)
                                (side . right)
                                (slot . 0)
                                (window-width . 0.4)
                                (dedicated . t)
                                (window-parameters . ((no-delete-other-windows . t))))))

(use-package pilish)



(provide 'gh-tools)
;;; gh-tools.el ends here
