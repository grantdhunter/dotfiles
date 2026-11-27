;;; gh-programming.el --- Programming support -*- lexical-binding: t; -*-

;;; Commentary:
;; Eglot, Tree-sitter, Flycheck, and general programming configuration.

;;; Code:

;; Flycheck - syntax checking
(use-package flycheck
  :config
  (add-hook 'after-init-hook #'global-flycheck-mode))

(use-package consult-flycheck)

;; Magit - Git interface
(use-package magit
  :bind (("C-x g" . magit-status))
  :custom (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

(use-package magit-gh
  :after magit)
;; github
(use-package code-anchor
  :straight (:type git :host github :repo "lixuanqi/code-anchor")
  :config
  (setq code-anchor-preferred-host 'github)
  :bind (("C-c g o" . code-anchor-open)))

;;; git diff
(use-package difftastic
  :after magit
  :straight (:type git
                   :host github
                   :repo "emacsmirror/difftastic")
  :config
  (transient-append-suffix 'magit-diff '(-1 -1)
    [("D" "Difftastic diff (dwim)" difftastic-magit-diff)
     ("S" "Difftastic show" difftastic-magit-show)])
  )

;; LSP Mode - LSP client
(use-package lsp-mode
  :commands (lsp lsp-deferred)
  :init
   (defun gh/lsp-mode-setup-completion()
    (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
          '(orderless))) ;; Configure orderless

   (defun lsp-ui-sideline--compute-height ()
     1)


  :hook ((js-mode . lsp-deferred)
         (typescript-ts-mode . lsp-deferred)
         (tsx-ts-mode . lsp-deferred)
         (python-mode . lsp-deferred)
         (yaml-ts-mode . lsp-deferred)
         (go-mode . lsp-deferred)
         (lsp-completion-mode . gh/lsp-mode-setup-completion))
  :config
  (add-to-list 'lsp-file-watch-ignored-directories "\\.pyenv\\/")
  :custom
  (lsp-keymap-prefix "C-c l")
  (lsp-idle-delay 0.5)
  (lsp-enable-file-watchers t)
  (lsp-file-watch-threshold 2000)
  (lsp-enable-folding nil)
  (lsp-enable-links nil)
  (lsp-enable-snippet nil)
  (lsp-completion-provider :none)
  (lsp-treemacs-sync-mode 1))

;; LSP UI - UI enhancements for LSP
(use-package lsp-ui
  :commands lsp-ui-mode
  :custom
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-position 'top)
  (lsp-ui-doc-side 'right)
  (lsp-ui-doc-alignment 'window)
  (lsp-ui-doc-show-with-mouse nil)
  (lsp-ui-doc-show-with-cursor t)
  (lsp-ui-peek-list-width 100)
  (lsp-ui-sideline-enable t)
  (lsp-ui-sideline-show-diagnostics t)
  (lsp-ui-sideline-show-hover nil)
  (lsp-ui-sideline-show-code-actions nil)
  :config (define-key lsp-ui-mode-map [remap xref-find-definitions] #'lsp-ui-peek-find-definitions)
  (define-key lsp-ui-mode-map [remap xref-find-references] #'lsp-ui-peek-find-references))

;; LSP consult
(use-package consult-lsp
  :config (define-key lsp-mode-map [remap xref-find-apropos] #'consult-lsp-symbols))

;; LSP Treemacs integration
(use-package lsp-treemacs
  :after lsp-mode
  :commands lsp-treemacs-errors-list)


;; DAP mode - debugger
(use-package dap-mode
  :config
  (setq dap-auto-configure-features '(sessions locals controls tooltip))
  (require 'dap-python)
  (setq dap-python-debugger 'debugpy)
  :hook ((python-mode . dap-mode)
         (python-mode . dap-ui-mode)))

;; Tree-sitter configuration
(use-package treesit
  :straight (:type built-in)
  :custom
  (treesit-auto-install-grammar 'always)
  (treesit-enabled-modes t)
  :config
  (setq typescript-ts-mode-indent-offset 2)
  (setq treesit-font-lock-level 2)
  ;;(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
  )

  ;; Combobulate for structured editing
(use-package combobulate
  :straight (:type git :repo "mickeynp/combobulate" :nonrecursive t)
  :custom
  (combobulate-key-prefix "C-c o")
  :hook ((prog-mode . combobulate-mode)))

(use-package treesit-fold
  :straight (treesit-fold :type git :host github :repo "emacs-tree-sitter/treesit-fold"))
(use-package treesit-fold-indicators
:straight (treesit-fold-indicators :type git :host github :repo "emacs-tree-sitter/treesit-fold"))
(provide 'gh-programming)
;;; gh-programming.el ends here
