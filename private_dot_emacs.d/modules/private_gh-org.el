;;; gh-org.el --- Org-mode configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Org-mode settings, appearance, and babel configuration.

;; Org is loaded early in gh-packages.el to prevent version mismatch

;; Basic org settings
(setq org-agenda-files '("~/org"))
(setq org-return-follows-link t)
(add-to-list 'auto-mode-alist '("\\.org\\'" . org-mode))
(add-hook 'org-mode-hook 'org-indent-mode)
(setq org-hide-emphasis-markers t)
(add-hook 'org-mode-hook 'visual-line-mode)
(setq org-startup-with-inline-images t)


;; Org-babel
(use-package ob-typescript)
(use-package ob-mermaid
  :config
  (setq ob-mermaid-cli-path "mmdc"))

(org-babel-do-load-languages
 'org-babel-load-languages
 '((typescript . t)
   (mermaid . t)))

(defun my-org-confirm-babel-evaluate (lang body)
  (string= lang "mermaid"))
(setq org-confirm-babel-evaluate #'my-org-confirm-babel-evaluate)

(use-package linear-emacs
  :straight
  (:host github :repo "anegg0/linear-emacs" :files ("*.el"))
  :after org
  :config
  (linear-emacs-load-api-key-from-env)
  (setq linear-emacs-org-file-path "~/iClerk/linear/linear.org"))

(provide 'gh-org)
;;; gh-org.el ends here
