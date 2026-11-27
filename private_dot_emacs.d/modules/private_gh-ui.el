;;; gh-ui.el --- UI and appearance settings -*- lexical-binding: t; -*-

;;; Commentary:
;; Theme, fonts, icons, and visual configuration.

;;; Code:

;; Fonts
(let ((mono-spaced-font "Monospace")
      (proportionately-spaced-font "Sans"))
  (set-face-attribute 'default nil :family mono-spaced-font :height 100)
  (set-face-attribute 'fixed-pitch nil :family mono-spaced-font :height 1.0)
  (set-face-attribute 'variable-pitch nil :family proportionately-spaced-font :height 1.0))

;; Line numbers and display
(show-paren-mode)
(global-display-line-numbers-mode)
(column-number-mode)
(pixel-scroll-precision-mode)

;; Theme
;; WORKAROUND: material-theme makes `gnus-group-news-N-empty' inherit
;; `gnus-group-news-N', while Emacs already defines that inheritance the other
;; way around.  The resulting cycle aborts `enable-theme', killing the theme.
;; Strip :inherit from any face spec that would loop (Gnus faces only).
(defun gh/--plist-drop (plist key)
  "Return PLIST without KEY's entry."
  (let (out)
    (while plist
      (unless (eq (car plist) key)
        (push (car plist) out)
        (push (cadr plist) out))
      (setq plist (cddr plist)))
    (nreverse out)))

(defun gh/theme-skip-inherit-cycles (orig face frame attrs)
  "Apply ATTRS to FACE, dropping :inherit if it would form a cycle."
  (condition-case err
      (funcall orig face frame attrs)
    (error
     (if (string-match-p "inheritance cycle" (error-message-string err))
         (funcall orig face frame (gh/--plist-drop attrs :inherit))
       (signal (car err) (cdr err))))))

(advice-add 'face-spec-set-2 :around #'gh/theme-skip-inherit-cycles)

(use-package material-theme
  :config
  (if (daemonp)
      (add-hook 'after-make-frame-functions
                (lambda (frame)
                  (with-selected-frame frame
                    (load-theme 'material t)
                    (set-frame-size frame 150 48))))
    (load-theme 'material t)))

(defun gh/server-auto-dark (frame)
  (with-selected-frame frame
    (when (display-graphic-p)
      (auto-dark-mode 1)
      ;; Remove hook so it only runs once
      (remove-hook 'after-make-frame-functions #'gh/server-auto-dark))))

(use-package auto-dark
   :config
  (setq auto-dark-themes '((material) (material-light)))
  (add-hook 'after-make-frame-functions #'gh/server-auto-dark))

;; Nerd icons
(use-package nerd-icons)

(use-package nerd-icons-completion
  :after marginalia
  :config
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

(provide 'gh-ui)
;;; gh-ui.el ends here
