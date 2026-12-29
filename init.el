;; -*- lexical-binding: t; -*-
(setopt custom-file "~/.emacs.d/custom.el")
(setopt ring-bell-function 'ignore)
(setopt truncate-lines t)
(setopt make-backup-files nil)
(setopt inhibit-startup-message t)
(setopt mode-line-collapse-minor-modes '(which-key-mode))
(which-key-mode 1)
(global-display-line-numbers-mode 1)
(pixel-scroll-precision-mode 1)
(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(column-number-mode 1)
(load-theme 'modus-operandi)

; (set-frame-font "Ubuntu Sans Mono Medium 12" nil t)

(use-package corfu
  :ensure t
  :custom ((global-corfu-mode 1)
	   (corfu-auto 't)
	   (corfu-auto-prefix 1)
	   (corfu-preview-current nil)
	   (corfu-popupinfo-mode 1)
	   (corfu-popupinfo-delay 0.1)))

(use-package vertico
  :ensure t
  :init (vertico-mode)
  :bind (:map vertico-map ("TAB" . minibuffer-complete)))

(use-package markdown-mode
  :ensure t)

(use-package yaml-mode
  :ensure t)

(with-eval-after-load 'eglot
  (setopt eglot-connect-timeout nil)
  (setopt eglot-max-file-watches nil)
  (keymap-set eglot-mode-map "C-c a" #'eglot-code-actions)
  (keymap-set eglot-mode-map "C-c e" #'eglot-code-action-extract)  
  (add-to-list 'eglot-server-programs
               '((tsx-ts-mode typescript-ts-mode js-ts-mode)
                 . ("tsc" "--lsp" "--stdio"))))

(add-to-list 'auto-mode-alist '("\\.ts" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx" . tsx-ts-mode))
