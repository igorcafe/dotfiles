(add-hook 'window-setup-hook 'toggle-frame-fullscreen t)

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file)

;; it should be turned on most of the time 
(setq debug-on-error t)

;; make the font readable
(set-face-attribute 'default nil :height 135)

;; package.el setup
(require 'package)
(package-initialize)
(setq use-package-always-ensure t)
(setq package-archives nil)

;; vim emulation
(use-package evil
  :vc (:url
       "https://github.com/emacs-evil/evil.git"
       ;; fixes a circular dependency
       :ignored-files
       ("COPYING" "lib" "scripts" "evil-test-helpers.el" "evil-tests.el"))
  :init
  (setq evil-want-C-u-scroll t)
  (setq evil-undo-system 'undo-redo)
  (setq evil-emacs-state-modes nil)
  (evil-mode 1))

;; load init.el on startup
(use-package emacs
  :hook (emacs-startup . (lambda ()
			   (kill-buffer "*scratch*")))
  :config
  (setq initial-buffer-choice user-init-file))

;; clean up the interface
(scroll-bar-mode -1)
(tool-bar-mode -1)
(menu-bar-mode -1)

;; show line numbers for certain modes
(use-package emacs
  :hook ((text-mode prog-mode) . display-line-numbers-mode))

;; small detail: dont blink cursor, like vim
(blink-cursor-mode 0)

;; Truncate long lines
(set-default 'truncate-lines t)

;; utility for unloading previous themes before loading news
(defun switch-theme (theme &optional no-confirm no-enable)
  (interactive
   (list
    (intern (completing-read "Switch to theme: "
                             (mapcar #'symbol-name
                                     (custom-available-themes))))
    t nil))
  (mapc 'disable-theme custom-enabled-themes)
  (load-theme theme no-confirm no-enable))

;; use the goat modus-operandi
(switch-theme 'modus-operandi t)

;; completion settings
(setq completion-styles '(basic partial-completion substring))
(setq completion-cycle-threshold t)
(setq tab-always-indent 'complete)
(add-to-list 'completion-ignored-extensions "./")

;; alternative to vertico I'm trying
(use-package icomplete
  :ensure nil
  :hook (icomplete-minibuffer-setup . (lambda ()
					(setq completion-styles '(basic partial-completion substring flex)
					      completion-ignore-case nil
					      read-buffer-completion-ignore-case nil
					      read-file-name-completion-ignore-case nil)))
  :bind
  (:map icomplete-minibuffer-map
	("<tab>" . icomplete-force-complete)
	;; ("<backtab>" . icomplete-forward-completions)
	("C-j" . icomplete-forward-completions)
	("C-k" . icomplete-backward-completions))
  :init
  (fido-vertical-mode 1))

;; org mode
(use-package org
  :ensure nil
  :hook ((org-mode . org-indent-mode)
	 (org-mode . org-fold-hide-drawer-all))
  :bind
  ((:map global-map
	 ("C-c c" . org-capture)
	 ("C-c a" . org-agenda)
	 ("C-c C-x C-o" . org-clock-out)
	 ("C-c C-x C-j" . org-clock-goto)
	 ("C-'" . my/org-find-file-tasks))
   (:map org-mode-map
	 ("C-'" . nil)))

  :init
  (setq org-directory "~/Sync/Org")
  
  :config
  (defun my/org-find-file-tasks ()
    (interactive)
    (find-file (expand-file-name "tasks.org" org-directory)))

  (setq org-capture-templates
        '(("t"
           "Create and start clocking a task"
           entry
           (file+headline "tasks.org" "Tasks")
           "* TODO %?\n%U"
           :prepend t
           :clock-in t
           :clock-keep t)
          ("j" "Journal"
           entry
           (file+olp+datetree "journal.org")
           "* %<%H:%M> - %?\n%U\n\n%i")))
  (evil-define-key '(normal insert) org-mode-map
    (kbd "TAB") #'org-cycle))


;; vc -- version control builtin alternative to magit
(use-package vc
  :ensure nil
  :defer t
  :config
  (defun my-git-stage-current-file ()
    (interactive)
    (shell-command (concat "git add " (buffer-file-name)))))

;; language support and syntax highlighting
(setq auto-mode-alist
      (append '(("/go\\.mod\\'" . go-mod-ts-mode)
                ("/go\\.sum\\'" . go-mod-ts-mode)
                ("\\.go\\'" . go-ts-mode)
                ("\\.ts\\'" . typescript-ts-mode))
              auto-mode-alist))
(setq treesit-font-lock-level 4)

(use-package nix-ts-mode
  :vc (:url "https://github.com/nix-community/nix-ts-mode" :rev :newest)
  :mode ("\\.nix\\'"))

;; LSP, formatting, go to definition, go to references, renaming, and so on
(use-package eglot
  :ensure nil
  :defer t
  :hook ((before-save . my-do-format-on-save)
	 ((go-ts-mode
	   js-mode-hook
	   typescript-ts-mode
	   tsx-ts-mode
	   python-ts-mode)
	  . (lambda () (call-interactively 'eglot))))
  :init
  (defvar my-format-on-save t)

  (defun my-toggle-format-on-save ()
    (interactive)
    (setq my-format-on-save (not my-format-on-save)))

  (defun my-do-format-on-save ()
    (interactive)
    (when my-format-on-save
      (cond
       ((bound-and-true-p eglot--managed-mode)
	(ignore-errors (call-interactively 'eglot-format))
	(ignore-errors (call-interactively 'eglot-code-action-organize-imports)))
       (t
	(save-excursion
          (call-interactively 'mark-whole-buffer)
	  (call-interactively 'indent-region))))))

  (defun my-rename-at-point ()
    (interactive)
    (let* ((name (thing-at-point 'symbol t))
	   (new-name (and name (read-from-minibuffer (format "Rename '%s' to: " name) name))))
      (when (not name)
	(user-error "unknown thing at point"))
      (cond
       ((bound-and-true-p eglot--managed-mode)
	(eglot-rename new-name))
       (t
	(save-excursion
	  (goto-char (point-min))
	  (replace-regexp (concat (rx symbol-start) name (rx symbol-end))
			  new-name))))))

  (evil-define-key 'normal 'global
    (kbd "K") #'eldoc-doc-buffer
    (kbd "g d") #'xref-find-definitions
    (kbd "g r") #'my-rename-at-point
    (kbd "g R") #'xref-find-references)
  :config
  (evil-define-key 'normal eglot-mode-map
    (kbd "g i") #'eglot-find-implementation
    (kbd "g y") #'eglot-find-typeDefinition))

;; better handling for temporary windows
(use-package popper
  :vc (:url "https://github.com/karthink/popper" :rev :newest)
  :bind (("C-`"   . popper-toggle)
         ("M-C-`"   . popper-cycle)
         ("C-~" . popper-toggle-type))
  :init
  (setq popper-display-function 'popper-select-popup-at-bottom)
  (setq popper-window-height 20)
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "Output\\*$"
          "\\.gz$"
          "\\*Async Shell Command\\*"
          "^\\*eldoc"
          "^\\*xref"
          "^\\*Occur"
          "^\\*SQL:"
          "^CAPTURE-"
          help-mode
          compilation-mode))
  (popper-mode +1)
  (popper-echo-mode -1)

  ;; hack since there's no popup keymap and I'm not going to make it
  (add-hook 'popper-open-popup-hook
	    (lambda ()
	      (evil-local-set-key 'normal (kbd "q") #'quit-window))))
