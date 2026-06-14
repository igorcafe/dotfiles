;; it should be turned on most of the time 
(setq debug-on-error t)

;; make the font readable
(set-face-attribute 'default nil :height 135)

;; package.el setup
(require 'package)
(package-initialize)
(setq use-package-always-ensure t)

;; vim emulation
(use-package evil
  :vc (:url "https://github.com/emacs-evil/evil.git"
       :ignored-files ("COPYING" "lib" "scripts" "evil-test-helpers.el" "evil-tests.el")) ;; fixes a circular dependency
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

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file)

;; org mode
(use-package org
  :ensure nil
  :hook ((org-mode . org-indent-mode)
	 (org-mode . org-fold-hide-drawer-all))

  :bind
  ((:map global-map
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
