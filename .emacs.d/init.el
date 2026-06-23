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
(setq package-archives
      '(("gnu" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")))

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
  (setq project-vc-merge-submodules nil)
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
    (shell-command (concat "git add " (buffer-file-name))))

  (setq vc-git-show-stash 0))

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
  :hook ((before-save . my-do-format-on-save))
  :init
  (defvar my-format-on-save t)

  (defun my-toggle-format-on-save ()
    (interactive)
    (setq-local my-format-on-save (not my-format-on-save)))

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
          "^\\*info"
          "^\\*Occur"
          "^\\*SQL:"
          "^\\*Backtrace"
          "^\\*vc-"
          "^magit:"
          "^CAPTURE-"
          help-mode
          compilation-mode))
  (popper-mode +1)
  (popper-echo-mode -1)

  ;; hack since there's no popup keymap and I'm not going to make it
  (add-hook 'popper-open-popup-hook
	    (lambda ()
	      (evil-local-set-key 'normal (kbd "q") #'quit-window)
	      (tab-line-mode -1))))

;; move an item in a sequence, swapping its position
(defun my/seq-move (sequence pos delta)
  (let* ((new-pos (max 0 (min (+ pos delta) (length sequence))))
         (filtered (and (/= pos new-pos) (seq-remove-at-position sequence pos)))
         (item (nth pos sequence)))
    (if (= pos new-pos)
        sequence
      (append
       (seq-take filtered new-pos)
       (list item)
       (seq-drop filtered new-pos)))))

;; tab-line (builtin) - show buffers as tabs
;; It works per window, showing the recent buffers you opened in that window.
(use-package tab-line
  :ensure nil
  :init
  (setq tab-line-switch-cycling t)
  (setq tab-line-new-button-show nil)
  (setq tab-line-close-button-show nil)
  (setq tab-line-tab-name-function 'tab-line-tab-name-truncated-buffer)
  (global-tab-line-mode 1)
  (bind-key* "C-<tab>" 'tab-line-switch-to-next-tab)
  (bind-key* "C-S-<iso-lefttab>" 'tab-line-switch-to-prev-tab)
  (dolist (num (number-sequence 0 9))
    (eval `(bind-key*
            ,(format "M-%d" num)
            (lambda ()
              (interactive)
              (let* ((buffers (funcall tab-line-tabs-function))
                     (idx (if (or (= ,num 0) (>= ,num (length buffers)))
                              (- (length buffers) 1)
                            (- ,num 1))))
                (switch-to-buffer (nth idx buffers)))))))

  (defun my/tab-line-move (window buffer delta)
    (let* ((buffers (window-parameter window 'tab-line-buffers))
           (pos (cl-position buffer buffers))
           (new-buffers (my/seq-move buffers pos delta)))
      (set-window-parameter window 'tab-line-buffers new-buffers)
      (set-window-parameter window 'tab-line-cache nil)
      (with-selected-window window (force-mode-line-update))
      t))

  (defun my/tab-line-move-left (window buffer)
    (interactive (list (selected-window) (current-buffer)))
    (my/tab-line-move window buffer -1))

  (defun my/tab-line-move-right (window buffer)
    (interactive (list (selected-window) (current-buffer)))
    (my/tab-line-move window buffer 1))

  (bind-key* "C-x C-h" 'my/tab-line-move-left)
  (bind-key* "C-x C-l" 'my/tab-line-move-right))

;; ediff (builtin) - diff files, commits, and so on
(use-package ediff
  :ensure nil
  :defer t
  :config
  (add-hook 'ediff-after-quit-hook-internal 'winner-undo)
  (setq ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally))

;; ;; while i can't get used to vc
(use-package magit
  :vc (:url "https://github.com/magit/magit.git"
	    :lisp-dir "lisp"
	    :rev :newest)
  :bind
  ("C-x g" . magit-status)
  :config
  (evil-define-key 'normal magit-section-mode-map
    (kbd "?") #'magit-dispatch
    (kbd "TAB") #'magit-section-cycle
    (kbd "s") #'magit-stage
    (kbd "u") #'magit-unstage
    (kbd "x") #'magit-discard
    (kbd "c") #'magit-commit
    (kbd "p") #'magit-push
    ))

;; (eglot '(typescript-ts-mode)
;;        (project-current t)
;;        'eglot-lsp-server
;;        '("deno" "lsp")
;;        '("typescript"))

;; (when-let* ((project (project-current))
;; 	    (default-directory (project-root project)))
;;   (cond
;;    ((file-exists-p "deno.json")
;;     ;; use eglot with "deno lsp"
;;     )
;;    ((file-exists-p "package.json")
;;     ;; use eglot with typescript-language-server
;;     )))

;; (let* ((project (project-current))
;;        )
;;   (file-exists-p "init.el"))
