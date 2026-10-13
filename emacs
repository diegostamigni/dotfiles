;; -*- lexical-binding: t; -*-

;; bootstrap straight
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el"
                         user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; install and configure use-package via straight
(straight-use-package 'use-package)
(setq straight-use-package-by-default t)

(require 'use-package)

(use-package which-key
  :diminish which-key-mode
  :config
  (which-key-mode)
  (setq which-key-idle-delay 1))
(use-package magit
  :defer t)
(use-package avy
  :defer t)
(use-package lsp-mode
  :defer t
  :init
  (setq lsp-keymap-prefix "C-c l")
  :config
  (lsp-enable-which-key-integration t)
  (lsp-register-custom-settings
   '(("gopls.completeUnimported" t t)
     ("gopls.staticcheck" t t)))
  :hook (
    (terraform-mode . lsp-deferred)
    (go-ts-mode . lsp-deferred)
    (csharp-mode . lsp-deferred)
    (c-mode . lsp-deferred)
    (swift-mode . lsp-deferred)
    (typescript-mode . lsp-deferred)))
(use-package lsp-ui
  :hook (lsp-mode . lsp-ui-mode)
  :defer t
  :custom
   (lsp-ui-doc-show-with-cursor 't)
   (lsp-ui-doc-delay 1)
   (lsp-ui-doc-position 'at-point)
   (lsp-ui-imenu-auto-refresh nil))
(use-package lsp-ivy
  :defer t)
(use-package company
  :defer t)
(use-package yasnippet
  :defer t)
(use-package yaml-mode
  :defer t)
(use-package jsonian
  :straight (jsonian :type git :host github :repo "iwahbe/jsonian")
  :defer t
  :mode ("\\.json\\'" . jsonian-mode)
  :config
  (with-eval-after-load 'so-long
    (jsonian-no-so-long-mode)))
(use-package ligature)
(use-package rg
  :init
  (rg-enable-default-bindings))
(use-package gotest
  :after go-ts-mode)
(use-package go-ts-mode
  :straight nil
  :mode ("\\.go\\'" . go-ts-mode)
  :hook (go-ts-mode . my/go-ts-mode-setup)
  :preface
  (defun my/go-ts-mode-setup ()
    (setq go-ts-mode-indent-offset 4)))
(use-package counsel
  :after ivy
  :bind (("C-M-j" . 'counsel-switch-buffer-other-window)
         :map minibuffer-local-map
         ("C-r" . 'counsel-minibuffer-history))
  :defer t
  :config
    (ivy-rich-mode 1))
(use-package counsel-projectile
  :after counsel)
(use-package restclient
  :defer t
  :mode ("\\.http\\'" . restclient-mode)
  :config
  (use-package restclient-jq
    :after restclient))
(use-package uuidgen
  :defer t)
(use-package exec-path-from-shell
  :init
  (setq exec-path-from-shell-arguments '("-l"))
  :config
  (exec-path-from-shell-initialize)
  (exec-path-from-shell-copy-envs '("PATH" "GOPATH")))
(use-package vs-dark-theme
  :config
  (defun my/apply-font (frame)
    (with-selected-frame frame
      (set-face-attribute 'default nil
                          :family "Fira Code"
                          :height 110
                          :weight 'light)))
  (if (daemonp)
      (add-hook 'after-make-frame-functions #'my/apply-font)
    (my/apply-font (selected-frame)))
  (load-theme 'vs-dark t))
(use-package projectile
  :defer t	
  :init
  (projectile-mode +1)
  :bind (:map projectile-mode-map
              ("s-p" . projectile-command-map)
              ("C-c p" . projectile-command-map)))
(use-package multiple-cursors
  :defer t)
(use-package move-text
  :defer t)
(use-package dockerfile-mode
  :defer t)
(use-package markdown-mode
  :defer t)
(use-package go-tag
  :after go-ts-mode)
(use-package dap-mode
  :commands (dap-debug dap-next dap-step-in dap-step-out dap-disconnect)
  :init
  (setq dap-auto-configure-features '(sessions locals controls tooltip))
  :config
  (require 'dap-dlv-go)
  (dap-ui-mode 1)
  (tooltip-mode 1)
  (dap-ui-controls-mode 1)
  (dap-tooltip-mode 1))
(use-package eterm-256color
  :hook (term-mode . eterm-256color-mode))
(use-package vterm
  :commands vterm
  :config
  (setq term-prompt-regexp "^[^#$%>\n]*[#$%>] *")
  (setq vterm-max-scrollback 10000))
(use-package eshell
  :straight nil
  :hook (eshell-first-time-mode . efs/configure-eshell))
(use-package eat
  :config
  (eat-eshell-mode 1)
  (eat-eshell-visual-command-mode 1)
  (setq eshell-visual-commands nil))
(use-package eshell-git-prompt
  :commands eshell	
  :config
  (eshell-git-prompt-use-theme 'git-radar))
(use-package nerd-icons)
(use-package mood-line
  :init
  (mood-line-mode)
  :config
  (set-face-attribute 'mode-line nil
                      :background "#2E2E2E"
                      :foreground "white"
                      :box '(:line-width 2 :color "#2A2A2A")
                      :overline nil
                      :underline nil)
  (set-face-attribute 'mode-line-inactive nil
                      :background "#2D2D2D"
                      :foreground "white"
                      :box '(:line-width 2 :color "#2A2A2A")
                      :overline nil
                      :underline nil))
(use-package ivy
  :defer t
  :config
    (ivy-mode 1))
(use-package ivy-rich
  :defer t
  :config
  (ivy-rich-mode 1)
  (setcdr (assq t ivy-format-functions-alist) #'ivy-format-function-line)
  (ivy-rich-project-root-cache-mode 1))
(use-package terraform-mode
  :defer t
  :hook (terraform-mode . terraform-format-on-save-mode))
(use-package treemacs
  :defer t)
(use-package treemacs-projectile
  :after (treemacs projectile))
(use-package treemacs-magit
  :after (treemacs magit))
(use-package lsp-treemacs
  :after (treemacs lsp-mode))
(use-package pdf-tools
  :defer t)
(use-package undo-fu
  :config
  (setq undo-fu-allow-undo-in-region t))
(use-package undo-fu-session
  :config
  (undo-fu-session-global-mode))
(use-package vundo
  :defer t)
(use-package go-playground
  :defer t
  :config
  (setq go-playground-init-command "go mod init example.com"))
(use-package swift-mode
  :defer t)
(use-package lsp-sourcekit
  :defer t
  :config
  (setq lsp-sourcekit-executable (string-trim (shell-command-to-string "xcrun --find sourcekit-lsp"))))
(use-package typescript-mode
  :defer t)
(use-package wgrep
  :straight (wgrep :type git :host github :repo "mhayashi1120/Emacs-wgrep"))
(use-package flycheck
  :defer t)

(require 'dired-x)
(require 'esh-module)

(defun efs/configure-eshell ()
  (add-hook 'eshell-pre-command-hook 'eshell-save-some-history)
  (add-to-list 'eshell-output-filter-functions 'eshell-truncate-buffer)
  (add-hook 'eshell-mode-hook
      (lambda ()
              (define-key eshell-mode-map (kbd "C-r") #'counsel-esh-history)))
  (setq eshell-history-size         10000
        eshell-buffer-maximum-lines 10000
        eshell-hist-ignoredups t
        eshell-scroll-to-bottom-on-input t))

(defun my/lsp-save-buffer ()
  "Format and organize imports when the buffer has a capable LSP server."
  (when (and (bound-and-true-p lsp-mode) (lsp-workspaces))
    (with-demoted-errors "LSP formatting before save failed: %S"
      (when (or (lsp-feature? "textDocument/formatting")
                (lsp-feature? "textDocument/rangeFormatting"))
        (lsp-format-buffer)))
    (with-demoted-errors "LSP import organization before save failed: %S"
      (when (lsp-feature? "textDocument/codeAction")
        (lsp-organize-imports)))))

(defun my/lsp-install-save-hook ()
  "Install LSP save cleanup for the current buffer."
  (add-hook 'before-save-hook #'my/lsp-save-buffer t t))
(add-hook 'go-ts-mode-hook #'my/lsp-install-save-hook)
(add-hook 'csharp-mode-hook #'my/lsp-install-save-hook)

;; other configs
(ligature-set-ligatures 't '("www" "go-ts-mode"))
(ligature-set-ligatures 'prog-mode
  '("www" "**" "***" "**/" "*>" "*/" "\\\\" "\\\\\\" "{-" "::"
   ":::" ":=" "!!" "!=" "!==" "-}" "----" "-->" "->" "->>"
   "-<" "-<<" "-~" "#{" "#[" "##" "###" "####" "#(" "#?" "#_"
   "#_(" ".-" ".=" ".." "..<" "..." "?=" "??" ";;" "/*" "/**"
   "/=" "/==" "/>" "//" "///" "&&" "||" "||=" "|=" "|>" "^=" "$>"
   "++" "+++" "+>" "=:=" "==" "===" "==>" "=>" "=>>" "<="
   "=<<" "=/=" ">-" ">=" ">=>" ">>" ">>-" ">>=" ">>>" "<*"
   "<*>" "<|" "<|>" "<$" "<$>" "<!--" "<-" "<--" "<->" "<+"
   "<+>" "<=" "<==" "<=>" "<=<" "<>" "<<" "<<-" "<<=" "<<<"
   "<~" "<~~" "</" "</>" "~@" "~-" "~>" "~~" "~~>" "%%"))

(global-set-key (kbd "M-x") 'counsel-M-x)
(global-set-key (kbd "C-x d") 'counsel-dired)
(global-set-key (kbd "C-x C-f") 'counsel-find-file)
(global-set-key (kbd "C-c b") 'ibuffer)
(global-set-key (kbd "C-c 0") 'avy-goto-char)
(global-set-key (kbd "C-c /") 'comment-line)
(global-set-key (kbd "C-c r") 'comment-region)
(global-set-key (kbd "C-c j") 'json-pretty-print-buffer)
(global-set-key (kbd "C-c f") 'counsel-git-grep)
(global-set-key (kbd "C-c k") 'counsel-ag)
(global-set-key (kbd "C-x l") 'counsel-locate)
(global-set-key (kbd "M-y") 'counsel-yank-pop)
(global-set-key (kbd "C-c +") 'enlarge-window)
(global-set-key (kbd "C-c -") 'shrink-window)
(global-set-key (kbd "C-c y") 'company-yasnippet)
(global-set-key (kbd "C-c C-r") 'lsp-rename)
(global-set-key (kbd "C-c C-k") 'treemacs)
(global-set-key (kbd "C-c C-l") 'treemacs-quit)
(global-set-key (kbd "C--") 'undo-fu-only-undo)
(global-set-key (kbd "M--") 'undo-fu-only-undo)
(global-set-key (kbd "C-_") 'undo-fu-only-redo)
(global-set-key (kbd "M-_") 'undo-fu-only-redo)
(global-set-key (kbd "C-c C--") 'vundo)
(global-set-key (kbd "C-.") 'company-complete)
(global-set-key (kbd "C-c d") 'lsp-ui-doc-show)
(global-set-key (kbd "C-c h") 'lsp-ui-doc-hide)
(global-set-key (kbd "C-c m") 'counsel-imenu)
(global-set-key (kbd "M-g i") 'lsp-ui-imenu)
(global-set-key (kbd "C-c .") 'lsp-ui-peek-find-references)
(global-set-key (kbd "C-c o") 'lsp-ivy-workspace-symbol)
(global-set-key (kbd "M-/") 'lsp-goto-implementation)
(global-set-key (kbd "C-c w") 'whitespace-mode)
(global-set-key (kbd "C-s") 'swiper-isearch)
(global-set-key (kbd "C-x b") 'ivy-switch-buffer)
(global-set-key (kbd "C-x p") (lambda ()
                                (interactive)
                                (other-window -1)))
(global-set-key (kbd "s-=") 'text-scale-increase)
(global-set-key (kbd "s--") 'text-scale-decrease)
(global-set-key (kbd "s-0") (lambda () (interactive) (text-scale-set 0)))
(global-set-key (kbd "C-u") 'universal-argument)
(global-set-key (kbd "C-c u") 'compile)
(global-set-key (kbd "C-c C-u") 'shell-command)
(global-set-key (kbd "C-c t") 'go-test-current-test)
(global-set-key (kbd "C-c C-t") 'go-test-current-file)
(global-set-key (kbd "C-S-c C-S-c") 'mc/edit-lines)
(global-set-key (kbd "C->") 'mc/mark-next-like-this)
(global-set-key (kbd "C-<") 'mc/mark-previous-like-this)
(global-set-key (kbd "C-c C-<") 'mc/mark-all-like-this)
(global-set-key (kbd "C-\"") 'mc/skip-to-next-like-this)
(global-set-key (kbd "C-:") 'mc/skip-to-previous-like-this)
(global-set-key (kbd "C-,") 'duplicate-line)
(global-set-key (kbd "M-p") 'move-text-up)
(global-set-key (kbd "M-n") 'move-text-down)
(global-set-key (kbd "C-c C-c C-d") 'dap-debug)
(global-set-key (kbd "C-c C-c C-n") 'dap-next)
(global-set-key (kbd "C-c C-c C-s") 'dap-step-in)
(global-set-key (kbd "C-c C-c C-o") 'dap-step-out)
(global-set-key (kbd "C-c C-c C-k") 'dap-disconnect)
(global-set-key (kbd "C-<next>") 'flycheck-next-error)
(global-set-key (kbd "C-<prior>") 'flycheck-previous-error)
(global-set-key (kbd "C-c C-p") 'eshell-new)

(tool-bar-mode 0)
(menu-bar-mode 0)
(line-number-mode 0)
(global-hl-line-mode 1)
(global-visual-line-mode 1)
(yas-global-mode 1)
(scroll-bar-mode 0)
(put 'erase-buffer 'disabled nil)
(global-ligature-mode 't)
(counsel-projectile-mode)

(setq-default tab-width 4)
(setq user-mail-address "diego.stamigni@gmail.com")
(setq user-full-name "Diego Stamigni")
(setq company-idle-delay 0)
(setq company-minimum-prefix-length 1)
(setq inhibit-splash-screen t)
(setq inhibit-startup-message t)
(setq backup-directory-alist `(("." . "~/.saves")))
(setq projectile-project-search-path '("~/Developer"))
(add-to-list 'major-mode-remap-alist '(go-mode . go-ts-mode))
(setq magit-repository-directories
        '(("~/Developer" . 0)
          ("~/Developer" . 1)))
(setq dired-omit-files
      (concat dired-omit-files "\\|^\\..+$"))
(setq-default dired-dwim-target t)
(setq dired-listing-switches "-alh")
(setq org-display-remote-inline-images 'download)
(setq org-image-actual-width nil)

(add-to-list 'image-types 'svg)

(when (eq system-type 'darwin)
  (setq mac-option-modifier 'meta)
  (setq mac-command-modifier 'super)
  )

(defun eshell-new()
  "Open a new instance of eshell."
  (interactive)
  (eshell 'N))

(defun ediff-copy-both-to-C ()
  (interactive)
  (ediff-copy-diff ediff-current-difference nil 'C nil
                   (concat
                    (ediff-get-region-contents ediff-current-difference 'A ediff-control-buffer)
                    (ediff-get-region-contents ediff-current-difference 'B ediff-control-buffer))))
(defun add-d-to-ediff-mode-map () (define-key ediff-mode-map "d" 'ediff-copy-both-to-C))
(add-hook 'ediff-keymap-setup-hook 'add-d-to-ediff-mode-map)

(defun duplicate-line ()
  "Duplicate current line"
  (interactive)
  (let ((column (- (point) (point-at-bol)))
        (line (let ((s (thing-at-point 'line t)))
                (if s (string-remove-suffix "\n" s) ""))))
    (move-end-of-line 1)
    (newline)
    (insert line)
    (move-beginning-of-line 1)
    (forward-char column)))

(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)
(setcdr (assq t ivy-format-functions-alist) #'ivy-format-function-line)

(add-to-list 'eshell-modules-list 'eshell-tramp)
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)
