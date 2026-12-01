;;; init.el --- ___Johniel's Emacs configuration -*- lexical-binding: t -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This is my personal Emacs configuration.

;;; Code:

(unless (version<= "30" emacs-version)
  (error "Use Emacs 30 or later"))

;; custom.el holds only state saved by Emacs (not tracked by git).
;; Load it first so that settings in init.el take precedence.
(setopt custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file t)

;; Package setup
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(add-to-list 'load-path (concat user-emacs-directory "lisp"))
(require 'local)
(require 'util)

;; use-package (Emacs 29+ built-in)
(require 'use-package)
(setopt use-package-always-ensure t)

(use-package all-ext)
(use-package auto-sudoedit)
(use-package color-moccur)
(use-package cue-mode)
(use-package dotenv-mode
  :mode "\\.envrc\\'")
(use-package dash)
(use-package dmacro)
(use-package dockerfile-mode)
(use-package expand-region)
(use-package f)
(use-package fish-mode)
(use-package free-keys)
(use-package highlight-symbol
  :custom
  (highlight-symbol-colors '(highlight-symbol-yellow
                             highlight-symbol-deep-pink
                             highlight-symbol-cyan
                             highlight-symbol-medium-purple
                             highlight-symbol-spring-green
                             highlight-symbol-dark-orange
                             highlight-symbol-hot-pink
                             highlight-symbol-royal-blue
                             highlight-symbol-olive-drab))
  :config
  (def-face highlight-symbol-yellow        "yellow"        "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-deep-pink     "DeepPink"      "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-cyan          "cyan"          "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-medium-purple "MediumPurple1" "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-spring-green  "SpringGreen1"  "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-dark-orange   "DarkOrange"    "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-hot-pink      "HotPink1"      "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-royal-blue    "RoyalBlue1"    "highlight-symbol" (:inverse-video t))
  (def-face highlight-symbol-olive-drab    "OliveDrab"     "highlight-symbol" (:inverse-video t)))
(use-package ht)
(use-package multiple-cursors)
(use-package php-mode)
(use-package plantuml-mode)
(use-package popup)
(use-package projectile)
(use-package quickrun)
(use-package ruby-mode)
(use-package s)
(use-package terraform-mode)
(use-package toml-mode)
(use-package typescript-mode)
(use-package yaml-mode)

(use-package anzu
  :config
  (global-anzu-mode 1))

(use-package keyfreq
  :config
  (keyfreq-mode 1))

(use-package wgrep
  :custom
  (wgrep-enable-key "r")
  (wgrep-auto-save-buffer t)
  (wgrep-change-readonly-file t))

(use-package magit
  :custom
  (magit-diff-refine-hunk t))

(use-package git-gutter-fringe
  :custom
  (git-gutter-fr:side 'right-fringe)
  :config
  (global-git-gutter-mode t))

(use-package sequential-command
  :config
  (require 'sequential-command-config)
  (sequential-command-setup-keys)
  (define-sequential-command seq-home
                             ;;  back-to-indentation
                             beginning-of-line
                             beginning-of-buffer
                             seq-return)
  (global-set-key "\C-a" 'seq-home))

(use-package wrap-region
  :config
  (wrap-region-global-mode t)
  (add-to-list 'wrap-region-except-modes 'magit-status-mode))

(use-package exec-path-from-shell
  :config
  (exec-path-from-shell-initialize))

(use-package yasnippet
  :custom
  (yas-snippet-dirs (list (expand-file-name "snippets" user-emacs-directory)))
  (yas-wrap-around-region t)
  :config
  (yas-global-mode +1)
  (define-key yas-keymap (kbd "<return>") 'yas-exit-all-snippets)
  (define-key yas-keymap (kbd "C-h") 'yas-prev-field)
  (define-key yas-keymap (kbd "C-n") 'yas-next-field))

(use-package zlc
  :config
  (define-key minibuffer-local-map (kbd "<down>")  'zlc-select-next-vertical)
  (define-key minibuffer-local-map (kbd "<up>")    'zlc-select-previous-vertical)
  (define-key minibuffer-local-map (kbd "<right>") 'zlc-select-next)
  (define-key minibuffer-local-map (kbd "<left>")  'zlc-select-previous)
  (define-key minibuffer-local-map (kbd "C-d") 'zlc-reset)
  (zlc-mode t))

(use-package avy
  :custom
  (avy-keys '(?a ?o ?e ?u ?i ?d ?h ?t ?n ?s))
  (avy-style 'at))

(use-package protobuf-mode
  :config
  (add-hook 'protobuf-mode-hook (lambda () (setq-local c-basic-offset 2))))

(use-package web-mode
  :custom
  (web-mode-markup-indent-offset 2) ; html indent
  (web-mode-css-indent-offset 2)    ; css indent
  (web-mode-code-indent-offset 2)   ; script indent(js,php,etc..)
  :config
  (add-hook 'web-mode-hook
            (lambda ()
              (setq web-mode-indent-style 2))))

(use-package markdown-mode
  :config
  (setopt markdown-fontify-code-blocks-natively t)
  ;; Disable language prompt when inserting fenced code blocks
  (setopt markdown-gfm-use-electric-backquote nil))

(use-package ghostel
  :bind (:map ghostel-semi-char-mode-map
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(use-package key-chord
  :custom
  (key-chord-two-keys-delay 0.03)
  :config
  (key-chord-mode 1)
  (key-chord-define-global "kl" 'avy-goto-word-0))

(use-package persistent-scratch
  :custom
  (persistent-scratch-autosave-interval 5)
  :config
  (persistent-scratch-setup-default)
  ;; kill防止機能
  (add-hook 'kill-buffer-query-functions
            (lambda ()
              (if (string= "*scratch*" (buffer-name))
                  (progn
                    (erase-buffer)
                    (message "*scratch* cleared instead of killed")
                    nil)  ; killを拒否
                t))))

(use-package highlight-indent-guides
  :custom
  (highlight-indent-guides-method 'character))

;; tab-line
(use-package tab-line
  :ensure nil
  :after (util projectile)
  :custom
  (tab-line-close-button-show nil)
  (tab-line-new-button-show nil)
  (tab-line-tab-face-functions '(tab-line-tab-face-group))
  (tab-line-define-keys nil)
  (tab-line-tabs-function #'tab-line-tabs-buffer-groups)
  (tab-line-tabs-buffer-group-function #'my/tab-line-buffer-group)
  (tab-line-exclude-modes '(completion-list-mode helm-major-mode))
  :config
  ;; Same width as the old tabbar-separator '(1.2).
  ;; Not a defcustom, so :custom does not set it.
  (setq tab-line-separator (propertize " " 'display '(space :width 1.2)))
  ;; remove {left, right} scroll button
  (setq tab-line-left-button ""
        tab-line-right-button "")

  (defvar my/-buffer-project-name-memo '())
  (defun my/-memoized-buffer-project-name ()
    (when-let* ((key (or buffer-file-name
                         (and (derived-mode-p 'dired-mode) default-directory))))
      (or (cdr (assoc key my/-buffer-project-name-memo))
          (let ((val (when-let* ((root (projectile-project-root key)))
                       (projectile-project-name root))))
            (cdr (assoc key (add-to-list 'my/-buffer-project-name-memo (cons key val))))))))

  (defun my/tab-line-buffer-group (&optional buffer)
    (with-current-buffer (or buffer (current-buffer))
      (or (my/-memoized-buffer-project-name)
          ;; fallback default name
          "default")))

  ;; Keep the group tab at the left edge while the other tabs scroll.
  (defun my/-tab-line-pin-group-tab (orig tabs)
    (if (alist-get 'group-tab (car tabs))
        (cons (funcall tab-line-tab-name-format-function (car tabs) tabs)
              (funcall orig (cdr tabs)))
      (funcall orig tabs)))
  (advice-add 'tab-line-format-template :around #'my/-tab-line-pin-group-tab)

  (defun my/-tab-line-switch-group (n)
    (let* ((buffers (funcall tab-line-tabs-buffer-list-function))
           (groups (seq-sort #'string< (seq-uniq (mapcar #'my/tab-line-buffer-group buffers))))
           (pos (seq-position groups (my/tab-line-buffer-group)))
           (group (nth (mod (+ pos n) (length groups)) groups)))
      ;; buffers are in most-recently-used order
      (switch-to-buffer (seq-find (lambda (b) (equal (my/tab-line-buffer-group b) group))
                                  buffers))))

  (defun my/tab-line-forward-group ()
    (interactive)
    (my/-tab-line-switch-group 1))

  (defun my/tab-line-backward-group ()
    (interactive)
    (my/-tab-line-switch-group -1))

  (when (and window-system (not (windows-p)))
    (global-tab-line-mode 1)))

;; denote(experimental)
(use-package denote
  :config
  (setq denote-file-type 'markdown-yaml))

;; zig(experimental)
(use-package zig-mode)


;; EmacsLisp
(use-package aggressive-indent)
(use-package elisp-slime-nav)

(def-face elisp-special "khaki" "elisp special")
(add-keywords 'emacs-lisp-mode '("true" "false" "nil") 'elisp-special)
(define-key emacs-lisp-mode-map (kbd "C-x e") 'pp-macroexpand-last-sexp)
(add-hook 'emacs-lisp-mode-hook (lambda ()
                                  (elisp-slime-nav-mode t)
                                  (aggressive-indent-mode)
                                  (flymake-mode 1)))


;; Go
(use-package go-mode
  :hook
  (go-mode . (lambda ()
               (add-hook (quote before-save-hook) (function gofmt-before-save) nil t)))
  :config
  ;; GOPATH/bin設定を統合
  (when-let* ((gopath (getenv "GOPATH")))
    (add-to-list 'exec-path (expand-file-name "bin" gopath))))


;; C/C++
(use-package cc-mode
  :ensure nil
  :after util
  :config
  (dolist (typo '(("cotu" . "cout") ("ocut" . "cout") ("cuot" . "cout") ("ctou" . "cout")
                  ("conut" . "count")
                  ("dobule" . "double") ("doubel" . "double") ("doule" . "double")))
    (define-abbrev c++-mode-abbrev-table (car typo) (cdr typo) nil :system t))
  (def-face c++-macro "cyan1" "C++ macro form")
  (add-keywords 'c++-mode '("each" "unless" "each_with_index" "each_pair") 'c++-macro)
  (define-key c++-mode-map (kbd "C-c C-k") nil)
  (add-hook 'c-mode-hook
            (lambda ()
              (c-set-style "ellemtel")
              (c-toggle-electric-state +1)
              (setq c-basic-offset 2)))
  (add-hook 'c++-mode-hook
            (lambda()
              (c-set-style "ellemtel")
              (c-toggle-electric-state +1)
              (c-set-offset 'inlambda 0)
              (setq c-basic-offset 2)
              (setq tab-width 2))))

;; flycheckは syntax-check-mode の間だけ有効にする
(use-package flycheck
  :demand t
  :custom
  (flycheck-check-syntax-automatically nil)
  (flycheck-display-errors-delay 0)
  (flycheck-disabled-checkers '(emacs-lisp-checkdoc))
  (flycheck-emacs-lisp-load-path 'inherit)
  :config
  (when local-flycheck-c/c++-gcc-executable
    (setopt flycheck-c/c++-gcc-executable local-flycheck-c/c++-gcc-executable)
    ;; コンパイラ引数用（GCC共通）
    (setopt flycheck-gcc-args local-flycheck-gcc-args)
    ;; C++モードでGCCチェッカーを強制使用
    (add-hook 'c++-mode-hook (lambda () (setq-local flycheck-checker 'c/c++-gcc)))))

;; 試験的に: エラーをカーソルの近くにポップアップで表示する
(use-package flycheck-posframe
  :demand t
  :after flycheck
  :hook (flycheck-mode . flycheck-posframe-mode)
  :custom
  (flycheck-posframe-border-width 1)
  :config
  (setopt flycheck-clear-displayed-errors-function
          (lambda () (posframe-hide flycheck-posframe-buffer)))
  ;; 長いメッセージを折り返す
  (advice-add 'flycheck-posframe-format-errors :filter-return
              (lambda (text)
                (mapconcat (lambda (line)
                             (with-temp-buffer
                               (insert line)
                               (let ((fill-column 60))
                                 (fill-region (point-min) (point-max)))
                               (buffer-string)))
                           (split-string text "\n")
                           "\n"))))

(require 'syntax-check)

(use-package flymake
  :ensure nil
  :bind
  (:map flymake-mode-map
        ("C-M-n" . flymake-goto-next-error)
        ("C-M-h" . flymake-goto-prev-error)))


;; LSP
(use-package eglot
  :hook
  ((go-mode . eglot-ensure)
   (python-mode . eglot-ensure)
   (python-ts-mode . eglot-ensure))
  :custom
  (eglot-ignored-server-capabilities '(:documentHighlightProvider))
  :config
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("basedpyright-langserver" "--stdio"))))

(use-package apheleia
  :hook
  ((python-mode . apheleia-mode)
   (python-ts-mode . apheleia-mode))
  :config
  (setf (alist-get 'python-mode apheleia-mode-alist) 'ruff
        (alist-get 'python-ts-mode apheleia-mode-alist) 'ruff))
;; uv tool install basedpyright
;; uv tool install ruff


;; Helm packages (with workaround for helm-regexp.el bug)
;; Workaround for helm-regexp.el bug: helm-source-occur is referenced before definition
(defvar helm-source-occur nil)

(use-package helm
  :custom
  (helm-input-idle-delay 0)
  (helm-candidate-number-limit 300)
  ;; 現在のウィンドウ内で分割（フレーム全体ではなく）
  (helm-split-window-inside-p t)
  ;; 下方向に分割（カーソル位置を上部に維持）
  (helm-split-window-default-side 'below)
  ;; 高さをウィンドウの50%に設定
  (helm-display-buffer-default-height 0.5)
  ;;
  (helm-echo-input-in-header-line t)
  :config
  (define-key helm-map (kbd "C-h")   'helm-previous-line)
  (define-key helm-map (kbd "C-n")   'helm-next-line)
  (define-key helm-map (kbd "C-M-n") 'helm-next-source)
  (define-key helm-map (kbd "C-M-h") 'helm-previous-source))

(use-package helm-ls-git
  :custom
  (helm-mini-default-sources '(helm-source-recentf
                               helm-source-ls-git-status
                               helm-source-ls-git)))

(use-package helm-projectile)

(use-package helm-c-yasnippet
  :custom
  (helm-yas-space-match-any-greedy t))

(use-package helm-company
  :after (helm company))


;; Company
(use-package company
  :config
  (global-company-mode 1)
  (add-to-list 'company-backends 'company-c-headers)
  (define-key company-mode-map   (kbd "C-S-f") 'helm-company)
  (define-key company-active-map (kbd "C-S-f") 'helm-company))

(use-package company-c-headers
  :after company)

(use-package company-quickhelp
  :after company
  :config
  (company-quickhelp-mode 1))


;; Load path and utilities
(load "my-misc.el")
(load "global-bindings.el")
(load "appearance.el")

;; File associations
(add-to-list 'auto-mode-alist '("\\.zsh\\'" . sh-mode))
(add-to-list 'auto-mode-alist '("\\.snip\\'" . snippet-mode))
(add-to-list 'auto-mode-alist '("\\.twig\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.md\\'" . gfm-mode))

;;; init.el ends here
