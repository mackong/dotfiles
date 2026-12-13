;; -*- lexical-binding: t; -*-

;;; init.el --- setup for packages

;; Copyright (C) 2016 MacKong <mackonghp@gmail.com>

;; Author: MacKong <mackonghp@gmail.com>
;; Version: 1.0.0
;; URL: https://github.com/mackong/dotfiles/emacs.d

;;; Commentary:

;; Setup for packages

;;; Code:

;; straight
(defvar bootstrap-version)
(setq straight-process-buffer " *straight-process*")
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))
(straight-use-package 'use-package)
(setq straight-use-package-by-default t)
(setq straight-check-for-modification '(check-on-save))

;; editorconfig
(editorconfig-mode 1)

;; display-line-numbers
(add-hook 'prog-mode-hook 'display-line-numbers-mode)

;; woman
(setq woman-fill-frame t
      woman-use-own-frame nil
      woman-cache-level 3)

;; whitespace mode
(add-hook 'prog-mode-hook 'whitespace-mode)
(add-hook 'before-save-hook 'whitespace-cleanup)
(setq whitespace-style '(face tabs empty trailing))

;; nxml
(add-hook 'nxml-mode-hook
          (lambda ()
            (setq indent-tabs-mode nil)))

;; compilation
(require 'ansi-color)
(defun colorize-compilation-buffer ()
  "Colorize the compilation buffer."
  (ansi-color-apply-on-region compilation-filter-start (point)))
(add-hook 'compilation-filter-hook 'colorize-compilation-buffer)
(setq compilation-scroll-output 'first-error)

;; imenu
(setq imenu-max-item-length nil)

;; eldoc
(setq eldoc-echo-area-use-multiline-p nil
      eldoc-echo-area-display-truncation-message t
      eldoc-echo-area-prefer-doc-buffer t)
(push 'eldoc straight-built-in-pseudo-packages)

;; eglot
(setq eglot-autoshutdown t
      eglot-extend-to-xref t)
(push 'eglot straight-built-in-pseudo-packages)

;; eglot-java
(defun custom-eglot-java-init-opts (server eglot-java-eclipse-jdt)
  "Custom options that will be merged with any default settings."
  `(:bundles [,(full-emacs-dir "share/lsp/java/com.microsoft.java.debug.plugin.jar")]
    :settings (:java (:format (:settings (:url ,(concat "file://" (full-emacs-dir "share/lsp/java/codestyle.xml"))) :enabled t)))))

(use-package eglot-java
  :defer t
  :config
  (setq eglot-java-eclipse-jdt-args
        `(
          "-Xmx1G"
          "-XX:+UseG1GC"
          "-XX:+UseStringDeduplication"
          "--add-modules=ALL-SYSTEM"
          "--add-opens" "java.base/java.util=ALL-UNNAMED"
          "--add-opens" "java.base/java.lang=ALL-UNNAMED"
          ,(concat "-javaagent:" (full-emacs-dir "share/lsp/java/lombok.jar"))))
  (setq eglot-java-eclipse-jdt-cache-directory (full-emacs-dir "cache/eglot-java-eclipse-jdt-cache"))
  (setq eglot-java-server-install-dir (full-emacs-dir "share/lsp/java/eclipse.jdt.ls"))
  (setq eglot-java-junit-platform-console-standalone-jar (full-emacs-dir "share/lsp/java/junit-platform-console-standalone.jar"))
  (setq eglot-java-user-init-opts-fn 'custom-eglot-java-init-opts))

;; treesit
(setq treesit-font-lock-level 4)
(setq treesit-language-source-alist
   '((cpp "https://github.com/tree-sitter/tree-sitter-cpp")
     (c-sharp "https://github.com/tree-sitter/tree-sitter-c-sharp")
     (c "https://github.com/tree-sitter/tree-sitter-c")
     (elisp "https://github.com/Wilfred/tree-sitter-elisp")
     (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
     (go "https://github.com/tree-sitter/tree-sitter-go")
     (javascript "https://github.com/tree-sitter/tree-sitter-javascript")
     (java "https://github.com/tree-sitter/tree-sitter-java")
     (python "https://github.com/tree-sitter/tree-sitter-python")
     (rust "https://github.com/tree-sitter/tree-sitter-rust")
     (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
     (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")))

;; cmake-mode
(if (eq system-type 'darwin)
    (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/cmake"))
(require 'cmake-mode nil 'noerror)

;; maxima
(if (eq system-type 'darwin)
    (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/maxima"))
(autoload 'maxima-mode "maxima" "Maxima mode" t)
(autoload 'imaxima "imaxima" "Frontend for maxima with Image support" t)
(autoload 'maxima "maxima" "Maxima interaction" t)
(autoload 'imath-mode "imath" "Imath mode for math formula input" t)
(setq imaxima-use-maxima-mode-flag t)
(setq imaxima-fnt-size "Large")

;; theme
(use-package emacs
  :config
  (load-theme 'modus-operandi-deuteranopia t))

;; nerd-icons
(use-package nerd-icons
  :defer t)

;; dired
(require 'dired-x)
(add-hook 'dired-mode-hook
          (lambda ()
            (dired-hide-details-mode 0)
            (dired-omit-mode)))
(setq dired-recursive-copies 'always
      dired-recursive-deletes 'top
      dired-dwim-target t
      dired-omit-files (concat dired-omit-files "\\|^\\..+$"))

;; dired-plus
(use-package dired+
  :config
  (diredp-toggle-find-file-reuse-dir 1))

;; undo-tree
(use-package undo-tree
  :config
  (setq undo-tree-auto-save-history nil)
  (global-undo-tree-mode))

;; multi-scratch
(use-package multi-scratch
  :straight nil
  :load-path (lambda () (full-emacs-dir "share/packages/multi-scratch")))

;; change-inner
(use-package change-inner
  :bind (("C-=" . er/expand-region)))

;; multiple-cursors
(use-package multiple-cursors
  :bind (("C-c m e" . mc/edit-lines)
         ("C-c m a" . mc/mark-all-like-this)
         ("C-c m n" . mc/insert-numbers))
  :config
  (setq mc/list-file (full-emacs-dir "cache/.mc-lists.el")))

;; transient
(use-package transient
  :config
  (setq transient-levels-file (full-emacs-dir "cache/transient/levels.el")
        transient-values-file (full-emacs-dir "cache/transient/values.el")
        transient-history-file (full-emacs-dir "cache/transient/history.el")))

;; magit
(use-package magit
  :defer t)

;; paredit
(use-package paredit)

;; visual-regexp
(use-package visual-regexp-steroids
  :defer t)

;; gt
(use-package gt
  :config
  (setq gt-langs '(en zh)
        gt-buffer-render-follow-p t
        gt-chatgpt-host (concat "https://" (get-openai-host))
        gt-chatgpt-path (get-openai-endpoint)
        gt-chatgpt-model (or (getenv "GT_CHATGPT_MODEL") (getenv "OPENAI_MODEL"))
        gt-default-translator (gt-translator
                               :taker (list (gt-taker :prompt t))
                               :engines (list (gt-chatgpt-engine :stream t)
                                              (gt-google-engine))
                               :render (gt-buffer-render))))

;; avy
(use-package avy
  :bind
  (("M-g g" . avy-goto-line)
   ("M-g c" . avy-goto-word-1)))

;; ace-window
(use-package ace-window
  :bind (("M-o" . ace-window))
  :config
  (setq aw-background nil))

;; symbol-overlay
(use-package symbol-overlay
  :bind (("M-*" . symbol-overlay-put)))

;; ivy
(use-package ivy
  :hook (after-init . ivy-mode)
  :bind (("C-s" . swiper)
         ("C-*" . swiper-thing-at-point))
  :config
  (setq ivy-use-virtual-buffers 'recentf
        ivy-fixed-height-minibuffer nil
        ivy-height 13
        ivy-wrap t
        ivy-use-selectable-prompt t)
  (setcdr (assoc t ivy-format-functions-alist) #'ivy-format-function-line)
  (define-key ivy-minibuffer-map (kbd "C-l") 'ivy-backward-delete-char))

(use-package ivy-rich
  :after ivy
  :hook (ivy-mode . ivy-rich-mode)
  :config
  (setq ivy-rich-parse-remote-buffer nil))

(use-package counsel
  :hook (ivy-mode . counsel-mode)
  :config
  (use-package amx
    :config
    (setq amx-save-file (full-emacs-dir "cache/amx-items"))))

;; projectile
(use-package projectile
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :init
  (setq projectile-completion-system 'ivy
        projectile-cache-file (full-emacs-dir "cache/projectile/projectile.cache")
        projectile-known-projects-file (full-emacs-dir "cache/projectile/projectile-bookmarks.eld")
        projectile-frecency-file (full-emacs-dir "cache/projectile/projectile-frecency.eld"))
  :config
  (projectile-mode +1))

;; counsel-projectile
(use-package counsel-projectile
  :config
  (counsel-projectile-mode t)
  (setq counsel-projectile-rg-initial-input '(ivy-thing-at-point)
        counsel-projectile-find-file-matcher 'ivy--re-filter))

;; plantuml
(use-package plantuml-mode
  :config
  (setq plantuml-default-exec-mode 'executable
        plantuml-output-type "png")
  (add-to-list 'auto-mode-alist '("\\.\\(puml\\)\\'" . plantuml-mode)))

;; graphviz-dot-mode
(use-package graphviz-dot-mode
  :mode ("\\.dot\\'" "\\.gv\\'"))

;; markdown
(use-package markdown-mode
  :mode ("\\.md\\'" "\\.markdown\\'"))

;; json-mode
(use-package json-mode
  :mode "\\.json\\'")

;; glsl-mode
(use-package glsl-mode
  :mode (("\\.vs\\'" . glsl-mode)
         ("\\.fs\\'" . glsl-mode)
         ("\\.gs\\'" . glsl-mode)))

;; protobuf-mode
(use-package protobuf-mode
  :mode "\\.proto\\'")

;; rmsbolt
(use-package rmsbolt
  :defer t)

;; org-babels
(use-package ob-go
  :defer t)
(use-package ob-restclient
  :defer t)
(use-package ob-ipython
  :defer t)
(use-package ob-typescript
  :straight nil
  :load-path (lambda () (full-emacs-dir "share/packages/ob-typescript"))
  :config
  (define-derived-mode typescript-mode typescript-ts-mode "ts"
    "Major mode for editing typescipt src blocks in org mode."))


;; org-exports
(use-package ox-gfm
  :defer t)

;; denote
(use-package denote
  :config
  (setq denote-directory (expand-file-name "~/Documents/Notes/")
        denote-known-keywords '()))

;; company
(defun my-company-childframe-extra-height
    (original buffer-or-name &rest args)
  (let ((name (if (bufferp buffer-or-name)
                  (buffer-name buffer-or-name)
                buffer-or-name))
        (height (plist-get args :height)))
    (when (and (equal name company-childframe-buffer)
               (integerp height))
      (setq args
            (plist-put (copy-sequence args)
                       :height (1+ height))))
    (apply original buffer-or-name args)))

(use-package company
  :bind (("C-c y" . company-yasnippet)
         ("C-c i" . company-manual-begin)
         :map company-active-map
         ("C-n" . company-select-next)
         ("C-p" . company-select-previous))
  :hook ((prog-mode org-mode LaTeX-mode) . company-mode)
  :config
  (setq company-minimum-prefix-length 1
        company-tooltip-align-annotations t
        company-show-numbers t
        company-idle-delay 3
        company-echo-delay 0
        company-selection-wrap-around t
        company-dabbrev-downcase nil
        company-backends '(company-cmake company-capf company-files (company-dabbrev-code company-keywords) company-dabbrev))
  (advice-add 'posframe-show :around
              #'my-company-childframe-extra-height))

;; slime
(use-package slime
  :defer t
  :init
  (setq slime-complete-symbol*-fancy t
        inferior-lisp-program "/usr/bin/sbcl"
        slime-lisp-implementations '((sbcl ("sbcl")))))

;; slime-company
(use-package slime-company
  :after (slime company)
  :init
  (slime-setup '(slime-fancy slime-asdf slime-banner slime-company)))

;; yasnippet-snippets
(use-package yasnippet-snippets
  :defer t
  :init
  (add-hook 'prog-mode-hook #'yas-minor-mode)
  (add-hook 'org-mode-hook #'yas-minor-mode)
  (setq yas-snippet-dirs (list (full-emacs-dir "share/snippets")))
  :config
  (setq yas-prompt-functions '(yas-dropdown-prompt)))

;; sphinx-doc
(use-package sphinx-doc)

;; pet
(use-package pet)

;; go-mode
(use-package go-mode)

;; rust-mode
(use-package rust-mode)

;; prettier-js
(use-package prettier-js
  :config
  (setq prettier-js-use-modules-bin t))

;; major-mode-hydra
(use-package major-mode-hydra)

;; helpful
(use-package helpful
  :bind (("C-h k" . helpful-key))
  :config
  (setq counsel-describe-function-function #'helpful-callable
        counsel-describe-variable-function #'helpful-variable))

;; indent-bars
(use-package indent-bars
  :straight (:host github :repo "jdtsmith/indent-bars" :files ("*.el"))
  :custom
  (indent-bars-color '(font-lock-comment-face :face-bg nil :blend 0.425))
  (indent-bars-color-by-depth nil)
  (indent-bars-highlight-current-depth nil)
  (indent-bars-width-frac 0.15)
  (indent-bars-no-descend-lists t)
  (indent-bars-treesit-support t))

;; treemacs
(use-package treemacs
  :ensure t
  :defer t
  :config
  (progn
    (setq treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
          treemacs-follow-after-init               t
          treemacs-persist-file                    (full-emacs-dir "cache/treemacs-persist")
          treemacs-read-string-input               'from-child-frame
          treemacs-recenter-after-project-expand   'on-distance)

    (treemacs-follow-mode t)
    (treemacs-filewatch-mode t)
    (treemacs-fringe-indicator-mode 'always)
    (when treemacs-python-executable
      (treemacs-git-commit-diff-mode t))

    (pcase (cons (not (null (executable-find "git")))
                 (not (null treemacs-python-executable)))
      (`(t . t)
       (treemacs-git-mode 'deferred))
      (`(t . _)
       (treemacs-git-mode 'simple)))

    (treemacs-hide-gitignored-files-mode nil))
  :bind
  (("C-c t m" . treemacs-select-window)))

(use-package treemacs-projectile
  :after (treemacs projectile)
  :ensure t)

(use-package treemacs-icons-dired
  :hook (dired-mode . treemacs-icons-dired-enable-once)
  :ensure t)

(use-package treemacs-magit
  :after (treemacs magit)
  :ensure t)

(use-package treemacs-nerd-icons
  :config
  (treemacs-nerd-icons-config))

(treemacs-start-on-boot)

;; ghostel
(use-package ghostel
  :bind (("C-c g e" . ghostel)
         :map projectile-command-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (setopt ghostel-keymap-exceptions (cons "M-o" ghostel-keymap-exceptions)))

;; agent-shell
(defun my/agent-shell-dot-subdir (subdir)
  (let* ((cwd (string-remove-suffix "/" (agent-shell-cwd)))
         (sanitized (replace-regexp-in-string "/" "-" (string-remove-prefix "/" cwd))))
    (full-emacs-dir (concat "cache/agent-shell/" sanitized))))

(use-package agent-shell
  :config
  (setq shell-maker-root-path (full-emacs-dir "cache"))
  (setq agent-shell-openai-authentication
        (agent-shell-openai-make-authentication :api-key (getenv "OPENAI_API_KEY")))
  (setq agent-shell-google-authentication
      (agent-shell-google-make-authentication :api-key (getenv "GEMINI_API_KEY")))
  (setopt agent-shell-dot-subdir-function #'my/agent-shell-dot-subdir)
  :bind
  (("C-c a s" . agent-shell-new-shell)))

(use-package agent-shell-treemacs
  :straight (:host github :repo "mackong/agent-shell-treemacs" :files ("*.el"))
  :config
  (agent-shell-treemacs-enable))

(use-package agent-shell-macext
  :after agent-shell
  :straight (:host github :repo "cxa/agent-shell-macext" :files ("*.el"))
  :hook (agent-shell-mode . agent-shell-macext-setup)
  :config
  (setq agent-shell-macext-file-copy-policy 'auto
        agent-shell-macext-notifications t
        agent-shell-macext-notify-current-buffer t))

(provide 'setup-packages)

;; Local Variables:
;; byte-compile-warnings: (not free-vars)
;; End:

;;; setup-packages.el ends here
