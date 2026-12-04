;;; init.el --- init file -*- lexical-binding: t; no-byte-compile: t; -*-
(setq package-vc-register-as-project nil)
(setq package-quickstart t)
(setq package-archives
      '(("gnu"    . "https://mirrors.tuna.tsinghua.edu.cn/elpa/gnu/")
        ("melpa"  . "https://mirrors.tuna.tsinghua.edu.cn/elpa/melpa/")))

;; (setq use-package-compute-statistics t)
(setq use-package-expand-minimally t)
(setq use-package-always-ensure t)
(setq use-package-enable-imenu-support t)

;; Save custom vars to separate file from init.el.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file 'noerror))

(use-package comp-run
  :ensure nil
  :config
  (push "cl-loaddefs.el.gz" native-comp-jit-compilation-deny-list)
  (push "org-loaddefs.el.gz" native-comp-jit-compilation-deny-list)
  (push "tramp-loaddefs.el.gz" native-comp-jit-compilation-deny-list))

(defmacro quiet! (&rest forms)
  "Run FORMS without making any noise."
  `(if init-file-debug
       (progn ,@forms)
     (let ((message-log-max nil))
       (with-temp-message (or (current-message) "") ,@forms))))

(defun +find-notes ()
  (interactive)
  (let ((default-directory org-directory))
    (call-interactively 'find-file)))

(defun +find-file-in-home ()
  (interactive)
  (let ((default-directory "~/"))
    (call-interactively 'find-file)))

(defun +find-init-org ()
  "Open init.org file."
  (interactive)
  (find-file (expand-file-name "init.org" user-emacs-directory)))

(defun +download-file (url)
  "Download file from URL."
  (interactive "sEnter URL: ")
  (url-copy-file url (read-file-name "Save as: ")))

(defun +save-buffer-absolute-path ()
  (interactive)
  (kill-new (buffer-file-name))
  (message "Copied %s to clipboard" (buffer-file-name)))

(defun url-encode-region (beg end)
  (interactive "r")
  (let ((text (buffer-substring beg end)))
    (delete-region beg end)
    (insert (url-hexify-string text))))

(defun url-decode-region (beg end)
  (interactive "r")
  (let ((text (buffer-substring beg end)))
    (delete-region beg end)
    (insert (url-unhex-string text))))

(defun sha256-region (beg end)
  "Replace the region with its SHA-256 hash."
  (interactive "r")
  (let ((hash (secure-hash 'sha256 (current-buffer) beg end)))
    (delete-region beg end)
    (insert hash)))

(use-package gcmh
  :init
  (setq gcmh-idle-delay 'auto)
  (setq gcmh-auto-idle-delay-factor 10)
  (setq gcmh-high-cons-threshold (* 64 1024 1024))
  (gcmh-mode 1)
  ;; (add-function :after after-focus-change-function
  ;;               (lambda ()
  ;;                 (unless (frame-focus-state)
  ;;                   (garbage-collect))))
  )

(use-package exec-path-from-shell
  :if (or (memq window-system '(ns x))
          (daemonp))
  :init
  (setq exec-path-from-shell-arguments '("-l"))
  (setq exec-path-from-shell-variables '("PATH" "MANPATH" "JAVA_HOME" "KUBECONFIG" "NPM_TOKEN" "PNPM_HOME"))
  (exec-path-from-shell-initialize))

(setenv "EDITOR" "emacsclient")
(setenv "VISUAL" "emacsclient")
(setenv "GIT_EDITOR" "emacsclient")
(setenv "PAGER" "cat")

(use-package server
  :ensure nil
  :config
  (unless (or (daemonp) (server-running-p))
    (server-start)))

(setq mac-command-modifier 'meta)
(setq mac-option-modifier 'none)

(global-set-key (kbd "M-v") 'yank)
(global-set-key (kbd "<escape>") 'keyboard-escape-quit)

(use-package general
  :config
  (general-create-definer leader-def
    :states '(visual normal motion)
    :keymaps 'override
    :prefix "SPC")

  (general-create-definer localleader-def
    :states '(visual normal motion)
    :keymaps 'local
    :prefix "SPC m")
  )

(use-package evil
  :init
  (setq evil-want-Y-yank-to-eol t)
  (setq evil-want-keybinding nil)
  :hook
  (after-init . evil-mode)
  :custom
  (evil-echo-state nil)
  (evil-v$-excludes-newline t)
  (evil-mode-line-format nil)
  (evil-want-C-u-scroll t)
  (evil-want-fine-undo t)
  (evil-split-window-below t)
  (evil-vsplit-window-right t)
  (evil-ex-interactive-search-highlight 'selected-window)
  (evil-symbol-word-search t)
  (evil-visual-state-cursor 'hollow)
  (evil-ex-visual-char-range t)
  (evil-kbd-macro-suppress-motion-error t)
  (evil-goto-definition-functions '(evil-goto-definition-xref
                                    evil-goto-definition-imenu
                                    evil-goto-definition-semantic
                                    evil-goto-definition-search))
  :config
  (evil-select-search-module 'evil-search-module 'evil-search)
  (evil-set-undo-system 'undo-fu)
  (modify-syntax-entry ?_ "w")
  (defalias 'forward-evil-word 'forward-evil-symbol)
  (evil-set-initial-state 'shell-command-mode 'normal)
  (evil-set-initial-state 'comint-mode 'normal)

  (evil-define-key '(motion) 'global "j" 'evil-next-visual-line)
  (evil-define-key '(motion) 'global "k" 'evil-previous-visual-line)
  (define-key evil-motion-state-map (kbd "gz") 'evil-ex-nohighlight)
  (define-key evil-motion-state-map (kbd ";") 'evil-ex)
  (define-key evil-normal-state-map (kbd "C-n") nil)
  (define-key evil-normal-state-map (kbd "C-p") nil)
  (define-key evil-normal-state-map [remap yank-pop] nil)


  (evil-define-text-object +evil-entire-buffer (count &optional beg end type)
    "Select the entire buffer."
    (list (point-min) (point-max)))

  (define-key evil-inner-text-objects-map "g" #'+evil-entire-buffer)
  (define-key evil-outer-text-objects-map "g" #'+evil-entire-buffer)


  ;; (defun evil-insert-at-process-mark ()
  ;;   (interactive)
  ;;   (comint-goto-process-mark)
  ;;   (evil-insert-state))

  (leader-def
    "SPC" '(execute-extended-command :wk "M-x")
    ":" 'pp-eval-expression
    "u" '("C-u" . universal-argument)

    "a" '(:ignore t :wk "ai")

    "b" '(:ignore t :wk "buffer")
    "bb" 'switch-to-buffer
    "bd" 'kill-current-buffer
    "bi" 'ibuffer
    "bm" '((lambda () (interactive) (switch-to-buffer "*Messages*")) :wk "Open Messages")
    "bn" 'evil-buffer-new
    "bl" 'evil-switch-to-windows-last-buffer
    "br" 'rename-buffer
    "bx" 'remember-notes
    "bz" 'bury-buffer

    "c" '(:ignore t :wk "code")
    "cd" 'xref-find-definitions
    "cD" 'xref-find-definitions-other-window
    "cR" 'xref-find-references

    "e" '(:ignore t :wk "eval")
    "ee" 'eval-dwim
    "ef" 'eval-defun
    "er" 'eval-region
    "el" 'eval-last-sexp

    "f" '(:ignore t :wk "file")
    "fd" 'dired
    "ff" 'find-file
    "fh" '+find-file-in-home
    "fi" '+find-init-org
    "fj" 'dired-jump
    "fr" 'recentf
    "fS" 'save-some-buffers
    "fs" 'save-buffer
    "fW" '((lambda () (interactive) (dired "~/Downloads")) :wk "Go to Downloads")
    "fy" '+save-buffer-absolute-path

    "i" '(:ignore t :wk "insert")
    "ie" 'emoji-search
    "iu" 'insert-char

    "l" '(:ignore t :wk "package")
    "ld" 'package-delete
    "lr" 'package-refresh-contents
    "lu" 'package-upgrade
    "lU" 'package-upgrade-all
    "lV" 'package-vc-upgrade-all

    "g" '(:ignore t :wk "git")

    "n" '(:ignore t :wk "notes")
    "nt" 'org-todo-list
    "nf" '+find-notes

    "o" '(:ignore t :wk "open")
    "ol" 'browse-url
    "ow" '+download-file

    "q" '(:ignore t :wk "quit/session")
    "qq" 'save-buffers-kill-terminal

    "s" '(:ignore t :wk "search")
    "si" 'imenu
    "so" 'occur

    "w" '(:keymap evil-window-map :wk "window"))
  )

(use-package evil-collection
  :after evil
  :custom
  (evil-collection-repl-submit-state 'insert)
  ;; (evil-collection-key-blacklist '("C-y"))
  :config
  (defvar +evil-collection-disabled-list
    '(evil-ghostel
      ))
  (dolist (sym +evil-collection-disabled-list)
    (if-let* ((elt (assq sym evil-collection-mode-list)))
        (cl-callf2 delete elt evil-collection-mode-list)
      (cl-callf2 delq sym evil-collection-mode-list)))
  (evil-collection-init)
  )

(use-package evil-nerd-commenter
  :general
  ([remap comment-line] #'evilnc-comment-or-uncomment-lines)
  (:states '(normal visual)
           "gc" 'evilnc-comment-operator))

(use-package evil-surround
  :defer 1
  :after evil
  :config
  (global-evil-surround-mode 1))

(use-package evil-textobj-anyblock
  :defer 1
  :after evil
  :config
  (setq evil-textobj-anyblock-blocks
        '(("(" . ")")
          ("{" . "}")
          ("\\[" . "\\]")
          ("<" . ">")))

  (define-key evil-inner-text-objects-map "b" 'evil-textobj-anyblock-inner-block)
  (define-key evil-outer-text-objects-map "b" 'evil-textobj-anyblock-a-block)
  )

(use-package evil-visualstar
  :defer 1
  :after evil
  :config
  (global-evil-visualstar-mode 1))

(use-package evil-matchit
  :defer 1
  :after evil
  :config
  (global-evil-matchit-mode 1))

(use-package avy
  :general
  (:states '(normal visual)
           "s" 'evil-avy-goto-char-2)
  (:keymaps 'isearch-mode-map
            "C-j" 'avy-isearch
            )
  :custom
  (avy-background t))

(repeat-mode 1)

(use-package which-key
  :defer 1
  :ensure nil
  :custom
  (which-key-ellipsis "..")
  (which-key-sort-order 'which-key-key-order-alpha)
  (which-key-add-column-padding 1)
  (which-key-side-window-slot -10)
  (which-key-min-display-lines 5)
  (which-key-show-operator-state-maps t)
  :config
  (which-key-mode 1)
  (which-key-setup-minibuffer)
  )

(setq-default line-spacing 0.3)

(use-package emacs
  :ensure nil
  :bind
  ("M-=" . global-text-scale-adjust)
  ("M--" . global-text-scale-adjust)
  ("M-0" . global-text-scale-adjust)
  :hook
  (after-init . (lambda ()
                         (set-face-attribute 'default nil :family "JetBrainsMono Nerd Font" :height 130)
                         (set-face-attribute 'fixed-pitch nil :family "JetBrainsMono Nerd Font" :height 0.9)
                         (set-face-attribute 'variable-pitch nil :family "SF Pro" :height 1.1)
                         (set-face-attribute 'mode-line nil
                                             :family (face-attribute 'variable-pitch :family) :height 1.0)
                         (set-face-attribute 'mode-line-active nil
                                             :family (face-attribute 'variable-pitch :family) :height 1.0)
                         (set-face-attribute 'mode-line-inactive nil
                                             :family (face-attribute 'variable-pitch :family) :height 1.0)
                         (set-face-attribute 'tab-bar nil :family (face-attribute 'variable-pitch :family) :height 0.9)
                         ))
  )

(use-package nerd-icons
  :defer t)

(setq fast-but-imprecise-scrolling t)
(setq auto-window-vscroll nil)
(setq scroll-margin 1)
(setq scroll-conservatively 10)
(setq scroll-preserve-screen-position t)

(use-package ultra-scroll
  :defer 1
  :config
  (setq ultra-scroll-throttle-mode-line t)
  (ultra-scroll-mode 1))

(use-package display-line-numbers
  :ensure nil
  :hook ((prog-mode conf-mode text-mode) . display-line-numbers-mode)
  :hook ((org-mode markdown-mode) . (lambda () (display-line-numbers-mode 0)))
  :custom
  (display-line-numbers-type 'visual)
  (display-line-numbers-width 3)
  (display-line-numbers-widen t)
  (display-line-numbers-grow-only t)
  )

;; (setq-default truncate-lines t)
;; (setq truncate-partial-width-windows nil)

(global-visual-line-mode 1)

(defun +trim-menu-bar ()
  "Allow only explicitly defined core menus and an optional Debug menu."
  (let ((allowed-menus '(file edit options buffer tools))
        (lmap (current-local-map)))
    ;; Check if the current buffer has an active local map with a menu-bar
    (when (and lmap (keymapp (lookup-key lmap [menu-bar])))
      (map-keymap
       (lambda (key binding)
         ;; If the mode-specific menu key is not on your allowed list, drop it
         (unless (memq key allowed-menus)
           (define-key lmap (vector 'menu-bar key) nil)))
       (lookup-key lmap [menu-bar])))))

(add-hook 'after-change-major-mode-hook #'+trim-menu-bar)

(setq split-width-threshold 160
      split-height-threshold nil)

(setq window-combination-resize t)
(setq window-resize-pixelwise t)
(setq frame-resize-pixelwise t)
(setq switch-to-buffer-obey-display-actions t)

;; (setq window-divider-default-places t
;;       window-divider-default-bottom-width 1
;;       window-divider-default-right-width 1)
;; (window-divider-mode 1)

(use-package ace-window
  :defer t
  :custom-face
  (aw-leading-char-face
   ((t (:inherit ace-jump-face-foreground :height 2.8))))
  :init
  (global-set-key [remap other-window] #'ace-window)
  :custom
  (aw-scope 'frame)
  (aw-background nil)
  (aw-dispatch-always t)
  :general
  (leader-def
    "wa" 'ace-window))

(use-package popper
  :defer 0.5
  :demand t
  :general
  (leader-def
    "`" 'popper-toggle
    "\\" 'popper-cycle)
  :bind
  ("C-`"  . popper-toggle)
  ("C-\\" . popper-cycle)
  ("C-~"  . popper-toggle-type)
  :custom
  (popper-window-height 0.40)
  (popper-group-function #'popper-group-by-project)
  (popper-reference-buffers
   '("\\*Messages\\*"
     "\\*Warnings\\*"
     "Output\\*$"
     ("\\*Compile-Log\\*" . hide)
     "\\*Async Shell Command\\*$"
     ghostel-compile-view-mode
     "^\\*compile:"
     compilation-mode
     comint-mode
     "^\\*term.*\\*$" term-mode
     "^\\*shell.*\\*$" shell-mode shell-command-mode
     "-eshell\\*$"
     ;; "-ghostel\\*$"
     "\\*Go Test\\*$"
     "\\*Flycheck errors\\*"
     "\\*rake-compilation\\*"
     "\\*rspec-compilation\\*"
     "\\*Org Select\\*"
     help-mode
     lsp-help-mode
     helpful-mode
     "\\*Capture\\*"
     "^CAPTURE-"
     "\\*Org Links\\*"
     "\\*xref\\*"
     "\\*eldoc\\*"
     "\\magit-process:"
     inf-ruby-mode
     sbt-mode
     flutter-mode
     "\\*LSP Dart tests\\*"
     "\\*LSP Dart commands\\*"
     "\\*sdcv"
     "\\*sly-description\\*"
     "\\*Calendar"
     "\\*rust-analyzer"
     "\\*cargo-"
     "\\*rustic-"
     cargo-compilation-mode
     "\\*LSP Error List\\*"
     "\\*Process List\\*"
     ))
  :config
  (popper-mode 1)
  (popper-echo-mode 1)
  )

(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)
(blink-cursor-mode -1)
(save-place-mode 1)
(advice-add 'save-place-find-file-hook :after
            (lambda (&rest _)
              (when buffer-file-name (ignore-errors (recenter)))))

(setq custom-safe-themes t)

(use-package batppuccin
  :custom
  (batppuccin-flat-mode-line t)
  (batppuccin-use-variable-pitch t)
  :config
  (load-theme 'batppuccin-mocha t)
  (batppuccin-with-colors
              (set-face-attribute 'font-lock-variable-name-face nil :foreground bat-text)
              (set-face-attribute 'font-lock-property-use-face nil :foreground bat-text)
              (set-face-attribute 'font-lock-property-name-face nil :foreground bat-text)
              (set-face-attribute 'font-lock-comment-face nil :foreground bat-overlay0)
              (set-face-attribute 'line-number nil :foreground bat-overlay0)
              )
  )

(line-number-mode 1)
(column-number-mode 1)
(setq mode-line-percent-position nil)
(setq mode-line-right-align-edge 'right-fringe) ;; prevent aligning with visual-fill-column-mode
(setq mode-line-collapse-minor-modes '(not flycheck-mode lsp-mode))

(use-package doom-modeline
  :vc (:url "https://github.com/seagle0128/doom-modeline" :rev "057ec6d33bac21276829f667e74c49909e719ddd")
  :custom
  (doom-modeline-bar-width 0)
  (doom-modeline-height 32)
  (doom-modeline-buffer-file-name-style 'buffer)
  (doom-modeline-major-mode-icon nil)
  (doom-modeline-workspace-name nil)
  (doom-modeline-modal t)
  (doom-modeline-vcs-max-length 24)
  (doom-modeline-github-interval (* 15 60))
  (doom-modeline-env-version nil)
  (doom-modeline-percent-position nil)
  (doom-modeline-buffer-encoding 'nondefault)
  (doom-modeline-indent-info t)
  (doom-modeline-check 'simple)
  :config
  ;; show compiling
  (doom-modeline-def-segment compilation
                             (and (bound-and-true-p compilation-in-progress)
                                  (derived-mode-p '(compilation-mode comint-mode))
                                  (propertize "[Compiling] "
                                              'face (doom-modeline-face 'doom-modeline-compilation)
                                              'help-echo "Compiling; mouse-2: Goto Buffer"
                                              'mouse-face 'doom-modeline-highlight
                                              'local-map
                                              (make-mode-line-mouse-map
                                               'mouse-2
                                               #'compilation-goto-in-progress-buffer))))

  :hook
  (after-init . doom-modeline-mode))

(use-package anzu
  :defer 1
  ;; :general
  ;; (:states '(normal)
  ;;          "M-s r" 'anzu-query-replace-regexp
  ;;          "M-s R" 'anzu-query-replace-at-cursor)
  ;; :bind
  ;; (:map isearch-mode-map
  ;;       ("M-s r" . anzu-isearch-query-replace-regexp))
  :config
  (global-anzu-mode 1))

(use-package evil-anzu
  :after (evil anzu))

(use-package hl-todo
  :defer 1
  :custom
  (hl-todo-highlight-punctuation ":")
  :config
  (global-hl-todo-mode 1))

(setq use-short-answers t)
(setq confirm-kill-emacs #'y-or-n-p)

(context-menu-mode 1)

(setq use-file-dialog nil)
(setq use-dialog-box nil)

(setq ring-bell-function #'ignore)

(setq image-animate-loop t)

(setq epg-pinentry-mode 'loopback)

(use-package visual-fill-column
 :custom
 (visual-fill-column-center-text t)
 (visual-fill-column-width 101)
 (visual-fill-column-enable-sensible-window-split t)
 :hook
 ((org-mode markdown-mode) . visual-fill-column-mode))

(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-verbose nil)
  (auto-revert-use-notify t)  ; Use file notifications instead of polling
  (global-auto-revert-non-file-buffers t)
  :config
  (global-auto-revert-mode 1))

(defvar +auto-save-dir
  (expand-file-name "autosave/" user-emacs-directory))

(use-package files
  :ensure nil
  :custom
  (create-lockfiles nil)
  (make-backup-files nil)
  (auto-save-default t)
  (auto-save-include-big-deletions t)
  (auto-save-list-file-prefix +auto-save-dir)
  (auto-save-file-name-transforms
   `(("\\`/[^/]*:\\([^/]*/\\)*\\([^/]*\\)\\'"
      ,(file-name-concat +auto-save-dir "tramp-\\2-") sha1)
     ("\\`/\\([^/]+/\\)*\\([^/]+\\)\\'"
      ,(file-name-concat +auto-save-dir "\\2-") sha1)))

  (confirm-nonexistent-file-or-buffer nil)
  (large-file-warning-threshold nil)
  (delete-by-moving-to-trash t)
  (find-file-visit-truename t)
  (save-some-buffers-default-predicate #'save-some-buffers-root)
  :config
  (make-directory +auto-save-dir t))

(use-package emacs
  :ensure nil
  :init
  (setq uniquify-buffer-name-style 'forward)
  (setq uniquify-after-kill-buffer-p t)
  (setq ffap-machine-p-known 'reject)

  (add-hook 'after-save-hook 'executable-make-buffer-file-executable-if-script-p))

(use-package recentf
  :ensure nil
  :defer .5
  :custom
  (recentf-filename-handlers '(abbreviate-file-name))
  (recentf-max-saved-items 300)
  (recentf-max-menu-items 20)
  (recentf-auto-cleanup 'never)
  (recentf-exclude '("/auto-install/"
                     ".recentf"
                     "/repos/"
                     "/elpa/"
                     "\\.mime-example"
                     "\\.ido.last"
                     "COMMIT_EDITMSG"
                     ".gz"
                     "~$"
                     "/ssh:"
                     "/sudo:"
                     "/scp:"))
  :config
  (quiet! (recentf-mode 1)))

(use-package crux
  :general
  (leader-def
    "fR" 'crux-rename-file-and-buffer
    "fD" 'crux-delete-file-and-buffer))

(use-package dired
  :defer t
  :ensure nil
  :commands dired
  :custom
  (dired-use-ls-dired nil)
  (dired-dwim-target t)
  (dired-vc-rename-file t)
  (dired-auto-revert-buffer t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'top)
  (dired-create-destination-dirs 'ask)
  (dired-listing-switches "-lAh")
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-clean-confirm-killing-deleted-buffers nil)
  )

(use-package dired-x
  :ensure nil
  :hook (dired-mode . dired-omit-mode)
  :config
  (setq dired-omit-verbose nil)
  (setq dired-omit-files
        (concat dired-omit-files
                "\\|^\\.DS_Store\\'"
                "\\|^\\.localized\\'"
                "\\|^\\.project\\(?:ile\\)?\\'"))
  )

(use-package diredfl
  :hook (dired-mode . diredfl-mode))

(setq remember-notes-initial-major-mode 'org-mode)
(setq remember-notes-buffer-name "*scratch*")
(setq initial-buffer-choice 'remember-notes)

(delete-selection-mode 1)
(setq kill-whole-line t)
(setq kill-do-not-save-duplicates t)
(setq save-interprogram-paste-before-kill t)
(setq delete-pair-blink-delay 0.05)

(setq-default electric-indent-chars '(?\n ?\^?))

(use-package electric-pair-mode
  :ensure nil
  :custom
  (electric-pair-inhibit-predicate 'electric-pair-conservative-inhibit)
  (electric-pair-skip-whitespace nil)
  :hook
  (org-mode . (lambda ()
                (setq-local electric-pair-inhibit-predicate
                            `(lambda (c)
                               (if (char-equal c ?<) t (,electric-pair-inhibit-predicate c))))))
  ((prog-mode text-mode conf-mode) . electric-pair-local-mode)
  :preface
  (defun +add-pairs (pairs)
    (setq-local electric-pair-pairs (append electric-pair-pairs pairs))
    (setq-local electric-pair-text-pairs electric-pair-pairs)))

(use-package paren
  :ensure nil
  :defer 1
  :custom
  (show-paren-delay 0.1)
  (show-paren-when-point-inside-paren t)
  (show-paren-when-point-in-periphery t)
  :config
  (show-paren-mode 1))

(use-package rainbow-delimiters
  :hook
  (emacs-lisp-mode . rainbow-delimiters-mode))

(use-package hideshow
  :ensure nil
  :custom
  (hs-show-indicators nil)
  :hook
  ((prog-mode conf-mode text-mode) . hs-minor-mode))

(use-package undo-fu
  :init
  (setq undo-limit (* 512 1024))
  (setq undo-strong-limit (* 8 1024 1024))
  (setq undo-outer-limit (* 64 1024 1024)))

(use-package undo-fu-session
  :custom
  (undo-fu-session-incompatible-files '("\\.gpg$" "/COMMIT_EDITMSG\\'" "/git-rebase-todo\\'"))
  :init
  (undo-fu-session-global-mode 1))

(setq find-program "fd")
(setq frame-title-format
      (list
       '(buffer-file-name "%f" (dired-directory dired-directory "%b"))
       '(:eval
         (let ((project (project-current)))
           (when project
             (format " — %s" (project-name project)))))
       ))

(use-package project
  :defer t
  :ensure nil
  :custom
  (project-switch-commands 'project-dired)
  :general
  (leader-def
    "p" '(:keymap project-prefix-map :wk "project")))

(use-package tab-bar
  :ensure nil
  :defer t
  :commands (tab-bar-mode)
  :preface
  (defun +tab-bar-tab-name-format (tab i)
    (let ((current-p (eq (car tab) 'current-tab)))
      (propertize
       (concat
        (propertize " " 'display '(space :width (8)))
        (alist-get 'name tab)
        (propertize " " 'display '(space :width (8)))
        )
       'face (funcall tab-bar-tab-face-function tab))))
  (defun +tab-bar-suffix ()
    "Add empty space.
This ensures that the last tab's face does not extend to the end
of the tab bar."
    " ")
  :custom
  (tab-bar-close-tab-select 'recent)
  (tab-bar-close-last-tab-choice 'tab-bar-mode-disable)
  (tab-bar-close-button-show nil)
  (tab-bar-auto-width nil)
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-format '(tab-bar-format-tabs #'+tab-bar-suffix))
  (tab-bar-tab-name-format-function #'+tab-bar-tab-name-format)
  (tab-bar-new-tab-choice "*dashboard*")
  )

(use-package tabspaces
  :hook
  (window-setup . tabspaces-mode)
  :custom
  (tabspaces-keymap-prefix nil)
  (tabspaces-use-filtered-buffers-as-default t)
  (tabspaces-default-tab "home")
  (tabspaces-include-buffers '("*dashboard*" "*Messages*"))
  (tabspaces-initialize-project-with-todo nil)
  (tabspaces-session nil)
  :bind
  ([remap project-switch-project] . tabspaces-open-or-create-project-and-workspace)
  :general
  (leader-def
    "TAB" '(:keymap tabspaces-command-map :wk "workspaces"))
  :config
  (tab-bar-mode 1)
  (tab-bar-rename-tab tabspaces-default-tab) ;; Rename intial tab to default tab

  (define-key tabspaces-command-map (kbd "TAB") 'tab-bar-switch-to-tab)
  (define-key tabspaces-command-map (kbd "m") 'tab-move)
  (define-key tabspaces-command-map (kbd "n") 'tab-bar-switch-to-next-tab)
  (define-key tabspaces-command-map (kbd "p") 'tab-bar-switch-to-prev-tab)

  (with-eval-after-load 'consult
    (plist-put consult-source-buffer :hidden t)
    (plist-put consult-source-buffer :default nil)

    (defvar consult-source-workspace
      (list :name     "Workspace Buffers"
            :narrow   ?w
            :history  'buffer-name-history
            :category 'buffer
            :state    #'consult--buffer-state
            :default  t
            :items    (lambda () (consult--buffer-query
                                  :predicate (lambda (x) (and (tabspaces--local-buffer-p x) (not (popper-popup-p x))))
                                  :sort 'visibility
                                  :as #'buffer-name))))
    (add-to-list 'consult-buffer-sources 'consult-source-workspace)
    )
  )

(use-package bookmark-in-project
  :general
  (leader-def
    "kj" 'bookmark-in-project-jump
    "ko" 'bookmark-in-project-jump-other-window
    "kk" 'bookmark-in-project-toggle
    "kD" 'bookmark-in-project-delete-all)
  )

(use-package dashboard
  :custom
  (initial-buffer-choice #'dashboard-open)
  (dashboard-startup-banner (expand-file-name "banner.png" user-emacs-directory))
  (dashboard-image-banner-max-height 450)
  (dashboard-center-content t)
  (dashboard-vertically-center-content t)
  (dashboard-display-icons-p t)
  (dashboard-icon-type 'nerd-icons)
  (dashboard-set-heading-icons t)
  (dashboard-items '((projects . 5)))
  :hook
  (window-setup . #'dashboard-setup-startup-hook)
  )

(setq echo-keystrokes 0.02)
(setq echo-keystrokes-help nil)

(use-package help
  :ensure nil
  :defer t
  :custom
  (help-window-select t)
  :general
  (leader-def
    "h" '(:keymap help-map :wk "help")
    "ha" 'describe-face)
  :bind
  (:map help-mode-map
        ([remap quit-window] . kill-buffer-and-window))
  )

(use-package helpful
  :defer t
  :custom
  (helpful-max-buffers 1)
  :commands (helpful-at-point)
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-command]  . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key]      . helpful-key)
  ([remap describe-symbol]   . helpful-symbol)
  (:map helpful-mode-map
        ([remap quit-window] . kill-buffer-and-window))
  :general
  (leader-def
    "hy" 'helpful-macro)
  )

(use-package hydra
  :defer t)

(use-package vc
  :ensure nil
  :custom
  (vc-follow-symlinks t))

(use-package transient
  :defer t
  :custom
  (transient-default-level 5)
  (transient-display-buffer-action
   '(display-buffer-below-selected
     (dedicated . t)
     (inhibit-same-window . t)))
  (transient-show-during-minibuffer-read t)
  :config
  (keymap-set transient-map "<escape>" 'transient-quit-one)
  (keymap-set transient-map "q" 'transient-quit-one))

(use-package magit
  :defer t
  :preface
  (defun magit-rebase-current-on-origin-develop ()
    "Fetch origin and rebase the current branch onto origin/develop."
    (interactive)
    (let ((branch (magit-get-current-branch)))
      (unless branch
        (user-error "Not on a branch"))
      (magit-run-git "fetch" "origin")
      (magit-run-git "rebase" "origin/develop")))
  :general
  (leader-def
    "gB" 'magit-blame-addition
    "gC" 'magit-clone
    "gD" 'magit-file-delete
    "gf" 'magit-find-file
    "gg" 'magit-status
    "gG" 'dotfiles-magit-status
    "gi" 'magit-init
    "gL" 'magit-log-buffer-file
    "gR" 'magit-rebase-current-on-origin-develop
    )
  :bind
  (:map magit-status-mode-map
              ("<escape>" . keyboard-escape-quit))
  (:map magit-diff-section-map
              ("RET" . magit-diff-visit-worktree-file)
              ("<C-return>" . magit-diff-visit-file))
  :custom
  (magit-diff-refine-hunk t)
  (magit-save-repository-buffers nil)
  (magit-revision-insert-related-refs nil)
  (magit-uniquify-buffer-names nil)
  (magit-display-buffer-function #'magit-display-buffer-fullcolumn-most-v1)
  (magit-bury-buffer-function #'magit-restore-window-configuration)
  (magit-section-initial-visibility-alist '((stashes . hide)
                                            (untracked . show)))
  :config
  (add-to-list 'magit-no-confirm 'stage-all-changes)

  (with-eval-after-load 'magit
    (transient-append-suffix 'magit-rebase "p"
      '("d" "origin/develop" magit-rebase-current-on-origin-develop)))

  (with-eval-after-load 'tabspaces
    (defun +magit-open-project-workspace ()
      (tabspaces-open-or-create-project-and-workspace default-directory))
    (add-hook 'magit-post-clone-hook #'+magit-open-project-workspace))

  :hook
  (magit-process-mode . goto-address-mode))

;;; For dotfiles
(use-package magit
  :defer t
  :ensure nil
  :general
  (leader-def
    "gG" 'dotfiles-magit-status)
  :config
  (setq dotfiles-git-dir (concat "--git-dir=" (expand-file-name "~/.cfg")))
  (setq dotfiles-work-tree (concat "--work-tree=" (expand-file-name "~")))

  (defun dotfiles-magit-status ()
    "Calls `magit-status'on a git bare repo with set appropriate bare-git-dir and bare-work-tree."
    (interactive)
    (require 'magit-git)
    (let ((magit-git-global-arguments (append magit-git-global-arguments (list dotfiles-git-dir dotfiles-work-tree))))
      (call-interactively 'magit-status)))

  (defun +magit-process-environment (env)
    "Add GIT_DIR and GIT_WORK_TREE to ENV when in a special directory.
  https://github.com/magit/magit/issues/460 (@cpitclaudel)."
    (let ((default (file-name-as-directory (expand-file-name default-directory)))
          (home (expand-file-name "~/")))
      (when (string= default home)
        (let ((gitdir (expand-file-name "~/.cfg")))
          (push (format "GIT_WORK_TREE=%s" home) env)
          (push (format "GIT_DIR=%s" gitdir) env))))
    env)

  (advice-add 'magit-process-environment
              :filter-return #'+magit-process-environment)
  )

(use-package git-commit
  :ensure nil
  :after magit
  :hook
  (git-commit-setup . (lambda ()
                        (setq-local fill-column 72)
                        (when (and (bound-and-true-p evil-mode)
                                   (bobp) (eolp))
                          (evil-insert-state))))
  :config
  (setq git-commit-summary-max-length 72)
  (setq git-commit-style-convention-checks '(overlong-summary-line))
  (global-git-commit-mode 1))

(use-package browse-at-remote
  :commands (browse-at-remote)
  :general
  (leader-def
    "gw" 'browse-at-remote)
  :config
  (add-to-list 'browse-at-remote-remote-type-regexps '(:host "^git\\.xspringas\\.com$" :type "gitlab")))

(use-package smerge-mode
  :ensure nil
  :general
  (leader-def
    "gm" 'hydra-smerge/body
    )
  :config
  (defhydra hydra-smerge (:color pink
                                 :hint nil
                                 :pre (smerge-mode 1)
                                 :post (smerge-auto-leave))
    "
                                                                [smerge]
       Move        Keep             Diff              Other        │
    ╭──────────────────────────────────────────────────────────────╯
    │  [_p_] prev    [_u_] upper      [_<_] upper/base    [_C_] Combine
    │  [_k_] ↑       [_l_] lower      [_=_] upper/lower   [_r_] resolve
    │  [_j_] ↓       [_a_] all        [_>_] base/lower    [_R_] remove
    │  [_n_] next    [_b_] base       [_H_] hightlight
    │              _RET_ current    [_E_] ediff         [_q_] quit
    ╰────────────────────────────────────────────────╯
  "
    ("n" (progn (goto-char (point-min)) (smerge-next)))
    ("p" (progn (goto-char (point-max)) (smerge-prev)))
    ("j" (lambda () (interactive) (evil-next-visual-line)))
    ("k" (lambda () (interactive) (evil-previous-visual-line)))
    ("b" smerge-keep-base)
    ("u" smerge-keep-upper)
    ("l" smerge-keep-lower)
    ("a" smerge-keep-all)
    ("RET" smerge-keep-current)
    ("<" smerge-diff-base-upper)
    ("=" smerge-diff-upper-lower)
    (">" smerge-diff-base-lower)
    ("H" smerge-refine)
    ("E" smerge-ediff)
    ("C" smerge-combine-with-next)
    ("r" smerge-resolve)
    ("R" smerge-kill-current)
    ;; Often after calling `smerge-vc-next-conflict', the cursor will land at
    ;; the bottom of the window
    ;; ("n" (progn (smerge-vc-next-conflict) (recenter-top-bottom (/ (window-height) 8))))
    ("q" nil :color blue)
    ("<escape>" nil :color blue)
    )
  :hook
  (find-file . (lambda ()
                 (unless (bound-and-true-p smerge-mode)
                   (save-excursion
                     (goto-char (point-min))
                     (when (re-search-forward "^<<<<<<< " nil t)
                       (smerge-mode 1)
                       ))))))

(setq completions-format 'vertical)
(setq history-delete-duplicates t)
(setq enable-recursive-minibuffers t)
(setq read-file-name-completion-ignore-case t
      read-buffer-completion-ignore-case t)

(minibuffer-depth-indicate-mode 1)
(minibuffer-electric-default-mode 1)

(setq minibuffer-prompt-properties '(read-only t intangible t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

(use-package savehist
  :ensure nil
  :custom
  (history-length 500)
  (savehist-save-minibuffer-history t)
  (savehist-autosave-interval nil)
  (savehist-additional-variables '(kill-ring register-alist search-ring regexp-search-ring comint-input-ring compile-pro--history-alist))
  :hook (after-init . savehist-mode))

(use-package vertico
  :defer t
  :custom
  (read-extended-command-predicate #'command-completion-default-include-p) ;; hide commands that does not work
  (vertico-resize nil)
  (vertico-count 15)
  (vertico-multiform-commands
   '((compile-pro-compile-from-history (vertico-sort-function . nil))))

  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook
  (after-init . vertico-mode)
  (vertico-mode . vertico-multiform-mode)
  (minibuffer-setup . vertico-repeat-save)
  (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package marginalia
  :defer t
  :custom
  (marginalia-align 'right)
  :hook
  (after-init . marginalia-mode))

(use-package consult
  :general
  (leader-def
    "bb" #'consult-buffer
    "bB" #'consult-buffer-other-window
    "fr" #'consult-recent-file
    "iy" #'consult-yank-pop
    "pb" #'consult-project-buffer
    "pr" #'consult-project-recent-file
    "sB" #'consult-line-thing-at-point
    "sb" #'consult-line
    "si" #'consult-imenu
    "sI" #'consult-imenu-multi
    "sj" #'consult-outline
    "sk" #'consult-mark
    "sP" #'consult-ripgrep-in-dir
    "sp" #'consult-ripgrep)
  :bind
  ([remap yank-pop] . consult-yank-pop)
  (:map minibuffer-local-map
        ("M-r" . consult-history))
  :preface
  (defun consult-ripgrep-in-dir ()
    "Search with `rg' for files in DIR selected from prompt"
    (interactive)
    (setq current-prefix-arg '(4))
    (call-interactively 'consult-ripgrep))

  (defun consult-project-recent-file ()
    "Find a recently visited file in the current project."
    (interactive)
    (consult--multi '(consult-source-project-recent-file)
                    :prompt "Project recent file: "
                    :require-match t))
  :init
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (setq consult-narrow-key "<")
  (setq completion-in-region-function
        (lambda (&rest args)
          (apply (if vertico-mode
                     #'consult-completion-in-region
                   #'completion--in-region)
                 args)))
  (consult-customize
   consult-line
   :add-history (seq-some #'thing-at-point '(region symbol)))

  (defalias 'consult-line-thing-at-point 'consult-line)

  (consult-customize
   consult-line-thing-at-point
   :initial (thing-at-point 'symbol))
  )

(use-package consult-dir
  :custom
  (consult-dir-shadow-filenames nil)
  :bind (("C-x C-d" . consult-dir)
         :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)
         )
  )

(use-package embark
  :commands (embark-act embark-dwim)
  :bind
  ([remap describe-bindings] . embark-bindings)
  :config
  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
        (which-key--show-keymap
         (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets) :target))
                   (if (cdr targets) "…" "")))
         (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
               ((and (pred keymapp) km) km)
               (_ (key-binding prefix 'accept-default)))
           keymap)
         nil nil t (lambda (binding)
                     (not (string-suffix-p "-argument" (cdr binding))))))))

  (setq embark-indicators
        '(embark-which-key-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator))

  (defun embark-hide-which-key-indicator (fn &rest args)
    "Hide the which-key indicator immediately when using the completing-read prompter."
    (which-key--hide-popup-ignore-command)
    (let ((embark-indicators
           (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))

  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator)

  :general
  (:keymaps 'minibuffer-local-map
            "C-c C-e" 'embark-export)
  :bind
  ("C-;" . embark-act))

(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package cape
  :after corfu
  :config
  (add-hook 'org-mode-hook
            (defun +corfu-add-cape-elisp-block-h ()
              (add-hook 'completion-at-point-functions #'cape-elisp-block 0 t)))

  (advice-add #'lsp-completion-at-point :around #'cape-wrap-noninterruptible)
  (advice-add #'lsp-completion-at-point :around #'cape-wrap-nonexclusive)
  (advice-add #'comint-completion-at-point :around #'cape-wrap-nonexclusive)
  (advice-add #'pcomplete-completions-at-point :around #'cape-wrap-nonexclusive))

(use-package corfu
  :hook
  ((prog-mode text-mode conf-mode) . corfu-mode)
  ((eshell-mode comint-mode) . corfu-enable-in-shell)
  (minibuffer-setup . corfu-enable-in-minibuffer)
  :preface
  (defun corfu-enable-in-minibuffer ()
    (unless (or (bound-and-true-p vertico--input)
                (memq (current-local-map) '(read-passwd-map)))
      (corfu-mode 1)))

  (defun corfu-enable-in-shell ()
    (setq-local corfu-auto nil)
    (corfu-mode 1))
  :init
  (setq text-mode-ispell-word-completion nil)
  (setq corfu-auto t)
  (setq corfu-auto-delay 0.1)
  (setq corfu-auto-prefix 2)
  (setq corfu-cycle t)
  (setq corfu-count 14)
  (setq corfu-preview-current nil)
  (setq corfu-preselect 'first)
  (setq corfu-on-exact-match 'show)
  :config
  (set-face-attribute 'corfu-default nil :inherit 'default)
  (add-to-list 'completion-category-overrides `(lsp-capf (styles ,@completion-styles)))

  (add-hook 'evil-insert-state-exit-hook #'corfu-quit)

  (defun corfu-move-to-minibuffer ()
    (interactive)
    (pcase completion-in-region--data
      (`(,beg ,end ,table ,pred ,extras)
       (let ((completion-extra-properties extras)
             completion-cycle-threshold completion-cycling)
         (consult-completion-in-region beg end table pred)))))
  (keymap-set corfu-map "M-m" #'corfu-move-to-minibuffer)
  (add-to-list 'corfu-continue-commands #'corfu-move-to-minibuffer)
  )

(use-package corfu-history
  :ensure nil
  :after (savehist corfu)
  :config
  (corfu-history-mode)
  (add-to-list 'savehist-additional-variables 'corfu-history)

  (defun +corfu-combined-sort (candidates)
    "Sort CANDIDATES using both display-sort-function and corfu-sort-function."
    (let ((candidates
           (let ((display-sort-func (corfu--metadata-get 'display-sort-function)))
             (if display-sort-func
                 (funcall display-sort-func candidates)
               candidates))))
      (if corfu-sort-function
          (funcall corfu-sort-function candidates)
        candidates)))

  (setq corfu-sort-override-function #'+corfu-combined-sort))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package yasnippet
  :after corfu
  :config
  (setq yas-use-menu nil)
  (setq yas-verbosity 2)
  (yas-global-mode +1)
  (define-key yas-minor-mode-map [(tab)] nil)
  (define-key yas-minor-mode-map (kbd "TAB") nil)
  (define-key yas-keymap [(tab)] nil)
  (define-key yas-keymap (kbd "TAB") nil)
  (define-key yas-keymap (kbd "C-<return>") (yas-filtered-definition 'yas-next-field-or-maybe-expand))
  )

(use-package yasnippet-capf
  :after (yasnippet cape)
  :config
  (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(use-package orderless
  :init
  (setq completions-detailed t)
  (setq completion-ignore-case t
        completion-pcm-leading-wildcard t
        completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles orderless partial-completion)))
        ))

(use-package org
  :ensure nil
  :defer t
  :init
  (setq org-directory "~/sync-org/") ;; don't know why custom doesn not work
  (setq org-use-fast-todo-selection 'expert)
  (setq org-src-window-setup 'current-window)
  (setq org-src-preserve-indentation t)
  (setq org-src-tab-acts-natively t)
  (setq org-edit-src-content-indentation 0)
  (setq org-fontify-quote-and-verse-blocks t)
  (setq org-fontify-whole-heading-line t)
  ;; (setq org-hide-leading-stars t)
  (setq org-adapt-indentation t)
  (setq org-pretty-entities t)
  (setq org-ellipsis "…")
  (setq org-auto-align-tags nil)
  (setq org-imenu-depth 6)
  (setq org-insert-heading-respect-content t)
  (setq org-priority-faces
        '((?A . error)
          (?B . warning)
          (?C . success)))
  (setq org-use-sub-superscripts '{})
  (setq org-tags-column 0)
  (setq org-startup-indented t)
  (setq org-confirm-babel-evaluate nil)
  (setq org-log-into-drawer t)
  :config
  (require 'org-tempo)
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (shell . t)
     (js . t)))
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
  (add-to-list 'org-structure-template-alist '("sh" . "src shell"))
  (add-to-list 'org-structure-template-alist '("js" . "src js"))

  (add-to-list 'org-modules 'org-habit t)
  :preface
  (defun +org-mode-setup ()
    ;; Resize Org headings
    ;; (dolist (face '((org-document-title . 1.45)
    ;;                 (org-level-1 . 1.35)
    ;;                 (org-level-2 . 1.3)
    ;;                 (org-level-3 . 1.2)
    ;;                 (org-level-4 . 1.1)
    ;;                 (org-level-5 . 1.0)
    ;;                 (org-level-6 . 1.0)
    ;;                 (org-level-7 . 1.0)
    ;;                 (org-level-8 . 1.0)))
    ;;   (set-face-attribute (car face) nil :height (cdr face)))

    ;; Ensure that anything that should be fixed-pitch in Org files appears that way
    (dolist (face '(org-table org-tag org-verbatim org-list-dt org-hide
                              org-date org-formula
                              org-checkbox org-special-keyword))
      (set-face-attribute face nil :inherit 'fixed-pitch))

    (set-face-attribute 'org-block nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
    )

  (defun +evil-org-insert-heading-respect-content ()
    "Insert heading and enable evil insert mode."
    (interactive)
    (org-insert-heading-respect-content)
    (evil-insert-state)
    )

  (defun +evil-org-insert-heading-above ()
    "Insert heading and enable evil insert mode."
    (interactive)
    (org-insert-heading-respect-content)
    (org-metaup)
    (evil-insert-state)
    )
  :hook (org-mode . variable-pitch-mode)
  :hook (org-mode . +org-mode-setup)
  :general
  (:keymaps 'org-mode-map
            "C-S-<return>" '+evil-org-insert-heading-above
            "C-<return>" '+evil-org-insert-heading-respect-content)
  (localleader-def
    :keymaps 'org-mode-map
    "j" 'consult-org-heading
    ;; "h" 'org-toggle-heading
    ;; "i" 'org-toggle-item
    ;; "x" 'org-toggle-checkbox
    ;; "t" 'org-todo
    )
  )


(use-package org-indent
  :ensure nil
  :custom-face (org-indent ((t (:inherit fixed-pitch))))
  :hook
  (org-mode . org-indent-mode))

(use-package org-appear
  :custom
  (org-hide-emphasis-markers t)
  (org-appear-trigger 'manual)
  :hook
  (org-mode . (lambda ()
                (add-hook 'evil-insert-state-entry-hook
                          #'org-appear-manual-start nil t)
                (add-hook 'evil-insert-state-exit-hook
                          #'org-appear-manual-stop nil t)))
  (org-mode . org-appear-mode))

(use-package org-modern
  :hook
  (org-mode . org-modern-mode)
  :custom
  (org-modern-table nil)
  (org-modern-fold-stars
   '(("▶" . "▼") ("▷" . "▽") ("▶" . "▼") ("▷" . "▽") ("▸" . "▾")))
  :config
  (let ((todo-bg (face-foreground 'org-todo nil t))
        (done-bg (face-background 'org-done nil t))
        (fg (face-background 'default nil t)))
    (setq org-modern-todo-faces
          `(("TODO" :foreground ,fg
             :background ,todo-bg
             :height 1.1
             :family (face-attribute 'fixed-pitch :family)
             :box (:line-width (4 . 0)
                               :color ,todo-bg
                               :style flat-button))

            ("DONE" :foreground "white"
             :background ,done-bg
             :height 1.1
             :family (face-attribute 'fixed-pitch :family)
             :box (:line-width (4 . 0)
                               :color ,done-bg
                               :style flat-button)))))
  )

(use-package org-modern-indent
  :vc (:url "https://github.com/jdtsmith/org-modern-indent")
  :hook
  (org-mode . org-modern-indent-mode))

(use-package org-auto-tangle
  :hook (org-mode . org-auto-tangle-mode))

(use-package evil-org
  :after (evil org)
  :hook (org-mode . evil-org-mode))

(use-package eldoc
  :defer t
  :ensure nil
  :custom
  (eldoc-echo-area-use-multiline-p nil))

(use-package treesit
  :ensure nil
  :init
  (setq treesit-enabled-modes t)
  (setq treesit-font-lock-level 4)
  (setq treesit-language-source-alist
        '((c "https://github.com/tree-sitter/tree-sitter-c")
          (css "https://github.com/tree-sitter/tree-sitter-css")
          (dart "https://github.com/UserNobody14/tree-sitter-dart")
          (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
          (elixir "https://github.com/elixir-lang/tree-sitter-elixir")
          (go "https://github.com/tree-sitter/tree-sitter-go")
          (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
          (gowork "https://github.com/omertuc/tree-sitter-go-work")
          (heex "https://github.com/phoenixframework/tree-sitter-heex")
          (html "https://github.com/tree-sitter/tree-sitter-html")
          (java "https://github.com/tree-sitter/tree-sitter-java")
          (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript" "master" "src"))
          (jsdoc "https://github.com/tree-sitter/tree-sitter-jsdoc")
          (json "https://github.com/tree-sitter/tree-sitter-json")
          (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
          (nix "https://github.com/nix-community/tree-sitter-nix")
          (python "https://github.com/tree-sitter/tree-sitter-python")
          (ruby "https://github.com/tree-sitter/tree-sitter-ruby")
          (rust "https://github.com/tree-sitter/tree-sitter-rust")
          (scala "https://github.com/tree-sitter/tree-sitter-scala")
          (templ . ("https://github.com/vrischmann/tree-sitter-templ" "master" "src"))
          (toml "https://github.com/tree-sitter/tree-sitter-toml")
          (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
          (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src"))
          (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml")
          (zig :url "https://github.com/tree-sitter-grammars/tree-sitter-zig")))

;;   (defun treesit-install-all-language-grammers ()
;;     "Build and install the tree-sitter language grammar libraries

;; for all languages configured in `treesit-language-source-alist'."
;;     (interactive)
;;     (dolist (source treesit-language-source-alist)
;;       (unless (treesit-ready-p (car source))
;;         (treesit-install-language-grammar (car source)))))
  )

(setq standard-indent 2)
(setq-default indent-tabs-mode nil) ;; Use only spaces
(setq-default tab-width 2) ;; Tab width 8 is too long
(setq tab-always-indent nil) ;; Hitting TAB behavior
(setq sentence-end-double-space nil) ;; Use single space between sentences
(setq require-final-newline t) ;; Always add final newline
(add-hook 'before-save-hook 'whitespace-cleanup) ;; Delete trailing whitespaces on save

(use-package apheleia
  :commands apheleia-mode
  :config
  (setf (alist-get 'ruby-ts-mode apheleia-mode-alist)
        '(ruby-standard))

  (setf (alist-get 'python-ts-mode apheleia-mode-alist)
        '(ruff))

  (add-to-list 'apheleia-mode-alist '(markdown-mode . prettier-markdown))
  )

(use-package editorconfig
  :defer 1
  :ensure nil
  :config
  (editorconfig-mode 1))

(setq xref-prompt-for-identifier nil)

(use-package lsp-mode
  :commands (lsp lsp-deferred lsp-install-server)
  :preface
  (defun +orderless-dispatch-flex-first (_pattern index _total)
    (and (eq index 0) 'orderless-flex))

  (defun +lsp-mode-setup-completion ()
    (progn
      (fset 'non-greedy-lsp (cape-capf-properties #'lsp-completion-at-point :exclusive 'no))
      (setq-local completion-at-point-functions
                  (list (cape-capf-super #'non-greedy-lsp #'yasnippet-capf))))

    (add-hook 'orderless-style-dispatchers #'+orderless-dispatch-flex-first nil 'local)
    )
  :custom
  (lsp-file-watch-threshold 10000)
  (lsp-keep-workspace-alive nil)
  (lsp-completion-provider :none)
  (lsp-enable-folding nil)
  (lsp-enable-indentation nil)
  (lsp-enable-text-document-color nil)
  (lsp-enable-symbol-highlighting nil)
  (lsp-enable-on-type-formatting nil)
  (lsp-headerline-breadcrumb-enable nil)
  (lsp-signature-auto-activate nil)
  (lsp-signature-render-documentation nil)
  (lsp-auto-execute-action nil)
  (lsp-disabled-clients '(rubocop-ls semgrep-ls ruff))
  (lsp-clients-typescript-prefer-use-project-ts-server t)
  (lsp-typescript-suggest-complete-js-docs nil)
  (lsp-javascript-suggest-complete-js-docs nil)
  (lsp-javascript-implicit-project-config-check-js t)
  (lsp-tailwindcss-add-on-mode t)
  (lsp-tailwindcss-major-modes '())
  (lsp-python-ty-clients-server-command '("ty" "server"))
  (lsp-treemacs-error-list-current-project-only t)
  (lsp-treemacs-error-list-expand-depth 3)
  :hook
  (lsp-completion-mode . +lsp-mode-setup-completion)
  (lsp-managed-mode . (lambda ()
                        (setq-local evil-lookup-func 'lsp-describe-thing-at-point)))
  :config
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]vendor")
  (lsp-register-custom-settings
   '(("gopls.completeUnimported" t t)
     ))

  (add-to-list 'lsp-language-id-configuration '(templ-ts-mode . "templ"))

  (lsp-register-client (make-lsp-client
                      :new-connection (lsp-stdio-connection '("templ" "lsp"))
                      :activation-fn (lsp-activate-on "templ")
                      :server-id 'templls))

  :general
  (leader-def
    "ca" 'lsp-execute-code-action
    "ci" 'lsp-find-implementation
    "co" 'lsp-organize-imports
    "ch" 'lsp-describe-thing-at-point
    "cH" 'lsp-describe-session
    "cl" 'lsp-avy-lens
    "cr" 'lsp-rename
    "cQ" 'lsp-workspace-restart
    "cq" 'lsp-workspace-shutdown)
  )

(use-package consult-lsp
  :general
  (leader-def
    :keymaps 'lsp-mode-map
    "cj" 'consult-lsp-symbols
    "cx" 'consult-lsp-diagnostics))

(use-package dape
  :custom
  (dape-buffer-window-arrangement 'right)
  :config
  (dape-breakpoint-global-mode +1)
  :hook
  (dape-repl-mode . mode-line-invisible-mode)
  :general
  (leader-def
    "dd" #'dape
    "dp" #'dape-pause
    "dc" #'dape-continue
    "dn" #'dape-next
    "dQ" #'dape-restart
    "db" #'dape-breakpoint-toggle
    "dB" #'dape-breakpoint-remove-all
    "dx" #'dape-evaluate-expression
    "dw" #'dape-watch-dwim
    "dD" #'dape-disconnect-quit
    "dq" #'dape-quit)
  )

;; (setq-default left-fringe-width nil
;;               left-margin-width 1
;;               right-fringe-width 0
;;               right-margin-width 1)

(use-package flycheck
  :defer t
  :custom
  (flycheck-checkers '(emacs-lisp emacs-lisp-checkdoc sh-shellcheck))
  (flycheck-idle-change-delay 1.0)
  (flycheck-idle-buffer-switch-delay 0.5)
  (flycheck-display-errors-delay 0.25)
  (flycheck-display-errors-function nil)
  (flycheck-buffer-switch-check-intermediate-buffers t)
  (flycheck-check-syntax-automatically '(save idle-change mode-enabled))
  (flycheck-emacs-lisp-load-path 'inherit)
  (flycheck-indication-mode 'left-margin)
  )

(use-package sideline
  :custom
  (sideline-backends-right '(sideline-flycheck))
  :hook
  (flycheck-mode . sideline-mode))

(use-package sideline-flycheck
  :hook
  (flycheck-mode . sideline-flycheck-setup))

(use-package go-ts-mode
  :ensure nil
  :mode "\\.go\\'"
  :mode ("go\\.mod\\'" . go-mod-ts-mode)
  :custom
  (go-ts-mode-indent-offset 4)
  :preface
  (defun +go-mode-setup ()
    (setq tab-width 4)
    (add-hook 'before-save-hook 'lsp-organize-imports nil t)
    (+add-pairs '((?` . ?`))))
  :hook
  (go-ts-mode . +go-mode-setup)
  (go-ts-mode . apheleia-mode)
  (go-ts-mode . lsp-deferred)
  )

(use-package templ-ts-mode
  :mode "\\.templ\\'"
  :preface
  (defun +templ-ts-mode-setup ()
    (add-hook 'before-save-hook 'lsp-format-buffer nil t))
  :hook
  (templ-ts-mode . +templ-ts-mode-setup)
  (templ-ts-mode . lsp-deferred))

(use-package gotest
  :after go-ts-mode
  :general
  (localleader-def
    :keymaps 'go-ts-mode-map
    "b" '(:ignore t :wk "build")
    "br" 'go-run
    "t" '(:ignore t :wk "test")
    "ta" 'go-test-current-project
    "tb" 'go-test-current-benchmark
    "tf" 'go-test-current-file
    "tl" 'go-test-current-test-cache
    "tt" 'go-test-current-test)
  :custom
  (go-test-verbose t))

(use-package rust-ts-mode
  :mode ("\\.rs\\'" . rust-ts-mode)
  :ensure nil
  :hook
  (rust-ts-mode . apheleia-mode)
  (rust-ts-mode . lsp-deferred)
  (lsp-managed-mode . (lambda () ;; format rust analyzer eldoc
                        (when (derived-mode-p 'rust-mode 'rust-ts-mode)
                          (cl-defmethod lsp-clients-extract-signature-on-hover (contents (_server-id (eql rust-analyzer)))
                            (let* ((value (if lsp-use-plists (plist-get contents :value) (gethash "value" contents)))
                                   (groups (--partition-by (s-blank? it) (s-lines (s-trim value))))
                                   (mod-group (cond ((s-equals? "```rust" (car (-fifth-item groups))) (-third-item groups))
                                                    ((s-equals? "```rust" (car (-third-item groups))) (-first-item groups))
                                                    (t nil)))
                                   (cmt (if (null mod-group) "" (concat " // " (cadr mod-group))))
                                   (sig-group (cond ((s-equals? "```rust" (car (-fifth-item groups))) (-fifth-item groups))
                                                    ((s-equals? "```rust" (car (-third-item groups))) (-third-item groups))
                                                    (t (-first-item groups))))
                                   (sig (->> sig-group
                                             (--drop-while (s-equals? "```rust" it))
                                             (--take-while (not (s-equals? "```" it)))
                                             (--map (s-replace-regexp "//.*" "" it))
                                             (--map (s-trim it))
                                             (s-join " "))))
                              (lsp--render-element (concat "```rust\n" sig cmt "\n```")))))))
  ;; :config
  ;; switch to evil-mode after using Wrap with widget actions
  ;; (advice-add 'lsp--execute-code-action :around
  ;;             (defun +wrap-code-action-insert-mode (orig-fn &rest args)
  ;;               (let* ((first-arg (nth 0 args))
  ;;                      (result (apply orig-fn args))
  ;;                      (action-name (plist-get first-arg :title)))
  ;;                 (when (and (derived-mode-p 'rust-ts-mode)
  ;;                            (bound-and-true-p evil-mode)
  ;;                            (string-match "Generate" action-name))
  ;;                   (evil-insert-state))
  ;;                 result)))
  :general
  (localleader-def
    :keymaps 'rust-ts-mode-map
    "q" 'lsp-rust-analyzer-expand-macro
    "tr" 'lsp-rust-analyzer-related-tests)
  )

(use-package cargo-mode
  :hook
  (rust-ts-mode . cargo-minor-mode)
  :config
  ;;   (defun cargo-mode--start (name command project-root &optional prompt)
  ;;     "Start the `cargo-mode` process with NAME and return the created process.
  ;; Cargo command is COMMAND.
  ;; The command is started from directory PROJECT-ROOT.
  ;; If PROMPT is non-nil, modifies the command."
  ;;     (let* ((path-to-bin (shell-quote-argument (cargo-mode--find-bin)))
  ;;            (base-cmd (concat "cargo" " " command))
  ;;            (cmd (cargo-mode--maybe-add-additional-params base-cmd prompt))
  ;;            (default-directory (or project-root default-directory)))
  ;;       (save-some-buffers (not compilation-ask-about-save)
  ;;                          (lambda ()
  ;;                            (and project-root
  ;;                                 buffer-file-name
  ;;                                 (string-prefix-p project-root (file-truename buffer-file-name)))))
  ;;       (setq cargo-mode--last-command (list name cmd project-root))
  ;;       (compile cmd)))

  (defun cargo-mode-run (&optional prefix)
    "Run the `cargo run` command.
  If PREFIX is non-nil, prompt for additional params."
    (interactive "P")
    (let ((project-root (cargo-mode--project-directory)))
      (cargo-mode--start "execute" "run" project-root prefix)))

  :general
  (localleader-def
    :keymaps 'cargo-minor-mode-map
    "x" 'cargo-mode-execute-task
    "b" '(:ignore t :wk "build")
    "bb" 'cargo-mode-build
    "br" 'cargo-mode-run
    "t" '(:ignore t :wk "test")
    "ta" 'cargo-mode-test
    "tf" 'cargo-mode-test-current-buffer
    "tt" 'cargo-mode-test-current-test
    )
  )

(use-package css-ts-mode
  :mode "\\.css\\'"
  :ensure nil
  :custom
  (css-indent-offset 2)
  :hook
  (css-ts-mode . lsp-deferred)
  (css-ts-mode . apheleia-mode))

(use-package html-ts-mode
  :mode "\\.[px]?html?\\'"
  :ensure nil
  )

;; (use-package emmet-mode
;;   :preface (defvar emmet-mode-keymap (make-sparse-keymap))
;;   :custom
;;   (emmet-indentation 2)
;;   (emmet-indent-after-insert nil)
;;   :config
;;   (add-to-list 'emmet-jsx-major-modes 'jtsx-tsx-mode)
;;   (add-to-list 'emmet-jsx-major-modes 'jtsx-jsx-mode)
;;   :general-config
;;   (:states '(insert)
;;            :keymaps 'emmet-mode-keymap
;;            "<C-return>" 'emmet-expand-line)
;;   (:states '(visual)
;;            :keymaps 'emmet-mode-keymap
;;            "<C-return>" 'emmet-wrap-with-markup)
;;   :hook
;;   ((jtsx-tsx-mode jtsx-jsx-mode) . emmet-mode)
;;   (html-ts-mode . emmet-mode)
;;   (web-mode . emmet-mode))


(add-hook 'tsx-ts-mode-hook
          (lambda ()
            (setq-local show-paren-data-function #'my/tsx-show-paren-data)))

(use-package jtsx
  :mode (("\\.jsx?\\'" . jtsx-jsx-mode)
         ("\\.tsx\\'" . jtsx-tsx-mode)
         ("\\.ts\\'" . jtsx-typescript-mode))
  :commands jtsx-install-treesit-language
  :custom
  (js-indent-level 2)
  (typescript-ts-mode-indent-offset 2)
  (jtsx-enable-jsx-element-tags-auto-sync t)
  (jtsx-indent-statement-block-regarding-standalone-parent t)
  :preface
  (defun +jtsx-evilnc-comment (beg end)
    "Wrapper to make `jtsx-comment-dwim' work with `evil-nerd-commenter'."
    (let ((mark-active t))
      (save-excursion
        (goto-char beg)
        (set-mark (point))
        (goto-char end)
        (jtsx-comment-dwim nil))))

  (defun +jtsx-show-paren-data ()
    "Like `treesit-show-paren-data' but suppress highlight for JSX angle brackets.
Keeps show-paren highlights for (), [], and {}."
    (let ((result (treesit-show-paren-data)))
      (when result
        (let ((here (nth 0 result))
              (there (nth 1 result)))
          (unless (or (memq (char-after here) '(?< ?>))
                      (memq (char-after there) '(?< ?>)))
            result)))))

  (defun +jtsx-mode-setup ()
    (setq-local evilnc-comment-or-uncomment-region-function '+jtsx-evilnc-comment)
    (setq-local show-paren-data-function '+jtsx-show-paren-data)
    (+add-pairs '((?` . ?`)))
    )
  :hook
  ((jtsx-tsx-mode jtsx-jsx-mode jtsx-typescript-mode) . +jtsx-mode-setup)
  ((jtsx-tsx-mode jtsx-jsx-mode jtsx-typescript-mode) . lsp-deferred)
  ((jtsx-tsx-mode jtsx-jsx-mode jtsx-typescript-mode) . apheleia-mode)
  :config
  (defun evilmi-jsx-get-tag ()
    '("jsx"))

  (defun evilmi-jsx-jump (info num)
    (jtsx-jump-jsx-element-tag-dwim))

  (evilmi-load-plugin-rules '(jtsx-tsx-mode jtsx-jsx-mode) '(simple javascript jsx))
  (evilmi-load-plugin-rules '(jtsx-typescript-mode) '(simple javascript html))
  )

;; web-mode for templating files (.erb, .hbs, .vue, mixed-content .html)
(use-package web-mode
  :custom
  ;; (web-mode-attr-indent-offset 2)
  ;; (web-mode-attr-value-indent-offset 2)
  ;; (web-mode-code-indent-offset 2)
  ;; (web-mode-css-indent-offset 2)
  ;; (web-mode-markup-indent-offset 2)
  ;; (web-mode-markup-comment-indent-offset 2)

  ;; (web-mode-auto-close-style 1)
  (web-mode-comment-style 2)
  ;; (web-mode-enable-auto-pairing t)
  (web-mode-enable-html-entities-fontification t)

  :config
  (define-derived-mode erb-mode web-mode
    "Web[erb]")
  (add-to-list 'auto-mode-alist '("\\.erb\\'" . erb-mode))

  (add-to-list 'web-mode-engines-alist '("elixir" . "\\.eex\\'"))
  (add-to-list 'web-mode-engines-alist '("phoenix" . "\\.[lh]eex\\'"))
  :hook
  (web-mode . apheleia-mode)
  )

(use-package scala-ts-mode
  :mode ("\\.scala\\'" . scala-ts-mode)
  :interpreter ("scala" . scala-ts-mode)
  :preface
  (defun +scala-ts-mode-setup ()
    (setq-local lsp-inlay-hint-enable t)

    (add-hook 'before-save-hook 'lsp-format-buffer nil t))
  :hook
  (scala-ts-mode . +scala-ts-mode-setup))

(use-package sbt-mode
  :commands sbt-start sbt-command sbt-do-run sbt-do-test sbt-do-testquick sbt-do-compile sbt-do-clean
  :config
  (substitute-key-definition
   'minibuffer-complete-word
   'self-insert-command
   minibuffer-local-completion-map)
  (setq sbt:program-options '("-Dsbt.supershell=false"))
  :hook
  (sbt-mode . (lambda ()
                (evil-insert-state)))
  :general
  (localleader-def
    :keymaps '(scala-ts-mode-map)
    "b" '(:ignore t :wk "sbt")
    "bb" 'sbt-command
    "bc" 'sbt-do-compile
    "bC" 'sbt-do-clean
    "bp" 'sbt-do-package
    "br" 'sbt-do-run
    "bt" 'sbt-do-test
    "b." 'sbt-run-previous-command

    )
  )

(use-package bloop
  :load-path "~/code/bloop"
  :after scala-ts-mode
  :general
  (localleader-def
    :keymaps '(scala-ts-mode-map)
    "t" '(:ignore t :wk "test")
    "ta" 'bloop-test-project
    "tf" 'bloop-test-class
    "tt" 'bloop-test-method
    ))

(use-package lsp-metals
  :custom
  (lsp-metals-java-home (or (getenv "JAVA_HOME") "/usr/lib/jvm/java-21"))
  (lsp-metals-enable-semantic-highlighting t)
  (lsp-metals-server-args '("-J-Dmetals.icons=unicode"))
  :preface
  (defun +scala-isolate-metals ()
    "Use project-local Metals directory."
    (let ((project-metals (expand-file-name ".metals" (project-root (project-current)))))
      (setenv "METALS_HOME" project-metals)
      (make-directory project-metals t)))
  :hook
  (scala-ts-mode . +scala-isolate-metals)
  (scala-ts-mode . lsp-deferred)
  )

(use-package python-ts-mode
  :ensure nil
  :mode "\\.py\\'"
  :hook
  (python-ts-mode . lsp-deferred)
  (python-ts-mode . apheleia-mode)
  )

(use-package pythontest
  :custom
  (pythontest-test-runner "pytest")
  (pythontest-pytest-command "pytest --tb=short --disable-warnings --color=yes")
  :general
  (localleader-def
    :keymaps 'python-ts-mode-map
    "ta" 'pythontest-test-all
    "tf" 'pythontest-test-file
    "tt" 'pythontest-test-at-point))

;; (use-package auto-virtualenv
;;   :config
;;   (setq auto-virtualenv-verbose t)
;;   (auto-virtualenv-setup))

(use-package ruby-ts-mode
  :mode "\\.rb\\'"
  :ensure nil
  :hook
  (ruby-ts-mode . apheleia-mode)
  (ruby-ts-mode . lsp-deferred))

(use-package inf-ruby
  :hook (compilation-filter . inf-ruby-auto-enter)
  :hook ((ruby-mode ruby-ts-mode) . inf-ruby-minor-mode)
  :init
  (setq inf-ruby-console-environment "development")
  :config
  (evil-set-initial-state 'inf-ruby-mode 'insert)
  :bind
  (:map inf-ruby-mode-map
        ("M-r" . consult-history)))

(use-package ruby-end
  :after (ruby-ts-mode))

(use-package dart-mode
  :mode "\\.dart\\'")

(use-package lsp-dart
  :preface
  (defun +dart-mode-setup ()
    (add-hook 'before-save-hook 'lsp-format-buffer nil t))
  :hook
  (dart-mode . +dart-mode-setup)
  (dart-mode . lsp-deferred)
  :custom
  (lsp-dart-line-length 120)
  (lsp-dart-flutter-fringe-colors nil)
  (lsp-dart-flutter-widget-guides nil)
  (lsp-dart-main-code-lens nil)
  (lsp-dart-test-code-lens nil)
  (lsp-dart-dap-flutter-hot-reload-on-save t)
  :config
  ;; (defun lsp-dart--run-command (command args)
  ;;   "Run COMMAND with ARGS from the project root."
  ;;   (lsp-dart-from-project-root
  ;;    (async-shell-command (format "%s %s" (string-join command " ") args) lsp-dart-commands-buffer-name)))

  ;; workaround for dart not returning completions after "."
  (advice-add 'lsp-completion--looking-back-trigger-characterp :around
              (defun lsp-completion--looking-back-trigger-characterp@fix-trigger-characters (orig-fn trigger-characters)
                (funcall orig-fn
                         (if (and (derived-mode-p '(dart-mode)) (not trigger-characters))
                             ["." "(" "$"]
                           trigger-characters))))

  ;; switch to evil-mode after using Wrap with widget actions
  ;; (advice-add 'lsp--execute-code-action :around
  ;;             (defun +wrap-code-action-insert-mode (orig-fn &rest args)
  ;;               (let* ((first-arg (nth 0 args))
  ;;                      (result (apply orig-fn args))
  ;;                      (action-name (plist-get first-arg :title)))
  ;;                 (when (and (derived-mode-p 'dart-mode)
  ;;                            (bound-and-true-p evil-mode)
  ;;                            (string= "Wrap with widget..." action-name))
  ;;                   (evil-insert-state))
  ;;                 result)))
  )

(use-package flutter
  :preface
  (defun +flutter-hot-reload ()
    "Run `flutter-hot-reload' only if flutter-mode is running."
    (when (and (fboundp 'flutter--running-p) (flutter--running-p))
      (flutter-hot-reload)))

  (defun +flutter-mode-setup ()
    (add-hook 'after-save-hook '+flutter-hot-reload nil t))
  :hook
  (dart-mode . +flutter-mode-setup)
  :general
  (:states '(normal)
           :keymaps '(flutter-mode-map)
           "r" 'flutter-hot-reload
           "R" 'flutter-hot-restart
           "q" 'flutter-quit)
  (localleader-def
    :keymaps '(dart-mode-map flutter-mode-map)
    "f" '(:ignore t :wk "flutter")

    "fg" 'lsp-dart-pub-get
    "fq" 'flutter-quit
    "fr" 'flutter-hot-reload
    "fR" 'flutter-hot-restart
    "ff" 'flutter-run-or-hot-reload

    "ta" 'flutter-test-all
    "tf" 'flutter-test-current-file
    "tt" 'flutter-test-at-point
    )
  )

(use-package feature-mode
  :mode ("/\\.feature\\'" . feature-mode)
  :config
  (require 'org-table))

(use-package lua-ts-mode
  :ensure nil
  :mode "\\.lua\\'")

;;;###autoload
(defun eval-dwim ()
  "Evaluate the current line or selected region."
  (interactive)
  (if (use-region-p)
      (call-interactively 'eval-region)
    (eval-region (line-beginning-position) (line-end-position))))

(use-package elisp-mode
  :ensure nil
  :hook
  (emacs-lisp-mode . apheleia-mode)
  (emacs-lisp-mode . flycheck-mode)
  (emacs-lisp-mode . (lambda () (setq-local evil-lookup-func 'helpful-at-point)))
  )

(use-package elisp-def
  :hook
  (emacs-lisp-mode . elisp-def-mode))

(use-package nix-ts-mode
 :mode "\\.nix\\'")

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :hook
  (markdown-mode . apheleia-mode)
  :custom
  (markdown-command "multimarkdown")
  (markdown-header-scaling t)
  (markdown-fontify-whole-heading-line t)
  (markdown-fontify-code-blocks-natively t)
  (markdown-mouse-follow-link nil)
  :config
  (dolist (face '((markdown-header-face-1 . 1.44)
                  (markdown-header-face-2 . 1.3)
                  (markdown-header-face-3 . 1.2)
                  (markdown-header-face-4 . 1.2)
                  (markdown-header-face-5 . 1.1)
                  (markdown-header-face-6 . 1.0)))
    (set-face-attribute (car face) nil :height (cdr face)))
  )

(use-package markdown-xwidget
  :commands (markdown-xwidget-preview-mode)
  :vc (:url "https://github.com/cfclrk/markdown-xwidget"
       :lisp-dir "."
       :main-file "markdown-xwidget.el"
       :rev :newest)
  :general
  (localleader-def
    :keymaps 'markdown-mode-map
    "x" #'markdown-xwidget-preview-mode)
  :custom
  (markdown-xwidget-github-theme "dark")
  (markdown-xwidget-mermaid-theme "dark")
  (markdown-xwidget-code-block-theme "dark")
  )

(use-package json-ts-mode
  :ensure nil
  :mode "\\.js\\(?:on\\|[hl]int\\(?:rc\\)?\\)\\'"
  :preface
  (defun +json-mode-setup ()
    (add-hook 'before-save-hook 'json-pretty-print-buffer t t))
  :hook
  (json-ts-mode . +json-mode-setup))

(use-package yaml-ts-mode
  :ensure nil
  :mode "\\.ya?ml\\'"
  )

(use-package toml-ts-mode
  :ensure nil
  :mode "\\.toml\\'"
  )

(use-package dockerfile-ts-mode
  :ensure nil
  :mode "[/\\]\\(?:Containerfile\\|Dockerfile\\)\\(?:\\.[^/\\]*\\)?\\'"
  :preface
  (defun +dockerfile-ts-mode-setup ()
    (add-hook 'before-save-hook 'lsp-format-buffer nil t))
  :hook
  (dockerfile-ts-mode . +dockerfile-ts-mode-setup)
  (dockerfile-ts-mode . lsp-deferred))

;; (use-package lsp-sonarlint
;;   :after (go-ts-mode)
;;   :custom
;;   (lsp-sonarlint-auto-download t)
;;   (lsp-sonarlint-enabled-analyzers '("go" "typescript")))

(use-package sh-script
  :ensure nil
  :hook
  (sh-mode . flycheck-mode))

(use-package bazel
  :mode ("\\Tiltfile\\'" . bazel-starlark-mode))

(use-package conf-mode
  :ensure nil
  :defer t
  :mode ("[./]flake8\\'" . conf-mode)
  :mode ("/Pipfile\\'" . conf-mode)
  :mode ("\\.env\\(?:\\..*\\)?\\'" . conf-mode)
  )

(use-package jenkinsfile-mode
  :mode "Jenkinsfile.*\\'")

(use-package terraform-mode
  :mode "\\.tf\\'")

(use-package git-modes
  :defer t
  :mode
  ("\\.dockerignore\\'" . gitignore-mode))

(use-package csv-mode
  :mode "\\.csv\\'"
  :hook
  (csv-mode . csv-align-mode))

(use-package comint
  :defer t
  :ensure nil
  :custom
  (comint-use-prompt-regexp t)
  (comint-prompt-read-only t)
  (comint-buffer-maximum-size 4096)
  :config
  ;; (defun +comint-quit-if-done ()
  ;;   "Quit comint buffer only if the process is finished."
  ;;   (interactive)
  ;;   (let ((proc (get-buffer-process (current-buffer))))
  ;;     (if (or (not proc) (memq (process-status proc) '(exit signal)))
  ;;         (quit-window)
  ;;       (message "Process still running!"))))
  :general-config
  ;; (:states '(normal)
  ;;          :keymaps 'comint-mode-map
  ;;          "q" #'+comint-quit-if-done)
  (:states '(insert)
           :keymaps 'comint-mode-map
           "S-<return>" #'newline
           "C-y" #'yank)
  :hook
  (comint-output-filter-functions . comint-truncate-buffer)
  )

(use-package compile
  :defer t
  :ensure nil
  :preface
  (defun +compilation-buffer-name (compilation-mode)
    "Rename buffer to whatever command was used.
  eg. *compile: python main.py*"
    (format "*compile: %s*" compile-command))

  (defun +project-compilation-buffer-name (compilation-mode)
    "Meant to be used for `compilation-buffer-name-function`.
  Argument COMPILATION-MODE is the name of the major mode used for the
  compilation buffer."
    (concat (+compilation-buffer-name compilation-mode)
            (if (project-current) (concat "<" (project-name (project-current)) ">") "")))
  :init
  (setq compilation-buffer-name-function '+compilation-buffer-name)
  :custom
  (compile-command "make ")
  (compilation-always-kill t)
  (compilation-ask-about-save nil)
  (compilation-scroll-output t)
  (compilation-max-output-line-length nil)
  (project-compilation-buffer-name-function '+project-compilation-buffer-name)
  :config
  (assq-delete-all 'compilation-in-progress mode-line-modes)

  (defun +compile-with-comint (orig-fun command &optional comint)
    "Advice for `compile' to always set COMINT to t."
    (funcall orig-fun command t))
  (advice-add 'compile :around #'+compile-with-comint)

  ;; (defun +compile-finish-read-only (buffer string)
  ;;   (with-current-buffer buffer
  ;;     (setq-local buffer-read-only t)))

  ;; (add-hook 'compilation-finish-functions '+compile-finish-read-only)
  :hook
  (compilation-filter . ansi-color-compilation-filter)
  ;; (shell-command-mode . compilation-shell-minor-mode)
  :general
  (leader-def
    "@" #'compile-region
    "pt" #'project-test-project
    "pg" #'project-configure-project
    "pR" #'project-run-project
    )
  )

(use-package compile-pro
  :load-path "~/code/compile-pro"
  :bind
  ("M-o" . compile-pro-compile-from-history)
  ("M-O" . compile-pro-compile-in-dir)
  :general
  (leader-def
    "!" 'compile-pro-compile
    "pc" 'compile-pro-compile
    )
  )

(defun compile-region (start end)
  "Send region from START to END to `compile'and display the result."
  (interactive "r")
  (unless (region-active-p)
    (user-error "No region"))
  (let ((cmd (string-trim (buffer-substring-no-properties start end))))
    (compile-pro-compile cmd)))

(defmacro define-project-command (name variable docstring)
  "Define a function to run a preconfigured command in project root.
NAME is the function name suffix (e.g., 'test' for project-test-compile).
VARIABLE is the variable name containing the command.
DOCSTRING describes what the command does."
  (let ((func-name (intern (format "project-%s-project" name))))
    `(progn
       ;;;###autoload
       (defun ,func-name ()
         ,(format "Run the preconfigured %s command in project root." docstring)
         (interactive)
         (if-let* ((project (project-current)))
             (let ((default-directory (project-root project))
                   (command (and (boundp ',variable)
                                 ,variable)))
               (if command
                   (compile-pro-compile command)
                 (user-error "No %s command configured" ,docstring)))
           (user-error "No project found"))))))

(define-project-command test project-test-command "test")
(define-project-command run project-run-command "run")
(define-project-command configure project-configure-command "configure")

(use-package fish-completion
  :if (executable-find "fish")
  :custom
  (fish-completion-inhibit-missing-fish-command-warning t)
  :hook
  (minibuffer-setup . (lambda ()
                        (when (memq this-command '(compile compile-pro-compile))
                          (fish-completion-mode 1))))
  (eshell-mode . fish-completion-mode))

(use-package shell
  :defer t
  :ensure nil
  :custom
  (async-shell-command-display-buffer nil)
  (async-shell-command-buffer 'new-buffer)
  (shell-command-switch "-lc")
  (shell-command-prompt-show-cwd t))

;; (use-package shell-command-x
;;   :after shell
;;   :config
;;   (setq shell-command-x-buffer-name-async-format "*shell %p:%a*")
;;   (setq shell-command-x-buffer-name-format "*shell %p:%a*")
;;   (shell-command-x-mode 1))

(use-package ghostel
  :commands (ghostel-run)
  :hook
  (ghostel-mode . (lambda () (setq-local line-spacing 0.3)))
  :custom
  (ghostel-tramp-shell-integration t)
  (ghostel-compile-global-mode-excluded-modes '(grep-mode rg-mode))
  :config
  (defun ghostel-run (program &rest args)
    (interactive "sEnter command: ")
    "Launch PROGRAM in a ghostel buffer named NAME and display it."
    (let* ((project (project-current))
           (project-root (when project (project-root project)))
           (default-directory (or project-root default-directory))
           (buf (get-buffer-create (format "*%s*" program))))
      (apply #'ghostel-exec buf program args)
      (pop-to-buffer buf)))

  ;; (defun pi ()
  ;;   "Run pi-coding-agent in `ghostel'."
  ;;   (interactive)
  ;;   (ghostel-run "pi"))
  :general
  (leader-def
    "os" 'ghostel
    "oS" 'ghostel-new
    "ps" 'ghostel-project
    "pS" 'ghostel-project-list-buffers)
  :hook
  (after-init . ghostel-comint-global-mode)
  (after-init . ghostel-compile-global-mode)
  (eshell-load . ghostel-eshell-visual-command-mode)
  )

(use-package evil-ghostel
  :after (ghostel evil)
  :preface
  (defun evil-ghostel-normal-return ()
    (interactive)
    (evil-insert-state))
  :general-config
  (:states '(normal visual)
           :keymaps 'ghostel-semi-char-mode-map
           "<return>" 'evil-ghostel-normal-return
           "DEL" 'evil-backward-char
           "<backspace>" 'evil-backward-char
           )
  (:states '(insert)
           :keymaps 'evil-ghostel-mode-map
           "C-y" #'ghostel-yank)
  :hook (ghostel-mode . evil-ghostel-mode))

(use-package consult-ghostel
  :after (ghostel)
  :hook (ghostel-mode . consult-ghostel-mode)
  :bind (:map ghostel-semi-char-mode-map
         ("M-r" . consult-ghostel-history))
  ;; :config
  ;; (setf (alist-get 'zsh ghostel-shell-history-commands)
  ;;     "atuin history list --cmd-only --print0 --reverse false")
  )

(use-package popterm
  :bind (([f9]    . popterm-toggle))
  :custom
  (popterm-backend 'ghostel)
  :hook
  (after-init . popterm-global-mode))

(use-package eshell
  :ensure nil
  :commands (eshell eshell-new)
  :general
  (leader-def
    "oE" 'eshell-new
    "oe" 'eshell)
  ;; (:states '(normal visual)
  ;;          :keymaps 'eshell-mode-map
  ;;          "<return>" #'+eshell-reset-cursor-insert)
  (:states '(normal insert visual)
           :keymaps 'eshell-mode-map
           "C-t" #'+shell-interactive-cd)
  (:states '(normal visual insert)
           :keymaps 'eshell-mode-map
           "M-r" #'consult-history)
  (:states '(insert)
           :keymaps 'eshell-mode-map
           "C-y" #'yank)
  :preface
  ;; (defun +eshell-reset-cursor-insert ()
  ;;   "Move to end of buffer and ensure we're at prompt."
  ;;   (interactive)
  ;;   (goto-char (point-max))
  ;;   (when (get-buffer-process (current-buffer))
  ;;     (while (not (looking-back eshell-prompt-regexp (line-beginning-position)))
  ;;       (comint-send-input)))
  ;;   (evil-insert-state))

;;   (defun +eshell-reset-cursor-insert ()
;;     "Move cursor to the prompt when switching to insert mode (if point isn't
;; already there)."
;;     (interactive)
;;     (goto-char (point-max))
;;     (evil-append 1))

  (defun +shell-interactive-cd (dir)
    "Prompt for a directory and cd to it."
    (interactive "Dcd ")
    (let ((inhibit-read-only t))
      (insert (concat "cd " dir)))
    (pcase major-mode
      ('shell-mode (comint-send-input))
      ('eshell-mode (eshell-send-input)))
    )

  (defun eshell-new ()
    "Open a new instance of eshell."
    (interactive)
    (eshell 'N))
  :custom
  (eshell-scroll-to-bottom-on-input 'all)
  (eshell-scroll-to-bottom-on-output 'all)
  (eshell-kill-processes-on-exit t)
  (eshell-hist-ignoredups t)
  (eshell-history-size (* 10 1024))
  (eshell-glob-case-insensitive t)
  (eshell-error-if-no-glob t)
  :hook
  (eshell-mode . goto-address-mode)
  (eshell-mode . electric-pair-local-mode)
  )

(use-package eshell-syntax-highlighting
  :after eshell
  :config
  (eshell-syntax-highlighting-global-mode 1))

(use-package ielm
  :commands (ielm)
  :ensure nil
  :general-config
  (:states '(insert)
           :keymaps 'inferior-emacs-lisp-mode-map
           "C-y" #'yank)
  )

(use-package envrc
  :config
  (envrc-global-mode 1))

(use-package mise
  :hook (after-init . global-mise-mode))

(use-package dir-config
  :custom
  (dir-config-allowed-directories '("~/code"))
  :preface
  (defun project-edit-dir-config ()
    "Open the project's `.dir-config.el' file."
    (interactive)
    (if-let* ((project (project-current))
              (root (project-root project)))
        (find-file (expand-file-name ".dir-config.el" root))
      (user-error "No project found")))
  :general
  (leader-def
    "pi" 'project-edit-dir-config)
  :hook
  (after-init . dir-config-mode))

(use-package diff
  :ensure nil
  :init
  (setq diff-font-lock-prettify t))

(use-package ediff
  :ensure nil
  :init
  (setq ediff-diff-options "-w"
        ediff-split-window-function #'split-window-horizontally
        ediff-window-setup-function #'ediff-setup-windows-plain)
  :config
  (defvar +ediff-saved-wconf nil)
  (defun +ediff-save-wconf-h ()
    (setq +ediff-saved-wconf (current-window-configuration)))

  (defun +ediff-restore-wconf-h ()
    (when (window-configuration-p +ediff-saved-wconf)
      (set-window-configuration +ediff-saved-wconf)))
  :hook
  (ediff-before-setup . +ediff-save-wconf-h)
  ((ediff-quit ediff-suspend) . +ediff-restore-wconf-h)
  )

(use-package grep
  :defer t
  :ensure nil
  :preface
  (defun +evil-grep-change-to-grep-edit-mode ()
    (interactive)
    (grep-change-to-grep-edit-mode)
    (evil-insert-state))

  (defun +evil-grep-edit-save-changes ()
    (interactive)
    (evil-normal-state)
    (grep-edit-save-changes))
  :config
  (setq grep-program "rg"
        grep-template
        "rg --color=never --no-heading --line-number --null -e <R> <D>")

  :general-config
  (:states '(normal)
           :keymaps 'grep-mode-map
           "i" '+evil-grep-change-to-grep-edit-mode
           "C-c C-e" '+evil-grep-change-to-grep-edit-mode)
  (:states '(normal insert)
           :keymaps 'grep-edit-mode-map
           "C-c C-c" '+evil-grep-edit-save-changes)
  )

(use-package rg
  ;; :hook
  ;; (rg-mode . (lambda () (switch-to-buffer (current-buffer))))
  :config
  (add-to-list 'display-buffer-alist
             '("\\*rg\\*"
               nil
               (post-command-select-window . t)))
  :general
  (leader-def
    "sg" 'rg-project)
  )

;; (use-package isearch
;;   :defer t
;;   :ensure nil
;;   :config
;;   (setq lazy-highlight-initial-delay 0)
;;   (setq search-whitespace-regexp ".*?")
;;   (setq search-ring-max 100)
;;   (setq isearch-allow-scroll 'unlimited)
;;   (setq isearch-lazy-count t)
;;   (setq isearch-repeat-on-direction-change t)
;;   (setq isearch-wrap-pause 'no)

;;   (defvar isearch-repeat-map
;;     (let ((map (make-sparse-keymap)))
;;       (define-key map "s" 'isearch-repeat-forward)
;;       (define-key map "r" 'isearch-repeat-backward)
;;       map))
;;   (put 'isearch-repeat-forward  'repeat-map 'isearch-repeat-map)
;;   (put 'isearch-repeat-backward 'repeat-map 'isearch-repeat-map)

;;   (global-set-key (kbd "C-s") 'isearch-forward-regexp)
;;   (global-set-key (kbd "C-r") 'isearch-backward-regexp)

  ;; use selection to search
;; (defun +isearch-default-selected-text
;;     (orig forward &optional regexp op-fun recursive-edit word-p)
;;   (if (use-region-p)
;;       (let ((text (buffer-substring-no-properties
;;                    (region-beginning)
;;                    (region-end)))
;;             (start (region-beginning)))
;;         (deactivate-mark)
;;         (funcall orig forward regexp op-fun recursive-edit word-p)
;;         (while (> (length isearch-string) 0)
;;           (isearch-del-char))
;;         (isearch-process-search-string
;;          (if regexp
;;              (regexp-quote text)
;;            text)
;;          (if regexp
;;              (regexp-quote text)
;;            text))
;;         (goto-char start)
;;         (if forward
;;             (isearch-repeat-forward)
;;           (isearch-repeat-backward)))
;;     (funcall orig forward regexp op-fun recursive-edit word-p)))
;; (advice-add #'isearch-mode :around #'+isearch-default-selected-text)
;;   )

(use-package imenu
  :ensure nil
  :custom
  (imenu-auto-rescan t)
  (imenu-max-item-length 160))

(use-package replace
  :ensure nil
  :config
  (add-hook 'occur-hook (lambda () (select-window (get-buffer-window "*Occur*")))))

(use-package dumb-jump
  :after evil
  :config
  (setq dumb-jump-prefer-searcher 'rg
        xref-history-storage #'xref-window-local-history)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package webjump
  :ensure nil
  :commands (webjump google-search)
  :general
  (leader-def
    "sw" 'google-search
    "sW" 'webjump)
  :config
  (add-to-list 'webjump-sites
               '("Google" . [simple-query
                             "https://www.google.com/"
                             "https://www.google.com/search?q="
                             ""]))

  (defun google-search ()
    "Search Google via webjump."
    (interactive)
    (let ((initial-input
           (when (use-region-p)
             (buffer-substring-no-properties
              (region-beginning)
              (region-end)))))
      (cl-letf (((symbol-function 'webjump-read-string)
                 (lambda (prompt)
                   (read-string (concat prompt ": ") initial-input))))
        (browse-url
         (webjump-url-fix
          (webjump-builtin (cdr (assoc "Google" webjump-sites))
                           "Google"))))))
  )

(use-package link-hint
  :commands (link-hint-open-link)
  :general
  (leader-def
    "oL" 'link-hint-open-link))

(use-package verb
  :after org
  :custom
  (verb-auto-kill-response-buffers t)
  (verb-json-use-mode 'json-ts-mode)
  :config
  (org-babel-do-load-languages 'org-babel-load-languages
                               (append org-babel-load-languages
                                       '((verb     . t))))
  (add-to-list 'org-structure-template-alist '("vb" . "src verb :wrap src ob-verb-response :op send get-body"))
  :general
  (leader-def
   :keymaps 'org-mode-map
   "v" '(:ignore t :wk "verb")
   "vh" 'verb-show-vars
   "vs" 'verb-set-var
   "vu" 'verb-unset-var
   "vv" 'verb-send-request-on-point-other-window-stay))

(use-package jwt
  :commands (jwt-decode jwt-decode-at-point jwt-decode-region))

(defcustom tesseract-output-buffer "*tesseract-ocr*"
  "Buffer name used to display Tesseract OCR output."
  :type 'string)

(defcustom tesseract-default-language "eng"
  "Default language used for Tesseract OCR."
  :type 'string)

;;;###autoload
(defun tesseract (file lang)
  "Run Tesseract OCR on FILE using language LANG and show result in a new buffer."
  (interactive
   (list
    (read-file-name "Select file for OCR: ")
    (read-string "Language (e.g. eng, tha, jpn): " "eng")))
  (let* ((file (expand-file-name file))
         (buffer (get-buffer-create tesseract-output-buffer)))
    (with-current-buffer buffer
      (erase-buffer))
    (call-process "tesseract" nil buffer nil file "stdout" "-l" lang)
    (with-current-buffer buffer
      (goto-char (point-min)))
    (display-buffer buffer)))

;;;###autoload
(defun tesseract-with-default-language (file)
  "Run OCR on FILE using default language (eng)."
  (interactive "fSelect file for OCR: ")
  (tesseract file tesseract-default-language))

(use-package eca
  :hook
  (eca-chat-mode . (lambda ()
                     (setq-local scroll-margin 1)
                     (evil-insert-state)))
  :custom
  (eca-chat-expand-pending-approval-tools nil)
  (eca-chat-window-width 0.45)
  :general
  (leader-def
    "aa" 'eca
    "ak" 'eca-stop
    "af" 'eca-chat-add-filepath-to-user-prompt
    "al" 'eca-chat-inline-prompt
    "aw" 'eca-rewrite
    "ab" 'eca-chat-toggle-window)
  (:states '(normal)
           :keymaps 'eca-chat-mode-map
           "g]" 'eca-chat-next-tab
           "g[" 'eca-chat-previous-tab
           "<tab>" 'eca-chat-toggle-expandable-block)
  ;; (:states '(normal insert)
  ;;          :keymaps 'eca-chat-mode-map
  ;;          "M-RET" 'eca-chat-send-prompt-at-chat)
  (:states '(insert)
           :keymaps 'eca-chat-mode-map
           "C-y" #'yank)
  )

(use-package gptel
  :commands (gptel)
  :general
  (leader-def
    "ag" 'gptel-menu)
  :config
  (setq gptel-default-mode 'org-mode)
  (setq gptel-model 'deepseek-flash)
  (setq gptel-backend
        (gptel-make-deepseek "DeepSeek"
          :stream t
          :key gptel-api-key
          :models '(deepseek-flash
                    )))
  )

(use-package gptel-quick
  :vc (:url "https://github.com/karthink/gptel-quick")
  :general
  (leader-def
    "a?" 'gptel-quick)
  :config
  (setq gptel-quick-timeout 15))
