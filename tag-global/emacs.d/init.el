;;; init.el --- emacs configuration -*- lexical-binding: t -*-

;; only runs on emacs >= 29
(let ((minver 29))
  (unless (>= emacs-major-version minver)
    (error "Your Emacs is too old --this configuration requires v%s or higher" minver)))

;; keep Custom output out of this file
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror)

;; run the server if gnu/linux
(when (eq system-type 'gnu/linux)
  (require 'server)
  (unless (server-running-p)
    (server-start)))

;; Fix ANSI colors in shell mode
(add-hook 'shell-mode-hook 'ansi-color-for-comint-mode-on)

;; utils - emacs utils
(defun delete-this-file ()
  "Delete the current file, and kill the buffer."
  (interactive)
  (unless (buffer-file-name)
    (error "No file is currently being edited"))
  (when (yes-or-no-p (format "Really delete '%s'?"
                             (file-name-nondirectory buffer-file-name)))
    (delete-file (buffer-file-name))
    (kill-buffer)))

(defun browse-current-file ()
  "Open the current file as a URL using 'browse-url'."
  (interactive)
  (let ((file-name (buffer-file-name)))
    (if (and (fboundp 'tramp-tramp-file-p)
             (tramp-tramp-file-p file-name))
        (error "Cannot open tramp file")
      (browse-url (concat "file://" file-name)))))
;; end of utils

;; visual-configs - emacs visual configs
;; enable line numbers globally
(global-display-line-numbers-mode t)
(dolist (mode '(term-mode-hook
                shell-mode-hook
                eshell-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

;; smart inference of indentation style
(defun infer-indentation-style ()
  "When our source file uses tabs, we use tabs, if spaces spaces."
  (let ((space-count (how-many "^ " (point-min) (point-max)))
        (tab-count (how-many "^\t" (point-min) (point-max))))
    (if (> space-count tab-count) (setq indent-tabs-mode nil))
    (if (> tab-count space-count) (setq indent-tabs-mode t))))

(add-hook 'prog-mode-hook
  (lambda ()
    (unless (derived-mode-p 'go-mode)
      (infer-indentation-style))))

;; auto (on save) add new eof line
(setq require-final-newline t)


;; packages - load emacs packages
(require 'package)

;; secure gnu repo
(setq gnutls-verify-error t)

;; You can test the tls settings by using the following code snippet:

;;(let ((bad-hosts
;;       (loop for bad
;;             in `("https://wrong.host.badssl.com/"
;;                  "https://self-signed.badssl.com/")
;;             if (condition-case e
;;                    (url-retrieve
;;                     bad (lambda (retrieved) t))
;;                  (error nil))
;;             collect bad)))
;;  (if bad-hosts
;;      (error (format "tls misconfigured; retrieved %s ok"
;;                     bad-hosts))
;;    (url-retrieve "https://badssl.com"
;;                  (lambda (retrieved) t))))

(defvar melpa '("melpa" . "https://melpa.org/packages/"))
(defvar gnu '("gnu" . "https://elpa.gnu.org/packages/"))
;; NonGNU ELPA: only for corfu-terminal, which is not on MELPA
(defvar nongnu '("nongnu" . "https://elpa.nongnu.org/nongnu/"))

;; set package repo
(setq package-archives nil)
(add-to-list 'package-archives gnu t)
(add-to-list 'package-archives nongnu t)
(add-to-list 'package-archives melpa t)

;; startup only activates packages, so package-archive-contents starts empty: read the
;; saved package list instead of downloading it on every start (weekly refresh is below)
(package-read-all-archive-contents)
(unless package-archive-contents
  (package-refresh-contents))

;; the use-package autoload only loads use-package-core; :ensure needs the full library
(require 'use-package)

(setq use-package-always-ensure t)
(setq use-package-always-pin "melpa")

;; GUI Emacs on macOS does not inherit the shell PATH (homebrew, mise shims)
(use-package exec-path-from-shell
  :if (memq window-system '(mac ns))
  :config
  ;; login shell only: ~/.zprofile sets the homebrew and mise shims PATH, and an
  ;; interactive shell (-i) would also run the slower ~/.zshrc
  (setq exec-path-from-shell-arguments '("-l"))
  (exec-path-from-shell-initialize))

;; weekly update of the package list and installed packages; runs once Emacs has been
;; idle for 5 seconds after startup, so opening Emacs is not blocked by the download
(use-package auto-package-update
  :defer t
  :init
  (setq auto-package-update-interval 7
        auto-package-update-delete-old-versions t
        auto-package-update-hide-results t)
  (add-hook 'emacs-startup-hook
            (lambda () (run-with-idle-timer 5 nil #'auto-package-update-maybe))))

(use-package emacs
  :config
  ;; UI related
  (setq inhibit-startup-message t
        ring-bell-function 'ignore
        visible-bell nil)
  (set-fringe-mode 10)
  (blink-cursor-mode -1)
  (column-number-mode t)
  (global-hl-line-mode 1)

  ;; UTF-8 encoding
;;  (setq utf-translate-clj-mode nil)
  (set-language-environment 'utf-8)
;;  (set-keyboard-coding-system 'utf-8-mac)
;;  (setq locale-coding-system 'utf-8)
  (set-default-coding-systems 'utf-8)
;;  (set-terminal-coding-system 'utf-8)
  ;; (unless (eq system-type 'windows-nt)
  ;;   (set-selection-coding-system 'utf-8))
  (prefer-coding-system 'utf-8)
;;  (setq current-language-environment "UTF-8")

  ;; Backup files
  (setq delete-auto-save-files t
        make-backup-files nil
        global-auto-revert-non-file-buffers t
        auto-revert-verbose nil)

  ;; Performance optmizations
;;  (setq load-prefer-newer t) ;; Always load newest byte code
  (setq large-file-warning-threshold (* 100 1024 1024))

  ;; Editor behavior
  (setq use-short-answers t)
;;  (setq shift-select-mode nil) ;; Classic select
  (setq-default indent-tabs-mode nil))

;; auto (on save) clear trailing spaces, only on edited lines
(use-package ws-butler
  :hook ((prog-mode . ws-butler-mode)
         (text-mode . ws-butler-mode)))

(use-package diminish)

(use-package eldoc
  :ensure nil
  :diminish eldoc-mode)

(use-package subword
  :ensure nil
  :diminish subword-mode
  :hook ((clojure-mode . subword-mode)))

;; built in on emacs 30, installed from melpa on emacs 29
(use-package editorconfig
  :diminish editorconfig-mode
  :config
  (editorconfig-mode 1))

;; completion: vertico (minibuffer UI), orderless (matching),
;; marginalia (annotations), consult (search and navigation commands)
(use-package vertico
  :demand t
  :bind (("C-c C-r" . vertico-repeat)
         :map vertico-map
         ("C-j" . vertico-next)
         ("C-k" . vertico-previous))
  :hook ((minibuffer-setup . vertico-repeat-save))
  :config
  (setq vertico-cycle t
        enable-recursive-minibuffers t)
  (vertico-mode 1))

(use-package orderless
  :config
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :config
  (marginalia-mode 1))

(use-package consult
  :bind (("C-x b" . consult-buffer)
         ("C-c i" . consult-imenu)
         ("C-s" . consult-line)
         :map minibuffer-local-map
         ("C-r" . consult-history))
  :init
  ;; recent files show up in consult-buffer
  (recentf-mode 1)
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref))

(use-package helpful
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-symbol] . helpful-symbol)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-command] . helpful-command)
  ([remap describe-key] . helpful-key))

;; built-in project.el on the old projectile prefix and keys
(use-package project
  :ensure nil
  :demand t
  :config
  (setq project-switch-commands #'project-find-file)
  (keymap-global-set "C-c p" project-prefix-map)
  (keymap-set project-prefix-map "b" #'consult-project-buffer)
  ;; "s" is project-shell by default; make it a search prefix like projectile
  (keymap-set project-prefix-map "s" nil)
  (keymap-set project-prefix-map "s r" #'consult-ripgrep)
  (keymap-set project-prefix-map "s g" #'consult-grep)
  ;; "x" is project-execute-extended-command by default; make it a run prefix like projectile
  (keymap-set project-prefix-map "x" nil)
  (keymap-set project-prefix-map "x s" #'project-shell)
  (keymap-set project-prefix-map "x e" #'project-eshell))

(defun lp/save-project-buffers ()
  "Save every modified file buffer of the current project."
  (when-let ((pr (project-current)))
    (let ((root (expand-file-name (project-root pr))))
      (save-some-buffers t (lambda ()
                             (and buffer-file-name
                                  (string-prefix-p root (expand-file-name buffer-file-name))))))))

;; built in on emacs 30, installed from melpa on emacs 29
(use-package which-key
  :init (which-key-mode)
  :diminish which-key-mode
  :config
;;  (which-key-mode)
  (setq which-key-idle-delay 0.2)
  (which-key-add-key-based-replacements
    "C-c C-k" "kubernetes"))

(use-package move-text
  :bind
  (([(meta shift up)] . move-text-up)
   ([(meta shift down)] . move-text-down)))

(use-package magit
  :bind (("C-x g" . magit-status)))

(use-package forge
  :after magit)

(use-package smartparens
  :hook ((go-mode . smartparens-mode)
         (go-ts-mode . smartparens-mode))
  :config
  (require 'smartparens-config)
  (sp-local-pair '(go-mode go-ts-mode) "{" nil :post-handlers '(("||\n[i]" "RET"))))

(use-package paredit
  :hook ((clojure-mode . paredit-mode)
;;         (go-mode . paredit-mode)
         (emacs-lisp-mode . paredit-mode)
         (lisp-interaction-mode . paredit-mode)
         (ielm-mode . paredit-mode)
         (lisp-mode . paredit-mode)
         (eval-expression-minibuffer-setup . paredit-mode)))

(use-package rainbow-delimiters
  :hook ((clojure-mode . rainbow-delimiters-mode)
         (go-mode . rainbow-delimiters-mode)
         (go-ts-mode . rainbow-delimiters-mode)
         (python-base-mode . rainbow-delimiters-mode)
         (emacs-lisp-mode . rainbow-delimiters-mode)
         (lisp-mode . rainbow-delimiters-mode)))

(use-package rainbow-mode
  :pin gnu
  :diminish
  :hook ((css-mode . rainbow-mode)
         (web-mode . rainbow-mode)))

;; in-buffer completion popup; same delay, prefix and size as the old company setup
(use-package corfu
  :bind (("C-c /" . completion-at-point))
  :init
  (setq corfu-auto t
        corfu-auto-delay 0.1
        corfu-auto-prefix 2
        corfu-count 10
        corfu-cycle t)
  (global-corfu-mode 1))

;; corfu draws its popup in a child frame, which terminals only get in Emacs 31;
;; installed only for terminal Emacs or a daemon (it may serve terminal frames)
(use-package corfu-terminal
  :pin nongnu
  :if (and (< emacs-major-version 31)
           (or (daemonp) (not (display-graphic-p))))
  :after corfu
  :config
  ;; corfu-terminal-disable-on-gui (default t) keeps child frames in GUI frames
  (corfu-terminal-mode 1))

(use-package flyspell
  :ensure nil
  :hook ((clojure-mode . flyspell-mode)
         (text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode))
  :config
  (setq ispell-program-name "aspell"
        ispell-extra-args '("--sug-mode=ultra")))

(use-package flycheck
  :hook ((after-init . global-flycheck-mode)))

(use-package graphql-mode
  :defer t)

(use-package clojure-mode
  :hook ((clojure-mode . (lambda () (setq-local fill-column 80))))
  :config
  (setq clojure-indent-style 'align-arguments
        clojure-thread-all-but-last t))

(use-package clojure-mode-extra-font-locking
  :after clojure-mode)

(use-package cider
  :after clojure-mode
  :hook ((cider-mode . eldoc-mode)
         (cider-repl-mode . eldoc-mode)
         (cider-repl-mode . paredit-mode)
         (cider-repl-mode . rainbow-delimiters-mode))
  :config
  (setq nrepl-log-messages t
;;        cider-lein-command "lein"
        cider-repl-display-help-banner nil
;;        cider-ns-refresh-show-logger-buffer t
        cider-show-error-buffer t
;;        cider-font-lock-dynamically nil
;;        cider-eldoc-display-for-symbol-at-point nil
        cider-prompt-for-symbol nil
;;        cider-use-xref nil
        cider-repl-history-file "~/.emacs.d/cider-history"
        cider-repl-wrap-history t)
  (setq cider-test-defining-forms '("deftest" "defspec" "defflow"))
;;  (add-hook 'cider-mode-hook (lambda () (remove-hook 'completion-at-point-functions #'cider-copmlete-at-point)))
  :bind
  (:map clojure-mode-map
        ("C-c c s"   . cider-jack-in)
        ("C-c c n r" . cider-ns-reload-all)
        ("C-c c c"   . comment-region)
        ("C-c c u"   . uncomment-region)
        ("C-c c i"   . indent-region)))

(use-package clj-refactor
  :after clojure-mode
  :hook ((clojure-mode . clj-refactor-mode))
  :init
  (setq cljr-warn-on-eval nil
        cljr-magic-require-namespaces
        '(("s" . "schema.core")
          ("d" . "datomic.api")
          ("m" . "matcher-combinators.matchers")
          ("pp" . "clojure.pprint")))
  :config
  (setq cljr-add-ns-to-blank-clj-files nil
        cljr-eagerly-build-asts-on-startup nil))

;; tree-sitter grammars; install once with M-x treesit-install-language-grammar
(setq treesit-language-source-alist
      '((java "https://github.com/tree-sitter/tree-sitter-java")
        (kotlin "https://github.com/fwcd/tree-sitter-kotlin")
        (go "https://github.com/tree-sitter/tree-sitter-go")
        (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
        (python "https://github.com/tree-sitter/tree-sitter-python")
        (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml")
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")))

;; use the tree-sitter mode only where its grammar is installed; otherwise keep the classic mode
(dolist (m '((java-mode java-ts-mode java)
             (go-mode go-ts-mode go)
             (go-dot-mod-mode go-mod-ts-mode gomod)
             (python-mode python-ts-mode python)
             (yaml-mode yaml-ts-mode yaml)
             (json-mode json-ts-mode json)
             (dockerfile-mode dockerfile-ts-mode dockerfile)))
  (when (treesit-language-available-p (nth 2 m))
    (add-to-list 'major-mode-remap-alist (cons (nth 0 m) (nth 1 m)))))

(use-package kotlin-ts-mode
  :mode "\\.kts?\\'")

;; shortcut: jdtls 1.57 (lsp-java's default download, Feb 2026) predates Java 27, so the
;; reminder keys on that version; when a newer jdtls is installed, check its Java 27
;; support and raise lp/jdtls-without-java27 if it still lacks it
(defvar lp/jdtls-without-java27 "1.57"
  "Newest jdtls version known to lack Java 27 support.")

(defvar lp/jdtls-java27-reminded nil
  "Non-nil once the Java 27 reminder was shown in this session.")

(defun lp/jdtls-installed-version ()
  "Version of the installed jdtls, read from its core plugin jar, or nil."
  (let* ((dir (or (bound-and-true-p lsp-java-server-install-dir)
                  (locate-user-emacs-file ".cache/lsp/eclipse.jdt.ls/")))
         (jar (car (file-expand-wildcards
                    (expand-file-name "plugins/org.eclipse.jdt.ls.core_*.jar" dir)))))
    (when (and jar (string-match "core_\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" jar))
      (match-string 1 jar))))

(defun lp/jdtls-java27-reminder ()
  "Once per session, warn that the installed jdtls cannot handle Java 27."
  (unless lp/jdtls-java27-reminded
    (setq lp/jdtls-java27-reminded t)
    (let ((v (lp/jdtls-installed-version)))
      (when (and v (version<= v lp/jdtls-without-java27))
        (display-warning
         'jdtls
         (format "jdtls %s does not support Java 27: the 'JavaSE-27' runtime is ignored and Java 27 projects may show false errors. Check https://github.com/eclipse-jdtls/eclipse.jdt.ls/releases, then update `lsp-java-jdt-download-url' and run M-x lsp-install-server RET jdtls."
                 v)
         :warning)))))

(add-hook 'java-mode-hook #'lp/jdtls-java27-reminder)
(add-hook 'java-ts-mode-hook #'lp/jdtls-java27-reminder)

(use-package lsp-java
  :after lsp-mode
  :config
  ;; jdtls runs on the LTS JDK; projects compile against the JDK they declare
  ;; JDKs from mise; versions not installed on this machine are skipped
  (let ((jdk (lambda (v) (expand-file-name (concat "~/.local/share/mise/installs/java/temurin-" v)))))
    (when (file-executable-p (concat (funcall jdk "25") "/bin/java"))
      (setq lsp-java-java-path (concat (funcall jdk "25") "/bin/java")))
    (setq lsp-java-configuration-runtimes
          (vconcat
           (seq-filter (lambda (rt) (file-directory-p (plist-get rt :path)))
                       `((:name "JavaSE-17" :path ,(funcall jdk "17"))
                         (:name "JavaSE-25" :path ,(funcall jdk "25") :default t)
                         (:name "JavaSE-27" :path ,(funcall jdk "27")))))))
  (setq lsp-java-references-code-lens-enabled t
        lsp-java-implementations-code-lens-enabled t
        lsp-file-watch-ignored-directories
        '(".idea" ".ensime_cache" ".eunit" "node_modules"
          ".git" ".hg" ".fslckout" "_FOSSIL_"
          ".bzr" "_darcs" ".tox" ".svn" ".stack-work"
          "build")))

(use-package dap-mode
  :after lsp-mode
  ;; :defer
  ;; :custom
  ;; (dap-auto-configure-mode t)
  :config
  (dap-auto-configure-mode)
  (dap-ui-controls-mode 1)
  (require 'dap-java)
  (require 'dap-hydra)
  (require 'dap-dlv-go)
  (require 'dap-python)
  (dap-register-debug-template
   "Go Debug Current File"
   (list :type "go"
         :request "launch"
         :name "Launch File"
         :mode "debug"
         :program "${fileDirname}"
         :buildFlags ""
         :args []
         :env nil))
  (define-prefix-command 'dap-prefix-map)
  (global-set-key (kbd "C-c d") 'dap-prefix-map)
  (define-key dap-prefix-map (kbd "d") 'dap-debug)
  (define-key dap-prefix-map (kbd "C-d") 'dap-debug)
  (define-key dap-prefix-map (kbd "b a") 'dap-breakpoint-add)
  (define-key dap-prefix-map (kbd "C-b a") 'dap-breakpoint-add)
  (define-key dap-prefix-map (kbd "C-b C-a") 'dap-breakpoint-add)
  (define-key dap-prefix-map (kbd "b d") 'dap-breakpoint-delete-all)
  (define-key dap-prefix-map (kbd "C-b d") 'dap-breakpoint-delete-all)
  (define-key dap-prefix-map (kbd "C-b C-d") 'dap-breakpoint-delete-all)
  (define-key dap-prefix-map (kbd "i") 'dap-step-in)
  (define-key dap-prefix-map (kbd "C-i") 'dap-step-in)
  (define-key dap-prefix-map (kbd "o") 'dap-step-out)
  (define-key dap-prefix-map (kbd "C-o") 'dap-step-out)
  (define-key dap-prefix-map (kbd "n") 'dap-next)
  (define-key dap-prefix-map (kbd "C-n") 'dap-next)
  (define-key dap-prefix-map (kbd "c") 'dap-continue)
  (define-key dap-prefix-map (kbd "C-c") 'dap-continue)
  (setq dap-python-debugger 'debugpy)
  :custom
  (dap-dlv-go-delve-path (executable-find "dlv")))

(use-package treemacs
  :defer t
  :config
  (setq treemacs-persist-file (expand-file-name ".cache/treemacs-persist" user-emacs-directory)))

(use-package treemacs-all-the-icons
  :if (display-graphic-p)
  :after treemacs)

(use-package lsp-treemacs
  :after treemacs
  :init
  (setq treemacs-space-between-root-nodes nil)
  :config
  (setq lsp-treemacs-error-list-current-project-only t)
  :bind
  (:map lsp-mode-map
        ("C-c l t e" . lsp-treemacs-error-list)))

(use-package lsp-mode
  :hook ((go-mode . lsp-deferred)
         (go-ts-mode . lsp-deferred)
         (clojure-mode . lsp-deferred)
         (java-mode . lsp-deferred)
         (java-ts-mode . lsp-deferred)
         (kotlin-ts-mode . lsp-deferred)
         (python-base-mode . lsp-deferred)
         (lsp-completion-mode . lp/lsp-mode-setup-completion)
         ;(lsp-mode . lsp-enable-which-key-intergration)
         )
  :commands (lsp lsp-deferred)
  :init
  ;; completion goes through corfu (capf) with orderless matching
  (defun lp/lsp-mode-setup-completion ()
    (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
          '(orderless)))
  (setq lsp-completion-provider :none)
  (setq lsp-enable-indentation nil
        lsp-log-io nil
        lsp-enable-symbol-highlighting nil
        lsp-lens-enable t
        lsp-file-watch-threshold 15000
        lsp-signature-auto-activate nil
        lsp-go-use-gofumpt t)
  :config
  (lsp-register-custom-settings
   '(("gopls.usePlaceholders" t t)
     ("gopls.staticcheck" t t)
     ("gopls.completeUnimported" t t)
     ("gopls.semanticTokens" t t)))
  (setq lsp-enable-file-watchers nil
        lsp-headerline-breadcrumb-enable nil
        ;;        lsp-signature-render-documentation nil
        lsp-semantic-tokens-enable t
        lsp-idle-delay 0.2
        lsp-completion-sort-initial-results t
        lsp-completion-no-cache t
        lsp-completion-use-last-result nil
        lsp-pylsp-plugins-flake8-enabled t)
  (advice-add #'lsp-rename :after (lambda (&rest _) (lp/save-project-buffers)))
  (dolist (m '(clojure-mode
               clojurec-mode
               clojurescript-mode
               clojurex-mode))
    (add-to-list 'lsp-language-id-configuration `(,m . "clojure")))
  ;; JetBrains kotlin-lsp (Homebrew); priority 1 wins over the bundled kotlin-ls,
  ;; whose server is deprecated upstream
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection '("kotlin-lsp" "--stdio"))
    :major-modes '(kotlin-mode kotlin-ts-mode)
    :priority 1
    :server-id 'jb-kotlin-lsp
    ;; IntelliJ-specific status notifications; without handlers lsp-mode warns on each one
    :notification-handlers (lsp-ht ("intellij/workspaceImportStatus" #'ignore)
                                   ("intellij/workspaceImportState" #'ignore)
                                   ("intellij/ready-for-test" #'ignore))))
  :bind
  (:map lsp-mode-map
        ("C-c l f r" . lsp-find-references)
        ("C-c l f d" . lsp-find-definition)
        ("C-c l f i" . lsp-goto-implementation)
        ("C-c l f I" . lsp-find-implementation)
        ("C-c l f u" . pop-tag-mark)))

(use-package consult-lsp
  :commands (consult-lsp-symbols consult-lsp-diagnostics))

(use-package lsp-ui
  :after lsp-mode
  :commands lsp-ui-mode
  :config
  (setq lsp-ui-peek-list-width 60
        lsp-ui-doc-max-width 60
        lsp-ui-doc-enable t
        lsp-ui-peek-fontify 'always
        lsp-ui-sideline-show-code-actions nil))

;; loaded on the first code or text buffer instead of at startup
(use-package yasnippet
  :diminish yas-minor-mode
  :hook ((prog-mode . yas-minor-mode)
         (text-mode . yas-minor-mode))
  :config
  (yas-reload-all))

(use-package markdown-mode
  :mode ("\\.md\\'" . gfm-mode)
  :mode ("\\.markdown\\'" . gfm-mode)
  :config
  (setq markdown-fontify-code-blocks-natively t)
  ;; :preface
  ;; (defun jekyll-insert-image-url ()
  ;;   (interactive)
  ;;   (let* ((files (directory-files "../assets/images"))
  ;;           (selected-file (completing-read "Select image: " files nil t)))
  ;;        (insert (format "![%s](/assets/images/%s)" selected-file selected-file))))
  ;; (defun jekyll-insert-post-url ()
  ;;   (interactive)
  ;;   (let* ((files (remove "." (mapcar #'file-name-sans-extension (directory-files "."))))
  ;;          (selected-file (completing-read "Select article: " files nil t)))
  ;;     (insert (format "{%% post_url %s %%}" selected-file))))
  )

(use-package kubernetes
  :commands (kubernetes-overview)
  :config
  (setq kubernetes-poll-frequency 3600
        kubernetes-redraw-frequency 3600))

;; top level: with the yaml grammar installed, yaml-mode is never loaded
(defun kubernetes-apply-current-file ()
  "Apply the current kubernetes configuration file."
  (interactive)
  (shell-command (format "kubectl apply -f %s"
                         (shell-quote-argument (buffer-file-name)))))

(defun kubernetes-delete-current-file ()
  "Delete the resources defined in current kubernetes configuration file."
  (interactive)
  (when (yes-or-no-p (format "kubectl delete -f %s? " (buffer-file-name)))
    (shell-command (format "kubectl delete -f %s"
                           (shell-quote-argument (buffer-file-name))))))

(use-package yaml-mode
  :mode (("\\.yml\\'" . yaml-mode)
         ("\\.yaml\\'" . yaml-mode)
         ("/kubectl\\.conf\\'" . yaml-mode)
         ("\\.kube/config\\'" . yaml-mode))
  :bind (:map yaml-mode-map
              ("C-c C-k a" . kubernetes-apply-current-file)
              ("C-c C-k d" . kubernetes-delete-current-file)))

(use-package yaml-ts-mode
  :ensure nil
  :bind (:map yaml-ts-mode-map
              ("C-c C-k a" . kubernetes-apply-current-file)
              ("C-c C-k d" . kubernetes-delete-current-file)))

(use-package json-mode
  :mode (("\\.json\\'" . json-mode)
         ("\\.jsonc\\'" . json-mode))
  :hook
  (json-mode . (lambda ()
                 (setq-local js-indent-level 2))))

(add-to-list 'auto-mode-alist '("\\.wsdl\\'" . nxml-mode))

(use-package web-mode
  :mode (("\\.phtml\\'" . web-mode)
         ("\\.tpl\\.php\\'" . web-mode)
         ("\\.[agj]sp\\'" . web-mode)
         ("\\.erbl\\'" . web-mode)
         ("\\.mustache\\'" . web-mode)
         ("\\.djhtml\\'" . web-mode)
         ("\\.html?\\'" . web-mode)
         ("\\.template\\'" . web-mode))
  :config
  (setq web-mode-markup-indent-offset 2
        web-mode-css-indent-offset 2
        web-mode-code-indent-offset 2
        web-mode-enable-auto-pairing t
        web-mode-enable-css-colorization t
        web-mode-enable-current-element-highlight t))

(use-package emmet-mode
  :hook ((web-mode . emmet-mode)
         (css-mode . emmet-mode)))

(use-package dockerfile-mode
  :defer t)

;; Magit-style UI for containers, images, networks and volumes
(use-package docker
  :bind (("C-c D" . docker)))

(use-package feature-mode
  :defer t)

(use-package go-mode
  :mode "\\.go\\'"
  :init
  (defun personalized-go-mode-setup ()
    (setq-local whitespace-style '(face tabs tab-mark trailing))
    (setq-local indent-tabs-mode t)
    (setq-local tab-width 4)
    (setq-local standard-indent 4)
    (setq-local tab-stop-list (number-sequence 4 200 4))
    ;; go-ts-mode indents 8 columns by default: keep one indent level = one tab
    (setq-local go-ts-mode-indent-offset 4)

    ;; (electric-indent-local-mode 1)
    (setq-local electric-indent-chars (append electric-indent-chars '(?} ?\) ?: ?\;)))
    ;; buffer-local, so other modes do not format through lsp on save
    (add-hook 'before-save-hook #'lsp-format-buffer nil t)
    (add-hook 'before-save-hook #'lsp-organize-imports nil t))
  :hook ((go-mode . personalized-go-mode-setup)
         (go-ts-mode . personalized-go-mode-setup)))

(use-package gotest
  :after (:any go-mode go-ts-mode)
  :config
  ;; same keys in go-mode and go-ts-mode, bound whenever each map gets defined
  (defun lp/gotest-bind-keys (km)
    (keymap-set km "C-c C-t P" #'go-test-current-project)
    (keymap-set km "C-c C-t C-P" #'go-test-current-project)
    (keymap-set km "C-c C-t p" #'go-test-current-package)
    (keymap-set km "C-c C-t C-p" #'go-test-current-package)
    (keymap-set km "C-c C-t f" #'go-test-current-file)
    (keymap-set km "C-c C-t C-f" #'go-test-current-file)
    (keymap-set km "C-c C-t t" #'go-test-current-test)
    (keymap-set km "C-c C-t C-t" #'go-test-current-test))
  (with-eval-after-load 'go-mode (lp/gotest-bind-keys go-mode-map))
  (with-eval-after-load 'go-ts-mode (lp/gotest-bind-keys go-ts-mode-map)))
;; (use-package flycheck-golangci-lint
;;   :hook (go-mode . flycheck-golangci-lint-setup))

(use-package protobuf-mode
  :mode "\\.proto\\'")

(use-package python
  :ensure nil
  :custom
  (python-indent-offset 4)
  :hook
  (python-base-mode . (lambda ()
                   (setq tab-width 4)
                   (setq python-indent-offset 4)
                   (setq fill-column 88))))

(use-package pyvenv
  :after python
  :config
  (pyvenv-mode 1))

(use-package django-mode
  :commands django-mode
  :hook (python-base-mode . (lambda ()
                         ;; django-mode derives from python-mode and re-runs this hook
                         (when (and buffer-file-name
                                    (not (derived-mode-p 'django-mode))
                                    (string-match-p "django" buffer-file-name))
                           (django-mode)))))

(use-package djangonaut
  :after django-mode)

(use-package jinja2-mode
  :mode (("\\.jinja\\'" . jinja2-mode)
         ("\\.jinja2\\'" . jinja2-mode)))

(use-package ein
  :defer t
  :config
  (setq ein:jupyter-default-server-command "jupyter"
        ein:output-area-inlined-images t))

(use-package python-black
  :after python
  :hook (python-base-mode . python-black-on-save-mode))

(use-package python-isort
  :after python
  :hook ((python-base-mode . python-isort-on-save-mode)))

(use-package make-mode
  :ensure nil
  :mode (("\\Makefile\\..*" . makefile-mode)))

(use-package terraform-mode
  :mode (("\\.tf\\'" . terraform-mode)))

(use-package org
  :ensure nil
  :bind (("C-c o l" . org-store-link)
         ("C-c o a" . org-agenda)
         ("C-c o c" . org-capture)
         ("C-c o b" . org-switchb))
  :config (setq org-log-done 'time))

;; HTTP requests written as Org headings; C-c C-r in Org buffers
(use-package verb
  :after org
  :config
  (keymap-set org-mode-map "C-c C-r" verb-command-map))

;; default font and size
(when (eq system-type 'gnu/linux)
  (defun lp/set-terminal-font-faces ()
    (set-face-attribute 'default nil
                        :family "Fira Code Retina"
                        :height 120
                        :weight 'normal
                        :width 'normal))
  (defun lp/set-ui-font-faces ()
    (set-face-attribute 'default nil
                        :family "Fira Code Retina"
                        :height 120)
    (set-face-attribute 'fixed-pitch nil
                        :family "Fira Code Retina"
                        :height 120)
    (set-face-attribute 'variable-pitch nil
                        :family "Fira Code Retina"
                        :height 120))
  (if (daemonp)
      (add-hook 'after-make-frame-functions
                (lambda (frame)
                  (with-selected-frame frame
                    (lp/set-ui-font-faces))))
      (lp/set-terminal-font-faces)))

(when (eq system-type 'darwin)
  (set-face-attribute 'default nil
                      :family "JetBrainsMono Nerd Font Mono"
                      :height 210
                      :weight 'regular
                      :width 'regular))

;; (when (eq system-type 'darwin)
;;   (set-face-attribute 'default nil
;;                       :family "IosevkaTerm Nerd Font"
;;                       :height 160
;;                       :weight 'medium)
;;   (setq-default line-spacing 3))

;; (when (eq system-type 'darwin)
;;   (set-face-attribute 'default nil
;;                       :family "FiraCode Nerd Font Mono"
;;                       :height 140
;;                       :weight 'Regular
;;                       :width 'Regular))

;; (use-package catppuccin-theme
;;   :if window-system
;;   :config
;;   (load-theme 'catppuccin :no-confirm)
;;   (setq catppuccin-flavor 'macchiato))

;; (use-package dracula-theme
;;   :if window-system
;;   :config
;;   (load-theme 'dracula t))

;; (use-package modus-themes
;;   :config
;;   (load-theme 'modus-vivendi t))

;; (use-package gruvbox-theme
;;   :config
;;   (load-theme 'gruvbox-dark-soft t))

(use-package solarized-theme
  :config
  (load-theme 'solarized-dark t))

;; end of packages - load emacs packages
;;; init.el ends here
