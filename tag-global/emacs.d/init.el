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

;; set package repo
(setq package-archives nil)
(add-to-list 'package-archives gnu t)
(add-to-list 'package-archives melpa t)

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
  (exec-path-from-shell-initialize))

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

(use-package counsel
  :demand t
  :bind (("M-x" . counsel-M-x)
         ("C-x b" . counsel-ibuffer)
         ("C-x C-f" . counsel-find-file)
         ("C-c i" . counsel-imenu)
         :map minibuffer-local-map
         ("C-r" . 'counsel-minibuffer-history))
  :config
  (setq ivy-initial-inputs-alist nil))

(use-package ivy
  :after counsel
  :diminish ivy-mode
  :bind (("C-s" . swiper)
         ("C-c C-r" . ivy-resume)
         :map ivy-minibuffer-map
         ("C-j" . ivy-next-line)
         ("C-k" . ivy-previous-line)
         :map ivy-switch-buffer-map
         ("C-j" . ivy-next-line)
         ("C-k" . ivy-previous-line)
         :map ivy-reverse-i-search-map
         ("C-k" . ivy-previous-line))
  :init
  (ivy-mode 1)
  :config
  (setq ivy-use-virtual-buffers t
        ivy-wrap t
        ivy-count-format "(%d/%d) "
        enable-recursive-minibuffers t)

  (push '(completion-at-point . ivy--regex-fuzzy) ivy-re-builders-alist)
  (push '(swiper . ivy--regex-ignore-order) ivy-re-builders-alist)
  (push '(counsel-M-x . ivy--regex-ignore-order) ivy-re-builders-alist)

;;  (setf (alist-get 'counsel-projectile-ag ivy-height-alist) 15)
;;  (setf (alist-get 'counsel-projectile-rg ivy-height-alist) 15)
;;  (setf (alist-get 'swiper ivy-height-alist) 15)
;;  (setf (alist-get 'counsel-switch-buffer ivy-height-alist) 7)
  )

(use-package ivy-rich
  :after ivy
  :init
  (setq ivy-rich-path-style 'abbrev)
  ;; (setq ivy-rich-display-transformers-list
  ;;       '(ivy-witch-buffer
  ;;         (:columns ((ivy-rich-switch-buffer-icon (:width 2))
  ;;                    (ivy-rich-candidate (:width 40))
  ;;                    (ivy-rich-switch-buffer-size (:width 7))
  ;;                    (ivy-rich-switch-buffer-indicators (:width 4 :face error :align right))
  ;;                    (ivy-rich-switch-buffer-major-mode (:width 12 :face warning))
  ;;                    (ivy-rich-switch-buffer-project (:width 15 :face sucess))
  ;;                    (ivy-rich-switch-buffer-path (:witdht (lambda (x) (ivy-rich-switch-buffer-shorten-path x (ivy-rich-minibuffer-width 0.3))))))
  ;;                   :predicate (lambda (cand) (if-let ((buffer (get-buffer cand)))
  ;;                                                 (with-current-buffer buffer
  ;;                                                   (not (derived-mode-p 'exwm-mode))))))
  ;;         counsel-find-file
  ;;         (:columns ((ivy-read-file-transformer)
  ;;                    (ivy-rich-counsel-find-file-truename (:face font-lock-doc-face))))
  ;;         counsel-M-x
  ;;         (:columns ((counsel-M-x-transformer (:width 35))
  ;;                    (ivy-rich-counsel-function-docstring (:width 34 :face font-lock-doc-face))))
  ;;         counsel-describe-function
  ;;         (:columns ((counsel-describe-function-transformer (:width 35))
  ;;                    (ivy-rich-counsel-function-docstring (:width 34 :face font-lock-doc-face))))
  ;;         counsel-describe-variable
  ;;         (:columns ((counsel-describe-variable-transformer (:width 35))
  ;;                    (ivy-rich-counsel-variable-docstring (:width 34 :face font-lock-doc-face))))
  ;;         package-install
  ;;         (:columns ((ivy-rich-candidate (:width 25))
  ;;                    (ivy-rich-package-version (:width 12 :face font-lock-comment-face))
  ;;                    (ivy-rich-package-archive-summary (:width 7 :face font-lock-builtin-face))
  ;;                    (ivy-rich-package-install-summary (:width 23 :face font-lock-doc-face))))
  ;;         counsel-projectile-find-file
  ;;         (:columns ((ivy-rich-switch-buffer-icon (:width 2))
  ;;                    (ivy-rich-candidate (:width 30))
  ;;                    (ivy-rich-switch-buffer-size (:width 7))
  ;;                    (ivy-rich-switch-buffer-indicators (:width 4 :face error :align right))
  ;;                    (ivy-rich-switch-buffer-major-mode (:width 12 :face warning))
  ;;                    (ivy-rich-switch-buffer-project (:width 15 :face success))
  ;;                    (ivy-rich-switch-buffer-path (:width (lambda (x) (ivy-rich-switch-buffer-shorten-path x (ivy-rich-minibuffer-width 0.3))))))
  ;;          :predicate (lambda (cand) (get-buffer cand))))))
  :config
  (ivy-rich-mode 1))

(use-package helpful
  :after counsel
  :custom
  (counsel-describe-function-function #'helpful-callable)
  (counsel-describe-variable-function #'helpful-variable)
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-symbol] . helpful-symbol)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-command] . helpful-command)
  ([remap describe-key] . helpful-key))

(use-package projectile
  :pin melpa
  :config
  (projectile-mode)
  (setq projectile-project-search-path '("~/projects/")
        projectile-enable-caching nil)
  :demand t
  :custom ((projectile-completion-system 'ivy))
  :bind-keymap
  ("C-c p" . projectile-command-map))

(use-package counsel-projectile
  :after projectile
  :config
  (counsel-projectile-mode))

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
  :hook (go-mode . smartparens-mode)
  :config
  (require 'smartparens-config)
  (sp-local-pair 'go-mode "{" nil :post-handlers '(("||\n[i]" "RET"))))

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
         (python-mode . rainbow-delimiters-mode)
         (emacs-lisp-mode . rainbow-delimiters-mode)
         (lisp-mode . rainbow-delimiters-mode)))

(use-package rainbow-mode
  :pin gnu
  :diminish
  :hook ((css-mode . rainbow-mode)
         (web-mode . rainbow-mode)))

;; Review
(use-package company
  :bind (("C-c /" . company-complete))
  :hook ((after-init . global-company-mode))
  :config
  (setq company-idle-delay 0.1
        company-show-quick-access t
        company-echo-delay 0
        company-candidates-cache t
        company-tooltip-limit 10
        company-icon-size 20
        company-minimum-prefix-length 2
        company-tooltip-align-annotations t
        company-tooltip-flip-when-above t))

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

(use-package graphql-mode)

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
        (kotlin "https://github.com/fwcd/tree-sitter-kotlin")))

(when (treesit-language-available-p 'java)
  (add-to-list 'major-mode-remap-alist '(java-mode . java-ts-mode)))

(use-package kotlin-ts-mode
  :mode "\\.kts?\\'")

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
         (clojure-mode . lsp-deferred)
         (java-mode . lsp-deferred)
         (java-ts-mode . lsp-deferred)
         (kotlin-ts-mode . lsp-deferred)
         (python-mode . lsp-deferred)
         ;(lsp-mode . lsp-enable-which-key-intergration)
         )
  :commands (lsp lsp-deferred)
  :init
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
  (advice-add #'lsp-rename :after (lambda (&rest _) (projectile-save-project-buffers)))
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

(use-package lsp-ivy
  :after ivy
;;  :ensure nil
  :commands lsp-ivy-workspace-symbol)

(use-package lsp-ui
  :after lsp-mode
  :commands lsp-ui-mode
  :config
  (setq lsp-ui-peek-list-width 60
        lsp-ui-doc-max-width 60
        lsp-ui-doc-enable t
        lsp-ui-peek-fontify 'always
        lsp-ui-sideline-show-code-actions nil))

(use-package yasnippet
  :diminish yas-minor-mode
  :init
  (yas-global-mode 1))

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

(use-package yaml-mode
  :mode (("\\.yml\\'" . yaml-mode)
         ("\\.yaml\\'" . yaml-mode)
         ("/kubectl\\.conf\\'" . yaml-mode)
         ("\\.kube/config\\'" . yaml-mode))
  :config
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

  :bind (:map yaml-mode-map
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

(use-package feature-mode)

(use-package go-mode
  :mode "\\.go\\'"
  :init
  (defun personalized-go-mode-setup ()
    (setq-local whitespace-style '(face tabs tab-mark trailing))
    (setq-local indent-tabs-mode t)
    (setq-local tab-width 4)
    (setq-local standard-indent 4)
    (setq-local tab-stop-list (number-sequence 4 200 4))

    ;; (electric-indent-local-mode 1)
    (setq-local electric-indent-chars (append electric-indent-chars '(?} ?\) ?: ?\;)))
    ;; buffer-local, so other modes do not format through lsp on save
    (add-hook 'before-save-hook #'lsp-format-buffer nil t)
    (add-hook 'before-save-hook #'lsp-organize-imports nil t))
  :hook ((go-mode . personalized-go-mode-setup)))

(use-package gotest
  :after go-mode
  :bind (:map go-mode-map
              ("C-c C-t P" . go-test-current-project)
              ("C-c C-t C-P" . go-test-current-project)
              ("C-c C-t p" . go-test-current-package)
              ("C-c C-t C-p" . go-test-current-package)
              ("C-c C-t f" . go-test-current-file)
              ("C-c C-t C-f" . go-test-current-file)
              ("C-c C-t t" . go-test-current-test)
              ("C-c C-t C-t" . go-test-current-test)))
;; (use-package flycheck-golangci-lint
;;   :hook (go-mode . flycheck-golangci-lint-setup))

(use-package protobuf-mode
  :mode "\\.proto\\'")

(use-package python
  :ensure nil
  :custom
  (python-indent-offset 4)
  :hook
  (python-mode . (lambda ()
                   (setq tab-width 4)
                   (setq python-indent-offset 4)
                   (setq fill-column 88))))

(use-package pyvenv
  :after python
  :config
  (pyvenv-mode 1))

(use-package django-mode
  :commands django-mode
  :hook (python-mode . (lambda ()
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
  :config
  (setq ein:jupyter-default-server-command "jupyter"
        ein:output-area-inlined-images t))

(use-package python-black
  :after python
  :hook (python-mode . python-black-on-save-mode))

(use-package python-isort
  :after python
  :hook ((python-mode . python-isort-on-save-mode)))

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
