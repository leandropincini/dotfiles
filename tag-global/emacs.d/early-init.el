;;; early-init.el --- settings applied before init.el -*- lexical-binding: t -*-

;; large GC threshold while packages load, moderate value afterwards
(setq gc-cons-threshold (* 100 1024 1024))
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 16 1024 1024))))

;; frame UI, set before the first frame is drawn to avoid flicker
(add-to-list 'default-frame-alist '(undecorated . t))
(add-to-list 'default-frame-alist '(fullscreen . maximized))
(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)

;;; early-init.el ends here
