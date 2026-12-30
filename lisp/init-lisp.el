;;; init-lisp.el --- setttings for lisp
;;; -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; -----------------------------------------------
;; Common Lisp
;; -----------------------------------------------
(use-package sly
  :ensure t
  :init
  ;; 指定的 Common Lisp 实现，例如使用 SBCL
  (setq inferior-lisp-program "sbcl")
  :config
  ;; 启用 sly-fancy 增强功能
  (sly-setup '(sly-fancy)))

(use-package sly-asdf :after sly)
(use-package sly-quicklisp :after sly)
(use-package sly-macrostep :after sly)

(defun my/common-lisp-pair-behavior ()
  "在 SLY / Common Lisp 下也让光标留在括号内"
  (setq-local electric-pair-inhibit-predicate
              (lambda (char)
                ;; 保留默认判断，但不要因为是 Lisp 就放到括号外
                (electric-pair-default-inhibit char))))

(add-hook 'sly-mode-hook #'my/common-lisp-pair-behavior)
(add-hook 'lisp-mode-hook #'my/common-lisp-pair-behavior)

;; -----------------------------------------------
;; Clojure Lisp
;; -----------------------------------------------
(use-package clojure-mode
  :straight t)

(use-package cider
  :straight t
  :hook (clojure-mode . cider-mode)
  :config
  (setq cider-repl-display-help-banner nil
        cider-allow-jack-in-without-project t
        cider-repl-pop-to-buffer-on-connect t))

(use-package flycheck-clj-kondo
  :straight t
  :after (flycheck clojure-mode))

;; ---------------------------------------------
;; 🔒 防止 clojure-mode 触发任何 lsp/eglot
;; ---------------------------------------------
(with-eval-after-load 'clojure-mode
  (setq-local lsp-enabled-clients nil)
  (remove-hook 'clojure-mode-hook #'lsp)
  (remove-hook 'clojure-mode-hook #'lsp-deferred)
  (remove-hook 'clojure-mode-hook #'eglot-ensure))

(use-package paredit
  :ensure t
  :hook ((lisp-mode
		  slime-repl-mode
          sly-mrepl-mode
          emacs-lisp-mode
          clojure-mode
          clojurescript-mode
          cider-repl-mode) . enable-paredit-mode)
  :config
  ;; 辅助函式: 在 REPL 中保留 paredit 的 RET 换行，并把原本的送出指令移到 M-RET
  (defun my/paredit-move-repl-submit-to-m-ret ()
    (let* ((oldmap (cdr (assoc 'paredit-mode minor-mode-map-alist)))
           (newmap (make-sparse-keymap))
           ;; 取得当前 REPL major-mode 原本绑定在 RET 的送出函式
           (orig-ret-cmd (or (local-key-binding (kbd "RET"))
                             (local-key-binding (kbd "<return>")))))
      (set-keymap-parent newmap oldmap)
      (when orig-ret-cmd
        ;; GUI 环境下的 M-RET
        (define-key newmap (kbd "M-RET") orig-ret-cmd)
        (define-key newmap (kbd "<M-return>") orig-ret-cmd)
        ;; 终端机（Terminal）环境下的 M-RET 通常会被解译为 ESC + RET
        (define-key newmap (kbd "ESC RET") orig-ret-cmd))
      (setq-local minor-mode-overriding-map-alist
                  (cons `(paredit-mode . ,newmap)
                        (assq-delete-all 'paredit-mode minor-mode-overriding-map-alist)))))

  ;; 套用到 SLY、CIDER 与 SLIME 的 REPL
  (add-hook 'sly-mrepl-mode-hook #'my/paredit-move-repl-submit-to-m-ret)
  (add-hook 'cider-repl-mode-hook #'my/paredit-move-repl-submit-to-m-ret)
  (add-hook 'slime-repl-mode-hook #'my/paredit-move-repl-submit-to-m-ret))

(provide 'init-lisp)
