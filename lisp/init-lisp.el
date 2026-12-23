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
  ;; 指定你的 Common Lisp 实现，例如使用 SBCL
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

;; 让补全出现在最底部的 Minibuffer
(setq completion-in-region-function
      (lambda (&rest args)
        (apply (if vertico-mode
                   #'consult-completion-in-region
                 #'completion--in-region)
               args)))

;; 移除 SLY 强行挂上去的补全拦截器
(with-eval-after-load 'sly
  (advice-remove 'completion-in-region-function #'sly--completion-in-region-function)
  (setq sly-symbol-completion-mode nil))

(with-eval-after-load 'consult
  (advice-add 'consult-completion-in-region :around
              (lambda (orig-fun start end collection &optional predicate)
                (let* ((ann-fn (plist-get completion-extra-properties :annotation-function))
                       (kind-fn (plist-get completion-extra-properties :company-kind))
                       ;; 判断是否使用 posframe，动态计算实际可用宽度
                       (posframe-active (bound-and-true-p vertico-posframe-mode))
                       (actual-width (if posframe-active
                                         (- (round (* (frame-width) 0.85)) 7)
                                       (- (frame-width) 6)))
                       ;; 限制右侧说明文字（如 SLY 参数签名）最多佔视窗的 45%
                       (max-ann-width (round (* actual-width 0.45)))
                       (new-props (copy-sequence completion-extra-properties)))
                  ;; 透过 :affixation-function 为左侧候选字加上 nerd-icons 图标
                  (when (fboundp 'nerd-icons-codicon)
                    (setq new-props
                          (plist-put new-props :affixation-function
                                     (lambda (cands)
                                       (mapcar
                                        (lambda (cand)
                                          (let* ((kind (when kind-fn (funcall kind-fn cand)))
                                                 (icon (pcase kind
                                                         ((or 'function 'method) (nerd-icons-codicon "nf-cod-symbol_method" :face 'font-lock-function-name-face))
                                                         ((or 'variable 'field)  (nerd-icons-codicon "nf-cod-symbol_variable" :face 'font-lock-variable-name-face))
                                                         ((or 'class 'struct)    (nerd-icons-codicon "nf-cod-symbol_class" :face 'font-lock-type-face))
                                                         ('module                (nerd-icons-codicon "nf-cod-symbol_namespace" :face 'font-lock-constant-face))
                                                         ('keyword               (nerd-icons-codicon "nf-cod-symbol_keyword" :face 'font-lock-keyword-face))
                                                         ('constant              (nerd-icons-codicon "nf-cod-symbol_constant" :face 'font-lock-constant-face))
                                                         ('file                  (nerd-icons-icon-for-file cand))
                                                         ('folder                (nerd-icons-icon-for-dir cand))
                                                         (_                      (nerd-icons-codicon "nf-cod-symbol_misc" :face 'font-lock-comment-face))))
                                                 ;; 组合右侧说明文字（若有）
                                                 (ann-str (when ann-fn
                                                            (when-let ((ann (funcall ann-fn cand)))
                                                              (let* ((raw-ann (string-trim ann))
                                                                     (trimmed (if (> (string-width raw-ann) max-ann-width)
                                                                                  (concat (truncate-string-to-width raw-ann (max 10 (- max-ann-width 1))) "…")
                                                                                raw-ann))
                                                                     (spaces (max 2 (- actual-width (string-width cand) (string-width trimmed)))))
                                                                (concat (make-string spaces ?\s)
                                                                        (propertize trimmed 'face 'marginalia-documentation)))))))
                                            ;; 回传格式：(候选字 前缀图标 后缀说明)
                                            (list cand (concat icon " ") (or ann-str ""))))
                                        cands)))))
                  (let ((completion-extra-properties new-props))
                    (funcall orig-fun start end collection predicate))))))

;; 在 Minibuffer 补全时，按 C-M-& 在 Minibuffer 正上方显示帮助文档，并将光标移过去
(defvar my/minibuffer-doc-win nil
  "记录目前用来显示 Minibuffer 说明文件的视窗")

(defun my/sly-capture-doc-buffer (symbol-name)
  "透过 `sly-eval` 查询 SYMBOL-NAME 的说明，写入专属缓冲区并回传"
  (let ((src-win (minibuffer-selected-window)))
    (when (and (window-live-p src-win)
               (fboundp 'sly-connected-p)
               (sly-connected-p))
      (let* ((pkg (with-current-buffer (window-buffer src-win)
                    (when (fboundp 'sly-current-package)
                      (sly-current-package))))
             (desc (with-current-buffer (window-buffer src-win)
                     (sly-eval
                      `(slynk:describe-symbol ,symbol-name))))
             (out-buf (get-buffer-create "*Minibuffer-Doc*")))
        (when (and desc (not (string-empty-p (string-trim (format "%s" desc)))))
          (with-current-buffer out-buf
            (let ((inhibit-read-only t))
              (erase-buffer)
              (when pkg
                (insert (format "Package: %s\nSymbol: %s\n\n" pkg symbol-name)))
              (insert (if (stringp desc) desc (format "%s" desc)))
              (goto-char (point-min))
              (special-mode)))
          out-buf)))))

(with-eval-after-load 'vertico
  (defvar my/minibuffer-doc-win nil)

  (defun my/minibuffer-show-doc-and-focus ()
	"在 Minibuffer 正上方显示当前选中符号的帮助文档，并移动光标至该视窗"
	(interactive)
	(when (minibufferp)
      (let* ((cand (substring-no-properties (vertico--candidate)))
			 (src-buf (when (window-live-p (minibuffer-selected-window))
						(window-buffer (minibuffer-selected-window))))
			 (sly-p (and src-buf
						 (buffer-live-p src-buf)
						 (with-current-buffer src-buf
                           (and (bound-and-true-p sly-mode)
								(fboundp 'sly-connected-p)
								(sly-connected-p)))))
			 (doc-buf-fn (plist-get completion-extra-properties :company-doc-buffer))
			 (doc-buf (cond
                       ;; SLY 模式且已连线：直接从 slynk 取得说明文字写入专属缓冲区
                       (sly-p
						(my/sly-capture-doc-buffer cand))
                       ;; 其他后端提供的 doc-buffer
                       (doc-buf-fn
						(funcall doc-buf-fn cand))
                       ;; Emacs Lisp 符号
                       ((intern-soft cand)
						(save-window-excursion
                          (describe-symbol (intern-soft cand))
                          (get-buffer "*Help*"))))))
		(if (buffer-live-p doc-buf)
			(progn
              (when (window-live-p my/minibuffer-doc-win)
				(delete-window my/minibuffer-doc-win))
              (setq my/minibuffer-doc-win
					(display-buffer
					 doc-buf
					 '((display-buffer-at-bottom)
                       (window-height . 10)
                       (inhibit-same-window . t))))
              (when (window-live-p my/minibuffer-doc-win)
				(select-window my/minibuffer-doc-win)
				(goto-char (point-min))))
          (message "符号 [%s] 没有可用的帮助文档" cand)))))

  ;; 绑定快捷键 C-M-& 到 Vertico (Minibuffer) 内
  (define-key vertico-map (kbd "C-M-&") #'my/minibuffer-show-doc-and-focus)

  ;; 当 Minibuffer 结束（按 Enter 确认或 C-g 取消）时，自动关闭该文档视窗恢復原本双栏排版
  (add-hook 'minibuffer-exit-hook
            (lambda ()
              (when (window-live-p my/minibuffer-doc-win)
                (delete-window my/minibuffer-doc-win)
                (setq my/minibuffer-doc-win nil)))))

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
          emacs-lisp-mode
          clojure-mode
          clojurescript-mode
          slime-repl-mode
          sly-mrepl-mode
          cider-repl-mode) . enable-paredit-mode)
  :config
  ;; 定义一个辅助函式，只在特定的 REPL buffer 中把 RET 还给原本的模式
  (defun my/paredit-disable-ret-in-repl ()
    (let ((oldmap (cdr (assoc 'paredit-mode minor-mode-map-alist)))
          (newmap (make-sparse-keymap)))
      (set-keymap-parent newmap oldmap)
      (define-key newmap (kbd "RET") nil)
      (make-local-variable 'minor-mode-overriding-map-alist)
      (push `(paredit-mode . ,newmap) minor-mode-overriding-map-alist)))

  ;; 套用到 SLY、CIDER 与 SLIME 的 REPL
  (add-hook 'sly-mrepl-mode-hook #'my/paredit-disable-ret-in-repl)
  (add-hook 'cider-repl-mode-hook #'my/paredit-disable-ret-in-repl)
  (add-hook 'slime-repl-mode-hook #'my/paredit-disable-ret-in-repl))

(provide 'init-lisp)
