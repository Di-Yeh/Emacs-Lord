;;; init.el --- main config

(add-to-list 'load-path
			 (expand-file-name (concat user-emacs-directory "lisp")))

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

;; 啟動期間暫時設為 256MB 加速開啟
(setq gc-cons-threshold (* 256 1024 1024))

;; 载入配置
(require 'init-start)
(require 'init-const)
(require 'init-elpa)
(require 'init-package)
(require 'init-lisp)

(require 'init-dashboard)
(require 'init-ui)

(require 'init-keymap)

(require 'rainbow-identifiers)
(add-hook 'prog-mode-hook 'rainbow-identifiers-mode)

;; 字体设置
(defun my/setup-fonts (&optional frame)
  (with-selected-frame (or frame (selected-frame))
    (when (display-graphic-p)
      ;; 主要字体 Maple Mono NF CN
      (when (find-font (font-spec :name "Maple Mono NF CN"))
		(set-face-attribute 'default nil
							:family "Maple Mono NF CN"
							:weight 'bold
							;; :slant 'italic
							:height 120))

	  (let ((emoji-font (cond ((eq system-type 'windows-nt) "Segoe UI Emoji")
                              ((eq system-type 'gnu/linux) "Noto Color Emoji")
                              ((eq system-type 'darwin) "Apple Color Emoji"))))
        (when (find-font (font-spec :name emoji-font))
          (set-fontset-font t 'emoji emoji-font nil 'prepend)))

      ;; 特殊符号字体 JuliaMono
      (when (find-font (font-spec :name "JuliaMono"))
		(set-fontset-font t 'unicode
						  (font-spec :family "JuliaMono"
									 :weight 'bold
									 :height 120)
						  nil 'append)))))

(if (daemonp)
    (add-hook 'after-make-frame-functions #'my/setup-fonts)
  (add-hook 'after-init-hook #'my/setup-fonts))

;; 显示相对行号
(use-package emacs
  :ensure t
  :config 
  (setq display-line-numbers-type 'relative) 
  (global-display-line-numbers-mode t))

;; 设置当前 Frame 透明度
(set-frame-parameter (selected-frame) 'alpha '(95 . 85))

;; 默认新建 Frame 也应用
(add-to-list 'default-frame-alist '(alpha . (95 . 85)))

(when (file-exists-p custom-file)
  (load-file custom-file))

