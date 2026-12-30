;;; init-ui.el--- Custom UI configuration 
;;; -*- lexical-binding: t -*-

;; 安装主题包
(setq modus-themes-mode-line 'nil)

(use-package ef-themes
  :straight t
  :init
  (ef-themes-take-over-modus-themes-mode 1)
  :bind
  (("<f5>" . modus-themes-rotate)
   ("C-<f5>" . modus-themes-select)
   ("C-M-<f5>" . modus-themes-load-random)))

;; 全域启用 Emacs 内建的 prettify-symbols-mode 和 global-hl-line-mode
(global-prettify-symbols-mode 1)
(global-hl-line-mode 1)

(require 'green-phosphor-theme)

;; 安装 gcmh
;; 确保在所有套件都载入完成后，由 gcmh 最后接管垃圾回收
(use-package gcmh
  :ensure t
  :hook (emacs-startup . gcmh-mode)
  :init
  (setq gcmh-idle-delay 'auto
        gcmh-low-cons-threshold (* 16 1024 1024)    ; 闲置待机时的阈值设为 16MB
        gcmh-high-cons-threshold (* 256 1024 1024))) ; 操作期间的保护上限设为 256MB

;; 游标移到符号上时，自动还原显示原始文字（方便编辑，强烈建议开启）
(setq prettify-symbols-unprettify-at-point 'right-edge)

;; 所有程式语言通用的符号
(defun my/setup-common-prettify-symbols ()
  (dolist (pair '(("lambda" . ?λ)
                  ("sqrt"   . ?√)   ; 平方根
                  ("pi"     . ?π)   ; 圆周率
                  ("alpha"  . ?α)
                  ("beta"   . ?β)))
    (push pair prettify-symbols-alist)))

(add-hook 'prog-mode-hook #'my/setup-common-prettify-symbols)

;; 专属于 Common Lisp 的符号
(defun my/setup-lisp-prettify-symbols ()
  ;; 如果在 sly-mrepl-mode 也要吃到上面的通用符号，可一併呼叫
  (my/setup-common-prettify-symbols)
  (dolist (pair '(("defun"			. ?ƒ)
                  ("defmacro"		. ?Ɱ)
				  ("list"			. ?Ŀ)
                  ("nil"			. ?∅)
                  ("apply"        	. ?ᶏ)
                  ("eval"         	. ?Ɛ)
				  ("defparameter"	. ?ƥ)
				  ("defvar"			. ?Ʋ)
				  ("defconstant"	. ?Ƈ)))
    (push pair prettify-symbols-alist)))

(add-hook 'lisp-mode-hook #'my/setup-lisp-prettify-symbols)
(add-hook 'sly-mrepl-mode-hook #'my/setup-lisp-prettify-symbols)

;;; -*- lexical-binding: t -*-
(dolist (pkg '(nerd-icons diff-hl))
  (unless (package-installed-p pkg)
    (package-install pkg)))

(require 'nerd-icons)

(use-package diff-hl
  :hook ((prog-mode . diff-hl-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (diff-hl-flydiff-mode 1))

;;; ----------------------------------------------
;;; Face 设定
;;; ----------------------------------------------
(defun my/fix-mode-line-faces (&rest _args)
  (let ((bg "#1E1E1E")
        (fg-active "#ffffff")
        (fg-inactive "#888888"))
    (dolist (face '(mode-line mode-line-active mode-line-inactive))
      (when (facep face)
        (set-face-attribute face nil
                            :background bg
                            :foreground (if (memq face '(mode-line mode-line-active))
                                            fg-active
                                          fg-inactive)
                            :box nil :overline nil :underline nil :height 1.15)))))

(advice-add 'load-theme :after
            (lambda (&rest _) (run-at-time 0.1 nil #'my/fix-mode-line-faces)))

(my/fix-mode-line-faces)

;;; ----------------------------------------------
;;; 快取变数：避免每次重绘重複计算整份档案与图示
;;; ----------------------------------------------
(defvar-local my/ml-cached-buffer-id nil)
(defvar-local my/ml-cached-file-stats "")
(defvar-local my/ml-cached-diff-hl "")

;; 预先产生静态图示，不每次重绘重建
(defconst my/ml-icon-save-dirty
  (nerd-icons-mdicon "nf-md-content_save" :height 1.0 :v-adjust -0.1 :face '(:foreground "#ff6600")))
(defconst my/ml-icon-save-clean
  (nerd-icons-mdicon "nf-md-content_save" :height 1.0 :v-adjust -0.1 :face '(:foreground "#66ff66")))
(defconst my/ml-icon-clock
  (nerd-icons-faicon "nf-fa-clock_o" :height 1.0 :v-adjust 0 :face '(:foreground "#ff8533")))
(defconst my/ml-icon-git
  (nerd-icons-faicon "nf-fa-git" :height 1.0 :v-adjust 0 :face '(:foreground "#f1502f")))
(defconst my/ml-icon-char
  (nerd-icons-faicon "nf-fa-font" :height 0.95 :v-adjust 0 :face '(:foreground "#ffcc00")))
(defconst my/ml-icon-word
  (nerd-icons-faicon "nf-fa-file_text_o" :height 0.95 :v-adjust 0 :face '(:foreground "#66ff66")))
(defconst my/ml-icon-line
  (nerd-icons-faicon "nf-fa-list_ol" :height 0.95 :v-adjust 0 :face '(:foreground "#66ccff")))

;; 档名与图示（只在切换/开启档案时计算一次）
(defun my/ml-update-buffer-id ()
  (setq my/ml-cached-buffer-id
        (if (buffer-file-name)
            (let* ((filepath (abbreviate-file-name (buffer-file-name)))
                   (components (split-string filepath "/" t))
                   (last-components (last components (min 2 (length components))))
                   (short-path (mapconcat #'identity last-components "/"))
                   (icon (nerd-icons-icon-for-buffer))
                   (styled-path (propertize short-path 'face '(:foreground "#d70751"))))
              (concat icon " " styled-path))
          (format-mode-line "%b"))))

;; 字数统计（只在开启或存档时更新，不再每次移动游标重算整份档案）
(defun my/ml-update-file-stats ()
  (setq my/ml-cached-file-stats
        (if (buffer-file-name)
            (format "%s %d %s %d %s %d"
					my/ml-icon-char (buffer-size)
					my/ml-icon-word (count-words (point-min) (point-max))
					my/ml-icon-line (count-lines (point-min) (point-max)))
          "")))

;; Diff-hl 统计（只在 diff-hl 更新时重算）
(defun my/ml-update-diff-hl (&rest _)
  (setq my/ml-cached-diff-hl
        (if (and (bound-and-true-p diff-hl-mode)
                 buffer-file-name
                 (vc-backend buffer-file-name))
            (let ((added 0) (deleted 0) (changed 0))
              (dolist (ov (overlays-in (point-min) (point-max)))
                (pcase (overlay-get ov 'face)
                  ('diff-hl-insert (setq added (1+ added)))
                  ('diff-hl-delete (setq deleted (1+ deleted)))
                  ('diff-hl-change (setq changed (1+ changed)))))
              (concat my/ml-icon-git " "
                      (if (or (> added 0) (> deleted 0) (> changed 0))
                          (string-trim
                           (concat
                            (when (> added 0)   (format "+%d " added))
                            (when (> deleted 0) (format "-%d " deleted))
                            (when (> changed 0) (format "~%d " changed))))
                        "Clean")))
          "")))

;; 绑定更新时机
(add-hook 'find-file-hook #'my/ml-update-buffer-id)
(add-hook 'find-file-hook #'my/ml-update-file-stats)
(add-hook 'after-save-hook #'my/ml-update-file-stats)
(add-hook 'diff-hl-mode-hook #'my/ml-update-diff-hl)
(advice-add 'diff-hl-update :after #'my/ml-update-diff-hl)

;;; ----------------------------------------------
;;; 储存提示状态（预先建立静态字串，重绘时零记忆体分配）
;;; ----------------------------------------------
(defconst my/ml-str-dirty
  (concat my/ml-icon-save-dirty (propertize " No Save" 'face '(:foreground "#ff6600"))))
(defconst my/ml-str-saved
  (concat my/ml-icon-save-clean (propertize " Saved" 'face '(:foreground "#66ff66"))))
(defconst my/ml-str-clean my/ml-icon-save-clean)

(defvar-local my/save-status-timer nil)
(defvar-local my/save-status-show-text nil)

(defun my/show-saved-status-text ()
  (when (buffer-file-name)
    (when (timerp my/save-status-timer)
      (cancel-timer my/save-status-timer))
    (setq my/save-status-show-text t)
    (let ((buf (current-buffer)))
      (setq my/save-status-timer
            (run-at-time 3 nil
                         (lambda ()
                           (when (buffer-live-p buf)
                             (with-current-buffer buf
                               (setq my/save-status-show-text nil
                                     my/save-status-timer nil))
                             (force-mode-line-update))))))))

(add-hook 'after-save-hook #'my/show-saved-status-text)

(defun my/ml-save-status ()
  (cond ((buffer-modified-p) my/ml-str-dirty)
        (my/save-status-show-text my/ml-str-saved)
        (t my/ml-str-clean)))

;;; ----------------------------------------------
;;; 时间快取（交由 display-time 每分钟更新一次，不在捲动时重算）
;;; ----------------------------------------------
(setq display-time-default-load-average nil)
(setq display-time-format "%H:%M")
(display-time-mode 1)

;;; ----------------------------------------------
;;; 组合原生 mode-line-format
;;; ----------------------------------------------
(setq-default mode-line-end-spaces "")
(setq-default truncate-lines t)

(setq-default mode-line-format
              '("%e"
                " " (:eval (or my/ml-cached-buffer-id (my/ml-update-buffer-id)))
                "  " (:eval (my/ml-save-status))
                "  " mode-name
                "  [" (:propertize "%l:%c" face (:background "#ff0000" :foreground "black")) "]"
                "  %p"
                "  " (:eval my/ml-cached-file-stats)
                "  " (:eval my/ml-icon-clock) " " display-time-string
                "  " (:eval my/ml-cached-diff-hl)))

(add-hook 'after-save-hook #'my/ml-update-buffer-id)

;;; ----------------------------------------------
;;; 交互式主题切换函数
;;; ----------------------------------------------
(defun my/switch-theme ()
  "交互式切换主题"
  (interactive)
  (let* ((other-themes (mapcar #'symbol-name (custom-available-themes)))
         (theme-list other-themes)
         (choice (completing-read "选择主题: " theme-list nil t)))
    ;; 先关闭所有已启用主题
    (mapc #'disable-theme custom-enabled-themes)
	
    (load-theme (intern choice) t)
    (message "已切换至 %s" choice)

    ;; 每次切换主题后自动刷新 mode-line
    (my/fix-mode-line-faces)

    ;; 如果使用 powerline 或 spaceline，刷新它
    (when (fboundp 'powerline-reset)
      (powerline-reset))))

;; 全局快捷键：使用 C-t 快速切换主题
(global-set-key (kbd "C-t") 'my/switch-theme)

(load-theme 'green-phosphor t)

(provide 'init-ui)
