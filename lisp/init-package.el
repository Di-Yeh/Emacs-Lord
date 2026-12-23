;;; init-package.el --- setttings for packages
;;; -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package restart-emacs)
(setq straight-vc-git-default-clone-depth 1)

(use-package drag-stuff
  :ensure t
  :config
  (drag-stuff-global-mode 1)
  :bind (("M-+" . drag-stuff-up)
         ("C-M-+" . drag-stuff-down)))

;; 使用 Vertico
(use-package vertico
  :straight t
  :init
  (vertico-mode 1)
  :custom
  (vertico-cycle t))

;; Marginalia 显示候选项额外资讯
(use-package marginalia
  :straight t
  :custom
  (marginalia-max-relative-age 0)
  (marginalia-align 'right)       ;; 让註解整齐靠右对齐
  (marginalia-field-width 60)     ;; 限制右侧说明最多佔 60 字元，避免撑爆视窗
  :init
  (marginalia-mode 1))

;; Orderless 提供模糊匹配
(use-package orderless
  :straight t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles . (partial-completion))))))

;; Consult
(use-package consult
  :straight t
  :bind (("C-s" . consult-line)				; 替代 swiper
         ("C-r" . consult-line)				; 向后搜索
         ("C-c f" . consult-recent-file)	; 替代 counsel-recentf
         ("C-c g" . consult-git-grep))		; 替代 counsel-git
  :custom
  ;; 启用实时预览功能
  (consult-preview-key '(:debounce 0.2 any))  ;; 或 '(:debounce 0.3 any)
  ;; 默认不显示太多 preview 窗口
  (consult-narrow-key "<")
  :config
  (setq completion-in-region-function
        (lambda (&rest args)
          (apply (if vertico-mode
                     #'consult-completion-in-region
                   #'completion--in-region)
                 args))))

;; ✅ 这个函数会确保实时预览在 minibuffer 启用
(add-hook 'completion-list-mode-hook #'consult-preview-at-point-mode)

;; Embark 提供对候选项的上下文操作（光标移动到候选项时按 C-. 可以弹出操作菜单）
(use-package embark
  :straight t
  :bind
  (("C-." . embark-act)
   ("C-h B" . embark-bindings)) ;; 查看当前 keymap 的所有绑定
  :init
  (setq prefix-help-command #'embark-prefix-help-command))

;; 更好地与 consult 结合
(use-package embark-consult
  :straight t
  :hook (embark-collect-mode . consult-preview-at-point-mode))

;; which-key
(use-package which-key
  :ensure t
  :defer nil
  :config
  (which-key-mode))

(use-package ace-window
  :straight t
  :bind (("M-o" . 'ace-window)))

(use-package async
  :straight t
  :init
  ;; 自动加载 async byte-compile 的 hook（可选）
  (dired-async-mode 1)
  (async-bytecomp-package-mode 1)) ; 对插件异步 byte-compile，加快 Emacs 启动

(use-package marginalia
  :ensure t
  :config
  (marginalia-mode))

;; nerd-icons
(use-package nerd-icons
  :straight t)

;; 美化 minibuffer
(use-package nerd-icons-completion
  :straight t
  :after marginalia
  :init
  (nerd-icons-completion-mode 1)
  (nerd-icons-completion-marginalia-setup))

(use-package neotree
  :ensure t)

;; --------------------------------------------
;; 配置 Projectile：项目管理工具，用于快速在项目间跳转、搜索文件、查找符号等
;; --------------------------------------------
;; 启用项目管理工具 Projectile
(use-package projectile
  :straight t
  :init
  (projectile-mode +1)  ;; 全局启用 Projectile 模式
  :config
  ;; 根据实际情况设置你的项目目录，可以添加多个目录
  (setq projectile-project-search-path '("~/projects/"))
  ;; 结合 Ivy 使用更加流畅的补全体验
  (setq projectile-completion-system 'default)
  ;; 建议绑定 Projectile 的命令前缀，例如 "C-c p"
  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
  (message "Projectile 已启动"))

;; 使用 Consult 封装的 Projectile 接口，提供更好 UI 和功能
(use-package consult-projectile
  :straight t
  :after (consult projectile))

(use-package iedit
  :ensure t
  :bind (("C-;" . iedit-mode))  ;; 将 C-; 绑定为 iedit-mode 开关
  :config
  ;; 可选配置：如果你不希望 iedit 额外绑定第二个切换键可以设置为 nil
  (setq iedit-toggle-key-default nil)
  ;; 为 iedit 模式添加一个退出按键（按 C-c C-c 退出 iedit 模式）
  (define-key iedit-mode-keymap (kbd "C-c C-c") 'iedit-done))

;; 自定义 iedit-dwim 函数：
(defun iedit-dwim (arg)
  "启动 iedit 模式如果传入前缀参数，则在整个缓冲区中匹配，否则仅匹配当前函数内部的内容"
  (interactive "P")
  (if arg
      (iedit-mode)
    (save-excursion
      (save-restriction
        (widen)
        (narrow-to-defun)
        (iedit-mode)))))

;; 使用示例：
;; 1. 在编辑代码或文本时，将光标放在某个单词上。
;; 2. 按下 C-; 进入 iedit 模式，此时所有与该单词相同的部分会高亮显示，
;;    编辑其中一个区域，其他区域会同步更新。
;; 3. 当编辑完成后，按下 C-c C-c 结束 iedit 模式。

;; 为 iedit-dwim 绑定一个快捷键，比如 M-I（Alt + I），你可以根据自己的习惯更改：
(global-set-key (kbd "M-I") 'iedit-dwim)

(use-package multiple-cursors
  :ensure t)

;; multiple cursor
(global-set-key (kbd "C-M->") 'mc/mark-next-like-this)
(global-set-key (kbd "C-M-<") 'mc/mark-previous-like-this)
(global-set-key (kbd "C-c C-<") 'mc/mark-all-like-this)

;; --- dirvish ------------
;; 安装 dirvish
(use-package dirvish
  :straight t
  :defer nil  ;; 启动时立即加载
  :hook ((dired-mode dirvish-mode) . hl-line-mode)
  :config
  ;; 开启 Dirvish 模式
  (dirvish-override-dired-mode)

  ;; ✅ 主题设为图标
  (setq dirvish-theme 'nerd-icons)

  ;; ✅ 默认不显示隐藏文件（可透过 `h` 切换）
  (setq dirvish-show-hidden-files nil)

  ;; ✅ 避免访问系统文件造成的权限错误
  (setq dirvish-hide-details nil)  ;; 显示详细信息
  (setq dirvish-attributes '(nerd-icons file-size subtree-state vc-state))  ;; 显示图标和其他属性

  ;; ✅ 禁止尝试访问受限系统文件
  (setq dirvish-side-auto-refresh nil)  ;; 避免频繁触发文件扫描
  (setq dirvish-side-follow-current-file nil)  ;; 不要追踪当前 buffer 文件

  ;; ✅ 缓存设置
  (setq dirvish-cache-dir (expand-file-name "dirvish-cache" user-emacs-directory))

  ;; ✅ 快捷键提示
  (define-key dirvish-mode-map (kbd "?") #'dirvish-dispatch) ;; 显示可用命令
  (define-key dirvish-mode-map (kbd "TAB") #'dirvish-subtree-toggle) ;; 子目录展开
  (define-key dirvish-mode-map (kbd "a") #'dirvish-quick-access) ;; 快速访问
  (define-key dirvish-mode-map (kbd "f") #'dirvish-file-info-menu)
  (define-key dirvish-mode-map (kbd "y") #'dirvish-yank-menu)
  (define-key dirvish-mode-map (kbd "N") #'dirvish-narrow)
  (define-key dirvish-mode-map (kbd "h") #'dirvish-history-jump)  ;; 历史目录跳转
  (define-key dirvish-mode-map (kbd "s") #'dirvish-setup-menu)

  ;; ✅ 启用图片和音频预览（跳过 vipsthumbnail）
  (setq dirvish-preview-enabled t)
  (setq dirvish-preview-dispatchers '(image audio))  ;; 避免 text 触发错误

  (message "✅ Dirvish 加载完成"))

;;; --- Completion 基础 ---
(use-package corfu
  :straight t
  :init
  (global-corfu-mode -1)
  :custom
  (corfu-auto t)              ;; 自动弹出
  (corfu-auto-delay 0)
  (corfu-auto-prefix 1)
  (corfu-preselect 'prompt)
  (corfu-popupinfo-mode t))	  ;; 显示文档 (类似 company-quickhelp)

(use-package corfu-popupinfo
  :after corfu
  :ensure nil
  :custom (corfu-popupinfo-delay 0.2))

;;; --- CAPE：额外补全功能 ---
(use-package cape
  :straight t
  :init
  ;; 常用补全绑定（可选）
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-keyword))

(defun my/consult-in-region (&rest args)
  (apply (if vertico-mode
             #'consult-completion-in-region
           #'completion--in-region)
         args))

;; 切换 Corfu 弹窗 <-> 底部 Minibuffer 补全 (C-c c)
(defun my/toggle-completion-ui ()
  "在 Corfu 游标悬浮补全与底部全宽 Minibuffer 补全之间切换。"
  (interactive)
  (if (bound-and-true-p global-corfu-mode)
      (progn
        (global-corfu-mode -1)
        (setq completion-in-region-function #'my/consult-in-region)
        (message "补全模式已切换为：【底部 Minibuffer 补全】(按 C-M-i 触发)"))
    (progn
      (global-corfu-mode 1)
      (message "补全模式已切换为：【Corfu 游标自动弹窗】"))))

;; Org-mode 标题与列表美化
;; 基础 Org 设置
(setq org-startup-indented t              ;; 自动缩进
      org-hide-leading-stars t            ;; 隐藏原生星号前缀
      org-ellipsis " ▼"                   ;; 折迭提示符
      org-pretty-entities t               ;; 显示符号替换（√ → ✓ 等）
      org-hide-emphasis-markers t         ;; 隐藏 *强调* 的星号
      org-image-actual-width '(300))      ;; 图像宽度

;; 可视化 UI（浏览器中查看笔记图谱）
(use-package org-roam-ui
  :ensure t
  :after org-roam
  :custom
  (org-roam-ui-sync-theme t)
  (org-roam-ui-follow t)
  (org-roam-ui-update-on-save t))

(use-package org-superstar
  :ensure t
  :hook (org-mode . (lambda ()
                      ;; 延迟到 org-indent-mode 之后启动，并强制刷新高亮
                      (run-at-time 0.05 nil
                                   (lambda (buf)
                                     (when (buffer-live-p buf)
                                       (with-current-buffer buf
                                         (org-superstar-mode 1)
                                         (font-lock-flush)
                                         (font-lock-ensure))))
                                   (current-buffer))))
  :custom
  ;; 设置 headline 的符号
  (org-superstar-headline-bullets-list '("🪐" "🧭" "🌕" "🌐" "🌟" "🔥" "⚡" "⛄"))
  ;; 美化列表符号 - 替换 -, +, *
  (org-superstar-item-bullet-alist '((?- . ?•) (?+ . ?⊕)))
  ;; 彻底移除前导星号（搭配 org-startup-indented 更乾淨）
  (org-superstar-remove-leading-stars t)
  ;; 美化 TODO 关键字
  (org-superstar-special-todo-items t))

;; 美化 checkbox 样式（放进 org-mode-hook 确保不干扰初始渲染）
(add-hook 'org-mode-hook
          (lambda ()
            (font-lock-add-keywords
             nil
             '(("\\[\\([X ]\\)\\]" . font-lock-function-name-face)))))

;; 设置 TODO / DONE 的样式
(setq org-todo-keyword-faces
      '(("TODO" . (:background "#ffcccc" :foreground "#990000" :weight bold))
        ("DONE" . (:background "#ccffcc" :foreground "#006600" :weight bold))))

;; 自动隐藏星号的 foreground（让星号看不见，但结构还在）
(defun my/org-hide-leading-star-fix (&rest _)
  "让 `org-hide` face 与背景一致，实现隐藏星号效果"
  (when (facep 'org-hide)
    (let ((bg (face-background 'default nil 'default)))
      (set-face-foreground 'org-hide bg))))

;; 加入到主题切换 hook
(advice-add 'load-theme :after #'my/org-hide-leading-star-fix)
;; 初始执行一次
(my/org-hide-leading-star-fix)

(defun my/force-org-tab-width ()
  (when (derived-mode-p 'org-mode)
    (setq-local tab-width 8)))

;; 在打开档案的最后阶段强制设为 8
(add-hook 'find-file-hook #'my/force-org-tab-width 90)
;; 在切换到 org-mode 的最后阶段也强制设为 8
(add-hook 'org-mode-hook #'my/force-org-tab-width 90)

;; rainbow-delimiters 插件
(defun my/apply-rainbow-delimiters-faces (&rest _)
  "在载入或切换主题后套用自订的 rainbow-delimiters 配色"
  (custom-set-faces
   '(rainbow-delimiters-depth-1-face ((t (:foreground "#61afef")))) ; 亮天蓝
   '(rainbow-delimiters-depth-2-face ((t (:foreground "#e5c07b")))) ; 亮金黄
   '(rainbow-delimiters-depth-3-face ((t (:foreground "#c678dd")))) ; 亮紫罗兰
   '(rainbow-delimiters-depth-4-face ((t (:foreground "#56b6c2")))) ; 亮青色
   '(rainbow-delimiters-depth-5-face ((t (:foreground "#98c379")))) ; 亮翠绿
   '(rainbow-delimiters-depth-6-face ((t (:foreground "#ff9e64")))) ; 亮橘色
   '(rainbow-delimiters-depth-7-face ((t (:foreground "#ff757f")))) ; 亮珊瑚红
   '(rainbow-delimiters-depth-8-face ((t (:foreground "#7dcfff")))) ; 冰河蓝
   '(rainbow-delimiters-depth-9-face ((t (:foreground "#bb9af7")))) ; 薰衣草亮紫
   ;; 未配对 / 错误括号
   '(rainbow-delimiters-unmatched-face ((t (:foreground "#ff0055" :weight bold))))
   '(rainbow-delimiters-mismatched-face ((t (:foreground "#ff0055" :weight bold))))))

(use-package rainbow-delimiters
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode)
  :config
  ;; 套件首次载入时立即套用一次
  (my/apply-rainbow-delimiters-faces)
  ;; 之后每次切换主题时自动重新套用
  (add-hook 'enable-theme-functions #'my/apply-rainbow-delimiters-faces))

(use-package lv
  :straight t)

;; 快速跳转增强插件：avy（可视化跳转字符/单词/行）
(use-package avy
  :ensure t
  :defer t
  :bind
  (("M-g c" . avy-goto-char)         ;; 跳转到指定字符（当前窗口可见区域）
   ("M-g 2" . avy-goto-char-2)       ;; 跳转到一对字符（更精准）
   ("M-g w" . avy-goto-word-1)       ;; 跳转到以某字符开头的单词
   ("M-g l" . avy-goto-line))        ;; 跳转到指定行
  :config
  ;; 设置跳转提示风格：预览字母提示（默认 'pre）
  (setq avy-style 'pre)

  ;; 如果你觉得按键提示太快消失，可手动设置等待时间（单位为秒）
  (setq avy-timeout-seconds 2)
  (message "✔ avy 快速跳转已加载"))

;; Separedit (这是编辑註释的神器，强烈建议保留)
(use-package separedit
  :straight t
  :bind ("C-c '" . separedit))

(use-package neotree
  :ensure t
  :bind ([f8] . neotree-toggle)) ; 设置快捷键 F8 开关

(setq completion-styles '(orderless))
(setq tab-always-indent 'complete)

;; 启动连字
(use-package ligature
  :ensure t
  :config
  (ligature-set-ligatures t
                          '("==" "===" "!=" "!==" "=~" "!~" "->" "=>" "->>" "=>>"
                            "<-" "<=" "<==" "<<-" "<<=" ">=" ">>=" ">>>=" "<>"
                            "&&" "||" "++" "--" "**" "***" "::" ":::" ":="
                            "//" "///" "/*" "*/" "<!--" "-->" "<~" "~>" "<~>"
                            "www" "ff" "fi" "fl" "ffi" "ffl" "ll" "tt" "st" "ct")))
(global-ligature-mode t)

(use-package undo-tree
  :ensure t
  :init
  (global-undo-tree-mode)
  :custom
  ;; ✅ 启用持久化历史记录
  (undo-tree-auto-save-history t)
  ;; ✅ 设置统一保存目录
  (undo-tree-history-directory-alist
   `(("." . ,(expand-file-name "Undo-tree/" user-emacs-directory))))
  :config
  ;; 创建目录（如果不存在）
  (let ((dir (expand-file-name "Undo-tree/" user-emacs-directory)))
    (unless (file-directory-p dir)
      (make-directory dir t))))

;; 删除超过 7 天的 undo 文件（可选）
(run-at-time "1 day" (* 24 60 60)  ;; 每天执行
             (lambda ()
               (let ((dir (expand-file-name "Undo-tree/" user-emacs-directory)))
                 (when (file-directory-p dir)
                   (dolist (file (directory-files dir t "\\.~undo-tree~$"))
                     (when (> (float-time (time-subtract (current-time) (nth 5 (file-attributes file))))
                              (* 7 24 60 60))  ; 超过 7 天
                       (delete-file file)))))))

(provide 'init-package)
