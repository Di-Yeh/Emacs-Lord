;;; green-phosphor-theme.el --- A light color theme with muted, autumnal colors.
;;;
;; Copyright 2015 Adam Alpern
;;
;; Author: Adam Alpern <adam.alpern@gmail.com>
;; Maintainer: Adam Alpern <adam.alpern@gmail.com>
;; URL: http://github.com/aalpern/emacs-color-theme-green-phosphor
;; Keywords: color, theme
;; Version: 1.0.0
;;
;;; License: MIT
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be included in
;; all copies or substantial portions of
;; the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
;; THE SOFTWARE.
;;
;;; Commentary:
;;
;; To use it, add this file to a directory in your load-path, then put
;; the following in your Emacs configuration file:
;;
;;   (load-theme 'green-phosphor t)
;;
;;; Code:

(deftheme green-phosphor)

(custom-theme-set-faces
 'green-phosphor

 '(default          ((t (:foreground "LimeGreen" :background "#000a00" :inherit nil))))
 '(fringe           ((t (:background "#001100"))))
 '(cursor           ((t (:background "red"))))
 '(highlight           ((t (:foreground "PaleGreen" :background "#0a3b0a"))))
 '(region              ((t (:foreground "PaleGreen" :background "#004d00"))))
 '(secondary-selection ((t (:foreground "PaleGreen" :background "#052905"))))
 '(consult-preview-line ((t (:background "#062606" :extend t))))
 '(button           ((t (:inherit (link)))))
 '(link             ((t (:underline (:color foreground-color :style line) :foreground "green"))))
 '(link-visited     ((t (:foreground "green4" :underline (:color foreground-color :style line)))))
 '(show-paren-match ((t (:foreground "black" :background "green"))))

 '(trailing-whitespace ((((class color) (background light)) (:background "DarkGreen"))
                        (((class color) (background dark)) (:background "DarkGreen"))
                        (t (:inverse-video t))))

 ;; 当前游标所在行
 '(hl-line ((t (:background "#062606" :extend t))))

 ;; 左侧行号栏：一般行号用暗绿，当前光标所在行的行号用亮金黄色
 '(line-number              ((t (:inherit default :foreground "#1e591e" :background "#001100"))))
 '(line-number-current-line ((t (:inherit default :foreground "gold" :background "#062606" :weight bold))))

 ;; Corfu 弹出框本体与选中项
 '(corfu-default ((t (:background "#041a04" :foreground "LimeGreen"))))
 '(corfu-current ((t (:background "#0d470d" :foreground "PaleGreen" :weight bold))))
 '(corfu-bar     ((t (:background "LimeGreen"))))
 '(corfu-border  ((t (:background "#1a5c1a"))))

 ;; 字母匹配高亮（同时复盖 Corfu、Vertico 与 Orderless）
 '(completions-common-part      ((t (:foreground "orange" :weight bold))))
 '(completions-first-difference ((t (:foreground "yellow" :weight bold))))
 '(orderless-match-face-0       ((t (:foreground "orange" :weight bold))))
 '(orderless-match-face-1       ((t (:foreground "yellow" :weight bold))))
 '(orderless-match-face-2       ((t (:foreground "cyan" :weight bold))))
 '(orderless-match-face-3       ((t (:foreground "PaleGreen" :underline t :weight bold))))

 ;; font-lock（CRT 磷光色系）
 '(font-lock-builtin-face              ((t (:foreground "#80ff80" :weight bold))))	; 内建函数：亮薄荷磷光
 '(font-lock-comment-delimiter-face    ((t (:foreground "#2e7d32" :slant italic))))
 '(font-lock-comment-face              ((t (:foreground "#388e3c" :slant italic))))	; 註解：柔和暗萤光
 '(font-lock-doc-face                  ((t (:foreground "#4caf50" :slant italic))))
 '(font-lock-constant-face             ((t (:foreground "#b9ffb9" :weight bold))))	; 常数 / nil / t：白绿强萤光
 '(font-lock-function-name-face        ((t (:foreground "#76ff03" :weight bold))))	; 函数名称：高能莱姆萤光绿
 '(font-lock-keyword-face              ((t (:foreground "#ffab40" :weight bold))))	; 关键字（defun/let/if）：双色萤幕琥珀橘萤光
 '(font-lock-negation-char-face        ((t (:foreground "#ff5252" :weight bold))))
 '(font-lock-preprocessor-face         ((t (:inherit (font-lock-builtin-face)))))
 '(font-lock-regexp-grouping-backslash ((t (:foreground "#00e676" :weight bold))))
 '(font-lock-regexp-grouping-construct ((t (:foreground "#00e676" :weight bold))))
 '(font-lock-string-face               ((t (:foreground "#a5d6a7"))))              ; 字串：温润青绿光
 '(font-lock-type-face                 ((t (:foreground "#64ffda" :weight bold)))) ; 型别 / Class：青蓝磷光（P4/P31 萤光管色）
 '(font-lock-variable-name-face        ((t (:foreground "#e6ee9c"))))              ; 变数名称：淡黄绿萤光
 '(font-lock-warning-face              ((t (:foreground "#ff5252" :weight bold))))

 ;; powerline
 '(powerline-active1   ((t (:foreground "green" :background "#005500"))))
 '(powerline-active2   ((t (:foreground "PaleGreen" :background "#003300"))))
 '(powerline-inactive1 ((t (:foreground "gray70" :background "#002200"))))
 '(powerline-inactive2 ((t (:foreground "gray60" :background "#004400"))))
 '(mode-line           ((t (:foreground "black" :background "green" :box nil))))

 ;; git-gutter
 '(git-gutter+-added    ((t (:foreground "green4" :background "green4"))))
 '(git-gutter+-modified ((t (:foreground "yellow" :background "yellow"))))
 '(git-gutter+-deleted  ((t (:foreground "red4" :background "red4"))))

 ;; web-mode
 '(web-mode-html-tag-face         ((t (:foreground "green4" :weight bold))))
 '(web-mode-html-tag-bracket-face ((t (:foreground "green4" :weight bold))))
 '(web-mode-html-attr-name-face   ((t (:foreground "lawn green"))))

 ;; js3-mode
 '(js3-external-variable-face ((t (:foreground "PaleGreen" :weight bold))))

 ;; markdown-mode
 '(markdown-header-face-1         ((t (:foreground "PaleGreen" :weight bold))))
 '(markdown-header-face-2         ((t (:foreground "PaleGreen" :weight bold))))
 '(markdown-header-face-3         ((t (:foreground "PaleGreen" :weight bold))))
 '(markdown-header-face-4         ((t (:foreground "PaleGreen"))))
 '(markdown-header-face-5         ((t (:foreground "PaleGreen"))))
 '(markdown-header-face-6         ((t (:foreground "PaleGreen"))))
 '(markdown-header-rule-face      ((t (:foreground "PaleGreen" :weight bold))))
 '(markdown-header-delimiter-face ((t (:foreground "PaleGreen"))))
 '(markdown-link-face             ((t (:foreground "yellow"))))
 '(markdown-url-face              ((t (:foreground "#005500"))))
 '(markdown-list-face             ((t (:foreground "DarkGreen"))))
 '(markdown-inline-code-face      ((t (:foreground "green" :background "#005500")))))

;;;###autoload
(and load-file-name
     (boundp 'custom-theme-load-path)
     (add-to-list 'custom-theme-load-path
                  (file-name-as-directory
                   (file-name-directory load-file-name))))

(provide-theme 'green-phosphor)

;;; green-phosphor-theme.el ends here
