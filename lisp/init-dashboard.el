;; 分隔線套件
(use-package page-break-lines
  :ensure t
  :hook (dashboard-mode . page-break-lines-mode))

;; dashboard
(use-package dashboard
  :ensure t
  :demand t
  :after nerd-icons
  :init
  (setq dashboard-icon-type 'nerd-icons)
  (setq dashboard-display-icons-p t)
  (setq dashboard-set-heading-icons t)
  (setq dashboard-set-file-icons t)

  (setq dashboard-startup-banner "~/.emacs.d/logo/DY-TPRK.png")
  (setq dashboard-banner-logo-title "Chase your dreams, You Only Live Once!")
  (setq dashboard-center-content t)
  (setq dashboard-set-init-info t)
  (setq dashboard-page-separator "\n\n\f\n\n")

  (setq dashboard-show-shortcuts nil)
  (setq dashboard-item-shortcuts '((recents  . "r")
                                   (projects . "p")
                                   (agenda   . "a")))
  (setq dashboard-items '((projects . 10)
                          (recents  . 10)
                          (agenda   . 10)))
  (setq dashboard-navigation-cycle t)

  :config
  (dashboard-setup-startup-hook))

(provide 'init-dashboard)

