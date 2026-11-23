(use-package modus-themes
  :config
  (load-theme 'modus-vivendi-tinted))

(use-package orderless
  :custom
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch))
  ;; (orderless-component-separator #'orderless-escapable-split-on-space)
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-category-defaults nil) ;; Disable defaults, use our settings
  (completion-pcm-leading-wildcard t)) ;; Emacs 31: partial-completion behaves like substring

(use-package yasnippet
  :demand t
  :diminish yas-minor-mode
  :commands yas-minor-mode-on
  ;; :bind (("C-c y d" . yas-load-directory)
  ;;        ("C-c y i" . yas-insert-snippet)
  ;;        ("C-c y f" . yas-visit-snippet-file)
  ;;        ("C-c y n" . yas-new-snippet)
  ;;        ("C-c y t" . yas-tryout-snippet)
  ;;        ("C-c y l" . yas-describe-tables)
  ;;        ("C-c y g" . yas-global-mode)
  ;;        ("C-c y m" . yas-minor-mode)
  ;;        ("C-c y r" . yas-reload-all)
  ;;        ("C-c y x" . yas-expand)
  ;;        :map yas-keymap
  ;;        ("C-i" . yas-next-field-or-maybe-expand))
  ;; :mode ("/\\.emacs\\.d/snippets/" . snippet-mode)
  :hook (prog-mode . yas-minor-mode-on)
  :custom
  (yas-prompt-functions '(yas-completing-prompt yas-no-prompt))
  ;; (yas-snippet-dirs '("~/git-repo/emacs-d/site-lisp/yasnippet-snippets/snippets/"))
  (yas-triggers-in-field t)
  (yas-wrap-around-region t)
  ;; :custom-face
  ;; (yas-field-highlight-face ((t (:background "#e4edfc"))))
  ;; :config
  ;; (yas-load-directory (emacs-path "snippets"))
  :config
  (add-hook 'yas-keymap-disable-hook
            (lambda () (bound-and-true-p completion-in-region-mode)))
  (yas-global-mode 1)
  )

(use-package yasnippet-snippets
  ;; Point to the directory that contains the "snippets/" folder
  :after yasnippet
  :config
  ;; Reload snippet tables after updating dirs
  (yas-reload-all))

;; (use-package nano-modeline
;;   :init
;;   :custom
;;   (nano-modeline-position 'nano-modeline-footer)
;;   :config
;;   (setq-default mode-line-format nil)
;;   (setq mode-line-format nil)
;;   (nano-modeline-text-mode t)
;;   (add-hook 'prog-mode-hook            #'nano-modeline-prog-mode)
;;   (add-hook 'text-mode-hook            #'nano-modeline-text-mode)
;;   (add-hook 'org-mode-hook             #'nano-modeline-org-mode)
;;   (add-hook 'pdf-view-mode-hook        #'nano-modeline-pdf-mode)
;;   (add-hook 'mu4e-headers-mode-hook    #'nano-modeline-mu4e-headers-mode)
;;   (add-hook 'mu4e-view-mode-hook       #'nano-modeline-mu4e-message-mode)
;;   (add-hook 'elfeed-show-mode-hook     #'nano-modeline-elfeed-entry-mode)
;;   (add-hook 'elfeed-search-mode-hook   #'nano-modeline-elfeed-search-mode)
;;   (add-hook 'term-mode-hook            #'nano-modeline-term-mode)
;;   (add-hook 'xwidget-webkit-mode-hook  #'nano-modeline-xwidget-mode)
;;   (add-hook 'messages-buffer-mode-hook #'nano-modeline-message-mode)
;;   (add-hook 'org-capture-mode-hook     #'nano-modeline-org-capture-mode)
;;   (add-hook 'org-agenda-mode-hook      #'nano-modeline-org-agenda-mode))


(use-package dired-subtree
  :commands (dired-subtree-toggle dired-subtree-cycle)
  :config
  (setq dired-subtree-line-prefix " ")
  (setq dired-subtree-use-backgrounds nil))

(use-package dired-sidebar
  :bind (("C-x C-n" . dired-sidebar-toggle-sidebar))
  :commands (dired-sidebar-toggle-sidebar)
  :init
  (add-hook 'dired-sidebar-mode-hook
            (lambda ()
              (unless (file-remote-p default-directory)
                (auto-revert-mode))))
  :config
  (push 'toggle-window-split dired-sidebar-toggle-hidden-commands)
  (push 'rotate-windows dired-sidebar-toggle-hidden-commands)

  (setq dired-sidebar-subtree-line-prefix "__")
  (setq dired-sidebar-theme 'vscode)
  (setq dired-sidebar-use-term-integration t)
  (setq dired-sidebar-use-custom-font t))

;;
;; nongnu
;;
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))
(use-package gnuplot
  :mode ("\\.gp\\'" . gnuplot-mode))
;; (use-package magit
;;   :load-path "magit/lisp")

;;
;; 3rd
;;
(use-package xdg-launcher)
