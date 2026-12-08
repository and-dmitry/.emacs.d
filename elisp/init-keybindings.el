;;;; set global key bindings


;; killing buffer without prompt
(global-set-key (kbd "C-x k") 'kill-this-buffer)

;; use ibuffer instead of buffer-menu
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; smex
(global-set-key (kbd "M-x") 'smex)
(global-set-key (kbd "M-X") 'smex-major-mode-commands)

;; magit
(global-set-key (kbd "C-c g") 'magit-status)

;; fill commands
(define-key global-map "\M-Q" 'unfill-paragraph)
(define-key global-map "\C-\M-Q" 'unfill-region)
(global-set-key (kbd "C-c q") 'auto-fill-mode)

;; expand region
(require 'expand-region)
(global-set-key (kbd "C-=") 'er/expand-region)

;; org-mode
(global-set-key "\C-cl" 'org-store-link)
(global-set-key "\C-cc" 'org-capture)
(global-set-key "\C-ca" 'org-agenda)
(global-set-key "\C-cb" 'org-iswitchb)

;; elfeed
(global-set-key (kbd "C-c f") 'elfeed)

;; easy-kill
(global-set-key [remap kill-ring-save] 'easy-kill)

;; compile
(global-set-key [f9] #'recompile)

;; symbol-overlay
(require 'symbol-overlay)
(global-set-key (kbd "M-i") 'symbol-overlay-put)
(global-set-key (kbd "M-I") 'symbol-overlay-remove-all)

;; recentf
(global-set-key (kbd "C-x C-r") 'ido-recentf-open)

;; ace-window
(global-set-key (kbd "M-o") 'ace-window)

;; projectile
(define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
