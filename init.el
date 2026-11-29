;; -*- lexical-binding: t; -*-

(setopt
 use-short-answers t
 calendar-week-start-day 1
 default-input-method "russian-computer"
 save-interprogram-paste-before-kill t
 kill-do-not-save-duplicates t
 read-extended-command-predicate
 #'command-completion-default-include-p
 custom-file (locate-user-emacs-file "custom.el"))

(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

;; prevent warning buffer from popping up in case of
;; `undo-outer-limit' is exceeded
(require 'warnings)
(add-to-list 'warning-suppress-types '(undo discard-info))

(add-hook 'kill-emacs-hook #'basic-save-buffer)

;;-------------------------------------------------------------------------------
;; package management

;; TODO replace by (require 'user-compat) after a migration to Emacs 31.x
(require 'user-compat
         (expand-file-name "user-lisp/user-compat" user-emacs-directory))

(require 'user-common)

;;-------------------------------------------------------------------------------
;; UI related

(setopt
 inhibit-startup-screen t
 frame-title-format "%b"
 visible-bell t
 visual-line-fringe-indicators '(nil right-curly-arrow))

(add-to-list 'default-frame-alist '(vertical-scroll-bars . nil))

(setopt
 mode-line-right-align-edge 'right-fringe
 mode-line-format
 '("%e" mode-line-front-space mode-line-modified
   mode-line-remote mode-line-client mode-line-window-dedicated " "
   mode-line-buffer-identification "   " mode-line-position "  "
   ;; if `project-mode-line' is non-nil then additional information is printed
   (project-mode-line project-mode-line-format) "  "
   mode-line-misc-info
   mode-line-format-right-align mode-line-mule-info mode-line-end-spaces))

;; to handle a case when Emacs is built without a graphic display support
(when (display-graphic-p)
  (tool-bar-mode -1)
  (toggle-scroll-bar -1))
(column-number-mode 1)

(use-package windmove
  :bind (:map ctl-x-map
              ("<up>" . windmove-up)
              ("<right>" . windmove-right)
              ("<down>" . windmove-down)
              ("<left>" . windmove-left))
  :demand t)

(use-package tab-bar
  :bind ((:map ctl-x-map
               (("C-o" . tab-recent) ;; originally `delete-blank-lines'
                ("C-t" . tab-new))   ;; originally `transpose-lines'
                ("C-w" . tab-close)) ;; originally `write-file'
         (:map tab-prefix-map
               ("k" . tab-close)
               ("C-j" . tab-switch)
               ("<left>" . tab-previous)
               ("<right>" . tab-next)
               ("M-<left>" . tab-bar-move-tab-backward)
               ("M-<right>" . tab-bar-move-tab)))

  :config
  (setopt tab-bar-new-tab-choice "*scratch*")
  (tab-bar-mode 1)

  :demand t)

;; buffer and window management
(setopt switch-to-buffer-obey-display-actions t)

;; some of this modes provide navigation capabilities
(add-to-list 'display-buffer-alist
             '((or (derived-mode . compilation-mode)
                   (major-mode . debugger-mode)
                   (major-mode . occur-mode)
                   (major-mode . xref--xref-buffer-mode))
               (display-buffer-reuse-window
                display-buffer-in-side-window)
               (side . bottom)
               (window-min-height . 0.25)))

(global-set-key (kbd "C-z") #'undo)
(define-key ctl-x-map (kbd "q") #'quit-window)
(define-key ctl-x-map (kbd "C-q") #'save-buffers-kill-terminal)
(define-key ctl-x-map (kbd "C-r") #'read-only-mode)
(define-key ctl-x-map (kbd "M-b") #'switch-to-buffer-other-window)
(define-key ctl-x-map (kbd "M-f") #'find-file-other-window)

(defun u-kill-window (&optional no-history)
  "Deletes a selected window and buries one's history unless
NO-HISTORY is non-nil."
  (interactive "P")
  (let* ((window (selected-window))
         (backlog (unless no-history
                    (seq-map #'car (window-prev-buffers window)))))
    (push (window-buffer window) backlog)
    (setq backlog (nreverse (seq-remove #'get-buffer-window backlog)))
    (delete-window window)
    (seq-do #'bury-buffer backlog)
    (when (length> backlog 1)
      (message "%i buries are buried" (length backlog)))))
(define-key ctl-x-map (kbd "k") #'u-kill-window)

(use-package transient
  :config
  ;; everything is displayed in a single bottom window
  (setopt
   transient-display-buffer-action
   '(display-buffer-at-bottom (dedicated . t) (inhibit-same-window . t))
   transient-show-during-minibuffer-read t)
  :demand t
  :ensure t)

(defun u-is-buf-protected (buffer)
  (with-current-buffer buffer
    (or (derived-mode-p 'org-mode)
        (derived-mode-p 'org-agenda-mode)
        (derived-mode-p 'magit-mode))))

(use-package midnight
  :config
  (midnight-mode 1)
  (push #'u-is-buf-protected
        clean-buffer-list-kill-never-regexps)
  :demand t)

(use-package uniquify
  :init
  (setopt uniquify-buffer-name-style 'forward
          uniquify-ignore-buffers-re "^\\*"))

;; basic completion that popups bottom window
(setopt
 completion-styles '(basic substring)
 ;; help message in *Completions* buffer.
 completion-show-help nil
 completion-auto-select 'second-tab
 ;; option to control a completion window visibility
 completion-auto-help 'visible
 completion-ignore-case t
 ;; `veritcal' is interesting alternative option but next/prev commands do
 ;; not respect direction, also `vertical' does not match perfectlry with
 ;; `completions-detailed'
 completions-format 'one-column
 completions-max-height 10)

;; similar to isearch
(define-key completion-list-mode-map (kbd "M-e") #'switch-to-minibuffer)

(use-package completion-preview
    :bind (:map completion-preview-active-mode-map
                ("M-p" . completion-preview-prev-candidate)
                ("M-n" . completion-preview-next-candidate)
                ("M-i" . completion-preview-insert))
    :hook
    (comint-mode-hook . completion-preview-mode)
    (eshell-mode-hook . completion-preview-mode)
    (text-mode-hook . completion-preview-mode)
    (prog-mode-hook . completion-preview-mode)

    :demand t)

(use-package cape
  :hook
  (completion-at-point-functions . cape-keyword)
  (completion-at-point-functions . cape-dabbrev)
  (completion-at-point-functions . cape-file)
  :ensure t)

;; alternative completion that uses minibuffer
(use-package ido
  :init
  (setopt ido-enable-flex-matching t)

  :config
  (setopt ido-cannot-complete-command #'ido-next-match)
  (dolist (buf '("\\*Quail Completions\\*"
                 "\\*Completions\\*"
                 "\\*Buffer List\\*"))
    (add-to-list 'ido-ignore-buffers buf))

  (ido-mode 1)

  :demand t)

(use-package ibuffer
  :bind ((:map ctl-x-map ("C-b" . ibuffer))
         (:map ibuffer-mode-map
               (("M-*" . ibuffer-mark-by-name-regexp)
                ("* n" . ibuffer-mark-by-name-regexp)
                ("* m" . ibuffer-mark-by-mode)
                ("* M" . ibuffer-mark-by-mode-regexp)
                ("* f" . ibuffer-mark-by-file-name-regexp)
                ("* !" . ibuffer-unmark-all-marks)))))

(use-package which-key
  :init (setopt which-key-idle-delay 2.0)
  :config (which-key-mode 1)
  :demand t
  :ensure t)

(use-package isearch
  :bind
  (:map isearch-mode-map
        ("M-o" . isearch-occur))
  (:map search-map
        ;; remapped to be handy and mnemonic
        ("s" . isearch-forward-symbol-at-point))
  :init
  (setopt
   isearch-allow-motion t
   isearch-motion-changes-direction t
   isearch-lazy-count t)

  :demand t)

;;-------------------------------------------------------------------------------
;; security

(use-package epg-config
  :config
  (setopt epg-pinentry-mode 'loopback))

;;-------------------------------------------------------------------------------

;; disable tab indentation globally
(setq-default indent-tabs-mode nil)

(save-place-mode 1)
(transient-mark-mode 1)
(delete-selection-mode 1)
(electric-pair-mode 1)

;;-------------------------------------------------------------------------------

(defun u-compile-buf-name (orig &rest args)
  "it advices `compile' to prettify name of a compilation buffer and
make it more informative"

  ;; let's take command string into account
  (let* ((command (string-trim (nth 0 args)))
         (truncated (truncate-string-to-width command 25 nil nil t))
         (compilation-buffer-name-function
          #'(lambda (mode)
              (format "*%s: %s*" mode truncated))))
    (apply orig args)))

(use-package compile
  :config
  ;; to avoid a garabe in output since some CLI tools do not repsect TERM
  ;; environment variable
  (push "FORCE_COLOR=0" compilation-environment)
  (let ((alist
         '((tsl
            "^\\[tsl\\]\\s-+ERROR in \\([^(\r\n]+\\)(\\([0-9]+\\),\\([0-9]+\\))?$" 1 2 3)
           (angular-nx
            "^\\s-*\\([^:\r\n]+\\):\\([0-9]+\\):\\([0-9]+\\):$" 1 2 3))))
    (dolist (cell alist)
      (add-to-list 'compilation-error-regexp-alist-alist cell)
      (add-to-list 'compilation-error-regexp-alist (car cell))))

  (advice-add 'compile :around #'u-compile-buf-name))

;;-------------------------------------------------------------------------------

(use-package help
  :init
  (setf help-window-select t))

(use-package info
  :bind
  (:map Info-mode-map
        ("n" . Info-next-reference)
        ("p" . Info-prev-reference)
        ("o" . Info-next)
        ("M-o" . Info-prev)))

;;-------------------------------------------------------------------------------

(keymap-global-unset "M-q") ;; fill-paragraph
(define-key ctl-x-map (kbd "M-s") #'write-file)

(require 'pavel-text-conf)
(require 'pavel-fm-conf)

;;-------------------------------------------------------------------------------
;; os specific configuration

(cond

 ((u-sys-win-p)
  ;; it looks ugly
  (menu-bar-mode -1)

  ;; update of PATH environment variable and `exec-path' to be sure that UNIX
  ;; utils are preferred
  (when-let* ((path (getenv "PATH"))
              (git-install "c:/Program Files/Git")
              (git-bin (expand-file-name "usr/bin/" git-install))
              (p (file-exists-p git-bin)))
    (push git-bin exec-path)
    ;; converted file name doesn't look standard but it works
    (setenv "PATH" (concat  (convert-standard-filename git-bin) ";" path)))

  (when-let* ((path (getenv "PATH"))
              (choco-install (getenv "ChocolateyInstall"))
              (choco-bin (expand-file-name "bin/" choco-install))
              (p (file-exists-p choco-bin)))
    (push choco-bin exec-path)
    (setenv "PATH" (concat  (convert-standard-filename choco-bin) ";" path))))

 ((u-sys-darwin-p)
  (setopt
   mac-command-modifier 'meta
   mac-option-modifier 'alt
   browse-url-browser-function 'browse-url-default-macosx-browser
   visible-bell nil)
  (when (eq window-system 'ns)
    (use-package exec-path-from-shell
      :config
      (add-to-list 'exec-path-from-shell-variables "LANG")
      (exec-path-from-shell-initialize)
      :demand t
      :ensure t))))

;;-------------------------------------------------------------------------------

(load custom-file :noerror)
