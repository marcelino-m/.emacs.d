;; -*- lexical-binding: t; -*-

(require 'package)
(customize-set-variable 'package-archives
                        `(("melpa" . "https://melpa.org/packages/")
                          ,@package-archives))
;; No `package-initialize': Emacs already activates packages between
;; early-init.el and init.el (`package-enable-at-startup' is t).

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

(eval-when-compile
  (require 'use-package))

(setq ma/capture-dir
      (if (string= (system-name) "suma")
          "~/syncthing/org-capture/work"
        "~/syncthing/org-capture/personal"))

(setq browse-url-browser-function 'browse-url-generic
      browse-url-generic-program "xdg-open")

;; Disable the damn thing by making it disposable.
(setq custom-file "~/.emacs.d/custom.el")
(load custom-file 'noerror)
(setq  default-input-method  "latin-prefix")
(setq vc-follow-symlinks t)
;; make pointer invisible when writing
(setq make-pointer-invisible t)
(setq warning-minimum-level :error)
(setq treesit-language-source-alist
   '((bash "https://github.com/tree-sitter/tree-sitter-bash")
     (css "https://github.com/tree-sitter/tree-sitter-css")
     (elisp "https://github.com/Wilfred/tree-sitter-elisp")
     (go "https://github.com/tree-sitter/tree-sitter-go")
     (html "https://github.com/tree-sitter/tree-sitter-html")
     (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
     (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
     (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
     (json "https://github.com/tree-sitter/tree-sitter-json")
     (make "https://github.com/alemuller/tree-sitter-make")
     (markdown "https://github.com/ikatyang/tree-sitter-markdown")
     (python "https://github.com/tree-sitter/tree-sitter-python")
     (toml "https://github.com/tree-sitter/tree-sitter-toml")
     (yaml "https://github.com/ikatyang/tree-sitter-yaml")
     (prisma "https://github.com/victorhqc/tree-sitter-prisma")
     (c "https://github.com/tree-sitter/tree-sitter-c")
     (rust "https://github.com/tree-sitter/tree-sitter-rust")
     )
   )

;; Use the ts-mode instead of the classic mode (also for `-*- mode: X -*-'
;; cookies) only for languages whose grammar is installed and loadable
;; in tree-sitter/.  Add a mode here after installing its grammar.
(setopt treesit-enabled-modes '(go-ts-mode python-ts-mode yaml-ts-mode))


;; disable some warning
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

(define-advice keyboard-quit
    (:around (quit) quit-current-context)
  "Quit the current context.

When there is an active minibuffer and we are not inside it close
it.  When we are inside the minibuffer use the regular
`minibuffer-keyboard-quit' which quits any active region before
exiting.  When there is no minibuffer `keyboard-quit' unless we
are defining or executing a macro.
taken from: https://emacsredux.com/blog/2025/06/01/let-s-make-keyboard-quit-smarter/"
  (if (active-minibuffer-window)
      (if (minibufferp)
          (minibuffer-keyboard-quit)
        (abort-recursive-edit))
    (unless (or defining-kbd-macro
                executing-kbd-macro)
      (funcall-interactively quit))))

(use-package repeat
  :init
  (repeat-mode 1))

(use-package emacs
  :custom
  ;; Enable context menu. `vertico-multiform-mode' adds a menu in the minibuffer
  ;; to switch display modes.
  (context-menu-mode t)
  ;; Support opening new minibuffers from inside existing minibuffers.
  (enable-recursive-minibuffers t)
  ;; Hide commands in M-x which do not work in the current mode.  Vertico
  ;; commands are hidden in normal buffers. This setting is useful beyond
  ;; Vertico.
  ;; (read-extended-command-predicate #'command-completion-default-include-p)
  ;; Do not allow the cursor in the minibuffer prompt
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt))
  ;; Keep the echo area one line tall; full messages stay in *Messages*.
  (message-truncate-lines t)
  :preface
  (defun ma/message-first-line (msg)
    "Keep only the first line of MSG so the echo area never grows."
    (let ((msg (string-trim msg)))
      (if-let* ((nl (string-search "\n" msg)))
          (concat (substring msg 0 nl) " …")
        msg)))
  :config
  (add-hook 'set-message-functions #'ma/message-first-line)
  (xterm-mouse-mode 1))

(use-package diminish
  :ensure t)

(use-package calendar
  :ensure nil
  :config
  (defun calendar-copy-as-kill ()
    (interactive)
    (if (use-region-p)
        (call-interactively #'kill-ring-save)
      (let ((date (calendar-cursor-to-date)))
        (when date
          (setq date (encode-time 0 0 0
                                  (nth 1 date)
                                  (nth 0 date)
                                  (nth 2 date)))
          (kill-new
           (format-time-string "%Y-%m-%d" date))))))

  :hook
  (calendar-mode . (lambda ()
                     (local-set-key [remap kill-ring-save] #'calendar-copy-as-kill))))


(use-package solarized-theme
  :disabled
  :ensure t
  :custom
  (solarized-use-variable-pitch      nil)
  (solarized-high-contrast-mode-line t)
  (solarized-use-less-bold           nil)
  (solarized-use-more-italic         t)
  (solarized-emphasize-indicators    t)
  (solarized-scale-org-headlines     nil)
  (solarized-height-minus-1          1.0)
  (solarized-height-plus-1           1.0)
  (solarized-height-plus-2           1.0)
  (solarized-height-plus-3           1.0)
  (solarized-height-plus-4           1.0)

  :custom-face
  (org-block            ((t :background nil  :extend t)))
  (org-block-begin-line ((t (:underline "#c2bdb2"  :foreground "#c2bdb2"))))
  (org-block-end-line   ((t (:overline nil  :underline nil  :foreground "#c2bdb2"))))
  (org-checkbox         ((t :box nil)))

  (magit-diff-added     ((t (:background "#f1ead8"  :foreground "#1b5e20"))))
  ;; (magit-diff-changed   ((t (:background "#f1ead8"  :foreground nil))))
  (magit-diff-removed   ((t (:background "#f1ead8"  :foreground "#b0554c"))))
  ;; (magit-section-highlight ((t (:background nil  :foreground "#f1ead8"))))
   (magit-diff-added-highlight    ((t (:background "#efeac7"  :foreground "#1b5e20"))))
  ;; ;; (magit-diff-changed-highlight  ((t (:background "#f1ead8"  :foreground "blue"))))
  (magit-diff-removed-highlight  ((t (:background "#fedfc5"  :foreground "#8e433d"))))
  (diff-refine-added   ((t (:background nil  :foreground "#00cd00"))))
  (diff-refine-changed ((t (:background nil  :foreground "#0000ff"))))
  (diff-refine-removed ((t (:background nil  :foreground "#ff0009"))))

  (lsp-face-highlight-textual ((t (:background "#000000"))))

  :config
  (load-theme 'solarized-light t))


(use-package zenburn-theme
  :ensure t
  :disabled
  :config
  (setq zenburn-override-colors-alist
        '(("zenburn-fg-2"     . "#6D6D6D")
          ("zenburn-fg-1"     . "#878787")
          ("zenburn-fg-05"    . "#A2A2A2")
          ("zenburn-fg"       . "#BDBDBD")
          ("zenburn-fg+1"     . "#D7D7D7")
          ("zenburn-fg+2"     . "#F2F2F2")
          ("zenburn-bg-2"     . "#1f1f1f")
          ("zenburn-bg-1"     . "#252525")
          ("zenburn-bg-08"    . "#2b2b2b")
          ("zenburn-bg-05"    . "#313131")
          ("zenburn-bg"       . "#313131")
          ("zenburn-bg+05"    . "#3e3e3e")
          ("zenburn-bg+1"     . "#414141")
          ("zenburn-bg+2"     . "#4c4c4c")
          ("zenburn-bg+3"     . "#575757")
    ))

  (load-theme 'zenburn t)
  (let ((custom--inhibit-theme-enable nil))
    (zenburn-with-color-variables
      (custom-theme-set-faces
       'zenburn

       `(hl-line   ((t (:background "#222222" :extend t))))
       `(highlight ((t (:background "#292929"))))
       `(region    ((t (:background "#404040"))))

       `(cursor ((t (:foreground ,zenburn-fg :background ,zenburn-fg))))
       `(fringe ((t (:foreground ,zenburn-fg :background ,zenburn-bg))))

       ;; display-line-numbers
       `(line-number ((t (:foreground ,zenburn-bg+3 :background ,zenburn-bg :bold nil :slant italic :box nil))))
       `(line-number-current-line ((t (:inherit line-number :foreground ,zenburn-yellow-2 ))))

       ;; magit
       `(magit-diff-added    ((t (:background unspecified  :foreground ,zenburn-green))))
       `(magit-diff-changed  ((t (:background unspecified  :foreground ,zenburn-yellow-1))))
       `(magit-diff-removed  ((t (:background unspecified  :foreground ,zenburn-red-2))))
       `(magit-diff-added-highlight    ((t (:background ,zenburn-bg+05  :foreground ,zenburn-green))))
       `(magit-diff-changed-highlight  ((t (:background ,zenburn-bg+05  :foreground ,zenburn-yellow-1))))
       `(magit-diff-removed-highlight  ((t (:background ,zenburn-bg+05  :foreground ,zenburn-red-2))))

       ;; diff
       `(diff-refine-added   ((t (:background unspecified  :foreground ,zenburn-green+4))))
       `(diff-refine-changed ((t (:background unspecified  :foreground ,zenburn-yellow))))
       `(diff-refine-removed ((t (:background unspecified  :foreground ,zenburn-red+1))))

       ;; ediff
       `(ediff-current-diff-A ((t (:foreground ,zenburn-red-4  :background ,zenburn-bg+05))))
       `(ediff-current-diff-Ancestor ((t (:foreground ,zenburn-red-4 :background ,zenburn-bg+05))))
       `(ediff-current-diff-B ((t (:foreground ,zenburn-green-2 :background ,zenburn-bg+05))))
       `(ediff-current-diff-C ((t (:foreground ,zenburn-blue-5 :background ,zenburn-bg+05))))
       `(ediff-even-diff-A ((t (:background ,zenburn-bg-05))))
       `(ediff-even-diff-Ancestor ((t (:background ,zenburn-bg-05))))
       `(ediff-even-diff-B ((t (:background ,zenburn-bg-05))))
       `(ediff-even-diff-C ((t (:background ,zenburn-bg-05))))
       `(ediff-fine-diff-A ((t (:foreground ,zenburn-red-2 :background nil :weight bold))))
       `(ediff-fine-diff-Ancestor ((t (:foreground ,zenburn-red-2 :background nil weight bold))))
       `(ediff-fine-diff-B ((t (:foreground ,zenburn-green :background nil :weight bold))))
       `(ediff-fine-diff-C ((t (:foreground ,zenburn-blue-3 :background nil :weight bold ))))
       `(ediff-odd-diff-A ((t (:background ,zenburn-bg-05))))
       `(ediff-odd-diff-Ancestor ((t (:background ,zenburn-bg-05))))
       `(ediff-odd-diff-B ((t (:background ,zenburn-bg-05))))
       `(ediff-odd-diff-C ((t (:background ,zenburn-bg-05))))


       `(font-lock-comment-face ((t (:foreground ,zenburn-fg-2))))
       `(font-lock-comment-delimiter-face ((t (:foreground ,zenburn-fg-2))))
       `(font-lock-doc-face ((t (:foreground ,zenburn-green-1))))

       `(ledger-font-xact-highlight-face ((t (:background ,zenburn-bg+05))))
       ;; org mode
       `(org-checkbox ((t (:foreground ,zenburn-fg+1 :weight bold))))
       `(org-link ((t (:foreground ,zenburn-yellow-2 :underline nil :bold t))))))))

(use-package doom-themes
  :ensure t
  :custom
  (doom-themes-enable-bold t)
  (doom-themes-enable-italic t)
  (doom-themes-padded-modeline t)
  :config
  (load-theme 'doom-one t)
  (custom-set-faces
   ;; carbon background
   `(default    ((t (:background "#282828"))))
   `(fringe     ((t (:background "#282828"))))
   `(region     ((t (:background "#333333"))))
   ;; doom-one's hl-line (#21242b) is darker than the carbon bg and
   ;; barely visible; lifted so the current line stands out.
   `(hl-line    ((t (:background "#3e4451" :extend t))))

   ;; doom-one's font-lock-type-face (struct/class/type names) is a very
   ;; saturated gold (#ECBE7B) that jumps out too much on the carbon bg;
   ;; muted down while staying in the same yellow family.
   `(font-lock-type-face ((t (:foreground "#C9A873" :weight medium))))

   `(font-lock-comment-delimiter-face ((t (:inherit font-lock-comment-face))))
   ;; doom-one sets its own darker gray for docstrings, so Python docstrings
   ;; looked dimmer than Go doc comments; match the comment color.  The theme's
   ;; foreground must be unset explicitly or it wins over the inherited one.
   `(font-lock-doc-face               ((t (:inherit font-lock-comment-face :foreground unspecified))))

   ;; carbon modeline (darker than background, not pure black)
   ;; :box color must be set explicitly too -- doom-one's padding box
   ;; keeps its own bluish color otherwise, since we don't override it.
   `(mode-line          ((t (:background "#1B1B1B" :box (:line-width 4 :color "#1B1B1B")))))
   `(mode-line-active   ((t (:background "#1B1B1B" :box (:line-width 4 :color "#1B1B1B"))))) ;; Emacs 29+
   `(mode-line-inactive ((t (:background "#1B1B1B" :box (:line-width 4 :color "#1B1B1B")))))

   `(forge-pullreq-draft        ((t (:foreground "#7f7f7f" :bold t))))
   `(forge-pullreq-open         ((t (:foreground "#7cb87c" :bold t))))
   `(forge-pullreq-merged       ((t (:foreground "#9b88c9" :bold t))))
   `(forge-pullreq-rejected     ((t (:foreground "#cc9393" :bold t))))

   ;; orderless: highlight matches with foreground only
   `(orderless-match-face-0 ((t (:background unspecified))))
   `(orderless-match-face-1 ((t (:background unspecified))))
   `(orderless-match-face-2 ((t (:background unspecified))))
   `(orderless-match-face-3 ((t (:background unspecified))))

   ;; magit
   `(magit-section-highlight       ((t (:inherit nil))))
   `(magit-diff-added              ((t (:background unspecified :foreground "#7a9d4d" :extend t :bold nil))))
   `(magit-diff-added-highlight    ((t (:background "#303030" :foreground "#7a9d4d" :extend t :bold nil))))
   `(magit-diff-removed            ((t (:background unspecified :foreground "#bc4d44" :extend t :bold nil ))))
   `(magit-diff-removed-highlight  ((t (:background "#303030" :foreground "#bc4d44" :extend t :bold nil ))))
   `(magit-diff-context            ((t (:background unspecified  :foreground unspecified))))
   `(magit-diff-context-highlight  ((t (:background "#303030"  :foreground "#bbc2cf")))) ;; este !!
   ;; White text instead of doom-one's near-black; the selected heading needs a
   ;; darker purple than the theme's for it to be readable.
   `(magit-diff-hunk-heading           ((t (:background "#4e4f67" :foreground "#ffffff" :extend t))))
   `(magit-diff-hunk-heading-highlight ((t (:background "#6c62b5" :foreground "#ffffff" :extend t :bold nil))))
   ;; diff
   `(diff-added    ((t (:background unspecified :foreground "#7a9d4d" :extend t :inherit nil :bold nil))))
   `(diff-removed  ((t (:background unspecified :foreground "#bc4d44" :extend t :inherit nil :bold nil))))
   `(diff-refine-added   ((t ( :foreground "#a0c66d"  :inverse-video nil :bold nil))))
   `(diff-refine-removed ((t ( :foreground "#e67e7d" :inverse-video nil :bold nil))))
   ;; org blocks: same background as the buffer, delimited by thin gray lines
   `(org-block ((t (:extend t :background unspecified))))
   `(org-block-begin-line ((t (:inherit nil :extend t :background unspecified :foreground "#555555" :underline "#3a3a3a"))))
   `(org-block-end-line ((t (:inherit org-block-begin-line :extend t :underline nil :overline "#3a3a3a"))))
   ;; ediff
   `(ediff-current-diff-A        ((t (:background "#303030" :foreground "#bc4d44" :extend t))))
   `(ediff-current-diff-B        ((t (:background "#303030" :foreground "#7a9d4d" :extend t))))
   `(ediff-current-diff-C        ((t (:background "#303030" :foreground "#b08850" :extend t))))
   `(ediff-current-diff-Ancestor ((t (:background "#303030" :foreground unspecified :extend t))))
   `(ediff-fine-diff-A           ((t (:background unspecified :foreground "#e67e7d" :inverse-video nil :bold t))))
   `(ediff-fine-diff-B           ((t (:background unspecified :foreground "#a0c66d" :inverse-video nil :bold t))))
   `(ediff-fine-diff-C           ((t (:background unspecified :foreground "#d4a85c" :inverse-video nil :bold t))))
   `(ediff-fine-diff-Ancestor    ((t (:background unspecified :foreground unspecified :inverse-video nil :bold t))))
   `(ediff-even-diff-A           ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-even-diff-B           ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-even-diff-C           ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-even-diff-Ancestor    ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-odd-diff-A            ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-odd-diff-B            ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-odd-diff-C            ((t (:background "#2c2f38" :foreground unspecified :extend t))))
   `(ediff-odd-diff-Ancestor     ((t (:background "#2c2f38" :foreground unspecified :extend t)))))
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))


(use-package doom-modeline
  :ensure t
  :custom
  (doom-modeline-height 22)
  :config
  (doom-modeline-mode 1))

(use-package spaceline
  :disabled
  :ensure t
  :config
  (use-package spaceline-config
    :config
    (spaceline-define-segment version-control
      "Show vc-mode in downcase"
      (when vc-mode
        (powerline-raw
         (s-trim (concat (downcase vc-mode)
                         (when (buffer-file-name)
                           (pcase (vc-state (buffer-file-name))
                             (`up-to-date " ")
                             (`edited  " Mod")
                             (`added " Add")
                             (`unregistered " ??")
                             (`removed " Del")
                             (`needs-merge " Con")
                             (`needs-update " Upd")
                             (`ignored " Ign")
                             (_ " Unk"))))))))

    (spaceline-define-segment workspace-number
      "Show windows config number always when use eyebrowse"
      (when (bound-and-true-p eyebrowse-mode)
        (let* ((wsc (length (eyebrowse--get 'window-configs)))
               (num (eyebrowse--get 'current-slot))
               (tag (when num (nth 2 (assoc num (eyebrowse--get 'window-configs)))))
               (str (if (and tag (< 0 (length tag)))
                        (format "%d:%s" num tag)
                      (when num (int-to-string num)))))
          (setq str (format "%s/%d" str wsc))
          (propertize str 'face 'bold))))



    (spaceline-compile)
    (spaceline-spacemacs-theme)))

(use-package vertico
  :ensure t
  :custom
  (vertico-count 10)
  (vertico-resize nil)
  (vertico-cycle nil) ;; Enable cycling for `vertico-next/previous'
  :bind (:map vertico-map
              ("C-<tab>" . minibuffer-complete)
              ("C-g"     . abort-minibuffers))
  :init
  (vertico-mode)
  ;; These commands list the last used first, so do not sort them again.
  (setq vertico-multiform-commands
        '((projectile-switch-to-buffer (vertico-sort-function . nil))
          (claude-code-ide-list-sessions (vertico-sort-function . nil))))
  (vertico-multiform-mode))

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :init
  ;; Vertico ranks repeated elements higher.  Keep only one entry of each, so
  ;; it sorts strictly by last use.
  (setq history-delete-duplicates t
        history-length 500)
  (savehist-mode))

(use-package marginalia
  :ensure t
  :after vertico
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))

  ;; :custom
  ;; (marginalia-annotators '(marginalia-annotators-heavy marginalia-annotators-light nil))
  :init
  (marginalia-mode))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless partial-completion basic)))

(use-package consult
  :ensure t
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-y" . yank)
         ("M-y" . consult-yank-from-kill-ring)
         ("M-g f" . consult-flycheck)
         ("M-g e" . consult-compile-error)
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flycheck)               ;; Alternative: consult-flycheck
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi))

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  (autoload 'projectile-project-root "projectile")
  (setq consult-project-function
        (lambda (_) (projectile-project-root))))


(use-package swiper
  :ensure t
  :config
  (setq ivy-re-builders-alist '((t  . ivy--regex-ignore-order)))
  :bind (("C-s" . swiper)
         (("C-S-s" . (lambda (&optional initial-input)
                       (interactive)
                       (let ((search-invisible nil))
                         (swiper initial-input)))))))




;; If there enough blanks before/after  the point then treat
;; them as a  "word"
(define-key global-map (kbd "C-<backspace>")
  (lambda (args)
    "First delete blanks before point if there is at least two blanks"
    (interactive "p")
    (if (looking-back "[ \t]\\{2,\\}" nil t)
        (replace-match "" nil nil)
      (delete-region (point) (progn (forward-word (- args)) (point))))))

(define-key global-map (kbd "M-d")
  (lambda (args)
    "First delete blanks after point if there is at least three blanks"
    (interactive "p")
    (if (looking-at "[ \t]\\{3,\\}")
        (replace-match "" nil nil)
      (delete-region (point) (progn (forward-word args) (point))))))

(use-package bookmark
  :defer t
  :custom
  (bookmark-set-fringe-mark nil))

(use-package move-text
  :ensure t
  :bind
  (("C-M-s-<up>" . move-text-up)
   ("C-M-s-<down>" . move-text-down)))


;; fix focus
(use-package frame
  :init
  ;; in gnome, stealing focus doesn't work correctly
  (add-hook 'after-make-frame-functions
            (lambda (frame) (interactive) (select-frame-set-input-focus frame))))

;; flashing when yanking
(use-package simple
  :after flash-region
  :config
  (setq-default indent-tabs-mode nil)
  (advice-add 'yank
              :around
              (lambda (origfn &rest args)
                "flashing after yanked text"
                (let ((beg (point)))
                  (apply origfn args)
                  (flash-region beg (point) 'highlight 0.1))))

  (defun ma/kill-line-or-region (beg end &optional region)
    "Kill line if no region is active"
    (interactive (list (mark) (point)))
    (if mark-active
        (kill-region beg end region)
      (let (beg end empty-line (cc (current-column)))
        (save-excursion
          (beginning-of-line)
          (if (= (progn (skip-chars-forward " \t") (point))
                 (progn (end-of-line) (point)))
              (setq empty-line t)))
        (if empty-line
            (progn
              (beginning-of-line)
              (kill-line)
              (move-to-column cc))
          (progn
            (back-to-indentation)
            (setq beg (point))
            (end-of-line)
            (skip-syntax-backward " ")
            (setq end (point))
            (kill-region beg end region))))))
  (define-key global-map (kbd "C-w") 'ma/kill-line-or-region))

(use-package misc-defuns
  :load-path "./defuns/"
  :init
  (global-set-key (kbd "C-o")           #'ma/open-line-and-indent)
  (global-set-key (kbd "<C-return>")    #'ma/open-line-below)
  (global-set-key (kbd "<C-S-return>")  #'ma/open-line-above)
  (global-set-key (kbd "<M-backspace>") #'ma/kill-line)
  (global-set-key (kbd "C-c e")         #'ma/eval-and-replace)
  (global-set-key (kbd "C-c j")         #'ma/join-line)
  (global-set-key (kbd "C-c J")         (lambda () (interactive) (ma/join-line t)))
  (global-set-key [remap kill-ring-save]  #'ma/kill-ring-save-line-or-region)
  (global-set-key (kbd "C-c C-SPC")     #'ma/jump-to-mark-skip-same-line))

(use-package flash-region
   :ensure t)

(use-package hl-todo
  :ensure t
  :hook
  (prog-mode . hl-todo-mode)
  (rust-mode . hl-todo-mode))

;; Ensure a server is running even when Emacs isn't started as a daemon,
;; so `emacsclient' (e.g. Claude Code's Ctrl+G) always has a socket.
(use-package server
  :config
  (unless (server-running-p)
    (server-start)))

;; notify when emacs is ready
;; I run emacs in server mode set a systemd units
(use-package notifications
  :init
  (add-hook 'after-init-hook #'(lambda ()
                                 (notifications-notify
                                  :title "Emacs"
                                  :body "I am ready to hack!"
                                  :urgency 'low))))

(delete-selection-mode)

(use-package recentf
  :config
  (run-at-time nil (* 10 60) (lambda () (let ((inhibit-message t)) (recentf-save-list))))
  (setq recentf-max-saved-items 100
        recentf-max-menu-items 15
        ;; disable recentf-cleanup on Emacs start, because it can cause
        ;; problems with remote files
        recentf-auto-cleanup 'never)
  (setq recentf-exclude
        '("/\\.emacs\\.d/\\(elpa/\\|backups/\\)"
          ".gitignore"))

  ;; recentf only notices files when they are opened or saved.
  (defun ma/recentf-track-focus (&rest _)
    "Move the file in the selected window to the top of the recent list."
    (with-current-buffer (window-buffer)
      (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
        (recentf-add-file buffer-file-name))))
  (add-hook 'window-selection-change-functions #'ma/recentf-track-focus)
  (add-hook 'window-buffer-change-functions #'ma/recentf-track-focus)

  (recentf-mode +1))

;; save backups
(setq
 backup-directory-alist '(("." . "~/.emacs.d/backups"))
 delete-old-versions -1
 version-control t
 vc-make-backup-files t
 auto-save-file-name-transforms '((".*" "~/.emacs.d/auto-save-list/" t)))

(use-package exec-path-from-shell
  :ensure t
  :config
  (dolist (var '("GOPATH" "PYTHONUSERBASE" "NVM_DIR"))
    (add-to-list 'exec-path-from-shell-variables var))
  (exec-path-from-shell-initialize)
  (add-to-list 'exec-path "~/.local/bin/")
  (add-to-list 'exec-path "/home/marcelo/.nvm/versions/node/v22.7.0/bin")
  (add-to-list 'exec-path (concat (getenv "PYTHONUSERBASE") "/bin")))


(use-package ethan-wspace
  :ensure t
  :diminish ethan-wspace-mode
  :init
  (setq mode-require-final-newline nil)
  (add-hook 'org-mode-hook       #'ethan-wspace-mode)
  (add-hook 'org-src-mode-hook   #'ethan-wspace-clean-all)
  (add-hook 'prog-mode-hook      #'ethan-wspace-mode)
  (add-hook 'markdown-mode-hook  #'ethan-wspace-mode)
  (add-hook 'LaTeX-mode-hook     #'ethan-wspace-mode)
  (add-hook 'yaml-ts-mode-hook   #'ethan-wspace-mode)
  (add-hook 'see-mode-hook       #'ethan-wspace-mode)
  (add-hook 'ledger-mode-hook    #'ethan-wspace-mode))


(use-package expreg
  :ensure t
  :bind (("C-*" . expreg-expand)
         ("C--" . expreg-contract))
  :config
  (defvar-keymap expreg-repeat-map
    "e" #'expreg-expand
    "d" #'expreg-contract)

  (put 'expreg-expand 'repeat-map 'expreg-repeat-map)
  (put 'expreg-contract 'repeat-map 'expreg-repeat-map)
  ;; The entry keys (C-* / C--) are not in the repeat map, so `repeat-check-key'
  ;; would refuse to activate it.
  (put 'expreg-expand 'repeat-check-key 'no)
  (put 'expreg-contract 'repeat-check-key 'no))
(use-package hydra
  :ensure t)

(use-package electric-pair-mode
  :diminish
  :hook (prog-mode text-mode markdown-mode rust-mode)
  :custom
  (electric-pair-pairs   '((?\" . ?\") (?\‘ . ?\’) (?\“ . ?\”) (?\` . ?\`))))


(use-package good-scroll
  :ensure t
  :diminish
  :bind (("M-p"   . good-scroll-down)
         ("M-n"   . good-scroll-up))
  :config
  ;; `good-scroll-step' is in pixels; on a tty a line is 1 "pixel", so the
  ;; default 80 would jump 80 lines.  Scroll a few lines there instead.
  (defvar ma/good-scroll-tty-lines 4
    "Lines `good-scroll' moves per step on text terminals.")
  (define-advice good-scroll-move (:filter-args (args) tty-step)
    "Scale the scroll step to `ma/good-scroll-tty-lines' on ttys."
    (if (display-graphic-p)
        args
      (cons (* (cl-signum (car args)) ma/good-scroll-tty-lines) (cdr args))))
  (good-scroll-mode 1))


(use-package uniquify
  :custom
  (uniquify-buffer-name-style    'reverse)
  (uniquify-separator            " • ")
  (uniquify-after-kill-buffer-p  t)
  (uniquify-ignore-buffers-re    "^\\*"))

(use-package yasnippet
  :ensure t
  :diminish yas-minor-mode
  :hook
  (tsx-ts-mode  . yas-minor-mode)
  (go-ts-mode   . yas-minor-mode)
  (python-ts-mode  . yas-minor-mode)
  (rust-mode . yas-minor-mode)
  (emacs-lisp-mode-hook . yas-minor-mode)
  (web-mode-hook . yas-minor-mode)

  :custom
  (yas-triggers-in-field t)

  :config
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/")
  (yas-reload-all))


(use-package saveplace
  :custom
  (save-place-file  "~/.emacs.d/saveplace")
  :init
  (save-place-mode))

(use-package markdown-mode
  :ensure t
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :custom
  (markdown-fontify-code-blocks-natively t))

(use-package edit-indirect
  :after markdown
  :ensure t)

(use-package projectile
  :ensure t
  :diminish
  :bind-keymap ("C-;"   . projectile-command-map)
  :bind (:map projectile-command-map
              ("s a" . consult-ripgrep)
              ("e"   . ma/projectile-recentf)
              (";"   . ma/projectile-switch-project-with-layout)
              (":"   . ma/projectile-switch-worktree-with-layout))


  :custom
  (projectile-indexing-method        'hybrid)
  (projectile-sort-order             'recently-active)
  (projectile-switch-project-action  #'ma/projectile-switch-project-transient)
  (projectile-project-search-path    '(("~/lab" . 2)))
  (projectile-find-dir-includes-top-level t)

  :config
  (require 'transient)
  ;; Projectile restores `default-directory' on `transient-exit-hook', which
  ;; also runs when entering a sub-prefix, so calling `magit-worktree' directly
  ;; ends up targeting the previous buffer's repo.  Run it from the project's
  ;; magit-status buffer instead.
  (transient-define-suffix ma/projectile-magit-worktree ()
    "Open `magit-worktree' for the project being switched to."
    :transient 'transient--do-replace
    (interactive)
    (magit-status-setup-buffer default-directory)
    (magit-worktree))

  (defun ma/projectile-recentf ()
    "Visit another project file, the last focused ones first.
Like `projectile-recentf', but keeps the completion UI from sorting the list."
    (interactive)
    (let* ((root (file-truename (projectile-acquire-root)))
           (current (and buffer-file-name
                         (file-relative-name buffer-file-name root))))
      (find-file (expand-file-name
                  (projectile-completing-read
                   "Recent files: "
                   (remove current (projectile-recentf-files))
                   :sort-function #'identity)
                  root))))

  (transient-define-prefix ma/projectile-switch-project-transient ()
    "Action to run after switching Projectile project."
    [("f" "Find file" projectile-find-file)
     ("e" "Recent files" ma/projectile-recentf)
     ("d" "Dired" projectile-dired)
     ("v" "Magit status" magit-status)
     ("w" "Worktrees" ma/projectile-magit-worktree)
     ("c" "Claude Code" ma/claude-code-ide-here)])

  ;; One window layout per project, kept in each frame's parameters.
  (defun ma/projectile--window-roots ()
    "Return the project root of each window in the frame, selected one first."
    (delq nil (mapcar (lambda (window)
                        (with-current-buffer (window-buffer window)
                          (when-let* ((root (projectile-project-root)))
                            (file-truename root))))
                      (window-list))))

  (defun ma/projectile--frame-project ()
    "Return the root of the project the frame is working on.
That is the last one switched to while some window still shows it, so
visiting a library file does not count as leaving it.  Otherwise, the one
shown in most windows."
    (let ((last (frame-parameter nil 'ma/project))
          (roots (ma/projectile--window-roots)))
      (if (member last roots)
          last
        (or (car (seq-sort-by (lambda (root) (seq-count (lambda (r) (equal r root)) roots))
                              #'> roots))
            last))))

  (defvar ma/projectile-recent-roots nil
    "Roots of the projects left, the last one first.  Saved by savehist.")
  (add-to-list 'savehist-additional-variables 'ma/projectile-recent-roots)

  (defun ma/projectile--by-access (projects)
    "Sort PROJECTS by last access, the never accessed ones at the end."
    (seq-sort-by (lambda (project)
                   (or (seq-position ma/projectile-recent-roots
                                     (file-name-as-directory (expand-file-name project)))
                       most-positive-fixnum))
                 #'< projects))

  (defun ma/projectile--single-window ()
    "Leave a single regular window, even if the selected one is a side window."
    ;; Same trick as `tab-bar-new-tab-to': only a new window is free of the
    ;; old one's parameters.
    (let ((ignore-window-parameters t)
          (window--sides-inhibit-check t))
      (set-window-parameter nil 'window-atom nil)
      (delete-other-windows)
      (split-window nil window-safe-min-width t)
      (delete-window)))

  (defun ma/projectile--start-layout (project previous)
    "Show the switch menu for PROJECT in a single window.
Go back to the window configuration PREVIOUS if nothing gets opened."
    (let ((buffer (window-buffer)))
      (letrec ((finish
                (lambda ()
                  (remove-hook 'transient-post-exit-hook finish)
                  (if (eq (window-buffer) buffer)
                      (set-window-configuration previous)
                    (set-frame-parameter nil 'ma/project (file-truename project))))))
        (condition-case err
            (progn
              (ma/projectile--single-window)
              (projectile-switch-project-by-name project)
              (add-hook 'transient-post-exit-hook finish))
          ((error quit)
           (set-window-configuration previous)
           (signal (car err) (cdr err)))))))

  (defun ma/projectile--switch-with-layout (project current &optional buffer)
    "Switch to PROJECT and bring back the windows it had in this frame.
CURRENT is the window configuration to save for the project being left.  It
must be taken before using the minibuffer, which resizes the windows.
If PROJECT has no layout yet, show BUFFER alone, or the switch menu if nil."
    (let* ((root (file-truename project))
           (layouts (frame-parameter nil 'ma/project-layouts))
           layout)
      (when-let* ((leaving (ma/projectile--frame-project)))
        (setq ma/projectile-recent-roots
              (cons leaving (delete leaving ma/projectile-recent-roots)))
        (setf (alist-get leaving layouts nil nil #'equal) current)
        (set-frame-parameter nil 'ma/project-layouts layouts))
      (setq layout (alist-get root layouts nil nil #'equal))
      (when layout
        ;; Drop the windows whose buffer was killed meanwhile.  The value
        ;; `delete' should do it, but Emacs 31.1.50 calls it as a function.
        (let ((window-restore-killed-buffer-windows
               (lambda (_frame entries _type)
                 (dolist (entry entries)
                   (ignore-errors (delete-window (car entry)))))))
          (set-window-configuration layout)))
      (cond
       ((and layout (member root (ma/projectile--window-roots)))
        (set-frame-parameter nil 'ma/project root))
       (buffer
        (ma/projectile--single-window)
        (set-window-buffer nil buffer)
        (set-frame-parameter nil 'ma/project root))
       (t (ma/projectile--start-layout project current)))))

  (defun ma/projectile-switch-project-with-layout ()
    "Switch to a project and bring back the windows it had in this frame.
The current windows are saved for the project being left.  The first time,
start with a single window showing what is chosen in the menu."
    (interactive)
    (let ((current (current-window-configuration)))
      (ma/projectile--switch-with-layout
       (projectile-completing-read "Switch to project with layout: "
                                   (ma/projectile--by-access
                                    (projectile-relevant-known-projects))
                                   :sort-function #'identity
                                   :category 'projectile-project)
       current)))

  (defun ma/projectile-switch-worktree-with-layout ()
    "Like `ma/projectile-switch-project-with-layout', for this repo's worktrees."
    (interactive)
    (let* ((current (current-window-configuration))
           (root (projectile-acquire-root))
           (worktrees
            (cl-loop for worktree in (projectile-worktrees-from-git root)
                     for path = (plist-get worktree :path)
                     unless (or (plist-get worktree :prunable)
                                (file-equal-p path root))
                     collect (cons (abbreviate-file-name path)
                                   (plist-get worktree :label)))))
      (unless worktrees
        (user-error "This repository has no other worktrees"))
      (ma/projectile--switch-with-layout
       (projectile-completing-read
        "Switch to worktree with layout: "
        (ma/projectile--by-access (mapcar #'car worktrees))
        :sort-function #'identity
        :annotation-function (lambda (path)
                               (when-let* ((branch (cdr (assoc path worktrees))))
                                 (format " (%s)" branch)))
        :category 'projectile-worktree)
       current)))

  ;; projectile slows down tramp-mode
  ;; https://www.reddit.com/r/emacs/comments/320cvb/projectile_slows_tramp_mode_to_a_crawl_is_there_a/
  (define-advice projectile-project-root (:around (orig-fn &rest args) ignore-remote)
    "Ignore remote directories when finding project root."
    (unless (file-remote-p default-directory)
      (apply orig-fn args)))

  ;; Projects with a Taskfile use go-task instead of make.  Registered types
  ;; are consed to the front, so this wins over go/make/etc. detection.
  (projectile-register-project-type
   'taskfile '((:any "Taskfile.yml" "Taskfile.yaml"
                     "Taskfile.dist.yml" "Taskfile.dist.yaml"))
   :project-file 'none
   :compile "task"
   :test    "task test"
   :run     "task run")

  ;; Fix: the dired/dirvish buffer of ~/.emacs.d flickers every 2.5 seconds.
  ;; It was an endless loop:
  ;;   1. auto-revert refreshes the dired buffer.
  ;;   2. `dired-before-readin-hook' makes projectile save its known projects
  ;;      to ~/.emacs.d/projectile-bookmarks.eld, even if nothing changed.
  ;;   3. That write modifies ~/.emacs.d, so auto-revert goes back to 1.
  ;; Saving only when the list changes breaks the loop.
  (define-advice projectile-save-known-projects (:before-while (&rest _) only-if-changed)
    "Skip the save when the known projects have not changed."
    (not (equal projectile-known-projects projectile-known-projects-on-file)))

  (add-to-list 'projectile-other-file-alist '("tsx"   . ("sass" "scss" "css")))
  (add-to-list 'projectile-other-file-alist '("scss"  . ("tsx" "ts")))
  (add-to-list 'projectile-other-file-alist '("sass"  . ("tsx" "ts")))
  (add-to-list 'projectile-other-file-alist '("css"  . ("tsx" "ts")))

  (projectile-mode))

(use-package wgrep
  :ensure t
  :diminish)


(use-package ispell
  :custom
  (ispell-program-name  "hunspell")
  (ispell-dictionary "es_CL,en_US")
  :config
  (ispell-set-spellchecker-params)
  (ispell-hunspell-add-multi-dic "es_CL,en_US"))

(use-package flyspell
  :diminish
  :bind (:map flyspell-mode-map
              ("C-,"   . nil)
              ("C-."   . nil)
              ("C-c $" . nil)
              ("C-;"   . nil))
  :hook
  (org-mode      . flyspell-mode)
  (markdown-mode . flyspell-mode)
  (prog-mode     . flyspell-prog-mode)
  (yaml-ts-mode  . flyspell-prog-mode)
  (pest-mode     . flyspell-prog-mode)

  :config
  (add-hook 'prog-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  (add-hook 'yaml-ts-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  (add-hook 'python-ts-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  (add-hook 'jtsx-tsx-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  (add-hook 'jtsx-jsx-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  (add-hook 'pest-mode-hook (lambda () (setq flyspell-persistent-highlight nil)))
  )

(use-package flyspell-correct
  :ensure t
  :bind (:map flyspell-mode-map ("C-c W" . flyspell-correct-wrapper)))

(use-package flyspell-correct-popup
  :ensure t
  :custom
  (flyspell-correct-interface #'flyspell-correct-popup))

(use-package autorevert
  ;; :hook ((dired-mode) . auto-revert-mode)
  :diminish auto-revert-mode
  :custom
  (auto-revert-verbose  nil)
  (auto-revert-avoid-polling t)
  (global-auto-revert-non-file-buffers t)
  (auto-revert-interval  0.5)

  :config
  (global-auto-revert-mode 1))

(use-package ediff
  :ensure nil
  :defer t
  :custom
  (ediff-show-ancestor nil)
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-split-window-function #'split-window-horizontally)
  :preface
  (defun ma/ediff-relative-buffer-name ()
    "Show magit revision buffers relative to the repo root."
    (when-let* (((bound-and-true-p magit-buffer-file-name))
                (root (magit-toplevel)))
      ;; Not a prefix: magit starts temporary buffer names with a space.
      (rename-buffer (string-replace root "" (buffer-name)) t)))
  :hook
  (ediff-prepare-buffer . ma/ediff-relative-buffer-name))

(use-package vc-git
  :custom
  (vc-git-resolve-conflicts nil))

(use-package magit
  :ensure t
  :defer t
  :bind (("C-c g" . magit-status)
         ("C-c d" . ma/magit-diff-buffer-file)
         :map magit-mode-map
         ;; Evita `magit-reset-quickly' por accidente.
         ("x" . nil)
         :map magit-log-mode-map
         ("M-RET" . ma/magit-show-commit-same-window)
         :map magit-section-mode-map
         ("M-e" . ma/magit-section-forward-parent)
         ("M-a" . ma/magit-section-backward-parent))
  :hook (magit-log-mode . hl-line-mode)
  :custom
  ;; (magit-auto-revert-mode nil)
  ;; (global-auto-revert-mode nil)
  (magit-auto-revert-immediately t)
  (magit-save-repository-buffers          'dontask)
  (magit-display-buffer-function          'magit-display-buffer-same-window-except-diff-v1)
  (magit-section-visibility-indicators     nil)
  (magit-diff-adjust-tab-width            t)
  (magit-diff-refine-hunk                 'all)
  (magit-copy-revision-abbreviated        t)
  (magit-section-initial-visibility-alist '((untracked . show)
                                            (unstaged  . show)
                                            (staged    . show)
                                            (pullreqs   . show)
                                            (unpushed    . show)))

  :preface
  (defun ma/display-buffer-same-windows (buffer)
    (display-buffer buffer '(display-buffer-same-window)))

  (defun ma/magit-diff-buffer-file ()
    (interactive)
    (let ((magit-display-buffer-function  #'ma/display-buffer-same-windows))
      (magit-diff-buffer-file)))

  (defun ma/magit-show-commit-same-window ()
    "Show the commit at point in the current window, replacing the log."
    (interactive)
    (let ((magit-display-buffer-function #'ma/display-buffer-same-windows))
      (call-interactively #'magit-show-commit)))


  (defun ma/magit-section-forward-parent ()
    "Move to the next sibling section; from a hunk, to the next file."
    (interactive)
    (when (magit-section-match 'hunk)
      (magit-section-up))
    (magit-section-forward-sibling))

  (defun ma/magit-section-backward-parent ()
    "Move to the previous sibling section; from a hunk, to the previous file."
    (interactive)
    (when (magit-section-match 'hunk)
      (magit-section-up))
    (magit-section-backward-sibling))

  (defun ma/magit-read-worktree-directory (prompt commit)
    "Read the directory for a new worktree, placed under REPO-wtrees/.
REPO is the main checkout, so the location is the same whether the
command runs from the main checkout or from inside another worktree.
The REPO-wtrees/ directory is created if missing.  COMMIT (the branch
or revision being checked out) is offered as the initial name, with
`/' replaced by `-'.

Installed as `magit-read-worktree-directory-function', which is what
both create commands, `magit-worktree-checkout' and
`magit-worktree-branch', call to ask for the directory.  Forge's
`forge-checkout-worktree' uses it too, via
`ma/forge-read-worktree-directory'."
    ;; `magit-list-worktrees' always returns the main checkout first,
    ;; even when called from inside a worktree.  For example, from
    ;; either ~/code/repo/ or ~/code/repo-wtrees/feat-x/:
    ;;   (caar (magit-list-worktrees))  =>  "~/code/repo/"
    ;;   base                           =>  "~/code/repo-wtrees/"
    (let ((base (concat (directory-file-name (caar (magit-list-worktrees)))
                        "-wtrees/")))
      (make-directory base t)
      (read-directory-name prompt base nil nil
                           (and commit (string-replace "/" "-" commit)))))

  (defun ma/magit-worktree-delete-with-branch (worktree)
    "Delete WORKTREE and the local branch it has checked out.
Delegates to `magit-worktree-delete' and `magit-branch-delete', so it respects
`magit-delete-by-moving-to-trash', `magit-no-confirm', and the cleanup of
`pushRemote'/`pullRequestRemote'.  If the branch has a remote branch, offers
to delete it too.  Interactively uses the worktree under the cursor."
    (interactive
     (list (magit-completing-read "Delete worktree and its branch"
                                  (mapcar #'car (cdr (magit-list-worktrees)))
                                  nil t nil nil
                                  (magit-section-value-if 'worktree))))
    (let* ((worktrees (magit-list-worktrees))
           (primary   (file-name-as-directory (caar worktrees)))
           (config    (or (assoc worktree worktrees)
                          (seq-find (lambda (wt)
                                      (and (file-exists-p (car wt))
                                           (file-equal-p (car wt) worktree)))
                                    worktrees)))
           (branch    (nth 2 config))
           (remote    (and branch (magit-get-upstream-remote branch)))
           (remote-branch
            (and remote
                 (let ((merge (magit-get "branch" branch "merge")))
                   (and merge (string-prefix-p "refs/heads/" merge)
                        (substring merge 11)))))
           force)
      ;; Preguntar por la rama sin mergear ANTES de destruir nada: si el
      ;; usuario aborta, el worktree sigue intacto.
      (when (and branch (not (magit-branch-merged-p branch t)))
        (magit-confirm 'delete-unmerged-branch
          "Delete unmerged branch %s" nil nil (list branch))
        (setq force t))
      (magit-worktree-delete worktree)
      (if (file-exists-p worktree)
          (message "Worktree %s todavía existe; no se borró la rama" worktree)
        (let ((default-directory primary))
          (cond
           ((null branch)
            (message "Worktree borrado; HEAD estaba detached, no hay rama que borrar"))
           ((not (member branch (magit-list-local-branch-names)))
            (message "Worktree borrado; la rama %s ya no existe" branch))
           ((equal branch (magit-get-current-branch))
            (message "Worktree borrado; %s está checkouteada acá, no se borró" branch))
           (t
            (magit-branch-delete (list branch) force)
            (when (and remote-branch
                       (magit-confirm 'delete-branch-on-remote
                         (list "Borrar también %s/%s en el remoto" remote remote-branch)
                         nil t))
              (magit-run-git-async "push" "--delete" remote remote-branch))))))))

  :config
  (setq magit-read-worktree-directory-function
        #'ma/magit-read-worktree-directory)

  (transient-append-suffix 'magit-worktree "k"
    '("K" "Delete worktree and branch" ma/magit-worktree-delete-with-branch))

  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-unpushed-to-upstream
                          'magit-insert-unpushed-to-upstream-or-recent
                          'replace)

  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-recent-commits
                          'magit-insert-unpushed-to-upstream
                          'append))

(use-package git-commit
  :hook (git-commit-mode . git-commit-turn-on-flyspell))

(use-package magit-todos
  :ensure t
  :after magit
  :custom
  (magit-todos-exclude-globs '(".git" "project.org"))
  :config (magit-todos-mode 1))

(use-package forge
  :ensure t
  :after magit
  :custom-face
  (forge-pullreq-draft ((t (:inherit default :background unspecified :foreground "gray63" :bold t))))

  :config
  (defun ma/forge-read-worktree-directory (pullreq)
    "Read the directory for a worktree of PULLREQ, placed under REPO-wtrees/.
Installed as `forge-checkout-worktree-read-directory-function'."
    ;; Forge does not use `magit-read-worktree-directory-function': it
    ;; has its own variable, which only receives the PR.  Build the
    ;; prompt and suggested name the way Forge does ("#12 feat/x" ->
    ;; "12-feat-x") and let `ma/magit-read-worktree-directory' decide where.
    (let ((number (oref pullreq number)))
      (ma/magit-read-worktree-directory
       (format "Checkout #%s in new worktree: " number)
       (format "%s-%s" number (oref pullreq head-ref)))))

  (setq forge-checkout-worktree-read-directory-function
        #'ma/forge-read-worktree-directory)

  ;; Color open PRs by review state and show their reviewers.  Forge does not
  ;; fetch reviews, so ask GitHub for them and keep them in the `reviews' slot,
  ;; which Forge declares but does not use, as an alist of (LOGIN . STATE).
  (defface ma/forge-pullreq-approved '((t :foreground "#7cb87c"))
    "Open PR with an approval and no changes requested.")
  (defface ma/forge-pullreq-changes '((t :foreground "#c29a6b"))
    "Open PR with changes requested.")
  (defface ma/forge-pullreq-pending '((t :foreground "#7aa6c9"))
    "Open PR without a verdict yet.")

  ;; `latestReviews' has the comments but lacks whoever was asked again, and
  ;; `latestOpinionatedReviews' has only the verdicts, so both are needed.
  (unless (string-search "latestOpinionatedReviews"
                         (format "%S" forge--github-pullreqs-fragment))
    (setq forge--github-pullreqs-fragment
          `((,@(car forge--github-pullreqs-fragment)
             (latestReviews [(:edges t)] state (author __typename login))
             (latestOpinionatedReviews [(:edges t)] state (author __typename login))))))

  (define-advice forge--update-pullreq (:around (fn repo data &rest args) review-state)
    "Store the reviews of the PR in DATA, except those by bots or its author."
    (let ((pullreq (apply fn repo data args)))
      (when (assq 'latestOpinionatedReviews data)
        (let-alist data
          (let (reviews)
            (dolist (review (append .latestReviews .latestOpinionatedReviews))
              (let-alist review
                (unless (or (null .author.login)
                            (equal .author.__typename "Bot")
                            (equal .author.login (oref pullreq author)))
                  (setf (alist-get .author.login reviews nil nil #'equal)
                        (pcase .state
                          ("APPROVED"          'approved)
                          ("CHANGES_REQUESTED" 'changes)
                          (_                   'commented))))))
            (oset pullreq reviews (nreverse reviews)))))
      pullreq))

  (defun ma/forge--reviews (pullreq)
    "Return the reviews of PULLREQ as an alist of (LOGIN . STATE)."
    (let ((reviews (condition-case nil (oref pullreq reviews) (unbound-slot nil))))
      (and (listp reviews) reviews)))

  (define-advice forge--format-topic-title (:around (fn topic) review-state)
    "Color the title of an open, non-draft PR by its review state."
    (let ((title (funcall fn topic)))
      (when (and (forge-pullreq-p topic)
                 (eq (oref topic state) 'open)
                 (not (oref topic draft-p)))
        (let ((reviews (ma/forge--reviews topic)))
          (magit--add-face-text-property
           0 (length title)
           (cond ((rassq 'changes reviews)  'ma/forge-pullreq-changes)
                 ((rassq 'approved reviews) 'ma/forge-pullreq-approved)
                 (t                         'ma/forge-pullreq-pending))
           nil title)))
      title))

  (define-advice forge--insert-topic-labels (:after (topic &optional separate) reviewers)
    "In topic lists, add the reviewers of an open PR after its labels.
  Those who still have to review, or were asked to do it again, are gray."
    (when (and separate (forge-pullreq-p topic) (eq (oref topic state) 'open))
      (let* ((waiting (mapcar #'cadr (oref topic review-requests)))
             (reviews (seq-remove (lambda (r) (member (car r) waiting))
                                  (ma/forge--reviews topic))))
        (pcase-dolist (`(,login . ,state)
                       (append reviews (mapcar #'list waiting)))
          (insert " " (magit--propertize-face
                       (concat "@" login)
                       (pcase state
                         ('approved  'ma/forge-pullreq-approved)
                         ('changes   'ma/forge-pullreq-changes)
                         ('commented 'default)
                         (_          'shadow))))))))

  (define-advice forge--format-topic-line (:around (fn topic &optional width) note-icon)
    "In topic lists, start the line with an icon if TOPIC has a private note.
  The other lines get a blank instead, to keep the titles aligned."
    (let ((line (funcall fn topic width)))
      ;; Only the lists pass WIDTH.
      (if (not width)
          line
        (let ((note (oref topic note)))
          (concat (if note
                      (propertize (nerd-icons-mdicon "nf-md-note_text_outline"
                                                     :face 'warning)
                                  'help-echo note)
                    " ")
                  ;; The icon may be wider than a character.
                  (propertize " " 'display '(space :align-to 2))
                  line))))))

(use-package git-modes :ensure t :diminish)
(use-package git-timemachine :ensure t :diminish)
(use-package git-gutter :ensure t :diminish)

(use-package window
  :after hydra
  :init
  (defhydra hydra-window (global-map "C-x")
    "Some hydra for windows related command"
    ("<left>"  previous-buffer)
    ("<right>" next-buffer)
    ("^"       enlarge-window)
    ("}"       enlarge-window-horizontally))

  :custom
  (split-window-preferred-function #'ma/split-window-prefer-side-by-side)

  :config
  (defvar ma/split-min-width 67
    "Minimum body width of each window after a side-by-side split.")

  (defun ma/split-window-prefer-side-by-side (&optional window)
    "Split WINDOW side by side if each half keeps `ma/split-min-width' columns.
Otherwise defer to `split-window-sensibly'."
    (let* ((window (or window (selected-window)))
           (total (window-total-width window))
           (margins (window-margins window))
           ;; Margins are buffer-specific (e.g. magit-log's author/date
           ;; column), so they don't count as overhead of the new window.
           (overhead (- total (window-body-width window)
                        (or (car margins) 0) (or (cdr margins) 0)))
           (new-width (- (/ total 2) overhead)))
      (if (>= new-width ma/split-min-width)
          (ignore-errors (split-window window nil 'right))
        (split-window-sensibly window))))

  :bind (("s-x" . delete-window)
         ("s-c" . delete-other-windows)))

(use-package windmove
  :custom
  (windmove-create-window  t)

  :bind (("s-f"       . (lambda () (interactive) (windmove-right)))
         ("s-F"       . ma/show-current-after-move-to-right)
         ("s-s"       . (lambda () (interactive) (windmove-left)))
         ("s-S"       . ma/show-current-after-move-to-left)
         ("s-e"       . (lambda () (interactive) (windmove-up)))
         ("s-E"       . ma/show-current-after-move-to-up)
         ("s-d"       . (lambda () (interactive) (windmove-down)))
         ("s-D"       . ma/show-current-after-move-to-down)
         ("s-b"       . balance-windows))

  :config
  (defun ma/show-current-after-move-to (dir)
    (let ( (buff (window-buffer)))
      (windmove-do-window-select dir nil)
      (switch-to-buffer buff)))
  (defun ma/show-current-after-move-to-left ()
    (interactive)
    (ma/show-current-after-move-to 'left))
  (defun ma/show-current-after-move-to-right ()
    (interactive)
    (ma/show-current-after-move-to 'right))
  (defun ma/show-current-after-move-to-up ()
    (interactive)
    (ma/show-current-after-move-to 'up))
  (defun ma/show-current-after-move-to-down ()
    (interactive)
    (ma/show-current-after-move-to 'down)))

(use-package emmet-mode
  :ensure t
  :diminish
  :hook (web-mode tsx-ts-mode typescript-ts-mode))

(use-package web-mode
  :ensure t
  :bind (:map web-mode-map ("C-=" . web-mode-mark-and-expand))

  :mode
  (("\\.html?\\'"     . web-mode))

  :custom
  (web-mode-enable-current-element-highlight     t)
  (web-mode-enable-element-content-fontification t)
  (web-mode-enable-element-tag-fontification     t)
  (web-mode-markup-indent-offset                 2))

(use-package json-mode
  :ensure t
  :init
  (add-hook 'json-mode-hook
            (lambda ()
              (make-local-variable 'js-indent-level)
              (setq js-indent-level 2)))

  :mode (("\\.geojson\\'" . json-mode)
         ("\\.json\\'"    . json-mode)))


(use-package corfu
  :ensure t
  ;; (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  ;; (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  ;; (corfu-preselect 'prompt)      ;; Preselect the prompt
  ;; (corfu-on-exact-match nil)     ;; Configure handling of exact matches

  ;; Enable Corfu only for certain modes. See also `global-corfu-modes'.
  :bind (:map corfu-mode-map
              ("C-M-s-c" . completion-at-point)
              ("M-c" .  corfu-quick-complete))

  :hook ((prog-mode      . corfu-mode)
         (shell-mode     . corfu-mode)
         (eshell-mode    . corfu-mode)
         (rust-mode      . corfu-mode)
         (python-ts-mode . corfu-mode))

  :init
  ;; Recommended: Enable Corfu globally.  Recommended since many modes provide
  ;; Capfs and Dabbrev can be used globally (M-/).  See also the customization
  ;; variable `global-corfu-modes' to exclude certain modes.
  (global-corfu-mode)
  (corfu-indexed-mode)
  (corfu-popupinfo-mode))


(use-package embark
  :ensure t
  :bind
  (("s-t" . embark-act)         ;; pick some comfortable binding
   ;; ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  (setq embark-indicators
        '(embark-minimal-indicator
          embark-highlight-indicator))

  (setq embark-prompter 'embark-completing-read-prompter)

  ;; Show the Embark target at point via Eldoc. You may adjust the
  ;; Eldoc strategy, if you want to see the documentation from
  ;; multiple providers. Beware that using this can be a little
  ;; jarring since the message shown in the minibuffer can be more
  ;; than one line, causing the modeline to move up and down:

  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  ;; Add Embark to the mouse context menu. Also enable `context-menu-mode'.
  ;; (context-menu-mode 1)
  ;; (add-hook 'context-menu-functions #'embark-context-menu 100)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :ensure t ; only need to install it, embark loads it after consult if found
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))




;; ;; A few more useful configurations...
;; (use-package emacs
;;   :custom
;;   ;; TAB cycle if there are only few candidates
;;   ;; (completion-cycle-threshold 3)

;;   ;; Enable indentation+completion using the TAB key.
;;   ;; `completion-at-point' is often bound to M-TAB.
;;   (tab-always-indent 'complete)

;;   ;; Emacs 30 and newer: Disable Ispell completion function.
;;   ;; Try `cape-dict' as an alternative.
;;   (text-mode-ispell-word-completion nil)

;;   ;; Hide commands in M-x which do not apply to the current mode.  Corfu
;;   ;; commands are hidden, since they are not used via M-x. This setting is
;;   ;; useful beyond Corfu.
;;   (read-extended-command-predicate #'command-completion-default-include-p))


(use-package dired-x
  :custom
  (dired-omit-verbose       nil)
  (dired-omit-files      "^\\.")
  :init
  (add-hook 'dired-mode-hook
            (lambda ()
              (dired-omit-mode)
              (diminish 'dired-omit-mode))))

(use-package dired
  :bind (:map dired-mode-map
              ("<mouse-2>" . dired-mouse-find-file)
              ("K" . dired-kill-subdir))
  :custom
  (dired-dwim-target t)
  :config
  (setq dired-listing-switches
        "-l --almost-all --human-readable --group-directories-first --no-group")
  ;; this command is useful when you want to close the window of `dirvish-side'
  ;; automatically when opening a file
  (put 'dired-find-alternate-file 'disabled nil)

  (defun ma/dired-kill-subdir-goto-dir (fn &rest args)
    "Leave point on the directory line after killing its listing."
    (let ((dir (dired-current-directory)))
      (prog1 (apply fn args)
        (dired-goto-file (directory-file-name dir)))))
  (advice-add 'dired-kill-subdir :around #'ma/dired-kill-subdir-goto-dir))

(use-package wdired
  :after dired
  :bind (:map wdired-mode-map
              ;; if not, in kitty C-c + C-c don't work
              ("C-c C-[" . nil)
              ("C-c '" . wdired-change-to-wdired-mode)))




(use-package dirvish
  :ensure t
  :init
  (dirvish-override-dired-mode)
  :custom
  (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/"                    "Home")
     ("D" "~/downloads/"          "Downloads")
     ("d" "~/documents/"          "Documents")
     ("l" "~/lab/"                "Lab")))
  ;; :bind ("C-c f" . dirvish)
  :bind (:map dirvish-mode-map                ; Dirvish inherits `dired-mode-map'
              ("k"   . dired-up-directory)        ; So you can adjust `dired' bindings here
              ("?"   . dirvish-dispatch)          ; [?] a helpful cheatsheet
              ("a"   . dirvish-setup-menu)        ; [a]ttributes settings:`t' toggles mtime, `f' toggles fullframe, etc.
              ("f"   . dirvish-file-info-menu)    ; [f]ile info
              ("J"   . dirvish-quick-access)      ; [o]pen `dirvish-quick-access-entries'
              ("s"   . dirvish-quicksort)         ; [s]ort flie list
              ("r"   . dirvish-history-jump)      ; [r]ecent visited
              ("l"   . dirvish-ls-switches-menu)  ; [l]s command flags
              ("v"   . dirvish-vc-menu)           ; [v]ersion control commands
              ("*"   . dirvish-mark-menu)
              ("y"   . dirvish-yank-menu)
              ("/"   . dirvish-narrow)
              ("^"   . dirvish-history-last)
              ("TAB" . dirvish-subtree-toggle)
              ("M-f" . dirvish-history-go-forward)
              ("M-b" . dirvish-history-go-backward)
              ("M-e" . dirvish-emerge-menu))
  :config
  (global-set-key (kbd "C-c f") 'dirvish)
  ;; (dirvish-peek-mode)             ; Preview files in minibuffer
  ;; (dirvish-side-follow-mode)      ; similar to `treemacs-follow-mode'
  (setq dirvish-mode-line-format
        '(:left (sort symlink) :right (omit yank index)))
  (setq dirvish-attributes           ; The order *MATTERS* for some attributes
        '(vc-state subtree-state nerd-icons collapse file-time file-size)
        dirvish-side-attributes
        '(vc-state nerd-icons collapse file-size))
  ;; open large directory (over 20000 files) asynchronously with `fd' command
  (setq dirvish-large-directory-threshold 20000)

  (defun ma/dired-hide-truncation-mark ()
    "Hide the `$' that marks cut lines where there are no fringes (ttys)."
    (setq buffer-display-table (or buffer-display-table (make-display-table)))
    (set-display-table-slot buffer-display-table 'truncation ?\s))
  (add-hook 'dired-mode-hook #'ma/dired-hide-truncation-mark)

  (defun ma/dirvish-render-per-window (render window &optional selected)
    "Call RENDER so that its overlays only apply to WINDOW.
Otherwise windows showing the same buffer share the last rendered highlight."
    (with-current-buffer (window-buffer window)
      (let ((others (remq window (get-buffer-window-list nil nil t))))
        (cl-flet ((ovs ()
                    (cl-loop for ov in (overlays-in (point-min) (point-max))
                             for prop = (seq-find (lambda (p) (overlay-get ov p))
                                                  '(dirvish-a-ov dirvish-l-ov dirvish-r-ov))
                             when prop collect (cons ov prop))))
          ;; RENDER's cleanup only removes overlays whose PROP is t.
          (pcase-dolist (`(,ov . ,prop) (ovs))
            (when (memq (overlay-get ov 'window) others)
              (overlay-put ov prop 'other)))
          (unwind-protect
              (funcall render window selected)
            (pcase-dolist (`(,ov . ,prop) (ovs))
              (cond ((eq (overlay-get ov prop) 'other) (overlay-put ov prop t))
                    ((null (overlay-get ov 'window)) (overlay-put ov 'window window)))))))))
  (advice-add 'dirvish--render-attrs :around #'ma/dirvish-render-per-window))


(use-package deft
  :ensure t
  :bind ([f2] . ma/deft-in-new-frame)
  :custom
  (deft-directory "~/syncthing/org/deft")
  (deft-extensions '("org" "md" "markdown" "txt" "text"))
  :config
  (defun ma/deft-in-new-frame (&optional arg)
    "Launch deft in a new frame"
    (interactive "P")
    (if (not arg)
        (deft)
      (select-frame (make-frame-command))
      (deft))))

(use-package rainbow-mode
  :ensure t)

(use-package google-translate
  :ensure t
  :bind ("C-c v" . google-translate-smooth-translate)
  :init
  (use-package google-translate-smooth-ui)
  (setq google-translate-translation-directions-alist '(("en" . "es") ("es" . "en")))
  (defun google-translate--search-tkk () "Search TKK." (list 430675 2721866130)))

(use-package multiple-cursors
  :ensure t
  :bind (("C->"     . mc/mark-next-like-this)
         ("C-<"     . mc/mark-previous-like-this)
         ("C-c C->" . mc/mark-next-like-this-word))
  :init
  (global-unset-key (kbd "C-<down-mouse-1>")))

(use-package yaml-ts-mode
  :mode (("\\.yml\\'"  . yaml-ts-mode)
         ("\\.yaml\\'" . yaml-ts-mode)))

(use-package toml-mode
  :ensure t
  :mode ("\\.toml\\'" "/Pipfile\\'"))

(use-package subword
  :diminish
  :hook ((prog-mode) .  subword-mode))

;; (use-package go-mode
;;   :ensure t
;;   :bind (:map go-mode-map
;;               ("C-=" . (lambda () (interactive) (insert ":="))))
;;   :init
;;   (setq gofmt-command "goimports")
;;   (add-hook 'go-mode-hook
;;             (lambda ()
;;               (add-hook 'before-save-hook 'gofmt-before-save))))


(use-package reformatter
  :ensure t
  :hook
  (python-mode . ruff-format-on-save-mode)
  (python-ts-mode . ruff-format-on-save-mode)

  :config
  (reformatter-define ruff-format
    :program "ruff"
    :args `("format" "--stdin-filename" ,buffer-file-name "-")))

(use-package go-ts-mode
  :bind (:map go-ts-mode-map
              ("C-=" . (lambda () (interactive) (insert ":="))))
  :init
  (setq go-ts-mode-indent-offset 4)
  (add-hook 'go-ts-mode-hook
            (lambda ()
              (add-hook 'before-save-hook 'lsp-format-buffer nil t)
              (add-hook 'before-save-hook 'lsp-organize-imports nil t))))

(use-package pyvenv
  :ensure t
  :config
  (require 'pyvenv)

  (defun pyvenv-autoload ()
    (interactive)
    "auto activate venv directory if exists"
    (f-traverse-upwards (lambda (path)
                          (let ((venv-path (f-expand "venv" path)))
                            (when (f-exists? venv-path)
                              (pyvenv-activate venv-path))))))

  ;; (add-hook 'python-mode-hook 'pyvenv-autoload)
  (pyvenv-mode 1))

(use-package python
  :mode ("\\.py\\'" . python-ts-mode)
  :bind (:map python-ts-mode-map
              ("C-c C-n"   . ma/python-eval-current-line))

  :custom
  (python-eldoc-get-doc nil)
  (python-ts-indent-offset 4)
  (python-shell-interpreter "ipython")
  (python-shell-interpreter-args "--simple-prompt -i")

  :config
  (defun ma/python-eval-current-line (&optional keep)
    (interactive "P")
    (let ((beg (line-beginning-position))
          (end (line-end-position)))
      (python-shell-send-region beg end nil t)
      (unless keep
        (forward-line))))

  (defun ma/python-newline-advice (orig-fun &rest args)
    "A better newline for  python-mode.
this  advice  understand if  point  is  currently at  indentation
level, so when press RET, indentation level is keeps.  If point is not
at indentation  level the behavior  is the  same as if  press RET
which call (newline) command"
    (let ((levels (python-indent-calculate-levels))
          (cur    (current-column)))
      (if (member cur levels)
          (progn
            (funcall orig-fun)
            (indent-to-column cur))
        (apply orig-fun args))))

  (defun ma/python-shell-calculate-command-advice (orig-fun &rest args)
    "If ipython is not found in path use python"
    (if (executable-find  python-shell-interpreter)
        (apply orig-fun args)
      (let ((python-shell-interpreter "python3")
            (python-shell-interpreter-args "-i"))
        (apply orig-fun args))))

  ;; advising newline behavior in python mode
  (defvar nline-fn #'newline)
  (add-function :around nline-fn  #'ma/python-newline-advice)
  (define-key python-ts-mode-map (kbd "RET")  nline-fn)

  ;; advising if ipython not found then use  python3
  (advice-add 'python-shell-calculate-command :around #'ma/python-shell-calculate-command-advice))

(use-package py-isort
  :ensure t
  :hook (python-ts-mode . ma/py-isort-buffer)
  :preface
  (defun ma/py-isort-buffer ()
    (add-hook 'before-save-hook
              'py-isort-buffer nil 'local)))


(use-package popper
  :ensure t
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))

  :custom
  (popper-window-height 0.4)

  :init
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "Output\\*$"
          "\\*Async Shell Command\\*"
          "\\*Google Translate\\*"
          "*Agenda Commands*"
          "*Org Select*"
          help-mode
          inferior-python-mode
          compilation-mode
          flycheck-error-list-mode
          ))

  (setq popper-reference-buffers
      (append popper-reference-buffers
              '("^\\*eshell.*\\*$" eshell-mode
                "^\\*shell.*\\*$"  shell-mode
                "^\\*term.*\\*$"   term-mode)))


  (popper-mode +1)
  (popper-echo-mode +1))



(use-package xref
  :bind (("C-." . xref-find-definitions)
         ("M-." . xref-find-definitions-other-window)
         ("C-," . xref-go-back)))


(use-package lsp-mode
  :ensure t
  :diminish
  :hook
  (go-ts-mode . lsp-deferred)
  (python-ts-mode . lsp-deferred)
  (c-mode . lsp-deferred)
  (c++-mode . lsp-deferred)
  (ess-r-mode . lsp-deferred)
  (rust-mode . lsp-deferred)
  :commands (lsp lsp-deferred)
  :custom
  (lsp-completion-provider :none) ;; we use Corfu!
  (lsp-warn-no-matched-clients nil)
  (lsp-diagnostics-provider :flycheck)
  (lsp-diagnostics-disabled-modes '(python-ts-mode
                                    rust-mode))
  (lsp-signature-auto-activate nil)
  (lsp-enable-symbol-highlighting t)
  (lsp-modeline-diagnostics-enable t)
  (lsp-eldoc-render-all nil)
  (lsp-apply-edits-after-file-operations nil)
  (lsp-headerline-breadcrumb-enable nil)
  (lsp-enable-imenu nil)
  (lsp-clangd-binary-path "~/.src/LLVM-20.1.0-rc1-Linux-X64/bin/clangd")
  :init
  (add-hook 'lsp-completion-mode-hook
            (lambda ()
              (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
                    '(flex))))
  :config
  (dolist (face '(lsp-face-highlight-textual
                  lsp-face-highlight-read
                  lsp-face-highlight-write))
    (set-face-attribute face nil :background 'unspecified :foreground "#ffb454" :weight 'ultra-bold)))

(use-package cape
  :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-capf-buster))


(use-package lsp-lens
  :after lsp-lens
  :diminish)

(use-package lsp-ui
  :ensure t
  :commands lsp-ui-mode
  :bind-keymap ("C-c C-l" . lsp-command-map)
  :bind (:map lsp-mode-map
              ([remap xref-find-definitions] . lsp-ui-peek-find-definitions)
              ([remap xref-find-references]  . lsp-ui-peek-find-references)
              ("C-c C-l d"                   . lsp-ui-doc-show))
  :custom
  (lsp-ui-sideline-enable nil)
  (lsp-ui-doc-enable      nil)
  (lsp-ui-doc-position   'top)
  (lsp-ui-doc-max-height  39)
  (lsp-ui-peek-peek-height 35)
  :custom-face
  ;; Sunken panel: darker than the carbon buffer bg (#282828, set in the
  ;; doom-themes :config above) so the posframe reads as a separate
  ;; surface. Reuses the same carbon/doom-one hexes as the rest of the
  ;; config (mode-line, org-block, magit/ediff highlight, diff reds)
  ;; instead of stock doom-one blues, so it matches the rest of the theme.
  (lsp-ui-peek-peek        ((t :background "#1B1B1B")))              ;; mode-line bg
  (lsp-ui-peek-list        ((t :background "#202020")))
  (lsp-ui-peek-header      ((t :background "#262A31" :foreground "#dfdfdf" :bold t))) ;; org-block-begin-line bg
  (lsp-ui-peek-selection   ((t :background "#303030" :foreground "#dfdfdf" :bold t))) ;; magit/ediff highlight bg
  (lsp-ui-peek-filename    ((t :foreground "#51afef" :bold t)))      ;; doom-one blue
  (lsp-ui-peek-line-number ((t :foreground "#5B6268")))
  (lsp-ui-peek-highlight   ((t :background unspecified :foreground "#e67e7d"
                               :bold t :box nil :inherit nil)))      ;; diff-refine-removed fg

  :config
  ;; Render the peek in a child frame (posframe) centered on the frame,
  ;; instead of the default inline overlay: it floats above all windows
  ;; (so a split frame doesn't confine it to one pane) and leaves the
  ;; buffer, point and scroll completely untouched.  Falls back to the
  ;; overlay on terminal frames, where child frames don't work.
  (require 'posframe)
  (defvar ma/lsp-ui-peek--posframe-buffer " *lsp-ui-peek-posframe*")

  (defun ma/lsp-ui-peek--peek-display (orig src1 src2)
    (if (posframe-workable-p)
        (-let* ((win-width (frame-width))
                ;; ~70/30 split like the stock overlay on a single
                ;; window: code on the left, file list on the right.
                (lsp-ui-peek-list-width (/ (* win-width 3) 10))
                (string (-some--> (-zip-fill "" src1 src2)
                          (--map (lsp-ui-peek--adjust win-width it) it)
                          (-map-indexed 'lsp-ui-peek--make-line it)
                          (-concat it (lsp-ui-peek--make-footer)))))
          (posframe-show ma/lsp-ui-peek--posframe-buffer
                         :string (mapconcat 'identity string "")
                         :min-width win-width
                         :poshandler #'posframe-poshandler-frame-center))
      (funcall orig src1 src2)))
  (advice-add 'lsp-ui-peek--peek-new :around #'ma/lsp-ui-peek--peek-display)

  (defun ma/lsp-ui-peek--peek-destroy (orig)
    (if (posframe-workable-p)
        (progn
          (posframe-hide ma/lsp-ui-peek--posframe-buffer)
          (setq lsp-ui-peek--last-xref nil))
      (funcall orig)))
  (advice-add 'lsp-ui-peek--peek-hide :around #'ma/lsp-ui-peek--peek-destroy)

  ;; lsp-ui-peek--show scrolls the window when there isn't enough room
  ;; below point for the inline overlay; the posframe doesn't need that.
  (defun ma/lsp-ui-peek--no-recenter (f &rest args)
    (if (posframe-workable-p)
        (cl-letf (((symbol-function 'recenter) #'ignore))
          (apply f args))
      (apply f args)))
  (advice-add 'lsp-ui-peek--show :around #'ma/lsp-ui-peek--no-recenter))

(use-package consult-flycheck
  :ensure t
  :diminish)

(use-package flycheck
  :ensure t
  :diminish
  :hook ((python-ts-mode rust-mode) . flycheck-mode)
  :custom
  (flycheck-display-errors-function  nil)
  (flycheck-relevant-error-other-file-minimum-level 'warning)
  (flycheck-highlighting-mode nil)
  (flycheck-annotate-current-line-style 'eol)
  (flycheck-annotate-other-lines-style nil)
  :init

  (defun my/rust-clippy-target-args ()
    "Extra `cargo clippy' flags to lint the target the buffer belongs to.
Clippy only lints the default targets (lib and bins), so files under
examples/, tests/ or benches/ are never compiled and report nothing."
    (let ((file (or buffer-file-name "")))
      (cond ((string-match-p "/examples/" file) '("--examples"))
            ((string-match-p "/benches/" file)  '("--benches"))
            ((string-match-p "/tests/" file)    '("--tests")))))


  (add-hook 'python-ts-mode-hook #'(lambda ()
                                  (setq-local flycheck-disabled-checkers '(python-mypy))
                                  (setq-local flycheck-checker 'python-ruff)))
  (add-hook 'rust-ts-mode-hook #'(lambda ()
                                     (setq-local flycheck-checker 'rust-clippy)
                                     (setq-local flycheck-rust-clippy-args
                                                 (my/rust-clippy-target-args))))

  :config
  ;; cargo clippy reports paths relative to the workspace root, but
  ;; flycheck-rust-manifest-directory returns the nearest Cargo.toml
  ;; (the member crate's), so warnings in workspace projects never
  ;; matched the buffer's file name and were silently dropped.
  ;;
  ;; Two ways to fix it -- enable one, not both:

  ;; (A) run cargo from the workspace root, so the relative paths resolve.
  ;;     Side effect: clippy checks every member of the workspace.
  ;; (setf (flycheck-checker-get 'rust-clippy 'working-directory)
  ;;       (lambda (_) (flycheck-rust-cargo-workspace-root)))

  ;; (B) keep cargo in the crate (only that package is checked) and rewrite
  ;;     the paths while parsing.  This is what upstream does for rust-cargo
  ;;     since commit a11c313; rust-clippy never got the same treatment.
  (setf (flycheck-checker-get 'rust-clippy 'error-filter)
        (lambda (errors)
          (let ((root (flycheck-rust-cargo-workspace-root)))
            (seq-do (lambda (err)
                      ;; crate level errors carry no filename
                      (when (flycheck-error-filename err)
                        (setf (flycheck-error-filename err)
                              (expand-file-name
                               (flycheck-error-filename err) root))))
                    (flycheck-rust-error-filter errors)))))

  (add-hook 'flycheck-mode-hook #'flycheck-annotate-mode))


(use-package posframe ;; for lsp-ui-peek
  :ensure t)

(use-package xterm-color
  :ensure t
  :diminish)


(use-package compile
  :custom
  (compilation-ask-about-save   nil)
  (compilation-scroll-output   'first-error)
  (compilation-environment  '("TERM=xterm-256color"))
  :config
  (defun ma/advice-compilation-filter (f proc string)
    (funcall f proc (xterm-color-filter string)))
  (advice-add 'compilation-filter :around #'ma/advice-compilation-filter)
  (add-to-list
   'compilation-error-regexp-alist-alist
   '(rust-panic
     "panicked at \\([^:\n]+\\):\\([0-9]+\\):\\([0-9]+\\)"
     1 2 3))
  (add-to-list 'compilation-error-regexp-alist 'rust-panic))


(use-package selected
  :ensure t
  :diminish selected-minor-mode
  :init

  (selected-global-mode 1)
  (add-hook 'magit-mode-hook
            (lambda () (selected-minor-mode -1)))


  (setq selected-org-mode-map (make-sparse-keymap))

  :bind (:map selected-keymap
              ("q" . selected-off)
              ("u" . upcase-region)
              ("l" . downcase-region)
              ("w" . kill-ring-save)
              ("W" . kill-region)
              ("y" . yank)
              ("g" . google-this-region)
              (";" . comment-dwim)
              ("i" . ispell-region)
              ;; ("s" . (lambda (beg end)
              ;;          (interactive "r")
              ;;          (setq mark-active nil)
              ;;          (consult-line (buffer-substring beg end))
              ;;          (selected-off)))
              ("s" . (lambda (beg end)
                       (interactive "r")
                       (setq mark-active nil)
                       (swiper (buffer-substring beg end))))

              :map selected-org-mode-map
              ("*" . (lambda () (interactive) (org-emphasize ?*)))
              ("/" . (lambda () (interactive) (org-emphasize ?/)))
              ("_" . (lambda () (interactive) (org-emphasize ?_)))
              ("=" . (lambda () (interactive) (org-emphasize ?=)))
              ("~" . (lambda () (interactive) (org-emphasize ?~)))
              ("+" . (lambda () (interactive) (org-emphasize ?+)))))

(use-package google-this
  :ensure t
  :diminish)

(use-package undo-tree
  :ensure t
  :diminish
  :init
  (global-undo-tree-mode)
  :custom
  (undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo")))
  (undo-tree-auto-save-history nil))


(use-package dotenv-mode
  :ensure t
  :diminish)

(use-package jtsx
  :ensure t
  :mode (("\\.jsx?\\'" . jtsx-jsx-mode)
         ("\\.tsx\\'" . jtsx-tsx-mode)
         ("\\.ts\\'" . jtsx-tsx-mode))
  :commands jtsx-install-treesit-language
  :hook
  (jtsx-tsx-mode        . hs-minor-mode)
  (jtsx-tsx-mode        . flycheck-mode)
  (jtsx-tsx-mode        . lsp-deferred)
  (jtsx-jsx-mode        . hs-minor-mode)
  (jtsx-jsx-mode        . flycheck-mode)
  (jtsx-jsx-mode        . lsp-deferred)
  (jtsx-typescript-mode . hs-minor-mode)
  (jtsx-typescript-mode . flycheck-mode)
  (jtsx-typescript-mode . lsp-deferred)

  :custom
  (typescript-ts-mode-indent-offset 4)
  (typescript-indent-level 4)
  (js-indent-level 4)
  :config
   (defun jtsx-bind-keys-to-mode-map (mode-map)
    "Bind keys to MODE-MAP."
    (define-key mode-map (kbd "C--") '(lambda () (interactive) (insert "=>"))))

  (defun jtsx-bind-keys-to-jtsx-jsx-mode-map ()
      (jtsx-bind-keys-to-mode-map jtsx-jsx-mode-map))

  (defun jtsx-bind-keys-to-jtsx-tsx-mode-map ()
      (jtsx-bind-keys-to-mode-map jtsx-tsx-mode-map))

  (add-hook 'jtsx-jsx-mode-hook 'jtsx-bind-keys-to-jtsx-jsx-mode-map)
  (add-hook 'jtsx-tsx-mode-hook 'jtsx-bind-keys-to-jtsx-tsx-mode-map)
 )

(use-package apheleia
  :ensure t
  :diminish
  :hook
  (tsx-ts-mode . apheleia-mode)
  (typescript-mode . apheleia-mode)
  (typescript-ts-mode . apheleia-mode))

(use-package verb
  :ensure t
  :diminish
  :init
  (with-eval-after-load 'org
    (define-key org-mode-map (kbd "C-c C-r") verb-command-map)))

(use-package editorconfig
  :ensure t)

(use-package jsonrpc
  :ensure t)

(use-package copilot
  :disabled
  :diminish copilot-mode
  :bind (("C-M-s-v" . copilot-complete)
         :map copilot-completion-map
         ("C-j" . copilot-accept-completion)
         ("C-n" . copilot-next-completion)
         ("C-f" . copilot-accept-completion-by-word)
         ("C-l" . copilot-accept-completion-by-line)
         ("C-b" . copilot-previous-completion))
  :hook ((web-mode           . copilot-mode)
         (css-mode           . copilot-mode)
         (sh-mode            . copilot-mode)
         (typescript-mode    . copilot-mode)
         (jtsx-tsx-mode      . copilot-mode)
         (jtsx-jsx-mode      . copilot-mode)
         (python-ts-mode     . copilot-mode)
         (go-ts-mode         . copilot-mode)
         (c-ts-mode          . copilot-mode)
         (rust-mode          . copilot-mode))
  :config
  (setq copilot-idle-delay  0)
  (set-face-attribute 'copilot-overlay-face nil
                      :inherit 'font-lock-comment-face
                      :family "DejaVu Sans Mono"
                      :slant 'italic))

(use-package crux
  :ensure t
  :bind ([remap move-beginning-of-line] . #'crux-move-beginning-of-line))


(use-package eyebrowse
  :ensure t
  :custom
  (eyebrowse-new-workspace  t)
  (eyebrowse-wrap-around    t)
  (eyebrowse-default-workspace-slot 1)

  :config
  (eyebrowse-mode 1)
  (defhydra hydra-eye (eyebrowse-mode-map "s-a")
    "eyebrowse"
    ("a"  eyebrowse-switch-to-window-config-1)
    ("s"  eyebrowse-switch-to-window-config-2)
    ("d"  eyebrowse-switch-to-window-config-3)
    ("f"  eyebrowse-switch-to-window-config-4)
    ("p"  projectile-switch-project)
    ("<left>"  eyebrowse-prev-window-config)
    ("<right>" eyebrowse-next-window-config))
  (hydra-set-property 'hydra-eye :verbosity 0))


(use-package org
  :bind (("C-c l" . org-store-link)
         :map org-mode-map
              ("C-," . nil))
  :config
  (setq org-startup-indented t)
  (setq org-log-into-drawer t)
  (setq org-special-ctrl-a/e t)
  (setq org-special-ctrl-k t)
  (setq org-log-into-drawer nil)
  (setq org-agenda-window-setup 'current-window)
  (setq org-emphasis-alist '(("*" (:inherit bold :bold t :foreground "#df6967"))
                             ("/" italic)
                             ("_" underline)
                             ("=" (:inherit org-verbatim :foreground "#8D8D8D"))
                             ("~" (:inherit org-code :foreground "#8D8D8D"))
                             ("+" (:strike-through t))))

  (setq org-todo-keywords
        '((sequence
           "TODO(t)" "DING(d)" "STOP(s)" "|" )
          (sequence
           "WAIT(w)" "|" )
          (type
           "|" "CANC(c)" "DONE(e)")))


  (setq org-enforce-todo-dependencies t)
  ;; Source - https://stackoverflow.com/a/78985108
  (defun ma/org-babel-detangle-no-buffer-pop-up (orig-fun &rest args)
    (save-excursion
      (let ((display-buffer-alist
             '((".*" (display-buffer-no-window) (allow-no-window . t)))))
        (apply orig-fun args))))
  (advice-add 'org-babel-detangle :around #'ma/org-babel-detangle-no-buffer-pop-up)

  (defun ma/org-link-choose-worktree (args)
    "Ask which worktree the link in ARGS should point to.
ARGS is the (LINK DESC) list `org-link--add-to-stored-links' receives.
Links into a linked git worktree break once it is deleted, so when the
link points into one, offer the main repo (the default) and the other
worktrees, and swap the root of the link for the chosen one."
    (pcase-let* ((`(,link ,desc) args)
                 (normalize (lambda (dir)
                              (file-name-as-directory
                               (abbreviate-file-name (expand-file-name dir)))))
                 (root (and (not (file-remote-p default-directory))
                            (locate-dominating-file default-directory ".git")))
                 (root (and root (funcall normalize root)))
                 ;; `.git' is a plain file in linked worktrees, so ordinary
                 ;; repos never pay for loading magit or running git.
                 ;; `magit-list-worktrees' returns the main checkout first.
                 (worktrees
                  (and root
                       (string-search root link)
                       (file-regular-p (expand-file-name ".git" root))
                       (require 'magit nil t)
                       (cl-loop for (path _ branch bare _ _ prunable)
                                in (magit-list-worktrees)
                                for main = t then nil
                                unless (or bare prunable)
                                collect (list (funcall normalize path)
                                              branch main)))))
      (if (or (null (cdr worktrees))
              ;; Already in the main checkout (e.g. a submodule).
              (and (nth 2 (car worktrees))
                   (file-equal-p root (caar worktrees))))
          args
        (let* ((relocate (lambda (dir) (string-replace root dir link)))
               (annotate
                (lambda (dir)
                  (pcase-let* ((`(,_ ,branch ,main) (assoc dir worktrees))
                               (new (funcall relocate dir))
                               (file (and (string-prefix-p "file:" new)
                                          (car (split-string (substring new 5)
                                                             "::")))))
                    (concat (format " (%s)" (or branch "detached"))
                            (and main " main repo")
                            (and (file-equal-p dir root) " current")
                            (and file (not (file-exists-p file))
                                 " [file not there]")))))
               (choice (completing-read
                        "Link to worktree: "
                        (completion-table-with-metadata
                         (mapcar #'car worktrees)
                         `((display-sort-function . identity)
                           (annotation-function . ,annotate)))
                        nil t nil nil (caar worktrees))))
          (list (funcall relocate choice)
                (and desc (string-replace root choice desc)))))))
  (advice-add 'org-link--add-to-stored-links
              :filter-args #'ma/org-link-choose-worktree))

(use-package org-contrib
  :ensure
  :after org
  :diminish
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((shell   . t)
     (js      . t)
     (R       . t)
     (sql     . t)
     (sqlite  . t)
     (python  . t)
     (ditaa   . t)
     (calc    . t)
     (ledger  . t))))


(use-package org-modern
  :ensure t
  :after org
  :defer t
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-todo-faces
   '(("TODO"      :background "#df6967" :foreground "#3f3f3f" :weight bold)
     ("WAIT"      :background "#e6b84e" :foreground "#3f3f3f" :weight bold)
     ("DING"      :background "#ef9c58" :foreground "#3f3f3f" :weight bold)
     ;; Still used by files with their own #+TODO line
     ("DOING"     :background "#ef9c58" :foreground "#3f3f3f" :weight bold)
     ("STOP"      :background "#e6b84e" :foreground "#3f3f3f" :weight bold)
     ("DONE"      :background "#8ccf8a" :foreground "#3f3f3f" :weight bold)
     ("DELEGATED" :background "#8ccf8a" :foreground "#3f3f3f" :weight bold)
     ("CANC"      :background "#7fbf7f" :foreground "#dcdccc" :weight bold)
     ("WANT"      :background "#5f5f5f" :foreground "#dcdccc" :weight bold)
     ("PENDING"   :background "#8a8a8a" :foreground "#3f3f3f" :weight bold)
     ("SUCCESS"   :background "#afd8af" :foreground "#3f3f3f" :weight bold)
     ("FAILED"    :background "#8c5353" :foreground "#dcdccc" :weight bold))))

(use-package org-capture
  :bind ("C-c x" . org-capture)
  :config

  (defun ma/org-ask-location ()
    (interactive)
    (let* ((org-refile-targets '((nil :maxlevel . 9)))
           (hd (condition-case nil
                   (car (org-refile-get-location "Headline" nil t))
                 (error (car org-refile-history)))))
      (goto-char (point-min))
      (outline-next-heading)
      (if (re-search-forward
           (format org-complex-heading-regexp-format (regexp-quote hd))
           nil t)
          (goto-char (point-at-bol))
        (goto-char (point-max))
        (or (bolp) (insert "\n"))
        (insert "* " hd "\n")))
    (end-of-line))

  (defun ma/git-main-worktree (dir)
    "Return the main worktree root when DIR is inside a linked git worktree.
Return nil when DIR is not in a worktree or is itself the main one.
`magit-list-worktrees' lists the main worktree first, so its first
entry points at the original checkout."
    (when (featurep 'magit)
      (let* ((default-directory dir)
             (main (caar (magit-list-worktrees)))
             (current (magit-toplevel)))
        (when (and main current (not (file-equal-p main current)))
          (file-name-as-directory main)))))

  (defun ma/project-backlog-file ()
    "Return the path to backlog.org at the root of the current project.
When inside a linked git worktree, prefer the backlog.org of the main
repository (the original checkout) so every worktree shares one backlog.
Falls back to `ma/capture-dir' when not inside a project."
    (let* ((root (or (projectile-project-root) ma/capture-dir))
           (main-root (ma/git-main-worktree root))
           (main-file (and main-root (expand-file-name "backlog.org" main-root))))
      (if (and main-file (file-exists-p main-file))
          main-file
        (expand-file-name "backlog.org" root))))

  (setq org-capture-templates
        `(("t" "Task"
           entry (file ,(concat ma/capture-dir "/task.org"))
           "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:" :empty-lines-before 2)

          ("f" "Feature"
           entry (file ,(concat ma/capture-dir "/features.org"))
           "* TODO %? :work:\n:PROPERTIES:\n:CREATED: %U\n:END:" :empty-lines-before 2)

          ("F" "Feedback"
           entry (file ,(concat ma/capture-dir "/feedback.org"))
           "* TODO %? :work:\n:PROPERTIES:\n:CREATED: %U\n:END:" :empty-lines-before 2)

          ("n" "Notes!"
           item
           (file+function ,(concat ma/capture-dir "/notes.org") ma/org-ask-location)
           "- %?")

          ("p" "Project")
          ("pt" "Task"
           entry (file+headline ma/project-backlog-file "Next tasks")
           "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:" :empty-lines-before 2)

          ("j" "Journal"
           item (file+olp+datetree ,(concat ma/capture-dir "/journal.org"))
           "%?" :tree-type day))))


(use-package org-agenda
  :bind ("C-c a" . org-agenda)
  :config
  (add-hook 'org-agenda-mode-hook #'hl-line-mode)

  ;; tags are bad aligned when display-line-numbers mode is enabled or
  ;; when   fringe  are   disabled,   the   former  happened   because
  ;; window-text-width  function  no  subtract the  columns  used  for
  ;; display-line-numbers and the latest are because the latest column
  ;; is not used for display text, in both cases tags appear truncated
  ;; at end of line in agenda views
  (advice-add 'org-agenda-align-tags
              :around
              (lambda (origfn &rest args)
                (if (fboundp 'line-number-display-width)
                    (cl-letf* ((winw (window-text-width))
                               (dlnw (line-number-display-width 'columns))
                               (lf (car (window-fringes)))
                               (rf (cadr (window-fringes)))
                               (maybe1 (if (or (zerop lf) (zerop rf))
                                           1
                                         0))
                               ((symbol-function 'window-text-width) (lambda (&optional _ _) (round (- winw dlnw maybe1)))))
                      (apply origfn args))
                  (apply origfn args))))


  ;; narrow item when go to it
  (advice-add 'org-agenda-goto :after
              (lambda (&rest args)
                (org-narrow-to-subtree)))

  (setq org-agenda-tags-column         82
        org-tags-column                82
        org-agenda-todo-list-sublevels nil
        org-agenda-block-separator (make-string org-tags-column ?=))


  (setq org-agenda-files
        (mapcar 'abbreviate-file-name
                (split-string
                 (shell-command-to-string (concat "find " ma/capture-dir " -type f -name \"*.org\"")) "\n" t)))

  (setq org-agenda-sorting-strategy
        '((agenda habit-down time-up priority-down category-keep)
          (todo priority-down category-down todo-state-up)
          (tags priority-down category-keep)
          (search category-keep)))

  (setq org-agenda-custom-commands
        `(("a" "Agenda for current day or week"
           ((agenda "")
            (tags "+pin"
                  ((org-use-tag-inheritance nil)
                   (org-agenda-sorting-strategy '(todo-state-down priority-down))))
            ))

          ("t" "All Task!" todo ""
           ((org-agenda-sorting-strategy '(todo-state-down priority-down))))

          ("j" "Journal" search "{[[:digit:]]\\{4\\}-[[:digit:]]\\{2\\}-}"
           ((org-agenda-sorting-strategy '(alpha-down))
            (org-use-tag-inheritance nil)
            (org-agenda-files (list ,(concat ma/capture-dir "/journal.org")))))

          ("n" "Browse Notes" ,(lambda (&rest _)
             (let* ((file (concat ma/capture-dir "/notes.org"))
                    (buf (find-file-noselect file))
                    (candidates
                     (with-current-buffer buf
                       (org-map-entries
                        (lambda ()
                          (let* ((pos (point))
                                 (heading (org-get-heading t t t t))
                                 (body (save-excursion
                                         (end-of-line)
                                         (buffer-substring-no-properties
                                          (point)
                                          (save-excursion (outline-next-heading) (point)))))
                                 (body-flat (string-trim
                                             (replace-regexp-in-string "\n" " " body))))
                            (cons (if (string-empty-p body-flat)
                                      heading
                                    (concat heading "  "
                                            (propertize body-flat 'face 'shadow)))
                                  pos)))))))
               (let* ((choice (completing-read "Notes: " (mapcar #'car candidates) nil t))
                      (pos (cdr (assoc choice candidates))))
                 (when pos
                   (switch-to-buffer buf)
                   (goto-char pos)
                   (org-show-context))))))

          ("c" "Coded related todos"
           ((tags-todo "+next")
            (tags-todo "+bug")
            (tags-todo "+fix")
            (tags-todo "+feat")
            (tags-todo "+refactor")
            (tags-todo "+check")
            (tags-todo "priorize")
            (tags-todo "+@code-bug-fix-feat-chore-refactor-check-next"))
           ((org-agenda-sorting-strategy '(todo-state-down priority-down)))))))


(use-package org-src
  :custom
  (org-src-preserve-indentation t))

(use-package org-download
  :ensure t
  :custom
  (org-download-method  'directory)
  (org-download-screenshot-method   "spectacle -br -o %s"))



(use-package orgit
  :ensure t
  :custom
  (orgit-log-save-arguments  t))

(use-package orglink
  :ensure t
  :diminish
  :custom
  (orglink-highlight-links '(bracket angle))
  :hook
  (ledger-mode . orglink-mode)
  (prog-mode   . orglink-mode)
  (rust-mode   . orglink-mode))

(use-package ob-async
  :ensure t
  :diminish )


(use-package avy
  :ensure t
  :bind (("C-M-s-e" . avy-goto-line)
         ("C-M-s-r" . avy-goto-end-of-line)
         ("C-M-s-f" . avy-goto-subword-1)
         ("C-M-s-g" . avy-goto-char-in-line))

  :custom-face
  (avy-goto-char-timer-face ((t (:inherit isearch))))

  :custom
  (avy-timeout-seconds 10.0) ;; confirm with RET
  (avy-indent-line-overlay t)

  :config
  ;; filter blank lines when use avy-goto-char
  (advice-add 'avy--line-cands
              :filter-return
              (lambda (lines)
                (save-excursion
                  (let (filtered)
                    (dolist (l lines filtered)
                      (let ((buffer (window-buffer (cdr l))))
                        (set-buffer buffer)
                        (goto-char (car l))
                        (unless  (string-blank-p (thing-at-point 'line))
                          (add-to-list 'filtered l))))))))

  ;; put overlays at end of line when using avy-goto-end-of-line
  (advice-add 'avy-goto-end-of-line
              :around
              (lambda (origfn &rest args)
                (let ((avy-style 'post))
                  (apply origfn args))))

  :init
  (global-set-key (kbd "C-z") nil))


(use-package c-ts-mode
  :mode ("\\.c\\'" . c-ts-mode)
  :config
  (setq c-ts-mode-indent-style  'k&r
        c-ts-mode-indent-offset 4)
)
(use-package clang-format
  :ensure t
  :diminish
  :config
  (add-hook 'c-ts-mode-hook
          (function (lambda ()
                      (add-hook 'before-save-hook
                              'clang-format-buffer nil 'local)))))

(use-package cmake-mode
  :ensure t
  :diminish)


(use-package winner
  :after hydra
  :custom
  (winner-dont-bind-my-keys t)

  :config
  (setq winner-boring-buffers
        '("*Completions*"
          "*Compile-Log*"
          "*inferior-lisp*"
          "*Fuzzy Completions*"
          "*Apropos*"
          "*dvc-error*"
          "*Help*"
          "*cvs*"
          "*Buffer List*"
          "*Ibuffer*"
          "\\*magit*"))
  (winner-mode 1)

  (defhydra hydra-winner (global-map "C-c")
    "Winner"
    ("p" (progn
           (winner-undo)
           (setq this-command 'winner-undo))
     "back")
    ("o" winner-redo "forward" :exit t :bind nil)))

(use-package eldoc
  :init
  :diminish
  :custom
  (eldoc-echo-area-use-multiline-p nil))


(use-package transpose-frame
  :ensure t
  :commands hydra-transpose-frame/body
  :after (hydra windmove)
  :init

  (defhydra hydra-transpose-frame (global-map "C-c o")
    "Frame comands"
    ("t" transpose-frame)
    ("v" flop-frame)
    ("-" flip-frame)))

(use-package rust-mode
  :ensure t
  :bind (:map rust-mode-map
              ("C-=" . (lambda () (interactive) (insert "=>"))))
  :custom
  (rust-format-on-save   t)
  (rust-rustfmt-switches '("--edition" "2024"))
  :init
  (setq rust-mode-treesitter-derive t))

(use-package pest-mode
  :ensure t
  :mode ("\\.pest\\'" . pest-mode))

(use-package ledger-mode
  :ensure t
  :mode ("\\.journal\\'"))

;; (use-package ollama-buddy
;;   :ensure t
;;   :bind ("C-c o" . ollama-buddy-menu))
(use-package sqlite-mode
  :config
  (defun ma/sqlite-view-file-magically ()
    "Runs `sqlite-mode-open-file' on the file name visited by the
current buffer, killing it.
taken from: https://christiantietze.de/posts/2024/01/emacs-sqlite-mode-open-sqlite-files-automatically/"
    (let ((file-name buffer-file-name))
      (kill-current-buffer)
      (sqlite-mode-open-file file-name)))

  (add-to-list 'magic-mode-alist '("SQLite format 3\x00" . ma/sqlite-view-file-magically)))


(use-package ghostel
  :ensure t
  :custom
  (ghostel-keymap-exceptions '("C-c" "C-x" "C-u" "C-h" "M-x" "M-:" "C-\\" "M-S-<f11>"))
  ;; Let Claude Code's copy-on-select (OSC 52) reach the kill ring and,
  ;; through Emacs' own OSC 52 in tty, the system clipboard.
  (ghostel-enable-osc52 t)
  :bind
  (:map ghostel-mode-map
   ("C-S-g" . ma/ghostel-send-C-S-g)
   ;; Close just this frame instead of killing the whole Emacs.
   ("C-x C-c" . delete-frame)
   :map ghostel-semi-char-mode-map
   ("C-k" . ma/ghostel-kill-line)
   ("C-/" . ma/ghostel-undo)
   ("C-_" . ma/ghostel-undo)
   ("<prior>" . ma/ghostel-page-up)
   ("<next>" . ma/ghostel-page-down))
  :config
  ;; Unbound, Emacs shift-translates C-S-g to C-g.  Send it as a kitty CSI-u
  ;; sequence (g=103, shift+ctrl=6) so Claude Code sees ctrl+shift+g.
  (defun ma/ghostel-send-C-S-g ()
    "Send ctrl+shift+g to the terminal as a CSI-u sequence."
    (interactive)
    (ghostel-send-string "\e[103;6u"))

  (defun ma/ghostel-kill-line ()
    "Send C-k to the terminal and save the killed text in the Emacs kill ring."
    (interactive)
    (when-let* ((pos ghostel--cursor-char-pos)
                ((<= pos (point-max)))
                (text (string-trim-right
                       (buffer-substring-no-properties
                        pos (save-excursion (goto-char pos) (line-end-position))))))
      (unless (string-empty-p text)
        (if (eq last-command 'ma/ghostel-kill-line)
            (kill-append text nil)
          (kill-new text))))
    (ghostel-send-key "k" "ctrl"))

  ;; With the kitty keyboard protocol on, the encoder sends C-/ as CSI-u,
  ;; which Claude Code doesn't read as undo.  The raw byte works everywhere.
  (defun ma/ghostel-undo ()
    "Send undo (C-_) to the terminal."
    (interactive)
    (ghostel-send-string "\C-_"))

  (defun ma/ghostel-page-scroll (button fallback)
    "Scroll 3 lines: send wheel BUTTON (4 up, 5 down) to apps that track
the mouse (e.g. Claude Code), else call FALLBACK with 3."
    (if (ghostel--mouse-tracking-p ghostel--term)
        (dotimes (_ 3)
          (ghostel--mouse-event ghostel--term 0 button (/ (window-body-height) 2) 0 0))
      (funcall fallback 3)))

  (defun ma/ghostel-page-up ()
    "Scroll the terminal up 3 lines."
    (interactive)
    (ma/ghostel-page-scroll 4 #'scroll-down-command))

  (defun ma/ghostel-page-down ()
    "Scroll the terminal down 3 lines."
    (interactive)
    (ma/ghostel-page-scroll 5 #'scroll-up-command)))

(use-package kkp
  :ensure t
  :diminish
  :config
  (global-kkp-mode +1))

(use-package volatile-highlights
  :ensure t
  :diminish
  :config
  (volatile-highlights-mode 1))

(use-package ligature
  :ensure t
  :config
  (ligature-set-ligatures 'prog-mode '("--" "---" "==" "===" "!=" "!==" "=!="
                              "=:=" "=/=" "<=" ">=" "&&" "&&&" "&=" "++" "+++" "***" ";;" "!!"
                              "??" "???" "?:" "?." "?=" "<:" ":<" ":>" ">:" "<:<" "<>" "<<<" ">>>"
                              "<<" ">>" "||" "-|" "_|_" "|-" "||-" "|=" "||=" "##" "###" "####"
                              "#{" "#[" "]#" "#(" "#?" "#_" "#_(" "#:" "#!" "#=" "^=" "<$>" "<$"
                              "$>" "<+>" "<+" "+>" "<*>" "<*" "*>" "</" "</>" "/>" "<!--" "<#--"
                              "-->" "->" "->>" "<<-" "<-" "<=<" "=<<" "<<=" "<==" "<=>" "<==>"
                              "==>" "=>" "=>>" ">=>" ">>=" ">>-"  "-<<" ">->" "<-<" "<-|"
                              "<=|" "|=>" "|->" "<->" "<~~" "<~" "<~>" "~~" "~~>" "~>" "~-" "-~"
                              "~@" "[||]" "|]" "[|" "|}" "{|" "[<" ">]" "|>" "<|" "||>" "<||"
                              "|||>" "<|||" "<|>" "..." ".." ".=" "..<" ".?" "::" ":::" ":=" "::="
                              ":?" ":?>" "//" "///" "/*" "*/" "/=" "//=" "/==" "@_" "__" "???"
                              "<:<" ";;;"))
  (global-ligature-mode t))


(use-package gptel
  :ensure t
  :diminish
  :config
  (setq gptel-model 'deepseek-flash
        gptel-backend
        (gptel-make-deepseek "DeepSeek"
          :stream t
          ;; `t' accepts any login; gptel only looks for "apikey" by default.
          :key (lambda () (gptel-api-key-from-auth-source "api.deepseek.com" t))))

  (setq gptel-system-prompt
        "You are a large language model living in Emacs and a helpful
assistant. Respond concisely. Hard-wrap prose at 70 columns. Never wrap code blocks, tables, headings or URLs and text like that.")
  ;; Keep the menu's `default' directive in sync.
  (setf (alist-get 'default gptel-directives) gptel-system-prompt)

  (setq gptel-default-mode 'org-mode
        ;; The model still reasons; its thinking is just not inserted.
        gptel-include-reasoning nil)
  ;; Top-level prompts, so the headings in the answer nest under them.
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "* "))

(cl-defmacro ma/claude-code-ide-define-provider
    (name &key base-url auth-host model small-model env)
  "Define command `claude-code-ide-NAME' to run Claude Code against another API.
The token is the auth-source password for AUTH-HOST.  ENV is an alist of extra variables."
  (let ((vars `(("ANTHROPIC_BASE_URL" . ,base-url)
                ("ANTHROPIC_MODEL" . ,model)
                ("ANTHROPIC_DEFAULT_OPUS_MODEL" . ,model)
                ("ANTHROPIC_DEFAULT_SONNET_MODEL" . ,model)
                ("ANTHROPIC_DEFAULT_HAIKU_MODEL" . ,small-model)
                ("CLAUDE_CODE_SUBAGENT_MODEL" . ,small-model)
                ,@env)))
    `(defun ,(intern (format "claude-code-ide-%s" name)) ()
       ,(format "Start `claude-code-ide' against the %s API." name)
       (interactive)
       (let* ((token (or (auth-source-pick-first-password :host ,auth-host)
                         (user-error "No API key for %s in auth-source" ,auth-host)))
              (process-environment
               (append (list (concat "ANTHROPIC_AUTH_TOKEN=" token))
                       ',(mapcar (lambda (var) (format "%s=%s" (car var) (cdr var))) vars)
                       process-environment)))
         (call-interactively #'claude-code-ide)))))

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :commands (ma/claude-code-ide-here)
  :bind (("C-c cm" . claude-code-ide-menu)
         ("C-c ct" . claude-code-ide-toggle)
         ("M-S-<f11>" . claude-code-ide-toggle)
         ("C-c ci" . claude-code-ide-insert-at-mentioned))
  :init
  (ma/claude-code-ide-define-provider deepseek
    :base-url "https://api.deepseek.com/anthropic"
    :auth-host "api.deepseek.com"
    :model "deepseek-flash[1m]"
    :small-model "deepseek-flash"
    :env (("CLAUDE_CODE_EFFORT_LEVEL" . "max")
          ("CLAUDE_CODE_AUTO_COMPACT_WINDOW" . "786432")))
  :config
  (claude-code-ide-emacs-tools-setup)
  (setq claude-code-ide-terminal-backend 'ghostel)
  (setq claude-code-ide-window-width 75)

  (defun ma/claude-code-ide-buffer-name (directory)
    "Return the Claude Code buffer name for DIRECTORY, as \"parent/dir\"."
    (let ((parts (split-string (abbreviate-file-name directory) "/" t)))
      (format "*claude[%s]*" (string-join (last parts 2) "/"))))
  (setq claude-code-ide-buffer-name-function #'ma/claude-code-ide-buffer-name)

  (define-advice doom-modeline-segment--buffer-info
      (:filter-return (text) claude-directory)
    "Give the directory in Claude Code buffer names its own color."
    (when (and (doom-modeline--active)
               (string-match "\\*claude\\[\\(.*\\)\\]\\*" text))
      (put-text-property (match-beginning 1) (match-end 1)
                         'face 'doom-modeline-project-dir text))
    text)

  (defun ma/claude-code-ide-trim-mode-line ()
    "Hide needless info from the mode line of Claude Code buffers."
    (when (string-prefix-p "*claude[" (buffer-name))
      (setq-local doom-modeline-enable-buffer-position nil
                  doom-modeline-buffer-encoding nil
                  mode-name ""
                  ;; The status dots already show it.
                  ghostel-program-status-functions
                  (remq 'ghostel-status-mode-line
                        (default-value 'ghostel-program-status-functions)))))
  (add-hook 'ghostel-mode-hook #'ma/claude-code-ide-trim-mode-line)

  ;; Dots in the mode line: is any Claude session done, working, blocked or failed?
  (defconst ma/claude-status-faces
    '((done . success) (working . font-lock-keyword-face)
      (blocked . warning) (error . error))
    "Face of each session state that gets a dot in the mode line.")

  (defun ma/claude-status--sessions ()
    "Return a list of (BUFFER STATE DETAIL) for each Claude Code session."
    (cl-loop
     for buffer in (buffer-list)
     when (and (string-prefix-p "*claude[" (buffer-name buffer))
               (claude-code-ide--buffer-session buffer))
     collect
     (let* ((records (mapcar #'cdr (buffer-local-value 'ghostel-program-status buffer)))
            (find (lambda (state)
                    (seq-find (lambda (r) (eq (plist-get r :state) state)) records)))
            (record (or (funcall find 'blocked) (funcall find 'error)
                        (cdr (assoc "" (buffer-local-value 'ghostel-program-status buffer)))))
            (kind (plist-get record :kind)))
       (list buffer
             (or (plist-get record :state) 'idle)
             (string-join (delq nil (list (and kind (symbol-name kind))
                                          (plist-get record :msg)))
                          ": ")))))

  (defun ma/claude-status--go (buffer)
    "Switch to the project layout of the Claude session in BUFFER and select it."
    (let* ((dir (claude-code-ide-mcp-session-project-dir
                 (claude-code-ide--buffer-session buffer)))
           (root (or (projectile-project-root dir) dir)))
      (ma/projectile--switch-with-layout root (current-window-configuration) buffer)
      (unless (get-buffer-window buffer)
        (claude-code-ide--display-buffer-in-side-window buffer))
      (when-let* ((window (get-buffer-window buffer)))
        (select-window window))))

  (defun ma/claude-status-switch (event &optional state)
    "Choose a Claude session, the ones needing attention first, and go to it.
Show a popup menu if EVENT is a click, else use the minibuffer.
With STATE, offer only the sessions in that state."
    (interactive (list last-nonmenu-event))
    (let* ((order '(blocked error done working idle))
           (sessions (seq-sort-by (lambda (s) (or (seq-position order (nth 1 s)) 9))
                                  #'< (seq-filter
                                       (lambda (s) (or (null state) (eq (nth 1 s) state)))
                                       (ma/claude-status--sessions))))
           (choices
            (mapcar (pcase-lambda (`(,buffer ,state ,detail))
                      (cons (format "%-8s %s%s" state
                                    (string-trim (buffer-name buffer) "\\*claude\\[" "\\]\\*")
                                    (if (string-empty-p detail) ""
                                      (concat "  " (truncate-string-to-width detail 60 nil nil t))))
                            buffer))
                    sessions))
           (current (current-window-configuration)))
      (unless choices
        (user-error "No Claude Code sessions"))
      (when-let* ((buffer
                   (if (mouse-event-p event)
                       (progn
                         (select-window (posn-window (event-start event)))
                         (x-popup-menu event (list "Claude Code" (cons "" choices))))
                     (cdr (assoc (completing-read
                                  "Claude session: "
                                  (lambda (string pred action)
                                    (if (eq action 'metadata)
                                        '(metadata (display-sort-function . identity))
                                      (complete-with-action action choices string pred)))
                                  nil t)
                                 choices)))))
        (set-window-configuration current)
        (ma/claude-status--go buffer))))

  (defun ma/claude-status--dot (state face count)
    "Return the dot for STATE: gray and inert if COUNT is zero, else in FACE."
    (if (zerop count)
        (propertize "●" 'face 'shadow)
      (propertize "●"
                  'face face
                  'mouse-face 'mode-line-highlight
                  'help-echo (format "Claude Code %s: %d\nmouse-1: choose a session"
                                     state count)
                  'local-map (define-keymap "<mode-line> <mouse-1>"
                               (lambda (event)
                                 (interactive "e")
                                 (ma/claude-status-switch event state))))))

  (defun ma/claude-status-dots ()
    "Return the mode-line dots, one per state in `ma/claude-status-faces'."
    (when-let* ((states (mapcar #'cadr (ma/claude-status--sessions))))
      (concat "["
              (mapconcat (pcase-lambda (`(,state . ,face))
                           (ma/claude-status--dot state face (seq-count (lambda (s) (eq s state)) states)))
                         ma/claude-status-faces " ")
              "] ")))

  ;; `time' is the rightmost segment of almost every doom-modeline layout.
  (define-advice doom-modeline-segment--time
      (:filter-return (text) claude-status)
    "Add the Claude Code status dots in the selected window."
    (if (doom-modeline--active)
        (concat text " " (ma/claude-status-dots))
      text))
  (add-hook 'ghostel-program-status-functions
            (lambda (&rest _) (force-mode-line-update t)) t)

  ;; Floating panel with the state of every Claude session.
  (defconst ma/claude-panel--buffer " *claude-panel*")

  (defvar ma/claude-panel-mode)

  (defvar ma/claude-panel--timer nil
    "Timer refreshing the panel, for sessions that open or close.")

  (defun ma/claude-panel--line (session)
    "Return the clickable panel line for SESSION, a (BUFFER STATE DETAIL) list."
    (pcase-let* ((`(,buffer ,state ,detail) session)
                 (go (lambda ()
                       (interactive)
                       (select-frame-set-input-focus
                        (or (frame-parent) (selected-frame)))
                       (when (buffer-live-p buffer)
                         (ma/claude-status--go buffer)))))
      (propertize
       (concat " "
               (propertize "●" 'face (alist-get state ma/claude-status-faces 'shadow))
               (format " %-8s %s" state
                       (string-trim (buffer-name buffer) "\\*claude\\[" "\\]\\*"))
               (unless (string-empty-p detail)
                 (propertize (concat "  " (truncate-string-to-width detail 40 nil nil t))
                             'face 'shadow))
               " ")
       'mouse-face 'highlight
       'keymap (define-keymap "<down-mouse-1>" #'ignore "<mouse-1>" go))))

  (defun ma/claude-panel--position (info)
    "Return the top right corner position for the posframe described by INFO.
Keep a margin of one character; offsets are pixels in graphical frames."
    (let ((margin (frame-char-height (plist-get info :parent-frame))))
      (cons (max 0 (- (plist-get info :parent-frame-width)
                      (plist-get info :posframe-width)
                      margin))
            margin)))

  (defvar-local ma/claude-panel--created nil
    "Time when the Claude session of this buffer was created.")

  (defvar-local ma/claude-panel--repo nil
    "Git directory shared by all the working trees of this session's repo.")

  (defun ma/claude-panel--mark-created ()
    "Record the creation time of a Claude session buffer."
    (when (string-prefix-p "*claude[" (buffer-name))
      (setq ma/claude-panel--created (float-time))))
  (add-hook 'ghostel-mode-hook #'ma/claude-panel--mark-created)

  (defun ma/claude-panel--repo (buffer)
    "Return the repo of the Claude session in BUFFER, asking git only once."
    (with-current-buffer buffer
      (or ma/claude-panel--repo
          (let ((default-directory (claude-code-ide-mcp-session-project-dir
                                    (claude-code-ide--buffer-session buffer))))
            (setq ma/claude-panel--repo
                  (or (ignore-errors
                        (car (process-lines "git" "rev-parse" "--path-format=absolute"
                                            "--git-common-dir")))
                      default-directory))))))

  (defun ma/claude-panel--sort (sessions)
    "Sort SESSIONS by creation, keeping those of the same repo together.
Each repo takes the place of its oldest session."
    (let* ((created (lambda (s)
                      (or (buffer-local-value 'ma/claude-panel--created (car s)) 0)))
           (sorted (seq-sort-by created #'< sessions))
           (groups (seq-group-by (lambda (s) (ma/claude-panel--repo (car s))) sorted)))
      ;; Each group is (REPO OLDEST-SESSION ...).
      (mapcan (lambda (group) (copy-sequence (cdr group)))
              (seq-sort-by (lambda (group) (funcall created (cadr group)))
                           #'< groups))))

  (defun ma/claude-panel--text (sessions)
    "Return the panel text for SESSIONS, padded in graphical frames."
    (let ((text (mapconcat #'ma/claude-panel--line
                           (ma/claude-panel--sort sessions) "\n")))
      (if (display-graphic-p)
          ;; Half a line is about as tall as a character is wide.
          (let ((pad (lambda (s) (propertize s 'face '(:height 0.5)))))
            (concat (funcall pad " \n") text "\n" (funcall pad " ")))
        text)))

  (defun ma/claude-panel--refresh ()
    "Redraw the panel in the selected frame, or hide it without sessions."
    (when (and ma/claude-panel-mode (posframe-workable-p))
      (if-let* ((sessions (ma/claude-status--sessions)))
          (posframe-show ma/claude-panel--buffer
                         :string (ma/claude-panel--text sessions)
                         :poshandler #'ma/claude-panel--position
                         ;; Darker than the buffer, like the lsp-ui peek.
                         :background-color (face-background 'mode-line nil t)
                         :border-width 1
                         :border-color (face-foreground 'shadow nil t)
                         :lines-truncate t)
        (posframe-hide ma/claude-panel--buffer))))

  (defun ma/claude-panel--schedule (&rest _)
    "Redraw the panel soon, off the terminal output path."
    (when ma/claude-panel-mode
      (run-at-time 0 nil #'ma/claude-panel--refresh)))
  ;; Session buffers copy this hook when created, so add it unconditionally.
  (add-hook 'ghostel-program-status-functions #'ma/claude-panel--schedule t)

  (define-minor-mode ma/claude-panel-mode
    "Show a floating panel with the state of every Claude session."
    :global t
    (when ma/claude-panel--timer
      (cancel-timer ma/claude-panel--timer)
      (setq ma/claude-panel--timer nil))
    (if ma/claude-panel-mode
        (progn
          (require 'posframe)
          (setq ma/claude-panel--timer
                (run-with-timer 0 3 #'ma/claude-panel--refresh)))
      (posframe-delete ma/claude-panel--buffer)))

  (keymap-global-set "C-c c p" #'ma/claude-panel-mode)

  ;; Ctrl+G in Claude runs $EDITOR.  `emacsclient -t' would nest this same
  ;; Emacs inside its own terminal buffer (keys like C-x hit the outer frame),
  ;; so use plain emacsclient and show the file in the Claude window itself.
  ;; C-x # finishes the edit and brings the Claude terminal back.
  (define-advice claude-code-ide--create-terminal-session
      (:around (fn &rest args) emacsclient-editor)
    "Run Claude Code with plain emacsclient as its external editor."
    (let ((process-environment
           (append '("EDITOR=emacsclient" "VISUAL=emacsclient")
                   process-environment)))
      (apply fn args)))

  (defvar-local ma/claude-code-ide--return-to nil
    "(WINDOW BUFFER DEDICATED) to restore when this edit is done.")

  (defun ma/claude-code-ide-save-and-finish ()
    "Save the buffer and hand it back to Claude Code."
    (interactive)
    (save-buffer)
    ;; Not `server-edit': it would then display the next pending server
    ;; buffer (e.g. a dired from `emacsclient -t DIR') in the Claude window.
    (server-done))

  (defvar-keymap ma/claude-code-ide-edit-mode-map
    "C-c C-c" #'ma/claude-code-ide-save-and-finish
    ;; Habit from `emacsclient -t'; unbound, it would kill the whole Emacs.
    "C-x C-c" #'ma/claude-code-ide-save-and-finish)

  (define-minor-mode ma/claude-code-ide-edit-mode
    "Buffer opened from Claude Code's external editor; C-c C-c finishes it."
    :lighter " Claude-edit")

  (defun ma/claude-code-ide--server-window (buffer)
    "Show server BUFFER; inside a Claude window, take over just that window."
    (let ((win (selected-window)))
      (if (not (string-prefix-p "*claude[" (buffer-name (window-buffer win))))
          (switch-to-buffer buffer)
        (let ((ret (list win (window-buffer win) (window-dedicated-p win))))
          (set-window-dedicated-p win nil)
          (set-window-buffer win buffer)
          (with-current-buffer buffer
            (setq ma/claude-code-ide--return-to ret)
            (ma/claude-code-ide-edit-mode 1)
            (setq fill-column 68)
            (auto-fill-mode 1)
            (flyspell-mode 1)
            (flyspell-buffer)
            (ethan-wspace-clean-all)
            (set-window-point win (point-max)))))))

  (defun ma/claude-code-ide--server-restore ()
    "Put the Claude terminal back in the window the edit borrowed."
    (pcase ma/claude-code-ide--return-to
      (`(,win ,buf ,dedicated)
       (setq ma/claude-code-ide--return-to nil)
       (when (and (window-live-p win) (buffer-live-p buf))
         (set-window-buffer win buf)
         (set-window-dedicated-p win dedicated)
         (select-window win)))))

  ;; In Claude terminals C-g acts like Escape (cancel/dismiss); other
  ;; ghostel buffers keep sending a plain C-g.
  (defun ma/claude-code-ide-ghostel-C-g ()
    "Send Escape in Claude Code terminals, C-g in other ghostel buffers."
    (interactive)
    (if (string-prefix-p "*claude[" (buffer-name))
        (progn (deactivate-mark) (ghostel-send-key "escape"))
      (ghostel-send-C-g)))
  (with-eval-after-load 'ghostel
    (keymap-set ghostel-mode-map "C-g" #'ma/claude-code-ide-ghostel-C-g))

  (define-advice claude-code-ide-toggle (:around (fn &rest args) offer-new)
    "Offer to resume or start a session when the project has none.
Hiding a Claude window that fills the frame shows the project's magit
status, or dired outside a git repo."
    (let* ((dir (claude-code-ide--get-working-directory))
           (sole (seq-find
                  (lambda (s)
                    (eq (get-buffer-window (claude-code-ide-mcp-session-buffer s))
                        (frame-root-window)))
                  (claude-code-ide--visible-project-sessions dir))))
      (cond
       (sole
        (let ((win (frame-root-window)))
          (claude-code-ide--hidden-panel-set dir (list sole))
          (claude-code-ide--touch-session sole)
          (set-window-dedicated-p win nil)
          (with-selected-window win
            (if (locate-dominating-file dir ".git")
                (magit-status-setup-buffer dir)
              (dired dir)))))
       ((claude-code-ide-mcp--sessions-for-project dir)
        (apply fn args))
       (t
        (pcase (car (read-multiple-choice
                     "No hay sesión de Claude Code en este proyecto"
                     '((?r "resume" "Retomar una sesión anterior")
                       (?n "nueva" "Iniciar una sesión nueva")
                       (?q "cancelar" "No hacer nada"))))
          (?r (call-interactively #'claude-code-ide-resume))
          (?n (call-interactively #'claude-code-ide)))))))

  (defun ma/claude-code-ide-here ()
    "Show the project's Claude Code in the selected window, like `magit-status'."
    (interactive)
    (let* ((dir (claude-code-ide--get-working-directory))
           (claude-code-ide-use-side-window nil)
           (display-buffer-overriding-action '(display-buffer-same-window)))
      (if-let* ((session (claude-code-ide-mcp--mru-session dir))
                (buffer (claude-code-ide-mcp-session-buffer session)))
          (progn
            ;; A terminal shown in two windows of different sizes reflows badly.
            (dolist (win (get-buffer-window-list buffer nil t))
              (unless (eq win (selected-window))
                (ignore-errors (delete-window win))))
            (claude-code-ide--display-buffer-in-side-window buffer))
        (claude-code-ide-toggle))))

  ;; Claude Code always names its prompt files claude-prompt-<id>.md.
  (add-to-list 'auto-mode-alist
               '("/claude-prompt-[^/]*\\.md\\'" . text-mode))

  (setq server-window #'ma/claude-code-ide--server-window)
  (add-hook 'server-done-hook #'ma/claude-code-ide--server-restore))

(use-package systemd
  :ensure t
  :diminish)

(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory "~/syncthing/org-roam2")
  (org-roam-completion-everywhere t)
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n t" . org-roam-tag-add)

         :map org-roam-dailies-map
         ("Y" . org-roam-dailies-capture-yesterday)
         ("T" . org-roam-dailies-capture-tomorrow))
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map)
  :config
  (require 'org-roam-dailies) ;; Ensure the keymap is available
  (org-roam-db-autosync-mode))

(use-package agent-shell
  :ensure t
  :config
  (require 'acp)
  (require 'agent-shell)
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))

  :bind (("C-c ct" . agent-shell-toggle)
         ("C-c cs" . agent-shell-send-dwim)
         :map agent-shell-mode-map
              ("RET" . newline)
              ("C-c C-c" . shell-maker-submit)
              ("C-c C-k" . agent-shell-interrupt)))

(use-package breadcrumb
  :ensure t
  :custom
  ;; Never abbreviate intermediate crumbs.
  (breadcrumb-imenu-max-length most-positive-fixnum)
  :hook
  (markdown-mode . breadcrumb-local-mode)
  (yaml-ts-mode  . breadcrumb-local-mode)
  :config
  ;; Show only the imenu path, never the file name (there is no option for it).
  (advice-add 'breadcrumb--header-line :override #'breadcrumb-imenu-crumbs))

(use-package yafolding
  :ensure t
  :diminish
  :hook
  (prog-mode-hook . yafolding-mode)
  (yaml-ts-mode   . yafolding-mode)
  :bind (:map yafolding-mode-map
              ("<backtab>" . yafolding-toggle-element)))

(use-package highlight-indent-guides
  :ensure t
  :diminish)
