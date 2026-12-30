;; Salutation to λ before beginning =================
;; ==================================================

(defvar life-1
  (lambda (f)
    ((lambda (x) (f (x x)))
     (lambda (x) (f (x x))))))

(defvar life-2
  '((lambda (x) (list x (list 'quote x)))
    (lambda (x) (list x (list 'quote x)))))

;; Straight =========================================
;; ==================================================

(setq straight-check-for-modifications nil)  ; rebuild packages only manually

(defvar bootstrap-version)

(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el" 'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(straight-use-package 'use-package)

(setq straight-use-package-by-default t
      package-install-upgrade-built-in t)

(defun elispm/straight-get-repo-dir (package)
  "Return the path of the package in straight's `repo` redirectory."
  (straight--repos-dir
   (plist-get (gethash package straight--recipe-cache) :local-repo)))

;; Initial Setups ===================================
;; ==================================================

(use-package warnings
  :straight (:type built-in)
  :custom
  (warning-minimum-level :emergency)
  (warning-minimum-log-level :warning))

(use-package advice
  :straight (:type built-in)
  :custom
  (ad-redefinition-action 'accept))

;; The server allows Emacs to talk to Hammerspoon, so don't disable it!
(use-package server
  :straight (:type built-in)
  :demand t
  :config
  (unless (server-running-p)
    (server-start)))

;; Deal with exec-path ==============================
;; ==================================================

(defun elispm/prepend-to-exec-path (dir)
  "Put DIR at the front of `exec-path' and of the PATH environment variable."
  (let ((dir (directory-file-name (expand-file-name dir))))
    (when (file-directory-p dir)
      (setq exec-path (cons dir (delete dir exec-path)))
      (setenv "PATH"
              (mapconcat #'identity
                         (cons dir (delete dir (split-string (or (getenv "PATH") "")
                                                             path-separator t)))
                         path-separator)))))

(dolist (dir (reverse
              ;; One closer to the top wins!
              (list "/opt/homebrew/bin"
                    "/opt/homebrew/sbin"
                    "~/.local/bin"
                    "~/.cargo/bin"
                    "~/.nix-profile/bin"
                    (concat "/etc/profiles/per-user/" (user-login-name) "/bin")
                    "/run/current-system/sw/bin"
                    "/nix/var/nix/profiles/default/bin"
                    "/usr/local/bin")))
  (elispm/prepend-to-exec-path dir))

;; Cache files ======================================
;; ==================================================

(setq global-cache-directory (concat user-emacs-directory "cache/"))

(unless (file-directory-p global-cache-directory)
  (make-directory global-cache-directory))

(defun cache: (subpath)
  "Concatenate the SUBPATH to the global-cache-directory."
  (concat global-cache-directory (s-chop-prefix "/" subpath)))

;; Profiling ========================================
;; ==================================================

;; (setq use-package-verbose t
;;       use-package-compute-statistics t)

;; General.el config ================================
;; ==================================================

(use-package general
  :config
  ;; Only feeds `general-describe-keybindings', yet dedups the whole record in
  ;; O(n^2) per state on every definition: ~0.9s of startup.
  (advice-add 'general--record-keybindings :override #'ignore)
  ;; :which-key runs once per evil state, so skip entries which-key already has.
  (advice-add 'general--add-which-key-replacement :before-until
              (lambda (mode replacement)
                (member replacement (if mode
                                        (alist-get mode which-key-replacement-alist)
                                      which-key-replacement-alist))))
  (advice-add 'general--add-which-key-title-prefix :before-until
              (lambda (mode keys title-prefix)
                (member (cons keys title-prefix)
                        (if mode
                            (alist-get mode which-key--prefix-title-alist)
                          which-key--prefix-title-alist))))
  (general-override-mode)
  (general-auto-unbind-keys)
  (setq general-use-package-emit-autoloads t)

  ;; global-leader-prefixed major mode bindings
  (general-create-definer global-leader
    :keymaps 'override
    :states  '(insert emacs normal hybrid motion visual operator)
    :prefix  "SPC"
    :non-normal-prefix "S-SPC"
    "" '(:ignore t :which-key "Global"))

  ;; local-leader-prefixed major mode bindings
  (general-create-definer local-leader
    :keymaps 'override
    :states  '(emacs normal hybrid motion visual operator)
    :prefix  ","
    "" '(:ignore t :which-key
                 (lambda (arg)
                   (cons
                    (cadr (split-string (car arg) " "))
                    (replace-regexp-in-string
                     "-mode$" ""
                     (symbol-name major-mode))))))

  ;; works in any evil state
  (general-create-definer agnostic-key
    :prefix  ""
    "" '(:ignore t))

  ;; extends insert mode for a major mode
  (general-create-definer insert-mode-major-mode
    :states  '(insert)
    :prefix  "")

  ;; extends normal mode for a major mode
  (general-create-definer normal-mode-major-mode
    :states  '(normal)
    :prefix  "")

  ;; extends visual mode for a major mode
  (general-create-definer visual-mode-major-mode
    :states  '(visual)
    :prefix  ""))

;; Which-key configs ================================
;; ==================================================

(use-package which-key
  ;; Load it before any general.el :which-key binding; otherwise those all
  ;; queue up as eval-after-load forms, which are slow to flush.
  :demand t
  :hook
  (after-init . which-key-mode)
  :custom
  (which-key-add-column-padding 1)
  (which-key-echo-keystrokes 0.02)
  (which-key-idle-delay 0.2)
  (which-key-idle-secondary-delay 0.01)
  (which-key-max-description-length 32)
  (which-key-max-display-columns nil)
  (which-key-min-display-lines 6)
  (which-key-prevent-C-h-from-cycling t)
  (which-key-sort-order 'which-key-prefix-then-key-order)
  (which-key-sort-uppercase-first nil)
  (which-key-special-keys nil)
  (which-key-use-C-h-for-paging t)
  (which-key-allow-evil-operators t))

;; Useful Elisp Libraries ===========================
;; ==================================================

(use-package dash
  :config
  (function-put '->  'lisp-indent-function nil)
  (function-put '->> 'lisp-indent-function nil))

(use-package s)

(use-package ts)

(use-package font-lock-ext
  :straight
  (font-lock-ext :type git
                 :host github
                 :repo "sensorflo/font-lock-ext"
                 :branch "master"))

(use-package reazon
  :config
  (defalias 'disj 'reazon-disj)
  (defalias 'conj 'reazon-conj)
  (defalias 'fresh 'reazon-fresh)
  (defalias 'project 'reazon-project)
  (defalias 'run 'reazon-run)
  (defalias 'run* 'reazon-run*)
  (defalias 'conde 'reazon-conde)
  (defalias 'conda 'reazon-conda)
  (defalias 'condu 'reazon-condu)
  (defalias 'defrel 'reazon-defrel)
  (defalias 'caro 'reazon-caro)
  (defalias 'cdro 'reazon-cdro)
  (defalias 'conso 'reazon-conso)
  (defalias 'nullo 'reazon-nullo)
  (defalias 'pairo 'reazon-pairo)
  (defalias 'listo 'reazon-listo)
  (defalias 'appendo 'reazon-appendo)
  (defalias 'assqo 'reazon-assqo)
  (defalias 'membero 'reazon-membero)
  (defalias 'precedeso 'reazon-precedeso)
  (defalias 'immediately-precedeso 'reazon-immediately-precedeso)
  (defalias 'adjacento 'reazon-adjacento)
  (defalias 'subseto 'reazon-subseto)
  (defalias 'set-equalo 'reazon-set-equalo)
  (defalias '== 'reazon-==)
  (defalias '!S 'reazon-!S)
  (defalias '!U 'reazon-!U))

(defmacro plaintext (&rest body)
  "Concat everything in the BODY in a single string. Backslash breaks a line."
  (string-join
   (-interpose " "
               (mapcar (lambda (elem)
                         (cond
                          ((stringp elem) elem)
                          ((symbolp elem) (symbol-name elem))
                          (t (error (format "Unrecognized string: %s" elem))))) body))))

(defmacro comment (&rest args)
  "Rich comment: ignore whatever that is in ARGS."
  nil)

(function-put 'comment 'lisp-indent-function 1)

(defun minor-mode-activated-p (minor-mode)
  "Is the given MINOR-MODE activated?"
  (let ((activated-minor-modes (mapcar #'car minor-mode-alist)))
    (memq minor-mode activated-minor-modes)))

(defun keyword-to-string (keyword)
  "Convert the KEYWORD to string."
  (cl-assert (symbolp keyword))
  (->> keyword
       intern-soft
       symbol-name
       (s-chop-prefix ":")))

(defun which-key-prefix (label)
  "Create a which-key prefix with LABEL."
  (list
   :ignore t
   :which-key (if (keywordp label) (keyword-to-string label) label)))

;; macOS-p, linux-p, chromeOS-p and android-p are in early-init.el.

(defvar GUI-p (display-graphic-p)
  "Am I in a GUI Client?")

(defvar terminal-p (not GUI-p)
  "Am I in a tty?")

(defvar work-machine-p (getenv "WORK_MACHINE")
  "Am I in a work machine?")

(defmacro use-package-from-github (package repo &rest body)
  "Extended form of use-package to pull PACKAGE from REPO.  Use the BODY as ordinary use-package."
  (let ((github-form (straight-from-github package repo)))
    `(use-package ,package :straight ,github-form ,@body)))

(defun toggle-debug-on-error ()
  "Toggle `debug-on-error`."
  (interactive)
  (if debug-on-error
      (progn
        (setq debug-on-error nil)
        (message "%s" "Now disabling stacktrace on error."))
    (setq debug-on-error t)
    (message "%s" "Now showing stacktrace on error.")))

(defun visit-init-dot-el ()
  "Visit `~/.emacs.d/init.el'."
  (interactive)
  (find-file "~/.emacs.d/init.el"))

(defun eval-init-dot-el ()
  "Evaluate the contents of `~/.emacs.d/init.el'."
  (interactive)
  (eval-region (point-min) (point-max)))

(defun switch-theme (target-theme)
  "Switch to TARGET-THEME by loading it and disabling all other. Disable everything by passing 'default."
  (interactive "sSwitch to custom theme: ")
  (let ((target-theme-symbol (intern target-theme)))
    (if (eq target-theme-symbol 'default)
        (dolist (theme custom-enabled-themes)
          (disable-theme theme))
      (load-theme target-theme-symbol)
      (dolist (other-theme (remove target-theme-symbol custom-enabled-themes))
        (disable-theme other-theme))
      (assert (and (= (length custom-enabled-themes) 1)
                   (eq (car custom-enabled-themes) target-theme-symbol))))))

(use-package kurecolor :defer t)

(use-package colorful-mode
  :defer t
  :hook (after-init . global-colorful-mode)
  :custom
  (colorful-use-prefix nil)
  (colorful-only-strings 'only-prog)
  (css-fontify-colors t)
  (colorful-extra-color-keyword-functions
   '(colorful-add-hex-colors
     ((html-mode css-mode emacs-lisp-mode)
      colorful-add-css-variables-colors
      colorful-add-rgb-colors
      colorful-add-hsl-colors
      colorful-add-oklab-oklch-colors
      colorful-add-color-names)
     (latex-mode . colorful-add-latex-colors)))
  :config
  (add-to-list 'global-colorful-modes 'helpful-mode))

(use-package symbol-overlay             ; TODO
  :defer t
  :general
  (global-leader
    "C"   (which-key-prefix "colors")
    "C."  'symbol-overlay-put))

(defun display-current-time ()
  "Display the current time in the buffer."
  (interactive)
  (message (format-time-string "%Y-%m-%d %H:%M:%S %a")))

(defun insert-current-time ()
  "Insert the current time at point."
  (interactive)
  (insert (format-time-string "%Y-%m-%d %H:%M:%S %a")))

;; No Littering! ====================================
;; ==================================================

(use-package no-littering
  :custom
  (auto-save-file-name-transforms
   `((".*" ,(no-littering-expand-var-file-name "auto-save/") t)))
  (custom-file (no-littering-expand-etc-file-name "custom.el"))
  :config
  (when (fboundp 'startup-redirect-eln-cache)
    (defvar native-comp-eln-load-path nil)
    (startup-redirect-eln-cache
     (convert-standard-filename
      (expand-file-name  "var/eln-cache/" user-emacs-directory)))))

(use-package files
  :straight (:type built-in)
  :hook
  (after-init . auto-save-visited-mode)
  :custom
  (backup-directory-alist `(("." . ,(concat user-emacs-directory "backups/"))))
  (backup-by-copying t)
  (delete-old-versions t)
  (kept-new-versions 6)
  (kept-old-versions 2)
  (version-control t)
  (confirm-kill-processes nil)  ; Just shut up and die
  (enable-local-variables :safe)
  (enable-dir-local-variables t)
  (enable-remote-dir-locals nil)
  :config
  (remove-hook 'find-file-hooks 'vc-find-file-hook)
  (when macOS-p
    (setq insert-directory-program "gls")))

;; evil-mode config =================================
;; ==================================================

(use-package evil
  :demand t
  :hook (after-init . evil-mode)
  :init
  (setq evil-want-integration t
        evil-want-keybinding nil
        evil-want-C-u-scroll t
        evil-want-fine-undo t
        evil-undo-system 'undo-fu
        evil-mode-line-format nil
        evil-shift-width 2
        evil-vsplit-window-right t
        evil-split-window-below t
        evil-disable-insert-state-bindings t)
  :config
  (evil-set-leader 'normal (kbd "SPC"))
  (evil-set-leader 'normal "," t)
  (evil-ex-define-cmd "q" 'kill-current-buffer)
  (evil-ex-define-cmd "Q" 'kill-current-buffer)
  (evil-ex-define-cmd "W" 'save-buffer)
  (evil-ex-define-cmd "Wq" 'evil-save-and-close)
  (evil-ex-define-cmd "WQ" 'evil-save-and-close)
  (evil-ex-define-cmd "E" 'evil-edit)

  (evil-define-key* 'normal 'global
    (kbd "C-w C-h") 'evil-window-left
    (kbd "C-w C-j") 'evil-window-down
    (kbd "C-w C-k") 'evil-window-up
    (kbd "C-w C-l") 'evil-window-right)

  (unbind-key (kbd "C-@"))
  (unbind-key (kbd "M-SPC"))
  (defalias #'forward-evil-word #'forward-evil-symbol)
  ;; make evil-search-word look for symbol rather than word boundaries
  (setq-default evil-symbol-word-search t))

(use-package evil-states
  :straight nil
  ;; :demand t
  :custom
  (evil-motion-state-cursor 'box)
  (evil-visual-state-cursor 'box)
  (evil-normal-state-cursor 'box)
  (evil-insert-state-cursor 'bar)
  (evil-emacs-state-cursor  'bar)
  (evil-insert-state-message nil)
  (evil-motion-state-message nil)
  (evil-normal-state-message nil)
  (evil-operator-state-message nil)
  (evil-replace-state-message nil)
  (evil-visual-state-message nil)
  (evil-emacs-state-message nil))

(defun evil-toggle-input-method ()
  "when toggle on input method, switch to evil-insert-state if possible.
  when toggle off input method, switch to evil-normal-state if current state is evil-insert-state"
  (interactive)
  (if (not current-input-method)
      (if (not (string= evil-state "insert"))
          (evil-insert-state))
    (if (string= evil-state "insert")
        (evil-normal-state)))
  (toggle-input-method))

(use-package evil-collection
  :custom
  (evil-collection-calendar-want-org-bindings t)
  :config
  (evil-collection-init)
  (setq evil-collection-mode-list
        (remove 'elfeed evil-collection-mode-list)))

(use-package evil-surround
  :hook (after-init . global-evil-surround-mode))

(use-package evil-anzu
  :hook (after-init . global-anzu-mode))

(use-package evil-commentary
  :hook (after-init . evil-commentary-mode))

(use-package evil-terminal-cursor-changer
  :when terminal-p
  :hook (after-init . evil-terminal-cursor-changer-activate))

(use-package evil-lisp-state
  :custom
  (evil-lisp-state-global t)
  (evil-lisp-state-cursor '(hbar . 2))
  :general
  (global-leader
    "k"   (which-key-prefix :lisp)
    "k$"  'evil-lisp-state-sp-end-of-sexp
    "k%"  'evil-lisp-state-evil-jump-item
    "k("  'evil-lisp-state-insert-sexp-before
    "k)"  'evil-lisp-state-insert-sexp-after
    "k."  'lisp-state-toggle-lisp-state
    "k0"  'evil-lisp-state-beginning-of-sexp
    "k1"  'evil-lisp-state-digit-argument
    "k2"  'evil-lisp-state-digit-argument
    "k3"  'evil-lisp-state-digit-argument
    "k4"  'evil-lisp-state-digit-argument
    "k5"  'evil-lisp-state-digit-argument
    "k6"  'evil-lisp-state-digit-argument
    "k7"  'evil-lisp-state-digit-argument
    "k8"  'evil-lisp-state-digit-argument
    "k9"  'evil-lisp-state-digit-argument
    "k:"  'evil-lisp-state-evil-ex
    "ka"  'evil-lisp-state-sp-absorb-sexp
    "kb"  'evil-lisp-state-sp-forward-barf-sexp
    "kc"  'evil-lisp-state-sp-convolute-sexp
    "ke"  'evil-lisp-state-sp-splice-sexp-killing-forward
    "kh"  'evil-lisp-state-sp-backward-symbol
    "ki"  'evil-lisp-state-evil-insert-state
    "kj"  'evil-lisp-state-next-closing-paren
    "kk"  'evil-lisp-state-prev-opening-paren
    "kl"  'evil-lisp-state-forward-symbol
    "kp"  'evil-lisp-state-evil-paste-after
    "kr"  'evil-lisp-state-sp-raise-sexp
    "ks"  'evil-lisp-state-sp-forward-slurp-sexp
    "kt"  'evil-lisp-state-sp-transpose-sexp
    "ku"  'evil-lisp-state-evil-undo
    "kv"  'evil-visual-char
    "kw"  'evil-lisp-state-wrap
    "ky"  'evil-lisp-state-sp-copy-sexp
    "kB"  'evil-lisp-state-sp-backward-barf-sexp
    "kE"  'evil-lisp-state-sp-splice-sexp-killing-backward
    "kH"  'evil-lisp-state-sp-backward-sexp
    "kI"  'evil-lisp-state-evil-insert-line
    "kJ"  'evil-lisp-state-sp-join-sexp
    "kL"  'evil-lisp-state-sp-forward-sexp
    "kP"  'evil-lisp-state-evil-paste-before
    "kS"  'evil-lisp-state-sp-backward-slurp-sexp
    "kU"  'evil-lisp-state-up-sexp
    "kV"  'evil-lisp-state-evil-visual-line
    "kW"  'evil-lisp-state-sp-unwrap-sexp
    "C-r" 'evil-redo
    "C-v" 'evil-visual-block

    "k`"  (which-key-prefix :hybrid)
    "k`k" 'evil-lisp-state-sp-kill-hybrid-sexp
    "k`p" 'evil-lisp-state-sp-push-hybrid-sexp
    "k`s" 'evil-lisp-state-sp-slurp-hybrid-sexp
    "k`t" 'evil-lisp-state-sp-transpose-hybrid-sexp

    "kd"  (which-key-prefix :kill)
    "kds" 'evil-lisp-state-sp-kill-symbol
    "kdw" 'evil-lisp-state-sp-kill-word
    "kdx" 'evil-lisp-state-sp-kill-sexp

    "kD"  (which-key-prefix :kill-backwards)
    "kDs" 'evil-lisp-state-sp-backward-kill-symbol
    "kDw" 'evil-lisp-state-sp-backward-kill-word
    "kDx" 'evil-lisp-state-sp-backward-kill-sexp)
  (agnostic-key
    :keymaps     '(evil-lisp-state-map)
    "C-g"        'evil-lisp-state/quit))

;; Corfu config =====================================
;; ==================================================

(use-package corfu
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  (corfu-min-width 20)
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.2)
  :init
  (global-corfu-mode)
  (corfu-echo-mode)
  (corfu-history-mode)
  (corfu-popupinfo-mode)
  :general
  (agnostic-key
    :major-modes '(corfu-map-mode t)
    :keymaps     '(corfu-map)
    "C-n"        'corfu-next
    "C-p"        'corfu-previous
    "M-d"        'corfu-info-documentation
    "C-g"        'corfu-quit
    "RET"        nil
    "<escape>"   nil
    "M-l"        'corfu-info-location)

  (agnostic-key
    :major-modes '(corfu-popupinfo-mode t)
    :keymaps     '(corfu-popupinfo-map)
    "M-p"        'corfu-popupinfo-scroll-down
    "M-n"        'corfu-popupinfo-scroll-up))

(use-package corfu-terminal
  :when (and terminal-p (< emacs-major-version 31))
  :straight (corfu-terminal
             :type git
             :host codeberg
             :repo "akib/emacs-corfu-terminal")
  :hook (after-init . corfu-terminal-mode))

(use-package cape
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("C-c p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  ;; Alternatively bind Cape commands individually.
  ;; :bind (("C-c p d" . cape-dabbrev)
  ;;        ("C-c p h" . cape-history)
  ;;        ("C-c p f" . cape-file)
  ;;        ...)
  :init
  ;; Add to the global default value of `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  ;; (add-hook 'completion-at-point-functions #'cape-history)
  ;; ...
  )

;; Embark config ====================================
;; ==================================================

(use-package embark
  :defer t
  :general
  (global-leader
    "e"      (which-key-prefix :embark)
    "ee"     'embark-act
    "eb"     'embark-bindings
    "ec"     'embark-collect))

(use-package embark-consult
  :after embark)

;; GPG config =======================================
;; ==================================================

(setq epg-gpg-program "gpg")
(when terminal-p
  (setq epg-pinentry-mode 'loopback))

;; Manage-minor-mode ================================
;; ==================================================

(use-package manage-minor-mode :defer t)

;; Emoji config =====================================
;; ==================================================

(use-package emojify
  :defer t
  :custom
  (emojify-emoji-styles '(unicode github)))

;; Align ============================================
;; ==================================================

(use-package align
  :straight nil
  :defer t
  :config
  (add-to-list 'align-rules-list
               '(haskell-types
                 (regexp . "\\(\\s-+\\)\\(::\\|∷\\)\\s-+")
                 (modes . haskell-modes)))
  (add-to-list 'align-rules-list
               '(haskell-assignment
                 (regexp . "\\(\\s-+\\)=\\s-+")
                 (modes . haskell-modes)))
  (add-to-list 'align-rules-list
               '(haskell-arrows
                 (regexp . "\\(\\s-+\\)\\(->\\|→\\)\\s-+")
                 (modes . haskell-modes)))
  (add-to-list 'align-rules-list
               '(haskell-left-arrows
                 (regexp . "\\(\\s-+\\)\\(<-\\|←\\)\\s-+")
                 (modes . haskell-modes))))

;; Mixed-Pitch ======================================
;; ==================================================

(use-package mixed-pitch
  :hook ((osx-dictionary-mode . mixed-pitch-mode)
         (org-mode . mixed-pitch-mode)
         (gfm-mode . mixed-pitch-mode)
         (markdown-mode . mixed-pitch-mode)
         (ready-player-mode . mixed-pitch-mode)))

;; Org config =======================================
;; ==================================================

(defvar elispm/org-preload-features
  '("안" "こ" "✓" "⏰"
    calendar org-macs org-compat org-faces org-entities org-list org-keys
             org-pcomplete org-src ol ob org-table org-cycle org-fold
             generator avl-tree find-func outline time-date org-macro inline
             org-element-ast xdg tempo ob-emacs-lisp org-element
             org evil-org oc-basic org-tempo ol-doi ol-info ol-man
             face-remap image-converter eieio transient magit-section
             emacsql emacsql-sqlite url-parse org-attach org-capture org-roam)
  "Libraries to load one at a time while Emacs is idle after startup.
Without native compilation, loading Org takes ~1.5s and org-roam another
~0.2s on first use.

A string entry is measured in `variable-pitch' instead.  Its script
isn't covered by the variable-pitch font, so macOS searches for a
fallback font, which takes ~100-400ms per script the first time.
Without this, opening a `mixed-pitch-mode' Org buffer containing Hangul
or symbols paints ~0.8s late.")

(defun elispm/org-preload-next ()
  "Require the next feature in `elispm/org-preload-features' and reschedule."
  (let ((feature (pop elispm/org-preload-features)))
    (when feature
      (if (stringp feature)
          (when (display-graphic-p)
            (ignore-errors
              (string-pixel-width (propertize feature 'face 'variable-pitch))))
        (unless (featurep feature)
          (let ((inhibit-message t))
            (with-demoted-errors "Org preload: %S" (require feature nil t)))))
      (when elispm/org-preload-features
        (run-with-idle-timer
         (time-add (or (current-idle-time) 0) 0.25) nil
         #'elispm/org-preload-next)))))

(add-hook 'emacs-startup-hook
          (lambda () (run-with-idle-timer 2 nil #'elispm/org-preload-next)))

(use-package org
  :straight (:type built-in)
  :defer t
  :custom
  (org-pretty-entities t)
  (org-global-properties
   '(("Effort_ALL" .
      "0:15 0:30 0:45 1:00 2:00 3:00 4:00 5:00 6:00 0:00")))
  ;;   1    2    3    4    5    6    7    8    9    0
  ;; These are the hotkeys ^^
  (org-time-stamp-rounding-minutes '(0 30))
  (org-id-locations-file (cache: ".org-id-locations"))
  (org-directory "~/Org")
  (org-work-directory "~/Work/WorkNotes")
  (org-default-notes-file (expand-file-name
                           "notes.org" org-directory))
  (org-log-done 'time)
  (org-startup-with-inline-images t)
  (org-startup-latex-with-latex-preview t)
  (org-format-latex-options '(:foreground default
                                          :background "Transparent"
                                          :scale 1.5
                                          :html-foreground "Black"
                                          :html-background "Transparent"
                                          :html-scale 1.0
                                          :matchers ("begin" "$1" "$" "$$" "\\(" "\\[")))
  (org-image-actual-width nil)
  (org-imenu-depth 8)
  (org-link-descriptive t)
  (org-hide-emphasis-markers t)
  (org-enforce-todo-dependencies t)
  (org-todo-keywords '((sequence "TODO" "NEXT" "WORKING" "HOLD" "|"
                                 "DONE" "ABORTED")))
  (org-export-backends '(ascii html icalendar latex odt md))
  ;; `ol-eww' pulls in eww and url, so it's loaded after eww instead.
  ;; `org-habit' is loaded with `org-agenda' (see below).
  (org-modules '(ol-doi ol-info ol-man))
  (org-fontify-quote-and-verse-blocks t)
  (org-use-sub-superscripts '{})
  :init
  (with-eval-after-load 'eww
    (with-eval-after-load 'org
      (require 'ol-eww)))
  :general-config
  (local-leader
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "#"          'org-update-statistics-cookies
    "'"          'org-edit-special
    "*"          'org-ctrl-c-star
    ","          'org-ctrl-c-ctrl-c
    "-"          'org-ctrl-c-minus
    "TAB"        'org-ctrl-c-tab
    "RET"        'org-ctrl-c-ret
    "M-RET"      'org-meta-return
    "["          'org-toggle-radio-button-no-check
    "]"          'org-toggle-radio-button-no-check
    "{"          'org-agenda-file-to-front
    "}"          'org-remove-file
    "a"          'org-agenda
    "A"          'org-attach

    "c"          (which-key-prefix :clock)
    "ce"         'org-evaluate-time-range

    "d"          (which-key-prefix :dates)
    "dT"         'org-time-stamp
    "dd"         'org-deadline
    "ds"         'org-schedule
    "dt"         'org-time-stamp-inactive

    "e"          (which-key-prefix :export)
    "eM"         'org-pandoc-export-to-gfm-and-open
    "ee"         'org-export-dispatch
    "em"         'org-pandoc-export-as-gfm

    "f"          (which-key-prefix :feeds)
    "fi"         'org-feed-goto-inbox
    "fu"         'org-feed-update-all

    "i"          (which-key-prefix :insert)
    "iH"         'org-insert-heading-after-current
    "iK"         'insert-keybinding-org
    "iT"         'org-insert-current-time
    "iT"         'org-set-tags-command
    "id"         'org-insert-drawer
    "ie"         'org-set-effort
    "if"         'org-footnote-new
    "ih"         'org-insert-heading
    "ii"         'org-insert-item
    "il"         'org-insert-link
    "in"         'org-add-note
    "ip"         'org-set-property
    "is"         'org-insert-subheading

    "it"         (which-key-prefix :template)
    "it/"        (elispm/org-insert-structure org-insert-comment "comment")
    "itC"        (elispm/org-insert-structure org-insert-comment "comment")
    "itE"        (elispm/org-insert-structure org-insert-export "export")
    "ita"        (elispm/org-insert-structure org-insert-ascii "ascii")
    "itc"        (elispm/org-insert-structure org-insert-center "center")
    "ite"        (elispm/org-insert-structure org-insert-example "example")
    "ith"        (elispm/org-insert-structure org-insert-export-html "html")
    "itl"        (elispm/org-insert-structure org-insert-export-latex "latex")
    "itq"        (elispm/org-insert-structure org-insert-quote "quote")
    "its"        (elispm/org-insert-structure org-insert-src "src")
    "itv"        (elispm/org-insert-structure org-insert-verse "verse")

    "iD"         (which-key-prefix :download)

    "j"          (which-key-prefix :goto)
    "jj"         'consult-org-heading
    "jJ"         'org-goto
    "ja"         'consult-org-agenda

    "m"          (which-key-prefix :more)

    "p"          'org-priority

    "l"          (which-key-prefix :link)
    "lh"         'org-previous-link
    "ll"         'org-next-link
    "lL"         'org-previous-link

    "s"          (which-key-prefix :trees/subtrees)
    "sA"         'org-archive-subtree-default
    "sS"         'org-sort
    "sa"         'org-toggle-archive-tag
    "sb"         'org-tree-to-indirect-buffer
    "sd"         'org-cut-subtree
    "sh"         'org-promote-subtree
    "sj"         'org-move-subtree-down
    "sk"         'org-move-subtree-up
    "sl"         'org-demote-subtree
    "sn"         'org-narrow-to-subtree
    "sp"         'org-paste-subtree
    "sr"         'org-refile
    "ss"         'org-sparse-tree
    "sw"         'widen
    "sy"         'org-copy-subtree

    "S"          (which-key-prefix :shift)
    "Sh"         'org-shiftcontrolleft
    "Sj"         'org-shiftcontroldown
    "Sk"         'org-shiftcontrolup
    "Sl"         'org-shiftcontrolright

    "H"          'org-shiftleft
    "J"          'org-shiftdown
    "K"          'org-shiftup
    "L"          'org-shiftright
    "T"          (which-key-prefix :toggles)
    "TT"         'org-todo
    "TV"         'space-doc-mode
    "Tc"         'org-toggle-checkbox
    "Te"         'org-toggle-pretty-entities
    "Ti"         'org-toggle-inline-images
    "Tl"         'org-toggle-link-display
    "Tn"         'org-num-mode
    "Tt"         'org-show-todo-tree
    "Tx"         'org-latex-preview

    "t"          (which-key-prefix :tables)
    "tE"         'org-table-export
    "tH"         'org-table-move-column-left
    "tI"         'org-table-import
    "tJ"         'org-table-move-row-down
    "tK"         'org-table-move-row-up
    "tL"         'org-table-move-column-right
    "tN"         'org-table-create-with-table.el
    "tR"         'org-table-recalculate-buffer-tables
    "ta"         'org-table-align
    "tb"         'org-table-blank-field
    "tc"         'org-table-convert
    "tC"         'org-table-create-or-convert-from-region
    "te"         'org-table-eval-formula
    "tf"         'org-table-field-info
    "th"         'org-table-previous-field
    "tj"         'org-table-next-row
    "tl"         'org-table-next-field
    "tn"         'org-table-create
    "tr"         'org-table-recalculate
    "ts"         'org-table-sort-lines
    "tw"         'org-table-wrap-region

    "td"         (which-key-prefix :delete)
    "tdc"        'org-table-delete-column
    "tdr"        'org-table-kill-row

    "ti"         (which-key-prefix :insert)
    "tiH"        'org-table-hline-and-move
    "tic"        'org-table-insert-column
    "tih"        'org-table-insert-hline
    "tir"        'org-table-insert-row

    "tt"         (which-key-prefix :toggle)
    "ttf"        'org-table-toggle-formula-debugger
    "tto"        'org-table-toggle-coordinate-overlays

    "x"          (which-key-prefix :text)
    "xo"         'org-open-at-point
    "xb"         (elispm/org-emphasize-this org-bold ?*)
    "xc"         (elispm/org-emphasize-this org-code ?~)
    "xi"         (elispm/org-emphasize-this org-italic ?/)
    "xr"         (elispm/org-emphasize-this org-clear ? )
    "xs"         (elispm/org-emphasize-this org-strike-through ?+)
    "xu"         (elispm/org-emphasize-this org-underline ?_)
    "xv"         (elispm/org-emphasize-this org-verbatim ?=))

  (normal-mode-major-mode
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "RET"        'org-open-at-point)

  (agnostic-key
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "C-M-h"      'org-shiftleft
    "C-M-l"      'org-shiftright)

  :config
  (defmacro elispm/org-emphasize-this (fname char)
    "Make function called FNAME for setting the emphasis (signified by CHAR) in org mode."
    `(defun ,fname ()
       (interactive)
       (org-emphasize ,char)))

  (defun org-toggle-radio-button-no-check ()
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively 'org-toggle-radio-button)) )

  (defun org-insert-current-time ()
    "Insert the current time at the cursor position."
    (interactive)
    (insert (format-time-string "** %Y-%m-%d %H:%M:%S")))

  (defun cycle-todo-state ()
    (and (org-get-todo-state)
         (when (or (and (org-entry-is-todo-p) (= n-not-done 0))
                   (and (org-entry-is-done-p) (> n-not-done 0)))
           (org-todo))))

  (defmacro elispm/org-insert-structure (fname code)
    "Make function called FNAME for inserting structure (signified by CODE) in org mode."
    `(defun ,fname ()
       (interactive)
       (org-insert-structure-template ,code)))

  (add-hook 'org-after-todo-statistics-hook #'cycle-todo-state)

  (dolist (fn '(org-insert-drawer
                org-insert-heading
                org-insert-item
                org-insert-structure-template))
    (advice-add fn :after #'evil-insert-state)))

(use-package org-table
  :straight nil
  :hook (markdown-mode . orgtbl-mode))

;; evil-org uses `custom-initialize-after-file-load' (Emacs 31+).
(unless (fboundp 'custom-initialize-after-file-load)
  (defun custom-initialize-after-file-load (symbol exp)
    "Initialize SYMBOL with EXP, running its :set function after the file loads."
    (custom-initialize-default symbol exp)
    (let ((setter (get symbol 'custom-set))
          (file load-file-name))
      (if (and setter file)
          (with-eval-after-load file
            (funcall setter symbol (default-toplevel-value symbol)))
        (custom-initialize-reset symbol exp)))))

(use-package evil-org
  :after (evil org)
  :custom
  (evil-org-use-additional-insert t)
  (evil-org-key-theme '(textobjects navigation additional todo))
  :config
  (add-hook 'org-mode-hook (lambda ()
                             (evil-org-mode)
                             (evil-normalize-keymaps))))

(use-package org-keys
  :straight nil
  :after org
  :custom
  (org-return-follows-link t)
  (org-mouse-1-follows-link t)
  :config
  (defun calendar-one-day-forward ()
    (interactive)
    (org-eval-in-calendar '(calendar-forward-day 1)))

  (defun calendar-one-day-backward ()
    (interactive)
    (org-eval-in-calendar '(calendar-backward-day 1)))

  (defun calendar-one-week-forward ()
    (interactive)
    (org-eval-in-calendar '(calendar-forward-week 1)))

  (defun calendar-one-week-backward ()
    (interactive)
    (org-eval-in-calendar '(calendar-backward-week 1)))

  (defun calendar-one-month-forward ()
    (interactive)
    (org-eval-in-calendar '(calendar-forward-month 1)))

  (defun calendar-one-month-backward ()
    (interactive)
    (org-eval-in-calendar '(calendar-backward-month 1)))

  (defun calendar-one-year-forward ()
    (interactive)
    (org-eval-in-calendar '(calendar-forward-year 1)))

  (defun calendar-one-year-backward ()
    (interactive)
    (org-eval-in-calendar '(calendar-backward-year 1)))

  :general-config
  (insert-mode-major-mode
    :keymaps '(org-read-date-minibuffer-local-map)
    "M-h"    'calendar-one-day-backward
    "M-k"    'calendar-one-week-backward
    "M-j"    'calendar-one-week-forward
    "M-l"    'calendar-one-day-forward

    "M-H"    'calendar-one-month-backward
    "M-K"    'calendar-one-year-backward
    "M-J"    'calendar-one-year-forward
    "M-L"    'calendar-one-month-forward))

(use-package org-ql :defer t)

(use-package org-wild-notifier :defer t)

(use-package org-contrib :defer t)

(use-package org-present :defer t)

(use-package org-cliplink :defer t)

(use-package org-rich-yank :defer t)

(use-package org-element
  :straight (:type built-in)
  :defer t)

(use-package valign
  :hook ((markdown-mode . valign-mode)
         (org-mode      . valign-mode)))

(use-package org-appear
  :defer t
  :hook  (org-mode . org-appear-mode))

(use-package org-sticky-header :defer t)

(use-package org-download
  :defer t
  :commands (org-download-dnd org-download-dnd-base64)
  :init
  ;; Register drag-and-drop handlers up front, as `org-download-enable' would,
  ;; but via autoloads: loading org-download blocks for ~0.6s.
  (setq dnd-protocol-alist
        `(("^\\(https?\\|ftp\\|file\\|nfs\\):" . org-download-dnd)
          ("^data:" . org-download-dnd-base64)
          ,@(seq-remove (lambda (entry)
                          (memq (cdr entry)
                                '(org-download-dnd org-download-dnd-base64)))
                        dnd-protocol-alist))))

(use-package htmlize :defer t)

(use-package verb :defer t)

(use-package org-anki :defer t)

(use-package ob-racket
  :straight (ob-racket
             :type git :host github :repo "hasu/emacs-ob-racket"
             :files ("*.el" "*.rkt"))
  :defer t
  :config
  (add-hook 'ob-racket-pre-runtime-library-load-hook
            #'ob-racket-raco-make-runtime-library)
  (add-to-list 'org-src-lang-modes '("racket" . racket)))

(use-package ob-restclient :defer t)

(use-package ob-http :defer t)

(use-package ob-nix
  :straight
  (ob-nix :type git
          :host github
          :repo "emacsmirror/ob-nix"
          :branch "master")
  :defer t)

(use-package ob-gptel
  :straight (ob-gptel :type git :host github
                      :repo  "jwiegley/ob-gptel")
  :defer t)

(use-package ob
  :straight (:type built-in)
  :hook (org-babel-after-execute
         . (lambda ()
             (when org-inline-image-overlays
               (org-redisplay-inline-images))))
  :defer t
  :config
  ;; Load babel languages on first use instead of eagerly through
  ;; `org-babel-do-load-languages', which costs ~0.3s on every Org startup.
  (defvar elispm/org-babel-lang-aliases
    '(("elisp" . "emacs-lisp")
      ("sh"    . "shell")
      ("bash"  . "shell")
      ("zsh"   . "shell")
      ("c++"   . "C")
      ("cpp"   . "C"))
    "Source block languages whose babel library is named differently.")

  (defun elispm/org-babel-lazy-load (lang)
    "Require the babel library for LANG unless it is already available."
    (when (and (stringp lang)
               (not (fboundp (intern (concat "org-babel-execute:" lang)))))
      (let ((lib (or (cdr (assoc lang elispm/org-babel-lang-aliases)) lang)))
        (require (intern (concat "ob-" lib)) nil t))))

  (define-advice org-babel-execute-src-block
      (:before (&optional _arg info _params &rest _) elispm/lazy-load)
    (elispm/org-babel-lazy-load
     (car (or info (org-babel-get-src-block-info 'no-eval)))))

  (define-advice org-babel-confirm-evaluate
      (:before (info) elispm/lazy-load)
    (elispm/org-babel-lazy-load (car info)))

  :general-config
  (local-leader
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "b"          (which-key-prefix :babel)
    "bp"         'org-babel-previous-src-block
    "bn"         'org-babel-next-src-block
    "be"         'org-babel-execute-maybe
    "bu"         'org-babel-goto-src-block-head
    "bg"         'org-babel-goto-named-src-block
    "br"         'org-babel-goto-named-result
    "bb"         'org-babel-execute-buffer
    "bs"         'org-babel-execute-subtree
    "bd"         'org-babel-demarcate-block
    "bt"         'org-babel-tangle
    "bf"         'org-babel-tangle-file
    "bc"         'org-babel-check-src-block
    "bj"         'org-babel-insert-header-arg
    "bl"         'org-babel-load-in-session
    "bi"         'org-babel-lob-ingest
    "bI"         'org-babel-view-src-block-info
    "bz"         'org-babel-switch-to-session
    "bZ"         'org-babel-switch-to-session-with-code
    "ba"         'org-babel-sha1-hash
    "bx"         'org-babel-do-key-sequence-in-edit-buffer))

(use-package org-capture
  :straight nil
  :defer    t
  :custom
  (org-capture-templates
   `(("t" "TODO" entry (file+headline ,(concat org-directory "/TODO.org") "Tasks")
      "** TODO %?          :%^{Tag}:\n\nEntered on %U\n%i\n%a\n")
     ("l" "TIL" entry (file+headline ,(concat org-directory "/TIL.org") "TIL")
      "** %?          :%^{Tag}:\n\nEntered on %U\n%i\n%a\n")
     ("c" "Clipboard" entry (file+headline ,(concat org-directory "/Clipboard.org") "Clipboard")
      "** %?          :%^{Tag}:\n\nEntered on %U\n%i\n%a\n")
     ("a" "Journal" entry (file+datetree,(concat org-directory "/Journal.org"))
      "** %U\n\n%?\n%i\n")
     ("n" "ShowerThoughts" entry (file+headline ,(concat org-directory "/ShowerThoughts.org") "ShowerThoughts")
      "** %?          :%^{Tag}:\n\nEntered on %U\n%i\n%a\n")
     ("T" "Thought Record" entry
      (file+headline ,(concat org-directory "/ThoughtRecord.org")
                     "Thought Record")
      (file ,(concat user-emacs-directory "/CaptureTemplates/Org/ThoughtRecordTemplate.org"))
      :empty-lines 1)))
  :general-config
  (local-leader
    :major-modes '(org-capture-mode t)
    :keymaps     '(org-capture-mode-map)
    ","          'org-capture-finalize
    "a"          'org-capture-kill
    "c"          'org-capture-finalize
    "k"          'org-capture-kill
    "r"          'org-capture-refile))

(use-package org-agenda
  :straight nil
  :defer    t
  :custom
  (org-agenda-clockreport-parameter-plist
   '(:link t :scope subtree :maxlevel 2 :step day :block thisweek :stepskip0 t :fileskip0 t)))

(use-package org-src
  :straight nil
  :defer    t
  :custom
  (org-src-window-setup 'split-window-below)
  (org-src-fontify-natively t)
  (org-src-tab-acts-natively t)
  (org-edit-src-content-indentation 0)
  :config
  ;; Native fontification calls each block's major mode in a hidden
  ;; " *org-src-fontification:MODE*" buffer.  Skip mode hooks there: they
  ;; only cost time (eglot-ensure for lua, slime for lisp, ...).
  (define-advice run-mode-hooks (:before-until (&rest _) elispm/org-src-fontify)
    (string-prefix-p " *org-src-fontification:" (buffer-name)))

  (defvar elispm/org-src-fontify-fallback-modes
    '((racket-mode . scheme-mode))
    "Light modes used to fontify src blocks while the real mode is unloaded.
Editing with \\[org-edit-special] still uses the real mode.")

  (defvar elispm/org-src-fontifying nil)

  (define-advice org-src-font-lock-fontify-block
      (:around (orig &rest args) elispm/fallback-modes)
    (let ((elispm/org-src-fontifying t))
      (apply orig args)))

  (define-advice org-src-get-lang-mode
      (:filter-return (mode) elispm/fallback-modes)
    (or (and elispm/org-src-fontifying
             (autoloadp (symbol-function mode))
             (cdr (assq mode elispm/org-src-fontify-fallback-modes)))
        mode))
  :general-config
  (local-leader
    :major-modes '(org-src-mode t)
    :keymaps     '(org-src-mode-map)
    ","          'org-edit-src-exit
    "a"          'org-edit-src-abort
    "c"          'org-edit-src-exit
    "k"          'org-edit-src-abort
    "'"          'org-edit-src-exit))

(use-package org-habit
  :straight (:type built-in)
  :after    org-agenda)

(use-package org-compat
  :straight nil
  :defer t
  :custom
  (org-latex-create-formula-image-program 'dvisvgm))

(use-package org-roam
  :defer t
  :custom
  ;; Default Org-Roam directory. Multiple org-roam directories are registered separately using `.dir-locals.el`.
  (org-roam-directory (if android-p "~/storage/shared/OrgRoam/" "~/OrgRoam/"))
  (org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (org-roam-completion-everywhere t)
  (org-roam-dailies-directory "Dailies/")
  (org-roam-capture-templates
   `(("d" "Default" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/DefaultTemplate.org"))
      :if-new (file+head "${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("e" "New English Expression" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewEnglishExpressionTemplate.org"))
      :if-new (file+head "Languages/English/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("q" "New English Memorable Quote" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewEnglishMemorableQuoteTemplate.org"))
      :if-new (file+head "Languages/English/Quotes/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("f" "New English Flashback" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewEnglishFlashbackTemplate.org"))
      :if-new (file+head "Languages/English/Flashbacks/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("j" "New Japanese Word" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewJapaneseWordTemplate.org"))
      :if-new (file+head "Languages/Japanese/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("J" "New Japanese Word Group" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewJapaneseWordGroupTemplate.org"))
      :if-new (file+head "Languages/Japanese/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("v" "New Japanese Lyrics" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewJapaneseLyricsTemplate.org"))
      :if-new (file+head "Languages/Japanese/Lyrics/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)
     ("F" "New Japanese Flashback" plain
      (file ,(concat user-emacs-directory "/CaptureTemplates/OrgRoam/NewJapaneseFlashbackTemplate.org"))
      :if-new (file+head "Languages/Japanese/Flashbacks/${slug}.org" "#+TITLE: ${title}\n#+DATE:%U\n")
      :unnarrowed t)))
  :general-config
  (local-leader
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "r"          (which-key-prefix "org-roam")
    "rc"         'org-roam-capture
    "rf"         'org-roam-node-find
    "rg"         'org-roam-graph
    "ri"         'org-roam-node-insert
    "rI"         'org-id-get-create
    "rl"         'org-roam-buffer-toggle
    "ra"         'org-roam-alias-add
    "ru"         'org-roam-ui-mode

    "rd"         (which-key-prefix "org-roam-dailies")
    "rdy"        'org-roam-dailies-goto-yesterday
    "rdt"        'org-roam-dailies-goto-today
    "rdT"        'org-roam-dailies-goto-tomorrow
    "rdd"        'org-roam-dailies-goto-date

    "rt"         (which-key-prefix "org-roam-tags")
    "rta"        'org-roam-tag-add
    "rtr"        'org-roam-tag-remove)
  :config
  (defvar oc-capture-prmt-history nil
    "History of prompt answers for org capture.")
  (defun oc/prmt (prompt variable)
    "PROMPT for string, save it to VARIABLE and insert it."
    (make-local-variable variable)
    (set variable (read-string (concat prompt ": ") nil oc-capture-prmt-history)))
  (org-roam-db-autosync-mode))

(use-package org-roam-ui
  :defer t
  :commands (org-roam-ui-mode org-roam-ui-open)
  :custom
  (org-roam-ui-sync-theme t)
  (org-roam-ui-follow t)
  (org-roam-ui-update-on-save t)
  (org-roam-ui-open-on-start t))

(use-package org-indent
  :straight nil
  :defer    t)

(use-package org-clock
  :straight nil
  :after    org
  :custom
  ;; Save the running clock and all clock history when exiting Emacs, load it on startup
  (org-clock-persist t)
  ;; Resume clocking task on clock-in if the clock is open
  (org-clock-in-resume t)
  ;; Do not prompt to resume an active clock, just resume it
  (org-clock-persist-query-resume nil)
  ;; Change tasks to WORKING when clocking in
  (org-clock-in-switch-to-state "WORKING")
  ;; Change tasks to DONE when clocking out
  ;; org-clock-out-switch-to-state "DONE"
  ;; Save clock data and state changes and notes in the LOGBOOK drawer
  (org-clock-into-drawer t)
  ;; Don't remove clocks with 0:00 duration
  (org-clock-out-remove-zero-time-clocks nil)
  ;; Clock out when moving task to a done state
  (org-clock-out-when-done t)
  ;; Enable auto clock resolution for finding open clocks
  (org-clock-auto-clock-resolution 'when-no-clock-is-running)
  ;; Include current clocking task in clock reports
  (org-clock-report-include-clocking-task t)
  (org-clock-idle-time nil)
  (org-clock-persist-file (cache: "org-clock-save.el"))
  :general-config
  (local-leader
    :major-modes '(org-mode t)
    :keymaps     '(org-mode-map)
    "cc"         'org-clock-cancel
    "cd"         'org-clock-display
    "cg"         'org-clock-goto
    "ci"         'org-clock-in
    "cI"         'org-clock-in-last
    "cj"         'org-clock-jump-to-current-clock
    "co"         'org-clock-out
    "cr"         'org-clock-report
    "cR"         'org-resolve-clocks
    "ct"         'org-clock-modify-effort-estimate
    "cT"         'org-generate-time-table)
  :config
  (defun org-generate-time-table ()
    "Spawn time table for the week."
    (interactive)
    (insert
     "#+BEGIN: clocktable :maxlevel 6 :block thisweek :scope file :step day :stepskip0 t :fileskip0 t\n#+END:")
    (org-ctrl-c-ctrl-c))

  ;; Resume clocking task when emacs is restarted
  (org-clock-persistence-insinuate))

(use-package org-journal
  :defer t
  :mode ("Journal/[0-9]\\{8\\}\\.org\\'" . org-journal-mode)
  :custom
  (org-journal-file-format "%Y%m%d.org")
  (org-journal-dir (if android-p
                       "~/storage/shared/Org/Journal/"
                     "~/Org/Journal/"))
  :general
  (local-leader
    :major-modes '(calendar-mode t)
    :keymaps     '(calendar-mode-map)
    "r"          'org-journal-read-entry
    "i"          'org-journal-new-date-entry
    "n"          'org-journal-next-entry
    "p"          'org-journal-previous-entry
    "s"          'org-journal-search-forever
    "w"          'org-journal-search-calendar-week
    "m"          'org-journal-search-calendar-month
    "y"          'org-journal-search-calendar-year)
  :general-config
  (local-leader
    :major-modes '(org-journal-mode t)
    :keymaps     '(org-journal-mode-map)
    "j"          'org-journal-new-entry
    "n"          'org-journal-next-entry
    "p"          'org-journal-previous-entry))

(use-package org-tempo
  :straight (:type built-in)
  :after org
  :custom
  (org-structure-template-alist '(("sh" . "src sh")
                                  ("rust" . "src rustic")
                                  ("el" . "src emacs-lisp")
                                  ("li" . "src lisp")
                                  ("sc" . "src scheme")
                                  ("ql" . "src ql-tree-sitter")
                                  ("py" . "src python")
                                  ("yaml" . "src yaml")
                                  ("json" . "src json")
                                  ("gfm" . "src gfm")
                                  ("txt" . "src text"))))

(use-package org-web-tools :defer t)

;; Maps and Org geo links

(use-package osm
  :defer t
  :commands osm-home
  :bind
  ("C-c M" . osm-prefix-map)
  (:map osm-mode-map
        ("<magnify-up>" . elispm/osm-magnify)
        ("<magnify-down>" . elispm/osm-magnify))
  :init
  ;; Global Visual Line mode runs after `osm-mode-hook'.
  (define-advice turn-on-visual-line-mode (:before-while () elispm/skip-osm)
    (not (derived-mode-p 'osm-mode)))
  :hook
  (osm-mode . (lambda ()
                ;; Wrapped lines break the map's tile grid.
                (visual-line-mode -1)
                (when (fboundp 'adaptive-wrap-prefix-mode)
                  (adaptive-wrap-prefix-mode -1))
                (setq-local truncate-lines t)))
  :custom
  (osm-default-zoom 15)
  (osm-home '(40.7536 -73.9832 15)) ; Bryant Park, Midtown Manhattan
  :config
  (defun elispm/osm-embed-tile-image (image)
    "Embed the bitmap background of SVG tile IMAGE for emacs-mac.
Avoid external SVG image references, which can display stale or wrong tiles
on Mac builds.  Leave plain bitmap tiles and placeholders unchanged."
    (let* ((properties (cdr image))
           (file (plist-get properties :base-uri))
           (data (plist-get properties :data)))
      (if (and (eq (plist-get properties :type) 'svg)
               (stringp file) (stringp data) (file-readable-p file))
          (let* ((mime (pcase (downcase (or (file-name-extension file) ""))
                         ((or "jpg" "jpeg") "image/jpeg")
                         ("webp" "image/webp")
                         (_ "image/png")))
                 (uri (concat "data:" mime ";base64,"
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally file)
                                (base64-encode-string (buffer-string) t))))
                 (image (copy-tree image)))
            (setcdr image
                    (plist-put
                     (cdr image) :data
                     (replace-regexp-in-string
                      (regexp-quote
                       (concat "xlink:href='" (file-name-nondirectory file) "'"))
                      (concat "xlink:href='" uri "'") data t t)))
            image)
        image)))

  (defun elispm/osm-revert (&rest _)
    "Rebuild OSM maps without clearing emacs-mac's shared image cache.
Keep decoded images intact: globally clearing them can corrupt map tiles
and unrelated tab-bar icons on emacs-mac.  Like OSM's normal revert, this
uses the on-disk tile cache rather than forcing a server download."
    (setq osm--tile-cache nil)
    (osm--each
     (setq osm--overlays nil)
     (osm--update)))

  ;; Remove the earlier repaint workaround when re-evaluating this block.
  (advice-remove 'osm--revert 'osm--revert@elispm/redraw-mac-display)
  (when (eq window-system 'mac)
    (advice-add 'osm--draw-tile :filter-return #'elispm/osm-embed-tile-image)
    (advice-add 'osm--revert :override #'elispm/osm-revert))

  (defvar-local elispm/osm-magnification 0.0
    "Accumulated logarithmic pinch magnification for the current map.")

  (defun elispm/osm-magnify (event)
    "Zoom the map under emacs-mac magnify EVENT around the pointer.
Accumulate continuous pinch deltas; each 30 percent change is one level."
    (interactive "e")
    (with-selected-window (posn-window (event-start event))
      (when (derived-mode-p 'osm-mode)
        (let* ((properties (nth 3 event))
               (phase (plist-get properties :phase))
               (delta (plist-get properties :magnification))
               (step (log 1.3)))
          (when (eq phase 'began)
            (setq elispm/osm-magnification 0.0))
          (cond
           ((memq phase '(ended cancelled))
            (setq elispm/osm-magnification 0.0))
           ((null phase)
            ;; Smart magnify (two-finger double tap) has no pinch phase.
            (if (eq (event-basic-type event) 'magnify-down)
                (osm-mouse-zoom-out event)
              (osm-mouse-zoom-in event)))
           ((and (numberp delta) (> delta -1.0))
            (setq elispm/osm-magnification
                  (+ elispm/osm-magnification (log (+ 1.0 delta))))
            (let ((levels (truncate (/ elispm/osm-magnification step))))
              (setq elispm/osm-magnification
                    (- elispm/osm-magnification (* levels step)))
              (dotimes (_ (abs levels))
                (if (> levels 0)
                    (osm-mouse-zoom-in event)
                  (osm-mouse-zoom-out event))))))))))

  (evil-set-initial-state 'osm-mode 'normal)
  :general-config
  (normal-mode-major-mode
    :major-modes '(osm-mode t)
    :keymaps     '(osm-mode-map)
    "SPC"        nil
    ;; Keep Evil's mouse selection from taking over map clicks and drags.
    "<down-mouse-1>" 'osm-mouse-drag
    "<mouse-1>"      'osm-mouse-pin
    "<drag-mouse-1>" 'ignore
    "h"          'osm-left
    "j"          'osm-down
    "k"          'osm-up
    "l"          'osm-right
    "H"          'osm-left-left
    "J"          'osm-down-down
    "K"          'osm-up-up
    "L"          'osm-right-right
    "+"          'osm-zoom-in
    "="          'osm-zoom-in
    "-"          'osm-zoom-out
    "/"          'osm-search
    "gh"         'osm-home
    "gj"         'osm-jump
    "gg"         'osm-goto
    "gu"         'osm-url
    "gr"         'revert-buffer
    "c"          'osm-center
    "r"          'osm-route
    "v"          'osm-server
    "b"          'osm-bookmark-set
    "n"          'osm-rename
    "d"          'osm-delete
    "f"          'osm-open
    "F"          'osm-hide
    "yy"         'osm-save-url
    "yl"         'org-store-link
    "o"          'clone-buffer
    "q"          'quit-window))

;; Exporters

(use-package ox-latex
  :straight nil
  :defer t
  :custom
  (org-latex-prefer-user-labels t))

(use-package ox-publish
  :straight nil
  :defer t
  :custom
  (org-publish-timestamp-directory (cache: ".org-timestamps/")))

(use-package ox-epub
  :defer t)

(use-package ox-gfm
  :defer t)

(use-package ox-asciidoc
  :defer t)

(use-package ox-pandoc
  :defer t
  :custom
  (org-pandoc-options-for-gfm '((wrap . none) (toc . false))))

;; Esup config ======================================
;; ==================================================

(use-package esup
  :defer t
  :custom
  (esup-user-init-file (file-truename "~/.emacs.d/init.el")
                       esup-depth 0))

;; macOS Settings ===================================
;; ==================================================

(when (and macOS-p (boundp 'mac-system-move-file-to-trash-use-finder))
  (setq mac-system-move-file-to-trash-use-finder t)
  (setq mac-function-modifier 'hyper
        mac-option-modifier   'meta
        mac-command-modifier  'super)
  (setq mac-pass-command-to-system nil
        mac-pass-control-to-system nil)
  (set-fontset-font t nil "SF Pro Display" nil 'append))

(use-package launchctl
  :when  macOS-p
  :defer t
  :mode  ("\\.plist\\'" . nxml-mode)
  :general-config
  (normal-mode-major-mode
    :major-modes '(launchctl-mode t)
    :keymaps     '(launchctl-mode-map)
    "q"          'quit-window
    "s"          'tabulated-list-sort
    "g"          'launchctl-refresh
    "n"          'launchctl-new
    "e"          'launchctl-edit
    "v"          'launchctl-view
    "l"          'launchctl-load
    "u"          'launchctl-unload
    "r"          'launchctl-reload
    "S"          'launchctl-start
    "K"          'launchctl-stop
    "R"          'launchctl-restart
    "D"          'launchctl-remove
    "d"          'launchctl-disable
    "E"          'launchctl-enable
    "i"          'launchctl-info
    "f"          'launchctl-filter
    "="          'launchctl-setenv
    "#"          'launchctl-unsetenv
    "h"          'launchctl-help))

(use-package osx-dictionary
  :when macOS-p
  :commands
  (osx-dictionary-search-pointer
   osx-dictionary-search-input
   osx-dictionary-cli-find-or-recompile)
  :general-config
  (normal-mode-major-mode
    :major-modes '(osx-dictionary-mode t)
    :keymaps     '(osx-dictionary-mode-map)
    "q" 'osx-dictionary-quit
    "r" 'osx-dictionary-read-word
    "s" 'osx-dictionary-search-input
    "o" 'osx-dictionary-open-dictionary.app))

(use-package osx-trash
  :when (and macOS-p (not (boundp 'mac-system-move-file-to-trash-use-finder)))
  :config (osx-trash-setup))

(use-package osx-clipboard
  :when macOS-p
  :commands
  (osx-clipboard-paste-function osx-clipboard-cut-function)
  :custom
  (interprogram-cut-function (lambda (text &rest ignore)
                               (if (display-graphic-p)
                                   (gui-select-text text)
                                 (osx-clipboard-cut-function text))))
  (interprogram-paste-function (lambda ()
                                 (if (display-graphic-p)
                                     (gui-selection-value)
                                   (osx-clipboard-paste-function)))))

(use-package reveal-in-osx-finder
  :when macOS-p
  :commands reveal-in-osx-finder)

(agnostic-key
  "s-v"  'yank
  "s-c"  'org-capture
  "s-w"  'delete-window
  "s-W"  'delete-frame
  "s-N"  'make-frame
  "s-`"  'other-frame
  "s-z"  'undo
  "s-s"  'save-buffer
  "s-:"  'previous-error
  "s-\"" 'next-error)

;; Linux Settings ===================================
;; ==================================================

(when linux-p "TODO")

;; ChromeOS Settings ================================
;; ==================================================

(when chromeOS-p
  (setq x-super-keysym 'meta
        x-meta-keysym 'super))

;; Quickrun config ==================================
;; ==================================================

(use-package quickrun
  :defer t
  :general
  (local-leader
    :major-modes '(prog-mode t)
    :keymaps     '(prog-mode-map)
    "q"          '(which-key-prefix "quickrun")
    "qq"         'quickrun
    "qs"         'quickrun-select
    "qr"         'quickrun-region
    "qa"         'quickrun-with-arg
    "q$"         'quickrun-shell
    "qc"         'quickrun-compile-only
    "qC"         'quickrun-compile-only-select
    "qR"         'quickrun-replace-region
    "qm"         'quickrun-autorun-mode))

;; Search Functionalities ===========================
;; ==================================================

(use-package rg
  :defer t
  :config
  (rg-enable-default-bindings))

(use-package ag
  :defer t
  :general-config
  (normal-mode-major-mode
    :major-modes '(ag-mode t)
    :keymaps     '(ag-mode-map)
    "C-j"        'next-error
    "C-k"        'previous-error))

;; Occur / Wgrep ====================================
;; ==================================================

(use-package wgrep
  :defer t)

(use-package occur
  :straight (:type built-in)
  :defer t)

;; Isearch ==========================================
;; ==================================================

(use-package isearch
  :straight (:type built-in)
  :custom
  (isearch-lazy-count t)
  (lazy-count-prefix-format "(%s/%s) ")
  (lazy-count-suffix-format " [%s/%s]"))

;; CodeQL config ====================================
;; ==================================================

(use-package emacs-codeql
  :mode (("\\.qll?\\'" . ql-tree-sitter-mode)
         ("\\.dil\\'" . ql-tree-sitter-mode))
  :hook (ql-tree-sitter-mode . (lambda ()
                                 (setq indent-tabs-mode nil)
                                 ;; The QL server's check only starts once a
                                 ;; didChange arrives; the global 0.2s idle delay
                                 ;; holds it back until typing stops (Neovim sends
                                 ;; while typing), so send almost immediately here.
                                 (setq-local eglot-send-changes-idle-time 0.05)))
  :straight
  (emacs-codeql :type git
                :host github
                :repo "anticomputer/emacs-codeql"
                :branch "main"
                :files (:defaults "bin" "queries")
                :fork (:host github
                             :repo "jeongsoolee09/emacs-codeql"
                             :branch "main"))
  :commands (codeql-next-alert
             codeql-previous-alert
             codeql-next-alert-location
             codeql-previous-alert-location
             codeql-query-servers)
  :custom
  (codeql-transient-binding "C-c q")
  (codeql-configure-eglot-lsp t)
  (codeql-search-paths '("./"))
  :general-config
  (local-leader
    :major-modes '(ql-tree-sitter-mode t)
    :keymaps     '(ql-tree-sitter-mode-map)
    "'"          'codeql-transient-query-server-interact

    "="          (which-key-prefix "format")
    "=="         'codeql-format
    "=r"         'codeql-format-region

    "r"          (which-key-prefix "results")
    "rc"         'codeql-clear-state-dirs
    "rC"         'codeql-query-history-compare

    "s"          (which-key-prefix "server")
    "ss"         'codeql-query-server-start
    "sk"         'codeql-transient-query-server-stop
    "sr"         'codeql-query-server-restart
    "sm"         'codeql-query-servers
    "si"         'codeql-query-server-inherit
    "sK"         'codeql-cli-servers-shutdown

    "e"          (which-key-prefix "run")
    "er"         'codeql-query-server-run-query
    "ee"         'codeql-query-server-quick-eval
    "ep"         'codeql-query-server-quick-eval-predicate
    "ec"         'codeql-query-server-quick-eval-count
    "ex"         'codeql-query-server-cancel-query

    "p"          (which-key-prefix "performance")
    "pp"         'codeql-query-performance
    "pc"         'codeql-query-performance-compare

    "a"          (which-key-prefix "AST")
    "aa"         'codeql-view-ast
    "ac"         'codeql-clear-refs-defs-ast-cache

    "d"          (which-key-prefix "database")
    "dr"         'codeql-query-server-register-database
    "do"         'codeql-database-open-source-archive-file
    "du"         'codeql-database-delete-lock
    "dd"         'codeql-database-dired
    "dy"         'codeql-database-copy-path

    "h"          (which-key-prefix "history")
    "hq"         'codeql-query-history
    "hd"         'codeql-database-history

    "v"          (which-key-prefix "options")
    "vs"         'codeql-set-max-paths)

  ;; results buffers use codeql-results-mode (derived from org-mode)
  (local-leader
    :major-modes '(codeql-results-mode t)
    :keymaps     '(codeql-results-mode-map)
    "q"          (which-key-prefix "codeql")
    "qg"         'codeql-results-goto-location
    "qD"         'codeql-results-diagnostics-mode
    "qn"         'codeql-results-next-page
    "qp"         'codeql-results-previous-page
    "qj"         'codeql-results-goto-page
    "q<"         'codeql-results-first-page
    "q>"         'codeql-results-last-page
    "qs"         'codeql-results-sort
    "qr"         'codeql-results-select-result-set)

  :config
  (defun elispm/clear-codeql-variables ()
    (interactive)
    (setq codeql--path-problem-max-paths 10)

    ;; local connection state
    (setq codeql--query-server nil)

    ;; local database state
    (setq codeql--active-database nil)
    (setq codeql--active-database-language nil)
    (setq codeql--database-dataset-folder nil)
    (setq codeql--database-source-location-prefix nil)
    (setq codeql--database-source-archive-zip nil)
    (setq codeql--database-source-archive-root nil)
    (setq codeql--library-path nil)
    (setq codeql--dbscheme nil)

    ;; local query id state
    (setq codeql--query-server-client-id 0)
    (setq codeql--query-server-progress-id 0)
    (setq codeql--query-server-evaluate-id 0)

    ;; local query history
    (setq codeql--completed-query-history nil)))

(use-package souffle-mode
  :straight (souffle-mode :host github
                          :repo "souffle-lang/souffle-mode")
  :defer t)

;; Tree-sitter config ===============================
;; ==================================================

;; LambdaMachine links the grammars here (see Common/modules/emacs-treesitter.nix).
;; Without them (e.g. on plain Termux), the classic major modes stay.
(defvar elispm/treesit-grammar-directory
  (expand-file-name "emacs/tree-sitter"
                    (or (getenv "XDG_DATA_HOME") "~/.local/share")))

(defvar treesit-grammars-p
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)
       (file-directory-p elispm/treesit-grammar-directory))
  "Do I have the tree-sitter grammars?")

(use-package treesit
  :straight (:type built-in)
  :when treesit-grammars-p
  :defer t
  :custom
  (treesit-extra-load-path (list elispm/treesit-grammar-directory))
  (major-mode-remap-alist '((sh-mode         . bash-ts-mode)
                            (c-mode          . c-ts-mode)
                            (c++-mode        . c++-ts-mode)
                            (c-or-c++-mode   . c-or-c++-ts-mode)
                            (csharp-mode     . csharp-ts-mode)
                            (css-mode        . css-ts-mode)
                            (js-mode         . js-ts-mode)
                            (javascript-mode . js-ts-mode)
                            (js-json-mode    . json-ts-mode)
                            (json-mode       . json-ts-mode)
                            (python-mode     . python-ts-mode)
                            (conf-toml-mode  . toml-ts-mode)
                            (toml-mode       . toml-ts-mode)
                            (yaml-mode       . yaml-ts-mode))))

(use-package combobulate
  ;; Upstream marks its `require's with ;;;###autoload, so the generated
  ;; autoloads file loads all of combobulate (~120ms) at startup.
  :straight (combobulate :type git :host github
                         :repo "mickeynp/combobulate"
                         :build (:not autoloads))
  :when treesit-grammars-p
  :commands combobulate-mode
  ;; Combobulate only works in tree-sitter buffers; `prog-mode' alone would
  ;; also load it for *scratch* and Elisp.
  :hook (prog-mode . elispm/maybe-combobulate-mode)
  :init
  (defun elispm/maybe-combobulate-mode ()
    "Enable `combobulate-mode' if the buffer uses tree-sitter."
    (when (and (fboundp 'treesit-parser-list) (treesit-parser-list))
      (combobulate-mode)))
  :general
  (normal-mode-major-mode
    :keymaps     '(combobulate-key-map)
    "M-h"        'combobulate-navigate-up
    "M-j"        'combobulate-navigate-next
    "M-k"        'combobulate-navigate-previous
    "M-l"        'combobulate-navigate-down
    "M-H"        'combobulate-drag-up
    "M-J"        'combobulate-drag-down
    "M-K"        'combobulate-drag-up
    "M-L"        'combobulate-drag-down)

  (visual-mode-major-mode
    :keymaps     '(combobulate-key-map)
    "M-h"        'combobulate-navigate-up
    "M-j"        'combobulate-navigate-next
    "M-k"        'combobulate-navigate-previous
    "M-l"        'combobulate-navigate-down))

;; Eglot config =====================================
;; ==================================================

(use-package eglot
  :hook
  ((rustic-mode  . eglot-ensure)
   (clojure-mode . eglot-ensure)
   (python-mode  . eglot-ensure)
   (python-ts-mode . eglot-ensure)
   (tuareg-mode  . eglot-ensure)
   (cpp-mode     . eglot-ensure)
   (c-mode       . eglot-ensure)
   (c-ts-mode    . eglot-ensure)
   (c++-mode     . eglot-ensure)
   (c++-ts-mode  . eglot-ensure)
   (csharp-mode  . eglot-ensure)
   (csharp-ts-mode . eglot-ensure)
   (ql-tree-sitter-mode . eglot-ensure)
   (js-mode      . eglot-ensure)
   (js-ts-mode   . eglot-ensure)
   (json-mode    . eglot-ensure)
   (json-ts-mode . eglot-ensure)
   (nix-mode     . eglot-ensure)
   (go-mode      . eglot-ensure)
   (lua-mode     . eglot-ensure))

  :custom
  (eglot-stay-out-of '(company))   ; I use corfu instead
  (eglot-send-changes-idle-time 0.2)
  (flymake-no-changes-timeout 0.2)

  :general-config
  (local-leader
    :keymaps '(eglot-mode-map)
    "a"      (which-key-prefix "LSP")
    "ar"     'eglot-reconnect
    "aa"     'eglot-code-actions
    "as"     'imenu
    "aS"     'consult-eglot-symbols
    "at"     'eglot-show-type-hierarchy
    "ac"     'eglot-show-call-hierarchy)

  :config
  (setq-default eglot-workspace-configuration
                '((lua_ls
                   (format
                    (defaultConfig
                     indent_style "space"
                     indent_size "2"))))))

(use-package eglot-x
  :straight (eglot-x :type git
                     :host github
                     :repo "nemethf/eglot-x")
  :after eglot
  :config (eglot-x-setup))

(use-package consult-eglot
  :after eglot
  :general-config
  (local-leader
    :keymaps '(eglot-mode-map)
    "as"     'consult-eglot-symbols))

(use-package dape
  :defer t)

;; eldoc-mode config ================================
;; ==================================================

(use-package eldoc
  :straight (:type built-in)
  :hook ((emacs-lisp-mode
          lisp-interaction-mode
          ielm-mode
          eval-expression-minibuffer-setup)
         . turn-on-eldoc-mode)
  :custom
  (eldoc-echo-area-use-multiline-p 3))

(use-package eldoc-box
  :when GUI-p
  :custom-face
  ;; (eldoc-box-border ((t (:inherit posframe-border :background unspecified))))
  (eldoc-box-body ((t (:inherit tooltip))))
  :custom
  (eldoc-box-lighter nil)
  (eldoc-box-only-multi-line t)
  (eldoc-box-clear-with-C-g t)
  :general
  (normal-mode-major-mode
    :major-modes '(eldoc-mode)
    "K"          'eldoc-box-help-at-point))

;; GPTel config =====================================
;; ==================================================

(use-package gptel
  :hook ((gptel-mode . gptel-highlight-mode)
         (gptel-mode . (lambda () (breadcrumb-local-mode -1))))
  :custom
  (gptel-model 'gpt-5.6-sol)
  (gptel-default-mode 'org-mode)
  (gptel-highlight-methods '(face))
  (gptel-prompt-prefix-alist '((markdown-mode . "# ")
                               (org-mode . "* ")
                               (text-mode . "# ")))
  :config
  (setq gptel-backend (gptel-make-gh-copilot "Copilot"))
  ;; Inkling 2 Mini on this Mac's CPU, where LambdaMachine's assistant.nix
  ;; runs it (~6 tokens/s): pick it in `gptel-menu' for private work.
  (when (file-exists-p
         "~/Library/LaunchAgents/org.nix-community.home.llama-assistant.plist")
    (gptel-make-openai "Inkling"
      :host "127.0.0.1:8184"
      :protocol "http"
      :stream t
      :models '(inkling-2-mini)))
  :general-config
  (local-leader
    :major-modes '(gptel-mode t)
    :keymaps     '(gptel-mode-map)
    "g"          (which-key-prefix "gptel")
    "RET"        nil
    "gs"         'gptel-send
    "gq"         'gptel-abort
    "gg"         'gptel-menu
    "ga"         'gptel-add
    "g."         'gptel-add-file
    "gt"         'gptel-org-set-topic
    "gp"         'gptel-org-set-properties
    "gr"         'gptel-rewrite)
  (normal-mode-major-mode
    :major-modes '(gptel-context-buffer-mode t)
    :keymaps     '(gptel-context-buffer-mode-map)
    "C-c C-c"    'gptel-context-confirm
    "C-c C-k"    'gptel-context-quit
    "RET"        'gptel-context-visit
    "n"          'gptel-context-next
    "p"          'gptel-context-previous
    "d"          'gptel-context-flag-deletion))

(use-package evil-collection-gptel
  :straight nil
  :after (gptel)
  :custom
  (evil-collection-gptel-want-ret-to-send nil)
  (evil-collection-gptel-want-shift-ret-to-send t))

(use-package agent-shell
  :defer t
  :commands (agent-shell-anthropic-start-claude-code
             agent-shell-openai-start-codex
             agent-shell-github-start-copilot)
  :custom
  (agent-shell-github-command nil)
  (agent-shell-github-acp-command '("copilot" "--acp")) ; NOTE always configure the Copilot CLI through its config file, or in Nix, using its home-manager module!
  (agent-shell-github-default-model-id "claude-opus-5.5")
  (agent-shell-github-default-session-mode-id "https://agentclientprotocol.com/protocol/session-modes#autopilot")
  (agent-shell-show-context-usage-indicator 't)
  (agent-shell-show-usage-at-turn-end t)
  (agent-shell-show-busy-indicator t)
  (agent-shell-highlight-blocks t)
  (agent-shell-context-sources '(files region error))
  (agent-shell-file-completion-enabled t)
  (agent-shell-thought-process-expand-by-default nil)
  (agent-shell-tool-use-expand-by-default nil)
  (agent-shell-user-message-expand-by-default nil)
  (agent-shell-preferred-agent-config 'copilot)
  (agent-shell-session-restore-verbosity 'first-last)
  ;; TODO: This :config is probably not needed anymore.
  :config
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t)
        agent-shell-openai-authentication
        (agent-shell-openai-make-authentication :login t))

  (defvar elispm/copilot-session-state-directory
    (expand-file-name "~/.copilot/session-state/")
    "Where Copilot keeps one directory per session, named by its session ID.")

  (defun elispm/copilot-session-field (key yaml)
    "Return the value of the top-level KEY in the YAML string, or nil."
    (-some->> (s-match (format "^%s: *\\(.*\\)$" (regexp-quote key)) yaml)
              cadr
              s-trim))

  (defun elispm/copilot-session-read (session-dir)
    "Read the workspace.yaml of SESSION-DIR into a plist, or nil if there is none."
    (let ((yaml-file (expand-file-name "workspace.yaml" session-dir)))
      (when (file-readable-p yaml-file)
        (let ((yaml (with-temp-buffer
                      (insert-file-contents yaml-file)
                      (buffer-string))))
          (list :id      (elispm/copilot-session-field "id" yaml)
                :client  (elispm/copilot-session-field "client_name" yaml)
                :cwd     (elispm/copilot-session-field "cwd" yaml)
                :name    (elispm/copilot-session-field "name" yaml)
                :updated (or (elispm/copilot-session-field "updated_at" yaml) "")
                :dir     session-dir)))))

  (defun elispm/copilot-cli-session-p (session)
    "Was SESSION started from the Copilot CLI?"
    (equal (plist-get session :client) "github/cli"))

  (defun elispm/copilot-session-in-use-p (session)
    "Is SESSION still held by a live Copilot process?"
    (->> (directory-files (plist-get session :dir) nil "\\`inuse\\.[0-9]+\\.lock\\'")
         (-map (-compose #'string-to-number #'cadr (-partial #'s-match "inuse\\.\\([0-9]+\\)")))
         (-some #'process-attributes)))

  (defun elispm/copilot-cli-sessions ()
    "Return the Copilot sessions started from the Copilot CLI, newest first."
    (->> (directory-files elispm/copilot-session-state-directory t "\\`[0-9a-f-]\\{36\\}\\'")
         (-keep #'elispm/copilot-session-read)
         (-filter #'elispm/copilot-cli-session-p)
         (-sort (-on #'string> (-rpartial #'plist-get :updated)))))

  (defun elispm/copilot-session-candidate (session)
    "Render SESSION as a `completing-read' candidate consed onto SESSION."
    (cons (format "%s  %-40s  %s%s"
                  (s-left 16 (plist-get session :updated))
                  (truncate-string-to-width (or (plist-get session :name) "(unnamed)") 40)
                  (abbreviate-file-name (or (plist-get session :cwd) "?"))
                  (if (elispm/copilot-session-in-use-p session) "  [in use]" ""))
          session))

  (defun elispm/agent-shell-resume-copilot-cli-session (session)
    "Resume SESSION, started from the Copilot CLI, in agent-shell at its original cwd."
    (interactive
     (let ((candidates (or (-map #'elispm/copilot-session-candidate (elispm/copilot-cli-sessions))
                           (user-error "No Copilot CLI sessions found"))))
       (list (alist-get (completing-read
                         "Resume Copilot CLI session: "
                         (lambda (string pred action)
                           (if (eq action 'metadata)
                               '(metadata (display-sort-function . identity))
                             (complete-with-action action candidates string pred)))
                         nil t)
                        candidates nil nil #'equal))))
    (let ((cwd (plist-get session :cwd)))
      (unless (and cwd (file-directory-p cwd))
        (user-error "Session directory no longer exists: %s" cwd))
      (or (not (elispm/copilot-session-in-use-p session))
          (yes-or-no-p "Session is still open in a Copilot CLI process; resume anyway? ")
          (user-error "Aborted"))
      (let ((agent-shell-cwd-function (-const cwd)))
        (agent-shell-resume-session (plist-get session :id)))))

  ;; Hmm:
  ;; (setq shell-maker-root-path
  ;;       (no-littering-expand-var-file-name "shell-maker/"))
  :general
  (global-leader
    "$"    (which-key-prefix "agent-shell")
    "$$"   'agent-shell
    "$t"   'agent-shell-toggle
    "$b"   'agent-shell-switch-buffer
    "$n"   'agent-shell-new-shell
    "$w"   'agent-shell-new-worktree-shell
    "$R"   'agent-shell-resume-session
    "$C"   'elispm/agent-shell-resume-copilot-cli-session
    "$c"   'agent-shell-prompt-compose
    "$s"   (which-key-prefix "start")
    "$sc"  'agent-shell-github-start-copilot
    "$sC"  'agent-shell-anthropic-start-claude-code
    "$so"  'agent-shell-openai-start-codex
    "$sg"  'agent-shell-google-start-gemini
    "$f"   'agent-shell-send-file-to
    "$r"   'agent-shell-send-region-to
    "$i"   'agent-shell-send-clipboard-image-to
    "$I"   'agent-shell-send-screenshot-to)
  :general-config
  (local-leader
    :major-modes '(agent-shell-mode t)
    :keymaps     '(agent-shell-mode-map)
    "RET"        'agent-shell-submit
    "k"          'agent-shell-interrupt
    "o"          'agent-shell-other-buffer
    "c"          'agent-shell-prompt-compose
    "f"          'agent-shell-fork
    "R"          'agent-shell-reload

    "s"          (which-key-prefix "session")
    "sm"         'agent-shell-set-session-mode
    "sM"         'agent-shell-cycle-session-mode
    "sv"         'agent-shell-set-session-model
    "st"         'agent-shell-set-session-thought-level
    "so"         'agent-shell-set-session-config-option
    "su"         'agent-shell-show-usage
    "sr"         'agent-shell-resume-session

    "q"          (which-key-prefix "queue")
    "qq"         'agent-shell-prompt-queue
    "qd"         'agent-shell-prompt-queue-remove
    "qr"         'agent-shell-prompt-queue-resume

    "i"          (which-key-prefix "insert")
    "if"         'agent-shell-send-file
    "io"         'agent-shell-send-other-file
    "ii"         'agent-shell-send-clipboard-image
    "is"         'agent-shell-send-screenshot
    "i!"         'agent-shell-insert-shell-command-output
    "ir"         'agent-shell-quote-region

    "y"          (which-key-prefix "copy")
    "yy"         'agent-shell-copy-last-output
    "ym"         'agent-shell-copy-as-markdown
    "ys"         'agent-shell-copy-session-id
    "yb"         'agent-shell-copy-source-block-at-point
    "yl"         'agent-shell-copy-link-url-at-point

    "z"          (which-key-prefix "fold")
    "zz"         'agent-shell-ui-toggle-fragment
    "za"         'agent-shell-ui-toggle-all-fragments
    "zn"         'agent-shell-narrow-to-block

    "d"          (which-key-prefix "debug")
    "dt"         'agent-shell-view-traffic
    "ds"         'agent-shell-save-traffic
    "dl"         'agent-shell-view-acp-logs
    "dL"         'agent-shell-toggle-logging
    "dx"         'agent-shell-reset-logs
    "do"         'agent-shell-open-transcript)
  ;; The viewport modes mirror `agent-shell-mode''s trie.
  (local-leader
    :major-modes '(agent-shell-viewport-edit-mode agent-shell-viewport-view-mode t)
    :keymaps     '(agent-shell-viewport-edit-mode-map agent-shell-viewport-view-mode-map)
    "k"          'agent-shell-viewport-interrupt
    "o"          'agent-shell-other-buffer
    "R"          'agent-shell-reload

    "s"          (which-key-prefix "session")
    "sm"         'agent-shell-viewport-set-session-mode
    "sM"         'agent-shell-viewport-cycle-session-mode
    "sv"         'agent-shell-viewport-set-session-model
    "st"         'agent-shell-viewport-set-session-thought-level

    "q"          (which-key-prefix "queue")
    "qq"         'agent-shell-viewport-prompt-queue
    "qd"         'agent-shell-viewport-prompt-queue-remove
    "qr"         'agent-shell-viewport-prompt-queue-resume

    "y"          (which-key-prefix "copy")
    "ys"         'agent-shell-viewport-copy-session-id

    "d"          (which-key-prefix "debug")
    "dt"         'agent-shell-viewport-view-traffic
    "ds"         'agent-shell-viewport-save-traffic
    "dl"         'agent-shell-viewport-view-acp-logs
    "do"         'agent-shell-viewport-open-transcript)
  (local-leader
    :major-modes '(agent-shell-viewport-edit-mode t)
    :keymaps     '(agent-shell-viewport-edit-mode-map)
    "RET"        'agent-shell-viewport-compose-send
    "S"          'agent-shell-viewport-compose-send-override
    "K"          'agent-shell-viewport-compose-cancel
    "p"          'agent-shell-viewport-compose-peek-last
    "/"          'agent-shell-viewport-search-history)
  (local-leader
    :major-modes '(agent-shell-viewport-view-mode t)
    :keymaps     '(agent-shell-viewport-view-mode-map)
    "r"          (which-key-prefix "reply")
    "rr"         'agent-shell-viewport-reply
    "rR"         'agent-shell-viewport-quote-reply
    "ry"         'agent-shell-viewport-reply-yes
    "rc"         'agent-shell-viewport-reply-continue
    "rm"         'agent-shell-viewport-reply-more
    "ra"         'agent-shell-viewport-reply-again
    "r1"         'agent-shell-viewport-reply-1
    "r2"         'agent-shell-viewport-reply-2
    "r3"         'agent-shell-viewport-reply-3
    "r4"         'agent-shell-viewport-reply-4
    "r5"         'agent-shell-viewport-reply-5
    "r6"         'agent-shell-viewport-reply-6
    "r7"         'agent-shell-viewport-reply-7
    "r8"         'agent-shell-viewport-reply-8
    "r9"         'agent-shell-viewport-reply-9)
  (local-leader
    :major-modes '(agent-shell-diff-mode t)
    :keymaps     '(agent-shell-diff-mode-map)
    "a"          'agent-shell-diff-accept-all
    "r"          'agent-shell-diff-reject-all
    "o"          'agent-shell-diff-open-file))

;; Voice config =====================================
;; ==================================================

;; Local dictation (voice.el); does nothing on Macs without the Nix-written
;; ~/.config/voice/config.json.
(use-package voice
  :straight nil
  :load-path "lisp"
  :commands (voice-dictate voice-command voice-cancel voice-set-language
             voice-correct voice-edit-corrections voice-mark voice-clear)
  :general
  (agnostic-key
    "C-s-m"      'voice-dictate
    "C-s-k"      'voice-command)
  (global-leader
    "av"         (which-key-prefix :voice)
    "avv"        'voice-dictate
    "avc"        'voice-command
    "avq"        'voice-cancel
    "ave"        'voice-correct
    "avE"        'voice-edit-corrections
    "avl"        'voice-set-language
    "avm"        'voice-mark
    "avM"        'voice-clear
    "avr"        'voice-repair))

;; Repair dictated text with the local model, reviewed as a word diff.
(use-package voice-repair
  :straight nil
  :load-path "lisp"
  :commands (voice-repair voice-repair-accept voice-repair-reject
                          voice-repair-next voice-repair-previous
                          voice-repair-accept-all voice-repair-reject-all))

;; Holodex config ===================================
;; ==================================================

(use-package holodex
  :straight (:host github :repo "toasted-cornkernels/holodex.el")
  :commands (holodex holodex-oshi holodex-clips holodex-channel holodex-search)
  :custom
  (holodex-read-file (no-littering-expand-var-file-name "holodex-read.eld"))
  (holodex-oshi-channels '("UC9p_lqQ0FEDz327Vgf5JwqA"   ; Koseki Bijou
                           "UCvN5h1ShZtc7nly3pezRayg"   ; Cecilia Immergreen
                           "UC8eitCE9Z6EwUCs-VUi1blg"   ; Achichi Mela
                           "UCSjQDxud2HkAO2DVD3lwxmw")) ; Hyakuto Kyoko
  :general
  (global-leader
    "ah"         (which-key-prefix :holodex)
    "ahh"        'holodex
    "aho"        'holodex-oshi
    "ahl"        'holodex-clips
    "ahc"        'holodex-channel
    "ahs"        'holodex-search)
  :general-config
  (normal-mode-major-mode
    :major-modes '(holodex-list-mode t)
    :keymaps     '(holodex-list-mode-map)
    "RET"        'holodex-play
    "a"          'holodex-play-audio
    "b"          'holodex-browse
    "c"          'holodex-open-channel
    "f"          'holodex-toggle-oshi
    "i"          'holodex-describe
    "o"          'holodex-set-org
    "r"          'holodex-mark-read
    "u"          'holodex-mark-unread
    "R"          'holodex-mark-all-read
    "s"          'holodex-live-filter
    "S"          'holodex-search
    "t"          'holodex-channel-cycle-type
    "y"          'holodex-copy-url
    "+"          'holodex-more
    "gr"         'revert-buffer
    "q"          'quit-window)
  (general-define-key
   :states      'visual
   :keymaps     'holodex-list-mode-map
   "r"          'holodex-mark-read
   "u"          'holodex-mark-unread)
  (normal-mode-major-mode
    :major-modes '(holodex-video-mode t)
    :keymaps     '(holodex-video-mode-map)
    "RET"        'holodex-video-ret
    "TAB"        'forward-button
    "<backtab>"  'backward-button
    "p"          'holodex-play
    "a"          'holodex-play-audio
    "b"          'holodex-browse
    "c"          'holodex-open-channel
    "f"          'holodex-toggle-oshi
    "u"          'holodex-mark-unread
    "y"          'holodex-copy-url
    "gr"         'revert-buffer
    "q"          'quit-window))

;; Shell config =====================================
;; ==================================================

(use-package sh-script
  :straight (:type built-in)
  :hook (sh-base-mode . (lambda ()
                          (setq indent-tabs-mode nil)))
  :mode (("\\.sh\\'"           . sh-mode)
         ("\\.(ba|z)shrc.*\\'" . sh-mode)
         ("\\.zshenv.*\\'"     . sh-mode)
         ("\\.bash_profile\\'" . sh-mode)
         ("\\.zprofile\\'"     . sh-mode)))

(use-package shell
  :straight (:type built-in)
  :defer t
  :hook (shell-mode . ansi-color-for-comint-mode-on))

;; C/C++ config =====================================
;; ==================================================

(use-package cc-mode
  :defer t
  :hook ((c-mode . (lambda ()
                     (setq indent-tabs-mode 4)))
         (c++-mode . (lambda ()
                       (setq indent-tabs-mode 4))))
  :config
  (unbind-key "C-d" 'c-mode-map)
  (unbind-key "C-d" 'c++-mode-map)
  :general-config
  (local-leader
    :major-modes '(c-mode c++-mode t)
    :keymaps     '(c-mode-map c++-mode-map)
    "'"          'cmake-integration-transient
    "g"          (which-key-prefix "goto")
    "ga"         'ff-find-other-file
    "gA"         'ff-find-other-file-other-window))

(use-package c-ts-mode
  :straight (:type built-in)
  :defer t
  :hook ((c-ts-mode . (lambda ()
                        (setq indent-tabs-mode 4)))
         (c++-ts-mode . (lambda ()
                          (setq indent-tabs-mode 4))))
  :general-config
  (local-leader
    :major-modes '(c-ts-mode c++-ts-mode t)
    :keymaps     '(c-ts-mode-map c++-ts-mode-map)
    "'"          'cmake-integration-transient
    "g"          (which-key-prefix "goto")
    "ga"         'ff-find-other-file
    "gA"         'ff-find-other-file-other-window))

(use-package simpc-mode
  :straight (simpc-mode :type git :host github
                        :repo "rexim/simpc-mode")
  :defer t)

(use-package cmake-mode
  :mode (("CMakeLists.txt" . cmake-mode)))

(use-package cmake-integration
  :defer t
  :straight (cmake-integration :type git :host github
                               :repo "darcamo/cmake-integration"))

(use-package bazel
  :defer t)

;; Python config ====================================
;; ==================================================

(use-package python
  :straight (:type built-in)
  :defer t
  :config
    ;;; stolen from Spacemacs!
  (defun elispm/python-start-or-switch-repl ()
    "Start and/or switch to the REPL."
    (interactive)
    (if-let* ((shell-process (or (python-shell-get-process)
                                 (let ((current-prefix-arg '(4)))
                                   (call-interactively #'run-python)))))
        (progn
          (pop-to-buffer (process-buffer shell-process))
          (evil-insert-state))
      (error "Failed to start python shell properly")))

  (defun elispm/python-shell-send-block (&optional arg)
    "Send the block under cursor to shell. If optional argument ARG is non-nil
(interactively, the prefix argument), send the block body with its header."
    (interactive "P")
    (if (fboundp 'python-shell-send-block)
        (let ((python-mode-hook nil))
          (call-interactively #'python-shell-send-block))
      (let ((python-mode-hook nil)
            (beg (save-excursion
                   (when (python-nav-beginning-of-block)
                     (if arg
                         (beginning-of-line)
                       (python-nav-end-of-statement)
                       (beginning-of-line 2)))
                   (point-marker)))
            (end (save-excursion (python-nav-end-of-block)))
            (python-indent-guess-indent-offset-verbose nil))
        (if (and beg end)
            (python-shell-send-region beg end nil msg t)
          (user-error "Can't get code block from current position.")))))

  (defun elispm/python-shell-send-block-switch (&optional arg)
    "Send block to shell and switch to it in insert mode."
    (interactive "P")
    (call-interactively #'elispm/python-shell-send-block)
    (python-shell-switch-to-shell)
    (evil-insert-state))

  (defun elispm/python-shell-send-buffer-switch ()
    "Send buffer content to shell and switch to it in insert mode."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-send-buffer)
      (python-shell-switch-to-shell)
      (evil-insert-state)))

  (defun elispm/python-shell-send-buffer ()
    "Send buffer content to shell and switch to it in insert mode."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-send-buffer)))

  (defun elispm/python-shell-send-defun-switch ()
    "Send function content to shell and switch to it in insert mode."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-send-defun nil)
      (python-shell-switch-to-shell)
      (evil-insert-state)))

  (defun elispm/python-shell-send-defun ()
    "Send function content to shell and switch to it in insert mode."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-send-defun nil)))

  (defun elispm/python-shell-send-region-switch (start end)
    "Send region content to shell and switch to it in insert mode."
    (interactive "r")
    (let ((python-mode-hook nil))
      (python-shell-send-region start end)
      (python-shell-switch-to-shell)
      (evil-insert-state)))

  (defun elispm/python-shell-send-region (start end)
    "Send region content to shell and switch to it in insert mode."
    (interactive "r")
    (let ((python-mode-hook nil))
      (python-shell-send-region start end)))

  (defun elispm/python-shell-send-line ()
    "Send the current line to shell"
    (interactive)
    (let ((python-mode-hook nil)
          (start (point-at-bol))
          (end (point-at-eol)))
      (python-shell-send-region start end)))

  (defun elispm/python-shell-send-statement ()
    "Send the statement under cursor to shell."
    (interactive)
    (let ((python-mode-hook nil))
      (call-interactively #'python-shell-send-statement)))

  (defun elispm/python-shell-send-statement-switch ()
    "Send statement to shell and switch to it in insert mode."
    (interactive)
    (call-interactively #'elispm/python-shell-send-statement)
    (python-shell-switch-to-shell)
    (evil-insert-state))

  (defun elispm/python-shell-send-with-output(start end)
    "Send region content to shell and show output in comint buffer.
  If region is not active then send line."
    (interactive "r")
    (let ((python-mode-hook nil)
          (process-buffer (python-shell-get-process))
          (line-start (point-at-bol))
          (line-end (point-at-eol)))
      (if (region-active-p)
          (comint-send-region process-buffer start end)
        (comint-send-region process-buffer line-start line-end))
      (comint-simple-send process-buffer "\r")))

  (defun elispm/python-shell-restart ()
    "Restart python shell."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-restart)))

  (defun elispm/python-shell-restart-switch ()
    "Restart python shell and switch to it in insert mode."
    (interactive)
    (let ((python-mode-hook nil))
      (python-shell-restart)
      (python-shell-switch-to-shell)
      (evil-insert-state)))

  :config
  (advice-add 'elispm/python-start-or-switch-repl
              :before
              (lambda ()
                (setq-local python-shell-interpreter
                            (or (executable-find "ipython")
                                (executable-find "python"))
                            python-shell-interpreter-args "--simple-prompt")))
  :general-config
  (local-leader
    :major-modes '(python-mode python-ts-mode t)
    :keymaps     '(python-mode-map python-ts-mode-map)
    "'"          'elispm/python-start-or-switch-repl

    "s"          (which-key-prefix "REPL")
    "sB"         'elispm/python-shell-send-buffer-switch
    "sb"         'elispm/python-shell-send-buffer
    "sE"         'elispm/python-shell-send-statement-switch
    "se"         'elispm/python-shell-send-statement
    "sF"         'elispm/python-shell-send-defun-switch
    "sf"         'elispm/python-shell-send-defun
    "si"         'elispm/python-start-or-switch-repl
    "sK"         'elispm/python-shell-send-block-switch
    "sk"         'elispm/python-shell-send-block
    "sn"         'elispm/python-shell-restart
    "sN"         'elispm/python-shell-restart-switch
    "sR"         'elispm/python-shell-send-region-switch
    "sr"         'elispm/python-shell-send-region
    "sl"         'elispm/python-shell-send-line
    "ss"         'elispm/python-shell-send-with-output

    "r"          (which-key-prefix "refactor")
    "rI"         'py-isort-buffer

    "v"          (which-key-prefix "virtualenv")
    "vi"         (which-key-prefix "pipenv")
    "via"        'pipenv-activate
    "vid"        'pipenv-deactivate
    "vii"        'pipenv-install
    "vio"        'pipenv-open
    "vis"        'pipenv-shell
    "viu"        'pipenv-uninstall

    "vp"         (which-key-prefix "poetry")
    "vpd"        'poetry-venv-deactivate
    "vpw"        'poetry-venv-workon
    "vpt"        'poetry-venv-toggle

    "vP"         (which-key-prefix "pyenv")
    "vu"         'pyenv-mode-unset
    "vs"         'pyenv-mode-set

    "t"          (which-key-prefix "testing")
    "tt"         (which-key-prefix "pytest")
    "tt"         'python-pytest
    "tff"        'python-pytest-file-dwim
    "tfF"        'python-pytest-file
    "tfa"        'python-pytest-files
    "td"         'python-pytest-function-dwim
    "tD"         'python-pytest-function
    "tx"         'python-pytest-last-failed
    "tr"         'python-pytest-repeat

    "d"          (which-key-prefix "generate docs")
    "dse"        'sphinx-doc-mode
    "dsd"        'sphinx-doc

    "dp"         'pydoc-at-point-no-jedi
    "dP"         'pydoc))

(use-package cython-mode
  :mode "\\.pyx\\'")

(use-package importmagic
  :after python)

(use-package pipenv
  :defer t)

(use-package poetry
  :defer t)

(use-package pip-requirements
  :defer t)

(use-package py-isort
  :defer t)

(use-package sphinx-doc
  :defer t)

(use-package pydoc
  :defer t)

(use-package pyenv-mode
  :defer t)

(use-package python-pytest
  :defer t)

(use-package code-cells
  :commands (code-cells-mode)
  :hook     ((python-mode python-ts-mode) . code-cells-mode)
  :general-config
  (local-leader
    :major-modes '(code-cells-mode t)
    :keymaps     '(code-cells-mode-map)
    "gB"         'code-cells-backward-cell
    "gF"         'code-cells-forward-cell
    "sc"         'code-cells-eval
    "sa"         'code-cells-eval-above))

(use-package flymake-ruff
  :defer t
  :hook ((python-mode python-ts-mode) . flymake-ruff-load))

(use-package ruff-format
  :after python
  :general-config
  (local-leader
    :major-modes '(python-mode python-ts-mode t)
    :keymaps     '(python-mode-map python-ts-mode-map)
    "="          (which-key-prefix "format")
    "=="         'ruff-format-buffer
    "=r"         'ruff-format-region))

(use-package comint-mime
  :after python
  :hook ((inferior-python-mode . comint-mime-setup)
         (shell-mode . comint-mime-setup)))

;; Perl config ======================================
;; ==================================================

(use-package cperl-mode
  :defer t
  :general-config
  (local-leader
    :major-modes '(cperl-mode perl-mode t)
    :keymaps     '(cperl-mode-map perl-mode-map)
    "l" 'cperl-perldoc-at-point))

;; Lua config =======================================
;; ==================================================

(use-package lua-mode
  :straight nil
  :defer t
  :mode "\\.lua\\'"
  :defines (run-hammerspoon)

  :config
  (defun run-hammerspoon ()
    (interactive)
    (comint-run "hs" '()))

  (when macOS-p
    (defun toggle-lua-process-buffer ()
      "Swap between *lua* and *hs*, depending on the current lua process."
      (interactive)
      (let ((lua-process-buffer-name (buffer-name lua-process-buffer)))
        (cond ((string= lua-process-buffer-name "*lua*")
               (let ((hammerspoon-buffer (get-buffer "*hs*")))
                 (if hammerspoon-buffer
                     (progn
                       (setq lua-process (get-buffer-process hammerspoon-buffer)
                             lua-process-buffer hammerspoon-buffer)
                       (comint-send-string (get-buffer-process hammerspoon-buffer)
                                           (concat lua-process-init-code "\n")))
                   (progn
                     (run-hammerspoon)
                     (let ((new-hammerspoon-buffer (get-buffer "*hs*")))
                       (setq lua-process (get-buffer-process new-hammerspoon-buffer)
                             lua-process-buffer new-hammerspoon-buffer)
                       (comint-send-string (get-buffer-process new-hammerspoon-buffer)
                                           (concat lua-process-init-code "\n")))))
                 (message "Switched to Hammerspoon.")))
              ((string= lua-process-buffer-name "*hs*")
               (let ((lua-buffer (get-buffer "*lua*")))
                 (if lua-buffer
                     (progn
                       (setq lua-process (get-buffer-process lua-buffer)
                             lua-process-buffer lua-buffer)
                       (comint-send-string (get-buffer-process lua-buffer)
                                           (concat lua-process-init-code "\n")))
                   (progn
                     (run-lua)
                     (let ((new-lua-buffer (get-buffer "*lua*")))
                       (setq lua-process (get-buffer-process new-lua-buffer)
                             lua-process-buffer new-lua-buffer)
                       (comint-send-string (get-buffer-process new-lua-buffer)
                                           (concat lua-process-init-code "\n")))))
                 (message "Switched to Lua.")))))))

  (define-key lua-mode-map (kbd "q") nil)

  :custom
  (lua-indent-level 2)
  (lua-indent-string-contents t)

  :general-config
  (local-leader
    :major-modes '(lua-mode t)
    :keymaps     '(lua-mode-map)
    "h"  (which-key-prefix :help)
    "hd" 'lua-search-documentation
    "s"  (which-key-prefix :repl)
    "sb" 'lua-send-buffer
    "sf" 'lua-send-defun
    "sl" 'lua-send-current-line
    "sr" 'lua-send-region
    "'"  'lua-show-process-buffer)
  ;; TODO
  ;; (when macOS-p
  ;;   (local-leader
  ;;     :major-modes
  ;;     '(lua-mode t)
  ;;     :keymaps))
  )

;; Guix config ======================================
;; ==================================================

(use-package guix :defer t)

;; REPL config ======================================
;; ==================================================

(use-package comint
  :straight nil
  :defer t
  :config
  (add-to-list 'comint-preoutput-filter-functions #'ansi-color-filter-apply)
  :general-config
  (normal-mode-major-mode
    :major-modes '(comint-mode t)
    :keymaps     '(comint-mode-map)
    "C-j" 'comint-next-input
    "C-k" 'comint-previous-input))

;; minibuffer config ================================
;; ==================================================

(use-package minibuffer
  :straight nil
  :hook (minibuffer-mode . smartparens-mode)
  :custom
  (completion-styles '(basic substring partial-completion flex orderless))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion))))
  (read-file-name-completion-ignore-case t)
  :general-config
  (insert-mode-major-mode
    :major-modes '(minibuffer-mode t)
    :keymaps     '(minibuffer-mode-map)
    "M-p" 'previous-history-element
    "M-n" 'next-history-element))

;; Imenu =============================================
;; ==================================================

(use-package imenu
  :straight (:type built-in)
  :custom
  (imenu-list-position 'left)
  (imenu-list-size 0.18)
  :general
  (global-leader
    "i"      (which-key-prefix "imenu")
    "ii"     'imenu
    "il"     'imenu-list
    "ib"     'breadcrumb-jump))

(use-package breadcrumb
  :defer t
  :hook (prog-mode . breadcrumb-mode))

;; Dump-jump ========================================
;; ==================================================

(use-package dumb-jump
  :defer t)

;; Lisp config ======================================
;; ==================================================

(use-package eval-sexp-fu
  :defer t)

(use-package paren
  :straight nil
  :hook (prog-mode . show-paren-mode)
  :custom
  (show-paren-delay 0))

(use-package smartparens
  :hook (prog-mode . smartparens-mode)
  :custom
  (sp-highlight-pair-overlay nil)
  (sp-highlight-wrap-overlay nil)
  (sp-highlight-wrap-tag-overlay nil)
  :config
  ;; Regular quote
  (sp-local-pair '(fennel-mode hy-mode clojure-mode lisp-mode emacs-lisp-mode
                               geiser-mode scheme-mode racket-mode
                               newlisp-mode picolisp-mode janet-mode
                               lisp-interaction-mode ielm-mode minibuffer-mode
                               fennel-repl-mode cider-repl-mode racket-repl-mode
                               fundamental-mode markdown-mode slime-repl-mode
                               tuareg-mode rust-mode rustic-mode)
                 "'" "'" :actions nil)
  ;; Backquote
  (sp-local-pair '(fennel-mode hy-mode clojure-mode lisp-mode emacs-lisp-mode
                               geiser-mode scheme-mode racket-mode
                               newlisp-mode picolisp-mode janet-mode
                               lisp-interaction-mode ielm-mode minibuffer-mode
                               fennel-repl-mode cider-repl-mode racket-repl-mode
                               tuareg-mode
                               fundamental-mode)
                 "`" "`" :actions nil)
  ;; Pound sign
  (sp-local-pair '(markdown-mode) "#" "#" :actions nil)

  ;; Courtesy of https://xenodium.com/emacs-smartparens-auto-indent
  (defun indent-between-pair (&rest _ignored)
    (newline)
    (indent-according-to-mode)
    (forward-line -1)
    (indent-according-to-mode))

  ;; (sp-pair "{" nil :post-handlers '((indent-between-pair "RET")))
  ;; (sp-pair "[" nil :post-handlers '((indent-between-pair "RET")))
  ;; (sp-pair "(" nil :post-handlers '((indent-between-pair "RET")))

  ;; (sp-local-pair '(c-mode) "{" nil :post-handlers nil)
  ;; (sp-local-pair '(c-mode) "[" nil :post-handlers nil)
  ;; (sp-local-pair '(c-mode) "(" nil :post-handlers nil)
  )

(use-package evil-cleverparens
  :defer t
  :custom
  (evil-cleverparens-use-additional-bindings t))

;; KMonad ===========================================
;; ==================================================

(use-package kbd-mode
  :when     linux-p
  :straight (kbd-mode :type git :host github :repo "kmonad/kbd-mode")
  :mode     "\\.kbd\\'"
  :hook     (kbd-mode . evil-cleverparens-mode)
  :commands kbd-mode)

;; Common Lisp ======================================
;; ==================================================

(use-package lisp-mode
  :straight  nil
  :hook      (lisp-mode . evil-cleverparens-mode))

(use-package slime
  :commands (slime-mode)
  :custom
  (slime-complete-symbol-function 'slime-fuzzy-complete-symbol)
  :config
  (setq slime-contribs '(slime-asdf
                         slime-fancy
                         slime-indentation
                         slime-sbcl-exts
                         slime-scratch)
        inferior-lisp-program "sbcl")
  :config
  (slime-setup)
  (defun cl-eval-current-symbol-sp ()
    "Call `eval-last-sexp' on the symbol around point.
Requires smartparens because all movement is done using `sp-forward-symbol'."
    (interactive)
    (let ((evil-move-beyond-eol t))
      ;; evil-move-beyond-eol disables the evil advices around eval-last-sexp
      (save-excursion
        (sp-forward-symbol)
        (call-interactively 'slime-eval-last-expression))))

  (defun cl-eval-current-form-sp (&optional arg)
    "Call `eval-last-sexp' after moving out of one level of
parentheses. Will exit any strings and/or comments first.
An optional ARG can be used which is passed to `sp-up-sexp' to move out of more
than one sexp.
Requires smartparens because all movement is done using `sp-up-sexp'."
    (interactive "p")
    (let ((evil-move-beyond-eol t))
      ;; evil-move-beyond-eol disables the evil advices around eval-last-sexp
      (save-excursion
        (let ((max 10))
          (while (and (> max 0)
                      (sp-point-in-string-or-comment))
            (decf max)
            (sp-up-sexp)))
        (sp-up-sexp arg)
        (call-interactively 'slime-eval-last-expression))))

  (defun slime-eval-sexp-end-of-line ()
    "Evaluate current line."
    (interactive)
    (move-end-of-line 1)
    (slime-eval-last-expression))

  (defun cl-eval-current-form ()
    "Find and evaluate the current def* or set* command.
Unlike `eval-defun', this does not go to topmost function."
    (interactive)
    (save-excursion
      (search-backward-regexp "(def\\|(set")
      (forward-list)
      (call-interactively 'slime-eval-last-expression)))

  :general-config
  (local-leader
    :major-modes '(lisp-mode t)
    :keymaps     '(lisp-mode-map)
    "'"  'slime

    "c"  (which-key-prefix "compile")
    "cc" 'slime-compile-file
    "cC" 'slime-compile-and-load-file
    "cl" 'slime-load-file
    "cf" 'slime-compile-defun
    "cr" 'slime-compile-region
    "cn" 'slime-remove-notes

    "e"  (which-key-prefix "eval")
    "eb" 'slime-eval-buffer
    "ef" 'slime-eval-defun
    "eF" 'slime-undefine-function
    "ee" 'slime-eval-last-expression
    "el" 'slime-eval-sexp-end-of-line
    "er" 'slime-eval-region
    "ec" 'cl-eval-current-form-sp
    "eC" 'cl-eval-current-form
    "es" 'cl-eval-current-symbol-sp

    "g"  (which-key-prefix "goto")
    "gb" 'slime-pop-find-definition-stack
    "gn" 'slime-next-note
    "gN" 'slime-previous-note

    "h"  (which-key-prefix "help")
    "ha" 'slime-apropos
    "hA" 'slime-apropos-all
    "hd" 'slime-disassemble-symbol
    "hh" 'slime-describe-symbol
    "hH" 'slime-hyperspec-lookup
    "hi" 'slime-inspect-definition
    "hp" 'slime-apropos-package
    "ht" 'slime-toggle-trace-fdefinition
    "hT" 'slime-untrace-all
    "h<" 'slime-who-calls
    "h>" 'slime-calls-who
    "hr" 'slime-who-references
    "hm" 'slime-who-macroexpands
    "hs" 'slime-who-specializes

    "m"  (which-key-prefix "macro")
    "ma" 'slime-macroexpand-all
    "mo" 'slime-macroexpand-1

    "s"  (which-key-prefix "repl")
    "se" 'slime-eval-last-expression-in-repl
    "si" 'slime
    "sq" 'slime-quit-lisp

    "t"  (which-key-prefix "toggle")
    "tf" 'slime-toggle-fancy-trace))

;; Elisp config =====================================
;; ==================================================

(use-package elisp-mode
  :straight nil
  :defer    t
  :hook     (emacs-lisp-mode
             . evil-cleverparens-mode)

  :general-config
  (local-leader
    :major-modes '(emacs-lisp-mode t)
    :keymaps     '(emacs-lisp-mode-map)
    "'"          'ielm
    ","          'lisp-state-toggle-lisp-state

    "c"          (which-key-prefix :compile)
    "cc"         'emacs-lisp-byte-compile

    "d"          (which-key-prefix :debug)

    "e"          (which-key-prefix :eval)
    "e$"         'lisp-state-eval-sexp-end-of-line
    "eb"         'eval-buffer
    "eC"         'elispm/eval-current-form
    "ee"         'eval-last-sexp
    "er"         'eval-region
    "ef"         'eval-defun
    "el"         'lisp-state-eval-sexp-end-of-line
    "ec"         'elispm/eval-current-form-sp
    "e;"         'elispm/eval-current-form-to-comment-sp
    "es"         'elispm/eval-current-symbol-sp
    "ep"         'pp-eval-last-sexp

    "g"          (which-key-prefix :find-symbol)
    "gb"         'xref-go-back
    "gG"         'elispm/nav-find-elisp-thing-at-point-other-window

    "h"          (which-key-prefix :help)
    "hh"         'helpful-at-point

    "i"          'elisp-index-search

    "t"          (which-key-prefix :test)
    "tq"         'ert

    "="          (which-key-prefix :refactor))

  :config
  (defun elispm/eval-expression-at-point ()
    (interactive)
    (let ((expr (read (thing-at-point 'sexp))))
      (cond ((and (symbolp expr) (fboundp expr))
             (helpful-callable expr))
            ((and (symbolp expr) (boundp expr))
             (describe-variable expr)
             (eval-expression (read (thing-at-point 'sexp))))
            ((consp expr) (eval-expression (read (thing-at-point 'sexp))))
            (t (eval-expression (read (thing-at-point 'sexp)))))))

  ;; Stolen from Spacemacs
  (defun elispm/eval-current-form ()
    "Find and evaluate the current def* or set* command.
Unlike `eval-defun', this does not go to topmost function."
    (interactive)
    (save-excursion
      (search-backward-regexp "(def\\|(set")
      (forward-list)
      (call-interactively 'eval-last-sexp)))

  (defun elispm/eval-current-form-sp (&optional arg)
    "Call `eval-last-sexp' after moving out of one level of
parentheses. Will exit any strings and/or comments first.
An optional ARG can be used which is passed to `sp-up-sexp' to move out of more
than one sexp.
Requires smartparens because all movement is done using `sp-up-sexp'."
    (interactive "p")
    (let ((evil-move-beyond-eol t))
      ;; evil-move-beyond-eol disables the evil advices around eval-last-sexp
      (save-excursion
        (let ((max 10))
          (while (and (> max 0)
                      (sp-point-in-string-or-comment))
            (cl-decf max)
            (sp-up-sexp)))
        (sp-up-sexp arg)
        (call-interactively 'eval-last-sexp))))

  (defun elispm/eval-current-symbol-sp ()
    "Call `eval-last-sexp' on the symbol around point.
Requires smartparens because all movement is done using `sp-forward-symbol'."
    (interactive)
    (let ((evil-move-beyond-eol t))
      ;; evil-move-beyond-eol disables the evil advices around eval-last-sexp
      (save-excursion
        (sp-forward-symbol)
        (call-interactively 'eval-last-sexp))))

  (defun elispm/eval-current-form-to-comment-sp (&optional arg)
    "Same as `elispm/eval-current-form-sp' but inserts output as a comment."
    (interactive "p")
    (let ((evil-move-beyond-eol t))
      ;; evil-move-beyond-eol disables the evil advices around eval-last-sexp
      (save-excursion
        (let ((max 10))
          (while (and (> max 0)
                      (sp-point-in-string-or-comment))
            (cl-decf max)
            (sp-up-sexp)))
        (sp-up-sexp arg)
        (let ((ret-val (format ";; %S" (call-interactively 'eval-last-sexp))))
          (goto-char (point-at-eol))
          (open-line 1)
          (forward-line 1)
          (insert ret-val)))))

  (defun elispm/nav-find-elisp-thing-at-point-other-window ()
    "Find thing under point and go to it another window."
    (interactive)
    (let ((symb (variable-at-point)))
      (if (and symb
               (not (equal symb 0))
               (not (fboundp symb)))
          (find-variable-other-window symb)
        (find-function-at-point)))))

(use-package ielm
  :defer t
  :config
  (defun ielm-indent-line ()
    (interactive)
    (let ((current-point (point)))
      (save-restriction
        (narrow-to-region (search-backward-regexp "^ELISP>") (goto-char current-point))
        (lisp-indent-line))))

  :general-config
  (local-leader
    :major-modes '(inferior-emacs-lisp-mode t)
    :keymaps     '(inferior-emacs-lisp-mode-map)
    "hh"         'helpful-at-point))

(use-package elisp-def
  :defer t
  :hook ((elisp-mode ielm-mode) . elisp-def-mode))

(use-package elisp-demos
  :defer t
  :config
  (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update)
  :commands (elisp-demos-add-demo elisp-demos-find-demo))

(use-package elisp-slime-nav
  :defer t
  :hook  ((elisp-mode ielm-mode) . elisp-slime-nav-mode))

(use-package overseer
  :defer t
  :init
  ;; overseer's autoloads enable it in every elisp buffer, which loads
  ;; overseer and pkg-info (~0.5s) on the first .el file.  Only test files
  ;; need it; the leader keys below autoload it on demand elsewhere.
  (remove-hook 'emacs-lisp-mode-hook #'overseer-enable-mode)
  (defun elispm/maybe-overseer-mode ()
    "Enable `overseer-mode' in ERT test files."
    (when (and buffer-file-name
               (string-match-p "-tests?\\.el\\'" buffer-file-name))
      (overseer-mode 1)))
  (add-hook 'emacs-lisp-mode-hook #'elispm/maybe-overseer-mode)
  :general
  (local-leader
    :major-modes '(emacs-lisp-mode t)
    :keymaps     '(emacs-lisp-mode-map)
    "ta"         'overseer-test
    "tt"         'overseer-test-run-test
    "tb"         'overseer-test-this-buffer
    "tf"         'overseer-test-file
    "tg"         'overseer-test-tags
    "tp"         'overseer-test-prompt
    "tA"         'overseer-test-debug
    "tq"         'overseer-test-quiet
    "tv"         'overseer-test-verbose
    "th"         'overseer-help))

(use-package srefactor-lisp
  :defer t
  :straight (srefactor
             :type git :host github :repo "emacsmirror/srefactor")
  :general-config
  (local-leader
    :major-modes '(emacs-lisp-mode lisp-interaction-mode t)
    :keymaps     '(emacs-lisp-mode-map lisp-interaction-mode-map)
    "=b"         'srefactor-lisp-format-buffer
    "=d"         'srefactor-lisp-format-defun
    "=o"         'srefactor-lisp-one-line
    "=s"         'srefactor-lisp-format-sexp))

(use-package emr
  :defer t
  :general-config
  (local-leader
    :major-modes '(emacs-lisp-mode t)
    :keymaps     '(emacs-lisp-mode-map)
    "rf"         (which-key-prefix :find/function)
    "rfe"        'emr-el-implement-function
    "rfd"        'emr-el-find-unused-definitions

    "re"         (which-key-prefix :extract/expand)
    "ref"        'emr-el-extract-function
    "rev"        'emr-el-extract-variable
    "rel"        'emr-el-extract-to-let
    "rec"        'emr-el-extract-constant
    "rea"        'emr-el-extract-autoload

    "ri"         (which-key-prefix :insert/inline)
    "riv"        'emr-el-inline-variable
    "ris"        'emr-el-inline-let-variable
    "rif"        'emr-el-inline-function
    "ria"        'emr-el-insert-autoload-directive

    "rd"         (which-key-prefix :delete)
    "rdl"        'emr-el-delete-let-binding-form
    "rdd"        'emr-el-delete-unused-definition

    "ew"         'emr-el-eval-and-replace))

(use-package aggressive-indent
  :commands aggressive-indent-mode
  :hook
  (emacs-lisp-mode . aggressive-indent-mode))

(use-package let-completion
  :hook (emacs-lisp-mode . let-completion-mode))

;; Clojure config ===================================
;; ==================================================

(use-package clojure-mode
  :defer t
  :hook  (clojure-mode . evil-cleverparens-mode)
  :general-config
  (local-leader
    :major-modes '(clojure-mode
                   clojurec-mode
                   clojurescript-mode
                   clojurex-mode
                   cider-repl-mode
                   cider-clojure-interaction-mode t)
    :keymaps '(clojure-mode-map
               clojurec-mode-map
               clojurescript-mode-map
               clojurex-mode-map
               cider-repl-mode-map
               cider-clojure-interaction-mode-map)
    "=l"  'clojure-align

    "ra"  (which-key-prefix :add)
    "ran" 'clojure-insert-ns-form
    "raN" 'clojure-insert-ns-form-at-point

    "rc"  (which-key-prefix :cycle/clean/convert)
    "rci" 'clojure-cycle-if
    "rcp" 'clojure-cycle-privacy
    "rc#" 'clojure-convert-collection-to-set
    "rc'" 'clojure-convert-collection-to-quoted-list
    "rc(" 'clojure-convert-collection-to-list
    "rc[" 'clojure-convert-collection-to-vector
    "rc{" 'clojure-convert-collection-to-map
    "rc:" 'clojure-toggle-keyword-string

    "rd"  (which-key-prefix :destructure)
    "re"  (which-key-prefix :extract/expand)
    "rf"  (which-key-prefix :find/function)
    "rh"  (which-key-prefix :hotload)
    "ri"  (which-key-prefix :introduce/inline)
    "rm"  (which-key-prefix :move)
    "rp"  (which-key-prefix :project/promote)
    "rr"  (which-key-prefix :remove/rename/replace)
    "rs"  (which-key-prefix :show/sort/stop)
    "rsn" 'clojure-sort-ns

    "rt"  (which-key-prefix :thread)
    "rtf" 'clojure-thread-first-all
    "rth" 'clojure-thread
    "rtl" 'clojure-thread-last-all

    "ru"  (which-key-prefix :unwind/update)
    "rua" 'clojure-unwind-all
    "ruw" 'clojure-unwind)
  :config
  (require 'cider))

(use-package cider
  :after clojure-mode
  :custom
  (cider-stacktrace-default-filters '(tooling dup))
  (cider-repl-pop-to-buffer-on-connect nil)
  (cider-repl-use-clojure-font-lock t)

  :config
  (defun cider-eval-sexp-end-of-line ()
    "Evaluate the last sexp at the end of the current line."
    (interactive)
    (save-excursion
      (end-of-line)
      (cider-eval-last-sexp)))

  (defun cider-eval-in-repl-no-focus (form)
    "Insert FORM in the REPL buffer and eval it."
    (while (string-match "\\`[ \t\n\r]+\\|[ \t\n\r]+\\'" form)
      (setq form (replace-match "" t t form)))
    (with-current-buffer (cider-current-connection)
      (let ((pt-max (point-max)))
        (goto-char pt-max)
        (insert form)
        (indent-region pt-max (point))
        (cider-repl-return)
        (with-selected-window (get-buffer-window (cider-current-connection))
          (goto-char (point-max))))))

  (defun cider-send-last-sexp-to-repl ()
    "Send last sexp to REPL and evaluate it without changing
the focus."
    (interactive)
    (cider-eval-in-repl-no-focus (cider-last-sexp)))

  (defun cider-send-last-sexp-to-repl-focus ()
    "Send last sexp to REPL and evaluate it and switch to the REPL in
`insert state'."
    (interactive)
    (cider-insert-last-sexp-in-repl t)
    (evil-insert-state))

  (defun cider-send-region-to-repl (start end)
    "Send region to REPL and evaluate it without changing
the focus."
    (interactive "r")
    (cider-eval-in-repl-no-focus
     (buffer-substring-no-properties start end)))

  (defun cider-send-region-to-repl-focus (start end)
    "Send region to REPL and evaluate it and switch to the REPL in
`insert state'."
    (interactive "r")
    (cider-insert-in-repl
     (buffer-substring-no-properties start end) t)
    (evil-insert-state))

  (defun cider-send-function-to-repl ()
    "Send current function to REPL and evaluate it without changing
the focus."
    (interactive)
    (cider-eval-in-repl-no-focus (cider-defun-at-point)))

  (defun cider-send-function-to-repl-focus ()
    "Send current function to REPL and evaluate it and switch to the REPL in
`insert state'."
    (interactive)
    (cider-insert-defun-in-repl t)
    (evil-insert-state))

  (defun cider-send-ns-form-to-repl ()
    "Send buffer's ns form to REPL and evaluate it without changing
the focus."
    (interactive)
    (cider-eval-in-repl-no-focus (cider-ns-form)))

  (defun cider-send-ns-form-to-repl-focus ()
    "Send ns form to REPL and evaluate it and switch to the REPL in
`insert state'."
    (interactive)
    (cider-insert-ns-form-in-repl t)
    (evil-insert-state))

  (defun cider-send-buffer-in-repl-and-focus (&optional set-namespace)
    "Send the current buffer in the REPL and switch to the REPL in
`insert state'. When set-namespace, also change into the namespace of the buffer."
    (interactive "P")
    (cider-load-buffer)
    (cider-switch-to-repl-buffer set-namespace)
    (evil-insert-state))

  (defun cider-test-run-focused-test ()
    "Run test around point."
    (interactive)
    (cider-load-buffer)
    (cider-test-run-test))

  (defalias 'cider-test-run-all-tests #'cider-test-run-project-tests
    "Runs all tests in all project namespaces.")

  (defun cider-test-run-ns-tests ()
    "Run namespace test."
    (interactive)
    (cider-load-buffer)
    (call-interactively #'cider-test-run-ns-tests))

  (defun cider-test-run-loaded-tests ()
    "Run loaded tests."
    (interactive)
    (cider-load-buffer)
    (call-interactively #'cider-test-run-loaded-tests))

  (defun cider-test-run-project-tests ()
    "Run project tests."
    (interactive)
    (cider-load-buffer)
    (call-interactively #'cider-test-run-project-tests))

  (defun cider-test-rerun-failed-tests ()
    "Rerun failed tests."
    (interactive)
    (cider-load-buffer)
    (cider-test-rerun-failed-tests))

  (defun cider-display-error-buffer (&optional arg)
    "Displays the *cider-error* buffer in the current window.
If called with a prefix argument, uses the other-window instead."
    (interactive "P")
    (let ((buffer (get-buffer cider-error-buffer)))
      (when buffer
        (funcall (if (equal arg '(4))
                     'switch-to-buffer-other-window
                   'switch-to-buffer)
                 buffer))))

  (defun cider-toggle-repl-pretty-printing ()
    "Toggle REPL pretty printing on and off."
    (interactive)
    (setq cider-repl-use-pretty-printing
          (if cider-repl-use-pretty-printing nil t))
    (message "Cider REPL pretty printing: %s"
             (if cider-repl-use-pretty-printing "ON" "OFF")))

  (defun cider-toggle-repl-font-locking ()
    "Toggle font locking in REPL."
    (interactive)
    (setq cider-repl-use-clojure-font-lock
          (if cider-repl-use-pretty-printing nil t))
    (message "Cider REPL clojure-mode font-lock: %s"
             (if cider-repl-use-clojure-font-lock "ON" "OFF")))

  (defun cider-debug-setup ()
    "Initialize debug mode."
    (evil-make-overriding-map cider--debug-mode-map 'normal)
    (evil-normalize-keymaps))

  (defun clj-find-var (sym-name &optional arg)
    "Attempts to jump-to-definition of the symbol-at-point.

If CIDER fails, or not available, falls back to dumb-jump's xref interface."
    (interactive (list (cider-symbol-at-point)))
    (if (and (cider-connected-p) (cider-var-info sym-name))
        (unless (symbolp (cider-find-var nil sym-name))
          (xref-find-definitions sym-name))
      (xref-find-definitions sym-name)))

  (defun cider-find-and-clear-repl-buffer ()
    "Calls cider-find-and-clear-repl-output interactively with C-u prefix
set so that it clears the whole REPL buffer, not just the output."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively 'cider-find-and-clear-repl-output)))

  :general-config
  (local-leader
    :major-modes '(clojure-mode
                   clojurec-mode
                   clojurescript-mode
                   clojurex-mode
                   cider-repl-mode
                   cider-clojure-interaction-mode t)
    :keymaps '(clojure-mode-map
               clojurec-mode-map
               clojurescript-mode-map
               clojurex-mode-map
               cider-repl-mode-map
               cider-clojure-interaction-mode-map)
    "'"   'sesman-start

    "="   (which-key-prefix :format)
    "=r"  'cider-format-region
    "=f"  'cider-format-defun

    "=e"  (which-key-prefix :edn)
    "=eb" 'cider-format-edn-buffer
    "=ee" 'cider-format-edn-last-sexp
    "=er" 'cider-format-edn-region

    "d"   (which-key-prefix :debug)
    "db"  'cider-debug-defun-at-point
    "de"  'cider-display-error-buffer

    "dv"  (which-key-prefix :inspect)
    "dve" 'cider-inspect-last-sexp
    "dvf" 'cider-inspect-defun-at-point
    "dvi" 'cider-inspect
    "dvl" 'cider-inspect-last-result
    "dvv" 'cider-inspect-expr

    "e"   (which-key-prefix :eval)
    "e;"  'cider-eval-defun-to-comment
    "e$"  'cider-eval-sexp-end-of-line
    "e("  'cider-eval-list-at-point
    "eb"  'cider-eval-buffer
    "ee"  'cider-eval-last-sexp
    "ec"  'cider-eval-last-sexp
    "ef"  'cider-eval-defun-at-point
    "ei"  'cider-interrupt
    "el"  'cider-eval-sexp-end-of-line
    "em"  'cider-macroexpand-1
    "eM"  'cider-macroexpand-all
    "er"  'cider-eval-region
    "eu"  'cider-undef
    "ev"  'cider-eval-sexp-at-point
    "eV"  'cider-eval-sexp-up-to-point
    "ew"  'cider-eval-last-sexp-and-replace

    "en"  (which-key-prefix :namespace)
    "ena" 'cider-ns-reload-all
    "enn" 'cider-eval-ns-form
    "enr" 'cider-ns-refresh
    "enl" 'cider-ns-reload

    "ep"  (which-key-prefix :pretty-print)
    "ep;" 'cider-pprint-eval-defun-to-comment
    "ep:" 'cider-pprint-eval-last-sexp-to-comment
    "epf" 'cider-pprint-eval-defun-at-point
    "epe" 'cider-pprint-eval-last-sexp

    "m"   (which-key-prefix :repl)
    "mb"  'sesman-browser
    "mi"  'sesman-info
    "mg"  'sesman-goto
    "ms"  'sesman-start

    "ml"  (which-key-prefix "link session")
    "mlb" 'sesman-link-with-buffer
    "mld" 'sesman-link-with-directory
    "mlu" 'sesman-unlink
    "mlp" 'sesman-link-with-project

    "mS"  (which-key-prefix "sibling sessions")
    "mSj" 'cider-connect-sibling-clj
    "mSs" 'cider-connect-sibling-cljs

    "mq"  (which-key-prefix :quit/restart)
    "mqq" 'sesman-quit
    "mqr" 'sesman-restart

    "p"   (which-key-prefix :profile)
    "p+"  'cider-profile-samples
    "pc"  'cider-profile-clear
    "pn"  'cider-profile-ns-toggle
    "ps"  'cider-profile-var-summary
    "pS"  'cider-profile-summary
    "pt"  'cider-profile-toggle
    "pv"  'cider-profile-var-profiled-p

    "s"   (which-key-prefix "send to repl")
    "sa"  (if (eq major-mode 'cider-repl-mode)
              'cider-switch-to-last-clojure-buffer
            'cider-switch-to-repl-buffer)
    "sb"  'cider-load-buffer
    "sB"  'cider-send-buffer-in-repl-and-focus
    "se"  'cider-send-last-sexp-to-repl
    "sE"  'cider-send-last-sexp-to-repl-focus
    "sf"  'cider-send-function-to-repl
    "sF"  'cider-send-function-to-repl-focus
    "si"  'sesman-start
    "sl"  'cider-find-and-clear-repl-buffer
    "sL"  'cider-find-and-clear-repl-output
    "sn"  'cider-send-ns-form-to-repl
    "sN"  'cider-send-ns-form-to-repl-focus
    "so"  'cider-repl-switch-to-other
    "sr"  'cider-send-region-to-repl
    "sR"  'cider-send-region-to-repl-focus
    "su"  'cider-repl-require-repl-utils

    "sc"  (which-key-prefix "connect external repl")
    "scj" 'cider-connect-clj
    "scm" 'cider-connect-clj&cljs
    "scs" 'cider-connect-cljs

    "sj"  (which-key-prefix :jack-in)
    "sjj" 'cider-jack-in-clj
    "sjm" 'cider-jack-in-clj&cljs
    "sjs" 'cider-jack-in-cljs

    "sq"  (which-key-prefix "quit/restart repl")
    "sqq" 'cider-quit
    "sqr" 'cider-restart
    "sqn" 'cider-ns-reload
    "sqN" 'cider-ns-reload-all

    "t"   (which-key-prefix :test)
    "ta"  'cider-test-run-all-tests
    "tb"  'cider-test-show-report
    "tl"  'cider-test-run-loaded-tests
    "tn"  'cider-test-run-ns-tests
    "tp"  'cider-test-run-project-tests
    "tr"  'cider-test-rerun-failed-tests
    "tt"  'cider-test-run-focused-test

    "g"   (which-key-prefix :goto)
    "gb"  'cider-pop-back
    "gc"  'cider-classpath
    "gg"  'clj-find-var
    "gn"  'cider-find-ns
    "ge"  'cider-jump-to-compilation-error
    "gr"  'cider-find-resource
    "gs"  'cider-browse-spec
    "gS"  'cider-browse-spec-all

    "h"   (which-key-prefix :documentation)
    "ha"  'cider-apropos
    "hc"  'cider-cheatsheet
    "hd"  'cider-clojuredocs
    "hj"  'cider-javadoc
    "hn"  'cider-browse-ns
    "hN"  'cider-browse-ns-all
    "hs"  'cider-browse-spec
    "hS"  'cider-browse-spec-all
    "hh"  'cider-doc

    "T"   (which-key-prefix :toggle)
    "Te"  'cider-enlighten-mode
    "Tf"  'cider-toggle-repl-font-locking
    "Tp"  'cider-toggle-repl-pretty-printing
    "Tt"  'cider-auto-test-mode)

  (local-leader
    :major-modes '(cider-repl-mode t)
    :keymaps     '(cider-repl-mode-map)
    ","          'cider-repl-handle-shortcut)

  (local-leader
    :major-modes '(cider-clojure-interaction-mode t)
    :keymaps     '(cider-clojure-interaction-mode-map)
    "epl" 'cider-eval-print-last-sexp)

  (normal-mode-major-mode
    :major-modes '(cider-stacktrace-mode t)
    :keymaps     '(cider-stacktrace-mode-map)
    "C-j"        'cider-stacktrace-next-cause
    "C-k"        'cider-stacktrace-previous-cause
    "TAB"        'cider-stacktrace-cycle-current-cause
    "0"          'cider-stacktrace-cycle-all-causes
    "1"          'cider-stacktrace-cycle-cause-1
    "2"          'cider-stacktrace-cycle-cause-2
    "3"          'cider-stacktrace-cycle-cause-3
    "4"          'cider-stacktrace-cycle-cause-4
    "5"          'cider-stacktrace-cycle-cause-5
    "a"          'cider-stacktrace-toggle-all
    "c"          'cider-stacktrace-toggle-clj
    "d"          'cider-stacktrace-toggle-duplicates
    "J"          'cider-stacktrace-toggle-java
    "r"          'cider-stacktrace-toggle-repl
    "T"          'cider-stacktrace-toggle-tooling)

  (normal-mode-major-mode
    :major-modes '(cider-docview-mode t)
    :keymaps     '(cider-docview-mode-map)
    "q"          'cider-popup-buffer-quit)

  (normal-mode-major-mode
    :major-modes '(cider-inspector-mode t)
    :keymaps     '(cider-inspector-mode-map)
    "L"          'cider-inspector-pop
    "n"          'cider-inspector-next-page
    "N"          'cider-inspector-prev-page
    "p"          'cider-inspector-prev-page
    "r"          'cider-inspector-refresh)

  (normal-mode-major-mode
    :major-modes '(cider-test-report-mode t)
    :keymaps     '(cider-test-report-mode-map)
    "C-j"        'cider-test-next-result
    "C-k"        'cider-test-previous-result
    "RET"        'cider-test-jump
    "d"          'cider-test-ediff
    "e"          'cider-test-stacktrace
    "q"          'cider-popup-buffer-quit
    "r"          'cider-test-rerun-tests
    "t"          'cider-test-run-test
    "T"          'cider-test-run-ns-tests)

  (normal-mode-major-mode
    :major-modes '(cider-repl-history-mode t)
    :keymaps     '(cider-repl-history-mode-map)
    "j"          'cider-repl-history-forward
    "k"          'cider-repl-history-previous
    "s"          'cider-repl-history-occur
    "r"          'cider-repl-history-update)

  (local-leader
    :major-modes '(cider-repl-history-mode t)
    :keymaps     '(cider-repl-history-mode-map)
    "s"          'cider-repl-history-save)

  (normal-mode-major-mode
    :major-modes '(cider-repl-mode t)
    :keymaps     '(cider-repl-mode-map)
    "C-j"        'cider-repl-next-input
    "C-k"        'cider-repl-previous-input
    "RET"        'cider-repl-return)

  (insert-mode-major-mode
    :major-modes '(cider-repl-mode t)
    :keymaps     '(cider-repl-mode-map)
    "C-j"        'cider-repl-next-input
    "C-k"        'cider-repl-previous-input
    "C-RET"      'cider-repl-newline-and-indent
    "C-r"        'cider-repl-history)


  :config
  (evil-set-initial-state 'cider-stacktrace-mode 'motion)
  (evil-set-initial-state 'cider-popup-buffer-mode 'motion)
  (add-hook 'cider--debug-mode-hook 'cider-debug-setup)
  (setq cider-prompt-for-symbol t)
  (cl-defadvice cider-find-var (before add-evil-jump activate)
                (evil-set-jump)))

(use-package cider-eval-sexp-fu
  :after cider)

(use-package clj-refactor
  :defer t
  :hook (clj-refactor-mode . clojure-mode-hook)
  :config
  (cljr-add-keybindings-with-prefix "C-c C-f"))

(use-package clojure-snippets
  :defer t)

(use-package kaocha-runner
  :defer t
  :general-config
  (local-leader
    :major-modes '(clojure-mode
                   clojurec-mode
                   clojurescript-mode
                   clojurex-mode
                   cider-repl-mode
                   cider-clojure-interaction-mode t)
    :keymaps '(clojure-mode-map
               clojurec-mode-map
               clojurescript-mode-map
               clojurex-mode-map
               cider-repl-mode-map
               cider-clojure-interaction-mode-map)
    "tk"  (which-key-prefix :kaocha)
    "tka" 'kaocha-runner-run-all-tests
    "tkt" 'kaocha-runner-run-test-at-point
    "tkn" 'kaocha-runner-run-tests
    "tkw" 'kaocha-runner-show-warnings
    "tkh" 'kaocha-runner-hide-windows))

;; Hy config ========================================
;; ==================================================
(use-package hy-mode
  :defer t
  :mode ("\\.hy\\'" . hy-mode)
  :interpreter ("hy" . hy-mode)
  :general-config
  (local-leader
    :major-modes '(hy-mode t)
    :keymaps     '(hy-mode-map)
    "'"  'run-hy
    "d"  (which-key-prefix :debug)
    "dd" 'hy-insert-pdb
    "dt" 'hy-insert-pdb-threaded

    "e"  (which-key-prefix :eval)
    "eb" 'hy-shell-eval-buffer
    "eB" 'hy-shell-eval-buffer-and-go
    "ec" 'hy-shell-eval-current-form
    "eC" 'hy-shell-eval-current-form-and-go
    "ei" 'run-hy
    "er" 'hy-shell-eval-region
    "eR" 'hy-shell-eval-region-and-go

    "s"  (which-key-prefix :REPL)
    "sb" 'hy-shell-eval-buffer
    "sB" 'hy-shell-eval-buffer-and-go
    "sc" 'hy-shell-eval-current-form
    "sC" 'hy-shell-eval-current-form-and-go
    "si" 'hy-shell-start-or-switch-to-shell
    "sr" 'hy-shell-eval-region
    "sR" 'hy-shell-eval-region-and-go

    "h"  (which-key-prefix :help)
    "hh" 'hy-describe-thing-at-point)

  :config
  (setq hy-jedhy--enable? nil)
  (defun hy-shell-eval-buffer-and-go ()
    "Send current buffer to REPL and focus it."
    (interactive)
    (hy-shell-eval-buffer)
    (run-hy))

  (defun hy-shell-eval-current-form-and-go ()
    "Send current form to REPL and focus it."
    (interactive)
    (hy-shell-eval-current-form)
    (run-hy))

  (defun hy-shell-eval-region-and-go ()
    "Send region to REPL and focus it."
    (interactive)
    (hy-shell-eval-region)
    (run-hy)))

;; Fennel config ====================================
;; ==================================================

(use-package fennel-mode
  :defer t
  :hook  ((fennel-mode . evil-cleverparens-mode)
          (fennel-mode . hammerspoon-fennel-setup))
  :init
  (defvar hammerspoon-fennel-program
    (expand-file-name "~/.hammerspoon/bin/hs-fennel-repl")
    "Runs a Fennel REPL inside Hammerspoon, on stdin and stdout.")

  (defun hammerspoon-fennel-file-p ()
    "Whether the current buffer visits a file of the Hammerspoon config."
    (and buffer-file-name
         (file-in-directory-p (file-truename buffer-file-name)
                              (file-truename "~/.hammerspoon/"))))

  (defun hammerspoon-fennel-setup ()
    "Evaluate the Hammerspoon config's Fennel in Hammerspoon itself."
    (when (and (hammerspoon-fennel-file-p)
               (file-executable-p hammerspoon-fennel-program))
      (setq-local fennel-program hammerspoon-fennel-program)
      (fennel-proto-repl-minor-mode 1)))

  (defun hammerspoon-repl ()
    "Switch to a Fennel REPL in Hammerspoon, starting one if there's none."
    (interactive)
    (require 'fennel-proto-repl)
    (if-let* ((repl (seq-find (lambda (buffer)
                                (equal (buffer-local-value 'fennel-program buffer)
                                       hammerspoon-fennel-program))
                              (fennel-proto-repl-live-repls))))
        (pop-to-buffer repl)
      (let ((default-directory (file-truename "~/.hammerspoon/")))
        (if (derived-mode-p 'fennel-mode)
            (fennel-proto-repl hammerspoon-fennel-program)
          ;; It would link the current buffer to the REPL otherwise.
          (with-temp-buffer
            (fennel-proto-repl hammerspoon-fennel-program))))))

  :general-config
  (local-leader
    :major-modes '(fennel-mode t)
    :keymaps     '(fennel-mode-map)
    "e"          (which-key-prefix :eval)
    "ep"         'lisp-eval-paragraph
    "er"         'lisp-eval-region
    "ef"         'lisp-eval-defun
    "ee"         'lisp-eval-last-sexp
    "eE"         'lisp-eval-form-and-next

    "h"          (which-key-prefix :help)
    "ha"         'fennel-show-arglist-at-point
    "hA"         'fennel-show-arglist
    "hc"         'fennel-view-compilation
    "m"          'fennel-macroexpand
    "="          'fennel-format)

  (local-leader
    :major-modes '(fennel-mode fennel-repl-mode t)
    :keymaps     '(fennel-mode-map fennel-repl-mode-map)
    "d"          (which-key-prefix :documentation)
    "dd"         'fennel-show-documentation
    "dv"         'fennel-show-variable-documentation

    "f"          (which-key-prefix :find)
    "fd"         'fennel-find-definition
    "fm"         'fennel-find-module-definition
    "fp"         'fennel-find-definition-pop

    "'"          'fennel-repl
    "r"          'fennel-reload)

  (local-leader
    :major-modes '(fennel-repl-mode t)
    :keymaps     '(fennel-repl-mode-map)
    "'"          'fennel-repl
    "rq"         'fennel-repl-quit
    "r0"         'fennel-repl-move-beginning-of-line)

  :config
  (defun fennel-show-arglist-at-point ()
    (interactive)
    (fennel-show-arglist (thing-at-point 'symbol)))

  (with-eval-after-load 'fennel-proto-repl
    ;; In buffers talking to a Proto REPL (Hammerspoon's, say), over the above.
    (local-leader
      :keymaps     'fennel-proto-repl-minor-mode-map
      "ep"         'fennel-proto-repl-eval-paragraph
      "er"         'fennel-proto-repl-eval-region
      "ef"         'fennel-proto-repl-eval-defun
      "ee"         'fennel-proto-repl-eval-last-sexp
      "eE"         'fennel-proto-repl-eval-form-and-next
      "eb"         'fennel-proto-repl-eval-buffer

      "ha"         'fennel-proto-repl-show-arglist
      "m"          'fennel-proto-repl-macroexpand

      "dd"         'fennel-proto-repl-show-documentation
      "dv"         'fennel-proto-repl-show-var-documentation

      "fd"         'xref-find-definitions
      "fp"         'xref-go-back

      "'"          'fennel-proto-repl-switch-to-repl
      "l"          'fennel-proto-repl-link-buffer
      "r"          'fennel-proto-repl-reload)))

;; Racket config ====================================
;; ==================================================

(use-package racket-mode
  :defer t
  :mode "\\.rkt\\'"
  :hook  (racket-mode . evil-cleverparens-mode)
  :general-config
  (local-leader
    :major-modes '(racket-mode
                   racket-repl-mode
                   racket-xp-mode t)
    :keymaps     '(racket-mode-map
                   racket-repl-mode-map
                   racket-xp-mode-map)
    "E"  (which-key-prefix :error)
    "En" 'racket-xp-next-error
    "EN" 'racket-xp-previous-error

    "g"  (which-key-prefix :goto)
    "g`" 'racket-unvisit
    "gg" 'racket-xp-visit-definition
    "gn" 'racket-xp-next-definition
    "gN" 'racket-xp-previous-definition
    "gm" 'racket-visit-module
    "gr" 'racket-open-require-path
    "gu" 'racket-xp-next-use
    "gU" 'racket-xp-previous-use
    "gt" 'racket-xp-mode

    "h"  (which-key-prefix :help)
    "ha" 'racket-xp-annotate
    "hd" 'racket-xp-describe
    "hh" 'racket-xp-documentation
    "ht" 'racket-xp-mode

    "i"  (which-key-prefix :insert)
    "il" 'racket-insert-lambda

    "m"  (which-key-prefix :refactor)
    "mr" 'racket-xp-rename

    "e"  (which-key-prefix :eval)
    "'"  'racket-repl
    "eb" 'racket-run
    "ee" 'racket-send-last-sexp
    "ef" 'racket-send-definition
    "ei" 'racket-repl
    "er" 'racket-send-region

    "t"  (which-key-prefix :test)
    "tb" 'racket-test))

(use-package scribble
  :defer t
  :straight (scribble
             :type git :host github :repo "toasted-cornkernels/scribble.el"))

;; Scheme config ====================================
;; ==================================================

(use-package scheme-mode
  :straight nil
  :hook     (scheme-mode . evil-cleverparens-mode)
  :general-config
  (local-leader
    :major-modes '(scheme-mode t)
    :keymaps     '(scheme-mode-map)
    "rs" 'turn-on-geiser-mode
    "rc" 'turn-off-geiser-mode))

(use-package geiser
  :after scheme-mode
  :general-config
  (local-leader
    :major-modes '(scheme-mode t)
    :keymaps     '(scheme-mode-map)
    "'"  'geiser-mode-switch-to-repl
    ","  'lisp-state-toggle-lisp-state

    "c"  (which-key-prefix "compile")
    "cc" 'geiser-compile-current-buffer
    "cp" 'geiser-add-to-load-path

    "e"  (which-key-prefix "eval")
    "eb" 'geiser-eval-buffer
    "ee" 'geiser-eval-last-sexp
    "ef" 'geiser-eval-definition
    "el" 'lisp-state-eval-sexp-end-of-line
    "er" 'geiser-eval-region

    "g"  (which-key-prefix "goto")
    "gm" 'geiser-edit-module
    "gn" 'next-error
    "gN" 'previous-error

    "h"  (which-key-prefix "documentation")
    "hh" 'geiser-doc-symbol-at-point
    "hd" 'geiser-doc-look-up-manual
    "hm" 'geiser-doc-module
    "h<" 'geiser-xref-callers
    "h>" 'geiser-xref-callees

    "i"  (which-key-prefix "insertion")
    "il" 'geiser-insert-lambda

    "m"  (which-key-prefix "macroexpansion")
    "me" 'geiser-expand-last-sexp
    "mf" 'geiser-expand-definition
    "mr" 'geiser-expand-region

    "s"  (which-key-prefix "repl")
    "si" 'geiser-mode-switch-to-repl
    "sb" 'geiser-eval-buffer
    "sB" 'geiser-eval-buffer-and-go
    "sf" 'geiser-eval-definition
    "sF" 'geiser-eval-definition-and-go
    "se" 'geiser-eval-last-sexp
    "sr" 'geiser-eval-region
    "sR" 'geiser-eval-region-and-go
    "ss" 'geiser-set-scheme)

  (insert-mode-major-mode
    :major-modes '(geiser-repl-mode t)
    :keymaps     '(geiser-repl-mode-map)
    "S-RET" 'geiser-repl--newline-and-indent
    "C-l"   'geiser-repl-clear-buffer
    "C-d"   'geiser-repl-exit)

  (normal-mode-major-mode
    :major-modes '(geiser-repl-mode t)
    :keymaps     '(geiser-repl-mode-map)
    "]]" 'geiser-repl-next-prompt
    "[[" 'geiser-repl-previous-prompt
    "gj" 'geiser-repl-next-prompt
    "gk" 'geiser-repl-previous-prompt)

  (local-leader
    :major-modes '(geiser-repl-mode t)
    :keymaps     '(geiser-repl-mode-map)
    "C"  'geiser-repl-clear-buffer
    "k"  'geiser-repl-interrupt
    "f"  'geiser-load-file

    "i"  (which-key-prefix "insert")
    "il" 'geiser-insert-lambda
    "im" 'geiser-repl-import-module

    "u"  'geiser-repl-unload-function

    "h"  (which-key-prefix "help")
    "hh" 'geiser-doc-symbol-at-point

    "s"  'geiser-squarify
    "q"  'geiser-repl-exit)

  (normal-mode-major-mode
    :major-modes '(geiser-doc-mode t)
    :keymaps     '(geiser-doc-mode-map)
    "o"   'link-hint-open-link

    "]]"  'geiser-doc-next-section
    "[["  'geiser-doc-previous-section
    ">"   'geiser-doc-next
    "<"   'geiser-doc-previous

    "gp"  'geiser-doc-previous
    "gn"  'geiser-doc-next
    "gz"  'geiser-doc-switch-to-repl

    "C-j" 'forward-button
    "C-k" 'backward-button))

(use-package geiser-chicken :defer t)
(use-package geiser-chez    :defer t)
(use-package geiser-gambit  :defer t)
(use-package geiser-guile   :defer t)
(use-package geiser-mit     :defer t)
(use-package geiser-kawa    :defer t)

;; λ ================================================
;; ==================================================

(use-package sicp :defer t)

;; Janet config =====================================
;; ==================================================

(use-package janet-mode
  :defer t
  :hook  (janet-mode . evil-cleverparens-mode))

;; PicoLisp config ==================================
;; ==================================================

(use-package picolisp
  :defer t
  :hook  (picolisp-mode . evil-cleverparens-mode))

(use-package picolisp-wiki-mode :defer t)

;; newLISP config ===================================
;; ==================================================

(use-package newlisp-mode
  :defer t
  :hook  (hy-mode . evil-cleverparens-mode))

;; Haskell config ===================================
;; ==================================================

(use-package cmm-mode
  :defer t)

(use-package dante
  :defer t
  :config
  (defun dante-insert-type ()
    (interactive)
    (dante-type-at :insert))

  :general-config
  (local-leader
    :major-modes '(haskell-mode haskell-literate-mode t)
    :keymaps     '(haskell-mode-map haskell-literate-mode-map)
    "gb" 'xref-pop-marker-stack
    "ht" 'dante-type-at
    "hT" 'dante-insert-type
    "hi" 'dante-info
    "rs" 'dante-auto-fix
    "se" 'dante-eval-block
    "sr" 'dante-restart))

(use-package haskell-mode
  :defer t
  :mode "\\.(hs|lhs|cabal)\\'"
  :custom
  (haskell-notify-p t)
  (haskell-interactive-popup-errors nil)
  (haskell-process-suggest-remove-import-lines t)
  (haskell-process-auto-import-loaded-modules t)
  (haskell-stylish-on-save nil)
  :config
  (defun haskell-interactive-bring ()
    "Bring up the interactive mode for this session without
         switching to it."
    (interactive)
    (let* ((session (haskell-session))
           (buffer (haskell-session-interactive-buffer session)))
      (display-buffer buffer)))

  (defun haskell-process-do-type-on-prev-line ()
    (interactive)
    (haskell-process-do-type 1))

  (defun haskell-format-imports ()
    "Sort and align import statements from anywhere in the source file."
    (interactive)
    (save-excursion
      (haskell-navigate-imports)
      (haskell-mode-format-imports)))

  :general-config
  (local-leader
    :major-modes '(haskell-mode haskell-literate-mode t)
    :keymaps     '(haskell-mode-map haskell-literate-mode-map)
    "'"  'haskell-interactive-switch
    "S"  'haskell-mode-stylish-buffer
    "f"  'hindent-reformat-decl-or-fill
    "F"  'haskell-mode-stylish-buffer

    "c"  (which-key-prefix :cabal)
    "ca" 'haskell-process-cabal
    "cb" 'haskell-process-cabal-build
    "cc" 'haskell-compile
    "cv" 'haskell-cabal-visit-file

    "g"  (which-key-prefix :navigation)
    "gl" 'haskell-navigate-imports
    "gi" 'haskell-navigate-imports

    "s"  (which-key-prefix :repl)
    "sb" 'haskell-process-load-file
    "sc" 'haskell-interactive-mode-clear
    "sS" 'haskell-interactive-bring
    "ss" 'haskell-interactive-switch
    "st" 'haskell-session-change-target

    "h"  (which-key-prefix :documentation)
    "hh" 'hoogle
    "hg" 'hoogle
    "hG" 'haskell-hoogle-lookup-from-local
    "hd" 'inferior-haskell-find-haddock
    "hi" 'haskell-process-do-info
    "ht" 'haskell-process-do-type
    "hT" 'haskell-process-do-type-on-prev-line

    "r"  (which-key-prefix :refactor)
    "ri" 'haskell-format-imports
    "rb" 'hlint-refactor-refactor-buffer
    "rr" 'hlint-refactor-refactor-at-point)

  (local-leader
    :major-modes '(haskell-interactive-mode t)
    :keymaps     '(haskell-interactive-mode-map)
    "s"  (which-key-prefix :repl)
    "ss" 'haskell-interactive-switch-back)

  (local-leader
    :major-modes '(haskell-cabal-mode t)
    :keymaps     '(haskell-cabal-mode-map)
    "C"  'haskell-compile
    "d"  'haskell-cabal-add-dependency
    "b"  'haskell-cabal-goto-benchmark-section
    "e"  'haskell-cabal-goto-executable-section
    "t"  'haskell-cabal-goto-test-suite-section
    "m"  'haskell-cabal-goto-exposed-modules
    "l"  'haskell-cabal-goto-library-section
    "n"  'haskell-cabal-next-subsection
    "p"  'haskell-cabal-previous-subsection
    "N"  'haskell-cabal-next-section
    "P"  'haskell-cabal-previous-section
    "f"  'haskell-cabal-find-or-create-source-file

    "s"  (which-key-prefix :repl)
    "sc" 'haskell-interactive-mode-clear
    "sS" 'haskell-interactive-bring
    "ss" 'haskell-interactive-switch)

  (insert-mode-major-mode
    :major-modes '(haskell-interactive-mode t)
    :keymaps     '(haskell-interactive-mode-map)
    "C-j" 'haskell-interactive-mode-history-next
    "C-k" 'haskell-interactive-mode-history-previous
    "C-l" 'haskell-interactive-mode-clear
    "RET" 'haskell-interactive-mode-return)

  (normal-mode-major-mode
    :major-modes '(haskell-interactive-mode t)
    :keymaps     '(haskell-interactive-mode-map)
    "RET" 'haskell-interactive-mode-return)

  (insert-mode-major-mode
    :major-modes '(haskell-mode t)
    :keymaps     '(haskell-mode-map)
    "C-c C-l" 'haskell-process-load-file
    "C-c C-z" 'haskell-interactive-switch))

(use-package hindent
  :defer t
  :hook (haskell-mode . hindent-mode))

(use-package hlint-refactor
  :defer t)

;; Prolog config ====================================
;; ==================================================

(use-package prolog
  :defer t
  :mode ("\\.pl\\'" . prolog-mode)			; I don't use perl
  :general-config
  (local-leader
    :major-modes '(prolog-mode t)
    :keymaps     '(prolog-mode-map)

    "'"  'run-prolog

    "s"  (which-key-prefix "consult")
    "sb" 'prolog-consult-buffer
    "sf" 'prolog-consult-file
    "sp" 'prolog-consult-predicate
    "sr" 'prolog-consult-region

    "c"  (which-key-prefix "compile")
    "cb" 'prolog-compile-buffer
    "cc" 'prolog-compile-file
    "cp" 'prolog-compile-predicate
    "cr" 'prolog-compile-region

    "="  'prolog-indent-buffer

    "i"  (which-key-prefix "insert")
    "im" 'prolog-insert-module-modeline
    "in" 'prolog-insert-next-clause
    "ip" 'prolog-insert-predicate-template
    "is" 'prolog-insert-predspec

    "h"  (which-key-prefix "help")
    "ha" 'prolog-help-apropos
    "hp" 'prolog-help-on-predicate))

(use-package ediprolog
  :defer t
  :custom
  (ediprolog-system 'swi)
  :config
  (defun ediprolog-kill-prolog-process ()
    (interactive)
    (ediprolog-kill-prolog)
    (message "Prolog process killed."))

  (defun ediprolog-consult-buffer ()
    (interactive)
    (ediprolog-consult))

  (defun ediprolog-kill-then-consult-buffer ()
    (interactive)
    (ediprolog-consult t))

  (defun ediprolog-consult-buffer-then-query ()
    (interactive)
    (ediprolog-consult)
    (ediprolog-query))

  (defun ediprolog-kill-then-consult-then-query ()
    (interactive)
    (ediprolog consult t)
    (ediprolog-query))

  (defun ediprolog-back-to-toplevel ()
    (interactive)
    (unless (ediprolog-more-solutions)
      (error "No query in progress"))
    (ediprolog-toplevel))

  :general-config
  (local-leader
    :major-modes '(prolog-mode t)
    :keymaps     '(prolog-mode-map)
    "e"          (which-key-prefix "eval")
    "ee"         'ediprolog-dwim
    "eb"         'ediprolog-consult-buffer
    "et"         'ediprolog-back-to-toplevel
    "ec"         'ediprolog-remove-interactions
    "eq"         'ediprolog-consult-buffer-then-query

    "k"          (which-key-prefix "kill")
    "kk"         'ediprolog-kill-prolog-process
    "kb"         'ediprolog-kill-then-consult-buffer
    "kq"         'ediprolog-kill-then-consult-then-query

    "l"          'ediprolog-localize
    "L"          'ediprolog-unlocalize))

(use-package sweeprolog
  :defer t
  :custom
  (sweeprolog--directory "~/.emacs.d/straight/repos/sweeprolog"))

;; Nix config =======================================
;; ==================================================

(use-package nix-mode
  :mode "\\.nix\\'"
  :custom
  (nix-repl-executable-args '("repl" "--expr" "import <nixpkgs> {}"))
  :config
  (add-to-list 'eglot-server-programs
               '((nix-mode nix-ts-mode) . ("nixd"))))

(use-package nix-modeline
  :after nix-mode)

(use-package nix-update
  :after nix-mode)

(use-package nix-sandbox
  :after nix-mode)

;; Direnv config ====================================
;; ==================================================

;; (use-package direnv
;;  :config
;;  (direnv-mode))

(use-package envrc
  :hook (after-init . envrc-global-mode))

;; OCaml config =====================================
;; ==================================================

(use-package dune
  :defer t
  :hook  (dune-mode . evil-cleverparens-mode)
  :general-config
  (local-leader
    :major-modes '(dune-mode t)
    :keymaps     '(dune-mode-map)
    "c"  (which-key-prefix :compile/check)
    "cc" 'compile

    "i"  (which-key-prefix :insert-form)
    "ia" 'dune-insert-alias-form
    "ic" 'dune-insert-copyfiles-form
    "id" 'dune-insert-ignored-subdirs-form
    "ie" 'dune-insert-executable-form
    "ii" 'dune-insert-install-form
    "il" 'dune-insert-library-form
    "im" 'dune-insert-menhir-form
    "ip" 'dune-insert-ocamllex-form
    "ir" 'dune-insert-rule-form
    "it" 'dune-insert-tests-form
    "iv" 'dune-insert-env-form
    "ix" 'dune-insert-executables-form
    "iy" 'dune-insert-ocamlyacc-form

    "t"  (which-key-prefix :test)
    "tP" 'dune-promote
    "tp" 'dune-runtest-and-promote))

(use-package merlin
  :defer t)

(use-package merlin-iedit
  :defer t)

(use-package merlin-eldoc
  :defer t
  :hook (merlin-mode . merlin-eldoc-setup))

(use-package ocamlformat
  :commands ocamlformat)

(use-package tuareg
  :mode (("\\.ml[ily]?$" . tuareg-mode)
         ("\\.topml$" . tuareg-mode)
         (".ocamlinit" . tuareg-mode))
  :config
  (defun merlin-locate-other-window ()
    (interactive)
    (let ((merlin-locate-in-new-window 'always))
      (merlin-locate)))

  :general-config
  (local-leader
    :major-modes '(tuareg-mode t)
    :keymaps     '(tuareg-mode-map)
    "'"          'utop
    "`"          'tuareg-run-ocaml
    "k"          'tuareg-kill-ocaml
    "="          'ocamlformat

    "E"          (which-key-prefix :errors)
    "Ec"         'merlin-error-check
    "En"         'merlin-error-next
    "EN"         'merlin-error-prev

    "g"          (which-key-prefix :goto)
    "ga"         'tuareg-find-alternate-file
    "gb"         'merlin-pop-stack
    "gG"         'merlin-locate-other-window
    "gl"         'merlin-locate-ident
    "gi"         'merlin-switch-to-ml
    "gI"         'merlin-switch-to-mli
    "go"         'merlin-occurrences
    "gn"         'tuareg-interactive-next-error-source
    "gN"         'tuareg-interactive-next-error-repl
    "g["         'ocaml-open-module
    "g]"         'ocaml-close-module

    "h"          (which-key-prefix :help)
    "hh"         'merlin-document
    "ht"         'merlin-type-enclosing
    "hT"         'merlin-type-expr

    "r"          (which-key-prefix :refactor)
    "rd"         'merlin-destruct
    "re"         'merlin-iedit-occurrences

    "c"          (which-key-prefix :compile/check)
    "cc"         'compile

    "t"          (which-key-prefix :test)
    "tP"         'dune-promote
    "tp"         'dune-runtest-and-promote

    "s"          (which-key-prefix :send)
    "sb"         'utop-eval-buffer
    "sB"         'utop-eval-buffer-and-go
    "si"         'utop
    "sp"         'utop-eval-phrase
    "sP"         'utop-eval-phrase-and-go
    "sr"         'utop-eval-region
    "sR"         'utop-eval-region-and-go

    "e"          (which-key-prefix :eval)
    "eb"         'tuareg-eval-buffer
    "ep"         'tuareg-eval-phrase
    "er"         'tuareg-eval-region

    "i"          (which-key-prefix :insert)
    "ib"         'tuareg-insert-begin-form
    "ic"         'tuareg-insert-class-form
    "if"         'tuareg-insert-for-form
    "ii"         'tuareg-insert-if-form
    "il"         'tuareg-insert-let-form
    "im"         'tuareg-insert-match-form
    "it"         'tuareg-insert-try-form
    "iw"         'tuareg-insert-while-form))

(use-package utop
  :after tuareg
  :config
  (when (executable-find "opam")
    (setq utop-command "opam exec -- dune utop . -- -emacs"))

  (defun utop-eval-phrase-and-go ()
    "Send phrase to REPL and evaluate it and switch to the REPL in
`insert state'"
    (interactive)
    (utop-eval-phrase)
    (utop)
    (evil-insert-state))

  (defun utop-eval-buffer-and-go ()
    "Send buffer to REPL and evaluate it and switch to the REPL in
`insert state'"
    (interactive)
    (utop-eval-buffer)
    (utop)
    (evil-insert-state))

  (defun utop-eval-region-and-go (start end)
    "Send region to REPL and evaluate it and switch to the REPL in
`insert state'"
    (interactive "r")
    (utop-eval-region start end)
    (utop)
    (evil-insert-state))

  :general-config
  (agnostic-key
    :major-modes '(utop-mode t)
    :keymaps     '(utop-mode-map)
    "C-j" 'utop-history-goto-next
    "C-k" 'utop-history-goto-prev))

;; Rust config ======================================
;; ==================================================

(use-package rustic
  :mode ("\\.rs$" . rustic-mode)
  :hook (rustic-mode . (lambda () (setq indent-tabs-mode nil)))
  :custom
  (rust-mode-treesitter-derive treesit-grammars-p)
  (rustic-lsp-client 'eglot)
  (rustic-lsp-server 'rust-analyzer)
  :config
  (setq auto-mode-alist (delete '("\\.rs\\'" . rust-mode) auto-mode-alist))
  (setq auto-mode-alist (delete '("\\.rs\\'" . rust-ts-mode) auto-mode-alist))
  (evil-set-initial-state 'rustic-popup-mode 'motion)
  (add-to-list 'eglot-server-programs
               '((rustic-mode) .
                 ("rust-analyzer" :initializationOptions (:check (:command "clippy")))))
  :general
  (local-leader
    :major-modes '(rustic-mode t)
    :keymaps     '(rustic-mode-map)
    "o"          'rustic-cargo-outdated
    "p"          'rustic-popup
    "!"          'rustic-run-shell-command

    "b"          (which-key-prefix "babel")
    "bc"         'rustic-babel-clippy
    "bf"         'rustic-babel-format-block
    "bh"         'rustic-babel-header-insert-crates
    "bm"         'rustic-babel-visit-project

    "C"          (which-key-prefix "cargo")
    "C!"         'rustic-cargo-init
    "CC"         'rustic-cargo-clean
    "CD"         'rustic-cargo-build-doc
    "CL"         'rustic-cargo-login
    "CU"         'rustic-cargo-upgrade
    "CX"         'rustic-cargo-rm
    "Ca"         'rustic-cargo-add
    "Cc"         'rustic-cargo-build
    "Cd"         'rustic-cargo-doc
    "Ce"         'rustic-cargo-bench
    "Cl"         'rustic-cargo-lints
    "Cm"         'rustic-cargo-add-missing-dependencies
    "Cn"         'rustic-cargo-new
    "Co"         'rustic-cargo-outdated
    "Cs"         'rustic-doc-search
    "Cu"         'rustic-cargo-update
    "Cv"         'rustic-cargo-check

    "i"          (which-key-prefix "install")
    "ii"         'rustic-cargo-install
    "iI"         'rustic-cargo-install-rerun

    "l"          (which-key-prefix "clippy")
    "lL"         'rustic-cargo-clippy-rerun
    "ll"         'rustic-cargo-clippy
    "lr"         'rustic-cargo-clippy-run
    "lf"         'rustic-cargo-clippy-fix

    "c"          (which-key-prefix "compile")
    "cc"         'rustic-compile
    "cC"         'rustic-recompile
    "ci"         'rustic-compile-send-input

    "d"          (which-key-prefix "docs")
    "ds"         'rustic-doc-search
    "dd"         'rustic-doc-dumb-search
    "dS"         'rustic-doc-setup
    "dc"         'rustic-doc-convert-current-package

    "e"          (which-key-prefix "macroexpand")
    "ee"         'rustic-cargo-expand
    "ec"         'rustic-cargo-expand-command

    "r"          (which-key-prefix "run")
    "rr"         'rustic-cargo-run
    "rR"         'rustic-cargo-run-rerun
    "ri"         'rustic-cargo-comint-run
    "rI"         'rustic-cargo-comint-run-rerun
    "rp"         'rustic-cargo-plain-run

    "t"          (which-key-prefix "tests")
    "tr"         'rustic-cargo-test
    "ta"         'rustic-cargo-test-run
    "tc"         'rustic-cargo-current-test
    "tR"         'rustic-cargo-test-rerun
    "t."         'rustic-cargo-test-rerun-current
    "tt"         'rustic-cargo-test-dwim

    "p"          (which-key-prefix "playground")
    "pp"         'rustic-playground
    "pb"         'rustic-playground-buffer

    "e"          (which-key-prefix "edit")
    "ed"         'rustic-docstring-dwim
    "et"         'rustic-open-dependency-file
    "ef"         'rustic-beginning-of-defun

    "F"          (which-key-prefix "fix")
    "FF"         'rustic-rustfix

    "S"          (which-key-prefix "spellcheck")
    "SS"         'rustic-cargo-spellcheck
    "SR"         'rustic-cargo-spellcheck-rerun

    "f"          (which-key-prefix "format")
    "fB"         'rustic-babel-format-block
    "f="         'rustic-format-file
    "fb"         'rustic-format-buffer
    "fc"         'rustic-cargo-fmt
    "ff"         'rustic-format-dwim
    "fr"         'rustic-format-region))

(use-package toml-mode
  :mode (("/\\(Cargo.lock\\|\\.cargo/config\\)\\'" . toml-mode)
         ("\\.toml\\'" . toml-mode)
         ("poetry.lock" . toml-mode)))

(use-package pest-mode
  :mode "\\.pest\\'"
  :hook (pest-mode . flymake-mode)
  :general-config
  (local-leader
    :major-modes '(pest-mode t)
    :keymaps     '(pest-mode-map)
    "="          'pest-indent-line
    "i"          'pest-test-grammar
    "t"          'pest-test-grammar)
  (local-leader
    :major-modes '(pest-input-mode t)
    :keymaps     '(pest-input-mode-map)
    "a"          'pest-analyze-input
    "r"          'pest-select-rule))

;; Golang config ====================================
;; ==================================================

(use-package go-mode
  :hook (go-mode . (lambda ()
                     (setq indent-tabs-mode 1)))
  :defer t
  :init
  ;; go-mode autoloads `go--is-go-asm' into `magic-mode-alist', so the first
  ;; file visited in a session (an Org file, say) loads go-mode, url, ffap and
  ;; etags. Only consult it for .s files.
  (defun elispm/go-asm-p ()
    (and buffer-file-name
         (string-suffix-p ".s" buffer-file-name)
         (go--is-go-asm)))
  (setq magic-mode-alist
        (cons (cons #'elispm/go-asm-p #'go-asm-mode)
              (seq-remove (lambda (entry) (eq (car entry) #'go--is-go-asm))
                          magic-mode-alist)))
  :config
  (defun go-run-tests (args)
    (interactive)
    (compilation-start
     (concat go-test-command " " (when go-test-verbose "-v ") args " " go-use-test-args)
     nil (lambda (n) go-test-buffer-name) nil))

  (defun go-run-package-tests ()
    (interactive)
    (go-run-tests ""))

  (defun go-run-package-tests-nested ()
    (interactive)
    (go-run-tests "./..."))

  (defun go-run-test-current-function ()
    (interactive)
    (if (string-match "_test\\.go" buffer-file-name)
        (save-excursion
          (move-end-of-line nil)
          (re-search-backward "^func[ ]+\\(([[:alnum:]]*?[ ]?[*]?\\([[:alnum:]]+\\))[ ]+\\)?\\(Test[[:alnum:]_]+\\)(.*)")
          (go-run-tests
           (cond
            (go-use-testify-for-testing
             (concat "-run='Test" (match-string-no-properties 2)
                     "' -testify.m='" (match-string-no-properties 3) "'"))
            (go-use-gocheck-for-testing (concat "-check.f='" (match-string-no-properties 3) "$'"))
            (t (concat "-run='" (match-string-no-properties 3) "$'")))))
      (message "Must be in a _test.go file to run go-run-test-current-function")))

  (defun go-run-test-current-suite ()
    (interactive)
    (if (string-match "_test\.go" buffer-file-name)
        (if (or go-use-testify-for-testing go-use-gocheck-for-testing)
            (let ((test-method (if go-use-gocheck-for-testing
                                   "-check.f='"
                                 "-run='Test")))
              (save-excursion
                (re-search-backward "^func[ ]+\\(([[:alnum:]]*?[ ]?[*]?\\([[:alnum:]]+\\))[ ]+\\)?\\(Test[[:alnum:]_]+\\)(.*)")
                (go-run-tests (concat test-method (match-string-no-properties 2) "'"))))
          (message "Testify or Gocheck is needed to test the current suite"))
      (message "Must be in a _test.go file to run go-test-current-suite")))

  (defun go-run-main ()
    (interactive)
    (shell-command
     (concat go-run-command " . " go-run-args)))

  (defun go-run-generate-current-dir ()
    (interactive)
    (compilation-start
     (concat go-generate-command " " (file-name-directory buffer-file-name))
     nil (lambda (n) go-generate-buffer-name) nil))

  (defun go-run-generate-current-buffer ()
    (interactive)
    (compilation-start
     (concat go-generate-command " " buffer-file-name)
     nil (lambda (n) go-generate-buffer-name) nil))

  ;; misc
  (defun go-packages-gopkgs ()
    "Return a list of all Go packages, using `gopkgs'."
    (sort (process-lines "gopkgs") #'string<))

  :general-config
  (local-leader
    :major-modes '(go-mode t)
    :keymaps     '(go-mode-map)
    "="   'gofmt

    "e"   (which-key-prefix "playground")
    "eb"  'go-play-buffer
    "ed"  'go-download-play
    "er"  'go-play-region

    "g"   (which-key-prefix "goto")
    "ga"  'ff-find-other-file
    "gc"  'go-coverage

    "h"   (which-key-prefix "help")
    "hh"  'godoc-at-point

    "i"   (which-key-prefix "imports")
    "ia"  'go-import-add
    "ig"  'go-goto-imports
    "ir"  'go-remove-unused-imports

    "t"   (which-key-prefix "test")
    "tP"  'go-run-package-tests-nested
    "tp"  'go-run-package-tests
    "ts"  'go-run-test-current-suite
    "tt"  'go-run-test-current-function

    "tg"  (which-key-prefix "generate")
    "tgg" 'go-gen-test-dwim
    "tgf" 'go-gen-test-exported
    "tgF" 'go-gen-test-all

    "x"   (which-key-prefix "execute")
    "xx"  'go-run-main
    "xg"  'go-run-generate-current-buffer
    "xG"  'go-run-generate-current-dir

    "r"   (which-key-prefix "refactor")
    "rs"  'go-fill-struct
    "rN"  'go-rename
    "rf"  'go-tag-add
    "rF"  'go-tag-remove
    "rd"  'godoctor-godoc
    "re"  'godoctor-extract
    "rn"  'godoctor-rename
    "rt"  'godoctor-toggle))

(use-package go-fill-struct :defer t)

(use-package go-rename :defer t)

(use-package go-tag :defer t)

(use-package godoctor :defer t)

(use-package go-gen-test :defer t)

;; VimScript config =================================
;; ==================================================

(use-package vimrc-mode
  :mode ("\\.vim\\(rc\\)?\\'" . vimrc-mode))

;; RestClient =======================================
;; ==================================================

(use-package restclient
  :mode  (("\\.http\\'" . restclient-mode))
  :defer t
  :config
  (defun restclient-http-send-current-raw-stay-in-window ()
    (interactive)
    (restclient-http-send-current t t))
  :general-config
  (local-leader
    :major-modes '(restclient-mode t)
    :keymaps     '(restclient-mode-map)
    "n" 'restclient-jump-next
    "p" 'restclient-jump-prev
    "j" 'restclient-jump-next
    "k" 'restclient-jump-prev
    "," 'restclient-http-send-current-stay-in-window
    "s" 'restclient-http-send-current-stay-in-window
    "S" 'restclient-http-send-current
    "r" 'restclient-http-send-current-raw-stay-in-window
    "R" 'restclient-http-send-current-raw
    "y" 'restclient-copy-curl-command))

;; HTML config ======================================
;; ==================================================

(use-package web-mode
  :mode ("\\.html\\'" . web-mode))

(use-package tagedit
  :defer t)

(use-package emmet-mode
  :defer t)

;; Javascript config ================================
;; ==================================================

(use-package npm-mode
  :defer t
  :hook  (npm-mode . js2-mode)
  :general-config
  (local-leader
    :major-modes '(js2-mode t)
    :keymaps     '(js2-mode-map)
    "n"  (which-key-prefix "npm")
    "ni" 'npm-mode-npm-install
    "nr" 'npm-mode-npm-run
    "ns" 'npm-mode-npm-install-save
    "nd" 'npm-mode-npm-install-save-dev
    "nn" 'npm-mode-npm-init
    "nu" 'npm-mode-npm-uninstall
    "nl" 'npm-mode-npm-list
    "np" 'npm-mode-visit-project-file))

(use-package js
  :straight nil
  :mode ("\\.jsx?\\'" . js-mode)
  :hook ((js-mode js-ts-mode) . (lambda ()
                                  (setq indent-tabs-mode nil)))
  :custom
  (js-indent-level 2)
  :config
  (add-to-list 'eglot-server-programs
               '(js-mode . ("typescript-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs
               '(js-ts-mode . ("typescript-language-server" "--stdio"))))

;; (use-package jtsx
;;   :mode (("\\.jsx?\\'" . jtsx-jsx-mode)
;;          ("\\.tsx\\'" . jtsx-tsx-mode)
;;          ("\\.ts\\'" . jtsx-typescript-mode)))

;; TypeScript config ================================
;; ==================================================

(use-package typescript-mode
  :unless treesit-grammars-p
  :mode ("\\.tsx?\\'" . typescript-mode))

(use-package typescript-ts-mode
  :straight (:type built-in)
  :when treesit-grammars-p
  :mode (("\\.ts\\'"  . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode)))

;; Markdown config ==================================
;; ==================================================

(use-package markdown-mode
  :hook (((gfm-mode markdown-mode) . (lambda ()
                                       (setq indent-tabs-mode nil)))
         ((gfm-mode markdown-mode) . outline-minor-mode))
  :mode
  (("\\.md\\'"  . gfm-mode)
   ("\\.mkd\\'" . markdown-mode)
   ("\\.mdk\\'" . markdown-mode)
   ("\\.mdx\\'" . markdown-mode))

  :custom
  (markdown-fontify-code-blocks-natively t)
  (markdown-command "pandoc")
  :config
  (defun insert-keybinding-markdown (key)
    "Ask for a key then insert its description.
     Will work on both org-mode and any mode that accepts plain html."
    (interactive "kType key sequence: ")
    (let* ((tag "~%s~"))
      (if (null (equal key "\r"))
          (insert
           (format tag (help-key-description key nil)))
        (insert (format tag ""))
        (forward-char -6))))

  :general-config
  (local-leader
    :major-modes '(markdown-mode t)
    :keymaps     '(markdown-mode-map)
    ","          'markdown-do
    "{"          'markdown-backward-paragraph
    "}"          'markdown-forward-paragraph
    "]"          'markdown-complete
    ">"          'markdown-indent-region
    "<"          'markdown-outdent-region

    "c"          (which-key-prefix "command")
    "c]"         'markdown-complete-buffer
    "cc"         'markdown-check-refs
    "ce"         'markdown-export
    "cm"         'markdown-other-window
    "cn"         'markdown-cleanup-list-numbers
    "co"         'markdown-open
    "cp"         'markdown-preview
    "cv"         'markdown-export-and-preview
    "cw"         'markdown-kill-ring-save

    "h"          (which-key-prefix "header")
    "hi"         'markdown-insert-header-dwim
    "hI"         'markdown-insert-header-setext-dwim
    "h1"         'markdown-insert-header-atx-1
    "h2"         'markdown-insert-header-atx-2
    "h3"         'markdown-insert-header-atx-3
    "h4"         'markdown-insert-header-atx-4
    "h5"         'markdown-insert-header-atx-5
    "h6"         'markdown-insert-header-atx-6
    "h!"         'markdown-insert-header-setext-1
    "h@"         'markdown-insert-header-setext-2

    "i"          (which-key-prefix "insert")
    "if"         'markdown-insert-footnote
    "ii"         'markdown-insert-image
    "ik"         'insert-keybinding-markdown
    "il"         'markdown-insert-link
    "iw"         'markdown-insert-wiki-link
    "iu"         'markdown-insert-uri
    "iT"         'markdown-insert-table
    "iF"         'markdown-insert-foldable-block
    "i-"         'markdown-insert-hr

    "k"          'markdown-kill-thing-at-point

    "l"          (which-key-prefix "lists")
    "li"         'markdown-insert-list-item

    "T"          (which-key-prefix "table")
    "Ta"         'markdown-table-align
    "Tp"         'markdown-table-move-row-up
    "Tn"         'markdown-table-move-row-down
    "Tf"         'markdown-table-move-column-right
    "Tb"         'markdown-table-move-column-left
    "Tk"         'markdown-table-move-row-up
    "Tj"         'markdown-table-move-row-down
    "Tl"         'markdown-table-move-column-right
    "Th"         'markdown-table-move-column-left
    "Tr"         'markdown-table-insert-row
    "TR"         'markdown-table-delete-row
    "Tc"         'markdown-table-insert-column
    "TC"         'markdown-table-delete-column
    "Ts"         'markdown-table-sort-lines
    "Td"         'markdown-table-convert-region
    "Tt"         'markdown-table-transpose

    "t"          (which-key-prefix :orgtbl)
    "tE"         'org-table-export
    "tH"         'org-table-move-column-left
    "tI"         'org-table-import
    "tJ"         'org-table-move-row-down
    "tK"         'org-table-move-row-up
    "tL"         'org-table-move-column-right
    "tN"         'org-table-create-with-table.el
    "tR"         'org-table-recalculate-buffer-tables
    "ta"         'org-table-align
    "tb"         'org-table-blank-field
    "tc"         'org-table-convert
    "te"         'org-table-eval-formula
    "tf"         'org-table-field-info
    "th"         'org-table-previous-field
    "tj"         'org-table-next-row
    "tl"         'org-table-next-field
    "tn"         'org-table-create
    "tr"         'org-table-recalculate
    "ts"         'org-table-sort-lines
    "tw"         'org-table-wrap-region

    "td"         (which-key-prefix :delete)
    "tdc"        'org-table-delete-column
    "tdr"        'org-table-kill-row

    "ti"         (which-key-prefix :insert)
    "tiH"        'org-table-hline-and-move
    "tic"        'org-table-insert-column
    "tih"        'org-table-insert-hline
    "tir"        'org-table-insert-row

    "tt"         (which-key-prefix :toggle)
    "ttf"        'org-table-toggle-formula-debugger
    "tto"        'org-table-toggle-coordinate-overlays

    "T"          (which-key-prefix "toggle")
    "Ti"         'markdown-toggle-inline-images
    "Tl"         'markdown-toggle-url-hiding
    "Tm"         'markdown-toggle-markup-hiding
    "Tt"         'markdown-toggle-gfm-checkbox
    "Tw"         'markdown-toggle-wiki-links

    "x"          (which-key-prefix "text")
    "xb"         'markdown-insert-bold
    "xB"         'markdown-insert-gfm-checkbox
    "xc"         'markdown-insert-code
    "xC"         'markdown-insert-gfm-code-block
    "xi"         'markdown-insert-italic
    "xk"         'markdown-insert-kbd
    "xp"         'markdown-insert-pre
    "xq"         'markdown-insert-blockquote
    "xs"         'markdown-insert-strike-through
    "xQ"         'markdown-blockquote-region
    "xP"         'markdown-pre-region

    "N"          'markdown-next-link
    "f"          'markdown-follow-thing-at-point
    "P"          'markdown-previous-link

    "c"          (which-key-prefix "preview")
    "cP"         'markdown-live-preview-mode)

  ;; Header navigation in normal state movements
  (normal-mode-major-mode
    :major-modes '(markdown-mode t)
    :keymaps     '(markdown-mode-map)
    "gj"         'outline-forward-same-level
    "gk"         'outline-backward-same-level
    "gh"         'outline-up-heading
    "gl"         'outline-next-visible-heading

    "M-<down>"   'markdown-move-down
    "M-<left>"   'markdown-promote
    "M-<right>"  'markdown-demote
    "M-<up>"     'markdown-move-up
    "M-h"        'markdown-promote
    "M-j"        'markdown-move-down
    "M-k"        'markdown-move-up
    "M-l"        'markdown-demote
    "RET"        nil)

  (insert-mode-major-mode
    :major-modes '(markdown-mode t)
    :keymaps     '(markdown-mode-map)
    "M-<down>"   'markdown-move-down
    "M-<left>"   'markdown-promote
    "M-<right>"  'markdown-demote
    "M-<up>"     'markdown-move-up
    "M-h"        'markdown-promote
    "M-j"        'markdown-move-down
    "M-k"        'markdown-move-up
    "M-l"        'markdown-demote))

(use-package gh-md
  :defer t
  :general
  (local-leader
    :major-modes '(markdown-mode gfm-mode t)
    :keymaps     '(markdown-mode-map gfm-mode-map)
    "cg"         'gh-md-render-buffer
    "cG"         'gh-md-export-buffer))

(use-package markdown-toc
  :defer t
  :general-config
  (local-leader
    :major-modes '(markdown-mode gfm-mode t)
    :keymaps     '(markdown-mode-map gfm-mode-map)
    "it"  'markdown-toc-generate-toc))

(use-package vmd-mode
  :defer t
  :config
  (local-leader
    :major-modes '(markdown-mode gfm-mode t)
    :keymaps     '(markdown-mode-map gfm-mode-map)
    "cv"         'vmd-mode))

;; Pandoc config ====================================
;; ==================================================

(use-package pandoc-mode                ; TODO
  :defer t
  :hook (pandoc-mode . pandoc-load-default-settings)
  :commands (run-pandoc)
  :custom
  (pandoc-data-dir (concat user-emacs-directory "pandoc/"))
  :config
  (defun run-pandoc ()
    "Start pandoc for the buffer and open the menu"
    (interactive)
    ;; only run pandoc-mode if not active, as it resets
    ;; pandoc--local-settings
    (if (not (bound-and-true-p pandoc-mode)) (pandoc-mode))
    (pandoc-main-hydra/body)))

;; Spell-Check ======================================
;; ==================================================

(use-package ispell
  :straight nil
  :defer t
  :custom
  (ispell-program-name "aspell"))

;; Dictionaries =====================================
;; ==================================================

(use-package wiktionary-bro
  :defer t
  :commands (wiktionary-bro)
  :straight (wiktionary-bro
             :type git :host github :repo "agzam/wiktionary-bro.el"))

(use-package define-word :defer t)

;; CSharp config ====================================
;; ==================================================

(use-package csharp-mode
  :straight (:type built-in)
  :defer t
  :config
  (add-to-list 'eglot-server-programs
               '(csharp-mode . ("csharp-ls")))
  (add-to-list 'eglot-server-programs
               '(csharp-ts-mode . ("csharp-ls"))))

(use-package omnisharp
  :hook ((csharp-mode . omnisharp-mode)
         (csharp-ts-mode . omnisharp-mode))
  :general-config
  (local-leader
    :major-modes '(csharp-mode csharp-ts-mode t)
    :keymaps     '(csharp-mode-map csharp-ts-mode-map)
    "u"  'omnisharp-auto-complete-overrides
    "i"  'omnisharp-fix-usings

    "g"  (which-key-prefix "navigation")
    "ge" 'omnisharp-solution-errors
    "gG" 'omnisharp-go-to-definition-other-window
    ;; "gu" 'omnisharp-helm-find-usages
    "gU" 'omnisharp-find-usages-with-ido
    ;; "gs" 'omnisharp-helm-find-symbols
    "gi" 'omnisharp-find-implementations
    "gI" 'omnisharp-find-implementations-with-ido
    "gr" 'omnisharp-navigate-to-region
    "gm" 'omnisharp-navigate-to-solution-member
    "gM" 'omnisharp-navigate-to-solution-member-other-window
    "gf" 'omnisharp-navigate-to-solution-file
    "gF" 'omnisharp-navigate-to-solution-file-then-file-member
    "gc" 'omnisharp-navigate-to-current-file-member

    "h"  (which-key-prefix "documentation")
    "ht" 'omnisharp-current-type-information
    "hT" 'omnisharp-current-type-information-to-kill-ring

    "r"  (which-key-prefix "refactoring")
    "rm" 'omnisharp-rename
    "rr" 'omnisharp-run-code-action-refactoring

    "s"  (which-key-prefix "server")
    "ss" 'omnisharp-start-omnisharp-server
    "sS" 'omnisharp-stop-server
    "sr" 'omnisharp-reload-solution
    "si" 'omnisharp-install-server

    "t"  (which-key-prefix "tests")
    "tb" 'omnisharp-unit-test-buffer
    "tl" 'omnisharp-unit-test-last
    "tt" 'omnisharp-unit-test-at-point))

(use-package csproj-mode
  :mode "\\.csproj\\'")

(use-package sharper
  :after csharp-mode)

(use-package sln-mode
  :mode "\\.sln\\'"
  :straight
  (sln-mode :type git
            :host github
            :repo "sensorflo/sln-mode"
            :branch "master"))

;; auto-indent on RET ===============================
;; ==================================================

(defun set-newline-and-indent ()
  "Auto-indentation on pressing RET."
  (local-set-key (kbd "RET") 'newline-and-indent))

(add-hook 'prog-mode-hook 'set-newline-and-indent)

;; exec-path-from-shell =============================
;; ==================================================

(use-package shell
  :straight (:type built-in)
  :defer t
  :custom
  (explicit-shell-file-name "/bin/zsh"))

;; Vertico config ===================================
;; ==================================================

(use-package vertico
  :hook (after-init . vertico-mode)
  :custom
  (vertico-scroll-margin 0)
  (vertico-count 20)
  (vertico-resize t)
  (vertico-cycle t))

(use-package vertico-directory
  :straight nil
  :after vertico
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy)
  :general
  (agnostic-key
    :keymaps '(vertico-map)
    "C-l"    'vertico-directory-up
    "RET"    'vertico-directory-enter
    "DEL"    'vertico-directory-delete-char
    "M-DEL"  'vertico-directory-delete-word))

(use-package savehist
  :straight nil
  :hook (after-init . savehist-mode)
  :custom
  (savehist-file (concat user-emacs-directory "savehist"))
  (savehist-autosave-interval 60)
  :config
  (add-hook 'savehist-save-hook
            (lambda ()
              (setq kill-ring
                    (mapcar #'substring-no-properties
                            (cl-remove-if-not #'stringp kill-ring))))))

(use-package emacs
  :straight nil
  :custom
  ;; ==================== corfu ====================
  ;; TAB cycle if there are only few candidates
  ;; (completion-cycle-threshold 3)

  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent 'complete)

  ;; Emacs 30 and newer: Disable Ispell completion function.
  ;; Try `cape-dict' as an alternative.
  (text-mode-ispell-word-completion nil)

  ;; Hide commands in M-x which do not apply to the current mode.  Corfu
  ;; commands are hidden, since they are not used via M-x. This setting is
  ;; useful beyond Corfu.
  (read-extended-command-predicate #'command-completion-default-include-p)

  ;; Hmmm: https://kristofferbalintona.me/posts/202202270056/
  (completion-cycle-threshold nil)
  ;; ===============================================

  (history-length 1000)
  (enable-recursive-minibuffers t)
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt))
  (enable-recursive-minibuffers t)

  (ring-bell-function 'ignore)

  ;; Increase the buffer size coming in from external programs
  (read-process-output-max (* 4 1024 1024))

  (highlight-nonselected-windows nil)

  (read-buffer-completion-ignore-case t)
  (completion-ignore-case t)

  (inhibit-splash-screen t)
  (inhibit-startup-echo-area-message "")
  (inhibit-startup-message t)
  (inhibit-default-init t)

  (delete-by-moving-to-trash t)

  (initial-scratch-message "")
  (initial-major-mode 'fundamental-mode)
  :init
  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  (fset 'yes-or-no-p 'y-or-n-p)

  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  (defun change-window-divider ()
    "Change the window divider to a Unicode vertical pipe instead of the ASCII one."
    (unless (display-graphic-p (selected-frame))
      (let ((display-table (or buffer-display-table standard-display-table (make-display-table))))
        (set-display-table-slot display-table 5 ?│)
        (set-window-display-table (selected-window) display-table))))
  (add-hook 'window-configuration-change-hook 'change-window-divider)

  (when macOS-p
    (setq ns-use-native-fullscreen t))

  (setq-default window-combination-resize t)

  ;; Disable right-to-left redisplay
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)
  (setq bidi-inhibit-bpa t)

  ;; Disable syntax highlighting during typing
  (setq redisplay-skip-fontification-on-input t)

  ;; Don't render cursors in non-focused windows
  (setq-default cursor-in-non-selected-windows nil)

  (use-package simple
    :straight (:type built-in)
    :custom
    ;; Save the existing clipboard content before overwriting
    (save-interprogram-paste-before-kill t)
    ;; De-duplicate the kill ring
    (kill-do-not-save-duplicates t)
    ;; Let mark popping be repeatable
    (set-mark-command-repeat-pop t)
    ;; I KNOW
    (suggest-key-bindings nil)
    (column-number-mode t)
    (global-visual-line-mode t)
    :config
    (add-hook 'after-save-hook
              #'executable-make-buffer-file-executable-if-script-p))

  (use-package ffap
    :straight (:type built-in)
    :defer t
    :custom
    (ffap-machine-p-known 'reject)))

(use-package orderless
  :custom
  ;; (orderless-style-dispatchers '(first-initialism flex-if-twiddle
  ;;                                                 without-if-bang))
  (orderless-matching-styles '(orderless-regexp))
  (orderless-component-separator #'orderless-escapable-split))

;; Marginalia config ================================
;; ==================================================

(use-package marginalia
  :bind (("M-A" . marginalia-cycle)
         :map minibuffer-local-map
         ("M-A" . marginalia-cycle))
  :init
  (marginalia-mode))

;; Consult config ===================================
;; ==================================================

(use-package consult
  ;; C-c bindings in `mode-specific-map'
  :bind (("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command) ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer) ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame) ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab) ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)         ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer) ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store) ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop) ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g r" . consult-grep-match)
         ("M-g f" . consult-flymake) ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)   ;; orig. goto-line
         ("M-g M-g" . consult-goto-line) ;; orig. goto-line
         ("M-g o" . consult-outline) ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find) ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history) ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history) ;; orig. isearch-edit-string
         ("M-s l" . consult-line) ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi) ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history) ;; orig. next-matching-history-element
         ("M-r" . consult-history))
  :hook
  (completion-list-mode . consult-preview-at-point-mode)
  :init
  ;; Prepare Projectile to use in :custom
  (autoload 'projectile-project-root "projectile")
  (advice-add #'register-preview :override #'consult-register-window)
  :custom
  (consult-project-function (lambda (_) (projectile-project-root)))
  (consult-narrow-key "<")
  (consult-async-input-debounce 0.05)
  (consult-async-input-throttle 0.1)
  (consult-async-refresh-delay 0.05)
  :config
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file :preview-key '(:debounce 0.4 any)
   consult-recent-file :preview-key "M-.")
  (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help))

(use-package consult-dir
  :defer t
  :custom
  (consult-dir-project-list-function #'consult-dir-projectile-dirs))

(use-package register
  :straight nil
  :custom
  (register-preview-delay 0.5)
  (register-preview-function #'consult-register-format))

(use-package xref
  :defer t
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref))

;; iedit config =====================================
;; ==================================================

(use-package iedit
  :commands (iedit-mode)
  :general
  (agnostic-key
    "C-;"  'iedit-mode))

;; transpose-frame config ===========================
;; ==================================================

(use-package transpose-frame
  :commands (transpose-frame))

;; rainbow delimiters config ========================
;; ==================================================

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;; Undo config ======================================
;; ==================================================

(use-package vundo :defer t)

(use-package undo-fu :defer t)

;; winum configs ===================================
;; =================================================

(use-package winum
  :hook (after-init . winum-mode)
  :custom
  (winum-auto-setup-mode-line t))

;; Window and Frame ================================
;; =================================================

(use-package window
  :straight (:type built-in)
  :custom
  (display-buffer-alist '(("\\*compilation\\*" display-buffer-reuse-window
                           (reusable-frames . t)))))

;; LaTeX config =====================================
;; ==================================================

(use-package tex
  ;; :mode "\\.tex\\'"
  :straight auctex
  :defer t
  :config
  (define-key TeX-mode-map (kbd "s-\\") #'TeX-previous-error)
  (define-key TeX-mode-map (kbd "s-/") #'TeX-next-error)
  ;; to have the buffer refresh after compilation
  (add-hook 'TeX-after-compilation-finished-functions #'TeX-revert-document-buffer))

(use-package auctex-lua :after tex)
(use-package citar :defer t)

;; clipetty config ==================================
;; ==================================================

(use-package clipetty
  :hook (after-init . global-clipetty-mode))

;; dired configs ====================================
;; ==================================================

(use-package dired
  :straight nil
  :defer t
  :custom
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  :config
  ;; Fix for dired in TRAMP environment
  (setq dired-kill-when-opening-new-dired-buffer t)

  (when macOS-p
    (setq insert-directory-program "gls"
          dired-use-ls-dired t)
    (setq dired-listing-switches "-al --group-directories-first"))

  (add-hook 'dired-mode-hook
            (lambda ()
              (when (file-remote-p dired-directory)
                (setq-local dired-actual-switches "-alhB"))))

  (add-hook 'dired-mode-hook
            (lambda ()
              (evil-define-key 'normal dired-mode-map (kbd "SPC") nil))))

(use-package diredfl
  :after (dired)
  :hook (dired-mode . diredfl-global-mode))

(use-package dirvish
  :after dired)

;; Project config ===================================
;; ==================================================

(use-package project
  :straight (:type built-in)
  :defer t
  :config
  ;; Stolen from
  ;; https://michael.stapelberg.ch/posts/2021-04-02-emacs-project-override/
  ;; Returns the parent directory containing a .project.el file, if
  ;; any, to override the standard project.el detection logic when
  ;; needed.
  (defun elispm/project-override (dir)
    (let ((override (locate-dominating-file dir ".project.el")))
      (if override
          (cons 'vc override))          ; TODO why the hell does it
                                        ; stop working when it's
                                        ; refactored with `when`???
      nil))
  (add-hook 'project-find-functions #'elispm/project-override)

  :general
  (global-leader
    "P"    (which-key-prefix "project")
    "P!"   'project-shell-command
    "P&"   'project-async-shell-command
    "P%"   'project-query-replace-regexp
    "Pa"   'project-remember-project
    "PA"   'project-remember-project-under
    "Pb"   'project-switch-to-buffer
    "Pc"   'project-compile
    "PC"   'project-recompile
    "Pd"   'project-forget-project
    "PD"   'project-forget-zombie-projects
    "Pu"   'project-any-command
    "PD"   'project-dired
    "Pe"   'project-customize-dirlocals
    "Pf"   'project-find-file
    "PF"   'project-or-external-find-file
    "Pg"   'project-find-regexp
    "PG"   'project-or-external-find-regexp
    "Pk"   'project-kill-buffers
    "Pp"   'project-switch-project
    "Ps"   'project-save-some-buffers
    "Pv"   'project-vs-dir))

;; Projectile config ================================
;; ==================================================

(use-package projectile
  :defer t
  :custom
  (savehist-additional-variables '(mark-ring
                                   global-mark-ring
                                   search-ring
                                   regexp-search-ring
                                   extended-command-history
                                   kill-ring))
  :general
  (global-leader
    "p"    (which-key-prefix "projectile")
    "p!"   'projectile-run-shell-command-in-root
    "p%"   'projectile-replace-regexp
    "p&"   'projectile-run-async-shell-command-in-root
    "p$"   'projectile-run-vterm-other-window
    "p/"   'projectile-ripgrep
    "pB"   'projectile-ibuffer
    "pd"   'projectile-dired
    "px"   'projectile-remove-current-project-from-known-projects
    "pF"   'projectile-find-file-dwim
    "pa"   'projectile-add-known-project
    "pb"   'projectile-switch-to-buffer
    "pc"   'projectile-compile-project
    "pd"   'projectile-remove-known-project
    "pe"   'projectile-edit-dir-locals
    "pf"   'projectile-find-file
    "pg"   'projectile-vc
    "pk"   'projectile-kill-buffers
    "pp"   'projectile-switch-project
    "pR"   'projectile-replace-regexp
    "pr"   'projectile-run-project
    "ps"   'projectile-save-project-buffers
    "pv"   'projectile-run-vterm
    "pV"   'projectile-run-vterm-other-window))

;; xwidget config ===================================
;; ==================================================

(use-package xwidget
  :straight nil
  :when     macOS-p
  :commands xwidget-new-window
  :general-config
  (normal-mode-major-mode
    :major-modes '(xwidget-webkit-mode t)
    :keymaps     '(xwidget-webkit-mode-map)
    "f"   'xwwp-follow-link
    "L"   'xwidget-webkit-browse-url
    "s-c" 'xwidget-webkit-copy-selection-as-kill
    "q"   'kill-current-buffer
    "C"   'xwidget-webkit-clone-and-split-below
    "c"   'xwidget-webkit-clone-and-split-right)

  :config
  (setq xwidget-webkit-enable-plugins t)
  (setq browse-url-browser-function
        (lambda (url session)
          (if (or (string-match ".*youtube.com.*" url)
                  (string-match ".*youtu.be.*" url))
              (xwidget-webkit-browse-url url session)
            (eww-browse-url url))))

  (defun xwidget-webkit-find-file (file)
    (interactive "fFilename: ")
    (xwidget-webkit-new-session (w3m-expand-file-name-as-url file)))

  (defun xwidget-new-window ()
    (interactive)
    (let ((url (read-from-minibuffer "URL: " "https://")))
      (if (or (s-starts-with-p "https://https://" url)
              (s-starts-with-p "https://http://" url)
              (s-starts-with-p "http://http://" url)
              (s-starts-with-p "http://https://" url))
          (let ((trimmed (s-chop-prefixes '("https://" "http://") url)))
            (message (concat "opening " trimmed))
            (xwidget-webkit-new-session trimmed))
        (xwidget-webkit-new-session url))))

  (add-hook 'xwidget-webkit-mode-hook (lambda () (local-unset-key (kbd "<backspace>")))))

(use-package xwwp :after xwidget)

;; json config =====================================
;; =================================================

(use-package json-mode
  ;; :straight nil
  :mode "\\.json\\'"
  :hook ((json-mode json-ts-mode) . (lambda ()
                                      (setq indent-tabs-mode nil))))

(use-package jsonc-mode
  :straight nil
  :mode "\\.jsonc\\'"
  :hook (jsonc-mode . (lambda ()
                        (setq indent-tabs-mode nil))))

;; yaml config =====================================
;; =================================================

(use-package yaml-mode
  :mode ("\\.ya?ml\\'"
         "Procfile\\'"
         "\\.qlpack\\'"
         "\\.qls" ))

(use-package yaml-ts-mode
  :straight (:type built-in)
  :when treesit-grammars-p
  :hook (yaml-ts-mode . elispm/yaml-ts-indent-like-yaml-mode)
  :config
  (defun elispm/yaml-ts-indent-like-yaml-mode ()
    "Use `yaml-mode''s indentation, as `yaml-ts-mode' has none."
    (require 'yaml-mode)
    (setq-local indent-line-function #'yaml-indent-line)))

;; csv config ======================================
;; =================================================

(use-package csv-mode
  :mode (("\\.csv\\'" . csv-mode)
         ("\\.expected\\'" . csv-mode)
         ("\\.actual\\'" . csv-mode))
  :general-config
  (local-leader
    :major-modes '(csv-mode t)
    :keymaps     '(csv-mode-map)
    "s"  (which-key-prefix :sort)
    "sf" 'csv-sort-fields
    "sn" 'csv-sort-numeric-fields
    "so" 'csv-toggle-descending

    "y"  (which-key-prefix :yank)
    "yf" 'csv-yank-fields
    "yt" 'csv-yank-as-new-table

    "a"  'csv-align-fields
    "d"  'csv-kill-fields
    "h"  'csv-header-line
    "i"  'csv-toggle-invisibility
    "n"  'csv-forward-field
    "p"  'csv-backward-field
    "r"  'csv-reverse-region
    "t"  'csv-transpose
    "u"  'csv-unalign-fields))

(use-package rainbow-csv
  :straight (rainbow-csv :host github
                         :repo "emacs-vs/rainbow-csv")
  :hook ((csv-mode . rainbow-csv-mode)
         (tsv-mode . rainbow-csv-mode))
  :defer t)

;; kotlin config ===================================
;; =================================================

(use-package kotlin-mode
  :mode "\\.kt\\'"
  :config
  (defun run-kotlin ()
    (interactive)
    (comint-run "kotlin" '()))
  :general-config
  (local-leader
    :major-modes '(kotlin-mode t)
    :keymaps     '(kotlin-mode-map)
    "'" 'run-kotlin))

;; scala config ====================================
;; =================================================

(use-package scala-mode
  :mode ("\\.scala\\'" . scala-mode))

(use-package sbt-mode
  :commands sbt-start sbt-command
  :config
  ;; WORKAROUND: allows using SPACE when in the minibuffer
  (substitute-key-definition
   'minibuffer-complete-word
   'self-insert-command
   minibuffer-local-completion-map))

;; Magit config =====================================
;; ==================================================

(use-package magit
  :defer t
  :init
  (setq forge-add-default-bindings nil)
  :custom
  (magit-bury-buffer-function #'magit-restore-window-configuration)
  ;; TODO
  ;; (spacemacs|define-transient-state git-blame
  ;;       :title "Git Blame Transient State"
  ;;       :hint-is-doc t
  ;;       :dynamic-hint (/git-blame-ts-hint)
  ;;       :on-enter (let (golden-ratio-mode)
  ;;                   (unless (bound-and-true-p magit-blame-mode)
  ;;                     (call-interactively 'magit-blame-addition)))
  ;;       :bindings
  ;;       ("?" /git-blame-ts-toggle-hint)
  ;;       ;; chunks
  ;;       ("p" magit-blame-previous-chunk)
  ;;       ("P" magit-blame-previous-chunk-same-commit)
  ;;       ("n" magit-blame-next-chunk)
  ;;       ("N" magit-blame-next-chunk-same-commit)
  ;;       ("RET" magit-show-commit)
  ;;       ;; commits
  ;;       ("b" magit-blame-addition)
  ;;       ("r" magit-blame-removal)
  ;;       ("f" magit-blame-reverse)
  ;;       ("e" magit-blame-echo)
  ;;       ;; q closes any open blame buffers, one at a time,
  ;;       ;; closing the last blame buffer disables magit-blame-mode,
  ;;       ;; pressing q in this state closes the git blame TS
  ;;       ("q" magit-blame-quit :exit (not (bound-and-true-p magit-blame-mode)))
  ;;       ;; other
  ;;       ("c" magit-blame-cycle-style)
  ;;       ("Y" magit-blame-copy-hash)
  ;;       ("B" magit-blame :exit t)
  ;;       ("Q" nil :exit t))
  :general
  (global-leader
    "g"   (which-key-prefix :git)
    "gb"  'magit-blame

    "gf"  (which-key-prefix :file)
    "gff" 'magit-find-file
    "gfl" 'magit-log-buffer-file
    "gfd" 'magit-diff-dwim
    "gfm" 'magit-file-dispatch
    "gfi" 'gitignore-templates-new-file

    "gi"  'magit-init
    "gl"  'magit-list-repositories
    "gm"  'magit-dispatch
    "gs"  'magit-status
    "gu"  'magit-unstage-file
    "gs"  'magit
    "ga"  'magit-file-stage
    "gc"  'magit-commit-create
    "gC"  'magit-clone
    "gp"  'magit-push
    "gd"  'magit-diff-dwim
    "gP"  'magit-pull

    "gl"  (which-key-prefix :links)
    "glc" 'git-link-commit-copy-url-only
    "glC" 'git-link-commit
    "gll" 'git-link-copy-url-only
    "glL" 'git-link
    "glp" 'git-permalink-copy-url-only
    "glP" 'git-permalink

    "gh"  (which-key-prefix :smeargle)
    "ght" 'smeargle
    "ghc" 'smeargle-clear
    "ghh" 'smeargle-commits)
  :config
  (setq magit-completing-read-function 'magit-builtin-completing-read
        magit-revision-show-gravatars  '("^Author:     " . "^Commit:     "))
  (require 'git-rebase)
  (add-hook 'magit-mode-hook
            (lambda ()
              (evil-define-key 'normal
                magit-mode-map (kbd "SPC") nil)))
  (when macOS-p
    (setq magit-process-connection-type nil))

  ;; Adapted from https://github.com/magit/magit/issues/4462#issuecomment-893481200
  ;; TODO: Neither of these work (the original issue is old).

  (defun elispm/magit-write-patch (write-function &optional arg)
    "Write patch of current diff to a temp buffer, then run
WRITE-FUNCTION. This is useful as a backend abstraction for
`elispm/magit-write-patch-to-buffer' and
`elispm/magit-copy-patch-kill-ring'."
    (interactive)
    (require 'magit-mode)
    (require 'magit-diff)
    (unless (derived-mode-p 'magit-diff-mode)
      (user-error "Only diff buffers can be saved as patches"))
    (let ((rev     magit-buffer-diff-range-oids)
          (typearg magit-buffer-typearg)
          (args    magit-buffer-diff-args)
          (files   magit-buffer-diff-files))
      (cond ((eq magit-patch-save-arguments 'buffer)
             (when arg
               (setq args nil)))
            ((eq (car-safe magit-patch-save-arguments) 'exclude)
             (unless arg
               (setq args (-difference args (cdr magit-patch-save-arguments)))))
            ((not arg)
             (setq args magit-patch-save-arguments)))
      (with-temp-buffer
        (magit-git-insert "diff" rev "-p" typearg args "--" files)
        (funcall write-function)))
    (magit-refresh))

  (defun elispm/magit-write-patch-to-buffer (buffer)
    "Write patch format of current diff into chosen buffer. Finishes with
chosen buffer displayed. Uses `magit-patch-save-arguments' internally, so inherits
its settings."
    (interactive (list (completing-read (format-prompt "Dump/append patch to buffer" "*patch*")
                                        #'internal-complete-buffer
                                        nil nil nil nil "*patch*")))
    (elispm/magit-write-patch '(lambda ()
                                 (append-to-buffer buffer (point-min) (point-max))
                                 (pop-to-buffer buffer)
                                 (diff-mode))))

  (defun elispm/magit-copy-patch-kill-ring ()
    "Copy patch format of current diff into kill ring.

Uses `magit-patch-save-arguments' internally, so inherit its settings."
    (interactive)
    (elispm/magit-write-patch '(lambda () (kill-region (point-min) (point-max)))))

  (transient-insert-suffix
    'magit-patch "r" '("b" "Save diff as patch to buffer" elispm/magit-write-patch-to-buffer))
  (transient-insert-suffix
    'magit-patch "r" '("w" "Copy diff as patch to kill-ring" elispm/magit-copy-patch-kill-ring)))

(use-package magit-section
  :defer t
  :general-config
  (insert-mode-major-mode
    :major-modes '(magit-section-mode t)
    :keymaps     '(magit-section-mode-map)
    "M-1"        'winum-select-window-1
    "M-2"        'winum-select-window-2
    "M-3"        'winum-select-window-3
    "M-4"        'winum-select-window-4
    "M-5"        'winum-select-window-5
    "M-6"        'winum-select-window-6
    "M-7"        'winum-select-window-7
    "M-8"        'winum-select-window-8
    "M-9"        'winum-select-window-9))

(use-package magit-blame
  :straight nil
  :defer t
  :general-config
  (insert-mode-major-mode
    :major-modes '(magit-blame-read-only-mode t)
    :keymaps     '(magit-blame-read-only-mode-map)
    "RET"        'magit-show-commit))

(use-package magit-repos
  :straight nil
  :defer t
  :general-config
  (insert-mode-major-mode
    :major-modes '(magit-repolist-mode t)
    :keymaps     '(magit-repolist-mode-map)
    "gr"         'magit-list-repositories
    "RET"        'magit-repolist-status))

(use-package magit-log
  :straight nil
  :defer t
  :general-config
  (local-leader
    :major-modes '(magit-log-select-mode t)
    :keymaps     '(magit-log-select-mode-map)
    ","          'magit-log-select-pick
    "a"          'magit-log-select-quit
    "c"          'magit-log-select-pick
    "k"          'magit-log-select-quit))

(use-package with-editor
  :straight nil
  :defer t
  :config
  (add-hook 'with-editor-mode-hook 'evil-normalize-keymaps)
  :general-config
  (local-leader
    :major-modes '(with-editor-mode t)
    :keymaps     '(with-editor-mode-map)
    ","          'with-editor-finish
    "a"          'with-editor-cancel
    "c"          'with-editor-finish
    "k"          'with-editor-cancel))

(use-package magit-ediff
  :straight nil
  :after magit)

(use-package magit-git
  :straight nil
  :after    magit)

(use-package magit-lfs
  :after magit)

(use-package git-link
  :after magit
  ;; :defer t
  :config
  (defun git-permalink ()
    "Allow the user to get a permalink via git-link in a git-timemachine buffer."
    (interactive)
    (let ((git-link-use-commit t))
      (call-interactively 'git-link-commit)))

  (defun git-permalink-copy-url-only ()
    "Allow the user to get a permalink via git-link in a git-timemachine buffer."
    (interactive)
    (let (git-link-open-in-browser
          (git-link-use-commit t))
      (call-interactively 'git-link-commit)))

  (defun git-link-copy-url-only ()
    "Only copy the generated link to the kill ring."
    (interactive)
    (let (git-link-open-in-browser)
      (call-interactively 'git-link)))

  (defun git-link-commit-copy-url-only ()
    "Only copy the generated link to the kill ring."
    (interactive)
    (let (git-link-open-in-browser)
      (call-interactively 'git-link-commit)))

  ;; default is to open the generated link
  (setq git-link-open-in-browser t))

;; TODO
;; (use-package git-timemachine
;;   :defer t
;;   :commands time-machine-transient-state/body
;;   :init
;;   (set-leader-keys
;;    "gt" 'time-machine-transient-state/body)
;;   :config
;;   (spacemacs|define-transient-state time-machine
;;            :title "Git Timemachine Transient State"
;;            :doc "
;;   [_p_/_N_] previous [_n_] next [_c_] current [_g_] goto nth rev [_Y_] copy hash [_q_] quit"
;;            :on-enter (let (golden-ratio-mode)
;;            (unless (bound-and-true-p git-timemachine-mode)
;;              (call-interactively 'git-timemachine)))
;;            :on-exit (when (bound-and-true-p git-timemachine-mode)
;;                 (git-timemachine-quit))
;;            :foreign-keys run
;;            :bindings
;;            ("c" git-timemachine-show-current-revision)
;;            ("g" git-timemachine-show-nth-revision)
;;            ("p" git-timemachine-show-previous-revision)
;;            ("n" git-timemachine-show-next-revision)
;;            ("N" git-timemachine-show-previous-revision)
;;            ("Y" git-timemachine-kill-revision)
;;            ("q" nil :exit t)))

(use-package git-modes
  :commands (gitattributes-mode
             gitconfig-mode
             gitignore-mode)
  :mode (("/\\.gitignore\\'" . gitignore-mode)
         ("/info/exclude\\'" . gitignore-mode)
         ("/git/ignore\\'" . gitignore-mode)
         ("/.gitignore_global\\'" . gitignore-mode)  ; jc-dotfiles

         ("/\\.gitconfig\\'" . gitconfig-mode)
         ("/\\.git/config\\'" . gitconfig-mode)
         ("/modules/.*/config\\'" . gitconfig-mode)
         ("/git/config\\'" . gitconfig-mode)
         ("/\\.gitmodules\\'" . gitconfig-mode)
         ("/etc/gitconfig\\'" . gitconfig-mode)

         ("/\\.gitattributes\\'" . gitattributes-mode)
         ("/info/attributes\\'" . gitattributes-mode)
         ("/git/attributes\\'" . gitattributes-mode)))

(use-package gitignore-templates
  :defer t
  :general
  (local-leader
    :major-modes '(gitignore-mode t)
    :keymaps     '(gitignore-mode-map)
    "i"          'gitignore-templates-insert))

(use-package magit-delta
  :hook (magit-mode . magit-delta-mode))

(use-package magit-gitflow
  :hook (magit-mode . magit-gitflow-mode)
  :config
  (setq magit-gitflow-popup-key "%")

  :general-config
  (normal-mode-major-mode
    :major-modes '(magit-mode t)
    :keymaps     '(magit-mode-map)
    "%"          'magit-gitflow-popup)

  (insert-mode-major-mode
    :major-modes '(magit-mode t)
    :keymaps     '(magit-mode-map)
    "%"          'magit-gitflow-popup))

(use-package magit-section
  :defer t)

(use-package orgit
  :defer t)

(use-package orgit-forge
  :after (magit forge)
  :defer t)

(use-package smeargle
  :defer t
  :config
  (let ((descr '(("smeargle"         . "highlight by last update time")
                 ("smeargle-commits" . "highlight by age of changes")
                 ("smeargle-clear"   . "clear"))))
    (dolist (nd descr)
      (push (cons (cons nil (concat "\\`" (car nd) "\\'"))
                  (cons nil (cdr nd)))
            which-key-replacement-alist))))

(use-package forge
  :after magit
  :general-config
  (local-leader
    :major-modes '(forge-topic-mode t)
    :keymaps     '(forge-topic-mode-map)
    "a"          'forge-edit-topic-assignees
    "c"          'forge-create-post
    "C"          'forge-checkout-pullreq
    "b"          'forge-browse-topic
    "d"          'forge-delete-comment
    "e"          'forge-edit-post
    "m"          'forge-edit-topic-marks
    "M"          'forge-create-mark
    "n"          'forge-edit-topic-note
    "r"          'forge-edit-topic-review-requests
    "s"          'forge-edit-topic-state
    "t"          'forge-edit-topic-title
    "u"          'forge-copy-url-at-point-as-kill)

  (local-leader
    :major-modes '(forge-post-mode t)
    :keymaps     '(forge-post-mode-map)
    ","          'forge-post-submit
    "c"          'forge-post-submit
    "k"          'forge-post-cancel
    "a"          'forge-post-cancel))

(use-package gh-notify
  :defer t
  :general-config
  (normal-mode-major-mode               ; TODO: complete this
    :major-modes '(gh-notify-mode t)
    :keymaps     '(gh-notify-mode-map)
    "RET"        'gh-notify-visit-notification
    "m"          'gh-notify-mark-notification
    "*"          'gh-notify-mark-all-notifications
    "u"          'gh-notify-unmark-notification
    "U"          'gh-notify-unmark-all-notifications
    "d"          'gh-notify-marked-notifications-set-done
    "t"          'gh-notify-marked-notifications-set-unread
    "p"          'gh-notify-marked-notifications-set-pending
    "q"          'magit-bury-or-kill-buffer
    "gr"         'gh-notify-forge-refresh
    "y"          'gh-notify-copy-url))

;; diff-hl config ===================================
;; ==================================================

(defun elispm/diff-hl-maybe-enable ()
  (when-let* ((path (if (derived-mode-p 'dired-mode)
                        default-directory
                      (and buffer-file-name
                           (file-name-directory buffer-file-name))))
              (_ (locate-dominating-file path ".git")))
    (if (derived-mode-p 'dired-mode)
        (diff-hl-dired-mode 1)
      (diff-hl-mode 1))))

(use-package diff-hl
  :hook (((prog-mode dired-mode) . elispm/diff-hl-maybe-enable)
         (dired-mode . diff-hl-dired-mode-unless-remote)
         (magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))

  :custom
  (diff-hl-update-async t)
  (diff-hl-show-staged-changes nil)
  (diff-hl-global-modes '(not pdf-view-mode doc-view-mode image-mode))

  :general-config
  (local-leader
    :predicate 'diff-hl-mode
    "v"   (which-key-prefix :diff-hl)
    "vj"  'diff-hl-next-hunk
    "vk"  'diff-hl-previous-hunk
    "vJ"  'diff-hl-show-hunk-next
    "vK"  'diff-hl-show-hunk-previous

    "vn"  'diff-hl-next-hunk
    "vp"  'diff-hl-previous-hunk
    "vN"  'diff-hl-show-hunk-next
    "vP"  'diff-hl-show-hunk-previous

    "va"  'diff-hl-stage-current-hunk
    "vs"  'diff-hl-stage-current-hunk
    "vS"  'diff-hl-stage-some
    "vr"  'diff-hl-revert-hunk
    "vm"  'diff-hl-mark-hunk
    "v."  'diff-hl-show-hunk)

  :config
  (setq diff-hl-flydiff-mode t)

  ;; `vc-do-command' rewrites file arguments relative to `default-directory'.
  ;; Since ~/.emacs.d is a symlink, git resolves the resulting "../../.."
  ;; patch path from the physical directory and can't find it. Pass the
  ;; patch as a flag instead so it stays absolute.
  (define-advice diff-hl-stage-diff (:override (orig-buffer) absolute-patch)
    (let ((patchfile (make-nearby-temp-file "diff-hl-stage-patch"))
          success)
      (write-region (point-min) (point-max) patchfile nil 'silent)
      (unwind-protect
          (with-current-buffer orig-buffer
            (with-output-to-string
              (vc-git-command standard-output 0 nil
                              "apply" "--cached" (file-local-name patchfile))
              (setq success t)))
        (delete-file patchfile))
      success)))

;; Smerge Config ====================================
;; ==================================================

(use-package smerge                     ; TODO
  :straight (:type built-in)
  :defer t)

;; format-all =======================================
;; ==================================================

(use-package format-all
  :commands (format-all-buffer)
  :general
  (agnostic-key
    "C-M-=" 'format-all-buffer))

;; Newcomment =======================================
;; ==================================================

(use-package newcomment
  :straight (:type built-in)
  :general-config
  (agnostic-key "M-;" 'comment-dwim))

;; save-place configs ===============================
;; ==================================================

(use-package saveplace
  :hook (after-init . save-place-mode)
  :straight (:type built-in)
  :custom
  (save-place-file (concat user-emacs-directory "places"))
  :config
  (advice-add 'save-place-find-file-hook :after
              (lambda (&rest _)
                (when buffer-file-name (ignore-errors (recenter))))))

;; winner-mode configs ==============================
;; ==================================================

(use-package winner
  :hook (after-init . winner-mode))

;; isearch configs ==================================
;; ==================================================

(use-package isearch
  :straight (:type built-in)
  :general-config
  (agnostic-key
    "C-s" 'isearch-forward-regexp))

;; hippie-expand configs ============================
;; ==================================================

(use-package hippie-exp
  :straight (:type built-in)
  :custom
  (hippie-expand-try-functions-list
   '(try-expand-dabbrev
     try-expand-dabbrev-all-buffers
     try-expand-dabbrev-from-kill
     try-complete-lisp-symbol-partially
     try-complete-lisp-symbol))
  :general
  (agnostic-key
    "M-/" 'hippie-expand))

;; Uniquify configs =================================
;; ==================================================

(use-package uniquify
  :straight (:type built-in)
  :custom
  (uniquify-buffer-name-style 'post-forward-angle-brackets)
  ;; don't screw special buffers
  (uniquify-ignore-buffers-re "^\\*"))

;; Helpful & Help ===================================
;; ==================================================

(use-package help
  :straight (:type built-in)
  :custom
  (help-window-select t))

(use-package helpful
  :defer t)

;; Recentf ==========================================
;; ==================================================

(use-package recentf
  :straight (:type built-in)
  :hook (after-init . recentf-mode)
  :defer t
  :custom
  (recentf-keep '(file-remote-p file-readable-p))
  (recentf-save-file (concat user-emacs-directory ".recentf"))
  (recentf-max-saved-items 1000)
  (recentf-max-menu-items 40)
  (recentf-auto-cleanup 'never)
  :config
  (add-to-list 'recentf-exclude (recentf-expand-file-name package-user-dir))
  (add-to-list 'recentf-exclude "/private/var/folders/.*")
  (add-to-list 'recentf-exclude "/var/folders/.*")
  (add-to-list 'recentf-exclude "COMMIT_EDITMSG\\'")
  (add-to-list 'recentf-exclude "/tmp/.*")
  (add-to-list 'recentf-exclude "/.emacs.d/var/.*")
  (add-to-list 'recentf-exclude "~/Music/Music/")
  (when custom-file
    (add-to-list 'recentf-exclude (recentf-expand-file-name custom-file))))

(defun cleanup-emacs ()
  (interactive)
  (when (featurep 'helpful)
    (helpful-kill-buffers))
  (recentf-cleanup)
  (setq kill-ring nil)
  (garbage-collect)
  (message "no more garbage! yay!"))

;; Image-mode =======================================
;; ==================================================

(use-package image-mode
  :straight nil
  :defer t
  :custom
  (image-animate-loop t)
  :general-config
  (local-leader
    :major-modes '(image-mode t)
    :keymaps     '(image-mode-map)
    "h"          'image-backward-hscroll
    "j"          'image-next-line
    "k"          'image-previous-line
    "l"          'image-forward-hscroll

    "a"          (which-key-prefix "animate")
    "aa"         'image-toggle-animation
    "a+"         'image-increase-speed
    "a-"         'image-decrease-speed
    "ar"         'image-reset-speed

    "t"          (which-key-prefix "transform/resize")
    "t+"         'image-increase-size
    "t-"         'image-decrease-size
    "tf"         'image-mode-fit-frame
    "tr"         'image-transform-reset
    "th"         'image-transform-fit-to-height
    "tw"         'image-transform-fit-to-width
    "ts"         'image-transform-set-scale
    "tr"         'image-transform-rotation

    "g"          (which-key-prefix "goto file")
    "gn"         'image-next-file
    "gN"         'image-previous-file))

;; Ediff ============================================
;; ==================================================

(use-package ediff
  :defer t
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-merge-split-window-function 'split-window-horizontally)
  :config
  (require 'outline)
  ;; TODO make sure that ediff-cleanup-mess runs after a session
  (add-hook 'ediff-prepare-buffer-hook #'show-all)
  (add-hook 'ediff-quit-hook           #'winner-undo)
  (defun disable-y-or-n-p (orig-fun &rest args)
    "Pressing 'q' immediately closes ediff."
    (cl-letf (((symbol-function 'y-or-n-p) (cl-constantly t))) ; (lambda (prompt) t)
      (apply orig-fun args)))
  (advice-add 'ediff-quit :around #'disable-y-or-n-p))

(use-package diff
  :defer t
  :general-config
  (local-leader
    :major-modes '(diff-mode t)
    :keymaps     '(diff-mode-map)
    "a"          'diff-apply-hunk
    "d"          'diff-hunk-kill
    "D"          'diff-file-kill
    "e"          'diff-ediff-patch
    "g"          'diff-goto-source
    "j"          'diff-hunk-next
    "J"          'diff-file-next
    "k"          'diff-hunk-prev
    "K"          'diff-file-prev
    "r"          'spacemacs/diff-mode-revert-hunk
    "s"          'diff-split-hunk
    "u"          'diff-undo
    "q"          'quit-window

    "f"          (which-key-prefix "format")
    "fc"         'diff-unified->context
    "fr"         'diff-reverse-direction
    "fu"         'diff-context->unified))

;; Ibuffer ==========================================
;; ==================================================

(use-package ibuffer
  :straight nil
  :defer t
  :config
  (add-hook 'ibuffer-mode-hook #'ibuffer-set-filter-groups-by-mode))

;; Minions config ===================================
;; ==================================================

(use-package minions
  :hook
  (after-init . minions-mode)
  :custom
  (minions-hidden-modes t))

;; Visuals ==========================================
;; ==================================================

(use-package ultra-scroll
  :straight (ultra-scroll :host github
                          :repo "jdtsmith/ultra-scroll")
  :when GUI-p
  :hook (after-init . ultra-scroll-mode)
  :config
  (setq scroll-conservatively 101
        scroll-margin 0))

(use-package spacious-padding
  :straight (spacious-padding :host github
                              :repo "protesilaos/spacious-padding")
  :hook (after-init . spacious-padding-mode)
  :custom
  (spacious-padding-widths
   '(:internal-border-width 15
                            :header-line-width 4
                            :mode-line-width 6
                            :tab-width 4
                            :right-divider-width 30
                            :scroll-bar-width 8
                            :fringe-width 8))
  (spacious-padding-subtle-frame-lines t))

(use-package adaptive-wrap
  :config
  (define-globalized-minor-mode elispm/global-adaptive-wrap-prefix-mode adaptive-wrap-prefix-mode
    (lambda ()
      (unless (derived-mode-p 'osm-mode)
        (adaptive-wrap-prefix-mode 1))))
  (elispm/global-adaptive-wrap-prefix-mode 1))

(use-package xt-mouse
  :straight (:type built-in)
  :hook (after-init . xterm-mouse-mode))

(use-package tab-bar
  :straight (:type built-in)
  :hook ((after-init . tab-bar-mode)
         (after-init . tab-bar-history-mode))
  :custom
  (tab-bar-position t) ; place the tab-bar below the tool bar
  (tab-bar-auto-width nil)
  :config
  (defun disable-tab-bar-if-unnecessary (_)
    "Hide the tab bar if there is only one tab left."
    (when (= (length (tab-bar-tabs)) 1)
      (tab-bar-mode -1)))

  (advice-add 'tab-close :after #'disable-tab-bar-if-unnecessary)

  (defun tab-move-previous ()
    (interactive)
    (tab-move -1))

  :general-config
  (agnostic-key
    "C-H-<up>"   'tab-move-previous
    "C-H-<down>" 'tab-move
    "s-{"        'tab-previous
    "s-}"        'tab-next
    "s-["        'tab-previous
    "s-]"        'tab-next
    "s-."        'tab-new
    "s-,"        'tab-close))

(use-package frame
  :straight (:type built-in)
  :custom
  (blink-cursor-mode nil))

;; Other platforms get their font from default-frame-alist in early-init.el.
(use-package faces
  :straight nil
  :when chromeOS-p
  :config
  (set-face-attribute 'default nil
                      :height 140)
  (set-fontset-font t 'hangul
                    (font-spec :name "NanumGothic")))

(use-package modus-themes
  :defer t
  :custom
  (modus-themes-italic-constructs t)
  (modus-themes-bold-constructs nil))

(use-package tron-legacy-theme
  :straight
  (tron-legacy-theme :type git
                     :host github
                     :repo "ianyepan/tron-legacy-emacs-theme"
                     :branch "master"
                     :fork (:host github
                                  :repo "jeongsoolee09/tron-legacy-emacs-theme"
                                  :branch "master"))
  :defer t)

(use-package batppuccin
  :custom
  (batppuccin-flat-mode-line t)
  (batppuccin-scale-headings nil)
  :config
  (when android-p
    (load-theme 'batppuccin-mocha t)))

(use-package auto-dark
  :when (not (or chromeOS-p android-p))
  :hook ((after-init           . auto-dark-mode)
         (auto-dark-dark-mode  . elispm/pdf-enable-midnight-mode)
         (auto-dark-light-mode . elispm/pdf-disable-midnight-mode))
  :custom
  (custom-safe-themes t)
  (auto-dark-themes '((tron-legacy) (batppuccin-latte)))
  (auto-dark-allow-osascript t)
  (auto-dark-allow-powershell nil)
  :config
  (when (fboundp 'mac-application-state)
    (defun elispm/auto-dark-mac-appearance ()
      "Read the macOS appearance directly; AppleScript takes ~100-350ms."
      (if (string-match-p
           "Dark" (or (plist-get (mac-application-state) :appearance) ""))
          'dark
        'light))
    (advice-add 'auto-dark--current-mode-applescript
                :override #'elispm/auto-dark-mac-appearance)))

(defun elispm/pdf-enable-midnight-mode ()
  "Enable midnight mode in all open PDF buffers."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'pdf-view-mode)
        (pdf-view-midnight-minor-mode 1)))))

(defun elispm/pdf-disable-midnight-mode ()
  "Disable midnight mode in all open PDF buffers."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'pdf-view-mode)
        (pdf-view-midnight-minor-mode -1)))))

(use-package writeroom-mode
  :custom
  (writeroom-mode-line t)
  (writeroom-fringes-outside-margins nil)
  :defer t)                             ; TODO

(use-package olivetti
  :defer t)                             ; TODO

(use-package hide-mode-line
  :defer t)

;; Copied from https://karthinks.com/software/more-less-emacs/

(defvar-local hide-cursor--original nil)

(define-minor-mode hide-cursor-mode
  "Hide or show the cursor.

When the cursor is hidden `scroll-lock-mode' is enabled, so that
the buffer works like a pager."
  :global nil
  :lighter "H"
  (if hide-cursor-mode
      (progn
        (scroll-lock-mode 1)
        (setq-local hide-cursor--original
                    cursor-type)
        (setq-local cursor-type nil))
    (scroll-lock-mode -1)
    (setq-local cursor-type (or hide-cursor--original
                                t))))

(use-package ansi-color
  :straight (:type built-in)
  :hook (compilation-filter . ansi-color-compilation-filter))

;; hl-todo config ==================================
;; =================================================

(use-package hl-todo
  :hook (after-init . global-hl-todo-mode)
  :custom
  (hl-todo-keyword-faces
   '(("HOLD"          . "#d0bf8f")
     ("TODO"          . "#cc9393")
     ("NEXT"          . "#dca3a3")
     ("THEM"          . "#dc8cc3")
     ("WORKING"       . "#7cb8bb")
     ("PROG"          . "#7cb8bb")
     ("OKAY"          . "#7cb8bb")
     ("DONT"          . "#5f7f5f")
     ("FAIL"          . "#8c5353")
     ("DONE"          . "#afd8af")
     ("NOTE"          . "#d0bf8f")
     ("KLUDGE"        . "#d0bf8f")
     ("HACK"          . "#d0bf8f")
     ("TEMP"          . "#d0bf8f")
     ("FIXME"         . "#cc9393")
     ("UNSURE"        . "#cc9393")
     ("WORKAROUND"    . "#d0bf8f"))))

;; line numbers ====================================
;; =================================================

(use-package display-line-numbers
  :straight nil
  :defer t
  :config
  (let ((hooks '(doc-view-mode-hook
                 pdf-view-mode-hook
                 w3m-mode-hook
                 eww-mode-hook
                 inferior-hy-mode-hook
                 inferior-python-mode-hook
                 vterm-mode-hook)))
    (dolist (hook hooks)
      (add-hook hook
                (lambda ()
                  (display-line-numbers-mode -1))))))

;; Eshell config ====================================
;; ==================================================

(use-package eshell
  :straight (:type built-in)
  :defer t)

;; vterm config =====================================
;; ==================================================

(use-package vterm
  :defer t)

(use-package multi-vterm
  :after (vterm)
  :config
  (add-hook 'vterm-mode-hook
            (lambda ()
              (setq-local evil-insert-state-cursor 'box)
              (evil-insert-state)))

  (define-key vterm-mode-map (kbd "<return>") #'vterm-send-return)

  (setq vterm-keymap-exceptions nil)

  :general-config
  (insert-mode-major-mode
    :major-modes '(vterm-mode vterm-copy-mode t)
    :keymaps     '(vterm-mode-map vterm-copy-mode-map)
    "C-e"   'vterm--self-insert
    "C-f"   'vterm--self-insert
    "C-a"   'vterm--self-insert
    "C-v"   'vterm--self-insert
    "C-b"   'vterm--self-insert
    "C-w"   'vterm--self-insert
    "C-u"   'vterm--self-insert
    "C-d"   'vterm--self-insert
    "C-n"   'vterm--self-insert
    "C-m"   'vterm--self-insert
    "C-p"   'vterm--self-insert
    "C-j"   'vterm--self-insert
    "C-k"   'vterm--self-insert
    "C-r"   'vterm--self-insert
    "C-t"   'vterm--self-insert
    "C-h"   'vterm-send-backspace
    "C-g"   'vterm--self-insert
    "C-c"   'vterm--self-insert
    "C-SPC" 'vterm--self-insert
    "C-d"   'vterm--self-insert)

  (local-leader
    :major-modes '(vterm-mode vterm-copy-mode t)
    :keymaps     '(vterm-mode-map vterm-copy-mode-map)
    "c" 'multi-vterm
    "n" 'multi-vterm-next
    "p" 'multi-vterm-prev)

  (normal-mode-major-mode
    :major-modes '(vterm-mode vterm-copy-mode t)
    :keymaps     '(vterm-mode-map vterm-copy-mode-map)
    "i"   'evil-insert-resume
    "o"   'evil-insert-resume
    "RET" 'evil-insert-resume))

;; Ghostel config ===================================
;; ==================================================

(use-package ghostel
  :when (not android-p)
  :defer t
  :config
  ;; TODO Handle special cases like <escape>
  (defmacro elispm/ghostel-send-C- (char)
    (let ((function-name (intern (concat "elispm/ghostel-send-C-" (symbol-name char)))))
      `(defun ,function-name ()
         (interactive)
         (ghostel-send-key ,char "ctrl"))))

  (defun elispm/ghostel-send-C-d ()
    (interactive)
    (ghostel-send-key "d" "ctrl"))

  (defun elispm/ghostel-send-C-escape ()
    (interactive)
    (ghostel-send-key "escape" "ctrl"))

  (defun elispm/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))

  :general-config
  (insert-mode-major-mode
    ;; Default input mode (semi-char mode).
    :major-modes '(ghostel-semi-char-mode t)
    :keymaps     '(ghostel-semi-char-mode-map)
    "C-s"        'consult-line
    "C-k"        'elispm/ghostel-send-C-k-and-kill
    "C-p"        (elispm/ghostel-send-C- p)
    "C-n"        (elispm/ghostel-send-C- n)
    "C-u"        (elispm/ghostel-send-C- u)
    "C-<escape>" 'elispm/ghostel-send-C-escape))

;; Hooks ghostel into project.el as soon as project loads, without loading ghostel.
(use-package project
  :straight (:type built-in)
  :when (not android-p)
  :defer t
  :config
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  :general-config
  (agnostic-key
    :keymaps    '(project-prefix-map)
    "m"         'ghostel-project
    "M"         'ghostel-project-list-buffers))

;; World clock config ===============================
;; ==================================================

(use-package time
  :straight (:type built-in)
  :defer t
  :init
  (defvar elispm/world-clock-cities '(("America/New_York"    "New York")
                                      ("America/Phoenix"     "Phoenix")
                                      ("America/Los_Angeles" "Los Angeles")
                                      ("Europe/London"       "Oxford")
                                      ("Europe/Zurich"       "Zurich")
                                      ("Asia/Seoul"          "Seoul")
                                      ("Asia/Tokyo"          "Tokyo")))
  :custom
  (display-time-default-load-average nil)
  (display-time-load-average nil)
  (display-time-format "%b %d %l:%M %p")
  (display-time-world-time-format "%a %d %b %I:%M %p %Z")
  (world-clock-list t)
  (display-time-world-list elispm/world-clock-cities)
  (zoneinfo-style-world-list elispm/world-clock-cities)
  :config
  (display-time-mode 1)
  (setq global-mode-string (remove 'display-time-string global-mode-string))
  (setq mode-line-end-spaces
        (list (propertize " " 'display '(space :align-to (- right 15)))
              'display-time-string)))
;; Korean environment ===============================
;; ==================================================

(set-language-environment "Korean")
(prefer-coding-system 'utf-8)

;; Korean input method ==============================
;; ==================================================

(global-set-key (kbd "<f6>") 'toggle-korean-input-method)

(unbind-key (kbd "C-d"))
(unbind-key (kbd "C-d C-l"))
(global-set-key (kbd "C-d C-l") 'toggle-korean-input-method)

(defun set-input-method-to-korean ()
  (interactive)
  (set-input-method 'korean-hangul))

(global-set-key (kbd "C-d C-k") 'set-input-method-to-korean)

;; Japanese environment =============================
;; ==================================================

;; Rare CJK ideographs (Ext. A, Ext. B-F like 𤋱 or 𠮟) otherwise render as hex boxes.
(when macOS-p
  (set-fontset-font t '(#x3400 . #x4DBF) "Noto Sans CJK JP")
  (set-fontset-font t '(#x20000 . #x2FFFF) "Noto Sans CJK JP"))

(defun set-input-method-to-japanese ()
  (interactive)
  (set-input-method 'japanese-skk))

(global-set-key (kbd "C-d C-j") 'set-input-method-to-japanese)

(use-package ddskk
  :defer t
  :custom
  (skk-tut-file (concat (elispm/straight-get-repo-dir "ddskk") "/etc/SKK.tut"))
  (skk-large-jisyo "~/LambdaMachine/ExternalConfigs/SKKJisho/SKK-JISYO.L"))

;; Mode-agnostic keybindings ==========================
;; ====================================================

;; Emacs key remappings
(agnostic-key
  "C-x C-l" 'count-lines-page
  "C-x C-b" 'ibuffer)

(agnostic-key
  :major-modes '(eglot-mode t)
  :keymaps     '(eglot-mode-map)
  "C-="        'eglot-format-buffer)

(agnostic-key
  "s-<wheel-up>" 'text-scale-increase
  "s-<wheel-down>" 'text-scale-decrease)

;; s-shortcuts
(agnostic-key
  "s-1" 'winum-select-window-1
  "s-2" 'winum-select-window-2
  "s-3" 'winum-select-window-3
  "s-4" 'winum-select-window-4
  "s-5" 'winum-select-window-5
  "s-6" 'winum-select-window-6
  "s-7" 'winum-select-window-7
  "s-8" 'winum-select-window-8
  "s-9" 'winum-select-window-9
  "s-0" 'winum-select-window-0)

(agnostic-key
  "s-="   'text-scale-increase
  "s--"   'text-scale-decrease
  "s-0"   'text-scale-adjust		; meh
  "s-p"   'consult-buffer
  "s-P"   'execute-extended-command
  "s-o"   'find-file
  "s-f"   'ace-window
  "s-RET" 'toggle-frame-maximized
  "s-m"   'w3m-search
  "s-b"   'consult-buffer
  "s-e"   'eww
  "s-x"   'xwidget-new-window
  "s-;"   'evil-window-vsplit
  "s-'"   'evil-window-split
  "s-h"   'evil-window-left
  "s-j"   'evil-window-down
  "s-k"   'evil-window-up
  "s-l"   'evil-window-right
  "s-u"   'winner-undo
  "s-d"   'kill-current-buffer
  "s-D"   'kill-buffer-and-window
  "s-g"   'magit
  "s-r"   'winner-redo
  "s-t"   'tool-bar-mode
  "s-T"   'tab-bar-mode
  "s-i"   'comment-dwim
  "s-a"   'org-agenda
  "s-y"   'mu4e-update-mail-and-index
  "s-/"   'flymake-goto-next-error
  "s-\\"  'flymake-goto-prev-error
  "s-?"   'yas-next-field
  "s->"   'yas-prev-field)

(defun insert-pipe ()
  (interactive)
  (insert-char ?|))

(defun insert-ampersand ()
  (interactive)
  (insert-char ?&))

(defun youtube-viewer-start (with-screen)
  (interactive "P")
  (if (executable-find "youtube-viewer")
      (cond
       ((null with-screen) (progn
                             (message "Running with video.")
                             (comint-run "youtube-viewer" '())))
       ((equal with-screen '(4)) (progn
                                   (message "Running without video.")
                                   (comint-run "youtube-viewer" '("-n"))))
       ((equal with-screen '(16)) (progn
                                    (message "Running with video and without audio.")
                                    (comint-run "youtube-viewer" '("--append-arg='--no-audio'")))))
    (message "youtube-viewer not found")))

;; c-s-shortcuts
(agnostic-key
  "C-s-o" 'insert-pipe
  "C-s-a" 'insert-ampersand
  "C-s-c" 'world-clock
  "C-s-e" 'eshell
  "C-s-t" 'auto-dark-toggle-appearance
  "C-s-r" 'eradio-toggle
  "C-s-f" 'toggle-frame-fullscreen
  "C-s-s" 'ace-swap-window
  "C-s-g" 'ghostel
  "C-s-v" 'multi-vterm
  "C-s-u" 'emms-pause
  "C-s-," 'emms-seek-backward
  "C-s-." 'emms-seek-forward
  "C-s-b" 'ibuffer
  "C-s-9" 'emms-volume-lower
  "C-s-0" 'emms-volume-raise
  "C-s-=" 'balance-windows
  "C-s-x" 'delete-trailing-whitespace
  "C-s-y" 'youtube-viewer-start
  "C-s-;" 'flymake-goto-prev-error
  "C-s-'" 'flymake-goto-next-error
  "C-s-." 'hl-todo-occur
  "C-s-p" 'previous-buffer
  "C-s-n" 'next-buffer)

;; c-m-shortcuts
(agnostic-key
  "C-M-;" 'completion-at-point)

;; SPC-Leader bindings ==============================
;; ==================================================

(global-leader
  "SPC" '(execute-extended-command :which-key "M-x")
  "TAB" '(evil-switch-to-windows-last-buffer :which-key "Last Buffer")
  "!"   'async-shell-command
  "C-r" 'revert-buffer
  "u"   'universal-argument)

(global-leader
  "S"   (which-key-prefix :straight)
  "Sp"  (which-key-prefix :package)
  "Spu" 'straight-use-package
  "Spp" 'straight-pull-package
  "SpP" 'straight-pull-all
  "Spb" 'straight-rebuild-package
  "Spc" 'straight-remove-unused-repos
  "SpB" 'straight-rebuild-all
  "Spv" 'straight-visit-package
  "SpV" 'straight-visit-package-website

  "Sr"  (which-key-prefix :repositories)
  "Srp" 'straight-pull-recipe-repositories)

(global-leader
  "w"  (which-key-prefix :window)
  "wd" 'delete-window
  "wD" 'ace-delete-window
  "wh" 'evil-window-left
  "wj" 'evil-window-down
  "wk" 'evil-window-up
  "wl" 'evil-window-right
  "wL" 'evil-window-bottom-right
  "ws" 'evil-window-split
  "wv" 'evil-window-vsplit

  "wf" 'follow-mode
  "ww" 'other-window

  "wM" 'ace-swap-window
  "wS" 'ace-swap-window

  "wt" 'transpose-frame
  "wr" 'evil-window-rotate-downwards
  "wR" 'evil-window-rotate-upwards
  "wH" 'flop-frame
  "wJ" 'flip-frame
  "wK" 'flip-frame
  "wL" 'flop-frame

  "w=" 'balance-windows
  "wu" 'winner-undo
  "wU" 'winner-redo
  "w;" 'evil-window-vsplit
  "w'" 'evil-window-split
  "wx" 'kill-buffer-and-window

  ";"  'evil-window-vsplit
  ":"  'eval-expression
  "'"  'evil-window-split

  "1"  'winum-select-window-1
  "2"  'winum-select-window-2
  "3"  'winum-select-window-3
  "4"  'winum-select-window-4
  "5"  'winum-select-window-5
  "6"  'winum-select-window-6
  "7"  'winum-select-window-7
  "8"  'winum-select-window-8
  "9"  'winum-select-window-9
  "0"  'winum-select-window-0)

(global-leader
  "D"  (which-key-prefix :desktop)
  "Ds" 'desktop-save-in-desktop-dir
  "Dr" 'desktop-read
  "Dd" 'desktop-remove
  "Dc" 'desktop-clear
  "DR" 'desktop-revert)

(defun yank-file-position ()
  (interactive)
  (if (not buffer-file-name)
      (error "You're not visiting a file!")
    (kill-new
     (concat buffer-file-name "::"
             (number-to-string (current-line))))))

(defun elipsm/avy-goto-url ()
  "Use avy to go to an URL in the buffer."
  (interactive)
  (avy-jump "https?://"))

(defun elipsm/avy-open-url ()
  "Use avy to select an URL in the buffer and open it."
  (interactive)
  (save-excursion
    (elispm/avy-goto-url)
    (browse-url-at-point)))

(defun elispm/avy-select-node ()
  "Use avy to pick a tree-sitter node enclosing point and select it.
Labels sit on node starts, falling back to ends on shared starts.
Works as an evil motion, so `d SPC j t' deletes the picked node."
  (interactive)
  (unless (treesit-parser-list)
    (user-error "No tree-sitter parser in this buffer"))
  (require 'avy)
  (let ((node (treesit-node-at (point)))
        labels)
    (while node
      (let* ((range (cons (treesit-node-start node) (treesit-node-end node)))
             (label (if (assoc (car range) labels) (1- (cdr range)) (car range))))
        (unless (or (rassoc range labels) (assoc label labels))
          (push (cons label range) labels)))
      (setq node (treesit-node-parent node)))
    (when-let* ((picked (let ((avy-action #'ignore)
                              (avy-pre-action #'ignore)
                              (avy-command 'elispm/avy-select-node))
                          (avy-process
                           (mapcar (lambda (label)
                                     (cons (cons (car label) (car label))
                                           (selected-window)))
                                   labels))))
                (range (and (consp picked) (cdr (assoc (car picked) labels)))))
      (if (evil-operator-state-p)
          (evil-range (car range) (cdr range) 'exclusive)
        (evil-visual-select (car range) (1- (cdr range)))))))

(global-leader
  "j"   (which-key-prefix :jump)
  "jl"  'ace-link
  "jL"  'consult-line-multi
  "jj"  'avy-goto-char-timer
  "jc"  'avy-goto-char-timer
  "jC"  'avy-goto-char
  "js"  'avy-isearch
  "jw"  'avy-goto-whitespace-end
  "jt"  'elispm/avy-select-node
  "ju"  'goto-last-change
  "jU"  'goto-last-change-reverse
  "ju"  'elipsm/avy-goto-url
  "jU"  'elipsm/avy-open-url)

;; Stolen from Spacemacs
(defun elispm/sudo-edit (&optional arg)
  (interactive "P")
  (require 'tramp)
  (let ((fname (if (or arg (not buffer-file-name))
                   (read-file-name "File: ")
                 buffer-file-name)))
    (find-file
     (if (not (tramp-tramp-file-p fname))
         (concat "/sudo:root@localhost:" fname)
       (with-parsed-tramp-file-name fname parsed
                                    (when (equal parsed-user "root")
                                      (error "Already root!"))
                                    (let* ((new-hop (tramp-make-tramp-file-name
                                                     ;; Try to retrieve a tramp method suitable for
                                                     ;; multi-hopping
                                                     (cond ((tramp-get-method-parameter
                                                             parsed 'tramp-login-program))
                                                           ((tramp-get-method-parameter
                                                             parsed 'tramp-copy-program))
                                                           (t parsed-method))
                                                     parsed-user
                                                     parsed-domain
                                                     parsed-host
                                                     parsed-port
                                                     nil
                                                     parsed-hop))
                                           (new-hop (substring new-hop 1 -1))
                                           (new-hop (concat new-hop "|"))
                                           (new-fname (tramp-make-tramp-file-name
                                                       "sudo"
                                                       parsed-user
                                                       parsed-domain
                                                       parsed-host
                                                       parsed-port
                                                       parsed-localname
                                                       new-hop)))
                                      new-fname))))))

;; Stolen from Doom
(defun elispm/copy-this-file (new-path &optional force-p)
  "Copy current buffer's file to NEW-PATH then open NEW-PATH.

If FORCE-P, overwrite the destination file if it exists, without confirmation."
  (interactive
   (list (read-file-name "Copy file to: ")
         current-prefix-arg))
  (unless (and buffer-file-name (file-exists-p buffer-file-name))
    (user-error "Buffer is not visiting any file"))
  (let ((old-path (buffer-file-name (buffer-base-buffer)))
        (new-path (expand-file-name new-path)))
    (make-directory (file-name-directory new-path) 't)
    (copy-file old-path new-path (or force-p 1))
    (find-file new-path)
    (message "File copied to %S" (abbreviate-file-name new-path))))

;; Stolen from Spacemacs
(defun elispm/delete-current-buffer-file (&optional arg)
  "Remove file connected to current buffer and kill buffer.

If prefix ARG is non-nil, delete without confirmation."
  (interactive "P")
  (let ((filename buffer-file-name)
        (buffer (current-buffer))
        (name (buffer-name)))
    (if (not (and filename (file-exists-p filename)))
        (ido-kill-buffer)
      (if (or arg
              (yes-or-no-p
               (format "Are you sure you want to delete this file: '%s'?" name)))
          (progn
            (delete-file filename t)
            (kill-buffer buffer)
            (message "File deleted: '%s'" filename))
        (message "Canceled: File deletion")))))

;; Stolen from Spacemacs
(defun elispm/delete-file (filename &optional ask-user)
  "Remove file or directory specified by FILENAME.

Interactively, delete the file visited by the current buffer.

When ASK-USER is non-nil, user will be asked to confirm file
removal."
  (interactive "f")
  (when (and filename (file-exists-p filename))
    (let ((buffer (find-buffer-visiting filename)))
      (when buffer
        (kill-buffer buffer)))
    (when (or (not ask-user)
              (yes-or-no-p "Are you sure you want to delete this file? "))
      (delete-file filename))))

(global-leader
  "f"   (which-key-prefix :file)
  "fA"  'find-file-other-frame
  "fF"  'find-file-other-window
  "fT"  'find-file-other-tab
  "fc"  'elispm/copy-this-file
  "fR"  'rename-visited-file
  "fi"  'insert-file
  "fl"  'locate
  "fE"  'elispm/sudo-edit
  "fx"  'file-notify-rm-all-watches

  ;; TODO: rename-current-buffer-file

  "fb"   (which-key-prefix :bookmarks)
  "fbM"	 'bookmark-set-no-overwrite
  "fbS"	 'bookmark-save
  "fba"	 'bookmark-set
  "fbb"	 'consult-bookmark
  "fbd"	 'bookmark-delete
  "fbe"	 'edit-bookmarks
  "fbf"	 'bookmark-insert-location
  "fbg"	 'bookmark-jump
  "fbi"	 'bookmark-insert
  "fbj"	 'bookmark-jump
  "fbl"	 'bookmark-load
  "fbm"	 'bookmark-set
  "fbo"	 'bookmark-jump-other-window
  "fbr"	 'bookmark-rename
  "fbs"	 'bookmark-set
  "fbw"	 'bookmark-write

  "fD"  (which-key-prefix :delete)
  "fDD" 'elispm/delete-current-buffer-file
  "fDd" 'elispm/delete-file

  "fp"  'consult-project-buffer
  "ff"  'find-file
  "fa"  'write-file
  "fs"  'save-buffer
  "fS"  'evil-write-all
  "fd"  'consult-dir

  "fg"  (which-key-prefix :find/grep)
  "fgd" 'consult-fd
  "fgD" 'consult-find

  "fgr" 'consult-ripgrep
  "fgR" 'consult-grep
  "fgg" 'consult-git-grep

  "fr"  'consult-recent-file
  "fj"  'dired-jump
  "fF"  'find-name-dired
  "fG"  'find-grep-dired

  "fe"  (which-key-prefix :emacs)
  "fed" 'visit-init-dot-el
  "feR" 'eval-init-dot-el

  "o"   'find-file)

(global-leader
  "b"  (which-key-prefix :buffer)
  "bc" 'clone-indirect-buffer-other-window
  "bd" 'kill-current-buffer
  "bb" 'consult-buffer
  "bB" 'ibuffer
  "bp" 'previous-buffer
  "br" 'rename-buffer
  "bn" 'next-buffer
  "b-" 'bury-buffer
  "bs" (lambda ()
         (interactive)
         (setq initial-major-mode 'org-mode)
         (switch-to-buffer "*scratch*")))

(global-leader
  "."    'tab-new
  ","    'tab-close
  "["    'tab-previous
  "]"    'tab-next
  "{"    'tab-move-previous
  "}"    'tab-move
  "/"    'flymake-goto-next-error
  "\\"   'flymake-goto-prev-error)

;; Borrowed from VSpaceCode's menu (mirrored in NeovimConfig and .vimrc).

(defun elispm/consult-ripgrep-at-point ()
  "Search the project for the region or the symbol at point."
  (interactive)
  (consult-ripgrep nil (if (use-region-p)
                           (buffer-substring-no-properties
                            (region-beginning) (region-end))
                         (thing-at-point 'symbol t))))

(defun elispm/edit-symbol ()
  "Rename the symbol via eglot if the buffer is managed, else `iedit-mode'."
  (interactive)
  (if (bound-and-true-p eglot--managed-mode)
      (call-interactively #'eglot-rename)
    (call-interactively #'iedit-mode)))

(defun elispm/external-terminal ()
  "Open a shell in `default-directory'.
A tmux pane below this one when Emacs runs inside tmux, else Terminal.app."
  (interactive)
  (let ((dir (expand-file-name default-directory)))
    (if (getenv "TMUX")
        (call-process "tmux" nil 0 nil "split-window" "-v"
                      "-t" (or (getenv "TMUX_PANE") "") "-c" dir)
      (call-process "open" nil 0 nil "-a" "Terminal" dir))))

(use-package expreg
  :commands (expreg-expand expreg-contract))

(use-package vertico-repeat
  :straight nil
  :after vertico
  :hook (minibuffer-setup . vertico-repeat-save))

(global-leader
  "c"    (which-key-prefix :compile/comments)
  "cl"   'comment-line
  "cn"   'next-error
  "cp"   'previous-error

  "s"    (which-key-prefix :search)
  "sp"   'consult-ripgrep
  "sP"   'elispm/consult-ripgrep-at-point
  "sj"   'consult-imenu
  "sJ"   'consult-imenu-multi
  "sr"   'xref-find-references
  "se"   'elispm/edit-symbol

  "r"    (which-key-prefix :resume/recent)
  "rl"   'vertico-repeat
  "rb"   'consult-buffer

  "v"    (which-key-prefix :expand-region)
  "vv"   'expreg-expand
  "vV"   'expreg-contract

  "*"    'elispm/consult-ripgrep-at-point
  "?"    'embark-bindings
  "\""   'elispm/external-terminal)

(global-leader
  "l"    (which-key-prefix :lang-tools)
  "lm"   (which-key-prefix :major-modes)
  "lmc"  'c++-mode
  "lmC"  'c-mode
  "lmr"  'rustic-mode
  "lmo"  'org-mode
  "lmm"  'gfm-mode
  "lme"  'emacs-lisp-mode
  "lc"   (which-key-prefix :codeql)
  "lcn"  'codeql-next-alert
  "lcp"  'codeql-previous-alert
  "lcj"  'codeql-next-alert-location
  "lck"  'codeql-previous-alert-location
  "lcs"  'codeql-query-servers)

(global-leader
  "L"    (which-key-prefix :LLMs)
  "Ll"   'gptel
  "LL"   'gptel-mode
  "Ls"   'gptel-send
  "Lq"   'gptel-abort
  "Lm"   'gptel-menu
  "L."   'gptel-add
  "La"   'gptel-add-file
  "Lo"   'gptel-org-set-topic
  "Lp"   'gptel-org-set-properties
  "Lr"   'gptel-rewrite)

(global-leader
  "y"   (which-key-prefix :yank))

(global-leader
  "a"    (which-key-prefix :utilities)
  "ai"   'display-current-time
  "ab"   'battery
  "al"   'launchctl

  "ao"   (which-key-prefix :org)
  "aol"  'org-store-link
  "aom"  'org-tags-view
  "aos"  'org-search-view
  "aot"  'org-todo-list

  "aof"  (which-key-prefix :feeds)
  "ao#"  'org-agenda-list-stuck-projects
  "aoa"  'org-agenda-list
  "aoo"  'org-agenda
  "aoc"  'org-capture
  "aoe"  'org-store-agenda-views
  "aofi" 'org-feed-goto-inbox
  "aofu" 'org-feed-update-all

  "aoC"  (which-key-prefix :clocks)
  "aoCc" 'org-clock-cancel
  "aoCg" 'org-clock-goto
  "aoCi" 'org-clock-in
  "aoCI" 'org-clock-in-last
  "aoCj" 'org-clock-jump-to-current-clock
  "aoCo" 'org-clock-out
  "aoCr" 'org-resolve-clocks

  "aoj"  (which-key-prefix :journal)
  "aojf" 'org-journal-open-current-journal-file
  "aojj" 'org-journal-new-entry
  "aojd" 'org-journal-new-date-entry
  "aojs" 'org-journal-search-forever
  "aojt" 'org-journal-new-scheduled-entry
  "aojv" 'org-journal-schedule-view

  "aor"   (which-key-prefix :org-roam)
  "aorc"  'org-roam-capture
  "aorf"  'org-roam-node-find
  "aorg"  'org-roam-graph
  "aori"  'org-roam-node-insert
  "aorI"  'org-id-get-create
  "aorl"  'org-roam-buffer-toggle
  "aora"  'org-roam-alias-add

  "aort"  (which-key-prefix :org-roam-tags)
  "aorta" 'org-roam-tag-add
  "aortr" 'org-roam-tag-remove

  "aod"  (which-key-prefix :org-roam-dailies)
  "aodc" 'org-roam-dailies-capture-today
  "aody" 'org-roam-dailies-capture-yesterday
  "aodt" 'org-roam-dailies-capture-tomorrow

  "aodg"  (which-key-prefix :goto)
  "aodgh" 'org-roam-dailies-goto-yesterday
  "aodgk" 'org-roam-dailies-goto-yesterday
  "aodgy" 'org-roam-dailies-goto-yesterday
  "aodg." 'org-roam-dailies-goto-today
  "aodgt" 'org-roam-dailies-goto-tomorrow
  "aodgj" 'org-roam-dailies-goto-tomorrow
  "aodgl" 'org-roam-dailies-goto-tomorrow
  "aodgd" 'org-roam-dailies-goto-date

  "aodh"  'org-roam-dailies-goto-prev-note
  "aodj"  'org-roam-dailies-goto-next-note
  "aodk"  'org-roam-dailies-goto-prev-note
  "aodl"  'org-roam-dailies-goto-next-note

  "aw"   (which-key-prefix :web)
  "awM"  'osm-home
  "aww"  (which-key-prefix :eww)
  "awww" 'eww
  "awws" 'eww-search-words
  "awwM" 'eww-open-w3m-current-url
  "awwn" 'eww-search-namu-wiki

  "awm"  (which-key-prefix :w3m)
  "awmm" 'w3m
  "awmx" 'xwidget-webkit-open-w3m-current-url
  "awmW" 'eww-open-w3m-current-url

  "awx"  (which-key-prefix :xwidget-webkit)
  "awxx" 'xwidget-new-window
  "awxf" 'xwidget-webkit-find-file

  "aC"   (which-key-prefix :clock)
  "aCw"  'world-clock

  "at"   (which-key-prefix :terminal)
  "atr"  (which-key-prefix :repls)
  "atrb" 'run-bb
  "atrn" 'run-nbb
  "atro" 'run-ocaml
  "atru" 'utop
  "atrl" 'run-lua
  "atrh" 'run-hammerspoon
  "atrH" 'run-hy
  "ats"  (which-key-prefix :shells)
  "atsa" 'async-shell-command
  "atst" 'multi-term

  "aR"   (which-key-prefix :radio)
  "aRp"  'eradio-play
  "aRs"  'eradio-stop
  "aRR"  'eradio-toggle

  "ar"   (which-key-prefix :reader)
  "are"  'elfeed
  "arx"  'xkcd

  "am"   (which-key-prefix :music)
  "ame"  (which-key-prefix :emms)
  "amee" 'emms
  "ames" 'emms-pause
  "ameh" 'emms-previous
  "amep" 'emms-previous
  "amen" 'emms-next
  "amel" 'emms-next
  "amed" 'emms-play-directory
  "amef" 'emms-play-file
  "ameu" 'emms-play-url
  "aml"  (which-key-prefix :listen)
  "amll" 'listen
  "amls" 'listen-pause
  "amln" 'listen-next
  "amlS" 'listen-seek
  "amlv" 'listen-volume
  "amlm" 'listen-view-track
  "amlj" 'listen-jump
  "amlq" 'listen-queue
  "amlQ" 'listen-queue-list
  "amlp" 'listen-queue-play
  "amla" 'listen-queue-add-files
  "amlN" 'listen-queue-new
  "amlr" 'listen-queue-shuffle
  "amlL" 'listen-library
  "amlk" 'listen-quit
  "amr"  (which-key-prefix :ready-player)
  "amrr" 'ready-player-view-player
  "amrs" 'ready-player-toggle-play-stop
  "amrn" 'ready-player-next
  "amrp" 'ready-player-previous
  "amrc" 'ready-player-open-my-media-collection
  "amrd" 'ready-player-load-directory
  "amr/" 'ready-player-search
  "amrb" 'ready-player-search-bookmarks
  "amy"  (which-key-prefix :ytr)
  "amyy" 'ytr
  "amys" 'ytr-toggle-play
  "amyn" 'ytr-next
  "amyp" 'ytr-previous
  "amya" 'ytr-add-channel
  "amyx" 'ytr-remove-channel
  "amy/" 'ytr-play-track
  "amyc" 'ytr-play-channel
  "amyo" 'ytr-open-in-browser
  "amyk" 'ytr-exit

  "ag"   (which-key-prefix :games)
  "ag5"  '5x5
  "agB"  'blackbox
  "agS"  'solitaire
  "aga"  'animate
  "agb"  'bubbles
  "agc"  'cookie
  "agd"  'doctor
  "agf"  'fortune
  "agg"  'gomoku
  "agl"  'life
  "agm"  'mpuz
  "agp"  'pong
  "ags"  'snake
  "agT"  'tetris

  "agt"  (which-key-prefix "typing test")
  "agtt" 'typit-advanced-test
  "agtb" 'typit-basic-test

  "agtc" 'speed-type-buffer
  "agtx" 'speed-type-text)

(global-leader
  "A"    (which-key-prefix :admin)
  "Ai"   'emacs-init-time
  "Au"   'emacs-uptime
  "Ap"   'proced
  "AP"   'prodigy)

(global-leader
  "q"    (which-key-prefix :quit)
  "qq"   'kill-emacs
  "qf"   'delete-frame
  "qN"   (defun emacs-instance-new ()
           (interactive)
           (start-process "Emacs" nil
                          (executable-find "emacs"))))

(global-leader
  "h"     (which-key-prefix :helpful)
  "hk"    'helpful-kill-buffers
  "hh"    'help
  "hd"    (which-key-prefix :describe)
  "hdb"   'describe-bindings
  "hdf"   'helpful-callable
  "hdf"   'helpful-function
  "hds"   'helpful-symbol
  "hdm"   'helpful-mode
  "hdM"   'describe-keymap
  "hdc"   'helpful-command
  "hdk"   'helpful-key
  "hdv"   'helpful-variable
  "hdp"   'describe-package
  "hd."   'helpful-at-point
  "hu"    'helpful-update
  "hdx"   'describe-char

  "ha"    (which-key-prefix :apropos))

(defun insert-lambda ()
  "Insert λ."
  (interactive)
  (insert "λ"))

(global-leader
  "x"     (which-key-prefix :text)
  "xi"    (which-key-prefix :insert)
  "xil"   'insert-lambda
  "xie"   'emojify-insert-emoji
  "xiE"   'emoji-insert
  "xix"   'insert-char

  "xlk"   'set-input-method-to-korean
  "xll"   'toggle-korean-input-method  ; not possible in evil
  "xlj"   'set-input-method-to-japanese

  "x TAB" 'indent-rigidly
  "xu"    'vundo

  "xc"    'count-words

  "xw"    (which-key-prefix :word)
  "xwd"   'osx-dictionary-search-pointer
  "xwD"   'define-word-at-point

  "xwt"   (which-key-prefix :thesaurus)
  "xwtt"  'powerthesaurus-lookup-dwim
  "xwts"  'powerthesaurus-lookup-synonyms-dwim
  "xwta"  'powerthesaurus-lookup-antonyms-dwim
  "xwtr"  'powerthesaurus-lookup-related-dwim
  "xwtd"  'powerthesaurus-lookup-definitions-dwim
  "xwte"  'powerthesaurus-lookup-sentences-dwim)

(global-leader
  "y"      (which-key-prefix :yank)
  "yy"     'consult-yank-pop
  "yr"     'consult-yank-replace
  "yi"     'consult-yank-from-kill-ring)

(defmacro elispm/switch-to-tab-by-index (index)
  (let ((function-name (intern (concat "switch-tab-" (number-to-string index)))))
    `(defun ,function-name ()
       (interactive)
       (tab-select ,index))))

(global-leader
  "t"      (which-key-prefix :tab)
  "tp"     'tab-previous
  "th"     'tab-previous
  "tn"     'tab-next
  "tl"     'tab-next
  "tP"     'tab-move-previous
  "tH"     'tab-move-previous
  "tN"     'tab-move
  "tL"     'tab-move
  "tt"     'tab-list
  "tr"     'tab-rename
  "t TAB"  'tab-recent
  "td"     'tab-close
  "tD"     'tab-close-other
  "tN"     'tab-new
  "tb"     'switch-to-buffer-other-tab
  "tF"     'dired-other-tab
  "tf"     'find-file-other-tab
  "tm"     'tab-move-to
  "ty"     'tab-duplicate
  "tP"     'project-other-tab-command
  "to"     'other-tab-prefix
  "tg"     'tab-group
  "tG"     'tab-close-group
  "tu"     'tab-undo

  "t1"     (elispm/switch-to-tab-by-index 1)
  "t2"     (elispm/switch-to-tab-by-index 2)
  "t3"     (elispm/switch-to-tab-by-index 3)
  "t4"     (elispm/switch-to-tab-by-index 4)
  "t5"     (elispm/switch-to-tab-by-index 5)
  "t6"     (elispm/switch-to-tab-by-index 6)
  "t7"     (elispm/switch-to-tab-by-index 7)
  "t8"     (elispm/switch-to-tab-by-index 8)
  "t9"     (elispm/switch-to-tab-by-index 9))

(global-leader
  "T"    (which-key-prefix :toggle)
  "TD"   'toggle-debug-on-error
  "Tl"   'display-line-numbers-mode
  "TL"   'global-display-line-numbers-mode
  "Tf"   (defun mac-non-native-toggle-frame-fullscreen ()
           (interactive)
           (call-interactively #'toggle-frame-fullscreen))
  "TF"   'mac-toggle-frame-fullscreen
  "TM"   'manage-minor-mode
  "Tp"   'spacious-padding-mode
  "Tt"   'consult-theme
  "Tm"   'hide-mode-line-mode
  "TM"   'global-hide-mode-line-mode
  "Tw"   'writeroom-mode
  "Tb"   'breadcrumb-local-mode
  "TB"   'breadcrumb-mode
  "To"   (which-key-prefix :olivetti)
  "Too"  'olivetti-mode)

(global-leader
  "s-o"  'reveal-in-osx-finder
  "s-c"  'compile
  "s-v"  'mixed-pitch-mode
  "s-u"  'emacs-uptime
  "s-g"  'cleanup-emacs
  "s-i"  'emacs-init-time
  "s-t"  'tab-bar-mode
  "s-y"  'youtube-viewer-start
  "s-x"  'delete-trailing-whitespace
  "s-m"  'consult-bookmark
  "s-j"  'join-line
  "s-b"  'consult-bookmark
  "s-s"  'ispell-word)

;; Enable mouse scroll in terminal ==================
;; ==================================================

(unless window-system
  (global-set-key (kbd "<mouse-4>") 'scroll-down-line)
  (global-set-key (kbd "<mouse-5>") 'scroll-up-line)
  (setq mouse-wheel-up-event 'mouse-5
        mouse-wheel-down-event 'mouse-4))

;; graphviz-dot-mode ================================
;; ==================================================

(use-package graphviz-dot-mode
  :mode (("\\.diag\\'"      . graphviz-dot-mode)
         ("\\.blockdiag\\'" . graphviz-dot-mode)
         ("\\.nwdiag\\'"    . graphviz-dot-mode)
         ("\\.rackdiag\\'"  . graphviz-dot-mode)
         ("\\.dot\\'"       . graphviz-dot-mode)
         ("\\.gv\\'"        . graphviz-dot-mode))
  :custom
  (graphviz-dot-indent-width tab-width))

;; ace-link config ==================================
;; ==================================================

(use-package ace-link
  :bind (:map Info-mode-map
              ("o" . ace-link-info)
              :map eww-link-keymap
              ("o" . ace-link-info)
              :map eww-mode-map
              ("o" . ace-link-info)
              :map w3m-link-map
              ("o" . ace-link-info)
              :map w3m-mode-map
              ("o" . ace-link-info)
              :map elfeed-show-mode-map
              ("o" . ace-link-info)))

(use-package ace-window
  :defer t
  :custom
  (aw-keys '(?q ?w ?e ?r ?t ?y ?u ?i ?o ?p))
  (aw-background nil))

(use-package ace-jump-mode
  :defer t)

;; w3m config =======================================
;; ==================================================

(use-package w3m
  :defer t
  :custom
  (w3m-user-agent "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/133.0.0.0 Safari/537.36")
  (w3m-coding-system 'utf-8)
  (w3m-file-coding-system 'utf-8)
  (w3m-file-name-coding-system 'utf-8)
  (w3m-input-coding-system 'utf-8)
  (w3m-output-coding-system 'utf-8)
  (w3m-terminal-coding-system 'utf-8)
  (w3m-default-display-inline-images t)
  (w3m-session-load-crashed-sessions 'never)
  (w3m-search-word-at-point nil)

  :config
  (defun xwidget-webkit-open-w3m-current-url ()
    (interactive)
    (require 'xwidget)
    (xwidget-webkit-new-session w3m-current-url))

  (defun eww-open-w3m-current-url ()
    (interactive)
    (eww-browse-url w3m-current-url))

  (defun w3m-copy-current-url ()
    (interactive)
    (kill-new w3m-current-url)
    (message "Copied current URL."))

  (defun w3m-open-this-file ()
    (interactive)
    (let ((current-filename buffer-file-name))
      (w3m-find-file current-filename)))

  ;; shameless ripoffs from `venmos/w3m-layer`
  (defun w3m-save-buffer-to-file ()
    (interactive)
    (let* ((curr buffer-file-name)
           (new (read-file-name
                 "Save to file: " nil nil nil
                 (and curr (file-name-nondirectory curr))))
           (mustbenew (if (and curr (file-equal-p new curr)) 'excl t)))
      (if (use-region-p)
          (write-region (region-beginning) (region-end) new nil nil nil mustbenew)
        (save-restriction
          (widen)
          (write-region (point-min) (point-max) new nil nil nil mustbenew)))))

  (defun w3m-player-movie ()
    (interactive)
    (let ((link (w3m-anchor)))
      (if (not link)
          (message "Thing on point is not a link.")
        (cond ((string-match "/\\/www\\.youtube\\.com\\/watch\\/?" link)
               (message (concat "loading from youtube..." link))
               (call-process "mpv" nil nil nil link)))
        (message "Sorry, playback error. Please check the url."))))

  (defun w3m-copy-link ()
    (interactive)
    (let ((link (w3m-anchor)))
      (if (not link)
          (message "")
        (kill-new link)
        (message "Copy \"%s\" to clipboard." link))))

  (defun w3m-open-url-with (fn url)
    "Open url according to w3m url open function 'fn', and auto handle url prefix"
    (cond ((string-prefix-p "http://" url) (funcall fn url))
          ((string-prefix-p "https://" url) (funcall fn url))
          (t (funcall fn (concat "http://" url)))))

  (defun w3m-open-url (url)
    "Opens url in new w3m session with `http://` appended"
    (interactive
     (list (read-string "Enter website address (default: duckduckgo.com): " nil nil "duckduckgo.com" nil )))
    (w3m-open-url-with 'w3m-goto-url url))

  (defun w3m-open-url-new-session (url)
    "Opens url in new w3m session with `http://` appended"
    (interactive
     (list (read-string "Enter website address (default: duckduckgo.com): " nil nil "duckduckgo.com" nil )))
    (w3m-open-url-with 'w3m-goto-url-new-session url))

  :general-config
  (local-leader
    :major-modes '(w3m-mode t)
    :keymaps     '(w3m-mode-map)
    "p"          'w3m-player-movie
    "y"          'w3m-copy-link
    "f"          'w3m-find-file
    "o"          'w3m-open-url
    "O"          'w3m-open-url-new-session
    "t"          'w3m-view-this-url-new-session
    "T"          'w3m-create-empty-session
    "s"          'w3m-search
    "S"          'w3m-search-new-session
    "l"          'w3m-next-buffer
    "h"          'w3m-previous-buffer
    "x"          'w3m-delete-buffer
    "d"          'w3m-save-buffer-to-file
    "D"          'w3m-save-buffer
    "e"          'w3m-bookmark-edit
    "a"          'w3m-bookmark-add-current-url
    "m"          'w3m-view-url-with-external-browser
    "b"          'w3m-bookmark-view
    "c"          'w3m-copy-current-url)

  (normal-mode-major-mode
    :major-modes '(w3m-mode t)
    :keymaps     '(w3m-mode-map)
    "SPC"        nil
    "o"          'ace-link-w3m
    "C-f"        'evil-scroll-page-down
    "C-b"        'evil-scroll-page-up
    "wp"         'w3m-player-movie
    "wy"         'w3m-copy-link
    "wf"         'w3m-find-file
    "wo"         'w3m-open-url
    "wO"         'w3m-open-url-new-session
    "wt"         'w3m-view-this-url-new-session
    "wT"         'w3m-create-empty-session
    "ws"         'w3m-search
    "wS"         'w3m-search-new-session
    "wl"         'w3m-next-buffer
    "wh"         'w3m-previous-buffer
    "wx"         'w3m-delete-buffer
    "wd"         'w3m-save-buffer-to-file
    "wD"         'w3m-save-buffer
    "we"         'w3m-bookmark-edit
    "wa"         'w3m-bookmark-add-current-url
    "wm"         'w3m-view-url-with-external-browser
    "wb"         'w3m-bookmark-view
    "wc"         'w3m-copy-current-url)

  :config
  (if GUI-p
      (setq browse-url-browser-function 'browse-url-default-browser)
    (setq browse-url-browser-function 'w3m-browse-url))

  (use-package inherit-org
    :defer t
    :straight (inherit-org :type git
                           :host github
                           :repo "chenyanming/inherit-org"))

  ;; eww config =======================================
  ;; ==================================================

  (use-package eww
    :straight (:type built-in)
    :defer t
    :custom
    (eww-search-prefix "https://www.duckduckgo.com/search?q=")
    (eww-browse-url-new-window-is-tab nil)
    :config
    (defun eww-open-w3m-current-url ()
      (interactive)
      (w3m-browse-url (eww-copy-page-url)))

    (defun eww-search-namu-wiki ()
      (interactive)
      (let ((url (read-from-minibuffer "URL: " "https://namu.wiki/w/")))
        (eww-browse-url url)))

    (evil-define-key 'normal eww-mode-map (kbd "c") 'eww-copy-page-url)
    (setq browse-url-browser-function (lambda (url session)
                                        (if (or (string-match ".*youtube.com.*" url)
                                                (string-match ".*youtu.be.*" url))
                                            (xwidget-webkit-browse-url url session)
                                          (eww-browse-url url))))
    :bind
    (:map eww-mode-map
          ("<mouse-4>" . eww-back-url)
          ("<mouse-5>" . eww-forward-url))))

(use-package shrface
  :defer t)

;; PDF tools ========================================
;; ==================================================

(use-package pdf-tools
  :defer t
  :if (not chromeOS-p)
  :mode (("\\.pdf\\'" . pdf-view-mode))
  :hook ((pdf-view-mode-hook . hide-mode-line-mode)
         (pdf-view-mode-hook . hide-cursor-mode))
  :init
  ;; Prefer the epdfinfo that Nix builds (LambdaMachine's emacs-pdf-tools.nix).
  (let ((epdfinfo (expand-file-name "emacs/epdfinfo"
                                    (or (getenv "XDG_DATA_HOME") "~/.local/share"))))
    (when (file-executable-p epdfinfo)
      (setq pdf-info-epdfinfo-program epdfinfo)))
  :general-config
  (local-leader
    :major-modes '(pdf-view-mode t)
    :keymaps     '(pdf-view-mode-map)
    "a"  (which-key-prefix :annotations)
    "aD" 'pdf-annot-delete
    "at" 'pdf-annot-attachment-dired
    "ah" 'pdf-annot-add-highlight-markup-annotation
    "al" 'pdf-annot-list-annotations
    "am" 'pdf-annot-add-markup-annotation
    "ao" 'pdf-annot-add-strikeout-markup-annotation
    "as" 'pdf-annot-add-squiggly-markup-annotation
    "at" 'pdf-annot-add-text-annotation
    "au" 'pdf-annot-add-underline-markup-annotation

    "f"  (which-key-prefix :fit)
    "fw" 'pdf-view-fit-width-to-window
    "fh" 'pdf-view-fit-height-to-window
    "fp" 'pdf-view-fit-page-to-window

    "s"  (which-key-prefix :slice/search)
    "sm" 'pdf-view-set-slice-using-mouse
    "sb" 'pdf-view-set-slice-from-bounding-box
    "sr" 'pdf-view-reset-slice
    "ss" 'pdf-occur

    "p"  'pdf-misc-print-document
    "O"  'pdf-outline
    "n"  'pdf-view-midnight-minor-mode)

  (normal-mode-major-mode
    :major-modes '(pdf-view-mode t)
    :keymaps     '(pdf-view-mode-map)
    "0"   'image-bol
    "$"   'image-eol

    "="   'pdf-view-enlarge
    "+"   'pdf-view-enlarge
    "-"   'pdf-view-shrink

    "j"   'pdf-view-next-line-or-next-page
    "k"   'pdf-view-previous-line-or-previous-page
    "l"   'image-forward-hscroll
    "h"   'image-backward-hscroll
    "J"   'pdf-view-next-page
    "K"   'pdf-view-previous-page
    "gg"  'pdf-view-first-page
    "G"   'pdf-view-last-page
    "gt"  'pdf-view-goto-page
    "gL"  'pdf-view-goto-label
    "u"   'pdf-view-scroll-down-or-previous-page
    "d"   'pdf-view-scroll-up-or-next-page
    "C-u" 'pdf-view-scroll-down-or-previous-page
    "C-d" 'pdf-view-scroll-up-or-next-page
    "``"  'pdf-history-backward
    "gh"  'pdf-history-backward
    "gl"  'pdf-history-forward
    "'"   'pdf-view-jump-to-register

    "/"   'isearch-forward
    "?"   'isearch-backward

    "r"   'pdf-view-revert-buffer
    "o"   'pdf-links-action-perform
    "O"   'pdf-outline
    "zr"  'pdf-view-scale-reset

    "<"   'beginning-of-buffer

    "H"   'pdf-view-fit-height-to-window
    "P"   'pdf-view-fit-page-to-window
    "W"   'pdf-view-fit-width-to-window
    "R"   'pdf-view-rotate
    "b"   'image-previous-frame
    "f"   'image-next-frame)

  (normal-mode-major-mode
    :major-modes '(pdf-outline-buffer-mode t)
    :keymaps     '(pdf-outline-buffer-mode-map)
    "-"               'negative-argument
    "j"               'next-line
    "k"               'previous-line
    "gk"              'outline-backward-same-level
    "gj"              'outline-forward-same-level
    (kbd "<backtab>") (if (version< emacs-version "28.0")
                          'outline-show-all
                        'outline-cycle-buffer)
    "gh"              'pdf-outline-up-heading
    "gg"              'beginning-of-buffer
    "G"               'pdf-outline-end-of-buffer
    (kbd "<tab>")     'outline-toggle-children
    "RET"             'pdf-outline-follow-link
    (kbd "M-RET")     'pdf-outline-follow-link-and-quit
    "f"               'pdf-outline-display-link
    [mouse-1]         'pdf-outline-mouse-display-link
    "o"               'pdf-outline-select-pdf-window
    "``"              'pdf-outline-move-to-current-page
    "''"              'pdf-outline-move-to-current-page
    "Q"               'pdf-outline-quit-and-kill
    "q"               'quit-window
    "F"               'pdf-outline-follow-mode)

  (normal-mode-major-mode
    :major-modes '(pdf-annot-list-mode t)
    :keymaps     '(pdf-annot-list-mode-map)
    "f" 'pdf-annot-list-display-annotation-from-id
    "d" 'tablist-flag-forward
    "x" 'tablist-do-flagged-delete
    "u" 'tablist-unmark-forward
    "q" 'tablist-quit)

  (normal-mode-major-mode
    :major-modes '(pdf-occur-buffer-mode t)
    :keymaps     '(pdf-occur-buffer-mode-map)
    "q" 'tablist-quit
    "g" 'pdf-occur-revert-buffer-with-args
    "r" 'pdf-occur-revert-buffer-with-args
    "*" 'enter-ahs-forward
    "?" 'evil-search-backward)

  (local-leader
    :major-modes '(pdf-occur-buffer-mode t)
    :keymaps     '(pdf-occur-buffer-mode-map)
    "t"  (which-key-prefix :toggles)
    "tf" 'next-error-follow-minor-mode)

  :config
  (visual-mode-major-mode
    :major-modes '(pdf-view-mode t)
    :keymaps     '(pdf-view-mode-map)
    "y"                      'pdf-view-kill-ring-save
    "<C-down-mouse-1>"       'pdf-view-mouse-extend-region
    "<M-down-mouse-1>"       'pdf-view-mouse-set-region-rectangle
    "<down-mouse-1>"         'pdf-view-mouse-set-region))

(use-package pdf-view-restore
  :after pdf-tools
  :hook (pdf-view-mode . pdf-view-restore-mode))

;; Epub config ======================================
;; ==================================================

(use-package nov
  :defer t
  :mode ("\\.epub\\'" . nov-mode)
  :hook (nov-mode . (lambda () (setq line-spacing 0.3)))
  :general-config
  (normal-mode-major-mode
    :major-modes '(nov-mode t)
    :keymaps     '(nov-mode-map)
    "H"          'nov-previous-document
    "L"          'nov-next-document
    "d"          'nov-scroll-up
    "u"          'nov-scroll-down
    "J"          'nov-scroll-up
    "K"          'nov-scroll-down
    "gm"         'nov-display-metadata
    "gr"         'nov-render-document
    "gt"         'nov-goto-toc
    "gv"         'nov-view-source
    "gV"         'nov-view-content-source))

;; eradio config ====================================
;; ==================================================

(use-package eradio
  :defer t
  :custom
  (eradio-player   '("mpv" "--no-video" "--no-terminal" "--really-quiet"))
  (eradio-channels '(("WFUV 90.7"     . "https://onair.wfuv.org/onair-aacplus")
                     ("WNYC 93.9 FM"  . "https://fm939.wnyc.org/wnycfm.aac")
                     ("WBBR 1130 AM"  . "http://14123.live.streamtheworld.com/WBBRAMAAC_SC")
                     ("Bloomberg TV"  . "https://www.bloomberg.com/media-manifest/streams/phoenix-us.m3u8")
                     ("MBC FM4U"      . "https://radio.bsod.kr/stream/?stn=mbc&ch=fm4u")
                     ("MBC mini 올댓뮤직" . "https://radio.bsod.kr/stream/?stn=mbc&ch=chm")
                     ("MBC 표준FM"    . "https://radio.bsod.kr/stream/?stn=mbc&ch=sfm")
                     ("SBS 파워FM"    . "https://radio.bsod.kr/stream/?stn=sbs&ch=powerfm")
                     ("SBS 러브FM"    . "https://radio.bsod.kr/stream/?stn=sbs&ch=lovefm")
                     ("TBS 교통방송"  . "http://tbs.hscdn.com/tbsradio/fm/playlist.m3u8")
                     ("TBS eFM"       . "http://tbs.hscdn.com/tbsradio/efm/playlist.m3u8")
                     ("CBS 음악방송"  . "http://aac.cbs.co.kr/cbs939/cbs939.stream/playlist.m3u8"))))

;; Elfeed config ====================================
;; ==================================================

(use-package elfeed
  :defer t
  :general-config
  (normal-mode-major-mode
    :major-modes '(elfeed-search-mode t)
    :keymaps     '(elfeed-search-mode-map)
    "c"          'elfeed-db-compact
    "o"          'elfeed-load-opml
    "P"          'elfeed-player
    "y"          'elfeed-search-yank
    "Y"          'elfeed-youtube-player
    "b"          'elfeed-search-browse-url
    "O"          'elfeed-extras-open-pdf
    "T"          'elfeed-extras-youtube-transcript

    "w"          'elfeed-web-start
    "W"          'elfeed-web-stop
    "go"         'elfeed-search-browse-url
    "gr"         'elfeed-update
    "gR"         'elfeed-search-update--force
    "gu"         'elfeed-unjam

    "RET"        'elfeed-search-show-entry
    "S-RET"      'elfeed-search-browse-url
    "SPC"        'scroll-up-command
    "S-SPC"      'scroll-down-command

    "s"          'elfeed-search-live-filter
    "S"          'elfeed-search-set-filter
    "c"          'elfeed-search-clear-filter

    "q"          'quit-window
    "ZQ"         'quit-window
    "ZZ"         'quit-window

    "+"          'elfeed-search-tag-all
    "-"          'elfeed-search-untag-all
    "r"          'elfeed-search-untag-all-unread
    "u"          'elfeed-search-tag-all-unread)

  (normal-mode-major-mode
    :major-modes '(elfeed-show-mode t)
    :keymaps     '(elfeed-show-mode-map)
    "S-RET"      'elfeed-show-visit
    "SPC"        'scroll-up-command
    "S-SPC"      'scroll-down-command
    "TAB"        'elfeed-show-next-link
    "s"          'elfeed-show-new-live-search
    "+"          'elfeed-show-tag
    "-"          'elfeed-show-untag
    "A"          'elfeed-show-add-enclosure-to-playlist
    "P"          'elfeed-show-play-enclosure
    "d"          'elfeed-show-save-enclosure
    "f"          'elfeed-show-fetch-link
    "R"          'elfeed-extras-show-readable
    "O"          'elfeed-extras-open-pdf
    "T"          'elfeed-extras-youtube-transcript
    "]]"         'elfeed-show-next
    "C-j"        'elfeed-show-next
    "gj"         'elfeed-show-next
    "[["         'elfeed-show-prev
    "C-k"        'elfeed-show-prev
    "gk"         'elfeed-show-prev
    "go"         'elfeed-search-browse-url
    "gr"         'elfeed-show-refresh
    "q"          'kill-current-buffer
    "ZQ"         'elfeed-kill-buffer
    "ZZ"         'elfeed-kill-buffer
    "b"          'elfeed-show-visit)

  (visual-mode-major-mode
    :major-modes '(elfeed-search-mode t)
    :keymaps     '(elfeed-search-mode-map)
    "+"  'elfeed-search-tag-all
    "-"  'elfeed-search-untag-all
    "b"  'elfeed-search-browse-url
    "y"  'elfeed-search-yank
    "U"  'elfeed-search-tag-all-unread
    "u"  'elfeed-search-untag-all-unread)

  :config
  (defun elfeed-player ()
    "Play the podcast at elfeed podcast entry."
    (interactive)
    (let ((enclosure-link (elfeed-entry-enclosures (elfeed-search-selected :single)))
          (entry-link     (elfeed-entry-link       (elfeed-search-selected :single))))
      (if enclosure-link
          (emms-play-url (caar enclosure-link))
        (emms-play-url entry-link))
      (elfeed-search-untag-all-unread)))

  (defun elfeed-youtube-player ()
    "Play YouTube videos at elfeed podcast entry."
    (interactive)
    (let ((entry-link (elfeed-entry-link (elfeed-search-selected :single))))
      (async-shell-command (concat "mpv " "'" entry-link "'") nil nil)
      (elfeed-search-untag-all-unread)))

  (let ((opml-location (if android-p
                           "~/storage/shared/RSSFeed/feeds.opml"
                         "~/RSSFeed/feeds.opml")))
    (when (file-exists-p opml-location)
      (elfeed-load-opml opml-location))))

(use-package elfeed-extras
  :straight nil
  :load-path "lisp"
  :after elfeed
  :demand t
  :commands (elfeed-extras-show-readable
             elfeed-extras-open-pdf elfeed-extras-url-to-pdf
             elfeed-extras-youtube-transcript elfeed-extras-subed-play))

(use-package subed
  :straight (:host github :repo "sachac/subed" :files ("subed/*.el"))
  :defer t
  :general-config
  (local-leader
    :major-modes '(subed-mode t)
    :keymaps     '(subed-mode-map)
    "p"          'elfeed-extras-subed-play))

;; Emms config ======================================
;; ==================================================

(use-package emms
  :defer t
  :custom
  (emms-player-mpv-parameters '("--really-quiet" "--no-audio-display" "--no-video"))
  (emms-source-file-default-directory (cond (macOS-p "~/Music/Music/")
                                            (chromeOS-p "/mnt/chromeos/removable/SD Card/Music/")
                                            (android-p "~/storage/shared/Music/Music")
                                            (t "~/")))
  (emms-playlist-buffer-name "*Music*")
  (emms-info-asynchronously t)
  :config
  (defun emms-mode-line-only-filename ()
    "Format the currently playing song."
    (->> (emms-playlist-current-selected-track)
         (assoc 'info-title)
         (cdr)
         (concat "🎵 ")))

  (require 'emms-setup)
  (emms-all)
  (emms-default-players))

(use-package emms-mode-line
  :after    emms
  :straight nil
  :custom
  (emms-mode-line-mode-line-function #'emms-mode-line-only-filename)
  :config
  (emms-mode-line-enable)
  (emms-mode-line 1))

(use-package emms-playing-time
  :after    emms
  :straight nil
  :config
  (emms-playing-time nil))

;; mpv also takes play/pause, next and previous from the media keys and macOS's
;; Now Playing (Hammerspoon's Cmd-SPC m). Keep EMMS's paused state in step, and
;; let EMMS change tracks, since it gives mpv one track at a time.
(use-package emms-player-mpv
  :after    emms
  :straight nil
  :config
  (defun elispm/emms-mpv-follow-media-keys ()
    ;; Per connection, unlike `emms-player-mpv-observe-property' (per process).
    (emms-player-mpv-ipc-req-send
     `(observe_property ,(emms-player-mpv-ipc-id-get) pause))
    (emms-player-mpv-ipc-req-send '(keybind "NEXT" "script-message emms next"))
    (emms-player-mpv-ipc-req-send '(keybind "PREV" "script-message emms previous")))

  (defun elispm/emms-mpv-media-key-event (json)
    (pcase (alist-get 'event json)
      ("property-change"
       (when (equal (alist-get 'name json) "pause")
         (let ((paused (eq (alist-get 'data json) t)))
           (unless (eq paused emms-player-paused-p)
             (setq emms-player-paused-p paused)
             (run-hooks 'emms-player-paused-hook)))))
      ("client-message"
       (pcase (append (alist-get 'args json) nil)
         (`("emms" "next") (emms-next))
         (`("emms" "previous") (emms-previous))))))

  (add-hook 'emms-player-mpv-event-connect-hook #'elispm/emms-mpv-follow-media-keys)
  (add-hook 'emms-player-mpv-event-functions #'elispm/emms-mpv-media-key-event))

;; Ready-player config ==============================
;; ==================================================

(use-package ready-player
  :defer t
  :custom
  (ready-player-my-media-collection-location "~/Music/Music")
  (ready-player-ask-for-project-sustainability nil)
  (ready-player-hide-modeline nil)
  :config
  (ready-player-mode)
  :general-config
  (normal-mode-major-mode
    :major-modes '(ready-player-major-mode t)
    :keymaps     '(ready-player-major-mode-map)
    "p"          'ready-player-toggle-play-stop
    "gj"         'ready-player-next
    "gk"         'ready-player-previous
    "H"          'ready-player-seek-backward
    "L"          'ready-player-seek-forward
    "TAB"        'ready-player-next-button
    "<backtab>"  'ready-player-previous-button
    "a"          'ready-player-toggle-autoplay
    "s"          'ready-player-toggle-shuffle
    "r"          'ready-player-toggle-repeat
    "i"          'ready-player-show-info
    "o"          'ready-player-open-externally
    "c"          'ready-player-open-my-media-collection
    "d"          'ready-player-view-dired-playback-buffer
    "m"          'ready-player-mark-dired-file
    "u"          'ready-player-unmark-dired-file
    "K"          'ready-player-toggle-bookmark
    "gb"         'ready-player-search-bookmarks
    "/"          'ready-player-search
    "gr"         'ready-player-reload-buffer
    "g?"         'ready-player-menu
    "q"          'ready-player-quit))

;; Listen.el config =================================
;; ==================================================

(use-package listen
  :defer t
  :commands
  (listen-pause
   listen-next
   listen-seek
   listen-volume
   listen-quit
   listen-jump
   listen-queue-list
   listen-queue-shuffle)
  :custom
  (listen-directory (cond (macOS-p "~/Music/Music/")
                          (chromeOS-p "/mnt/chromeos/removable/SD Card/Music/")
                          (android-p "~/storage/shared/Music/Music")
                          (t "~/")))
  (listen-lighter-extra-functions '(listen-queue-format-remaining))
  :config
  (require 'listen-queue)
  (listen-mode 1)

  (define-advice vtable--make-keymap (:filter-return (map) elispm/listen)
    (if (not (string-prefix-p "*Listen " (buffer-name)))
        map
      (let ((mode-map (intern-soft (format "%s-map" major-mode))))
        (when (boundp mode-map)
          (set-keymap-parent map (symbol-value mode-map))))
      (use-local-map map)
      (make-sparse-keymap)))
  :general-config
  (normal-mode-major-mode
    :keymaps     '(vtable-map)
    "RET"        (general-key "RET" :state 'emacs)
    "q"          (general-key "q"   :state 'emacs)
    "x"          (general-key "C-k" :state 'emacs)
    "R"          (general-key "R"   :state 'emacs)
    "!"          (general-key "!"   :state 'emacs)
    "gr"         (general-key "g"   :state 'emacs)
    "g?"         (general-key "?"   :state 'emacs))
  (normal-mode-major-mode
    :major-modes '(listen-queue-mode t)
    :keymaps     '(listen-queue-mode-map)
    "p"          'listen-pause
    "P"          (general-key "C-y" :state 'emacs)
    "J"          (general-key "j"   :state 'emacs)
    "L"          (general-key "l"   :state 'emacs)
    "i"          (general-key "m"   :state 'emacs)
    "s"          (general-key "s"   :state 'emacs)
    "o"          (general-key "o"   :state 'emacs)
    "M-j"        (general-key "N"   :state 'emacs)
    "M-k"        (general-key "P"   :state 'emacs))
  (normal-mode-major-mode
    :major-modes '(listen-library-mode t)
    :keymaps     '(listen-library-mode-map)
    "RET"        'listen-library-play
    "a"          'listen-library-to-queue
    "gr"         'listen-library-revert
    "g?"         'listen-menu
    "J"          'listen-library-jump
    "i"          'listen-library-view-track
    "!"          'listen-library-shell-command))

;; ytr config =======================================
;; ==================================================

(use-package ytr
  :straight (ytr
             :host github
             :repo "xenodium/ytr"
             :branch "main")
  :commands (ytr
             ytr-toggle-play
             ytr-next
             ytr-previous
             ytr-add-channel
             ytr-remove-channel
             ytr-play-track
             ytr-play-channel
             ytr-open-in-browser
             ytr-exit)
  :defer t
  :general-config
  (normal-mode-major-mode
    :major-modes '(ytr-mode t)
    :keymaps     '(ytr-mode-map)
    "p"          'ytr-toggle-play
    "gj"         'ytr-next
    "gk"         'ytr-previous
    "H"          'ytr-seek-backward
    "L"          'ytr-seek-forward
    "TAB"        'ytr-forward-button
    "<backtab>"  'ytr-backward-button
    "a"          'ytr-add-channel
    "x"          'ytr-remove-channel
    "/"          'ytr-play-track
    "c"          'ytr-play-channel
    "o"          'ytr-open-in-browser
    "q"          'ytr-quit
    "Q"          'ytr-exit))

;; Streamlink config ================================
;; ==================================================

(use-package streamlink
  :defer t
  :custom
  (streamlink-player "mpv")
  (streamlink-opts "--player-args '--no-video'"))

(use-package train-time
  :straight (train-time :type git
                        :host github
                        :repo "jeongsoolee09/train-time.el"
                        :branch "main"
                        :protocol ssh)
  :custom
  (train-time-home "701")              ; Flushing-Main St
  (train-time-work "725")              ; Times Sq-42 St (7)
  ;; (train-time-osm-terminal 'geo)    ; open a map app instead of a browser in Termux
  :bind (("C-c T t" . train-time)
         ("C-c T m" . train-time-map)
         ("C-c T h" . train-time-home-to-work)
         ("C-c T w" . train-time-work-to-home)
         ("C-c T a" . train-time-alerts)))


;; XKCD config ======================================
;; ==================================================

(use-package xkcd
  :defer t
  :general-config
  (normal-mode-major-mode
    :major-modes '(xkcd-mode t)
    :keymaps     '(xkcd-mode-map)
    "j"          'xkcd-next
    "k"          'xkcd-prev
    "h"          'xkcd-prev
    "l"          'xkcd-next
    "q"          'xkcd-kill-buffer
    "r"          'xkcd-rand
    "e"          'xkcd-open-explanation-browser
    "w"          'xkcd-open-browser
    "o"          'xkcd-open-browser
    "b"          'xkcd-open-browser
    "a"          'xkcd-alt-text
    "t"          'xkcd-alt-text
    "l"          'xkcd-get-latest
    "L"          'xkcd-get-latest-cached))

;; TRAMP config =====================================
;; ==================================================

(use-package tramp
  :straight (:type built-in)
  :defer t
  :custom
  (tramp-copy-size-limit 10000000)
  (tramp-inline-compress-start-size 10000000)
  :config
  (setq vc-handled-backends '(Git)))

;; killing ==========================================
;; ==================================================

;; TODO
(setq select-enable-clipboard t
      select-enable-primary t
      save-interprogram-paste-before-kill t
      mouse-yank-at-point t)

(evil-define-key 'insert 'global-map (kbd "C-h") 'backward-delete-char)

;; Tetris config ====================================
;; ==================================================

(use-package tetris
  :straight nil
  :defer t
  :general-config
  ;; evil-collection starts tetris in normal state, whose bindings (m, i, n...)
  ;; shadow plain tetris-mode-map keys. SPC stays the global leader.
  (normal-mode-major-mode
    :keymaps '(tetris-mode-map)
    "q"   'tetris-end-game
    "h"   'tetris-move-left
    "j"   'tetris-move-down
    "k"   'tetris-rotate-next
    "l"   'tetris-move-right
    "i"   'tetris-rotate-prev
    "m"   'tetris-move-bottom
    "n"   'tetris-start-game
    "u"   'elispm/tetris-undo)
  ;; The buffer switches to `tetris-null-map' on game over.
  (normal-mode-major-mode
    :keymaps '(tetris-null-map)
    "n"   'tetris-start-game
    "u"   'elispm/tetris-undo)
  :config
  (defvar-local elispm/tetris-undo-stack nil
    "Snapshots taken right before each placement, newest first.")

  (defun elispm/tetris-snapshot ()
    "Push the state before the falling piece lands."
    (tetris-erase-shape)
    (let ((cells (make-vector (* tetris-width tetris-height) 0)))
      (dotimes (y tetris-height)
        (dotimes (x tetris-width)
          (aset cells (+ x (* y tetris-width))
                (gamegrid-get-cell (+ tetris-top-left-x x)
                                   (+ tetris-top-left-y y)))))
      (push (list cells tetris-shape tetris-next-shape
                  (copy-sequence tetris--bag)
                  tetris-n-shapes tetris-n-rows tetris-score)
            elispm/tetris-undo-stack))
    (tetris-draw-shape))

  (defun elispm/tetris-undo ()
    "Undo the last block placement, putting that piece back at the top."
    (interactive nil tetris-mode)
    (let ((snap (pop elispm/tetris-undo-stack)))
      (unless snap
        (user-error "Nothing to undo"))
      (pcase-let ((`(,cells ,shape ,next ,bag ,n-shapes ,n-rows ,score) snap))
        (dotimes (y tetris-height)
          (dotimes (x tetris-width)
            (gamegrid-set-cell (+ tetris-top-left-x x)
                               (+ tetris-top-left-y y)
                               (aref cells (+ x (* y tetris-width))))))
        (setq tetris-shape shape
              tetris-next-shape next
              tetris--bag bag
              tetris-n-shapes n-shapes
              tetris-n-rows n-rows
              tetris-score score
              tetris-rot 0
              tetris-pos-x (/ (- tetris-width (tetris-shape-width)) 2)
              tetris-pos-y 0)
        (tetris-draw-shape)
        (tetris-draw-next-shape)
        (tetris-update-score)
        (unless (tetris-active-p)
          (use-local-map tetris-mode-map)
          (gamegrid-start-timer (or (tetris-get-tick-period)
                                    tetris-default-tick-period)
                                'tetris-update-game)))))

  (advice-add 'tetris-shape-done :before #'elispm/tetris-snapshot)
  (advice-add 'tetris-reset-game :before
              (lambda () (setq elispm/tetris-undo-stack nil))))

;; proced config ====================================
;; ==================================================

(use-package proced
  :straight nil
  :defer  t
  :custom
  (proced-auto-update-flag t)
  (proced-goal-attribute nil)
  (proced-show-remote-processes t)
  (proced-enable-color-flag t)
  (proced-format 'custom)
  :config
  (add-to-list
   'proced-format-alist
   '(custom user pid ppid sess tree pcpu pmem rss start time state (args comm))))

;; Prodigy config ===================================
;; ==================================================

(use-package prodigy
  :defer t)

;; Fun! =============================================
;; ==================================================

(use-package speed-type :defer t)
(use-package typit
  :defer t)

;; Ledger ===========================================
;; ==================================================

(use-package hledger-mode
  :mode ("\\.journal\\'" "\\.hledger\\'")
  :hook (hledger-view-mode
         .
         (lambda ()
           (run-with-timer 1 nil
                           (lambda ()
                             (when (equal hledger-last-run-command
                                          "balancesheet")
                               ;; highlight frequently changing accounts
                               (highlight-regexp "^.*\\(savings\\|cash\\).*$")
                               (highlight-regexp "^.*credit-card.*$"
                                                 'hledger-warning-face)))))))

;; (use-package hledger-input
;;   :after hledger-mode
;;   :config
;;   (setq hledger-input-buffer-height 20))

(use-package flycheck-hledger
  :after hledger-mode)

;; Patchups =========================================
;; ==================================================

(use-package el-patch
  :config
  (el-patch-feature streamlink)
  (with-eval-after-load 'streamlink
    (el-patch-defun streamlink-open (url &optional size opts no-erase msg)
      "Opens the stream at URL using the Streamlink program.
Optional argument SIZE Size of the stream.
Optional argument OPTS Options for streamlink.
Optional argument NO-ERASE Erase old buffer.
Optional argument MSG First message shown in buffer."
      (let* ((cmd  (executable-find streamlink-binary))
             (size (or size streamlink-size ""))
             (opts (or opts streamlink-opts ""))
             (opts (if streamlink-player
                       (concat streamlink-opts " --player \""
                               streamlink-player "\"")
                     opts))
             (cmd  (when cmd (format (el-patch-swap
                                       "%s %s %s %s"
                                       "%s %s '%s' %s") ; quote the stream link
                                     cmd opts url size)))
             (buff (when cmd (get-buffer-create "*streamlink*")))
             (msg  (or msg "# Opening stream...\n")))
        (if cmd
            (with-current-buffer buff
              (switch-to-buffer buff)
              (unless (eq major-mode 'streamlink-mode)
                (streamlink-mode))
              (let ((inhibit-read-only t))
                (when (not no-erase)
                  (erase-buffer))
                (insert (propertize msg 'face 'font-lock-comment-face))
                (let ((proc (start-process-shell-command cmd buff cmd)))
                  (setq streamlink-process proc
                        streamlink-url url
                        streamlink-current-size size
                        header-line-format
                        `(:eval (funcall ',streamlink-header-fn
                                         ,@streamlink-header-fn-args)))
                  (set-process-filter proc 'streamlink--filter)
                  (set-process-sentinel proc 'streamlink--sentinel))
                nil))
          (message "Could not locate the streamlink program.")))))
  (el-patch-feature ytr)
  (with-eval-after-load 'ytr
    (defun elispm/ytr-youtube-video-p (url)
      "Return non-nil when URL is a single YouTube video, outside a playlist or mix."
      (let* ((parsed (url-generic-parse-url url))
             (path-and-query (url-path-and-query parsed)))
        (and (not (ytr--youtube-playlist-p url))
             (or (equal (url-host parsed) "youtu.be")
                 (string-match-p "\\`/\\(?:live\\|shorts\\)/"
                                 (or (car path-and-query) ""))
                 (map-contains-key
                  (url-parse-query-string (or (cdr path-and-query) ""))
                  "v")))))
    (el-patch-cl-defun ytr--youtube-track-from-json (&key json channel-id)
      "Build a track alist from a yt-dlp entry JSON and CHANNEL-ID.

JSON is an alist parsed with `:object-type \\='alist' (snake-case
keys).  For example, given JSON with `id', `title' and `categories'
set to \\='(\"Music\"), returns a track alist whose `:music-p' is t."
      (ytr--make-track
       :id         (map-elt json 'id)
       :title      (map-elt json 'title)
       :duration   (map-elt json 'duration)
       :url        (el-patch-wrap 2 0
                     (or (map-elt json 'webpage_url)
                         (map-elt json 'url)))
       :channel-id channel-id
       :music-p    (ytr--youtube-music-p json)
       :artist     (map-elt json 'artist)
       :track-name (map-elt json 'track)
       :album      (map-elt json 'album)))
    (el-patch-defun ytr--youtube-listing-url (url)
      "Return the yt-dlp listing URL for URL.

Channel URLs target their Videos tab, since the default tab need not
list every upload.  Playlist and mix URLs are used as-is, since
appending a path would corrupt the query (see `ytr--youtube-playlist-p').

For example:

  (ytr--youtube-listing-url \"https://www.youtube.com/@TOKYOECHOSOUNDS\")
  => \"https://www.youtube.com/@TOKYOECHOSOUNDS/videos\"

  (ytr--youtube-listing-url \"https://www.youtube.com/playlist?list=PL123\")
  => \"https://www.youtube.com/playlist?list=PL123\""
      (cond ((ytr--youtube-playlist-p url) url)
            (el-patch-add ((elispm/ytr-youtube-video-p url) url))
            ((string-suffix-p "/videos" url) url)
            (t (concat url "/videos"))))
    (el-patch-cl-defun ytr--youtube-fetch-channel (&key url)
      "Fetch the channel at URL via yt-dlp and return a channel alist.

The channel's `:tracks' holds its video listing (flat, cheap fields
only) as an ordered id->track alist.  The channel name, owning account
and playlist title are all kept (mixes and playlists lack some), and
`ytr--channel-name' chooses among them at render time.  The id falls
back to the playlist id, which keys the channel.  Signals an error when
yt-dlp is missing or fails."
      (unless (executable-find "yt-dlp")
        (error "Cannot find yt-dlp in `exec-path'"))
      (with-temp-buffer
        (unless (zerop (call-process "yt-dlp" nil (list t nil) nil
                                     "--flat-playlist" "--dump-single-json"
                                     (ytr--youtube-listing-url url)))
          (error "Failed to fetch %s with yt-dlp" url))
        (goto-char (point-min))
        (let* ((json (json-parse-buffer :object-type 'alist :array-type 'list
                                        :null-object nil :false-object nil))
               (playlist (ytr--youtube-playlist-p url))
               (el-patch-add (video (equal (map-elt json '_type) "video")))
               (id (if (el-patch-swap playlist (or playlist video))
                       (map-elt json 'id)
                     (or (map-elt json 'channel_id) (map-elt json 'id)))))
          (ytr--make-channel
           :id id
           :name (map-elt json 'channel)
           :uploader (or (map-elt json 'uploader) (map-elt json 'playlist_uploader))
           :title (map-elt json 'title)
           :url url
           :kind (el-patch-swap
                   (if playlist 'playlist 'channel)
                   (cond (playlist 'playlist)
                         (video 'video)
                         (t 'channel)))
           :tracks (seq-map (lambda (entry)
                              (let ((track (ytr--youtube-track-from-json
                                            :json entry :channel-id id)))
                                (cons (map-elt track :id) track)))
                            (el-patch-swap
                              (map-elt json 'entries)
                              (if video
                                  (list json)
                                (map-elt json 'entries)))))))))
  (el-patch-feature ready-player)
  (with-eval-after-load 'ready-player
    (el-patch-defun ready-player-file-name-handler (operation &rest args)
      "Suppress `insert-file-contents' OPERATION with ARGS.

`ready-player-mode' doesn't need to load files into the buffer.

Note: This function needs to be added to `file-name-handler-alist'."
      (pcase operation
        ((el-patch-swap
           'insert-file-contents
           (and 'insert-file-contents (guard (nth 1 args))))
         (cl-destructuring-bind (filename visit _beg _end _replace) args
           (when visit
             (setq buffer-file-name filename))
           (list buffer-file-name (point-max))))
        ('file-attributes
         (let* ((file-name-handler-alist nil)
                (attributes (apply #'file-name-non-special
                                   (append (list operation) args))))
           (unless attributes
             (user-error "Are you creating a new %s file? Turn ready-player-mode off for editing"
                         (or (file-name-extension (car args))
                             (error "Unrecognized file type %s" (file-name-nondirectory (car args))))))
           (setf (nth 7 attributes) 0)
           attributes))
        (_ (let ((inhibit-file-name-handlers
                  (cons #'ready-player-file-name-handler
                        (and (eq inhibit-file-name-operation operation)
                             inhibit-file-name-handlers)))
                 (inhibit-file-name-operation operation))
             (apply operation args)))))))

;; Misc =============================================
;; ==================================================

(setq-default indent-tabs-mode nil	; Noooooooo please!
              standard-indent 2
              tab-width 2
              line-spacing 0.1)       ; my eyeeees

(put 'narrow-to-region 'disabled nil)   ; I need it

(defun display-startup-echo-area-message ()
  (message (prin1-to-string life-1)))

(use-package autorevert
  :straight (:type built-in)
  :defer 1
  :config
  (global-auto-revert-mode))

(use-package restart-emacs
  :defer t
  :general
  (global-leader
    "qr" 'restart-emacs))

;; Per-user customizations ==========================
;; ==================================================

(load (expand-file-name "~/.emacs-local.el") :noerror)

;; early-init.el turns GC off; gcmh turns it back on once startup is done, then
;; keeps the threshold high while I'm typing and collects when I go idle.
;; Settings are Doom's.
(use-package gcmh
  :hook (emacs-startup . gcmh-mode)
  :custom
  (gcmh-idle-delay 'auto)
  (gcmh-auto-idle-delay-factor 10)
  (gcmh-high-cons-threshold (* 64 1024 1024))
  (gcmh-low-cons-threshold elispm/gc-cons-threshold)
  :config
  ;; gcmh only manages the threshold.
  (setq gc-cons-percentage elispm/gc-cons-percentage))

(message "config loaded!")

;; config end =======================================
;; ==================================================
