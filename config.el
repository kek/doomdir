;;; DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!

;;; Doom default keybindings
;; https://github.com/doomemacs/doomemacs/blob/develop/modules/config/default/+evil-bindings.el

;;; Doom Emacs Workflows
;; https://noelwelsh.com/posts/doom-emacs/

;;; Detta är en headline enligt imenu.
;; Detta också.
;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Comment-Tips.html

;;; Wishlist
;; allt från space-map på § eller nåt...
;; töm C-c-map
;; § b som buffer-meny
;; § h som hjälp
;; § <spc> för att byta mellan buffrar

;; kanske stäng av smooth-scroll innan scroll. advice?
;;
;; i evil-mode, ta bort keybindings som kommer från vanliga emacs... t ex M-v, M-x...?
;; M-< M-> C-l

;; lsp-workspace-folders-add

;; GUI-launched Emacs doesn't inherit Fish's Homebrew PATH. Native modules
;; (e.g. vterm) need CMake and other build tools from Homebrew.
(when (and (eq system-type 'darwin)
           (file-directory-p "/opt/homebrew/bin"))
  (add-to-list 'exec-path "/opt/homebrew/bin")
  (let ((go-bin (expand-file-name "~/go/bin")))
    (add-to-list 'exec-path go-bin)
    (setenv "PATH" (concat go-bin path-separator (getenv "PATH"))))
  (unless (member "/opt/homebrew/bin" (split-string (getenv "PATH") path-separator t))
    (setenv "PATH" (concat "/opt/homebrew/bin" path-separator (getenv "PATH")))))

;; Make tools installed through asdf available, ahead of Homebrew's versions.
(let ((asdf-shims (expand-file-name "shims" (or (getenv "ASDF_DATA_DIR") "~/.asdf"))))
  (when (file-directory-p asdf-shims)
    (add-to-list 'exec-path asdf-shims)
    (unless (member asdf-shims (split-string (getenv "PATH") path-separator t))
      (setenv "PATH" (concat asdf-shims path-separator (getenv "PATH"))))))

;; Zig 0.16's bundled libc++ fails to compile against the macOS 27 SDK
;; ("use of undeclared identifier 'INFINITY'"). Targeting an explicit macOS
;; version makes Zig use its own libc headers instead of the native SDK.
(when (and (eq system-type 'darwin)
           (string-prefix-p "aarch64" system-configuration))
  (setq ghostel-module-compile-command
        "zig build --prefix %s -Doptimize=ReleaseFast -Dcpu=baseline -Dtarget=aarch64-macos.15.0"))

;; Doom's so-long check only runs after the major mode has started, but
;; web-mode fontifies the whole buffer on startup and hangs on huge lines
;; (e.g. base64 blobs in exported HTML). Pick so-long-mode before any
;; auto-mode-alist entry gets a chance.
(defun my-file-has-long-lines-p ()
  (and buffer-file-name
       (require 'so-long nil t)
       (> (cadr (buffer-line-statistics)) so-long-threshold)))
(add-to-list 'magic-mode-alist '(my-file-has-long-lines-p . so-long-mode))

(add-load-path! doom-user-dir)
(require 'helpers)

;; EYG text sources; leave .eyg.json files in JSON mode.
(use-package! eyg-mode
  :mode "\\.eyg\\'")

;; Let Pi's saved project trust decisions govern Pilish's RPC sessions.
;; Pilish otherwise starts Pi with --approve for every project.
(use-package! pilish
  :commands pilish
  :init
  (setq pilish-executable (let ((local-pi (expand-file-name "~/bin/pi")))
                            (if (file-executable-p local-pi)
                                (list local-pi)
                              '("pi")))
        pilish-project-trust-policy 'default))

(use-package! micropub
  :load-path "~/src/homepage/tools/emacs"
  :commands (micropub-list micropub-new micropub-open))

(use-package himalaya
  :if (file-exists-p "~/src/x/himalaya-emacs")
  :load-path "~/src/x/himalaya-emacs")

(defun my/himalaya-open-account (account)
  "Open the default Himalaya folder for ACCOUNT."
  (require 'himalaya)
  (setq himalaya-account account
        himalaya-folder nil
        himalaya-page 1)
  (himalaya))

(defun my/himalaya-kalle ()
  "Open the Kalle account in Himalaya."
  (interactive)
  (my/himalaya-open-account "kalle"))

(defun my/himalaya-gmail ()
  "Open the Gmail account in Himalaya."
  (interactive)
  (my/himalaya-open-account "gmail"))

(global-set-key (kbd "C-c h") #'himalaya)

(after! himalaya
  (define-key himalaya-list-envelopes-mode-map (kbd "G") #'my/himalaya-gmail)
  (define-key himalaya-list-envelopes-mode-map (kbd "K") #'my/himalaya-kalle)
  (after! which-key
    (which-key-add-keymap-based-replacements himalaya-list-envelopes-mode-map
      "G" "Open Gmail account"
      "K" "Open Kalle account")))

(after! which-key
  (which-key-add-key-based-replacements "C-c h" "Himalaya"))

(setq my-is-wsl (and (equal (system-name) "potato")
                     (equal system-type 'gnu/linux))
      my-is-mac (equal system-type 'darwin)
      my-is-windows (equal system-type 'windows-nt)
      my-is-linux (and window-system
                       (not my-is-wsl)
                       (not my-is-windows)
                       (not my-is-mac))
      my-is-linux-4k (and my-is-linux (member (downcase (system-name)) '("something")))
      my-font-size-windows 24
      my-font-size-wsl 22
      my-font-size-linux 15
      my-font-size-linux-4k 15
      my-font-size-mac 15
      my-preferred-font-size (cond (my-is-wsl my-font-size-wsl)
                                   (my-is-windows my-font-size-windows)
                                   (my-is-linux-4k my-font-size-linux-4k)
                                   (my-is-mac my-font-size-mac)
                                   (t my-font-size-linux)))

(when my-is-windows
  (setq user-home-directory (replace-regexp-in-string "\\\\" "/" (getenv "USERPROFILE"))
        src-directory (cond ((equal (downcase (system-name)) "xps13") "C:/Users/kalle/src")
                            ((equal (downcase (system-name)) "potato") "C:/src")
                            (t (message "unknown computer") "C:/src"))
        find-program "C:/Scoop/shims/gfind.exe"
        projectile-indexing-method 'native)
  (set-selection-coding-system 'utf-16-le)
  (set-clipboard-coding-system 'utf-16-le)
  (after! copilot
    (setq copilot-node-executable "C:/Scoop/apps/nvm/current/nodejs/nodejs/node.exe")))
;; https://stackoverflow.com/questions/24904208/emacs-windows-org-mode-encoding
;; (modify-coding-system-alist 'file "" 'utf-8-unix))

(when (not my-is-windows)
  (setq user-home-directory "~")
  (setq src-directory "~/src")
  (after! copilot
    (setq copilot-node-executable "~/.asdf/shims/node"
          copilot-max-char 1000000)))

;; (require 'org-roam)
;; (require 'org-roam-protocol)
;; vibrant, laserwave, moonlight, wilmersdorf
;; (setq my-windows-theme 'doom-sourcerer)
(setq my-windows-theme 'doom-wilmersdorf)
(setq my-mac-theme 'doom-moonlight) ; doom-moonlight, doom-sourcerer, doom-dark+
(setq my-linux-theme 'doom-moonlight)
(setq my-wsl-theme 'doom-flatwhite)
;; (setq my-windows-theme 'doom-earl-grey)

(defun my-choose-theme ()
  (cond (my-is-wsl my-wsl-theme)
        (my-is-linux my-linux-theme)
        (my-is-windows my-windows-theme)
        (my-is-mac my-mac-theme)
        (t 'doom-opera)))

(setq warning-suppress-types '(defvaralias))
(if window-system
    (progn
      ;; (setq doom-dark+-blue-modeline t)
      ;; (setq doom-dark+-padded-modeline t)
      ;; (setq my-theme 'doom-dark+)
                                        ; (setq doom-sourcerer-brighter-modeline t)
      (setq doom-sourcerer-padded-modeline t)
      ;; (setq my-theme 'doom-sourcerer)
      ;; (setq my-theme 'doom-earl-grey)
      (setq my-theme (my-choose-theme))
      ;; (setq doom-Iosvkem-padded-modeline t)
      ;; (setq my-theme 'doom-Iosvkem)
      ) ; Fit with menu bar color "Materia" vibrant, dark+, badger? ... sourcerer
  (setq my-theme 'doom-opera))


;; Does not seem to work in KDE

(when (equal system-type 'gnu/linux)
  (defun my-fix-title-bar ()
    (if (and (not my-is-wsl)
             window-system)
        (frame-hide-title-bar-when-maximized (selected-frame))))
  (remove-hook 'after-save-hook #'my-fix-title-bar)
  (defadvice doom-modeline-window-size-change-function (after my-fix-title-bar activate)
    (my-fix-title-bar)))

(setq mac-option-key-is-meta nil
      mac-command-key-is-meta t
      mac-command-modifier 'meta
      mac-option-modifier 'none
      ;; mac-command-modifier 'super
      )

(when window-system
  (let ((font-size my-preferred-font-size))
    (when (equal system-type 'windows-nt)
      (setq doom-theme (my-choose-theme))
      (setq doom-font (font-spec :family "Hack NF" :size font-size)
            doom-variable-pitch-font (font-spec :family "Ebrima" :size (+ font-size 2))
            doom-big-font (font-spec :family "Hack NF" :size (+ font-size 8))))
    (when (equal system-type 'darwin)
      ;; (toggle-frame-maximized)
      (setq woman-manpath '("/opt/homebrew/share/man"
                            "/usr/share/man"
                            "/usr/local/share/man"
                            "/Applications/kitty.app/Contents/Resources/man"))

      (setq doom-theme (my-choose-theme))
      (setq doom-font (font-spec :family "FiraCode Nerd Font Mono" :size font-size)
            doom-variable-pitch-font (font-spec :family "Arial" :size (+ font-size 2))
            doom-big-font (font-spec :family "FiraCode Nerd Font Mono" :size (+ font-size 8)))
      ;; (defun +default/man-or-woman ()
      ;;   "Invoke `man' because `woman' does not work on MacOS (my change).

      ;;   `man -k \"^\"` is very slow on MacOS, which is what `Man-completion-table'
      ;;   uses to generate `completing-read' candidates."
      ;;   (interactive)
      ;;   (call-interactively #'man))
      ;; (setq frame-inhibit-implied-resize t)

      (setq default-frame-alist '((width . 140) (height . 45)))
      ;; (set-frame-size (selected-frame) 100 45)
      (set-frame-position (selected-frame) 100 75))

    (when (equal system-type 'gnu/linux)
      (setq doom-font (font-spec :family "FiraCode Nerd Font Mono" :size font-size)
            doom-big-font (font-spec :family "FiraCode Nerd Font Mono" :size (+ font-size 4))
            doom-variable-pitch-font (font-spec :fddamily "Literata" :weight 'semi-bold)
            ;; doom-variable-pitch-font (font-spec :family "Source Serif 4" :size (+ font-size 4))
            doom-theme (my-choose-theme)) ; doom-acario-light, dichromacy
      (when (and (not my-is-wsl)
                 (equal emacs-version "29.1"))
        (global-set-key (kbd  "<Launch6>") (lambda () (interactive) (insert "ä")))
        (global-set-key (kbd  "<Launch7>") (lambda () (interactive) (insert "å")))
        (global-set-key (kbd  "<Launch8>") (lambda () (interactive) (insert "ö")))
        (global-set-key (kbd  "<Launch9>") (lambda () (interactive) (insert "é")))
        (global-set-key (kbd  "S-<Launch6>") (lambda () (interactive) (insert "Ä")))
        (global-set-key (kbd  "S-<Launch7>") (lambda () (interactive) (insert "Å")))
        (global-set-key (kbd  "S-<Launch8>") (lambda () (interactive) (insert "Ö")))
        (global-set-key (kbd  "S-<Launch9>") (lambda () (interactive) (insert "É")))
        ;; (menu-bar-mode)
        (setq-default line-spacing 0)
        ;; (pixel-scroll-precision-mode)
        ;; (setq pixel-scroll-precision-interpolate-page nil)
        ;; (define-key pixel-scroll-precision-mode-map (kbd "C-v") #'pixel-scroll-interpolate-down)
        ;; (define-key pixel-scroll-precision-mode-map (kbd "M-v") #'pixel-scroll-interpolate-up)
        ;; (message "Pixel scroll precision mode is almost great!")
        (setq default-frame-alist '((width . 140) (height . 45)))
        ))))

;; (add-hook 'hl-line-mode-hook
;;           (lambda ()
;;             (set-face-attribute 'hl-line nil :background "#f5f5fc")))

(unless window-system
  (setq doom-theme 'doom-opera)
  ;; (load-theme 'doom-opera)
  (add-hook 'hl-line-mode-hook
            (lambda ()
              (global-hl-line-mode -1))))

;; opera-light nord-light homage-white tomorrow-day doom-acario-light
;; doom-homage-black doom-oceanic-next doom-outrun-electric flatwhite laserwave
;; manegarm leuven

(setq org-directory (cond (my-is-windows (concat user-home-directory "//org/pages"))
                          (t (concat user-home-directory "/org/pages"))))
;; Jag tror detta gör Emacs mycket långsam
;; "/mnt/c/Users/karle/Documents/org/pages"
(setq org-roam-directory org-directory)

(require 'org-roam)
(setq org-roam-mode-sections
      (list #'org-roam-backlinks-section
            #'org-roam-reflinks-section
            ;; #'org-roam-unlinked-references-section
            ))

(setq display-line-numbers-type nil)
;; (remove-hook! '(prog-mode-hook text-mode-hook conf-mode-hook)
;;               #'display-line-numbers-mode)

(setq company-global-modes '(not org-mode erc-mode circe-mode message-mode help-mode gud-mode vterm-mode ghostel-mode))

;; Here are some additional functions/macros that could help you configure Doom:
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.

;; https://github.com/rust-analyzer/rust-analyzer/issues/6686

(defmacro my-use-package-if-exists (package-name package-path)
  `(if (file-exists-p ,package-path)
       (use-package ,package-name :load-path ,package-path)))

(my-use-package-if-exists gleam-mode "~/src/gleam-mode")

(use-package mixed-pitch
  ;; :hook
  ;; ;; If you want it in all text modes:
  ;; (text-mode . mixed-pitch-mode)
  ;; :config
  ;; (set-face-attribute 'default nil :font "Hack" :height 160)
  ;; (set-face-attribute 'fixed-pitch nil :font "Hack")
  ;; (set-face-attribute 'variable-pitch nil :font "DejaVu Sans")
  )
(add-hook 'mixed-pitch-mode-hook #'solaire-mode-reset)

;; (use-package org-modern
;;   :config
;;   ;; (setq org-modern-hide-stars t)
;;   (setq org-modern-table nil)
;;   (global-org-modern-mode))
(after! deft
  (setq deft-directory org-directory))

(use-package org-bullets)

(defun my-org-margins ()
  (setq left-margin-width 6)
  (setq right-margin-width 6)
  ;; (set-window-buffer nil (current-buffer))
  )

;; (push '(left-fringe 20) default-frame-alist)
;; (after! git-gutter
;;   (push 'org-mode git-gutter:disabled-modes))

(defun my-disable-hl-line-mode ()
  (hl-line-mode -1))

(use-package company-posframe
  :config
  (company-posframe-mode 1))

(use-package! gleam-ts-mode
  :hook (gleam-ts-mode . lsp-deferred)
  :config
  ;; setup formatter to be used by `SPC c f`
  (after! apheleia
    (setf (alist-get 'gleam-ts-mode apheleia-mode-alist) 'gleam)
    (setf (alist-get 'gleam apheleia-formatters) '("gleam" "format" "--stdin"))))

(after! treesit
  (add-to-list 'auto-mode-alist '("\\.gleam$" . gleam-ts-mode)))

(after! gleam-ts-mode
  (unless (treesit-language-available-p 'gleam)
    ;; compile the treesit grammar file the first time
    (gleam-ts-install-grammar)))

;; Don't load eglot at startup: its defcustoms call `char-displayable-p', which
;; has segfaulted GUI Emacs when run before the initial frame is fully set up.
(after! eglot
  ;; Replace the default LSP server with ELP
  (setopt eglot-server-programs
          (cons '(erlang-mode . ("elp" "server"))
                (assq-delete-all 'erlang-mode eglot-server-programs))))

(add-hook 'css-mode-hook #'my-disable-hl-line-mode)

(after! org
  (define-key org-mode-map (kbd "<f9>") #'org-refile)
  (define-key org-mode-map (kbd "C-<f9>") #'+org/refile-to-last-location)
  (add-hook 'org-mode-hook #'my-face-adjustments)
  (add-hook 'org-mode-hook #'my-disable-hl-line-mode)
  ;; (add-hook 'org-mode-hook #'my-org-margins)
  (setq org-cycle-emulate-tab nil
        ;; org-hide-emphasis-markers t
        org-startup-with-inline-images t
        org-image-actual-width '(300))
  (setq org-startup-indented t
        ;; org-bullets-bullet-list '(" ") ;; no bullets, needs org-bullets package
        org-ellipsis "  " ;; folding symbol
        org-pretty-entities t
        org-hide-emphasis-markers t
        ;; show actually italicized text instead of /italicized text/
        org-agenda-block-separator ""
        org-fontify-whole-heading-line t
        org-fontify-done-headline t
        org-fontify-quote-and-verse-blocks t
        )

  ;; TODO Clean input of unknown characters
  (add-to-list 'org-capture-templates
               `("L" "Protocol Link" entry (file+headline ,(concat org-directory "/" "notes.org") "Inbox")
                 "* [[%:link][%:description]] %U%?" :prepend t :immediate-finish t :jump-to-captured t) t)
  ;; (add-to-list 'org-capture-templates
  ;;              `("P" "Protocol" entry (file+headline ,(concat org-directory "/" "notes.org") "Inbox")
  ;;                "* %^{Title}\nSource: %u, %c\n #+BEGIN_QUOTE\n%i\n#+END_QUOTE\n\n\n%?" :prepend t) t)
  )

(defun my-file-description ()
  (let* ((home-with-slash (concat (getenv "HOME") "/"))
         (project-or-home (if (projectile-project-root)
                              (let ((project-name
                                     (upcase
                                      (car (last
                                            (split-string (projectile-project-root) "/" t))))))
                                (concat project-name " - "))
                            "HOME - "))
         (home-or-project (or (projectile-project-root)
                              home-with-slash)))
    (if (eq buffer-file-name nil)
        (buffer-name)
      (s-replace home-or-project project-or-home (buffer-file-name)))))

(if (or (equal system-type 'gnu/linux) (equal system-type 'windows-nt) (equal system-type 'darwin))
    (progn
      (setq mouse-wheel-progressive-speed nil
            mouse-wheel-scroll-amount '(1 ((shift) . 1) ((control))))))

(setq lsp-rust-analyzer-diagnostics-disabled ["unresolved-proc-macro"]
      ;; lsp-elixir-local-server-command
      ;; (if (equal system-type 'windows-nt)
      ;;     (concat src-directory "/elixir-ls/release/language_server.bat")
      ;;   (concat src-directory "/elixir-ls/release/language_server.sh"))

      ;; frame-title-format `("%f – Doom Emacs (" ,(symbol-name system-type) ")")
      frame-title-format `(:eval (my-file-description))
      sentence-end-double-space nil

      ;; dired-omit-files "\\`[.]?#\\|\\`[.]\\'\\|^\\.DS_Store\\'\\|^\\.project\\(?:ile\\)?\\'\\|^\\.\\(?:svn\\|git\\)\\'\\|^\\.ccls-cache\\'\\|\\(?:\\.js\\)?\\.meta\\'\\|\\.\\(?:elc\\|o\\|pyo\\|swp\\|class\\)\\'"
      dired-omit-files (rx (or (seq bos (opt ".") "#")
                               (seq bos "." eos)
                               (seq bol ".DS_Store" eos)
                               (seq bol ".project" (opt "ile") eos)
                               (seq bol "." (or "svn" "git") eos)
                               (seq bol ".ccls-cache" eos)
                               (seq (opt ".js") ".meta" eos)
                               (seq "." (or "elc" "o" "pyo" "swp" "class") eos)))

      ;; deft-strip-title-regexp (concat "\\(?:"
      ;;                                 "^%+" ; line beg with %
      ;;                                 "\\|^#\\+TITLE: *" ; org-mode title
      ;;                                 "\\|^#\\+title: *" ; org-mode title
      ;;                                 "\\|^[#* ]+" ; line beg with #, * and/or space
      ;;                                 "\\|-\\*-[[:alpha:]]+-\\*-" ; -*- .. -*- lines
      ;;                                 "\\|^Title:[\t ]*" ; MultiMarkdown metadata
      ;;                                 "\\|#+" ; line with just # chars
      ;;                                 "$\\)")
      deft-strip-title-regexp (rx (or (seq bol (one-or-more "%"))
                                      (seq bol "#+TITLE:" (zero-or-more " "))
                                      (seq bol "#+title:" (zero-or-more " "))
                                      (seq bol (one-or-more (any " #*")))
                                      (seq "-*-" (one-or-more alpha) "-*-")
                                      (seq bol "Title:" (zero-or-more (any "\t ")))
                                      (seq (one-or-more "#") eol)))

      ;; deft-strip-summary-regexp (concat "\\("
      ;;                                   "[\n\t]" ;; blank
      ;;                                   "\\|^#\\+[[:upper:]_]+:.*$" ;; org-mode metadata
      ;;                                   "\\|^#\\+[[:lower:]_]+:.*$" ;; org-mode metadata
      ;;                                   "\\)")
      deft-strip-summary-regexp (rx (group (or (any "\t\n")
                                               (seq bol "#+" (one-or-more (any "_" upper)) ":" (zero-or-more nonl) eol)
                                               (seq bol "#+" (one-or-more (any "_" lower)) ":" (zero-or-more nonl) eol)))))

(after! lsp-mode
  (defun ak-lsp-ignore-semgrep-rulesRefreshed (_workspace notification)
    "Ignore semgrep/rulesRefreshed notification."
    (when (equal (lsp-get notification :method) "semgrep/rulesRefreshed")
      (lsp--info "Ignored semgrep/rulesRefreshed notification")
      t)) ;; Return t to indicate the notification is handled

  (advice-add 'lsp--on-notification :before-until #'ak-lsp-ignore-semgrep-rulesRefreshed)
  (setq lsp-client-packages        
        (delq 'lsp-ts-query lsp-client-packages))

  ;; Generated trees that lsp-mode doesn't ignore by default: Gondolin's
  ;; per-project VM state in ~/src/config, Gleam's build output, and
  ;; installed Emacs packages.
  (dolist (dir '("[/\\\\]gondolin[/\\\\]state\\'"
                 "[/\\\\]build[/\\\\]\\(?:dev\\|packages\\)\\'"
                 "[/\\\\]elpa\\'"))
    (add-to-list 'lsp-file-watch-ignored-directories dir)))

;; https://emacs.stackexchange.com/questions/35392/result-of-arithmetic-evaluation-in-buffer-not-echo-area
(defun eval-and-substitute-last-sexp ()
  "Replace sexp before point by result of its evaluation."
  (interactive)
  (let ((result  (pp-to-string (eval (pp-last-sexp) lexical-binding))))
    (delete-region (save-excursion (backward-sexp) (point)) (point))
    (insert result)))

;; apply function to region
;; https://stackoverflow.com/questions/14201740/replace-region-with-result-of-calling-a-function-on-region
;; it doesn't really work for xr because function must take a string and return a string.
(defun apply-function-to-region (fn)
  (interactive "XFunction to apply to region: ")
  (save-excursion
    (let* ((beg (region-beginning))
           (end (region-end))
           (resulting-text
            (funcall
             fn
             (buffer-substring-no-properties beg end))))
      (kill-region beg end)
      (insert resulting-text))))

;; wip
;; doesn't work because it considers surrounding quotes as part of the regexp
(defun apply-xr-to-region ()
  (interactive)
  (apply-function-to-region (lambda (s) (xr-pp-rx-to-str (xr s)))))

;; https://stackoverflow.com/a/43632653
;; (setq dired-omit-files
;;       (rx (or (seq bol (? ".") "#")
;;               (seq bol "." eol)
;;               (seq bol ".." eol)
;;               )))

(after! battery
  (unless (equal "N/A" (battery-format "%L" (funcall battery-status-function)))
    (display-battery-mode)))

(add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
(add-to-list 'auto-mode-alist '("\\.livemd\\'" . markdown-mode))
(add-to-list 'auto-mode-alist '("\\.kdl\\'" . kdl-ts-mode))

(after! treesit
  (add-to-list 'treesit-language-source-alist
               '(kdl "https://github.com/tree-sitter-grammars/tree-sitter-kdl")))

(after! kdl-ts-mode
  (unless (treesit-language-available-p 'kdl)
    ;; compile the treesit grammar file the first time
    (treesit-install-language-grammar 'kdl))
  (setq kdl-ts-mode-indent-offset 4))

(add-to-list 'auto-mode-alist '("\\.nu\\'" . nushell-ts-mode))
(add-to-list 'interpreter-mode-alist '("nu" . nushell-ts-mode))

(after! treesit
  (add-to-list 'treesit-language-source-alist
               '(nu "https://github.com/nushell/tree-sitter-nu")))

(after! nushell-ts-mode
  (unless (treesit-language-available-p 'nu)
    ;; compile the treesit grammar file the first time
    (treesit-install-language-grammar 'nu)))

;; `envrc-global-mode' loops over a snapshot of `buffer-list'. With `envrc-async'
;; nil it blocks on direnv inside that loop, and any buffer killed meanwhile (e.g.
;; by native compilation finishing) aborts it with "Selecting deleted buffer".
;; So don't wait during the loop; opening a file still waits for direnv as usual.
(after! envrc
  (defadvice! my/envrc-global-mode-dont-block-a (fn &rest args)
    :around #'envrc-global-mode
    (let ((envrc-async t))
      (apply fn args))))

(after! flycheck
  (map! :leader
        (:prefix-map ("c" . "code")
                     "x" flycheck-command-map)))

(map! :leader
      (:prefix ("g" . "git")
               "j" #'majutsu))

;; (add-hook 'org-mode-hook #'variable-pitch-mode)
                                        ;(add-hook 'help-mode-hook #'variable-pitch-mode)
;; (add-hook 'helpful-mode-hook #'variable-pitch-mode)
;; (add-hook 'Info-mode-hook #'variable-pitch-mode)

(when i-want-evil ;; Evil mode set
  ;; EVIL
  (message "Evil mode init")
  ;; (defun rename-thing-at-point-in-defun () "" (interactive)
  ;;        (isearch-forward-symbol-at-point)
  ;;        (query-replace)
  ;;        )
  (setq evil-respect-visual-line-mode t)

  (map! :i "<f8>" #'my-copilot-complete)
  (map! :n "<f11>" #'toggle-frame-fullscreen)
  (map! :n "S-<f11>" #'toggle-frame-maximized)
  (map! :n "M-<f11>" #'ns-do-hide-emacs)

  ;; (map! :map '+popup-buffer-mode-map :n "ä" #'+popup/raise)
  ;; (map! :map 'helpful-mode-map :n "ä" #'+popup/raise)
  (map! :n "C-s" #'save-buffer)
  ;; (map! "C-§" #'+popup/toggle)
  ;; (map! "C-½" #'+popup/raise)
  (map! :i "C-s" (lambda () "save" (interactive) (save-buffer) (evil-normal-state)))
  (map! :r "C-s" (lambda () "save" (interactive) (save-buffer) (evil-normal-state)))
  (map! :map 'evil-window-map "C-a" #'ace-window)
  (map! :after company :map company-active-map "C-s"
        (lambda () "save" (interactive)
          (company-abort)
          (save-buffer)
          (evil-normal-state)))
  (map! :after company :map company-active-map "<escape>"
        (lambda () "exit company menu and insert mode" (interactive)
          (company-abort)
          (evil-normal-state)))

  ;; (map! :map doom-leader-map "TAB §" #'+workspace/other)
  ;; (map! :map doom-leader-map "§" #'evil-switch-to-windows-last-buffer)
  (map! :map doom-leader-map "d" #'duplicate-line)
  (map! :map elpher-mode-map "DEL" #'transient-noop)
  ;; (map! :n "<f9>" #'evil-execute-in-emacs-state)
  (map! :n "å" #'evil-execute-in-emacs-state)
  ;; (map! :n "ä" nil)
  (map! :n "C-<left>" #'previous-buffer)
  (map! :n "C-<right>" #'next-buffer)

  (map! :after company :map company-active-map "<return>" #'newline-and-indent)
  (map! :after company :map company-active-map "<tab>" #'company-complete-selection)
  (map! :after company :map company-active-map "<backtab>" #'company-complete-common-or-cycle)

  (defun my-copilot-accept-completion ()
    (interactive)
    (if (symbolp 'copilot-accept-completion)
        (unless (copilot-accept-completion)
          (dabbrev-expand 0)))
    (dabbrev-expand 0))

  (map! :map emacs-lisp-mode-map :n "ö" #'eros-eval-defun)
  (map! :map emacs-lisp-mode-map :ni "C-ö" #'eros-eval-defun)
  (map! :map emacs-lisp-mode-map :n "ä" #'eros-eval-last-sexp)
  (map! :map emacs-lisp-mode-map :ni "C-ä" #'eros-eval-last-sexp)

  ;; (map! :i "å" #'self-insert-command)
  ;; (map! :i "ä" #'self-insert-command)
  (map! :map emacs-lisp-mode-map :ni "<f5>" #'eros-eval-defun)
  (map! :map emacs-lisp-mode-map :ni "C-<f5>" #'eros-eval-last-sexp)

  ;; (map! :map go-mode-map :ni "C-å" (lambda () "" (interactive) (run-in-vterm "go run .; read -P 'Exited, press enter: '; exit")))
  ;; (map! :map rustic-mode-map :ni "C-å" #'rustic-cargo-test)
  ;; (map! :map rustic-mode-map :ni "C-Å" #'rustic-cargo-run)

  ;; (after! copilot
  ;;   (defun my-toggle-eshell-or-copilot-complete () (interactive)
  ;;          (if (eq major-mode 'eshell-mode)
  ;;              (+eshell/toggle nil)
  ;;            (message "Copilot complete")
  ;;            (copilot-complete)))
  ;;   ;; (map! :i "°" 'my-toggle-eshell-or-copilot-complete)
  ;;   ;; (map! :i "½" 'my-toggle-eshell-or-copilot-complete)
  ;;   (map! :vi "§" 'evil-normal-state)
  ;;   ;; (map! :i "C-|" 'copilot-complete)
  ;;   (map! :i "<f8>" 'copilot-complete)
  ;;   (map! :i "C-<f8>" 'copilot-next-completion))

  ;; (use-package! copilot
  ;;   :hook (prog-mode . copilot-mode)
  ;;   :config (progn (setq copilot-idle-delay nil))
  ;;   :bind (("<f8>" . 'my-copilot-complete)
  ;;          ("C-<f8>" . 'copilot-next-completion)
  ;;          ("<f9>" . 'copilot-next-completion)
  ;;          ("C-S-<f8>" . 'copilot-previous-completion)
  ;;          ("S-<f9>" . 'copilot-next-completion)
  ;;          ;; :map copilot-completion-map
  ;;          ("TAB" . 'copilot-accept-completion)))

  (defun my-copilot-complete ()
    (interactive)
    (if (copilot--overlay-visible)
        (copilot-accept-completion)
      (copilot-complete)))

  ;; ("M-<iso-lefttab>" . 'copilot-accept-completion-by-word)
  ;; ("M-<tab>" . 'my-copilot-accept-completion)
  ;; ("M-C-<tab>" . 'copilot-next-completion)))

  ;; (use-package! copilot
  ;;   :hook (prog-mode . copilot-mode)
  ;;   :bind (("C-TAB" . 'copilot-accept-completion-by-word)
  ;;          ("C-<tab>" . 'copilot-accept-completion-by-word)
  ;;          :map copilot-completion-map
  ;;          ("<tab>" . 'copilot-accept-completion)
  ;;          ("TAB" . 'copilot-accept-completion)))

  ;; (which-key-add-key-based-replacements doom-leader-map "SPC n d" "Open notes inbox")
  ;; (map! :map doom-leader-notes-map "D" #'deft)

  ;; Dessa modes får man inte om man först gjort refile till en org-fil och sen öppnar den:
  ;; Eldoc Git-Gutter Org-Indent Undo-Fu-Session Vi-Tilde-Fringe Visual-Line Whitespace
  (defun set-evil-org-if-org () "Set evil-org-mode if not set" nil
         (if (eq major-mode 'org-mode)
             (progn
               ;; (message "Setting evil in org mode in %s!" buffer-file-name)
               (hl-line-mode -1)
               (evil-org-mode))))
  (add-hook 'org-after-refile-insert-hook #'set-evil-org-if-org)
  (add-hook 'find-file-hook #'set-evil-org-if-org)
  (add-hook 'doom-switch-buffer-hook #'set-evil-org-if-org)
  ;; (map! :i "M-<tab>" #'dabbrev-expand)
  (map! :i "<backtab>" #'hippie-expand)
  (map! :i "M-RET" #'hippie-expand)
  (global-set-key (kbd "°") #'+ghostel/toggle)
  ;; (global-set-key (kbd "½") #'+eshell/here)
  (map! :n "g[" #'sp-forward-slurp-sexp)
  (map! :n "g]" #'sp-forward-barf-sexp)
  (map! :ni "M-[" #'sp-forward-slurp-sexp)
  (map! :ni "M-]" #'sp-forward-barf-sexp)
  (map! :n "g(" #'sp-up-sexp)
  (map! :n "g)" #'sp-down-sexp)
  (map! :n "M-ö" #'previous-buffer)
  (map! :n "M-ä" #'next-buffer)
  (map! :n "<DEL>" #'transient-noop))

;;; NO EVIL
(when (not i-want-evil)
  (message "No evil mode init")
  (define-key global-map (kbd "§") doom-leader-map)
  ;; (define-key global-map (kbd "§") #'doom/leader)
  ;;(define-key global-map (kbd "§") #'doom/leader)
  ;; (define-key global-map (kbd "<f9>") #'doom/leader)
  (define-key global-map (kbd "C-z") #'undo-fu-only-undo)
  (define-key global-map (kbd "C-S-z") #'undo-fu-only-redo)
  ;;(setq doom-leader-key "§")

  (define-key global-map (kbd "§") doom-leader-map)
  (define-key doom-leader-map (kbd "§") #'projectile-find-file-dwim)
  ;; The laptop's Copilot key arrives as F24 (keyd + mymosh.xkb in
  ;; ~/src/config); make it a second leader key.
  (define-key global-map (kbd "<f24>") doom-leader-map)
  (global-set-key (kbd "½") #'+ghostel/toggle)
  
  ;; (setq doom-leader-alt-key "§")
  ;; (setq doom-localleader-alt-key "§ l")
  ;; (setq! persp-keymap-prefix (kbd "§ z"))
  (global-set-key (kbd "<backtab>") #'company-complete)
  (global-set-key (kbd "M-<tab>") #'hippie-expand)
  (map! :after company :map company-active-map "<return>" #'newline-and-indent)
  (map! :after company :map company-active-map "<tab>" #'company-complete-selection)
  (map! :after company :map company-active-map "<backtab>" #'company-complete-common-or-cycle)
  ;; (use-package! copilot
  ;;   :hook (prog-mode . copilot-mode)
  ;;   :bind (("M-C-'" . 'copilot-accept-completion-by-word)
  ;;          :map copilot-completion-map
  ;;          ("M-C-<return>" . 'copilot-accept-completion)
  ;;          ;; ("C-M-ä" . 'copilot-next-completion)
  ;;          ;; ("C-M-ö" . 'copilot-previous-completion)
  ;;          ("<escape>" . 'copilot-clear-overlay)))

  (after! yasnippet
    ;; (which-key-add-key-based-replacements "C-c &" nil)
    ;; (define-key yas-minor-mode-map (kbd "C-c & C-n") nil)
    ;; (define-key yas-minor-mode-map (kbd "C-c & C-s") nil)
    ;; (define-key yas-minor-mode-map (kbd "C-c & C-v") nil)
    ;; (define-key yas-minor-mode-map (kbd "§ & C-n") #'+snippets/new)
    ;; (define-key yas-minor-mode-map (kbd "§ & C-v") #'+snippets/edit)
    )
  (after! projectile
    ;; (define-key projectile-mode-map (kbd "§ p") 'projectile-command-map)
    (define-key projectile-mode-map (kbd "C-c p") nil))
  ;; (setq! projectile-keymap-prefix (kbd "§ p"))
  (which-key-add-key-based-replacements "C-c !" "flycheck")
  (which-key-add-key-based-replacements "C-c &" "snippets")
  (which-key-add-key-based-replacements "C-c @" "outline")
  (which-key-add-key-based-replacements "C-c C-p" "parinfer")
  ;; (define-key doom-leader-map (kbd "§") #'save-buffer)
  ;; (define-key doom-leader-map (kbd "b") #'+vertico/switch-workspace-buffer)
  ;; (define-key doom-leader-map (kbd "B") #'consult-buffer)
  ;; (define-key doom-leader-map (kbd "b") #'consult-buffer)
  ;; (define-key doom-leader-map (kbd "B") #'consult-buffer-other-frame)
  (define-key doom-leader-map (kbd "1") #'delete-other-windows)
  (define-key doom-leader-map (kbd "2") #'split-window-vertically)
  (define-key doom-leader-map (kbd "3") #'split-window-horizontally)
  (define-key doom-leader-map (kbd "0") #'delete-window)
  (define-key doom-leader-map (kbd "TAB") #'other-window)
  (define-key doom-leader-map (kbd "j") #'iedit-mode)

  (define-key doom-leader-map (kbd "p f") #'projectile-find-file-dwim)
  (define-key doom-leader-map (kbd "p i") #'projectile-invalidate-cache)
  (define-key doom-leader-map (kbd "§") #'projectile-find-file-dwim)
  (define-key doom-leader-map (kbd ",") #'consult-buffer)
  (define-key doom-leader-map (kbd "p p") #'projectile-switch-project)

  (global-set-key (kbd "<home>") #'doom/backward-to-bol-or-indent)
  (global-set-key (kbd "<end>") #'doom/forward-to-last-non-comment-or-eol)

  (global-set-key (kbd "C-§") #'+popup/toggle)
  (global-set-key (kbd "°") #'+ghostel/toggle)
  (global-set-key (kbd "C-§") #'+popup/toggle)
  ;; (global-set-key (kbd "C-½") #'+popup/raise)
  (global-set-key (kbd "C-<tab>") #'other-window)
  (global-set-key (kbd "C-<iso-lefttab>") (lambda () "other window previous" (interactive) (other-window -1)))
  (global-set-key (kbd "M-RET") #'hippie-expand)

  (global-set-key (kbd "C-S-d") #'duplicate-line)
  (global-set-key (kbd "C-S-j") (lambda () "join line with next line" (interactive) (join-line t)))
  (global-set-key (kbd "C-.") nil)
  (global-set-key (kbd "C-:") nil)

  ;; (global-set-key (kbd "M-ö") #'kmacro-start-macro-or-insert-counter)
  ;; (global-set-key (kbd "M-ä") #'kmacro-end-or-call-macro)
  (setq kill-whole-line t)

  (map! :after company :map company-active-map "<escape>" #'company-abort)
  (after! alchemist
    (define-key alchemist-mode-map (kbd "M-.") #'+lookup/definition)) ; Workaround because of deprecated variable find-tag-marker-ring

  (define-key emacs-lisp-mode-map (kbd "M-[") #'sp-forward-slurp-sexp)
  (define-key emacs-lisp-mode-map (kbd "M-]") #'sp-forward-barf-sexp)
  (define-key emacs-lisp-mode-map (kbd "C-M-ö") #'sp-forward-slurp-sexp)
  (define-key emacs-lisp-mode-map (kbd "C-M-ä") #'sp-forward-barf-sexp)

  (magic-table
   `(global-set-key (kbd (,v 0)) (, v 1))
   '(("M-p"     backward-paragraph)
     ("M-n"     forward-paragraph)
     ("<f2>"    save-buffer)
     ("<f11>"   toggle-frame-fullscreen)
     ("S-<f11>" toggle-frame-maximized)
     ("M-<f11>" ns-do-hide-emacs)

     ("M-ö"     previous-buffer)
     ("M-ä"     next-buffer)

     ("C-M-å"   projectile-find-file-dwim)
     ("M-å"     (lambda () "invalidate cache and find file" (interactive)
                  (projectile-invalidate-cache nil)
                  (projectile-find-file)))
     ("M-Å"     projectile-find-file)

     ("C-å"     (lambda () "next (all) window" (interactive)
                  (other-popup)))
     ("C-ä"     other-window)
     ("C-ö"     (lambda () "previous window" (interactive)
                  (other-window -1)))

     ("<f5>"    eros-eval-defun)
     ("C-<f5>"  eros-eval-last-sexp)))

  ;; Lediga:
  ;; f6
  ;; f7

  ;; (use-package! copilot
  ;;   :hook (prog-mode . copilot-mode)
  ;;   :config (progn (setq copilot-idle-delay nil))
  ;;   :bind (("<f7>" . 'my-copilot-complete)
  ;;          ("S-<f7>" . 'copilot-next-completion)
  ;;          ("S-C-<f7>" . 'copilot-previous-completion)
  ;;          ))

  ;;(global-set-key "§" #'projectile-find-file-dwim)
  (global-set-key (kbd "<f8>") #'projectile-find-file-dwim)
  ;;(global-set-key "§" #'projectile-find-file-dwim)
  ;;(global-set-key (kbd "<f8>") #'projectile-find-file-dwim)

  (defun my-copilot-complete ()
    (interactive)
    (if (copilot--overlay-visible)
        (copilot-accept-completion)
      (copilot-complete))))

(when window-system
  ;; (set-frame-size (window-frame) 120 55)
  (if (equal system-type 'windows-nt-disabled)
      (add-hook 'emacs-startup-hook #'toggle-frame-maximized)))

(setq-default custom-file (expand-file-name "custom.el" doom-user-dir))
(when (file-exists-p custom-file)
  (load custom-file))

(add-hook 'elixir-mode-hook (lambda ()
                              (show-paren-local-mode -1)))

;; (fringe-mode '(20 . 20))
(fringe-mode nil)

(setq my-daytime-theme 'doom-earl-grey)
(defun my/apply-theme (appearance)
  "Load theme, taking current system APPEARANCE into consideration."
  (mapc #'disable-theme custom-enabled-themes)
  (pcase appearance
    ('light (progn
              (setq my/theme-style appearance)
              (load-theme my-daytime-theme t)
              (set-face-attribute 'org-meta-line nil :slant 'normal :foreground "#007138" :background "#e8e8ff"))) ; doom-earl-grey
                                        ; maybe change color of hl-line
    ('dark (progn
             (setq my/theme-style appearance)
             (load-theme my-mac-theme t)
             (set-face-attribute 'org-meta-line nil :slant 'normal :foreground "#ff7138" :background "#38384f")))))
(setq my/theme-style 'dark)

;; (add-hook 'ns-system-appearance-change-functions #'my/apply-theme)

(setq ns-use-native-fullscreen t)

(defun my/post-frame-making-hook (frame)
  (with-selected-frame frame
    (message "¡¡¡ New frame !!!")
    (scroll-bar-mode 0)
    (let ((font-size my-preferred-font-size)
          (family (if (equal system-type 'windows-nt)
                      "Hack Nerd Font Mono"
                    "FiraCode Nerd Font Mono")))
      (setq doom-font (font-spec :family family :size font-size)
            doom-big-font (font-spec :family family :size (+ font-size 4))
            doom-theme (my-choose-theme))) ; doom-acario-light
    (doom/reload-font)
    (doom/reload-theme)
    ;; (unless (equal system-type 'windows-nt)
    ;;   (pixel-scroll-precision-mode))
    (my-face-adjustments)
    (my/apply-theme my/theme-style)))
(add-hook 'after-make-frame-functions #'my/post-frame-making-hook)

;; Slussen (~/src/slussen) draws only a border, but river cannot tell GTK to leave out
;; its title bar as niri does. Per frame, because the daemon outlives a session.
(defun my/hide-title-bar-in-slussen (frame)
  "Turn off the title bar of FRAME if it is shown by the slussen window manager."
  (when (and (eq (framep frame) 'pgtk)
             ;; Frames from emacsclient bring their own environment.
             (equal (getenv "RIVER_WM" (and (frame-parameter frame 'environment) frame))
                    "slussen"))
    (set-frame-parameter frame 'undecorated t)))
(add-hook 'after-make-frame-functions #'my/hide-title-bar-in-slussen)
(mapc #'my/hide-title-bar-in-slussen (frame-list))

;; (setenv "GOROOT" "~/.local/share/mise/installs/go/latest")
;; (setenv "GOPATH" "~/go/bin")

(global-set-key (kbd "M-`") #'other-frame)
(global-set-key (kbd "M-~") (lambda () "previous frame" (interactive) (other-frame -1)))
;; Replaced the `smooth-scroll' package (timer-stepped, slow redisplay) with
;; the native pixel-scroll-precision-mode, which scrolls smoothly without
;; the per-step redraw cost.
(pixel-scroll-precision-mode 1)

;; Unset by default, so every scroll - including a fast flick - tries to
;; interpolate the whole distance pixel-by-pixel. Redisplay can't keep up
;; with a big flick's distance at that granularity, so it visibly judders
;; instead of feeling fast. Past this height (px), Emacs jumps instantly
;; instead of animating; small deliberate touchpad motion still scrolls
;; smoothly since it stays under the threshold.
(setq pixel-scroll-precision-large-scroll-height 40.0)

;; pixel-scroll-precision-mode only smooths wheel/touchpad scrolling, not
;; page-scroll commands. Evil's C-f/C-b (evil-scroll-page-down/up, bound in
;; evil-motion-state-map) jump a full page instantly; swap in Emacs's own
;; animated page-scroll commands so C-f/C-b scroll smoothly too.
;; pixel-scroll-interpolate-down/up only animate when this is non-nil --
;; otherwise they silently fall back to an instant `scroll-up'/`scroll-down'.
(setq pixel-scroll-precision-interpolate-page t)
(if i-want-evil
    
    (map! :m "C-f" #'pixel-scroll-interpolate-down
          :m "C-b" #'pixel-scroll-interpolate-up)
  (global-set-key (kbd "C-v") #'pixel-scroll-interpolate-down)
  (global-set-key (kbd "M-v") #'pixel-scroll-interpolate-up))

;; (auto-save-visited-mode)
;; (setq auto-save-visited-interval 1)

(setq confirm-kill-emacs nil)
;; (menu-bar-mode)

(defun my-open-notes-inbox () "Open notes" (interactive)
       (find-file (concat org-directory "/notes.org")))
(defun my-open-org-todo () "Open notes" (interactive)
       (find-file (concat org-directory "/Att-göra.org")))
(map! :map doom-leader-map "o g" #'elpher)
(map! :map doom-leader-map "o j" #'mastodon)
(map! :map doom-leader-map "o v" #'magit)
(map! :map doom-leader-map "z" #'my-open-org-todo)
(map! :map doom-leader-map "Z" #'my-open-notes-inbox)
(global-set-key (kbd "C-<next>") #'next-buffer)
(global-set-key (kbd "C-<prior>") #'previous-buffer)
(which-key-add-keymap-based-replacements doom-leader-map "z" "Open todo")
(which-key-add-keymap-based-replacements doom-leader-map "Z" "Open notes")
(context-menu-mode)

;; (global-set-key (kbd "<f1>") #'+lookup/documentation)
;; (global-set-key (kbd "<f2>") #'save-buffer)
;; (global-set-key (kbd "<f3>") #'find-file)
;; (global-set-key (kbd "<f11>") nil)

(if my-is-windows
    (global-set-key (kbd "<f12>") #'+eshell/toggle)
  (progn
    (global-set-key (kbd "<f12>") #'+ghostel/toggle)
    (after! ghostel
      (define-key ghostel-mode-map (kbd "<f12>") #'+ghostel/toggle))))

;; (global-set-key (kbd "<f5>") #'recompile)
;; (global-set-key (kbd "<f12>") (lambda () "open config.el" (interactive)
;;                                 (find-file (concat doom-user-dir "config.el"))))
;; (global-set-key (kbd "M-§") (lambda () "save and recompile" (interactive)
;;                               (save-buffer)
;;                               (recompile)))

(defun wslview-browse-url (url &optional _ignored)
  "Pass the specified URL to the \"wslview\" command.
The optional argument IGNORED is not used."
  (interactive (browse-url-interactive-arg "URL: "))
  (call-process "/usr/bin/wslview" nil t nil url))

;; Unbind mouse wheel because bug with Wayland and WSLg
(defun my-noop () "do nothing" (interactive))
(if my-is-wsl
    (progn
      (global-set-key (kbd "<wheel-down>") #'my-noop)
      (global-set-key (kbd "<double-wheel-down>") #'my-noop)
      (global-set-key (kbd "<triple-wheel-down>") #'my-noop)
      (global-set-key (kbd "<wheel-up>") #'my-noop)
      (global-set-key (kbd "<double-wheel-up>") #'my-noop)
      (global-set-key (kbd "<triple-wheel-up>") #'my-noop)
      (setq browse-url-browser-function 'wslview-browse-url)
      ))

;; Notifications for org
;; (require 'notifications)
;; (defun my-notify-org-capture () "Notify org capture" nil nil
;;        (let ((description (plist-get org-capture-current-plist :annotation)))
;;          (message "org capture: %s" org-capture-current-plist)
;;          (notifications-notify :title "Org Capture" :body description :timeout 1500)))
;; (add-hook 'org-capture-before-finalize-hook #'my-notify-org-capture)

;; Mail
(setq +notmuch-home-function
      (lambda ()
        (notmuch-search
         (plist-get
          (-first (lambda (elem) (equal "me" (plist-get elem :name)))
                  notmuch-saved-searches)
          :query))))
(setq +notmuch-mail-folder "~/.mail/account.gmail")
;; (setq sendmail-program "gmi")
;; (setq message-sendmail-extra-arguments '("send" "--quiet" "-t" "-C" "~/.mail/account.gmail"))
(setq sendmail-program "msmtp")
(setq message-sendmail-extra-arguments ())
(setq mail-specify-envelope-from t)
(setq message-sendmail-envelope-from 'header)
(setq mail-envelope-from 'header)
;; https://github.com/gauteh/lieer/wiki/GNU-Emacs-and-Lieer
(setq mm-text-html-renderer 'shr)
(setq shr-use-colors nil)

;; https://emacs.stackexchange.com/questions/63436/is-there-some-way-to-view-the-html-part-of-an-email-in-an-external-browser-or-as
(defun notmuch-show-view-html+ ()
  "Open the text/html part of the current message using
`notmuch-show-view-part'."
  (interactive)
  (save-excursion
    (goto-char
     (prop-match-beginning
      (text-property-search-forward
       :notmuch-part
       "text/html"
       (lambda (value notmuch-part)
         (equal (plist-get notmuch-part :content-type)
                value)))))
    (notmuch-show-view-part)))

(defun notmuch-search-stash-authors ()
  "Copy thread ID of current thread to kill-ring."
  (interactive)
  (notmuch-common-do-stash (notmuch-search-find-authors)))

(defun notmuch-search-authors ()
  "Copy thread ID of current thread to kill-ring."
  (interactive)
  (notmuch-search (concat "from:\"" (notmuch-search-find-authors) "\"")))

(defun notmuch-filter-authors ()
  "Copy thread ID of current thread to kill-ring."
  (interactive)
  (notmuch-search-filter (concat "from:\"" (notmuch-search-find-authors) "\"")))

;; No evil
;; (after! notmuch
;;   (define-key notmuch-search-mode-map (kbd "c A") #'notmuch-search-authors)
;;   (define-key notmuch-search-mode-map (kbd "c a") #'notmuch-filter-authors))

(defun my-notmuch-mark-spam () (interactive)
       (notmuch-search-add-tag '("+spam"))
       (notmuch-search-archive-thread)
       (notmuch-refresh-this-buffer)
       )
(defun my-notmuch-mark-spam-2 () (interactive)
       (notmuch-show-add-tag '("+spam"))
       (notmuch-show-archive-thread)
       (notmuch-bury-or-kill-this-buffer)
       (notmuch-refresh-this-buffer))

(defun my-notmuch-categorize (category) (interactive)
       (shell-command (concat "~/src/me/mark.sh " (notmuch-search-find-thread-id) " " category))
       (shell-command "~/src/me/autotag.sh")
       (notmuch-refresh-this-buffer))

;; Evil
(after! notmuch
  (if i-want-evil
      (progn
        (map! :map notmuch-search-mode-map
              :n "c A" #'notmuch-search-authors
              :n "c a" #'notmuch-filter-authors
              :n "x" #'my-notmuch-mark-spam)
        (map! :map notmuch-search-mode-map :desc "Marketing" :n "ä 1" (lambda () (interactive) (my-notmuch-categorize "marketing")))
        (map! :map notmuch-search-mode-map :desc "Notification" :n "ä 2" (lambda () (interactive) (my-notmuch-categorize "notification")))
        (map! :map notmuch-search-mode-map :desc "Newsletter" :n "ä 3" (lambda () (interactive) (my-notmuch-categorize "newsletter")))
        (map! :map notmuch-show-mode-map
              :n "x" #'my-notmuch-mark-spam-2
              :n "ö" #'notmuch-show-view-html+))
    (progn
      (define-key notmuch-search-mode-map (kbd "ä 1") (lambda () (interactive) (my-notmuch-categorize "marketing")))
      (which-key-add-keymap-based-replacements notmuch-search-mode-map "ä 1" "Marketing")
      (define-key notmuch-search-mode-map (kbd "ä 2") (lambda () (interactive) (my-notmuch-categorize "notification")))
      (which-key-add-keymap-based-replacements notmuch-search-mode-map "ä 2" "Notification")
      (define-key notmuch-search-mode-map (kbd "ä 3") (lambda () (interactive) (my-notmuch-categorize "newsletter")))
      (which-key-add-keymap-based-replacements notmuch-search-mode-map "ä 3" "Newsletter")

      (define-key notmuch-show-mode-map (kbd "C-c C-v") #'notmuch-show-view-html+)
      (define-key notmuch-show-mode-map "ö" #'notmuch-show-view-html+)
      (define-key notmuch-search-mode-map (kbd "x") #'my-notmuch-mark-spam)
      (define-key notmuch-show-mode-map (kbd "x") #'my-notmuch-mark-spam-2)
      (define-key notmuch-search-mode-map (kbd "c A") #'notmuch-search-authors)
      (define-key notmuch-search-mode-map (kbd "c a") #'notmuch-filter-authors))))

(after! dirvish
  (dirvish-override-dired-mode))

;; (setq garbage-collection-messages t)
(after! gcmh
  (gcmh-mode 1))

(defun my-set-markdown-faces ()
  (set-face-attribute 'markdown-header-face-1 nil :height 1.7 :foreground "#ffa" :family "ETBembo")
  (set-face-attribute 'markdown-header-face-2 nil :height 1.4 :foreground "#ffa" :family "ETBembo")
  (set-face-attribute 'markdown-header-face-3 nil :height 1.3 :foreground "#ffa" :family "ETBembo")
  (set-face-attribute 'markdown-header-face-4 nil :height 1.0 :foreground "#ffa" :family "ETBembo")
  (set-face-attribute 'markdown-header-face-5 nil :height 0.9 :foreground "#ffa" :family "ETBembo")
  (set-face-attribute 'markdown-header-face-6 nil :height 0.8 :foreground "#ffa" :family "ETBembo"))

;; (if (and nil (eq my-theme 'doom-sourcerer))
;;     (progn
;;       (after! org
;;         ;; (set-face-attribute 'org-headline-done nil :foreground "#94a7a3")
;;         (set-face-attribute 'org-level-1 nil :height 1.3 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-2 nil :height 1.2 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-3 nil :height 1.1 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-4 nil :height 1.0 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-5 nil :height 0.9 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-6 nil :height 0.8 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-7 nil :height 0.7 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-level-8 nil :height 0.6 :foreground "#ffa" :family "ETBembo")
;;         (set-face-attribute 'org-link nil :foreground "#ccf" :underline nil))
;;       (add-hook 'markdown-mode-hook #'my-set-markdown-faces))
;;   (after! org
;;     (set-face-attribute 'org-level-1 nil :height 1.3)
;;     (set-face-attribute 'org-level-2 nil :height 1.2)
;;     (set-face-attribute 'org-level-3 nil :height 1.1)
;;     (set-face-attribute 'org-level-4 nil :height 1.0)
;;     (set-face-attribute 'org-level-5 nil :height 0.9)
;;     (set-face-attribute 'org-level-6 nil :height 0.8)
;;     (set-face-attribute 'org-level-7 nil :height 0.7)
;;     (set-face-attribute 'org-level-8 nil :height 0.6)
;;     (set-face-attribute 'org-link nil :underline nil)))

(after! org
  (set-face-attribute 'org-level-1 nil :height 1.0)
  (set-face-attribute 'org-level-2 nil :height 1.0)
  (set-face-attribute 'org-level-3 nil :height 1.0)
  (set-face-attribute 'org-level-4 nil :height 1.0)
  (set-face-attribute 'org-level-5 nil :height 1.0)
  (set-face-attribute 'org-level-6 nil :height 1.0)
  (set-face-attribute 'org-level-7 nil :height 1.0)
  (set-face-attribute 'org-level-8 nil :height 1.0)
  (set-face-attribute 'org-link nil :underline nil))

;; Face adjustments

(after! iedit
  (set-face-attribute 'iedit-occurrence nil :foreground "#446" :background "#aac"))
(defun my-face-adjustments ()
  (when (eq window-system nil)
    (after! company
      ;; (set-face-attribute 'company-tooltip nil :background "blue")
      )
    (global-hl-line-mode -1))
  (after! notmuch
    (set-face-attribute 'notmuch-wash-cited-text nil :foreground "#6f738d")
    (set-face-attribute 'notmuch-message-summary-face nil :foreground "#6f73cd"))

  (after! magit
    (if (eq window-system nil)
        (global-hl-line-mode -1)))
  ;; (set-face-attribute 'magit-diff-added-highlight nil :background nil)
  ;; (set-face-attribute 'magit-diff-removed-highlight nil :background nil)
  ;; (set-face-attribute 'diff-refine-added nil :background nil)
  ;; (set-face-attribute 'diff-refine-removed nil :background nil)
  ;; (if (equal (downcase (system-name)) "fedora")
  ;;     (doom-themes-set-faces nil
  ;;       '(vhl/default-face :background "#555")))
  )

(after! go-mode ; in this case the major mode and package named the same thing
  (set-ligatures! 'go-mode
    :def "func" ; function keyword
    :true "true" :false "false"
                                        ; this will replace not only definitions
                                        ; but coresponding functions aswell
    :int "int" :str "string"
    :float "float" :bool "bool"
    :for "for"
    :return "return" :yield "yield")
  ;; (set-ligatures! 'prog-mode
  ;;   ;; Functional
  ;;   :lambda        "lambda keyword"
  ;;   :def           "function keyword"
  ;;   :composition   "composition"
  ;;   :map           "map/dictionary keyword"
  ;;   ;; Types
  ;;   :null          "null type"
  ;;   :true          "true keyword"
  ;;   :false         "false keyword"
  ;;   :int           "int keyword"
  ;;   :float         "float keyword"
  ;;   :str           "string keyword"
  ;;   :bool          "boolean keyword"
  ;;   :list          "list keyword"
  ;;   ;; Flow
  ;;   :not           "not operator"
  ;;   :in            "in operator"
  ;;   :not-in        "not in operator"
  ;;   :and           "and keyword"
  ;;   :or            "or keyword"
  ;;   :for           "for keyword"
  ;;   :some          "some keyword"
  ;;   :return        "return"
  ;;   :yield         "yeild"
  ;;   ;; Other
  ;;   :union         "Union keyword"
  ;;   :intersect     "Intersect keyword"
  ;;   :diff          "diff keyword"
  ;;   :tuple         "Tuple Keyword "
  ;;   :pipe          "Pipe Keyword"
  ;;   :dot           "Dot operator")
  )

(my-face-adjustments)

(defun my-clear-completion () (interactive)
       (copilot-clear-overlay))

(org-babel-do-load-languages
 'org-babel-load-languages
 '((dot . t)))

;; File type specific settings

(add-hook 'lua-mode-hook (lambda () (setq lua-indent-level 2)))

;; Local settings

;; (after! server
;;   (unless (server-running-p)
;;     (cond
;;      (my-is-windows (progn
;;                       (server-start)))
;;      (my-is-wsl (progn
;;                   (setq server-use-tcp t)
;;                   (server-start))))))

;; https://emacs.stackexchange.com/questions/73047/emacs-29-docstring-single-quote-escaping-rules-compiler-level-event
;; (setq text-quoting-style 'grave)

;; (use-package eaf
;;       :load-path "~/src/emacs-application-framework"
;;       :custom
;;       ; See https://github.com/emacs-eaf/emacs-application-framework/wiki/Customization
;;       (eaf-browser-continue-where-left-off t)
;;       (eaf-browser-enable-adblocker t)
;;       (browse-url-browser-function 'eaf-open-browser)
;;       :config
;;       (defalias 'browse-web #'eaf-open-browser)
;;       ;; (eaf-bind-key scroll_up "C-n" eaf-pdf-viewer-keybinding)
;;       ;; (eaf-bind-key scroll_down "C-p" eaf-pdf-viewer-keybinding)
;;       ;; (eaf-bind-key take_photo "p" eaf-camera-keybinding)
;;       ;; (eaf-bind-key nil "M-q" eaf-browser-keybinding)
;;       )

;; (require 'eaf)
;; (require 'eaf-browser)
;; (require 'eaf-pdf-viewer)

;; https://lists.gnu.org/archive/html/help-gnu-emacs/2016-01/msg00236.html
(defun my/close-or-hide-frame (frame)
  (let ((i 0)
        (tail (frame-list)))
    (while tail
      (and (frame-visible-p (car tail))
           (not (eq (car tail) frame))
           (setq i (1+ i)))
      (setq tail (cdr tail)))
    (if (> i 0)
        (delete-frame frame t)
      ;; Not (save-buffers-kill-emacs) but instead:
      (ns-do-hide-emacs))))

(defun my/handle-delete-frame-without-kill-emacs (event)
  "Handle delete-frame events from the X server."
  (interactive "e")
  (my/close-or-hide-frame (posn-window (event-start event))))

(defun my/mac-delete-or-hide-frame ()
  "Delete the current frame, or hide it if it is the last one."
  (interactive)
  (my/close-or-hide-frame (selected-frame)))

(when (eq system-type 'darwin)
  (advice-add 'handle-delete-frame :override #'my/handle-delete-frame-without-kill-emacs)
  (map! :map doom-leader-map "q f" #'my/mac-delete-or-hide-frame)
  (map! :map ctl-x-5-map "0" #'my/mac-delete-or-hide-frame)
  (setq line-spacing 0))

(defun my/fix-mac-unicode ()
  (set-fontset-font t '(#x1f000 . #x1faff) (font-spec :family "Apple Color Emoji"))
  (add-to-list 'face-font-rescale-alist (cons "Apple Color Emoji" 0.80) t))

(defun my/fix-windows-unicode ()
  ;; nerd-icons-install-fonts  )

  (setq emojify-display-style 'unicode)
  (setq emojify-emoji-styles '(unicode)))

(when (eq system-type 'windows-nt)
  ;;(my/fix-windows-unicode)
  )

(when (eq system-type 'darwin)
  (my/fix-mac-unicode)
  (add-hook 'emacs-startup-hook #'my/fix-mac-unicode))
;; (add-hook 'after-make-frame-functions #'my/fix-mac-unicode)


(setq shell-file-name (executable-find "bash"))
(setq-default vterm-shell (executable-find "fish"))
(setq-default explicit-shell-file-name (executable-find "fish"))


(defun run-in-vterm-kill (process _event)
  "A process sentinel. Kills PROCESS's buffer if it is live."
  (let ((b (process-buffer process)))
    (and (buffer-live-p b)
         (kill-buffer b))))

(defun run-in-vterm (command)
  "Execute string COMMAND in a new vterm.

Interactively, prompt for COMMAND with the current buffer's file
name supplied. When called from Dired, supply the name of the
file at point.

Like `async-shell-command`, but run in a vterm for full terminal features.

The new vterm buffer is named in the form `*foo bar.baz*`, the
command and its arguments in earmuffs.

When the command terminates, the shell remains open, but when the
shell exits, the buffer is killed."
  (interactive
   (list
    (let* ((f (cond (buffer-file-name)
                    ((eq major-mode 'dired-mode)
                     (dired-get-filename nil t))))
           (filename (concat " " (shell-quote-argument (and f (file-relative-name f))))))
      (read-shell-command "Terminal command: "
                          (cons filename 0)
                          (cons 'shell-command-history 1)
                          (list filename)))))
  (with-current-buffer (vterm (concat "*" command "*"))
    (set-process-sentinel vterm--process #'run-in-vterm-kill)
    (vterm-send-string command)
    (vterm-send-return)))

(defun my/focus-client-frame ()
  "Focus the frame selected for an emacsclient request."
  (when (display-graphic-p)
    (select-frame-set-input-focus (selected-frame))))

(add-hook 'server-after-make-frame-hook #'my/focus-client-frame)

(defun save-buffer-without-hooks ()
  (interactive)
  (let ((before-save-hook nil)
        (after-save-hook nil))
    (save-buffer)))

(defun set-selected-frame-dark ()
  (call-process-shell-command "xprop -f _GTK_THEME_VARIANT 8u -set _GTK_THEME_VARIANT \"dark\" -id \"$(xdotool getactivewindow)\""))

(set-selected-frame-dark)

(load "~/.doom.secrets.el")
