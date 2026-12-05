;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
                                        ;(package! some-package)

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
                                        ;(package! another-package
                                        ;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
                                        ;(package! this-package
                                        ;  :recipe (:host github :repo "username/repo"
                                        ;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, you can do so here
;; with the `:disable' property:
                                        ;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
                                        ;(package! builtin-package :recipe (:nonrecursive t))
                                        ;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
                                        ;(package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
                                        ;(package! builtin-package :pin "1a2b3c4d5e")


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
                                        ;(unpin! pinned-package)
;; ...or multiple packages
                                        ;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
                                        ;(unpin! t)


(package! eyg-mode :recipe (:host github :repo "kek/eyg-mode"))
(package! fish-mode) ; fish script file mode
(package! elpher) ; Gopher and Gemini client
(package! ace-window) ; window switching
(package! w3m) ; Web browser
(package! graphviz-dot-mode) ; dot language mode
(package! copilot ; github copilot
  :recipe (:host github :repo "zerolfx/copilot.el" :files ("*.el" "dist")))
(package! nov
  :recipe (:host nil :repo "https://depp.brause.cc/nov.el.git")) ; Epub reader
(package! xr) ; Convert from string regexp to rx form
(package! mastodon)
(package! iedit)
(package! dirvish)
(package! gcmh) ; https://gitlab.com/koral/gcmh ; https://akrl.sdf.org/
;; (package! org-modern)
(package! mixed-pitch)
(package! tree-sitter)
(package! tree-sitter-indent)
(package! org-bullets)
(package! company-posframe)
(package! chatgpt-shell :recipe (:host github :repo "akirak/chatgpt-shell"))
(package! pilish :recipe (:host github :repo "dnouri/pilish"))
(package! just-mode) ; Justfile syntax, indentation, and recipe navigation
;; Forked to fix a sustained CPU spin on any .kdl file: indent-rules
;; hardcoded the grammar's old root node name ("source_file", now
;; "document"), and separately, its comment font-lock query nested
;; node_field under node, which hangs treesit-query-capture indefinitely
;; regardless of buffer content. dataphract/kdl-ts-mode is unmaintained
;; (single commit, no activity since), so patched here instead.
(package! kdl-ts-mode
  :recipe (:host github
           :repo "kek/kdl-ts-mode"))
(package! unicode-fonts)
(package! emacs-theme-inkpot :recipe (:host codeberg :repo "ideasman42/emacs-theme-inkpot"))
(package! catppuccin-theme)
(package! gleam-ts-mode
  :recipe (:host github
           :repo "gleam-lang/gleam-mode"
           :branch "main"

           :files ("gleam-ts-*.el")))
(package! majutsu ; magit-style interface for jujutsu (jj)
  :recipe (:host github :repo "0WD0/majutsu"))

;; (use-package lsp-mode
;;   :commands lsp
;;   :ensure t
;;   :diminish lsp-mode
;;   :hook
;;   (elixir-mode . lsp)
;;   :init
;;   (add-to-list 'exec-path "~/src/elixir-ls/release"))
(package! nushell-ts-mode) ; Nushell scripts, via the built-in treesit
