;;; init-main.el --- My main init file.  -*- lexical-binding: t -*-

;; Author: Vaibhav Karve

;;; Commentary:
;;  ===========

;; I want to keep this file as minimal as possible. It is important
;; that this file remain self-contained.

;; Refer to the old lit file for copying code.
;; ~/projects/old_emacs_init/lit-init.org

;;; Code:
;;  =====

(require 'package)

(setq package-archives
      '(("gnu" . "https://elpa.gnu.org/packages/")
	("nongnu" . "https://elpa.nongnu.org/nongnu/")
	("melpa" . "https://melpa.org/packages/")))

(package-initialize)

;; `use-package' is built in. Download missing packages automatically. Packages
;; that are only on GitHub use the built-in `:vc' keyword.
(require 'use-package)
(setq use-package-always-ensure t
      use-package-verbose t
      package-check-signature nil)


;;; Get environment variables such as $PATH from the system-wide environment
;; ========================================
;; Documentation leads me to belive that this may pick up a different based on
;; if Emacs is launched from the terminal or as a separate window.
(use-package exec-path-from-shell
  :ensure t
  :config (exec-path-from-shell-initialize))


;;; Make Emacs aware of the system we are on
;;  ========================================


(defconst vk-home (expand-file-name "~") "Home directory.")
(defconst vk-emacs-dir (expand-file-name user-emacs-directory))
(defconst vk-org-dir (expand-file-name "org" vk-home))
(defconst vk-gtd (expand-file-name "gtd.org" vk-org-dir))
(defconst vk-journal-dir (expand-file-name "journal" vk-org-dir))
(defconst vk-roam-dir (expand-file-name "roam" vk-org-dir))


;;; Org-mode settings
;;  =================
;; TODO: set up org-indent mode.

;; `org-tempo' helps with insertion of org structure templates, i.e.
;; code blocks inside org-mode. These templates are stored in
;; `org-structure-template-alist'.
(require 'org-tempo)
;; To enable shift-selection of text in org-mode, we enable the following.
(setq org-support-shift-select t)
;; Enable `org-indent-mode' for hiding "***" in deep org headlines.
(add-hook 'org-mode-hook 'org-indent-mode)
;; Default list of org todo keywords.
(setq org-todo-keywords
      '((sequence "NEXT(n)" "PROG(p)" "ZERO(z)" "REVIEW(r)" "WAITING(w)" "|" "DONE(d)")))



;;; Theme and minimal UI
;;  ====================
(use-package doom-themes
  :config
  (load-theme 'doom-one t))
(use-package monokai-theme)

(use-package delight
  :config
  (delight '((abbrev-mode nil)
	     (eldoc-mode nil "eldoc")
	     (emacs-lisp-mode "Elisp" :major)
	     (auto-revert-mode " ar" "autorevert"))))




;; Any Customize-based settings should live in custom.el, not here.
(setq custom-file "~/.emacs.d/custom.el") ;; Without this emacs will dump generated custom settings in this file. No bueno.
(load custom-file 'noerror)

;;; OS specific config
(defconst *is-a-mac* (eq system-type 'darwin))
(defconst *is-a-linux* (eq system-type 'gnu/linux))

;; Emacs feels like it's developed with linux in mind, here are some mac UX improvments
(when *is-a-mac*
  (setq mac-command-modifier 'meta)
  (setq mac-option-modifier 'none)
  (setq default-input-method "MacOSX"))

;; Some linux love, too
(when *is-a-linux*
  (setq x-super-keysym 'meta))


(defun vk-show-path-environment-variable ()
  "Return the value of $PATH environment variable."
  (interactive)
  (let ((path-var (exec-path-from-shell-getenv "PATH")))
    (print (split-string path-var ":"))))


;; Fullscreen by default, as early as possible. This tiny window is not enough
(add-to-list 'default-frame-alist '(fullscreen . maximized))
;; On Linux the first window covers the whole screen. F11 toggles it.
(when (eq system-type 'gnu/linux)
  (add-to-list 'initial-frame-alist '(fullscreen . fullboth)))

;; Let `e <file>' (see bin/e) open files in this Emacs.
(require 'server)
(unless (or noninteractive (server-running-p))
  (server-start))
(add-hook 'server-switch-hook #'raise-frame)

;; An Emacs built without a GUI (as in CI) has no scroll or tool bars.
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode 0))
(when (fboundp 'tool-bar-mode) (tool-bar-mode 0))
(tooltip-mode 0)
(menu-bar-mode 0)
(setq use-short-answers t)
(column-number-mode 1)
(display-time-mode 1)
(display-battery-mode 1)
(global-hl-line-mode 1)
;; Disable global linum but enable line numbers. The latter is faster
;; than the former.
(global-display-line-numbers-mode 1)
;; When switching to a new buffer, use beacon-mode to light up the
;; curson line. This way we know where the position is immediately.
;; This is a global minor-mode.
(use-package beacon
  :delight
  :config
  (beacon-mode 1))

;; Golden-ratio allows for dynamic resizing of window sizes.
(use-package golden-ratio
  :delight " g"
  :custom
  (golden-ratio-auto-scale 1)  ;; Auto scale windows
  :config
  (golden-ratio-mode 1)
)

(use-package neotree
  :custom
  (neo-theme 'classic)
  (neo-smart-open t)
  (neo-window-fixed-size nil))
(use-package all-the-icons)




;;;========================================
;;; Python
;;;========================================

;; Remap old major modes to new tree-sitter modes.
(setq major-mode-remap-alist
 '((yaml-mode . yaml-ts-mode)
   (bash-mode . bash-ts-mode)
   (js2-mode . js-ts-mode)
   (typescript-mode . typescript-ts-mode)
   (json-mode . json-ts-mode)
   (css-mode . css-ts-mode)
   (python-mode . python-ts-mode)))

;; Download and build missing tree-sitter grammars instead of asking.
(setq treesit-auto-install-grammar 'always)

(use-package python
  :ensure nil
  :config
  ;; Remove guess indent python message
  (setq python-indent-guess-indent-offset-verbose nil))


;; Hide the modeline for inferior python processes.  This is not a necessary
;; package but it's helpful to make better use of the screen real-estate at our
;; disposal. See: https://github.com/hlissner/emacs-hide-mode-line.

(use-package hide-mode-line
  :ensure t
  :defer t
  :hook (inferior-python-mode . hide-mode-line-mode))


(setq compile-command "just ")
(setq compilation-auto-jump-to-first-error nil)  ;; Set to 1 if I want to auto-jump to first error.
(setq use-dialog-box nil)  ;; Answer yes/no questions within Emacs instead of external popup.

;; Remove leading '-->' markers from ruff/just output so file links parse.
(defun vk-strip-compilation-arrows ()
  "Strip leading '-->' markers from newly inserted compilation output."
  (when (derived-mode-p 'compilation-mode)
    (let ((inhibit-read-only t))
      (save-excursion
        (save-restriction
          ;; Only touch the text just inserted by compilation-filter
          (narrow-to-region compilation-filter-start (point))
          (goto-char (point-min))
          ;; Delete any leading spaces, then -->, then any spaces
          (while (re-search-forward "^[ \t]*-->[ \t]*" nil t)
            (replace-match "" t t)))))))

(add-hook 'compilation-filter-hook #'vk-strip-compilation-arrows)

;; Teach compilation-mode to recognize `file:line:col` (no trailing colon).
;; This makes those filenames clickable again.
(with-eval-after-load 'compile
  ;; A path (no colons), optionally with slashes, then :LINE:COL
  (add-to-list
   'compilation-error-regexp-alist-alist
   '(ruff-file-line-col
     "^[[:space:]]*\\([^:\n]+\\(?:/[^:\n]+\\)*\\):\\([0-9]+\\):\\([0-9]+\\)\\b"
     1 2 3))             ;; file, line, column capture groups
  (add-to-list 'compilation-error-regexp-alist 'ruff-file-line-col))


;; <OPTIONAL> Numpy style docstring for Python.  See:
;; https://github.com/douglasdavis/numpydoc.el.  There are other packages
;; available for docstrings, see: https://github.com/naiquevin/sphinx-doc.el
(use-package numpydoc
  :ensure t
  :defer t
  :custom
  (numpydoc-insert-examples-block nil)
  (numpydoc-template-long nil)
  :bind (:map python-mode-map
              ("C-c C-n" . numpydoc-generate)))

;; Use PET for Python Executables Tracking aka venv management.
(use-package pet
  :config
  (add-hook 'python-base-mode-hook 'pet-mode -10))



;;; Completion
;;  ==========

;; This creates a dropdown menu with completion options.
(use-package company
  :delight ""
  :custom
  (company-idle-delay 0 "Show dropdown immediately.")
  (company-dabbrev-downcase nil "Don't downcase everything that is completed.")
  (company-dabbrev-ignore-case nil "Ignore case when collecting completion candidates.")
  (company-minimum-prefix-length 1 "Single character will trigger the dropdown.")
  (company-selection-wrap-around t "Dropdown menu wrap around top and bottom.")
  (company-show-quick-access nil nil nil "I don't need the numbers.")
  (company-tooltip-limit 10 "Show me as many options as possible at a time.")
  (company-format-margin-function nil "Disable margin icon in dropdown.")
  (company-tooltip-width-grow-only t "Tooltip width monotonically increases.")
  :config
  (global-company-mode 1))


;; Helm is Emac's incremental completion and selection narrowing
;; framework. helm-M-x gives us a popup of options for selecting
;; functions via M-x.
(use-package helm
  :delight
  :config
  (global-set-key (kbd "M-x") 'helm-M-x)
  (global-set-key (kbd "C-x C-f") 'helm-find-files)
  (helm-mode 1)
  (setq
   ;; open helm buffer inside current window, not occupy whole other window
   helm-split-window-inside-p t
   ;; move to end or beginning of source when reaching top or bottom of source.
   helm-move-to-line-cycle-in-source t
   helm-echo-input-in-header-line t
   helm-buffers-fuzzy-matching t
   helm-recentf-fuzzy-match t
   helm-locate-fuzzy-match t
   helm-imenu-fuzzy-match t
   helm-candidate-number-limit 150)
  (customize-set-variable
   helm-completion-style 'emacs
   "Keep it at value 'emacs' and use Emacs's 'completion-styles instead."))
(setq completion-styles '(flex))



(use-package which-key
  :delight
  :config
  (setq which-key-separator " "
        which-key-prefix-prefix "+")
  (which-key-mode t))

(use-package swiper
  :config
  (global-set-key "\C-s" 'swiper))

;; We first load support for expanding, editing, and adding new code snippets.
(use-package yasnippet
  :config
  (yas-global-mode 1))
;; Then we load the standard collection of snippets.
(use-package yasnippet-snippets
  :after yasnippet)

;; To get yasnippet to work with new tree-sitter modes, we add some advice.
(advice-add 'yas--modes-to-activate :around
 (defun yas--get-snippet-tables@tree-sitter (orig-fn &optional mode)
   (funcall orig-fn
            (or (car (rassq (or mode major-mode) major-mode-remap-alist))
                mode))))


;;; Project management and Version control
;;  ======================================

;; Use dired for all file-level operations. `dired-dwim-target' is
;; useful for copying files from one folder to another. Go to dired,
;; split your window, split-window-vertically & go to another dired
;; directory. When you will press C to copy, the other dir in the split
;; pane will be the default destination.
(setq dired-dwim-target t)


;; We need something to manage the various projects we work on
;; and for common functionality like project-wide searching, fuzzy file finding etc.
(use-package projectile
  :delight " proj"
  :config
  (projectile-mode t) ;; Enable this immediately
  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
  :custom
  (projectile-completion-system 'helm "Ideally the minibuffer should aways look similar")
  (projectile-require-project-root nil))

;; Counsel and projectile should work together.
(use-package counsel-projectile
  :init
  (counsel-projectile-mode))


;;; Text Editing
;;  ============


(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

(use-package iedit
  :config
  (setq-default iedit-is-narrowed nil))
(setq-default fill-column 80)
(setq sentence-end-double-space nil)
(setq show-paren-delay 0)
(show-paren-mode t)
(add-hook 'before-save-hook 'delete-trailing-whitespace)
;; In order to delete text when we select a region and hit backspace/delete.
(delete-selection-mode t)


;; I rarely open PDFs in Emacs. But when I do, I want them to be in
;; continuous viewing mode.
(setq doc-view-continuous t)


;; Increase default font size.
(set-face-attribute 'default nil :height 120)


;; Justfiles use just-mode.
(use-package just-mode)
(use-package justl)

(global-set-key (kbd "C-'") #'imenu-list-smart-toggle)


;;; Ligatures
;;; =========
(use-package ligature
  :config
  ;; Enable the "www" ligature in every possible major mode
  (ligature-set-ligatures 't '("www"))
  ;; Enable traditional ligature support in eww-mode, if the
  ;; `variable-pitch' face supports it
  (ligature-set-ligatures 'eww-mode '("ff" "fi" "ffi"))
  ;; Enable all Cascadia and Fira Code ligatures in programming modes
  (ligature-set-ligatures 'text-mode
                        '(;; == === ==== => =| =>>=>=|=>==>> ==< =/=//=// =~
                          ;; =:= =!=
                          ("=" (rx (+ (or ">" "<" "|" "/" "~" ":" "!" "="))))
                          ;; ;; ;;;
                          (";" (rx (+ ";")))
                          ;; && &&&
                          ("&" (rx (+ "&")))
                          ;; !! !!! !. !: !!. != !== !~
                          ("!" (rx (+ (or "=" "!" "\." ":" "~"))))
                          ;; ?? ??? ?:  ?=  ?.
                          ("?" (rx (or ":" "=" "\." (+ "?"))))
                          ;; %% %%%
                          ("%" (rx (+ "%")))
                          ;; |> ||> |||> ||||> |] |} || ||| |-> ||-||
                          ;; |->>-||-<<-| |- |== ||=||
                          ;; |==>>==<<==<=>==//==/=!==:===>
                          ("|" (rx (+ (or ">" "<" "|" "/" ":" "!" "}" "\]"
                                          "-" "=" ))))
                          ;; \\ \\\ \/
                          ("\\" (rx (or "/" (+ "\\"))))
                          ;; ++ +++ ++++ +>
                          ("+" (rx (or ">" (+ "+"))))
                          ;; :: ::: :::: :> :< := :// ::=
                          (":" (rx (or ">" "<" "=" "//" ":=" (+ ":"))))
                          ;; // /// //// /\ /* /> /===:===!=//===>>==>==/
                          ("/" (rx (+ (or ">"  "<" "|" "/" "\\" "\*" ":" "!"
                                          "="))))
                          ;; .. ... .... .= .- .? ..= ..<
                          ("\." (rx (or "=" "-" "\?" "\.=" "\.<" (+ "\."))))
                          ;; -- --- ---- -~ -> ->> -| -|->-->>->--<<-|
                          ("-" (rx (+ (or ">" "<" "|" "~" "-"))))
                          ;; *> */ *)  ** *** ****
                          ("*" (rx (or ">" "/" ")" (+ "*"))))
                          ;; www wwww
                          ("w" (rx (+ "w")))
                          ;; <> <!-- <|> <: <~ <~> <~~ <+ <* <$ </  <+> <*>
                          ;; <$> </> <|  <||  <||| <|||| <- <-| <-<<-|-> <->>
                          ;; <<-> <= <=> <<==<<==>=|=>==/==//=!==:=>
                          ;; << <<< <<<<
                          ("<" (rx (+ (or "\+" "\*" "\$" "<" ">" ":" "~"  "!"
                                          "-"  "/" "|" "="))))
                          ;; >: >- >>- >--|-> >>-|-> >= >== >>== >=|=:=>>
                          ;; >> >>> >>>>
                          (">" (rx (+ (or ">" "<" "|" "/" ":" "=" "-"))))
                          ;; #: #= #! #( #? #[ #{ #_ #_( ## ### #####
                          ("#" (rx (or ":" "=" "!" "(" "\?" "\[" "{" "_(" "_"
                                       (+ "#"))))
                          ;; ~~ ~~~ ~=  ~-  ~@ ~> ~~>
                          ("~" (rx (or ">" "=" "-" "@" "~>" (+ "~"))))
                          ;; __ ___ ____ _|_ __|____|_
                          ("_" (rx (+ (or "_" "|"))))
                          ;; Fira code: 0xFF 0x12
                          ("0" (rx (and "x" (+ (in "A-F" "a-f" "0-9")))))
                          ;; Fira code:
                          "Fl"  "Tl"  "fi"  "fj"  "fl"  "ft"
                          ;; The few not covered by the regexps.
                          "{|"  "[|"  "]#"  "(*"  "}#"  "$>"  "^="))
  ;; Enables ligature checks globally in all buffers. You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))



;; Per-directory environments through direnv.
(use-package envrc
  :if (executable-find "direnv")
  :hook (after-init . envrc-global-mode))

(require 'eglot)


(defun vk-eglot-capf-wrapper (orig-fn &rest args)
  "Restrict Eglot completion to avoid deleting text after point."
  (let ((res (apply orig-fn args)))
    (if (and (consp res) (> (nth 1 res) (point)))
        (setf (nth 1 res) (point)))
    res))

(advice-add 'eglot-completion-at-point :around #'vk-eglot-capf-wrapper)


(add-hook 'python-base-mode-hook 'eglot-ensure)
;; Manuall specify the LSP server that Eglot is supposed to use.
(add-to-list 'eglot-server-programs '(python-mode . ("pyright-langserver" "--stdio")))
(add-to-list 'eglot-server-programs '(python-ts-mode . ("pyright-langserver" "--stdio")))
;; To remove the lag from eglot.
(setq eglot-events-buffer-config '(:size 0 :format full))
(add-to-list 'project-vc-ignores "./.venv/")

(use-package flymake-ruff
  :ensure t
  :hook (eglot-managed-mode . flymake-ruff-load))

(use-package flymake-mypy
  :vc (:url "https://github.com/com4/flymake-mypy" :rev :newest)
  :hook ((eglot-managed-mode . (lambda ()
				 (when (derived-mode-p 'python-ts-mode)
				   (flymake-mypy-enable))))))
;; (use-package isortify
;;   :ensure t
;;   :defer t
;;   :hook (python-ts-mode . isortify-mode)
;;   :hook (python-ts-mode . python-isort-on-save-mode))



;; GitHub Copilot. Run `M-x copilot-install-server' once per machine.
(defun vk-copilot-if-installed ()
  "Turn on `copilot-mode', but only if its language server is installed."
  (when (and (require 'copilot nil t)
             (ignore-errors (copilot-server-executable)))
    (copilot-mode 1)))

(use-package copilot
  :custom
  (copilot-indent-offset-warning-disable t)
  :hook (prog-mode . vk-copilot-if-installed)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)
              ("TAB" . copilot-accept-completion)))

;; Copilot Chat is no longer on MELPA, so install it from GitHub.
(use-package copilot-chat
  :vc (:url "https://github.com/chep/copilot-chat.el" :rev :newest))

(use-package string-inflection)


(use-package editorconfig
  :ensure nil
  :config
  (editorconfig-mode 1))


;; AI coding assistant
;; (use-package aidermacs
;;   :bind (("C-c a" . aidermacs-transient-menu))
;;   :custom
;;   ; See the Configuration section below
;;   (aidermacs-default-chat-mode 'architect)
;;   (aidermacs-default-model "sonnet")
;;   (aidermacs-project-read-only-files '("ENTRY_POINT.md" "README.md" "docs/development/workflows.md" "docs/development/agents.md"))
;; )


;; Agent-Shell is a native Emacs buffer to interact with LLM agents powered by ACP.
(use-package agent-shell
    :ensure t
    :custom
    (agent-shell-anthropic-authentication
     (agent-shell-anthropic-make-authentication :login t)))



;;; TODO
;;  ====

;; undo-tree
;; neotree
;; all-the-icons
;; which-key
;; org-journal
;; org-capture
;; org-roam
;; pytest
;; unicode-fonts
;; lean-mode
;; monokai-theme
;; smartparens
;; use-package (can use :custom and :bind to cleanup stuff).

(setq inhibit-startup-screen t
      ;; On Linux, start on the project dashboard (see init-home.el).
      initial-buffer-choice (cond ((seq-some (lambda (arg) (not (string-prefix-p "-" arg)))
                                             (cdr command-line-args))
                                   nil)  ;; Opened with a file: show just that.
                                  (*is-a-linux* #'vk-home-buffer)
                                  (t "~/projects/justfile"))
      scroll-step 1
      display-time-default-load-average nil)

;; To get pyright error messages to show up as file-links in compilation mode,
;; we need to add the following regex. Snippet taken from https://robbmann.io/emacsd/

(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist-alist
               '(pyright "^[[:blank:]]+\\(.+\\):\\([0-9]+\\):\\([0-9]+\\).*$" 1 2 3))
  (add-to-list 'compilation-error-regexp-alist 'pyright))

(use-package magit
  :custom
  (magit-refresh-status-buffer nil))  ;; only automatically refresh the current
				      ;; Magit buffer, but not the status
				      ;; buffer. The status buffer is only
				      ;; refreshed automatically if it is the
				      ;; current buffer.
(use-package forge :after magit)
(setq auth-sources '("~/.authinfo"))
(setq vc-handled-backends '(Git))
(setq vc-follow-symlinks t)  ;; ~/.emacs.d and ~/projects/justfile are symlinks.
(setq ghub-use-workaround-for-emacs-bug 'force)

(use-package magit-delta
  :hook (magit-mode . magit-delta-mode))


(message "Finished loading %s" load-file-name)
(provide 'init-main.el)
;;; init-main.el ends here
