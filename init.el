;;; init.el --- Modus Operandi Emacs Configuration -*- lexical-binding: t -*-

;; Author: Yoav Orot
;; Created: 2021
;; Homepage: https://github.com/manzaltu/modus-emacs

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Modus Operandi Emacs development environment configuration file

;;; Code:

(require 'cl-lib)

;; Set a directory path to be used for cache files
(defvar mo-cache-dir (expand-file-name ".cache" user-emacs-directory))

(defun mo-cache-path (filename)
  "Return a valid file path for FILENAME under the cache directory."
  (file-name-concat mo-cache-dir filename))

(defvar straight-base-dir mo-cache-dir)
(defvar straight-repository-branch "develop")

;; Init straight.el for package management
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" straight-base-dir))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Show calls to use-package in imenu
(customize-set-variable 'use-package-enable-imenu-support t)

;; Enable package hooks
(defvar use-package-inject-hooks t)

;; Init straight for package management
(use-package straight
  :defines straight-built-in-pseudo-packages
  :custom
  ;; Packages should be installed by default using straight
  ( straight-use-package-by-default t)
  ;; Skip dependency version checks, which misreport on full rebuilds
  ( straight-check-dependency-versions nil)
  :config
  ;; Prevent package dependencies on tramp from fetching and building GNU ELPA
  ;; tramp, as its build directory shadows the built-in tramp on `load-path'
  ;; for lazily loaded sub files
  (add-to-list 'straight-built-in-pseudo-packages 'tramp))

;; Init use-package for extending package configuration with custom keywords
(use-package use-package
  :straight nil
  :config
  ;; The `:recenter-jump-always' and `:recenter-jump-never' keywords
  ;; accept a list of package commands and set their `mo-recenter-jump'
  ;; symbol property accordingly. See `mo--recenter-on-jump'.
  (defalias 'use-package-normalize/:recenter-jump-always
    #'use-package-normalize-symlist)
  (defalias 'use-package-normalize/:recenter-jump-never
    #'use-package-normalize-symlist)

  (defun use-package-handler/:recenter-jump-always (name _keyword commands rest state)
    "Set the `mo-recenter-jump' property of COMMANDS to `always'."
    (use-package-concat
     (mapcar (lambda (command)
               `(put ',command 'mo-recenter-jump 'always))
             commands)
     (use-package-process-keywords name rest state)))

  (defun use-package-handler/:recenter-jump-never (name _keyword commands rest state)
    "Set the `mo-recenter-jump' property of COMMANDS to `never'."
    (use-package-concat
     (mapcar (lambda (command)
               `(put ',command 'mo-recenter-jump 'never))
             commands)
     (use-package-process-keywords name rest state)))

  (add-to-list 'use-package-keywords :recenter-jump-always t)
  (add-to-list 'use-package-keywords :recenter-jump-never t))

;; Init exec-path-from-shell for inheriting shell environment variables
(use-package exec-path-from-shell
  :functions exec-path-from-shell-initialize
  :config
  (exec-path-from-shell-initialize))

;; Optionally, load personal settings
(load (concat (file-name-directory load-file-name) "personal.el") t)

(defvar mo-font "PragmataPro VF Mono Liga-12"
  "Font to use.")

;; Add general.el key mapper
(use-package general
  :demand t
  :defines
  ( mo-quick-menu-map
    mo-quick-menu-definer)
  :functions ( general-create-definer mo-quick-menu-definer)
  :config
  ;; Create a definer and a leader key for the quick menu
  (general-create-definer mo-quick-menu-definer
    :prefix "S-<f1>")

  (defvar mo--quick-menu-groups
    '( ( "a" . "Action")
       ( "b" . "Buffer")
       ( "DEL" . "Bookmark")
       ( "f" . "File")
       ( "v" . "View")
       ( "w" . "Window")
       ( "x" . "Utils")
       ( "z" . "Repeat")
       ( "t" . "Tab")
       ( "h" . "Help")
       ( "j" . "Project")
       ( "c" . "Code")
       ( "d" . "Debug")
       ( "l" . "Emacs Lisp")
       ( "s" . "Lisp")
       ( "g" . "Git")
       ( "m" . "Multiple Cursors")
       ( "n" . "Notes"))
    "Alist of (KEY . DESCRIPTION) for quick menu groups.")

  (eval
   `(mo-quick-menu-definer
      :prefix-map 'mo-quick-menu-map
      :which-key "Quick menu prefix key"
      ,@(mapcan (lambda (group)
                  (list (car group) `'(:which-key ,(cdr group))))
                mo--quick-menu-groups))))

;; Init disp-table for display table configuration
(use-package disp-table
  :straight nil
  :hook
  ;; Draw tty child frame borders and menus with unicode glyphs
  ( tty-setup . standard-display-unicode-special-glyphs))

;; Init xterm for xterm compatible terminal support
;; The library is not on load-path; it is loaded by the tty init machinery
(use-package xterm
  :straight nil
  :defer t
  :init
  ;; Propagate cursor shape and color changes to the terminal
  (setq xterm-update-cursor t))

;; Init evil mode for Vim emulation in Emacs
(use-package evil
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "C-h" #'evil-window-move-far-left
    "C-j" #'evil-window-move-very-bottom
    "C-k" #'evil-window-move-very-top
    "C-l" #'evil-window-move-far-right
    "v" #'evil-window-vsplit
    "C-v" #'mo-evil-vsplit-left
    "s" #'evil-window-split
    "C-s" #'mo-evil-split-above
    "c" #'evil-window-delete
    "+" #'evil-window-increase-height
    "-" #'evil-window-decrease-height
    ">" #'evil-window-increase-width
    "<" #'evil-window-decrease-width)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    ;; Bind <escape> too, as escape events decoded on ttys skip the ESC translation
    "ESC" #'evil-ex-nohighlight
    "<escape>" #'evil-ex-nohighlight)
  ;; We want C-f for moving forward a word
  ( :keymaps 'evil-ex-completion-map
    "C-f" nil
    "C-b" nil
    "C-a" nil
    "C-." #'evil-ex-command-window)
  ( :keymaps 'evil-command-line-map
    "C-f" nil
    "C-b" nil
    "C-a" nil
    "M-r" #'evil-paste-from-register)
  ( :states 'motion
    ;; We want C-<num> for jumping between tabs
    "C-6" nil
    "C-S-d" #'evil-scroll-up)
  ( :states 'insert
    ;; Evil, for historical reasons, binds the <delete> key to delete-char.
    ;; Today this is unnecessary, and may override other modes keybindings.
    "<delete>" nil)
  ;; Line motion should never trigger jump recentering
  :recenter-jump-never
  ( evil-next-line
    evil-previous-line
    evil-next-visual-line
    evil-previous-visual-line)
  :init
  ;; Needed for evil-collection
  (setq evil-want-keybinding nil)
  ;; Enable in minibuffer
  (setq evil-want-minibuffer t)
  ;; Undo
  (setq evil-undo-system 'undo-redo)
  (setq evil-want-fine-undo t)
  ;; Enable Emacs native bindings in insert mode
  (setq evil-disable-insert-state-bindings t)
  (setq evil-want-C-u-delete nil)
  (setq evil-want-C-w-delete nil)
  ;; Yanking
  (setq evil-want-Y-yank-to-eol t)
  ;; Use evil search instead of the native search module
  (setq evil-search-module 'evil-search)
  ;; Set word search to look for symbol boundaries
  (setq evil-symbol-word-search t)
  ;; Do not keep highlighting after search
  (setq evil-ex-search-persistent-highlight nil)
  ;; Set end of line selection to not include the newline character
  (setq evil-want-visual-char-semi-exclusive t)
  ;; Don't kill text when pasting over it
  (setq-default evil-kill-on-visual-paste nil)
  ;; Respect visual line mode
  (setq evil-respect-visual-line-mode t)
  ;; Create split windows below
  (setq evil-split-window-below t)
  ;; Create vertical split windows to the right
  (setq evil-vsplit-window-right t)
  ;; Cursor can move beyond eol to support Emacs sexp movement
  (setq evil-move-beyond-eol t)
  :config
  (defun mo-evil-split-above ()
    "Split and create a new window above."
    (interactive)
    (let ((evil-split-window-below nil))
      (call-interactively #'evil-window-split)))

  (defun mo-evil-vsplit-left ()
    "Vertically split and create a new window to the left."
    (interactive)
    (let ((evil-vsplit-window-right nil))
      (call-interactively #'evil-window-vsplit)))

  ;; Continue resizing windows without re-entering the quick menu
  (defvar-keymap mo-evil-window-resize-repeat-map
    "+" #'evil-window-increase-height
    "-" #'evil-window-decrease-height
    ">" #'evil-window-increase-width
    "<" #'evil-window-decrease-width)
  (dolist (cmd '( evil-window-increase-height
                  evil-window-decrease-height
                  evil-window-increase-width
                  evil-window-decrease-width))
    (put cmd 'repeat-map 'mo-evil-window-resize-repeat-map))

  (defun mo-evil-correct-last-sexp (command &rest args)
    "In normal-state or motion-state, last sexp ends at point."
    ;; A false evil-move-beyond-eol is covered by evil-collection
    (if (and evil-move-beyond-eol
             (or (evil-normal-state-p) (evil-motion-state-p)))
        (save-excursion
          (unless (or (eobp) (eolp)) (forward-char))
          (apply command args))
      (apply command args)))

  ;; Set word movement to operate on symbol boundaries
  (defalias #'forward-evil-word #'forward-evil-symbol)
  ;; Start with Emacs mode in rustic-popup-mode buffers
  (evil-set-initial-state 'rustic-popup-mode 'emacs)
  ;; Start minibuffers in insert mode
  (evil-set-initial-state 'minibuffer-mode 'insert)
  ;; Start gh-notify buffers in insert state for filtering by typing
  (evil-set-initial-state 'gh-notify-mode 'insert)
  ;; Start NetHack map and menu buffers in Emacs mode
  (evil-set-initial-state 'nethack-map-mode 'emacs)
  (evil-set-initial-state 'nethack-menu-mode 'emacs)
  ;; Start NetHack read-only buffers in normal state
  (add-to-list 'evil-buffer-regexps '( "\\`\\*text\\* [0-9]+\\'" . normal))
  (add-to-list 'evil-buffer-regexps '( "\\`\\*nethack inventory\\*\\'" . normal))
  (evil-mode 1))

;; Init Emacs core settings
(use-package emacs
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "n w" #'widen
    "n f" #'narrow-to-defun
    "n r" #'narrow-to-region)
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "k" #'kill-process
    "s" #'modify-syntax-entry
    "r" #'abort-recursive-edit)
  ( :keymaps 'mo-quick-menu-map
    :prefix "l"
    "b" #'mo-toggle-lexical-binding)
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "r" #'redraw-display)
  ( :keymaps 'override
    "M-<print>" #'mo-export-frame-screenshot)
  ( :keymaps 'emacs-lisp-mode-map
    "C-M-s-r" #'eval-region)
  :hook
  ;; Recenter after a command jumps point off-window
  ( post-command . mo--recenter-on-jump)
  ( tty-setup . (lambda ()
                  ;; Decode 8-bit meta characters as multi-modifier key chords
                  (dolist (char (number-sequence ?! ?~))
                    (define-key input-decode-map (string (+ char 128))
                                (kbd (concat "C-M-s-"
                                             (if (<= ?A char ?Z)
                                                 (concat "S-" (string (downcase char)))
                                               (string char))))))
                  ;; Decode CSI-u sequences that xterm.el does not register
                  (dolist (pair '( ( "\e[27;5~" . "C-<escape>")
                                   ( "\e[27;7u" . "C-M-<escape>")
                                   ( "\e[50;5u" . "C-2")
                                   ( "\e[51;5u" . "C-3")
                                   ( "\e[52;5u" . "C-4")
                                   ( "\e[53;5u" . "C-5")
                                   ( "\e[54;5u" . "C-6")
                                   ( "\e[55;5u" . "C-7")
                                   ( "\e[56;5u" . "C-8")
                                   ( "\e[32;5u" . "C-SPC")
                                   ( "\e[127;3u" . "M-<backspace>")
                                   ( "\e[96;5u" . "C-`")
                                   ( "\e[126;5u" . "C-~")
                                   ( "\e[123;5u" . "C-{")
                                   ( "\e[125;5u" . "C-}")
                                   ( "\e[124;5u" . "C-|")
                                   ( "\e[96;7u" . "C-M-`")
                                   ( "\e[123;7u" . "C-M-{")
                                   ( "\e[125;7u" . "C-M-}")
                                   ( "\e[100;6u" . "C-S-d")
                                   ( "\e[106;6u" . "C-S-j")
                                   ( "\e[107;6u" . "C-S-k")
                                   ( "\e[108;6u" . "C-S-l")
                                   ( "\e[112;6u" . "C-S-p")
                                   ( "\e[111;8u" . "C-M-S-o")
                                   ( "\e[32;15u" . "C-M-s-SPC")
                                   ( "\e[1;15A" . "C-M-s-<up>")
                                   ( "\e[1;15B" . "C-M-s-<down>")
                                   ( "\e[1;15C" . "C-M-s-<right>")
                                   ( "\e[1;15D" . "C-M-s-<left>")))
                    (define-key input-decode-map (car pair) (kbd (cdr pair))))
                  ;; Decode S-<f1> directly instead of through terminfo's <f13>, so it is
                  ;; also read as S-<f1> after a prefix key
                  (define-key input-decode-map "\e[1;2P" (kbd "S-<f1>"))
                  ;; Fall back to M-DEL when M-<backspace> is unbound, as on graphical frames
                  (define-key local-function-key-map [M-backspace] [?\M-\d])))
  ;; Line motion should never trigger jump recentering
  :recenter-jump-never
  ( next-line previous-line)
  :config
  (defun mo-toggle-lexical-binding ()
    "Toggle lexical binding in the current buffer."
    (interactive)
    (message "Lexical binding is %s."
             (if (setq lexical-binding (not lexical-binding)) "on" "off")))
  (defun mo-export-frame-screenshot ()
    "Export a screenshot of the selected frame into a png image buffer."
    (interactive)
    (let ((data (x-export-frames nil 'png))
          (buffer (generate-new-buffer
                   (format-time-string "screenshot-%Y%m%d-%H%M%S.png"))))
      (with-current-buffer buffer
        (set-buffer-multibyte nil)
        (insert data)
        (set-buffer-file-coding-system 'no-conversion)
        (image-mode))
      (pop-to-buffer buffer)))
  ;; Frame shape and startup-display inhibits are set in early-init.el so the
  ;; initial frame is created with the right geometry, avoiding a reflow.
  ;; Scroll incrementally
  (setq scroll-step 1)
  ;; Don't automatically recenter after scrolling
  (setq scroll-conservatively 101)
  ;; Center the view on locations that commands jump to, while keeping
  ;; incremental scrolling at the window edges. A low `scroll-conservatively'
  ;; cannot replace this, as line motion can cross tall overlays
  ;; (e.g. inline annotations), moving point many screen lines at once and
  ;; triggering a redisplay-based recentering.
  (defvar mo-recenter-jump-min-lines 2
    "Minimum number of screen lines outside the window that counts as a jump.")
  (defun mo--recenter-on-jump ()
    "Recenter the window when the last command moved point off-window.
Commands can control this with their `mo-recenter-jump' symbol
property: `always' recenters even when point is still visible, while
`never' disables recentering, keeping incremental scrolling at the
window edges unaffected."
    (when (and (not (minibufferp))
               (eq (current-buffer) (window-buffer)))
      (let ((jump-type (or (and (symbolp this-command)
                                (get this-command 'mo-recenter-jump))
                           (and (symbolp real-this-command)
                                (get real-this-command 'mo-recenter-jump)))))
        (cond
         ((eq jump-type 'always) (recenter))
         ((eq jump-type 'never))
         ((and (symbolp this-command) (get this-command 'scroll-command)))
         (t
          (let* ((start (window-start))
                 (end (window-end nil t))
                 (lines-out (cond
                             ((< (point) start) (count-screen-lines (point) start))
                             ((>= (point) end) (count-screen-lines end (point)))
                             (t 0))))
            (when (> lines-out mo-recenter-jump-min-lines)
              (recenter))))))))
  ;; Don't create lock files
  (setq create-lockfiles nil)
  ;; Configure auto-save-list
  (setq auto-save-list-file-prefix (mo-cache-path "auto-save-list/.saves-"))
  ;; Disable bell audio
  (setq ring-bell-function 'ignore)
  ;; Use short answers e.g. y or n
  (setq use-short-answers t)
  ;; Truncate lines by default
  (setq truncate-lines t)
  ;; Disable double space at sentence end
  (setq sentence-end-double-space nil)
  ;; Draw the underline at the descent line
  (setq x-underline-at-descent-line t)
  ;; Display fringes outside the margins, next to the window edge
  (setq-default fringes-outside-margins t)
  ;; Enable recursive minibuffer
  (setq enable-recursive-minibuffers t)
  ;; Keep other terminals' keyboards active during a recursive edit
  (setq multiple-terminals-merge-keyboards t)
  ;; Set tab width
  (setq-default tab-width 4)
  ;; Enable indentation and completion using the TAB key
  (setq tab-always-indent 'complete)
  ;; Do not ignore extensions
  (setq completion-ignored-extensions nil)
  ;; Increase saved history size
  (setq history-length 1000)
  ;; Remove duplicate entries from history
  (setq history-delete-duplicates t)
  ;; Cap command history
  (put 'command-history 'history-length 100)
  ;; Increase undo limits
  (setq undo-limit 33554432)
  (setq undo-strong-limit 50331648)
  (setq undo-outer-limit 134217728)
  ;; Bind super keys in Windows
  (setq w32-lwindow-modifier 'super)
  (setq w32-rwindow-modifier 'super)
  ;; Enable scrolling left
  (put 'scroll-left 'disabled nil)
  ;; Skip bidirectional text scanning for LTR-only usage
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)
  (setq bidi-inhibit-bpa t)
  ;; Defer fontification while typing for smoother input
  (setq redisplay-skip-fontification-on-input t)
  ;; Show a backtrace on redisplay errors instead of swallowing them
  (setq backtrace-on-redisplay-error t)
  ;; Hide cursor and selection highlight in non-focused windows
  (setq-default cursor-in-non-selected-windows nil)
  (setq highlight-nonselected-windows nil)
  ;; Collapse the minor mode indicators in the modeline
  (setq mode-line-collapse-minor-modes '( not dired-async--modeline-mode))
  ;; Remove vc info from modeline
  (setq-default mode-line-format (remove '(vc-mode vc-mode) (default-value 'mode-line-format)))
  ;; Show a continuous modeline bar on ttys instead of the dashes filler
  (setq mode-line-end-spaces nil))

;; Init files for file related functionality
(use-package files
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    ;; Quick save key binding
    "S-<f1>" #'save-buffer)
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "f" #'find-file
    "C-f" #'find-file-literally
    "s" #'find-sibling-file
    "w" #'write-file
    "r" #'recover-this-file
    "C-r" #'rename-visited-file)
  ( :keymaps 'mo-quick-menu-map
    :prefix "l"
    "l" #'load-file
    "c" #'mo-open-init-file)
  ( :keymaps 'emacs-lisp-mode-map
    "C-M-s-b" #'eval-buffer)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "r" #'revert-buffer-quick
    "C-r" #'mo-reload-dir-locals-current-buffer)
  ( :keymaps 'mo-quick-menu-map
    "q" #'save-buffers-kill-terminal
    "C-q" #'restart-emacs)
  :config
  (defun mo-open-init-file ()
    "Open the user's init file."
    (interactive)
    (find-file user-init-file))
  (defun mo-reload-dir-locals-current-buffer ()
    "Reload dir-locals for the current buffer."
    (interactive)
    (hack-dir-local-variables-non-file-buffer))
  ;; Do not prevent remembering "risky" local variables
  (advice-add 'risky-local-variable-p :override #'ignore)
  ;; Trust own elisp files for macro expansion in analysis tooling
  (setq trusted-content '( "~/.emacs.d/"))
  ;; Configure backup and auto-saves
  (setq backup-directory-alist `( ( "." . ,(mo-cache-path "backups"))))
  (setq backup-by-copying t)
  (setq delete-old-versions t)
  (setq version-control t)
  (setq kept-new-versions 6)
  (setq kept-old-versions 2)
  ;; Hash auto-save file names to avoid file name length limits
  (setq auto-save-file-name-transforms `( ( ".*" ,(mo-cache-path "backups/") sha256)))
  (setq auto-save-include-big-deletions t)
  (setq auto-save-no-message t)
  ;; Ask for confirmation before exiting emacs
  (setq confirm-kill-emacs #'y-or-n-p)
  (setq remote-file-name-access-timeout 5)
  ;; Skip lock files for remote files, avoiding extra remote round trips
  ;; on editing. Requires that no other session edits the same files.
  (setq remote-file-name-inhibit-locks t))

;; Init frame for managing frames
(use-package frame
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "f" #'make-frame-command
    "c" #'delete-frame
    "u" #'undelete-frame)
  :config
  ;; Disable cursor blink
  (blink-cursor-mode 0)
  ;; Set font
  (set-frame-font mo-font nil t)
  (undelete-frame-mode)
  ;; Separate side by side windows with a thin divider (graphical frames only)
  (setq window-divider-default-places 'right-only)
  (setq window-divider-default-right-width 1)
  (window-divider-mode))

;; Init window for managing windows
(use-package window
  :demand t
  :straight nil
  :general
  ( :keymaps 'override
    "C-M->" #'other-window-prefix
    "C-M-<" #'same-window-prefix)
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "=" #'balance-windows
    "C-c" #'delete-other-windows
    "q" #'quit-window
    "x" #'mo-quit-other-window
    "d" #'toggle-window-dedicated
    "M-s" #'split-root-window-below
    "M-v" #'split-root-window-right)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "q" #'mo-quit-window-kill-buffer)
  :config
  (defun mo-quit-other-window ()
    "Quit the other window."
    (interactive)
    (quit-window nil (previous-window)))
  (defun mo-quit-window-kill-buffer ()
    "Quit and kill window."
    (interactive)
    (quit-window t))
  ;; Resize all windows proportionally when splitting
  (setq window-combination-resize t)
  ;; Prefer horizontal window splitting over vertical
  (setq split-window-preferred-direction 'horizontal)
  ;; Increase width splitting threshold for wider screens
  (setq split-width-threshold 180)
  ;; Skip star buffers when cycling to the previous or next buffer
  (setq switch-to-prev-buffer-skip-regexp "\\`\\*")
  ;; A fast key binding for showing the next command's result in another window.
  ;; Make sure it also works when the command is using 'switch-to-buffer'.
  (setq switch-to-buffer-obey-display-actions t))

;; Init window-x for extended window layout commands
(use-package window-x
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "o" #'rotate-windows
    "C-o" #'rotate-windows-back
    "t" #'window-layout-transpose))

;; Init windmove for directional window selection
(use-package windmove
  :straight nil
  :general
  ( :keymaps 'override
    "C-M-s-<right>" #'windmove-right
    "C-M-s-<left>" #'windmove-left
    "C-M-s-<up>" #'windmove-up
    "C-M-s-<down>" #'windmove-down)
  :config
  (defun mo--windmove-closest-frame (dir)
    "Return the closest visible frame in direction DIR, or nil if none."
    (let* ((horizontal (memq dir '( left right)))
           (backward (memq dir '( left up)))
           (frame-coord (lambda (frame)
                          (let ((position (frame-position frame)))
                            (if horizontal (car position) (cdr position)))))
           (current-coord (funcall frame-coord (selected-frame)))
           closest)
      (dolist (frame (visible-frame-list) closest)
        (let ((coord (funcall frame-coord frame)))
          (when (and (not (eq frame (selected-frame)))
                     (not (frame-parent frame))
                     (if backward (< coord current-coord) (> coord current-coord))
                     (or (not closest)
                         (if backward
                             (> coord (funcall frame-coord closest))
                           (< coord (funcall frame-coord closest)))))
            (setq closest frame))))))
  (defun mo--windmove-select-frame (func dir &rest args)
    "Select the closest frame in direction DIR when no window is found."
    (condition-case err
        (apply func dir args)
      (user-error
       (let ((frame (mo--windmove-closest-frame dir)))
         (if frame
             (select-frame-set-input-focus frame)
           (signal err))))))
  ;; Jump to the frame in the same direction when running out of windows
  (advice-add 'windmove-do-window-select :around #'mo--windmove-select-frame)
  ;; Repeated commands should keep signaling, so the frame jump advice can fire
  (setq windmove-allow-repeated-command-override nil))

;; Init simple for basic and general Emacs commands
(use-package simple
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    "<insert>" #'mo-toggle-scratch-buffer)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "t" #'toggle-truncate-lines
    "C-v" #'visual-line-mode
    "f" #'auto-fill-mode
    "C-f" #'set-fill-column
    "C-i" #'clone-indirect-buffer
    "k" #'kill-current-buffer)
  ( :keymaps 'mo-quick-menu-map
    ;; Universal argument key binding
    "u" #'universal-argument)
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    ;; List all sub processes
    "C-p" #'list-processes
    "x" #'async-shell-command)
  ( :keymaps 'mo-quick-menu-map
    :prefix "l"
    "e" #'eval-expression)
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "RET" #'mo-async-run-code)
  ( :states 'motion
    "g \"" #'end-of-buffer)
  ( :states 'motion
    "g '" #'beginning-of-buffer)
  :general
  ( :states '( normal visual)
    "z C" #'count-words)
  :config
  (defvar-local mo-run-code-command nil
    "A local var that stores the run code command.
To be used with `mo-async-run-code'.")
  (put 'mo-run-code-command 'safe-local-variable 'stringp)

  (defun mo-async-run-code ()
    "Run code by asynchronously executing `mo-run-code-command'.
When running with a prefix argument, or if `mo-run-code-command' is null, prompt
the user to input the run command."
    (interactive)
    (setq-local mo-run-code-command
                (if (and (not current-prefix-arg)
                         (and (boundp 'mo-run-code-command) mo-run-code-command))
                    mo-run-code-command
                  (read-string "Run code command: ")))
    (let ((default-directory (project-root (project-current t))))
      (async-shell-command mo-run-code-command "*Run Code Command*")))

  (defun mo-toggle-scratch-buffer ()
    "Toggle the scratch buffer."
    (interactive)
    (let ((window (get-buffer-window "*scratch*")))
      (if window
          (quit-window nil window)
        (scratch-buffer))))

  ;; Set a wide enough default fill-column
  (setq-default fill-column 100)
  ;; Disable default tab indentation
  (setq-default indent-tabs-mode nil)
  ;; Disable blinking matching paren as we use show-paren-mode instead
  (setq blink-matching-paren nil)
  ;; Show cursor's column number
  (setq column-number-mode t)
  ;; Create a new buffer if async shell buffer already in use
  (setq async-shell-command-buffer 'new-buffer)
  ;; Preserve system clipboard in kill ring before overwriting
  (setq save-interprogram-paste-before-kill t)
  ;; Deduplicate kill ring entries
  (setq kill-do-not-save-duplicates t)
  ;; Disable auto-save for remote files
  (setq remote-file-name-inhibit-auto-save t)
  ;; After C-u C-SPC, keep popping with just C-SPC
  (setq set-mark-command-repeat-pop t)
  ;; Hide commands in M-x that are inapplicable to the current buffer modes
  (setq read-extended-command-predicate #'command-completion-default-include-p))

;; Init custom for declaring and initializing user options
(use-package custom
  :straight nil
  :config
  (defun mo-run-enable-theme-functions ()
    "Run `enable-theme-functions' for the currently enabled theme."
    (run-hook-with-args 'enable-theme-functions (car custom-enabled-themes)))
  :hook
  ;; Fire up theme hook after init
  ( after-init . mo-run-enable-theme-functions))

;; Init cus-edit for creating and editing customize buffers
(use-package cus-edit
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "C-l" #'mo-customize-dirlocals-project)
  :preface
  (defun mo-customize-dirlocals-project ()
    "Customize the dir-locals file in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (let ((default-directory (project-root (project-current t))))
        (customize-dirlocals))))
  :config
  ;; Set customization file path
  (setq custom-file (expand-file-name "custom.el" user-emacs-directory)))

;; Init minibuffer for minibuffer support
(use-package minibuffer
  :straight nil
  :config
  ;; Ignore case on file name completions
  (setq read-file-name-completion-ignore-case t)
  ;; Don't overlay the contents of non-selected minibuffers
  (minibuffer-nonselected-mode -1))

;; Init imenu for imenu support
(use-package imenu
  :straight nil
  :config
  (setq imenu-max-item-length nil))

;; Init ibuffer for editing buffer lists
(use-package ibuffer
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "i" #'ibuffer)
  :hook
  ;; Keep the buffer list in sync with buffer changes
  ( ibuffer-mode . ibuffer-auto-mode)
  :custom
  ( ibuffer-formats '((mark modified read-only locked
                            " " (name 50 50 :left :elide)
				            " " (size 9 -1 :right)
				            " " (mode 16 16 :left :elide) " " filename-and-process)
			          (mark " " (name 16 -1) " " filename)))
  ;; Show buffer sizes in a human readable format
  ( ibuffer-human-readable-size t)
  ;; Show the column titles in the header line
  ( ibuffer-use-header-line 'title))

;; Init ibuffer-project for grouping buffers per project in ibuffer
(use-package ibuffer-project
  :functions ( ibuffer-project-generate-filter-groups
               ibuffer-do-sort-by-project-file-relative)
  :defines ( ibuffer-filter-groups ibuffer-sorting-mode)
  :hook
  ( ibuffer . mo-ibuffer-project-init)
  :config
  (defun mo-ibuffer-project-init ()
    "Init ibuffer-project."
    (setq ibuffer-filter-groups (ibuffer-project-generate-filter-groups))
    (unless (eq ibuffer-sorting-mode 'project-file-relative)
      (ibuffer-do-sort-by-project-file-relative))))

;; Init repeat for repeating previous commands
(use-package repeat
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "z"
    "z" #'repeat)
  :config
  (repeat-mode))

;; Init kmacro for keyboard macros
(use-package kmacro
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "k"
    "k" #'kmacro-start-macro-or-insert-counter
    "c" #'kmacro-end-or-call-macro
    "e" #'kmacro-edit-macro
    "C-e" #'kmacro-step-edit-macro
    "s" #'kmacro-set-counter
    "f" #'kmacro-set-format
    "r" #'kmacro-edit-lossage
    "v" #'kmacro-view-macro
    "d" #'kmacro-delete-ring-head
    "n" #'kmacro-cycle-ring-next
    "p" #'kmacro-cycle-ring-previous)
  ;; Unbind global macro bindings
  ( :keymaps 'global
    "<f3>" nil
    "<f4>" nil))

;; Init macros for controlling macros
(use-package macros
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "k"
    "q" #'kbd-macro-query))

;; Init env for manipulating environment variables
(use-package env
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "e" #'setenv))

;; Init modus-operandi-emacs for non-package related functionality
(use-package modus-operandi-emacs
  :after ( simple project tab-bar vertico consult)
  :straight nil
  :no-require t ; Not a package
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "p" #'mo-copy-file-path)
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "j" #'mo-open-project-with-tab
    ;; Bind <escape> too, as escape events decoded on ttys skip the ESC translation
    "ESC" #'mo-close-project-with-tab
    "<escape>" #'mo-close-project-with-tab
    "RET" #'mo-execute-predefined-command)
  ( :keymaps 'vertico-map
    "C-<return>" #'mo-minibuffer-insert-file-pattern
    "C-S-<return>" #'mo-minibuffer-insert-file-excl-pattern)
  :functions ( easysession-add-load-handler easysession-add-save-handler)
  :preface
  (defun mo-copy-file-path ()
    "Copy the full path of the current buffer's file."
    (interactive)
    (if (derived-mode-p 'dired-mode)
        (dired-copy-filename-as-kill 0)
      (when buffer-file-name
        (kill-new buffer-file-name)
        (message "%s" buffer-file-name))))

  (defvar mo--project-tabs nil
    "Alist mapping project root directories to their tab names.")

  (defun mo--save-project-tabs (buffers)
    "Save the project tabs list in the session, passing BUFFERS through."
    `( ( key . "mo-project-tabs")
       ( value . ,mo--project-tabs)
       ( remaining-buffers . ,buffers)))

  (defun mo--load-project-tabs (session-data)
    "Restore the project tabs list from SESSION-DATA."
    (setq mo--project-tabs (assoc-default "mo-project-tabs" session-data)))

  (with-eval-after-load 'easysession
    (easysession-add-save-handler #'mo--save-project-tabs)
    (easysession-add-load-handler #'mo--load-project-tabs))

  (defun mo--project-tab-root ()
    "Return the root directory of the project associated with the current tab.
Return nil if the current tab is not associated with an open project."
    (when-let* ((tab-name (alist-get 'name (tab-bar--current-tab)))
                (root (car (rassoc tab-name mo--project-tabs))))
      (when (file-directory-p root)
        (file-name-as-directory root))))

  (defun mo--project-tab-foreign-buffer-p ()
    "Return non-nil if the current buffer is outside the current tab's project."
    (when-let* ((tab (assq 'current-tab (frame-parameter nil 'tabs)))
                ((alist-get 'explicit-name tab))
                (root (car (rassoc (alist-get 'name tab) mo--project-tabs)))
                (dir default-directory))
      ;; Expand only local "~" directories, as remote ones start with "/"
      (not (string-prefix-p (concat root "/")
                            (if (string-prefix-p "/" dir)
                                dir
                              (expand-file-name dir))))))

  (defmacro mo-with-project-tab-scope (&rest body)
    "Evaluate BODY with `default-directory' set to the current tab's project root.
If the current tab is not associated with an open project, evaluate BODY
with the scope unchanged."
    (declare (indent 0) (debug t))
    `(let ((default-directory (or (mo--project-tab-root) default-directory)))
       ,@body))

  (defun mo-open-project-with-tab ()
    "Open project with new tab.
Tab is named after the project's name.
If the project is already open in a tab, jump to that tab instead."
    (interactive)
    (tab-bar-new-tab)
    (condition-case err
        (let* ((project-dir (project-prompt-project-dir))
               (project-key (directory-file-name (expand-file-name project-dir)))
               (open-tab (alist-get project-key mo--project-tabs nil nil #'equal)))
          (if (and open-tab (tab-bar--tab-index-by-name open-tab))
              (progn
                (tab-bar-close-tab)
                (tab-bar-switch-to-tab open-tab)
                (message "Project already open"))
            (project-switch-project project-dir)
            (let ((tab-name nil))
              (cl-loop for path-part in (reverse (file-name-split project-key))
                       do (setq tab-name (file-name-concat path-part tab-name))
                       while (tab-bar--tab-index-by-name tab-name))
              (tab-bar-rename-tab tab-name)
              (setq mo--project-tabs
                    (cl-delete tab-name mo--project-tabs :key #'cdr :test #'equal))
              (setf (alist-get project-key mo--project-tabs nil nil #'equal)
                    tab-name)
              ;; Refresh the project marker of windows already showing buffers
              (force-mode-line-update t))))
      (quit
       (tab-bar-close-tab))))

  (defun mo-close-project-with-tab ()
    "Kill project buffers and close tab.
Tab is named after the project's name."
    (interactive)
    (mo-with-project-tab-scope
      (let ((project-key (directory-file-name
                          (expand-file-name (project-root (project-current t))))))
        (call-interactively #'project-kill-buffers)
        (setq mo--project-tabs (assoc-delete-all project-key mo--project-tabs))))
    (tab-bar-close-tab))

  (defvar-local mo-predefined-commands nil
    "An alist containing command names and their respective command lines.")
  (put 'mo-predefined-commands 'safe-local-variable #'listp)

  (defun mo--project-predefined-commands (project-dir)
    "Return the predefined commands defined in PROJECT-DIR's dir-locals."
    (with-temp-buffer
      (setq default-directory project-dir)
      (hack-dir-local-variables-non-file-buffer)
      mo-predefined-commands))

  (defun mo-execute-predefined-command ()
    "Select and execute a predefined command or Elisp code."
    (interactive)
    (mo-with-project-tab-scope
      (let* ((project-dir (project-root (project-current t)))
             (commands (mo--project-predefined-commands project-dir))
             (command (cdr
                       (assoc
                        (completing-read
                         "Execute Command: "
                         commands
                         nil
                         t)
                        commands))))
        (let ((default-directory project-dir))
          (cond
           ((stringp command)
            (async-shell-command command))
           ((listp command)
            (eval command))
           (t
            (error "Invalid command type: must be string or list")))))))

  (defun mo-show-modified-buffer-changes ()
    "If a buffer is different from its file, show the changes."
    (let ((buffer buffer-file-name))
      ;; Check for buffer modification first, so unmodified remote buffers are
      ;; killed without remote file checks. Skip remote files when the
      ;; connection is down, as checking for file existence might block on a
      ;; reconnection attempt
      (when (and buffer
                 (buffer-modified-p)
                 (or (not (file-remote-p buffer))
                     (file-remote-p buffer nil t))
                 (file-exists-p buffer))
        (let ((diff-window (diff-buffer-with-file)))
          (add-hook 'kill-buffer-hook
                    (lambda ()
                      (quit-window nil diff-window))
                    nil t))))
    t)

  (defvar mo-minibuffer-file-excl-pattern '( ".*?" . ".*?:[[:digit:]]+:")
    "Minibuffer file exclusion pattern.")

  (defun mo-minibuffer-insert-file-excl-pattern ()
    "Insert a file exclusion pattern to the minibuffer filter."
    (interactive)
    (mo-minibuffer-insert-file-pattern t))

  (defun mo-minibuffer-insert-file-pattern (&optional arg)
    "Insert a file pattern to the minibuffer filter.
If universal ARG is set, exclude the pattern."
    (interactive "P")
    (when (minibufferp)
      (let* ((consult-asyncp (member consult-async-map (current-local-map)))
             (consult-async-style (and consult-asyncp consult-async-split-style))
             (consult-async-delimiter ?`)
             (prompt-end (minibuffer-prompt-end)))
        (if consult-async-style
            (progn
              (unless (eq consult-async-style 'perl)
                (user-error "Only 'perl' consult async split style is supported"))
              ;; Ensure initial consult async delimiter
              (goto-char prompt-end)
              (unless (eq (char-after) consult-async-delimiter)
                (insert consult-async-delimiter))
              ;; Ensure the second async delimiter
              (goto-char (point-max))
              (if (> (how-many (char-to-string consult-async-delimiter) prompt-end) 1)
                  (insert " ")
                (insert consult-async-delimiter)))
          (goto-char (point-max))
          (unless (eq (minibuffer-prompt-end) (point))
            (insert " ")))

        ;; Insert negation operator, if excluding
        (when arg
          (insert "!"))

        ;; Insert file pattern
        (dolist (pattern (list (car mo-minibuffer-file-excl-pattern)
                               (cdr mo-minibuffer-file-excl-pattern)))
          (insert (propertize pattern 'display (propertize (make-string 1 ?:) 'face 'shadow))))
        (backward-char (length (cdr mo-minibuffer-file-excl-pattern))))))

  ;; Modeline configuration
  (defvar-local mo-lsp-mode-mode-line nil
    "Holds the modeline list for lsp-mode.")

  ;; Needed for displaying in `mode-line-format'
  (put 'mo-lsp-mode-mode-line 'risky-local-variable t)

  ;; Add lsp modeline string to modeline format
  (setq-default mode-line-format (append
                                  (butlast (default-value 'mode-line-format) 2)
                                  (list 'mo-lsp-mode-mode-line)
                                  (last (default-value 'mode-line-format) 2)))

  (defvar mo-project-tab-mode-line
    '( :eval (when (and (not (window-parameter nil 'window-side))
                        (mo--project-tab-foreign-buffer-p))
               (propertize " ⊘" 'face 'warning 'help-echo "Not in this tab's project")))
    "Mode line marker for buffers outside the current tab's project.
Buffers in side windows, such as popups, are not marked.")

  ;; Needed for displaying in `mode-line-format'
  (put 'mo-project-tab-mode-line 'risky-local-variable t)

  ;; Mark buffers outside the current tab's project after the buffer name
  (setq-default mode-line-format
                (cl-loop for element in (default-value 'mode-line-format)
                         collect element
                         when (eq element 'mode-line-buffer-identification)
                         collect 'mo-project-tab-mode-line))

  :config
  ;; When killing a modified buffer, show the changes
  (add-to-list 'kill-buffer-query-functions #'mo-show-modified-buffer-changes t))

;; Add evil key bindings to other, non-default, modes
(use-package evil-collection
  :after ( general evil xref magit sly)
  :commands ( general-define-key
              evil-collection-init)
  :defines ( evil-collection-want-find-usages-bindings
             evil-collection-want-unimpaired-p
             evil-collection-key-blacklist)
  :demand t
  :config
  ;; We have our own find references key binding. Remove evil-collection's one.
  ;; evil-collection's find usages overrides evil-mc key bindings.
  (setq evil-collection-want-find-usages-bindings nil)
  (setq evil-collection-want-unimpaired-p nil)
  (setq evil-collection-key-blacklist '( "S-<f1>" "M-o"))
  (evil-collection-init)

  ;; Init dired+ for additional dired functionality
  ;; Init the package after evil-collection is both loaded and configured, so directory
  ;; reusing will be configured correctly.
  (use-package dired+
    :functions diredp-toggle-find-file-reuse-dir
    :defines diredp-ignore-compressed-flag
    :hook
    ( enable-theme-functions . mo-diredp-window-configure-theme)
    :config
    (defun mo-diredp-window-configure-theme (_theme)
      "Set dired+ theme configuration."
      (set-face-attribute 'diredp-compressed-file-name nil :foreground "green3"))
    :custom
    ( diredp-hide-details-initially-flag nil)
    ( diredp-ignore-compressed-flag nil)
    :config
    (diredp-toggle-find-file-reuse-dir 1)
    ;; These hooks seem to degrade performance on some scenarios
    (remove-hook 'dired-after-readin-hook 'diredp-nb-marked-in-mode-name)
    (remove-hook 'dired-mode-hook 'diredp-nb-marked-in-mode-name)))

;; Init evil-org for supporting evil key bindings in org-mode
(use-package evil-org
  :after org
  :functions evil-org-agenda-set-keys
  :hook
  ( org-mode . evil-org-mode)
  ( org-agenda-mode . evil-org-mode)
  :config
  ;; The key theme option is initialized only after the package file is
  ;; loaded, which discards a value set through `:custom'. Set it here
  ;; instead.
  (setopt evil-org-key-theme
          '( navigation textobjects additional shift calendar))
  (general-define-key
   :definer 'minor-mode
   :keymaps 'evil-org-mode
   :states 'normal
   "C-<return>" nil
   "C-S-<return>" nil)
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

;; Init evil-mc for supporting multiple cursors in evil mode
(use-package evil-mc
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "m"
    "RET" #'evil-mc-make-cursor-here
    "m" #'evil-mc-make-all-cursors
    "a" #'evil-mc-make-cursor-in-visual-selection-end
    "i" #'evil-mc-make-cursor-in-visual-selection-beg
    "o" #'evil-mc-make-cursor-move-next-line
    "C-o" #'evil-mc-make-cursor-move-prev-line
    "p" #'evil-mc-pause-cursors
    "C-p" #'evil-mc-resume-cursors
    "n" #'evil-mc-make-and-goto-next-match
    "C-n" #'evil-mc-make-and-goto-prev-match
    "s" #'evil-mc-skip-and-goto-next-match
    "C-s" #'evil-mc-skip-and-goto-prev-match
    "j" #'evil-mc-make-and-goto-next-cursor
    "C-j" #'evil-mc-skip-and-goto-next-cursor
    "k" #'evil-mc-make-and-goto-prev-cursor
    "C-k" #'evil-mc-skip-and-goto-prev-cursor
    "^" #'evil-mc-make-and-goto-first-cursor
    "$" #'evil-mc-make-and-goto-last-cursor
    "u" #'evil-mc-undo-last-added-cursor
    ;; Bind <escape> too, as escape events decoded on ttys skip the ESC translation
    "ESC" #'evil-mc-undo-all-cursors
    "<escape>" #'evil-mc-undo-all-cursors)
  :config
  (global-evil-mc-mode))

;; Init evil-surround for quickly adding paired surrounding characters
(use-package evil-surround
  :demand t
  :general
  ( :states 'visual
    "s" #'evil-surround-region)
  :config
  (global-evil-surround-mode 1))

;; Init anzu for showing additional search match info
(use-package anzu
  :functions global-anzu-mode
  :config
  (global-anzu-mode +1))

;; Init evil-anzu for anzu integration with evil search
(use-package evil-anzu
  :after evil)

;; Init avy for text zapping using free text and a timeout
(use-package avy
  :demand t
  :hook
  ( enable-theme-functions . mo-avy-configure-theme)
  :config
  :general
  ( :keymaps 'override
    "C-;" #'avy-goto-char-timer)
  :config
  (defun mo-avy-configure-theme (_theme)
    "Set avy theme configuration."
    ;; Better highlight the leading characters
    (set-face-attribute 'avy-lead-face nil :background "orange1")
    (set-face-attribute 'avy-lead-face-0 nil :background "gold2")
    (set-face-attribute 'avy-lead-face-1 nil :background "LightGoldenrod2")
    (set-face-attribute 'avy-lead-face-2 nil :background "LightGoldenrod2"))
  (setq avy-single-candidate-jump nil)
  (setq avy-all-windows 'all-frames)
  (setq avy-timeout-seconds 0.2))

;; Init evil-easymotion for using avy with evil motions
(use-package evil-easymotion
  :functions evilem-default-keybindings
  :config
  (evilem-default-keybindings ";"))

;; Init link-hint for quick link selection
(use-package link-hint
  :general
  ( :keymaps 'override
    "C-(" #'link-hint-open-link
    "C-M-(" #'mo-link-hint-open-link-other-window)
  :config
  (defun mo-link-hint-open-link-other-window ()
    "Open link in other window."
    (interactive)
    (other-window-prefix)
    (link-hint-open-link)))

;; Init evil-snipe for an improved 1 char evil search experience
(use-package evil-snipe
  :functions ( evil-snipe-mode evil-snipe-override-mode)
  :custom
  ( evil-snipe-override-evil-repeat-keys nil)
  ;; Search in the whole visible part of the buffer
  ( evil-snipe-scope 'whole-visible)
  ;; Be case sensitive only when the search includes capital letters
  ( evil-snipe-smart-case t)
  :config
  (evil-snipe-mode 1)
  (evil-snipe-override-mode 1))

;; Init expand-region for expanding the selected region by semantic units
(use-package expand-region
  :general
  ( :keymaps 'override
    "C-M-<return>" #'er/expand-region
    "C-M-<escape>" #'er/contract-region))

;; Init evil-numbers for increasing/decreasing number at point
(use-package evil-numbers
  :general
  ( :states '( normal visual)
    "z i" #'evil-numbers/inc-at-pt
    "z d" #'evil-numbers/dec-at-pt))

;; Init two-column for editing two-column texts
(use-package two-column
  :straight nil
  :general
  ;; Unbind global menu shortcut binding
  ( :keymaps 'global
    "<f2>" nil))

;; Init paredit for parenthetical editing in Emacs
(use-package paredit
  :straight ( :type git :host github :repo "emacsmirror/paredit")
  :general
  ( :keymaps 'paredit-mode-map
    "C-{" #'paredit-forward-barf-sexp
    "C-}" #'paredit-forward-slurp-sexp
    "M-{" #'paredit-backward-slurp-sexp
    "M-}" #'paredit-backward-barf-sexp
    "C-M-{" #'paredit-splice-sexp-killing-backward
    "C-M-}" #'paredit-splice-sexp-killing-forward
    "M-(" #'mo-paredit-wrap-round-with-space
    "C-M-(" #'paredit-wrap-round)
  :config
  (defun mo-paredit-wrap-round-with-space ()
    "Wrap the following S-expression and insert a space."
    (interactive)
    (paredit-wrap-round)
    (save-excursion
      (insert " ")))
  :hook
  (lisp-data-mode . enable-paredit-mode)
  (sly-mrepl . enable-paredit-mode))

;; Init evil-cleverparens for lisp modal editing
(use-package evil-cleverparens
  :demand t
  :general
  ( :keymaps 'evil-cleverparens-mode-map
    :states 'normal
    "M-k" #'evil-cp-drag-backward
    "M-j" #'evil-cp-drag-forward
    "M-a" #'evil-cp-insert-at-end-of-form
    "M-i" #'evil-cp-insert-at-beginning-of-form
    "M-w" #' evil-cp-copy-paste-form)
  ;; Bind the text objects locally to the mode
  ( :definer 'minor-mode
    :keymaps 'evil-cleverparens-mode
    :states '( visual operator)
    "a f" #'evil-cp-a-form
    "i f" #'evil-cp-inner-form
    "a c" #'evil-cp-a-comment
    "i c" #'evil-cp-inner-comment
    "a d" #'evil-cp-a-defun
    "i d" #'evil-cp-inner-defun
    "a W" #'evil-cp-a-WORD
    "i W" #'evil-cp-inner-WORD)
  :custom
  ( evil-cleverparens-use-additional-bindings nil)
  ( evil-cleverparens-use-additional-movement-keys nil)
  ( evil-cleverparens-use-s-and-S nil)
  ( evil-cleverparens-use-regular-insert t)
  :hook
  (lisp-data-mode . evil-cleverparens-mode)
  (sly-mrepl . evil-cleverparens-mode)
  :config
  ;; The mode binds its text objects globally on load, hiding the default W
  ;; text object and the tree-sitter text objects that are bound later
  ;; during init. Unbind them globally, as they are rebound locally above.
  (general-define-key
   :keymaps 'evil-outer-text-objects-map
   "f" nil
   "c" nil
   "d" nil
   "W" #'evil-a-WORD)
  (general-define-key
   :keymaps 'evil-inner-text-objects-map
   "f" nil
   "c" nil
   "d" nil
   "W" #'evil-inner-WORD))

;; Init evil-textobj-tree-sitter for tree-sitter based text objects
(use-package evil-textobj-tree-sitter
  :demand t
  :after ( evil evil-easymotion)
  :functions
  ( evil-textobj-tree-sitter-get-textobj
    evil-textobj-tree-sitter-goto-textobj
    evil-textobj-tree-sitter--get-within)
  :config
  ;; Generate goto commands for the text objects and bind them under the
  ;; ] and [ prefix keys
  (pcase-dolist (`( ,key ,name ,part ,group)
                 '( ( "f" "function" "start" "function.outer")
                    ( "F" "function" "end" "function.outer")
                    ( "c" "class" "start" "class.outer")
                    ( "a" "parameter" "start" "parameter.inner")
                    ( "i" "conditional" "start" "conditional.outer")
                    ( "l" "loop" "start" "loop.outer")
                    ( ";" "comment" "start" "comment.outer")
                    ( "e" "entry" "start" "entry.outer")
                    ( "t" "test" "start" "test.outer")))
    (let ((end (string= part "end"))
          (next-cmd (intern (format "mo-goto-next-%s-%s" name part)))
          (prev-cmd (intern (format "mo-goto-prev-%s-%s" name part)))
          (em-next-cmd (intern (format "mo-easymotion-next-%s-%s" name part)))
          (em-prev-cmd (intern (format "mo-easymotion-prev-%s-%s" name part))))
      (defalias next-cmd
        (lambda ()
          (interactive)
          (evil-textobj-tree-sitter-goto-textobj group nil end))
        (format "Jump to the %s of the next %s." part name))
      (defalias prev-cmd
        (lambda ()
          (interactive)
          (evil-textobj-tree-sitter-goto-textobj group t end))
        (format "Jump to the %s of the previous %s." part name))
      (general-define-key
       :states '( normal motion)
       (concat "] " key) next-cmd
       (concat "[ " key) prev-cmd)
      ;; Bind easymotion versions of the motions under the easymotion prefix,
      ;; showing avy hints on all candidates in the visible part of the buffer
      (eval `(evilem-make-motion ,em-next-cmd #',next-cmd) t)
      (eval `(evilem-make-motion ,em-prev-cmd #',prev-cmd) t)
      (general-define-key
       :keymaps 'evilem-map
       (concat "] " key) em-next-cmd
       (concat "[ " key) em-prev-cmd)))

  ;; Generate goto commands for jumping to the start of an enclosing text
  ;; object, as the goto commands above only jump linearly. With a prefix
  ;; argument, jump that many nesting levels up
  (pcase-dolist (`( ,key ,name ,group)
                 '( ( "C" "class" "class.outer")
                    ( "I" "conditional" "conditional.outer")
                    ( "L" "loop" "loop.outer")
                    ( "E" "entry" "entry.outer")))
    (let ((cmd (intern (format "mo-goto-enclosing-%s-start" name)))
          (em-cmd (intern (format "mo-easymotion-enclosing-%s-start" name))))
      (defalias cmd
        (lambda (count)
          (interactive "p")
          (if-let* ((nodes (ignore-errors
                             (evil-textobj-tree-sitter--get-within
                              (list (intern group)) count nil))))
              (goto-char (nth 1 (car (last nodes))))
            (user-error "No enclosing %s found" name)))
        (format "Jump to the start of the enclosing %s.
With prefix argument COUNT, jump that many nesting levels up." name))
      (general-define-key
       :states '( normal motion)
       (concat "[ " key) cmd)
      ;; Bind an easymotion version of the motion under the easymotion prefix,
      ;; showing avy hints on the start of each enclosing level
      (eval `(evilem-make-motion ,em-cmd #',cmd) t)
      (general-define-key
       :keymaps 'evilem-map
       (concat "[ " key) em-cmd)))

  ;; Text objects for selecting and operating on syntax constructs
  (general-define-key
   :keymaps 'evil-outer-text-objects-map
   "f" (evil-textobj-tree-sitter-get-textobj "function.outer")
   "c" (evil-textobj-tree-sitter-get-textobj "class.outer")
   ";" (evil-textobj-tree-sitter-get-textobj "comment.outer")
   "a" (evil-textobj-tree-sitter-get-textobj "parameter.outer")
   "i" (evil-textobj-tree-sitter-get-textobj "conditional.outer")
   "l" (evil-textobj-tree-sitter-get-textobj "loop.outer")
   "e" (evil-textobj-tree-sitter-get-textobj "entry.outer"))
  (general-define-key
   :keymaps 'evil-inner-text-objects-map
   "f" (evil-textobj-tree-sitter-get-textobj "function.inner")
   "c" (evil-textobj-tree-sitter-get-textobj "class.inner")
   ";" (evil-textobj-tree-sitter-get-textobj "comment.inner")
   "a" (evil-textobj-tree-sitter-get-textobj "parameter.inner")
   "i" (evil-textobj-tree-sitter-get-textobj "conditional.inner")
   "l" (evil-textobj-tree-sitter-get-textobj "loop.inner")
   "e" (evil-textobj-tree-sitter-get-textobj "entry.inner")))

;; Init vundo for viewing and moving in the undo tree history
(use-package vundo
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "u" #'vundo))

;; Init undo-fu-session for undo persistence
(use-package undo-fu-session
  :demand t
  :commands undo-fu-session-global-mode
  :custom
  ( undo-fu-session-directory (mo-cache-path "undo-fu-session"))
  :config
  (undo-fu-session-global-mode))

;; Init better-jumper for better controlling the jump list logic
(use-package better-jumper
  :demand t
  :after evil
  :general
  ( [remap evil-jump-forward] 'better-jumper-jump-forward)
  ( [remap evil-jump-backward] 'better-jumper-jump-backward)
  ( :keymaps 'override
    "C-&" #'better-jumper-set-jump)
  ;; Always recenter after jumping
  :recenter-jump-always
  ( better-jumper-jump-forward better-jumper-jump-backward)
  :config
  (defvar mo-better-jumper-set-jump-on-push-mark 't
    "Dynamically controls if a jump is set on push-mark.
Used for preventing recursion when recording new jumps.")

  (defun mo-better-jumper-set-jump-on-push-mark (func &optional location nomsg activate)
    "Set jump on push-mark, if allowed."
    (unless (or (not mo-better-jumper-set-jump-on-push-mark)
                (eq this-command 'better-jumper-jump-backward)
                (eq this-command 'better-jumper-jump-forward))
      (better-jumper-set-jump location))
    (apply func (list location nomsg activate)))

  (defun mo-better-jumper-disable-set-jump-on-push-mark (func &rest args)
    "Disable setting jumps on push-mark to prevent recursion."
    (let ((mo-better-jumper-set-jump-on-push-mark nil))
      (apply func args)))

  ;; Record jumps when marks are pushed to the mark ring
  (advice-add 'better-jumper-set-jump :around #'mo-better-jumper-disable-set-jump-on-push-mark)
  (advice-add 'push-mark :around #'mo-better-jumper-set-jump-on-push-mark)
  ;; Jump list to work as a stack
  (setq better-jumper-add-jump-behavior 'replace)
  (setq better-jumper-max-length 1000)
  (setq better-jumper-buffer-savehist-size 1000)
  (better-jumper-mode +1))

;; Init xref for code reference lookup
(use-package xref
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    "C-j" #'xref-find-definitions
    "C-k" #'xref-find-references)
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "<" #'xref-find-apropos)
  ;; Rebind the apropos action, as its default key is used for code actions
  ( :keymaps 'embark-identifier-map
    "<" #'xref-find-apropos)
  ;; Always recenter after returning to a pre-jump location
  :recenter-jump-always
  ( xref-go-back)
  :config
  ;; When looking for references, don't ask for an identifier
  (setq xref-prompt-for-identifier nil)
  (setq xref-history-storage #'xref-window-local-history)
  ;; Search with ripgrep
  (setq xref-search-program 'ripgrep))

;; Init dump-jump for heuristics based reference lookup
(use-package dumb-jump
  :general
  ( :keymaps 'mo-quick-menu-map
    "C-S-j" #'dumb-jump-go)
  :init
  (setq dumb-jump-selector #'completing-read)
  :custom
  ( dumb-jump-prefer-searcher 'rg))

;; Init hideshow for text and code folding
(use-package hideshow
  :straight nil
  :preface
  (defun mo-hs-enable-with-indentation ()
    "Enable hideshow with indentation based folding."
    (hs-minor-mode 1)
    (hs-indentation-mode 1))
  :hook
  ( prog-mode . hs-minor-mode)
  ;; Fold by indentation in indentation structured languages
  ( python-base-mode . hs-indentation-mode)
  ( yaml-mode . mo-hs-enable-with-indentation)
  ( yaml-ts-mode . mo-hs-enable-with-indentation)
  :custom
  ;; Show foldable block indicators on the fringe
  ( hs-show-indicators t)
  ;; Show the number of lines in folded blocks
  ( hs-display-lines-hidden t))

;; Init kkp for supporting the Kitty Keyboard Protocol
(use-package kkp
  :demand t
  :commands global-kkp-mode
  :config
  (global-kkp-mode +1))

;; Init org mode for editing and managing notes
(use-package org
  :straight ( :type built-in)
  :general
  ( :keymaps 'org-mode-map
    "C-M-s-o" #'org-open-at-point
    "C-M-s-l" #'org-insert-link
    "C-M-s-S-l" #'org-latex-preview
    "C-M-s-S-p" #'org-toggle-pretty-entities
    "C-M-s-f" #'org-sparse-tree
    "C-M-s-h" #'org-toggle-heading
    "C-M-s-S-h" #'org-toggle-item
    "C-M-s-S-t" #'org-time-stamp
    "C-M-s-i" #'org-insert-structure-template
    "C-M-s-e" #'org-edit-special
    "C-M-s-<tab>" #'org-export-dispatch
    "C-M-s-SPC" #'org-open-at-point
    "C-M-s-," #'org-mark-ring-goto
    "C-M-s-b" #'org-table-create-or-convert-from-region)
  ;; Add table cell actions that embark doesn't provide
  ( :keymaps 'embark-org-table-cell-map
    "s" #'org-table-sum
    "x" #'org-table-blank-field
    "?" #'org-table-field-info)
  ( :keymaps 'org-src-mode-map
    "C-M-s-q" #'org-edit-src-exit
    "C-M-s-k" #'org-edit-src-abort)
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "c" #'org-capture
    "s" #'org-store-link)
  ( :keymaps 'override
    "C-<f12>" #'mo-org-clock-cancel-ask)
  ( :keymaps 'org-mode-map
    "C-<return>" #'org-insert-heading-respect-content
    "<tab>" #'org-cycle)
  ( :keymaps 'org-mode-map
    :states '( normal insert emacs)
    "M-<return>" #'org-meta-return)
  :hook
  ( enable-theme-functions . mo-org-configure-theme)
  (org-mode . visual-line-mode)
  ;; Redraw global string on clock state change
  ( org-clock-in . redraw-display)
  ( org-clock-out . redraw-display)
  ( org-clock-cancel . redraw-display)
  :init
  (setq org-clock-x11idle-program-name "xprintidle")
  :config
  (defun mo-org-configure-theme (_theme)
    "Set org theme configuration."
    ;; Resize org headings
    (dolist (face '( ( org-document-title . 1.2)
                     ( org-level-1 . 1.1)
                     ( org-level-2 . 1.0)
                     ( org-level-3 . 1.0)
                     ( org-level-4 . 1.0)
                     ( org-level-5 . 1.0)
                     ( org-level-6 . 1.0)
                     ( org-level-7 . 1.0)
                     ( org-level-8 . 1.0)))
      (set-face-attribute (car face) nil :height (cdr face)))
    ;; Make sure certain org faces always use the fixed-pitch face
    (set-face-attribute 'org-block nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-table nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-formula nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-code nil :inherit '( shadow fixed-pitch))
    (set-face-attribute 'org-verbatim nil :inherit '( shadow fixed-pitch))
    (set-face-attribute 'org-special-keyword nil :inherit '( font-lock-comment-face fixed-pitch))
    (set-face-attribute 'org-meta-line nil :inherit '( font-lock-comment-face fixed-pitch))
    (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch)
    ;; Set link style without changing foreground color
    (set-face-attribute 'org-link nil :inherit nil :foreground 'unspecified :underline t :slant 'italic)
    ;; Emphasis org clock status
    (copy-face 'org-clock-overlay 'org-mode-line-clock))
  (defun mo-org-clock-cancel-ask ()
    "Ask user if they want to cancel the current clock."
    (interactive)
    (when (y-or-n-p "Are you sure you want to cancel the current clock?")
      (call-interactively #'org-clock-cancel)))
  ;; Visually indent text under bullets
  (setq org-startup-indented t)
  ;; Allow resizing inline images
  (setq org-image-actual-width nil)
  (setq org-format-latex-options (plist-put org-format-latex-options :scale 1.8))
  (setq org-directory "~/org")
  (setq org-default-notes-file (file-name-concat org-directory "notes.org"))
  (setq org-capture-templates '( ( "t" "Task" entry (file+function org-default-notes-file org-goto)
                                   "** TODO %?\n")))
  (setq org-goto-interface 'outline-path-completion)
  (setq org-outline-path-complete-in-steps nil)
  ;; Unfold everything on startup, except for things that set to be hidden
  ;; by default (e.g. drawers)
  (setq org-startup-folded 'showall)
  (setq org-blank-before-new-entry '( ( heading . nil) ( plain-list-item . nil)))
  (setq org-M-RET-may-split-line '( ( default . nil)))
  (setq org-ellipsis " ▼")
  (setq org-cycle-level-faces nil)
  ;; This is needed per org-present-hide-stars-in-headings' documentation
  (setq org-hide-emphasis-markers t)
  (setq org-startup-with-inline-images t)
  ;; Prevent emphasis from crossing line boundaries
  ;; This is done to prevent unwanted emphasis and heading interactions
  (setcar (nthcdr 4 org-emphasis-regexp-components) 0)
  ;; Open links in the same window
  (setf (cdr (assoc 'file org-link-frame-setup)) 'find-file)
  (setq org-todo-keywords
        '( ( sequence "TODO(t)" "NEXT(n)" "PROG(p!/!)" "WAIT(w@/!)" "|"
             "DONE(d!)" "DONT(D@)" "FAIL(f@)")))
  (setq org-log-done t)
  (setq org-log-into-drawer t)
  (setq org-use-fast-todo-selection t)
  (setq org-enforce-todo-dependencies t)
  (setq org-clock-persist t)
  (setq org-clock-persist-file (mo-cache-path "org-clock-save.el"))
  (setq org-clock-persist-query-resume nil)
  (org-clock-persistence-insinuate)
  (setq org-clock-mode-line-total 'current)
  (setq org-clock-idle-time 5)
  (setq org-clock-out-when-done t)
  (setq org-clock-in-resume t)
  (setq org-clock-out-remove-zero-time-clocks t)
  (setq org-id-locations-file (mo-cache-path ".org-id-locations"))
  (setq org-src-preserve-indentation nil)
  (setq org-edit-src-content-indentation 0)
  (setq org-edit-src-persistent-message nil)
  (setq org-confirm-babel-evaluate nil)
  (org-babel-do-load-languages
   'org-babel-load-languages
   '( ( emacs-lisp . t)
      ( lisp . t)
      ( org . t)
      ( calc . t)
      ( python . t)
      ( ruby . t)
      ( perl . t)
      ( C . t)
      ( java . t)
      ( groovy . t)
      ( haskell . t)
      ( clojure . t)
      ( julia . t)
      ( js . t)
      ( css . t)
      ( latex . t)
      ( sql . t)
      ( sqlite . t)
      ( makefile . t)
      ( eshell . t)
      ( shell . t))))

;; Init org-agenda for org agenda view
(use-package org-agenda
  :straight ( :type built-in)
  :after org
  :general
  ( :keymaps 'org-agenda-mode-map
    "C-M-s-s" #'org-agenda-schedule
    "C-M-s-d" #'org-agenda-deadline
    "C-M-s-g" #'org-agenda-set-tags
    "C-M-s-p" #'org-agenda-priority)
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "a" #'mo-org-agenda-and-todo)
  ;; Close any loaded org buffer when exiting the agenda buffer
  ( :keymaps 'org-agenda-mode-map
    "q" #'org-agenda-exit)
  :init
  ;; Show the agenda on startup and in client frames opened without files
  (setq initial-buffer-choice
        (lambda ()
          (mo-org-agenda-and-todo)
          (get-buffer "*Org Agenda*")))
  :hook
  ( enable-theme-functions . mo-org-agenda-configure-theme)
  :config
  (defun mo-org-agenda-configure-theme (_theme)
    "Set org theme configuration."
    ;; Resize agenda dates and block headers
    (dolist (face '(( org-agenda-date . 1.1)
                    ( org-agenda-date-today . 1.1)
                    ( org-agenda-date-weekend . 1.1)
                    ( org-agenda-date-weekend-today . 1.1)
                    ( org-agenda-structure . 1.2)))
      (set-face-attribute (car face) nil :height (cdr face)))
    ;; Block headers take the color of top-level org headings
    (set-face-attribute 'org-agenda-structure nil
                        :foreground (face-attribute 'org-level-1 :foreground nil t))
    (set-face-attribute 'org-scheduled-today nil
                        :foreground (face-attribute 'default :foreground))
    (set-face-attribute 'org-scheduled-previously nil
                        :foreground "#51afef")
    ;; Calendar parent headings share the group header color
    (set-face-attribute 'mo-org-agenda-parent-heading nil
                        :foreground (face-attribute 'org-level-2 :foreground nil t)))

  (defun mo-org-agenda-and-todo ()
    "Open org agenda with all TODOs"
    (interactive)
    (org-agenda nil "n"))

  (defvar mo-org-agenda-auto-save-agenda-interval 30
    "Interval in seconds for auto-saving opened agenda files.")

  (defun mo-org-agenda-save-agenda ()
    "Save all currently opened agenda files."
    (dolist (file (org-agenda-files))
      (when-let* ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer
          (save-buffer)))))

  (defun mo-org-agenda-decorate-todo-entry (entry)
    "Decorate todo ENTRY with deadline and overdue planning information."
    (let ((marker (get-text-property 0 'org-hd-marker entry)))
      (if (and marker (equal (get-text-property 0 'type entry) "todo"))
          (let* ((deadline (org-get-deadline-time marker))
                 (scheduled (org-get-scheduled-time marker))
                 (days (and deadline (- (time-to-days deadline) (org-today))))
                 (scheduled-days (and scheduled
                                      (- (time-to-days scheduled) (org-today))))
                 (face (cond
                        ((and days (minusp days)) (org-agenda-deadline-face 2.0))
                        ((and days (= days 0)) (org-agenda-deadline-face 1.0))
                        ((and scheduled-days (minusp scheduled-days))
                         'org-scheduled-previously)))
                 (info (delq nil
                             (list
                              (and scheduled
                                   (format-time-string "%-d/%-m" scheduled))
                              (and days
                                   (cond
                                    ((plusp days) (format "deadline in %d d." days))
                                    ((minusp days) (format "deadline %d d. ago" (- days)))
                                    (t "deadline today"))))))
                 (entry (if info
                            (concat entry
                                    (org-add-props
                                        (concat " <" (mapconcat #'identity info "; ") ">")
                                        (text-properties-at (1- (length entry)) entry)))
                          entry)))
            (if face
                (org-add-props entry nil
                  'face face 'undone-face face 'done-face 'org-agenda-done)
              entry))
        entry)))

  (defvar mo-org-agenda-parent-column 80
    "Column where the parent heading of a calendar entry starts.")

  (defface mo-org-agenda-parent-heading '( ( t :weight semi-bold))
    "Face for the parent heading shown after a calendar entry.")

  (defun mo-org-agenda-append-parent-heading (entry)
    "Append the parent heading of calendar ENTRY at `mo-org-agenda-parent-column'."
    (let ((marker (get-text-property 0 'org-hd-marker entry)))
      (if (and marker (not (equal (get-text-property 0 'type entry) "todo")))
          (let ((parent (org-with-point-at marker
                          (and (org-up-heading-safe)
                               (org-get-heading t t t t)))))
            (if parent
                (concat entry " "
                        (propertize " " 'display
                                    `( space :align-to ,mo-org-agenda-parent-column))
                        (propertize parent 'face 'mo-org-agenda-parent-heading))
              entry))
        entry)))

  (defun mo-org-agenda-align-time (entry)
    "Start the time column of calendar ENTRY at a fixed column past the icon."
    (when (and (get-text-property 0 'time entry) (> (length entry) 1))
      (put-text-property 1 2 'display '( space :align-to 3) entry))
    entry)

  (defun mo-org-agenda-prepare-entry (entry)
    "Decorate agenda ENTRY before sorting."
    (mo-org-agenda-append-parent-heading
     (mo-org-agenda-align-time
      (mo-org-agenda-decorate-todo-entry entry))))

  (setq org-agenda-files `( ,org-directory))
  (setq org-agenda-window-setup 'current-window)
  (setq org-agenda-compact-blocks t)
  (setq org-agenda-tags-todo-honor-ignore-options t)
  (setq org-agenda-before-sorting-filter-function
        #'mo-org-agenda-prepare-entry)
  (setq org-agenda-skip-scheduled-if-deadline-is-shown t)
  (setq org-agenda-include-diary t)
  (setq org-agenda-use-time-grid t)
  (setq org-agenda-tags-column 0)
  ;; Deadlines on their day are yellow; passed deadlines (fraction > 1) are red
  (setq org-agenda-deadline-faces
        '( ( 1.001 . ( :foreground "#ff6c6b"))
           ( 1.0 . org-imminent-deadline)
           ( 0.5 . org-upcoming-deadline)
           ( 0.0 . org-upcoming-distant-deadline)))
  (setq org-agenda-diary-file (file-name-concat org-directory "diary.org"))
  (setq org-agenda-custom-commands
        '( ( "n" "Agenda and grouped TODOs"
             ( ( agenda ""
                 ( ( org-deadline-warning-days 0)
                   ( org-super-agenda-groups nil)))
               ( todo "PROG"
                 ( ( org-agenda-overriding-header "\nIn progress")))
               ( todo "NEXT"
                 ( ( org-agenda-overriding-header "\nNext")))
               ( todo "WAIT"
                 ( ( org-agenda-overriding-header "\nWaiting")))
               ( todo "TODO"
                 ( ( org-agenda-overriding-header "\nTodo")))))))
  (setq org-agenda-prefix-format
        '( (agenda . "%i %?-12t")
           (todo . "  %i ")
           (tags . "  %i ")
           (search . "  %i ")))
  (setq org-agenda-category-icon-alist
        (append org-agenda-category-icon-alist
                '( ( "Diary" ("📆‍") nil nil :ascent center)
                   ( ".+" ("☑️‍") nil nil :ascent center)
                   ( "" ("  ") nil nil :ascent center))))

  ;; Auto-save agenda files
  (run-with-timer 0 mo-org-agenda-auto-save-agenda-interval #'mo-org-agenda-save-agenda))

;; Init org-contrib for org add-ons
(use-package org-contrib)

;; Init org-checklist for handling checklists in org mode
(use-package org-checklist
  :after org-contrib
  :straight nil)

;; Init ol-git-link for org links to files with git revisions
(use-package ol-git-link
  :after org-contrib
  :straight nil)

;; Init orgit for org links to magit buffers
(use-package orgit
  :after magit)

;; Init orgit-forge for org links to forge topics
(use-package orgit-forge
  :after forge)

;; Init ox-hugo for exporting org files to hugo markdown
(use-package ox-hugo)

;; Init ox-pandoc for exporting org files using pandoc
(use-package ox-pandoc)

;; Init ox-gfm for exporting org files in the gfm format
(use-package ox-gfm)

;; Init ob-async for enabling asynchronous execution of org-babel blocks
(use-package ob-async)

;; Init org-journal for journal keeping
(use-package org-journal
  :after org
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "j" #'org-journal-new-entry
    "C-j" #'org-journal-new-date-entry)
  ( :keymaps 'org-journal-mode-map
    "C-M-s-j C-M-s-j" #'org-journal-new-entry
    "C-M-s-j C-M-s-n" #'org-journal-next-entry
    "C-M-s-j C-M-s-p" #'org-journal-previous-entry
    "C-M-s-j C-M-s-s" #'org-journal-search)
  ( :keymaps 'calendar-mode-map
    "C-M-s-j C-M-s-j" #'org-journal-new-date-entry
    "C-M-s-j C-M-s-d" #'org-journal-display-entry
    "C-M-s-j C-M-s-n" #'org-journal-next-entry
    "C-M-s-j C-M-s-p" #'org-journal-previous-entry
    "C-M-s-j C-M-s-m" #'org-journal-mark-entries
    "C-M-s-j C-M-s-r" #'org-journal-read-entry
    "C-M-s-j C-M-s-s" #'org-journal-search-forever)
  ( :keymaps '( org-agenda-mode-map)
    "C-M-s-j" #'mo-org-journal-new-entry-from-agenda)
  :custom
  ( org-journal-dir (file-name-concat org-directory "journal"))
  ( org-journal-file-type 'weekly)
  ( org-journal-enable-agenda-integration t)
  ( org-journal-file-format "%Y-%m-%d.org")
  ( org-journal-carryover-items "")
  :config
  (defun mo-org-journal-new-entry-from-agenda (prefix)
    "Add journal entry for the date at point in the agenda."
    (interactive "P")
    (org-agenda-check-type t 'agenda)
    (let* ((day (or (get-text-property (min (1- (point-max)) (point)) 'day)
                    (user-error "Don't know which date to open in calendar")))
           (time (org-time-string-to-time
                  (format-time-string "%Y-%m-%d" (org-time-from-absolute day)))))
      (org-journal-new-entry prefix time))))

;; Init org-roam for Zettelkasten note management
(use-package org-roam
  :after vertico
  :demand t
  :general
  ( :keymaps 'org-mode-map
    "C-M-s-r C-M-s-r" #'org-roam-buffer-toggle
    "C-M-s-r C-M-s-g" #'org-roam-graph
    "C-M-s-r C-M-s-i" #'org-roam-node-insert
    "C-M-s-r C-M-s-t" #'org-roam-tag-add)
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "r" #'org-roam-node-find
    "C-r" #'org-roam-capture)
  :custom
  ( org-roam-directory "~/roam")
  :init
  (setq org-roam-v2-ack t)
  :config
  ;; Display link buffer as a side window
  (add-to-list 'display-buffer-alist
               '( "\\*org-roam\\*"
                  ( display-buffer-in-side-window)
                  ( side . right)
                  ( slot . 0)
                  ( window-width . 0.33)
                  ( window-parameters . ( ( no-other-window . t)
                                          ( no-delete-other-windows . t)))))
  (setq org-roam-db-location (mo-cache-path "org-roam.db"))
  (org-roam-db-autosync-mode))

;; Init consult-org-roam for org-roam and consult integration
(use-package consult-org-roam
  :after org-roam
  :demand t
  :commands consult-org-roam-mode
  :general
  ( :keymaps 'org-mode-map
    "C-M-s-r C-M-s-b" #'consult-org-roam-backlinks
    "C-M-s-r C-M-s-S-b" #'consult-org-roam-backlinks-recursive
    "C-M-s-r C-M-s-f" #'consult-org-roam-forward-links)
  :custom
  ( consult-org-roam-buffer-after-buffers t)
  :config
  (consult-org-roam-mode))

;; Init org-ql for advanced org search functionality
(use-package org-ql)

;; Init org-super-agenda for grouping agenda items
(use-package org-super-agenda
  :functions org-super-agenda-mode
  :defines org-super-agenda-header-map
  :hook
  ( enable-theme-functions . mo-org-super-agenda-configure-theme)
  :custom
  ;; One group per parent heading, so project steps sit under their project
  ( org-super-agenda-groups '( ( :auto-parent t)))
  ( org-super-agenda-header-separator "")
  :config
  (defun mo-org-super-agenda-configure-theme (_theme)
    "Set org-super-agenda theme configuration."
    ;; Group headers sit between text and block headers in size, without
    ;; inheriting the block header face, in the second-level heading color
    (set-face-attribute 'org-super-agenda-header nil
                        :inherit 'unspecified :weight 'semi-bold :height 1.1
                        :foreground (face-attribute 'org-level-2 :foreground nil t)))
  ;; Group headers use the same key bindings as the rest of the agenda
  (setq org-super-agenda-header-map (make-sparse-keymap))
  (org-super-agenda-mode))

;; Init org-modern for a modern org buffer style
(use-package org-modern
  :functions global-org-modern-mode
  :custom
  ;; We disable prettifying tables as currently it is not pixel-aligned
  ( org-modern-table nil)
  ( org-modern-star 'replace)
  ( org-modern-replace-stars '( "●" "◍" "◉" "◎" "◌"))
  ( org-modern-list '( ( ?- . "▸") ( ?+ . "▹") ( ?* . "◦")))
  ( org-modern-hide-stars nil)
  ;; Per-keyword todo badge colors
  ( org-modern-todo-faces
    '( ( "TODO" :foreground "#98be65" :background "#000000" :weight semibold :inverse-video t)
       ( "NEXT" :foreground "#f5c542" :background "#000000" :weight semibold :inverse-video t)
       ( "PROG" :foreground "#4a9ee8" :background "#000000" :weight semibold :inverse-video t)
       ( "WAIT" :foreground "#e8893a" :background "#000000" :weight semibold :inverse-video t)
       ( "FAIL" :foreground "#e05a4f" :background "#000000" :weight semibold :inverse-video t)
       ( "DONT" :foreground "#c8c8c8" :background "#000000" :weight semibold :inverse-video t)
       ( "DONE" :foreground "#5B6268" :background "#000000" :weight semibold :inverse-video t)))
  :config
  (global-org-modern-mode))

;; Init org-appear to show invisible org elements on cursor hover
(use-package org-appear
  :hook ( org-mode . org-appear-mode))

;; Init org-remark for highlighting text in org mode
(use-package org-remark
  :commands org-remark-global-tracking-mode
  :config
  (org-remark-global-tracking-mode))

;; Init org-mru-clock for quick task clock-ins
(use-package org-mru-clock
  :defines ( org-clock-current-task)
  :functions ( org-clock-out)
  :commands ( org-mru-clock-in)
  :general
  ( :keymaps 'override
    "<f12>" #'mo-org-clock-toggle
    "M-<f12>" #'org-mru-clock-goto)
  :config
  (defun mo-org-clock-toggle ()
    "If not clocked, ask to start a recent clocks from list. If clocked, clock out."
    (interactive)
    (require 'org-clock)
    (if org-clock-current-task
        (when (y-or-n-p "Are you sure you want to clock out?")
          (call-interactively #'org-clock-out))
      (let ((current-prefix-arg '( 4)))
        (call-interactively #'org-mru-clock-in))))

  (setq org-mru-clock-files #'org-agenda-files)
  (setq org-mru-clock-predicate #'org-entry-is-todo-p))

;; Init org-pomodoro for using the Pomodoro technique with org mode
(use-package org-pomodoro
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "p" #'org-pomodoro))

;; Init org-tree-slide for creating presentations in Emacs
(use-package org-tree-slide
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "RET" #'org-tree-slide-mode)
  ( :keymaps 'org-tree-slide-mode-map
    "C-M-s-j" #'org-tree-slide-move-next-tree
    "C-M-s-k" #'org-tree-slide-move-previous-tree
    "C-M-s-c" #'org-tree-slide-content
    "C-M-s-q" #'org-tree-slide-mode)
  :custom
  ;; Start presenting from cursor position
  ( org-tree-slide-cursor-init nil)
  ( org-tree-slide-heading-emphasis t))

;; Init org-download for downloading and embedding images in org mode
(use-package org-download)

;; Init yank-media for inserting media content from the clipboard
(use-package yank-media
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "y" #'yank-media))

;; Init gnuplot for editing and plotting gnuplot graphs
(use-package gnuplot)

;; Init verb for sending and managing HTTP requests
(use-package verb
  :after org
  :general
  ( :keymaps 'org-mode-map
    "C-M-s-v" '( :keymap verb-command-map :package verb))
  ( :keymaps 'verb-command-map
    "C-M-s-SPC" #'verb-send-request-on-point-no-window
    "C-M-s-b" #'verb-export-request-on-point-verb
    "C-M-s-e" #'verb-export-request-on-point
    "C-M-s-f" #'verb-send-request-on-point
    "C-M-s-k" #'verb-kill-all-response-buffers
    "C-M-s-r" #'verb-send-request-on-point-other-window-stay
    "C-M-s-s" #'verb-send-request-on-point-other-window
    "C-M-s-u" #'verb-export-request-on-point-curl
    "C-M-s-v" #'verb-mode
    "C-M-s-S-v" #'verb-set-var
    "C-M-s-w" #'verb-export-request-on-point-eww))

;; Init consult-notes for selecting and previewing notes with consult
(use-package consult-notes
  :after ( org org-roam consult)
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "," #'consult-notes-search-in-all-notes
    "n" #'consult-notes)
  :config
  (defun mo-consult-notes-org-roam-annotate (cand)
    "Annotate org roam candidate with useful info."
    (let* ((node
            (get-text-property 0 'node cand))
           (file
            (org-roam-node-file node))
           (dir
            (abbreviate-file-name (directory-file-name (file-name-directory file))))
           (size
            (file-size-human-readable (file-attribute-size (file-attributes file))))
           (time
            (consult-notes--time (org-roam-node-file-mtime node)))
           (links (caar (org-roam-db-query
                         [:select (funcall count source)
                                  :from links
                                  :where (= dest $s1)
                                  :and (= type "id")]
                         (org-roam-node-id node))))
           (tags (mapconcat (lambda (tag) (concat "#" (car tag)))
                            (org-roam-db-query
                             [:select [tag]
                                      :from tags
                                      :where (=  node-id $s1)]
                             (org-roam-node-id node)) " "))
           (name "Roam"))

      (put-text-property 0 (length name) 'face 'consult-notes-name name)
      (put-text-property 0 (length dir) 'face 'consult-notes-dir dir)
      (put-text-property 0 (length size) 'face 'consult-notes-size size)
      (put-text-property 0 (length time) 'face 'consult-notes-time time)
      (put-text-property 0 (length tags) 'face 'org-tag tags)

      (if (plusp links)
          (propertize (format "%3s" links) 'face 'consult-notes-backlinks)
        (propertize (format "%3s" "nil") 'face 'shadow))

      (format "%7s %8s  %12s  %8s %s %s" name size time dir links tags)))

  (setq consult-notes-org-roam-annotate-function #'mo-consult-notes-org-roam-annotate)
  (setq consult-notes-file-dir-sources '( ( "Org" ?o "~/org")))
  (consult-customize consult-notes :group nil) ; Remove grouping
  (consult-notes-org-roam-mode))

;; Init calendar for showing a calendar
(use-package calendar
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "c" #'calendar))

;; Init auctex for editing TeX files
(use-package tex
  :straight auctex)

;; Init cdlatex for improved editing of TeX files
(use-package cdlatex
  ;; Enable automatically in LaTeX-mode
  :hook ( LaTeX-mode . turn-on-cdlatex)
  ;; Enable automatically in org-mode
  :hook ( org-mode . turn-on-org-cdlatex)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "x" #'cdlatex-environment))

;; Init evil-tex for improved editing of TeX files in evil-mode
(use-package evil-tex
  :hook ( LaTeX-mode . evil-tex-mode))

;; Init pdf-tools for better viewing pdf files in Emacs
(use-package pdf-tools
  ;; don't reinstall when package updates
  :mode  ( "\\.pdf\\'" . pdf-view-mode)
  :hook ( pdf-view-mode . pdf-view-roll-minor-mode)
  :functions pdf-tools-install
  :config
  (setq-default pdf-view-display-size 'fit-page)
  (pdf-tools-install :no-query))

;; Init saveplace-pdf-view for saving the last location in a pdf document
(use-package saveplace-pdf-view
  :after ( bookmark saveplace))

;; Init nov for reading epub files in Emacs
(use-package nov
  :mode ( "\\.epub\\'" . nov-mode)
  :custom
  ( nov-save-place-file (mo-cache-path "nov-places")))

;; Init emacs-async for async processing in Emacs
(use-package emacs-async
  ;; This is not a loadable package
  :no-require t
  :demand t
  :functions dired-async-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "a" #'dired-async-mode
    "C-k" #'dired-async-kill-process)
  :custom
  ;; Pass the tramp configuration and the file threshold variables to the
  ;; async environment. The latter is needed for disabling the large file
  ;; warning on dired-async.
  ( dired-async-env-variables-regexp
    "\\`\\(?:tramp-\\(?:default\\|connection\\|remote\\|use\\)-.*\\|tramp-verbose\\'\\|tramp-persistency-file-name\\'\\|ange-ftp-.*\\|large-file-warning-threshold\\'\\)")
  :config
  (defun mo-disable-large-file-warning-advice (func &rest args)
    "An advice function for disabling the large file warning."
    (let ((large-file-warning-threshold nil))
      (apply func args)))
  ;; Disable large file warning, that can happen, for example, when using tramp with ssh.
  ;; When large file warning appears in async flows, it blocks the process from
  ;; completing its job, as it waits for user input in the background.
  (advice-add 'dired-async-create-files :around #'mo-disable-large-file-warning-advice)
  (dired-async-mode))

;; Init orderless for advanced (e.g. fuzzy) completion styles
(use-package orderless
  :demand t
  :functions orderless-escapable-split
  :config
  ;; Set matching style to regexp and literal
  :custom
  ( orderless-matching-styles '( orderless-regexp orderless-literal))
  ( orderless-component-separator #'orderless-escapable-split)
  ( completion-styles '( orderless basic))
  :config
  (setq completion-category-defaults nil)
  (setq completion-category-overrides '( ( file ( styles basic partial-completion)))))

;; Init vertico for item list selection
(use-package vertico
  :demand t
  ;; Load extensions
  :straight ( :files ( :defaults "extensions/*"))
  :functions vertico-mode
  :custom
  ( vertico-count 25)
  ( vertico-cycle t)
  ( vertico-sort-function #'vertico-sort-history-alpha)
  :general
  ( :keymaps 'vertico-map
    "M-SPC" #'mo-vertico-toggle-sort)
  :config
  (defun mo-vertico-combined-sort (candidates)
    "Sort CANDIDATES using both display-sort-function and vertico-sort-function."
    (let ((candidates
           (let ((display-sort-func (vertico--metadata-get 'display-sort-function)))
             (if display-sort-func
                 (funcall display-sort-func candidates)
               candidates))))
      (if vertico-sort-function
          (funcall vertico-sort-function candidates)
        candidates)))

  (defun mo-vertico-toggle-sort ()
    "Toggle sorting off/on in the current Vertico session."
    (interactive)
    (setopt-local vertico-sort-override-function
                  (and (not vertico-sort-override-function) #'identity))
    (setq vertico--input t)
    (vertico--update))

  (vertico-mode))

;; Init vertico-repeat for repeating the last minibuffer command
(use-package vertico-repeat
  :after ( vertico savehist)
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "z"
    "l" #'vertico-repeat-last
    "v" #'vertico-repeat-select)
  :hook
  ( minibuffer-setup . vertico-repeat-save)
  :config
  ;; Keep the repeat history between sessions
  (add-to-list 'savehist-additional-variables 'vertico-repeat-history))

;; Init vertico-suspend for suspending and restoring the current session
(use-package vertico-suspend
  :after vertico
  :straight nil
  :general
  ( :keymaps 'override
    "C-M-z" #'vertico-suspend))

;; Init vertico-directory for directory navigation commands
(use-package vertico-directory
  :after vertico
  :straight nil
  :general
  ( :keymaps 'vertico-map
    "M-<backspace>" #'vertico-directory-up))

;; Init vertico-quick for quick result selection
(use-package vertico-quick
  :after vertico
  :straight nil
  :functions embark-act
  :general
  ( :keymaps 'vertico-map
    "M-k" #'vertico-quick-jump
    "M-j" #'vertico-quick-exit
    "M-l" #'mo-vertico-quick-embark)
  :config
  (defun mo-vertico-quick-embark (&optional arg)
    "Act with embark on a candidate selected with quick keys.
ARG is the prefix argument passed to `embark-act'."
    (interactive "P")
    (when (vertico-quick-jump)
      (embark-act arg))))

;; Init vertico-multiform for per command vertico configuration
(use-package vertico-multiform
  :after vertico
  :straight nil
  :config
  (add-to-list 'vertico-multiform-categories '( embark-keybinding grid))
  (vertico-multiform-mode))

;; Init vertico-buffer for viewing vertico results in a separate buffer
(use-package vertico-buffer
  :after vertico
  :straight nil
  :general
  ( :keymaps 'override
    "C-|" #'mo-vertico-buffer-next-command)
  :config
  (defun mo-vertico-buffer-next-command ()
    "Run next vertico command in a separate buffer."
    (interactive)
    (defun mo--vertico-buffer-disable-next-command ()
      "Called by a hook to disable vertico-buffer."
      (remove-hook 'minibuffer-setup-hook #'mo--vertico-buffer-disable-next-command)
      (vertico-buffer-mode -1))
    (add-hook 'minibuffer-setup-hook #'mo--vertico-buffer-disable-next-command 100)
    (vertico-buffer-mode)
    (message "Display the next vertico command in a dedicated buffer...")))

;; Init recursion-indicator for indicating minibuffer recursions
(use-package recursion-indicator
  :functions recursion-indicator-mode
  :config
  (recursion-indicator-mode))

;; Init corfu for auto completion
(use-package corfu
  ;; Load extensions
  :straight ( :files ( :defaults "extensions/*"))
  :demand t
  :functions
  ( corfu-mode
    global-corfu-mode)
  :general
  ( :keymaps 'corfu-map
    "M-SPC" #'corfu-insert-separator
    ;; We want TAB to complete
    "TAB" #'corfu-complete
    [tab] #'corfu-complete
    ;; We don't want RET to complete
    "RET" nil
    ;; We don't want M-n/p to complete
    "M-n" nil
    "M-p" nil)
  :custom
  ;; Enable auto completion
  ( corfu-auto t)
  ;; Keep popup only if there is a match or the separator was inserted
  ( corfu-quit-no-match 'separator)
  ;; Quit on exact match
  ( corfu-on-exact-match 'quit)
  ;; Set auto completion to be more responsive
  ( corfu-auto-delay 0)
  ( corfu-auto-prefix 0)
  ;; Sort candidates by calling corfu-sort-function on top of display-sort-function
  ( corfu-sort-override-function #'mo-corfu-combined-sort)
  :hook
  ;; Conditionally enable Corfu in the minibuffer
  ( minibuffer-setup . corfu-enable-in-minibuffer)
  ;; Disable auto mode in eshell
  ( eshell-mode . mo-corfu-enable-no-auto)
  ;; Disable auto mode in shell
  ( shell-mode . mo-corfu-enable-no-auto)
  ;; Disable auto mode in comint
  ( comint-mode . mo-corfu-enable-no-auto)
  ;; Close popup when exiting evil insert state
  ( evil-insert-state-exit . corfu-quit)
  :config
  (defun mo-corfu-enable-no-auto()
    "Enable corfu without auto completion."
    (setopt-local corfu-auto nil)
    (corfu-mode))

  (defun mo-corfu-combined-sort (candidates)
    "Sort CANDIDATES using both display-sort-function and corfu-sort-function."
    (let ((candidates
           (let ((display-sort-func (corfu--metadata-get 'display-sort-function)))
             (if display-sort-func
                 (funcall display-sort-func candidates)
               candidates))))
      (if corfu-sort-function
          (funcall corfu-sort-function candidates)
        candidates)))

  (defun corfu-enable-in-minibuffer ()
    "Enable Corfu in the minibuffer if `completion-at-point' is bound."
    (when (where-is-internal #'completion-at-point (list (current-local-map)))
      (setopt-local corfu-echo-delay nil
                    corfu-popupinfo-delay nil)
      (corfu-mode 1)))

  ;; Send selected candidate to shell, avoiding the need to press RET
  ;; twice when popup is visible
  (defun corfu-send-shell (&rest _)
    "Send completion candidate when inside comint/eshell."
    (cond
     ((and (derived-mode-p 'eshell-mode) (fboundp 'eshell-send-input))
      (eshell-send-input))
     ((and (derived-mode-p 'comint-mode)  (fboundp 'comint-send-input))
      (comint-send-input))))
  (advice-add #'corfu-insert :after #'corfu-send-shell)
  (global-corfu-mode))

;; Init corfu-history for auto-completion sorting based on history
(use-package corfu-history
  :after ( corfu savehist)
  :straight nil
  :config
  (corfu-history-mode 1)
  (add-to-list 'savehist-additional-variables 'corfu-history))

;; Init corfu-popupinfo for extra info on auto-completion candidates
(use-package corfu-popupinfo
  :after corfu
  :straight nil
  :config
  ;; Set a short popup delay
  (setq corfu-popupinfo-delay '( 0.5 . 0.5))
  (corfu-popupinfo-mode 1))

;; Init corfu-echo for auto-completion candidate doc in the echo area
(use-package corfu-echo
  :after corfu
  :straight nil
  :config
  (corfu-echo-mode 1))

;; Init corfu-quick for selecting auto-completion candidates using quick keys
(use-package corfu-quick
  :after corfu
  :straight nil
  :general
  ( :keymaps 'corfu-map
    "M-k" #'corfu-quick-jump
    "M-j" #'corfu-quick-complete))

;; Init cape for completion at point extensions
(use-package cape
  :functions
  ( cape-wrap-prefix-length cape-wrap-super
    cape-file cape-dabbrev
    mo-cape-dabbrev-or-merged)
  :custom
  ;; Do not scan every buffer with dabbrev (see dabbrev configuration)
  ( cape-dabbrev-check-other-buffers 'some)
  :config
  ;; Add completion functions
  (defun mo-cape-dabbrev-or-merged ()
    "Dabbrev capf, merged with ispell in text-mode derived buffers."
    (if (derived-mode-p 'text-mode)
        (cape-wrap-prefix-length
         (lambda () (cape-wrap-super #'cape-dabbrev #'ispell-completion-at-point))
         3)
      (cape-wrap-prefix-length #'cape-dabbrev 3)))
  (add-hook 'completion-at-point-functions #'mo-cape-dabbrev-or-merged)
  (add-hook 'completion-at-point-functions #'cape-file)

  (defun mo-cape-disable-file-comp-evil-search ()
    "Disable cape file completion on evil search."
    (when (or (eq current-minibuffer-command 'evil-ex-search-forward)
              (eq current-minibuffer-command 'evil-ex-search-backward))
      (make-local-variable 'completion-at-point-functions)
      (remove-hook 'completion-at-point-functions #'cape-file t)))

  :hook
  (minibuffer-setup . mo-cape-disable-file-comp-evil-search))

;; Init dabbrev for the automatic completion of dynamic abbreviations
(use-package dabbrev
  :straight nil
  :config
  (setq dabbrev-ignored-buffer-regexps '( "^\\*.+::stderr\\*$"))
  ;; Do not scan buffers that are too big
  (setq dabbrev-check-all-buffers nil)
  (defvar mo-dabbrev-max-file-size 1000000)
  (setq dabbrev-friend-buffer-function
        (lambda (buffer)
          (< (buffer-size buffer) mo-dabbrev-max-file-size))))

;; Init completion-preview for inline preview of the top completion candidate
(use-package completion-preview
  :straight nil
  :custom
  ;; Show the preview only when there is a single matching candidate
  ( completion-preview-exact-match-only t)
  :hook
  ;; Preview in shell buffers, where corfu auto completion is disabled
  ( eshell-mode . completion-preview-mode)
  ( shell-mode . completion-preview-mode)
  ( comint-mode . completion-preview-mode))

;; Init project for auto project detection
(use-package project
  :straight nil
  :general
  ( :keymaps 'override
    "C-M-<tab>" #'mo-project-other-buffer)
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "w" #'project-remember-project
    "C-w" #'project-forget-project
    "s" #'mo-project-save-some-buffers
    "C-b" #'project-find-matching-buffer
    "d" #'mo-project-dired
    "f" #'mo-project-find-file
    "x" #'mo-project-async-shell-command
    "k" #'mo-project-kill-buffers
    "p" #'project-switch-project
    "i" #'mo-project-list-buffers
    "r" #'mo-reload-dir-locals-project
    "l" #'mo-find-file-dir-locals-project)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "[" #'mo-project-previous-buffer
    "]" #'mo-project-next-buffer)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "c" #'mo-project-recompile
    "C-c" #'project-compile)
  :hook
  ( lisp-data-mode . mo-enable-reload-dir-locals-on-save)
  :config
  (defun mo-project-try-local (dir)
    "Determine if DIR is a project.
DIR must include a .project file to be considered a project."
    (let ((root (locate-dominating-file dir ".project")))
      (and root (cons 'transient root))))

  (defun mo-project-save-some-buffers ()
    "Save file buffers of the current tab's project, or of the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-save-some-buffers)))

  (defun mo-project-dired ()
    "Open Dired in the current tab's project, or in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-dired)))

  (defun mo-project-async-shell-command ()
    "Run `async-shell-command' in the current tab's project, or in the
current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-async-shell-command)))

  (defun mo-project-kill-buffers ()
    "Kill the buffers of the current tab's project, or of the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-kill-buffers)))

  (defun mo-project-list-buffers ()
    "List the buffers of the current tab's project, or of the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-list-buffers)))

  (defun mo--project-cycle-buffer (cycle-fn)
    "Call buffer cycling command CYCLE-FN, restricted to the project buffers.
The project is the current tab's project, or the current project. If no
project is found, cycle through all buffers."
    (mo-with-project-tab-scope
      (let* ((project (project-current))
             (buffers (and project (project-buffers project)))
             (switch-to-prev-buffer-skip
              (if buffers
                  (lambda (_window buffer _bury-or-kill)
                    (not (memq buffer buffers)))
                switch-to-prev-buffer-skip)))
        (call-interactively cycle-fn))))

  (defun mo-project-previous-buffer ()
    "Switch to the previous buffer of the current tab's project, or of the
current project."
    (interactive)
    (mo--project-cycle-buffer #'previous-buffer))

  (defun mo-project-next-buffer ()
    "Switch to the next buffer of the current tab's project, or of the current
project."
    (interactive)
    (mo--project-cycle-buffer #'next-buffer))

  (defun mo-get-buffer-dir ()
    "Return buffer's directory.

The project root is used if found by project, with the default
directory as a fall back."
    (or
     (when-let* ((project (project-current)))
       (project-root project))
     (expand-file-name default-directory)))

  (defun mo-project-find-file ()
    "Open find-file menu in project root directory."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-root-find-file)))

  (defun mo-project-recompile ()
    "Run `recompile' in the project root."
    (declare (interactive-only recompile))
    (interactive)
    (let ((default-directory (project-root (project-current t)))
          (compilation-buffer-name-function
           (or project-compilation-buffer-name-function
               compilation-buffer-name-function)))
      (call-interactively #'recompile)))

  (defun mo--reload-dir-locals (project)
    "Reload dir-locals in all of PROJECT's buffers."
    (dolist (buffer (project-buffers project))
      (with-current-buffer buffer
        (mo-reload-dir-locals-current-buffer)))
    (message "Dir locals loaded for %s" (project-root project)))

  (defun mo-reload-dir-locals-project ()
    "Reload dir-locals for the current tab's project, or the current project."
    (interactive)
    (mo-with-project-tab-scope
      (mo--reload-dir-locals (project-current))))

  (defun mo--reload-dir-locals-after-save ()
    "Reload dir-locals for the saved buffer's project."
    (mo--reload-dir-locals (project-current)))

  (defun mo-enable-reload-dir-locals-on-save ()
    "Enable project dir-locals reload on dir-locals file save."
    (when-let* ((buf-name (buffer-file-name))
                (base-name (file-name-nondirectory buf-name))
                (dir-local-files (cons dir-locals-file
                                       (when (string-match "\\.el\\'" dir-locals-file)
                                         (list (replace-match "-2.el" t nil dir-locals-file))))))
      (when (member base-name dir-local-files)
        (add-hook 'after-save-hook #'mo--reload-dir-locals-after-save nil t))))

  (defun mo-find-file-dir-locals-project ()
    "Edit the dir-locals file in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (let* ((project (project-current))
             (root (project-root project)))
        (find-file (file-name-concat root dir-locals-file)))))

  (defun mo-project-other-buffer ()
    "Switch to the next project buffer in buffer the list."
    (interactive)
    (let ((project (project-current)))
      (if project
          (let ((buffer (cadr (seq-filter
                               (lambda (buffer)
                                 (not (minibufferp buffer)))
                               (project-buffers project)))))
            (if buffer
                (switch-to-buffer buffer)
              (message "No other buffers")))
        (user-error "Current buffer is not part of a project"))))

  (defun mo-project-select-open-project ()
    "Select from currently open projects based on opened buffers.
Returns the selected project root directory or nil if cancelled."
    (let* ((open-projects (seq-uniq
                           (delq nil
                                 (mapcar (lambda (buf)
                                           (with-current-buffer buf
                                             ;; Skip remote buffers except sudo
                                             (when (or (not (file-remote-p default-directory))
                                                       (string-match-p "^/sudo:" default-directory))
                                               (when-let* ((proj (project-current)))
                                                 (project-root proj)))))
                                         (buffer-list))))))
      (if open-projects
          (completing-read "Select project: " open-projects nil t)
        (user-error "No other open projects"))))

  ;; Enable project detection using .project files
  (add-to-list 'project-find-functions #'mo-project-try-local)
  ;; Set project history file path
  (setq project-list-file (mo-cache-path "projects"))
  ;; Set project switch commands for a quick project based access
  (setq project-switch-commands
        '( (consult-project-buffer "Buffers and recent files" ?\r)
           (mo-project-find-file "Find file" ?f)
           (bookmark-in-project-jump "Bookmark" ?\t)
           (consult-fd "Fd" ?.)
           (consult-ripgrep "Ripgrep" ?,)
           (magit-status "Magit" ?g)
           (project-dired "Dired" ?d)
           (project-eshell "Eshell" ?e)
           (ghostel-project "Ghostel" ?t)
           (project-async-shell-command "Async command" ?x)
           (project-find-matching-buffer "Matching buffer" ?m))))

;; Init uniquify for making equal buffer names unique
(use-package uniquify
  :straight nil
  :config
  (defun mo-uniquify-dirname-transform (dirname)
    "Return the project-based name of local DIRNAME, or remote DIRNAME as is."
    (if (file-remote-p dirname)
        dirname
      (project-uniquify-dirname-transform dirname)))
  (setq uniquify-dirname-transform #'mo-uniquify-dirname-transform))

;; Init consult for enhanced search commands
(use-package consult
  :demand t
  :general
  ;; Quick bindings
  ( :keymaps 'mo-quick-menu-map
    ";" #'consult-line
    "C-;" #'consult-line-multi
    "." #'consult-fd
    "C-." #'consult-locate
    "," #'consult-ripgrep
    "M-," #'mo-consult-xref-history
    "C-M-," #'mo-consult-xref-pop
    "C-o" #'mo-consult-jump-list
    "C-M-o" #'mo-consult-jump-list-pop
    "RET" #'mo-consult-buffer-dwim)
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "," #'consult-git-grep)
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "q" #'consult-compile-error)
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "," #'consult-info
    "m" #'consult-man)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "b" #'consult-buffer
    ";" #'consult-imenu
    "C-;" #'consult-imenu-multi
    "," #'consult-focus-lines
    "." #'consult-keep-lines
    "RET" #'consult-minor-mode-menu
    "C-b" #'consult-recent-file)
  ( :keymaps 'mo-quick-menu-map
    :prefix "DEL"
    "DEL" #'consult-bookmark)
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "," #'mo-consult-ripgrep-current-dir
    "." #'mo-consult-fd-current-dir)
  ;; C-x bindings (ctl-x-map)
  ( "C-x M-:" #'consult-complex-command)     ;; orig. repeat-complex-command
  ( "C-x b" #'consult-buffer)                ;; orig. switch-to-buffer
  ( "C-x 4 b" #'consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
  ( "C-x 5 b" #'consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
  ( "C-x t b" #'consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
  ;; Custom M-# bindings for fast register access
  ( "C-_" #'consult-register-load)
  ( "M-_" #'consult-register-store)
  ( "C-M-_" #'consult-register)
  ;; Other custom bindings
  ( "M-y" #'consult-yank-pop)                ;; orig. yank-pop
  ;; M-g bindings (goto-map)
  ( "M-g g" #'consult-goto-line)             ;; orig. goto-line
  ( "M-g M-g" #'consult-goto-line)           ;; orig. goto-line
  ;; Isearch integration
  ( "M-s e" #'consult-isearch-history)       ;; orig. isearch-edit-string
  ( "M-s l" #'consult-line)                  ;; required by consult-line to detect isearch
  ( "M-s L" #'consult-line-multi)            ;; required by consult-line to detect isearch
  ;; Minibuffer history
  ( :keymaps 'minibuffer-local-map
    "C-S-p" #'mo-consult-toggle-preview
    "M-," #'mo-consult-preview
    "M-s" #'consult-history                 ;; orig. next-matching-history-element
    "M-r" #'consult-history                 ;; orig. previous-matching-history-element
    "C-r" #'consult-history)                ;; orig. isearch-backward
  ;; M-s is a prefix key in query-replace and read-regexp prompts, shadowing
  ;; the minibuffer-local-map history binding
  ( :keymaps '( query-replace-read-map read-regexp-map)
    "M-s" #'consult-history)
  ( :keymaps 'comint-mode-map
    "M-r" #'consult-history                 ;; orig. comint-history-isearch-backward-regexp
    "C-r" #'consult-history)
  ;; Eshell history
  ( :keymaps 'eshell-hist-mode-map
    "M-s" #'consult-history                 ;; orig. eshell-next-matching-input
    "M-r" #'consult-history                 ;; orig. eshell-previous-matching-input
    "C-r" #'consult-history)
  ( :keymaps 'evil-command-line-map
    "C-r" #'consult-history)                ;; orig. evil-paste-from-register
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "b" #'mo-consult-project-buffer)
  ;; Add search actions for any target at point, on the quick menu search keys
  ( :keymaps 'embark-general-map
    ";" #'consult-line
    "C-;" #'mo-embark-consult-line-other-window
    "." #'consult-fd
    "C-." #'consult-locate
    "," #'consult-ripgrep)
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "t" #'consult-theme)
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    ";" #'consult-org-heading)
  ( :keymaps 'mo-quick-menu-map
    :prefix "z"
    "c" #'consult-complex-command)
  ( :keymaps 'mo-quick-menu-map
    :prefix "k"
    "l" #'consult-kmacro)

  :init
  ;; Make async operations snappier
  (setq consult-async-min-input 1)
  (setq consult-async-input-debounce 0.001)
  (setq consult-async-input-throttle 0.001)
  (setq consult-async-refresh-delay 0.001)
  ;; Improve register preview
  (setq register-preview-delay 0.5)
  (setq register-preview-function #'consult-register-format)
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  :config
  ;; Configure the narrowing key.
  (setq consult-narrow-key "C-l")
  ;; Suppress file access error messages and match hidden files, excluding the
  ;; .git directory
  (setq consult-ripgrep-args
        (concat consult-ripgrep-args " --no-messages --hidden --glob=!.git/"))

  ;; Change default async split character
  (plist-put (cdr (assq 'perl consult-async-split-styles-alist)) :initial ?`)

  ;; Match files by full path, including hidden ones, excluding the .git
  ;; directory
  (setq consult-fd-args
        '( (if (executable-find "fdfind" 'remote) "fdfind" "fd")
           "--full-path --hidden --exclude .git --type file --color=never"))

  (defun mo--consult-fd-skip-search-dir (make-builder paths)
    "Call MAKE-BUILDER with PATHS and make its patterns skip the search directory.
Each regexp pattern first skips as many characters as the symlink-resolved
`default-directory' has, so it only matches the part of a path below it."
    (let ((builder (funcall make-builder paths))
          (skip (format "^.{%d}.*"
                        (1- (length (file-name-as-directory
                                     (file-local-name
                                      (file-truename default-directory))))))))
      (lambda (input)
        (pcase-let ((`(,cmd . ,hl) (funcall builder input)))
          (unless (seq-intersection cmd '( "-F" "--fixed-strings" "-g" "--glob"))
            (setq cmd (cl-loop for prev = nil then arg
                               for arg in cmd
                               collect (if (equal prev "--and")
                                           (format "%s(?:%s)" skip arg)
                                         arg))))
          (and cmd (cons cmd hl))))))

  ;; Match fd patterns only against the part of the path below the searched
  ;; directory
  (advice-add #'consult--fd-make-builder :around
              #'mo--consult-fd-skip-search-dir)

  ;; Don't preview tramp files, as remote access might hang Emacs. The first
  ;; regexp matches any tramp method except "sudo", which is still local
  (setq consult-preview-excluded-files
        '( "\\`/\\(?:[^s/|:][^/|:]*\\|s\\(?:[^u/|:][^/|:]*\\|u\\(?:[^d/|:][^/|:]*\\|d\\(?:[^o/|:][^/|:]*\\|o[^/|:]+\\)?\\)?\\)?\\):"
           "\\.gpg\\'"))

  ;; Don't add icons in previewed dired buffers, as the icon set is
  ;; initialized in `dired-mode-hook' which is delayed during preview
  (add-to-list 'consult-preview-variables
               '( treemacs-icons-dired-displayed . t))

  ;; The file preview machinery upgrades previewed buffers from a
  ;; `window-selection-change-functions' hook that can fire from redisplay
  ;; while a minibuffer window is still selected, e.g. when the active
  ;; minibuffer momentarily moves between daemon frames. Buffer display then
  ;; falls back to popping up a window, splitting the frame and stealing
  ;; focus from the completion session. Displaying is never wanted in that
  ;; state, so return the buffer without showing it
  (defun mo--consult-no-display-in-minibuffer (orig-fun buffer &optional norecord)
    "Call ORIG-FUN with BUFFER unless a minibuffer window is selected."
    (if (window-minibuffer-p (selected-window))
        buffer
      (funcall orig-fun buffer norecord)))
  (advice-add 'consult--buffer-action :around #'mo--consult-no-display-in-minibuffer)

  (defun mo-consult-buffer-dwim (&optional arg)
    "If in project, list project buffers, otherwise select from open projects.
The project is resolved from the current tab, or from the current buffer.
With universal argument ARG, always show list of open projects."
    (interactive "P")
    (mo-with-project-tab-scope
      (if (and (not arg) (project-current))
          (call-interactively #'consult-project-buffer)
        ;; Universal arg or no active project, show selection of open projects
        (when-let* ((selected-project (mo-project-select-open-project)))
          (let ((default-directory selected-project))
            (call-interactively #'consult-project-buffer))))))

  (defun mo-consult-project-buffer ()
    "Switch buffer in the current tab's project, or in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'consult-project-buffer)))

  (defun mo-embark-consult-line-other-window (target)
    "Search lines matching the Embark TARGET in the next window."
    (interactive "s")
    (let ((src-window (selected-window)))
      (condition-case nil
          (progn
            (other-window 1)
            (consult-line target))
        (quit
         (when (window-live-p src-window)
           (select-window src-window))))))

  (defun mo-consult-ripgrep-current-dir ()
    "Call consult-ripgrep on buffer's directory."
    (interactive)
    (consult-ripgrep default-directory))

  (defun mo-consult-fd-current-dir ()
    "Call consult-fd on buffer's directory."
    (interactive)
    (consult-fd default-directory))

  (defun mo-consult-xref-pop ()
    "Pop xref history list to a selected position.
The popped xref(s) will be pushed to the forward-history."
    (interactive)
    (let ((current-marker (point-marker))
          (history (funcall xref-history-storage))
          (dest-marker (call-interactively #'mo-consult-xref-history)))
      (push current-marker (car history))
      (cl-loop for item = (pop (car history))
               until (or (null item) (= item dest-marker))
               do (push item (cdr history)))))

  (defun mo-consult-xref-history ()
    "Jump to a position in the xref history list."
    (interactive)
    (if-let* ((xref-history (delq nil (car (funcall xref-history-storage)))))
        (consult-global-mark xref-history)
      (user-error "Xref history is empty")))

  ;; Browse the jump list that `better-jumper' navigates, as evil's own
  ;; jump list misses jumps recorded through the push-mark advice
  (defun mo-consult-jump-list ()
    "Jump to a position in the jump list."
    (interactive)
    (let ((marker-table (better-jumper--get-marker-table)))
      (if-let* ((markers (delq nil
                               (mapcar
                                (lambda (jump)
                                  (gethash (nth 2 jump) marker-table))
                                (ring-elements (better-jumper--get-jump-list))))))
          (consult-global-mark markers)
        (user-error "Jump list is empty"))))

  (defun mo-consult-jump-list-pop ()
    "Pop the jump list to a selected position.
The popped entries stay reachable forward, until they are replaced by
setting a new jump."
    (interactive)
    (when-let* ((dest-marker (call-interactively #'mo-consult-jump-list))
                (marker-table (better-jumper--get-marker-table))
                (struct (better-jumper--get-struct))
                (idx (cl-position-if
                      (lambda (jump)
                        (eq (gethash (nth 2 jump) marker-table) dest-marker))
                      (ring-elements (better-jumper--get-struct-jump-list struct)))))
      (setf (better-jumper-jump-list-struct-idx struct) idx)))

  (defvar-local consult-toggle-preview-saved-func nil
    "Saved consult buffer preview function.")

  (defun mo-consult-toggle-preview ()
    "Enable or disable consult buffer preview."
    (interactive)
    (if consult-toggle-preview-saved-func
        (setq consult--preview-function consult-toggle-preview-saved-func
              consult-toggle-preview-saved-func nil)
      (setq consult-toggle-preview-saved-func consult--preview-function
            consult--preview-function #'ignore)))

  (defun mo-consult-preview ()
    "Force consult buffer preview.
Used while preview is toggled off."
    (interactive)
    (when consult-toggle-preview-saved-func
      (funcall consult-toggle-preview-saved-func))))

;; Init consult-dir for inserting paths into minibuffer prompts
(use-package consult-dir
  :general
  ( :keymaps 'vertico-map
    "M-;" #'consult-dir
    "C-M-;" #'consult-dir-jump-file)
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "c" #'consult-dir)
  :custom
  ;; Use fd when jumping to files
  ( consult-dir-jump-file-command #'consult-fd)
  :config
  ;; Complete known hosts from the ssh config as remote directories
  (add-to-list 'consult-dir-sources 'consult-dir--source-tramp-ssh t))

;; Init consult-flycheck for showing syntax errors with consult
(use-package consult-flycheck
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "e" #'consult-flycheck))

;; Init marginalia for minibuffer result annotations
(use-package marginalia
  :demand t
  :after project
  :commands marginalia-mode
  :functions ( project-name
               marginalia-annotate-buffer
               marginalia--fields
               ;; The byte compiler misreads the annotation field variables as
               ;; function calls when it cannot expand `marginalia--fields'
               proj-name
               buffer-annotation)
  :defines marginalia-annotators
  :custom
  ( marginalia-field-width 200)
  :general
  ;; Cycle between the registered annotators of the current category
  ( :keymaps 'minibuffer-local-map
    "M-A" #'marginalia-cycle)
  :config
  (defun mo-marginalia-annotate-buffer-with-project (cand)
    "Annotate buffer with project name and other annotations."
    (let ((buffer-annotation (marginalia-annotate-buffer cand))
          (proj-name (when-let* ((buffer (get-buffer cand))
                                 (project (with-current-buffer buffer
                                            ;; Skip buffers with no directory, and
                                            ;; remote buffers except sudo
                                            (when (and (stringp default-directory)
                                                       (or (not (file-remote-p default-directory))
                                                           (string-match-p "^/sudo:" default-directory)))
                                              (project-current)))))
                       (project-name project))))
      ;; Mark the field variables as used, as the byte compiler misses their
      ;; use when it cannot expand the `marginalia--fields' macro
      (ignore buffer-annotation proj-name)
      (marginalia--fields
       (proj-name :truncate 0.2 :face 'marginalia-function)
       (buffer-annotation))))

  ;; Add project name to buffer annotation
  (setf (alist-get 'buffer marginalia-annotators)
        '( mo-marginalia-annotate-buffer-with-project builtin none))

  (marginalia-mode))

;; Init embark for enabling contextual actions
(use-package embark
  :demand t
  :after embark-consult
  :general
  ( :keymaps 'override
    "C-'" #'embark-act
    "C-\"" #'embark-export
    "M-'" #'embark-dwim
    "C-M-'" #'embark-act-all
    "C-M-\"" #'embark-collect
    "C-M-s-?" #'mo-embark-bindings-multi-modifier)
  ;; Switch to a different command, keeping the current minibuffer input
  ( :keymaps 'minibuffer-local-map
    "M-\"" #'embark-become)
  ;; Mark candidates for acting on all of them with embark-act-all
  ( :keymaps 'vertico-map
    "C-SPC" #'embark-select)
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "b b" #'mo-embark-bindings
    "b k" #'embark-bindings-in-keymap
    "b m" #'mo-embark-bindings-in-major-mode
    "b i" #'mo-embark-bindings-in-minor-mode)
  :config
  ;; Don't quit the minibuffer after an action is taken
  (setq embark-quit-after-action nil)
  ;; Show a flat list of all full key sequences in the actions buffer
  (setq embark-verbose-indicator-nested nil)
  ;; Use prefix help command globally
  (setq prefix-help-command #'embark-prefix-help-command)
  (defun mo-embark-ignore-target (&rest cmds)
    "Let CMDS prompt without the injected target when run as embark actions.
Use for commands whose prompt asks for something other than the target."
    (dolist (cmd cmds)
      (cl-pushnew #'embark--ignore-target
                  (alist-get cmd embark-target-injection-hooks))))
  (defun mo-embark-edit-target (&rest cmds)
    "Keep the injected target editable when CMDS are run as embark actions."
    (dolist (cmd cmds)
      (cl-pushnew #'embark--allow-edit
                  (alist-get cmd embark-target-injection-hooks))))
  (defun mo-embark-bindings ()
    "Like `embark-bindings', but always include global bindings.
The leader keymap `mo-quick-menu-map' lives on the global map, so
without GLOBAL non-nil `embark-bindings' filters it out."
    (interactive)
    (embark-bindings t))
  (defun mo-embark-bindings-in-major-mode ()
    "Completing-read over the active major mode's keymap."
    (interactive)
    (embark-bindings-in-keymap
     (symbol-value (intern (format "%s-map" major-mode)))))
  (defun mo-embark-bindings-in-minor-mode (mode)
    "Completing-read over MODE's keymap (prompts for an active minor mode)."
    (interactive
     (list (intern (completing-read
                    "Minor mode: "
                    (cl-loop for (m . _) in minor-mode-map-alist
                             when (and (boundp m) (symbol-value m))
                             collect m)
                    nil t))))
    (embark-bindings-in-keymap (cdr (assq mode minor-mode-map-alist))))
  (defun mo-embark-bindings-multi-modifier ()
    "Completing-read over current C-M-s- multi-modifier bindings."
    (interactive)
    (let ((map (make-sparse-keymap)))
      (dolist (b (which-key--get-current-bindings))
        (when (string-prefix-p "C-M-s-" (car b))
          (let ((cmd (keymap-lookup nil (car b))))
            (when (commandp cmd)
              (keymap-set map (car b) cmd)))))
      (embark-bindings-in-keymap map)))
  ;; Add lsp-find-implementation to identifier actions
  (defun mo-embark-lsp-find-implementation (_target)
    "Find implementation at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-find-implementation))
  (keymap-set embark-identifier-map "j" #'mo-embark-lsp-find-implementation)
  ;; Add lsp-ui-peek search actions to identifier actions
  (defun mo-embark-lsp-ui-peek-find-references (_target)
    "Peek references at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-ui-peek-find-references))
  (defun mo-embark-lsp-ui-peek-find-definitions (_target)
    "Peek definitions at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-ui-peek-find-definitions))
  (defun mo-embark-lsp-ui-peek-find-implementation (_target)
    "Peek implementation at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-ui-peek-find-implementation))
  (keymap-set embark-identifier-map "C-r" #'mo-embark-lsp-ui-peek-find-references)
  (keymap-set embark-identifier-map "C-<return>" #'mo-embark-lsp-ui-peek-find-definitions)
  (keymap-set embark-identifier-map "C-j" #'mo-embark-lsp-ui-peek-find-implementation)
  ;; Add lsp-treemacs hierarchy actions to identifier actions
  (defun mo-embark-lsp-treemacs-call-hierarchy (_target)
    "Show the call hierarchy at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-treemacs-call-hierarchy))
  (defun mo-embark-lsp-treemacs-outgoing-call-hierarchy (_target)
    "Show the outgoing call hierarchy at point, ignoring Embark TARGET."
    (interactive "s")
    (let ((current-prefix-arg '( 4)))
      (call-interactively #'lsp-treemacs-call-hierarchy)))
  (defun mo-embark-lsp-treemacs-type-hierarchy (_target)
    "Show the type hierarchy at point, ignoring Embark TARGET."
    (interactive "s")
    (call-interactively #'lsp-treemacs-type-hierarchy))
  (keymap-set embark-identifier-map "c" #'mo-embark-lsp-treemacs-call-hierarchy)
  (keymap-set embark-identifier-map "C" #'mo-embark-lsp-treemacs-outgoing-call-hierarchy)
  (keymap-set embark-identifier-map "t" #'mo-embark-lsp-treemacs-type-hierarchy)
  ;; Add describe actions for identifier and symbol targets
  (defun mo-embark-describe-identifier (_target)
    "Describe the thing at point, ignoring Embark TARGET.
Use the documentation of the active language backend, and helpful
otherwise."
    (interactive "s")
    (cond
     ((bound-and-true-p lsp-mode)
      (call-interactively #'lsp-describe-thing-at-point))
     ((bound-and-true-p sly-mode)
      (call-interactively #'sly-describe-symbol))
     (t (call-interactively #'helpful-at-point))))
  (defun mo-embark-describe-symbol (target)
    "Describe the symbol given by the Embark TARGET.
Use helpful when acting on the symbol at point, and `describe-symbol'
otherwise (e.g. when acting on minibuffer candidates)."
    (interactive "s")
    (if (equal (thing-at-point 'symbol t) target)
        (call-interactively #'helpful-at-point)
      (describe-symbol (intern target))))
  (keymap-set embark-identifier-map "h" #'mo-embark-describe-identifier)
  (keymap-set embark-symbol-map "h" #'mo-embark-describe-symbol)
  ;; Add an avy dispatch action for triggering embark on the jump target
  (defun mo-avy-action-embark (pt)
    "Move to PT and trigger embark there."
    (goto-char pt)
    (embark-act))
  (setf (alist-get ?\; avy-dispatch-alist) #'mo-avy-action-embark)
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '( "\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                  nil
                  (window-parameters ( mode-line-format . none)))))

;; Init embark-consult for enabling embark actions on consult results
(use-package embark-consult
  :demand t
  :defines embark-become-keymaps
  :config
  ;; Make every search command becomable from any other, e.g. consult-line to
  ;; consult-ripgrep, by registering the combined search map with embark-become
  (add-to-list 'embark-become-keymaps 'embark-consult-search-map))

;; Init wgrep for editing grep-style results across files in grep buffer
(use-package wgrep
  :general
  ( :keymaps 'grep-mode-map
    :states 'normal
    "s" #'wgrep-save-all-buffers))

;; Init grep for searching files with grep
(use-package grep
  :straight nil
  :config
  (defun mo-grep-widen-after-finish (buffer _status)
    "Widen BUFFER to reveal a heading hidden by compilation narrowing.
When the first grep heading is inserted at the beginning of the buffer,
`compilation-filter' restores its restriction after the insertion point,
leaving the heading outside of the visible region."
    (when (buffer-match-p '( derived-mode . grep-mode) buffer)
      (with-current-buffer buffer
        (widen))))
  ;; Group results under file name headings
  (setq grep-use-headings t)
  (add-hook 'compilation-finish-functions #'mo-grep-widen-after-finish))

;; Init tool-bar for tool-bar functionality
(use-package tool-bar
  :straight nil
  :config
  ;; Cleanup the frame UI
  (tool-bar-mode -1))

;; Init menu-bar for menu-bar functionality
(use-package menu-bar
  :straight nil
  :general
  ( :keymaps 'override
    "M-<f6>" #'toggle-debug-on-quit
    "<f6>" #'toggle-debug-on-error)
  :config
  (menu-bar-mode -1))

;; Init scroll-bar for scroll-bar functionality
(use-package scroll-bar
  :straight nil
  :config
  (scroll-bar-mode -1))

;; Init tab-bar for managing tab views
(use-package tab-bar
  :after doom-themes
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "t"
    ;; nil because `mo-quick-menu-map' is itself a prefix under S-<f1>;
    ;; otherwise general anchors :wk regexes to "t N" and never matches.
    :wk-full-keys nil
    "t" #'tab-bar-switch-to-tab
    "r" #'tab-bar-rename-tab
    "c" #'tab-bar-close-tab
    "f" #'tab-bar-move-tab
    "b" #'tab-bar-move-tab-backward
    "m" #'tab-bar-move-tab-to-frame
    "d" #'tab-bar-detach-tab
    "[" #'tab-previous
    "]" #'tab-next
    "1" '( :def mo-tab-bar-select-1 :wk "tab 1")
    "2" '( :def mo-tab-bar-select-2 :wk "tab 2")
    "3" '( :def mo-tab-bar-select-3 :wk "tab 3")
    "4" '( :def mo-tab-bar-select-4 :wk "tab 4")
    "5" '( :def mo-tab-bar-select-5 :wk "tab 5")
    "6" '( :def mo-tab-bar-select-6 :wk "tab 6")
    "7" '( :def mo-tab-bar-select-7 :wk "tab 7")
    "8" '( :def mo-tab-bar-select-8 :wk "tab 8")
    "9" '( :def mo-tab-bar-select-9 :wk "tab 9"))
  :preface
  (dotimes (i 9)
    (let ((n (1+ i)))
      (defalias (intern (format "mo-tab-bar-select-%d" n))
        (lambda () (interactive) (tab-bar-select-tab n))
        (format "Select tab %d." n))))
  :config
  ;; Disable tab bar buttons
  (setq tab-bar-close-button-show nil)
  (setq tab-bar-new-button-show nil)
  ;; Customize the tab bar
  (setq tab-bar-format '( tab-bar-format-tabs-groups
                          tab-bar-separator
                          tab-bar-format-align-right
                          tab-bar-format-global))
  (setq tab-bar-tab-hints t)
  (setq tab-bar-auto-width-max '(300 27))
  ;; Keep the tab bar on a single line
  (setq tab-bar-truncate t)
  ;; Switch to tab by pressing C-<hint num>
  (setq tab-bar-select-tab-modifiers '(control))
  ;; Bind the numeric tab selection keys only, keeping C-TAB and C-S-TAB free
  (setq tab-bar-define-keys 'numeric)
  ;; Init tab-bar for supporting multiple window layouts in frame
  (tab-bar-mode)
  ;; Set initial tab name
  (tab-bar-rename-tab "Agenda"))

;; Init dired for file management
(use-package dired
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "d" #'dired-jump)
  :hook
  ;; Watch directories for changes
  ( dired-mode . auto-revert-mode)
  :config
  ;; Do not ignore extensions
  ;; Dired+ breaks when dired-omit-extensions contains no items
  (setq dired-omit-extensions '( ".qazwsxedc"))
  (setq dired-dwim-target t)
  ;; Skip empty lines and cycle at buffer edges on line movement
  (setq dired-movement-style 'cycle)
  ;; Don't check symlink validity in remote buffers, as it is slow there
  (connection-local-set-profile-variables
   'mo-dired-no-symlink-check
   '( ( dired-check-symlinks . nil)))
  (connection-local-set-profiles
   '( :application tramp)
   'mo-dired-no-symlink-check))

;; Init image-dired for viewing image thumbnails in dired
(use-package image-dired
  :straight nil
  :init
  (setq image-dired-dir (mo-cache-path "image-dired")))

;; Init dired-rsync for rsync support in dired
(use-package dired-rsync
  :general
  ( :keymaps 'dired-mode-map
    :states 'normal
    "s" #'dired-rsync))

;; Init image for viewing images in Emacs
(use-package image
  :straight nil
  :config
  (setq image-use-external-converter t))

;; Init treemacs for a tree-like sidebar file navigator
(use-package treemacs
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    ;; We want to present the current project only
    "m" #'mo-treemacs-display-project-exclusively)
  :config
  (defun mo-treemacs-display-project-exclusively ()
    "Display the current tab's project, or the current project, in treemacs."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'treemacs-add-and-display-current-project-exclusively)))

  (setq treemacs-persist-file (mo-cache-path "treemacs-persist"))
  (setq treemacs-width 50)
  ;; Remove treemacs windows from ace-window ignored buffer list
  (with-eval-after-load 'ace-window
    (when (boundp 'aw-ignored-buffers)
      (setq aw-ignored-buffers (remove 'treemacs-mode aw-ignored-buffers))))
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-fringe-indicator-mode 'always)
  (treemacs-git-mode 'deferred))

;; Init treemacs-evil for treemacs and evil integration
(use-package treemacs-evil
  :after ( treemacs evil))

;; Init treemacs-magit for treemacs and magit integration
(use-package treemacs-magit
  :after ( treemacs magit))

;; Init treemacs-tab-bar for scoping treemacs to the current tab
(use-package treemacs-tab-bar
  :after ( treemacs tab-bar)
  :functions treemacs-set-scope-type
  :config
  (treemacs-set-scope-type 'Tabs))

;; Init treemacs-icons for icons in dired
(use-package treemacs-icons-dired
  :functions ( treemacs-icons-dired-mode mo-treemacs-icons-dired-remote-p)
  :config
  (defun mo-treemacs-icons-dired-remote-p (&rest _)
    "Return non-nil in remote dired buffers, so they get no icons."
    (file-remote-p default-directory))
  (advice-add 'treemacs-icons-dired--display-icons-for-subdir
              :before-until #'mo-treemacs-icons-dired-remote-p)
  (treemacs-icons-dired-mode))

;; Init dired-narrow for narrowing dired results using regexp
(use-package dired-narrow
  :general
  ( :keymaps 'dired-mode-map
    :states 'normal
    "/" #'dired-narrow-fuzzy))

;; Init nhexl-mode for editing binary files
(use-package nhexl-mode
  :demand t
  :general
  ( :definer 'minor-mode
    :keymaps 'nhexl-mode
    :states 'motion
    "j" #'nhexl-next-line
    "k" #'nhexl-previous-line
    "l" #'forward-char
    "h" #'backward-char
    "^" #'nhexl-move-beginning-of-line
    "$" #'nhexl-move-end-of-line)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "x" #'nhexl-mode)
  :custom
  ( nhexl-group-size 4)
  ( nhexl-line-width 32))

;; Init calc for Emacs built-in calculator
(use-package calc
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-c" #'calc)
  ( :keymaps 'mo-quick-menu-map
    "+" #'quick-calc))

;; Init literate-calc-mode for inline calculations
(use-package literate-calc-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "C-c" #'literate-calc-eval-buffer))

;; Init proced for viewing and managing running processes
(use-package proced
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "p" #'proced)
  :config
  (defvar mo-proced-instant-cpu-usage-cache nil
    "Instantaneous process CPU usage cache.")

  (defun mo-proced-instant-cpu-usage (attributes)
    "Add instantaneous process CPU usage percentage to proced process attributes."
    ;; Run top and cache process CPU usage if needed
    (when (or (not (car mo-proced-instant-cpu-usage-cache))
              (time-less-p (seconds-to-time 1)
                           (time-subtract nil (car mo-proced-instant-cpu-usage-cache))))
      (setq mo-proced-instant-cpu-usage-cache
            (cons (current-time)
                  (let ((cpu-data (make-hash-table)))
                    (with-temp-buffer
                      (insert (shell-command-to-string "top -bn1"))
                      (goto-char (point-min))
                      (when (search-forward-regexp "^[[:blank:]]*PID[[:blank:]]" nil t)
                        (forward-line 1))
                      (while (not (eobp))
                        (when-let* ((line (split-string (thing-at-point 'line t) nil t))
                                    (pid (string-to-number (nth 0 line)))
                                    (cpu-usage (string-to-number (nth 8 line))))
                          (puthash pid cpu-usage cpu-data))
                        (forward-line 1)))
                    cpu-data))))
    ;; Find CPU usage by PID
    (cons 'picpu
          (when-let* ((pid (cdr (assoc 'pid attributes))))
            (gethash pid (cdr mo-proced-instant-cpu-usage-cache)))))

  ;; Add instantaneous CPU usage stats
  (when (executable-find "top")
    (add-to-list 'proced-grammar-alist
                 '( picpu "%ICPU" proced-format-cpu right proced-< t ( picpu pid) ( nil t t)))
    (add-to-list 'proced-custom-attributes #'mo-proced-instant-cpu-usage)
    (setq-default proced-sort '( picpu pcpu)))

  (setq-default proced-filter 'all)
  (setq proced-enable-color-flag t)
  ;; Show processes of the remote host when in a remote directory
  (setq proced-show-remote-processes t)
  (add-to-list 'proced-format-alist '( custom start etime time utime
                                       stime vsize thcount pri nice
                                       group user pid ppid pcpu picpu
                                       pmem rss state (args comm)))
  (setq-default proced-format 'custom))

;; Init profiler for profiling lisp code
(use-package profiler
  :straight nil
  :general
  ( :keymaps 'override
    "<f7>" #'profiler-start
    "<f8>" #'profiler-stop
    "<f9>" #'profiler-report))

;; Init vc for version control functionality
(use-package vc
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "w" #'vc-working-tree-switch-project
    "C-w" #'vc-add-working-tree
    "=" #'vc-root-diff-unintegrated
    "h" #'vc-region-history)
  :config
  (setq vc-follow-symlinks t)
  ;; Probe for git only, avoiding slow probing of unused backends,
  ;; especially on remote hosts
  (setq vc-handled-backends '( Git)))

;; Init vc-git for configuring the git VC backend
(use-package vc-git
  :straight nil
  :config
  (setq vc-git-diff-switches '( "--histogram")))

;; Init git-commit for editing git commit messages
;; This package is used by magit.
(use-package git-commit
  :demand t
  :straight nil
  :after magit
  :hook
  ( git-commit-setup . mo-git-commit-set-fill-column)
  :config
  (defun mo-git-commit-set-fill-column ()
    "Set fill-column in git-commit mode."
    (setq fill-column 72)))

;; Init magit for a better git user experience
(use-package magit
  :demand t
  ;; Refine diff view to show sub hunk changes
  :general
  ;; Visit files in the other window
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "g" #'magit-status
    "c" #'magit-clone
    "i" #'magit-init
    "d" #'magit-diff-buffer-file
    "b" #'magit-blame-addition
    "l" #'magit-log-buffer-file
    "f" #'magit-file-dispatch
    "." #'magit-find-file)
  ( :keymaps 'magit-diff-section-base-map
    "C-<return>" #'magit-diff-visit-worktree-file-other-window)
  ( :keymaps 'magit-mode-map
    :states '( normal)
    "y n" #'mo-magit-yank-branch-name)
  ( :keymaps 'embark-file-map
    "g" #'mo-embark-magit-status)
  :init
  (setq magit-define-global-key-bindings nil)
  :config
  (defun mo-embark-magit-status (file)
    "Run `magit-status' on repo containing the embark target."
    (interactive "GFile: ")
    (magit-status (locate-dominating-file file ".git")))
  (defun mo-magit-yank-branch-name ()
    "Yank the current branch name."
    (interactive)
    (let ((branch (magit-get-current-branch)))
      (if branch
          (progn (kill-new branch)
                 (message "%s" branch))
        (user-error "There is not current branch"))))
  (setq magit-diff-refine-hunk 'all)
  (setq magit-delete-by-moving-to-trash nil)
  ;; Tint file headings blue so they stand out from hunk headings
  (custom-theme-set-faces
   'user
   '( magit-diff-file-heading
      ( ( ( ( background dark)) :background "#34536c")
        ( t :background "#bacade"))))
  ;; Save uncommitted changes to work-in-progress refs
  (magit-wip-mode 1))

;; Init magit-tbdiff for using git-range-diff command in magit
(use-package magit-tbdiff
  :after magit
  :config
  ;; Load transient at compile time, so slot names are known to the byte
  ;; compiler
  (eval-when-compile (require 'transient))
  ;; Enable range-diff's --dual-color by default
  (oset (get 'magit-tbdiff 'transient--prefix) default-value '( "--dual-color")))

;; Init magit-imerge for a git-imerge magit interface
(use-package magit-imerge
  :after magit)

;; Init difftastic for structural diffs
(use-package difftastic
  :commands difftastic-bindings-mode
  :init
  ;; Bind difftastic commands in the relevant magit prefixes
  (difftastic-bindings-mode))

;; Init git-modes for editing git config files
(use-package git-modes)

;; Init smerge for helping with git merges
(use-package smerge-mode
  :straight nil
  :general
  ( :keymaps 'smerge-mode-map
    "C-M-s-= <" #'smerge-diff-base-upper
    "C-M-s-= ="  #'smerge-diff-upper-lower
    "C-M-s-= >"  #'smerge-diff-base-lower
    "C-M-s-c"    #'smerge-combine-with-next
    "C-M-s-S-e"  #'smerge-ediff
    "C-M-s-S-r"  #'smerge-refine
    "C-M-s-SPC"  #'smerge-keep-current
    "C-M-s-a"    #'smerge-keep-all
    "C-M-s-b"    #'smerge-keep-base
    "C-M-s-l"    #'smerge-keep-lower
    "C-M-s-m"    #'smerge-keep-upper
    "C-M-s-n"    #'smerge-next
    "C-M-s-o"    #'smerge-keep-lower
    "C-M-s-p"    #'smerge-prev
    "C-M-s-r"    #'smerge-resolve
    "C-M-s-u"    #'smerge-keep-upper))

;; Init forge for working with git forges (e.g. Github, Gitlab)
(use-package forge
  :after magit
  :demand t
  :defines ( forge-add-default-bindings
             forge-status-buffer-default-topic-filters
             forge-list-buffer-default-topic-filters)
  :functions ( forge--topics-spec
               forge-get-pullreq
               forge-get-repository
               forge-sql1
               forge-topic-setup-buffer
               magit-branch-at-point
               magit-get-current-branch
               magit-split-branch-name)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "p" #'mo-forge-visit-branch-pullreq)
  :init
  ;; Disable default key bindings before forge is loaded, as evil-collection
  ;; sets its own key bindings
  (setq forge-add-default-bindings nil)
  :custom
  ( forge-database-file (mo-cache-path "forge-database.sqlite"))
  ( forge-status-buffer-default-topic-filters
    (forge--topics-spec :active nil :state 'open :order 'newest))
  ( forge-list-buffer-default-topic-filters
    (forge--topics-spec :active nil :state 'open :order 'newest))
  :config
  (defun mo-forge-visit-branch-pullreq ()
    "Visit the pull-request of the branch at point, or of the current branch.
Pick the newest pull-request in the forge database whose head is that
branch in the same repository."
    (interactive)
    (let* ((branch (or (magit-branch-at-point)
                       (magit-get-current-branch)
                       (user-error "No branch at point or checked out")))
           (id (forge-sql1 [ :select id :from pullreq
                             :where (and (= repository $s1)
                                         (= head-ref $s2)
                                         (isnull cross-repo-p))
                             :order-by [(desc number)]]
                           (oref (forge-get-repository :tracked) id)
                           (cdr (magit-split-branch-name branch)))))
      (unless id
        (user-error "No pull-request for %s in the forge database \
\(`forge-pull' updates it)" branch))
      (forge-topic-setup-buffer (forge-get-pullreq id)))))

;; Init ghub for working with various git forges
(use-package ghub
  :defines ghub-graphql-items-per-request
  :config
  ;; Lower per request item limit to avoid hitting service rate limits
  (setq ghub-graphql-items-per-request 20))

;; Init pr-review for reviewing github PRs
(use-package pr-review
  :functions forge-get-url
  ;; Wrap long lines (e.g. single-paragraph comments) instead of truncating
  :hook
  ( pr-review-mode . visual-line-mode)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "j" #'mo-pr-review-goto-from-code)
  ( :keymaps '(forge-topics-mode-map forge-pullreq-mode-map)
    "r" #'mo-forge-visit-pullreq-with-pr-review)
  ( :states '( normal motion)
    :keymaps 'pr-review-mode-map
    "RET" #'mo-pr-review-visit-file-worktree
    "C-<return>" #'mo-pr-review-visit-file-revision)
  ( :keymaps 'pr-review-mode-map
    "C-M-s-a" #'pr-review-context-action
    "C-M-s-q" #'pr-review-request-reviews
    "C-M-s-r" #'pr-review-resolve-thread
    "C-M-s-S-r" #'pr-review-refresh
    "C-M-s-m" #'pr-review-merge
    "C-M-s-x" #'pr-review-close-or-reopen
    "C-M-s-s" #'pr-review-select-commit
    "C-M-s-o" #'pr-review-open-in-default-browser
    "C-M-s-l" #'pr-review-set-labels
    "C-M-s-S-e" #'pr-review-update-reactions
    "C-M-s-f" #'pr-review-goto-file
    "C-M-s-v" #'pr-review-view-file
    "C-M-s-e" #'pr-review-context-edit
    "C-M-s-d" #'pr-review-ediff-file
    "C-M-s-c" #'pr-review-context-comment)
  :config
  (defun mo-forge-visit-pullreq-with-pr-review ()
    "Open the forge pull-request at point with `pr-review'."
    (interactive)
    (pr-review (forge-get-url (forge-current-pullreq t))))

  (defun mo--pr-review-local-root ()
    "Return the local worktree of the PR shown in the current buffer.
Resolve the repo via `forge' first (its cached worktree), then fall
back to scanning `project-known-project-roots': `forge-get-worktree'
records and returns the worktree when `default-directory' is inside
the repo, so it both matches identity and caches the hit.  Return the
directory, or nil."
    (when pr-review--pr-path
      (let* ((owner (car pr-review--pr-path))
             (name (cadr pr-review--pr-path))
             (repo (ignore-errors
                     (forge-get-repository
                      (list pr-review--host owner name) nil :tracked?))))
        (when repo
          (or (forge-get-worktree repo)
              (seq-some
               (lambda (root)
                 (let ((default-directory root))
                   (ignore-errors (forge-get-worktree repo))))
               (project-known-project-roots)))))))

  (defun mo--pr-review-diff-line-info ()
    "Return diff-line info at point, or signal if point is not on one.
The result is (SIDE . (FILE . LINE)) as from `pr-review--get-diff-line-info'."
    (or (pr-review--get-diff-line-info (point))
        (user-error "Point is not on a diff line")))

  (defun mo--pr-review-diff-line-commit (line-info)
    "Return the PR commit LINE-INFO's line number is relative to.
Right-side (added) lines are relative to the head commit, left-side
\(removed) lines to the base commit."
    (if (equal (car line-info) "LEFT")
        (pr-review--current-commit-base)
      (pr-review--current-commit-head)))

  (defun mo--pr-review-visit-file (rev line-info &optional offset-rev)
    "Visit the file in LINE-INFO in a local checkout at REV.
REV is a git revision string (or \"{worktree}\"); LINE-INFO is as
returned by `mo--pr-review-diff-line-info'.  The blob is read via
`magit-find-file-noselect'; its built-in line/column restore does not
apply here (the previous buffer is the PrReview buffer, not the file),
so move to LINE explicitly.

The diff line number is relative to the PR commit, so when REV's
content differs from it (e.g. visiting the worktree) translate the
line through `magit-diff-visit--offset' against OFFSET-REV, mirroring
how Magit visits a worktree file from a committed diff."
    (let ((root (or (mo--pr-review-local-root)
                    (user-error "No local checkout found for %s/%s"
                                (car pr-review--pr-path)
                                (cadr pr-review--pr-path)))))
      (let* ((file (cadr line-info))
             (line (cddr line-info))
             (default-directory root)
             (line (if (and line offset-rev)
                       (magit-diff-visit--offset line file offset-rev)
                     line))
             (buffer (magit-find-file-noselect rev file)))
        (switch-to-buffer-other-window buffer)
        (when line
          (goto-char (point-min))
          (forward-line (1- line))))))

  (defun mo-pr-review-visit-file-worktree ()
    "Visit the diff line at point in the local working tree.
Open the file from the matching local checkout (see
`mo--pr-review-local-root') at the line under point, mirroring
the way \\[magit-find-file] visits a worktree file from a diff:
the diff line is translated into the worktree's line numbering."
    (interactive)
    (let ((line-info (mo--pr-review-diff-line-info)))
      (mo--pr-review-visit-file
       "{worktree}" line-info (mo--pr-review-diff-line-commit line-info))))

  (defun mo-pr-review-visit-file-revision ()
    "Visit the diff line at point at the PR's commit, as a magit blob.
Use the head commit for right-side (added) lines and the base commit
for left-side (removed) lines.  Read the blob from the matching local
checkout via `magit-find-file', so the commit must be fetched locally."
    (interactive)
    (let* ((line-info (mo--pr-review-diff-line-info))
           (rev (mo--pr-review-diff-line-commit line-info)))
      (mo--pr-review-visit-file rev line-info)))

  (defun mo--pr-review-buffers-for-file (abs-file)
    "Return a list of (BUFFER . RELPATH) for ABS-FILE across PrReview buffers.
A PrReview buffer qualifies when its local checkout (see
`mo--pr-review-local-root') is an ancestor of ABS-FILE and the buffer
actually contains a diff section for that file; RELPATH is ABS-FILE
relative to that checkout, i.e. the path used inside the PR."
    (seq-keep
     (lambda (buffer)
       (with-current-buffer buffer
         (when (derived-mode-p 'pr-review-mode)
           (when-let* ((root (mo--pr-review-local-root))
                       ((file-in-directory-p abs-file root))
                       (relpath (file-relative-name abs-file root))
                       ((pr-review--find-section-with-value relpath)))
             (cons buffer relpath)))))
     (buffer-list)))

  (defun mo--pr-review-goto-nearest-right-line (relpath line)
    "Move point to the nearest head-side diff line for RELPATH at or after LINE.
Search the file's section for the first `pr-review-diff-line-right'
property whose line is >= LINE, falling back to the section start.
Return t when a section for RELPATH exists, nil otherwise."
    (when-let* ((section (pr-review--find-section-with-value relpath)))
      (save-restriction
        (narrow-to-region (oref section start) (oref section end))
        (goto-char (point-min))
        (if-let* ((match (text-property-search-forward
                          'pr-review-diff-line-right
                          (cons relpath line)
                          (lambda (target prop)
                            (let-alist prop
                              (and (equal (car target) .path)
                                   .line
                                   (>= .line (cdr target))))))))
            (goto-char (prop-match-beginning match))
          (goto-char (point-min))))
      t))

  (defun mo--pr-review-goto-file-line (relpath line)
    "Move point to RELPATH at LINE within the current PrReview buffer.
Prefer the exact head-side (right) diff line; otherwise land on the
nearest changed line at or after LINE in that file; otherwise on the
file section header.  Reuses the `pr-review-diff-line-right' text
properties that the diff render attaches to every added/context line."
    (or (pr-review--goto-diff-line relpath "RIGHT" line)
        (mo--pr-review-goto-nearest-right-line relpath line)
        (pr-review-goto-file relpath)))

  (defun mo-pr-review-goto-from-code ()
    "Jump from the current file line into a PrReview buffer showing it.
Resolve the visited file against open PrReview buffers: when exactly
one shows it, switch there; when several do, prompt.  Land on the exact
diff line for the current line, or the nearest changed line, or the
file section.  Assumes the checkout matches the PR head; when it does
not, the landing line may be approximate."
    (interactive)
    (let ((abs-file (buffer-file-name)))
      (unless abs-file
        (user-error "Current buffer is not visiting a file"))
      (let* ((line (line-number-at-pos nil t))
             (candidates (mo--pr-review-buffers-for-file abs-file)))
        (pcase candidates
          ('nil
           (user-error "No PrReview buffer shows %s"
                       (file-name-nondirectory abs-file)))
          (`((,buffer . ,relpath))
           (mo--pr-review-pop-to buffer relpath line))
          (_
           (let* ((labels (mapcar
                           (lambda (cand)
                             (cons (buffer-name (car cand)) cand))
                           candidates))
                  (choice (completing-read "PrReview buffer: " labels nil t))
                  (cand (cdr (assoc choice labels))))
             (mo--pr-review-pop-to (car cand) (cdr cand) line)))))))

  (defun mo--pr-review-pop-to (buffer relpath line)
    "Display BUFFER and move point to RELPATH at LINE within it.
Select BUFFER's window first so that point motion and `recenter'
act on the window that actually displays it."
    (pop-to-buffer buffer)
    (mo--pr-review-goto-file-line relpath line)
    (recenter))
  (defun mo--pr-review-ediff-restore-windows-advice (orig-fn &rest args)
    "Restore window config and kill variant buffers across `pr-review-ediff-file'."
    (let* ((winconf (current-window-configuration))
           (ediff-startup-hook
            (cons (lambda ()
                    (let ((buf-a ediff-buffer-A)
                          (buf-b ediff-buffer-B))
                      (add-hook 'ediff-quit-hook
                                (lambda ()
                                  (set-window-configuration winconf)
                                  (when (buffer-live-p buf-a) (kill-buffer buf-a))
                                  (when (buffer-live-p buf-b) (kill-buffer buf-b)))
                                t t)))
                  ediff-startup-hook)))
      (apply orig-fn args)))
  (advice-add 'pr-review-ediff-file :around
              #'mo--pr-review-ediff-restore-windows-advice))

;; Init gh-notify for triaging github notifications
(use-package gh-notify
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "n" #'gh-notify)
  ( :states 'normal
    :keymaps 'gh-notify-mode-map
    "RET" #'gh-notify-visit-notification
    "q" #'quit-window
    "g r" #'gh-notify-forge-refresh))

;; Init diff for diff functionality
(use-package diff
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "-" #'diff-buffers)
  :config
  (setq diff-refine-nonmodified t))

;; Init diff-mode for viewing and editing diffs
(use-package diff-mode
  :straight nil
  :general
  ( :keymaps 'diff-mode-map
    "C-M-s-u" #'diff-revert-and-kill-hunk
    "C-M-s-n" #'diff-delete-other-hunks))

;; Init ediff for better diff view and commands
(use-package ediff
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "=" #'ediff-buffers)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "+" #'ediff-regions-linewise)
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "=" #'ediff-files)
  :hook
  ( enable-theme-functions . mo-ediff-configure-theme)
  :init
  ;; Ignore space changes
  (setq ediff-diff-options "-b")
  :config
  (defvar mo-ediff-diff-hue "#ECBE7B"
    "Hue of the current ediff difference, shared by every ediff buffer.
Ediff assigns faces by buffer position rather than by the role a buffer
plays, so all buffers use one hue outside the red/green added/removed
coding of diffs.")

  (defvar mo-ediff-other-diff-hue "LightSeaGreen"
    "Hue of non-current ediff differences, shared by every ediff buffer.")

  (defun mo-ediff-configure-theme (_theme)
    "Tint ediff difference faces with `mo-ediff-diff-hue'.
Non-current differences use `mo-ediff-other-diff-hue'.  Each hue is
blended into the current theme's background, so the tints work on
light and dark themes alike."
    (require 'color)
    (let* ((bg-name (face-background 'default nil t))
           (bg (or (and bg-name (color-name-to-rgb bg-name))
                   (if (eq (frame-parameter nil 'background-mode) 'light)
                       '(1.0 1.0 1.0)
                     '(0.0 0.0 0.0))))
           (tint (lambda (hue alpha)
                   (apply #'color-rgb-to-hex
                          (append (color-blend (color-name-to-rgb hue) bg alpha)
                                  '(2)))))
           (current (funcall tint mo-ediff-diff-hue 0.25))
           ;; Show fine diffs as a stronger tint of the same hue
           (fine (funcall tint mo-ediff-diff-hue 0.4))
           (other (funcall tint mo-ediff-other-diff-hue 0.25)))
      ;; Leave the foreground unset so syntax highlighting shows through the
      ;; tint, and break the theme's inheritance between buffers
      (dolist (buffer '( A B C Ancestor))
        (set-face-attribute (intern (format "ediff-current-diff-%s" buffer)) nil
                            :inherit 'unspecified :foreground 'unspecified
                            :background current)
        (set-face-attribute (intern (format "ediff-fine-diff-%s" buffer)) nil
                            :inherit 'unspecified :foreground 'unspecified
                            :background fine)
        (set-face-attribute (intern (format "ediff-even-diff-%s" buffer)) nil
                            :inherit 'unspecified :foreground 'unspecified
                            :background other)
        (set-face-attribute (intern (format "ediff-odd-diff-%s" buffer)) nil
                            :inherit 'unspecified :foreground 'unspecified
                            :background other))))
  ;; Open ediff window in the current frame
  (setq ediff-window-setup-function #'ediff-setup-windows-plain)
  ;; Set ediff to show diff changes in character-level
  (setq ediff-forward-word-function #'forward-char)
  ;; Split windows horizontally
  (setq ediff-split-window-function #'split-window-horizontally)

  ;; Make ediff compute diffs with git instead of GNU `diff'. Ediff shells out
  ;; to GNU `diff' (Myers only) and parses its "normal" output, so it can't use
  ;; git's other algorithms (e.g. histogram). Compute the diff with git and
  ;; rewrite its unified output into the normal format ediff parses;
  ;; `--no-index' covers every ediff job. The algorithm is selectable below.
  (defcustom mo-ediff-git-diff-algorithm nil
    "Diff algorithm git uses to compute diffs for `ediff'.
A string passed to git's `--diff-algorithm' (e.g. \"histogram\",
\"patience\", \"minimal\", \"myers\"). When nil, the flag is omitted and
git uses its configured `diff.algorithm' default."
    :type '( choice (const :tag "git default (diff.algorithm config)" nil)
             (const "histogram") (const "patience")
             (const "minimal") (const "myers")
             (string :tag "Other"))
    :group 'ediff)

  (defvar mo--ediff-git-diff-program "git"
    "Git executable used to compute diffs for `ediff'.")

  (defun mo--ediff-git-diff-args (options)
    "Build the git diff argument list for `ediff', honoring OPTIONS.
OPTIONS is ediff's diff option string; its whitespace/case flags are
translated to git equivalents. The configured
`mo-ediff-git-diff-algorithm' is appended when non-nil."
    (let (args)
      (dolist (opt (split-string (or options "") nil t))
        (pcase opt
          ((or "-b" "--ignore-space-change") (push "--ignore-space-change" args))
          ((or "-w" "--ignore-all-space") (push "--ignore-all-space" args))
          ((or "-i" "--ignore-case") (push "--ignore-case" args))
          ((or "-B" "--ignore-blank-lines") (push "--ignore-blank-lines" args))))
      (when mo-ediff-git-diff-algorithm
        (push (concat "--diff-algorithm=" mo-ediff-git-diff-algorithm) args))
      (nreverse args)))

  (defun mo--ediff-git-diff-convert (unified-buffer out-buffer)
    "Convert git's unified diff in UNIFIED-BUFFER to normal diff in OUT-BUFFER.
Only the hunk headers and the +/- body lines matter to `ediff'; the
git-specific preamble (\"diff --git\", \"index\", \"--- \"/\"+++ \", mode
and rename lines) is dropped."
    (with-current-buffer unified-buffer
      (goto-char (point-min))
      ;; Skip git's preamble entirely (it includes "--- "/"+++ " lines that
      ;; would otherwise be misread as body lines); convert only from the first
      ;; hunk header onward.
      (let ((pending-deletions nil)
            (seen-hunk nil))
        (while (not (eobp))
          (cond
           ;; Unified hunk header: @@ -ls,lc +rs,rc @@ -> normal command line.
           ((looking-at "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@")
            (setq seen-hunk t)
            (let* ((os (string-to-number (match-string 1)))
                   (oc (if (match-string 2) (string-to-number (match-string 2)) 1))
                   (ns (string-to-number (match-string 3)))
                   (nc (if (match-string 4) (string-to-number (match-string 4)) 1))
                   (orange (if (= oc 1) (number-to-string os)
                             (format "%d,%d" os (+ os oc -1))))
                   (nrange (if (= nc 1) (number-to-string ns)
                             (format "%d,%d" ns (+ ns nc -1)))))
              (setq pending-deletions nil)
              (with-current-buffer out-buffer
                (insert (cond ((= oc 0) (format "%da%s\n" os nrange))
                              ((= nc 0) (format "%sd%d\n" orange ns))
                              (t (format "%sc%s\n" orange nrange)))))))
           ;; Deleted line -> "< ...". Capture the body from the unified buffer
           ;; before switching to OUT-BUFFER, so `point' refers to the source.
           ((and seen-hunk (eq (char-after) ?-))
            (setq pending-deletions t)
            (let ((body (buffer-substring (1+ (point)) (line-end-position))))
              (with-current-buffer out-buffer (insert "< " body "\n"))))
           ;; Added line -> "> ...", separated from any deletions by "---".
           ((and seen-hunk (eq (char-after) ?+))
            (let ((body (buffer-substring (1+ (point)) (line-end-position))))
              (when pending-deletions
                (setq pending-deletions nil)
                (with-current-buffer out-buffer (insert "---\n")))
              (with-current-buffer out-buffer (insert "> " body "\n"))))
           ;; "\ No newline at end of file" marker -> pass through verbatim, as
           ;; GNU diff does. ediff ignores it, but preserving it keeps the
           ;; output byte-faithful to GNU diff and applyable by `patch'.
           ((and seen-hunk (eq (char-after) ?\\))
            (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
              (with-current-buffer out-buffer (insert line "\n")))))
          (forward-line 1)))))

  (defun mo--ediff-git-make-diff2-buffer (orig-fn diff-buffer file1 file2)
    "Fill DIFF-BUFFER with a git diff of FILE1 and FILE2 for `ediff'.
Falls back to ORIG-FN (GNU `diff') when git is unavailable or errors,
preserving ediff's normal behavior. Returns the diff buffer size, matching
the contract of `ediff-make-diff2-buffer' (ediff keys \"files differ\" off
the produced output, not the process exit code)."
    (if (not (executable-find mo--ediff-git-diff-program))
        (funcall orig-fn diff-buffer file1 file2)
      (let ((file1-size (ediff-file-size file1))
            (file2-size (ediff-file-size file2)))
        (cond
         ((not (numberp file1-size))
          (message "Can't find file: %s" (ediff-abbreviate-file-name file1))
          (sit-for 2) 1)
         ((not (numberp file2-size))
          (message "Can't find file: %s" (ediff-abbreviate-file-name file2))
          (sit-for 2) 1)
         (t
          (let ((unified (get-buffer-create " *mo-ediff-git-diff*"))
                (status nil))
            (with-current-buffer unified
              (erase-buffer)
              (setq default-directory "/")
              (setq status
                    (apply #'call-process mo--ediff-git-diff-program nil unified nil
                           (append '( "diff" "--no-index" "--no-color" "-U0")
                                   (mo--ediff-git-diff-args
                                    ediff-actual-diff-options)
                                   (list "--"
                                         (file-name-unquote
                                          (or (file-local-copy file1) file1))
                                         (file-name-unquote
                                          (or (file-local-copy file2) file2)))))))
            ;; git diff --no-index exits 0 (same) or 1 (differ); anything else
            ;; is an error, so fall back to GNU diff rather than show nothing.
            (if (memq status '( 0 1))
                (progn
                  (with-current-buffer diff-buffer (erase-buffer))
                  (mo--ediff-git-diff-convert unified diff-buffer)
                  (message "")
                  (ediff-with-current-buffer diff-buffer (buffer-size)))
              (funcall orig-fn diff-buffer file1 file2))))))))

  (advice-add 'ediff-make-diff2-buffer :around #'mo--ediff-git-make-diff2-buffer))

;; Init ztree for comparing folder content
(use-package ztree
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "z" #'ztree-diff))

;; Init diff-hl for highlighting uncommitted changes
(use-package diff-hl
  :demand t
  :functions ( doom-color doom-blend)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "r" #'mo-diff-hl-set-reference-merge-base-in-project
    "C-r" #'diff-hl-set-reference-rev-in-project
    "s" #'diff-hl-show-hunk)
  ( :definer 'minor-mode
    :keymaps 'diff-hl-mode
    :states '( normal motion)
    "] h" #'diff-hl-next-hunk
    "[ h" #'diff-hl-previous-hunk)
  :hook
  ( magit-pre-refresh . diff-hl-magit-pre-refresh)
  ( magit-post-refresh . diff-hl-magit-post-refresh)
  ( dired-mode . diff-hl-dired-mode-unless-remote)
  ( enable-theme-functions . mo-diff-hl-configure-theme)
  :config
  (defun mo-diff-hl-set-reference-merge-base-in-project (base)
    "Reference the merge base of BASE branch and `HEAD' for the project.
Shows only changes made since branching off BASE, ignoring commits that
landed on BASE afterwards."
    (interactive (list (vc-read-revision "Base branch: ")))
    (unless (and base (not (string-empty-p base)))
      (user-error "No base branch specified"))
    (let ((merge-base (vc-git-mergebase base "HEAD")))
      (unless (and merge-base (not (string-empty-p merge-base)))
        (user-error "Could not find a merge base between %s and HEAD" base))
      (diff-hl-set-reference-rev-in-project merge-base)))

  ;; Highlight the background of changed blocks instead of using indicators
  (defface mo-diff-hl-insert-line '((t))
    "Face for the background of inserted lines.")
  (defface mo-diff-hl-change-line '((t))
    "Face for the background of changed lines.")
  (defface mo-diff-hl-delete-line '((t))
    "Face for the background of the line following deleted lines.")
  (defun mo-diff-hl-highlight-on-line (ovl type _shape)
    "Highlight the line of overlay OVL with a background matching TYPE."
    (save-excursion
      (goto-char (overlay-start ovl))
      (move-overlay ovl (point) (line-beginning-position 2)))
    ;; Use the lowest possible priority, so the highlight doesn't hide any
    ;; other overlay highlighting (e.g. hl-line, region)
    (overlay-put ovl 'priority most-negative-fixnum)
    ;; Tint change types only, leaving dired's unknown and ignored items alone
    (when-let* ((face (pcase type
                        ('insert 'mo-diff-hl-insert-line)
                        ('change 'mo-diff-hl-change-line)
                        ('delete 'mo-diff-hl-delete-line))))
      (overlay-put ovl 'face face)))
  (defun mo-diff-hl-configure-theme (_theme)
    "Set the changed block background colors according to the current theme."
    (pcase-dolist (`( ,face . ,color) '( ( mo-diff-hl-insert-line . vc-added)
                                         ( mo-diff-hl-change-line . vc-modified)
                                         ( mo-diff-hl-delete-line . vc-deleted)))
      (set-face-attribute face nil
                          :background (doom-blend (doom-color color)
                                                  (doom-color 'bg)
                                                  0.07)
                          :extend t)))
  (setq diff-hl-highlight-function #'mo-diff-hl-highlight-on-line)
  (setq diff-hl-highlight-reference-function #'mo-diff-hl-highlight-on-line)

  ;; Update highlights on the fly, without waiting for the buffer to be saved
  (diff-hl-flydiff-mode 1)
  (global-diff-hl-mode))

;; Init git-link for creating URLs for files in web git services
(use-package git-link
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "g"
    "C-l" #'git-link)
  :config
  (setq git-link-use-commit t))

;; Init bug-reference for linking issue references in code
(use-package bug-reference
  :straight nil
  :hook ( prog-mode . bug-reference-prog-mode))

;; Init elisp-mode for editing and running lisp code
(use-package elisp-mode
  :straight nil
  :general
  ( :keymaps '( emacs-lisp-mode-map lisp-interaction-mode-map)
    "C-M-s-e" #'eval-defun
    "C-M-s-s" #'eval-last-sexp)
  :config
  ;; Highlight symbols according to their semantic role
  (setq elisp-fontify-semantically t)
  (advice-add 'eval-last-sexp :around #'mo-evil-correct-last-sexp))

;; Init sly for Common Lisp support
(use-package sly
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "s"
    "s" #'sly
    "C-s" #'sly-quit-lisp
    "c" #'sly-connect
    "C-c" #'sly-disconnect)
  ( :keymaps 'sly-mode-map
    "C-M-s-e" #'sly-eval-defun
    "C-M-s-s" #'sly-eval-last-expression
    "C-M-s-r" #'sly-eval-region
    "C-M-s-b" #'sly-eval-buffer
    "C-M-s-l" #'sly-load-file
    "C-M-s-d" #'sly-compile-defun
    "C-M-s-SPC" #'sly-expand-1)
  ( :keymaps 'sly-mrepl-mode-map
    "C-r" #'consult-history
    "C-M-s-c" #'sly-mrepl-clear-recent-output
    "C-M-s-S-c" #'sly-mrepl-clear-repl
    "C-<return>" #'sly-mrepl-return)
  (mo-quick-menu-definer
    :keymaps 'sly-mode-map
    "C-j" #'sly-edit-definition
    "C-k" #'sly-edit-uses)
  ( :keymaps 'embark-identifier-map
    ;; Bind in sly buffers only
    "K" `( menu-item "" sly-hyperspec-lookup
           :filter ,(lambda (cmd) (when (bound-and-true-p sly-mode) cmd))))
  :custom
  ( inferior-lisp-program "sbcl")
  ( sly-db-focus-debugger t)
  :config
  (advice-add 'sly-eval-last-expression :around #'mo-evil-correct-last-sexp))

;; Init sly-quicklisp for quicklisp support in sly
(use-package sly-quicklisp
  :general
  ( :keymaps 'sly-mode-map
    "C-M-s-q" #'sly-quickload))

;; Init sly-asdf for asdf support in sly
(use-package sly-asdf
  :general
  ( :keymaps 'sly-mode-map
    "C-M-s-a" #'sly-asdf-open-system
    "C-M-s-S-l" #'sly-asdf-load-system
    "C-M-s-t" #'sly-asdf-test-system))

;; Init ielm for lisp REPL
(use-package ielm
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "l"
    "r" #'ielm)
  :config
  ;; Set history file path
  (setq ielm-history-file-name (mo-cache-path "ielm-history.eld")))

;; Init edebug for debugging lisp code
(use-package edebug
  :general
  ( :keymaps 'emacs-lisp-mode-map
    "C-M-s-d" #'edebug-defun
    "C-M-s-S-d" #'edebug-remove-instrumentation
    "C-M-s-i" #'edebug-set-initial-mode
    "C-M-s-t" #'mo-edebug-toggle-trace)
  :config
  (defun mo-edebug-toggle-trace ()
    "Toggle edebug trace setting."
    (interactive)
    (message "edebug-trace: %s "
             (setq edebug-trace (not edebug-trace)))))

;; Init treesit for tree-sitter support in Emacs
(use-package treesit
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "_" #'treesit-explore
    "-" #'treesit-inspect-node-at-point)
  :custom
  ;; Enable tree-sitter modes, remapping their base modes.
  ( treesit-enabled-modes '( bash-ts-mode
                             c-ts-mode
                             c++-ts-mode
                             c-or-c++-ts-mode
                             cmake-ts-mode
                             csharp-ts-mode
                             css-ts-mode
                             dockerfile-ts-mode
                             go-ts-mode
                             go-mod-ts-mode
                             go-work-ts-mode
                             java-ts-mode
                             js-ts-mode
                             json-ts-mode
                             python-ts-mode
                             ruby-ts-mode
                             rust-ts-mode
                             toml-ts-mode
                             tsx-ts-mode
                             typescript-ts-mode
                             yaml-ts-mode))
  ;; Install missing grammars automatically when a tree-sitter mode starts
  ( treesit-auto-install-grammar 'always)
  :config
  (setq treesit-font-lock-level 4))

;; Init lsp mode for lsp support
(use-package lsp-mode
  :after orderless
  :hook
  ( enable-theme-functions . mo-lsp-configure-theme)
  :general
  ;; Set the lsp prefix key
  ( :keymaps 'lsp-mode-map
    "C-c l" '( :keymap lsp-command-map :which-key "lsp"))
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "l" #'lsp
    "C-l" #'lsp-disconnect
    "d" #'lsp-describe-session
    "p" #'lsp-signature-activate
    "n" #'lsp-inlay-hints-mode
    "s" #'lsp-toggle-symbol-highlight
    "r" #'lsp-workspace-restart
    "=" #'lsp-format-region
    "o" #'lsp-clangd-find-other-file)
  ( :keymaps 'embark-identifier-map
    "a" #'lsp-execute-code-action
    "R" #'lsp-rename
    ;; Bind in rust buffers only
    "x" `( menu-item "" lsp-rust-analyzer-open-external-docs
           :filter ,(lambda (cmd) (when (derived-mode-p 'rustic-mode) cmd))))
  ( :keymaps 'mo-quick-menu-map
    :prefix "n"
    "l" #'lsp-org)
  :init
  ;; No completion provider as we use corfu
  (setq lsp-completion-provider :none)
  ;; Set a high read output max value for handling large language server responses
  (setq read-process-output-max (* 10 1024 1024))
  ;; Reduce the max number of files to watch before showing warning
  (setq lsp-file-watch-threshold 500)
  ;; Set a short delay for refreshing state after moving the cursor
  (setq lsp-idle-delay 0.2)
  ;; Enable which-key help on the lsp prefix key
  (setq lsp-keymap-prefix "C-c l")
  ;; Enable for the following modes
  (setq mo-lsp-enable-for-modes '( c-mode
                                   c-ts-mode
                                   c++-mode
                                   c++-ts-mode
                                   objc-mode
                                   swift-mode
                                   haskell-mode
                                   haskell-literate-mode
                                   go-ts-mode
                                   csharp-mode
                                   csharp-ts-mode
                                   java-mode
                                   java-ts-mode
                                   (python-mode (lambda () (require 'lsp-pyright)))
                                   (python-ts-mode (lambda () (require 'lsp-pyright)))
                                   ruby-ts-mode
                                   js-ts-mode
                                   typescript-ts-mode
                                   tsx-ts-mode
                                   julia-mode
                                   groovy-mode
                                   web-mode
                                   js-json-mode
                                   json-ts-mode
                                   yaml-mode
                                   yaml-ts-mode
                                   powershell-mode
                                   dockerfile-mode
                                   dockerfile-ts-mode
                                   nix-mode
                                   terraform-mode
                                   cmake-mode
                                   cmake-ts-mode
                                   sh-mode
                                   bash-ts-mode))

  (defvar-local mo-lsp-disable nil
    "Flag used for disabling automatic lsp mode loading.")
  (defvar-local mo-lsp--enable-handled nil
    "Non-nil if automatic lsp enabling was already handled in this buffer.")
  (defun mo-maybe-enable-lsp ()
    "Enable lsp if the current major mode is in `mo-lsp-enable-for-modes'.
If the matching mode entry carries a setup function, call it before
enabling lsp."
    (unless (or lsp-mode mo-lsp--enable-handled mo-lsp-disable) ; Do not load if lsp is already loaded, handled or disabled
      ;; Killed on major mode change, so the buffer is then reconsidered
      (setq mo-lsp--enable-handled t)
      (unless (bound-and-true-p magit-buffer-file-name) ; Do not load in magit file revision buffers
        (seq-find (lambda (mode-config)
                    (pcase mode-config
                      (`( ,(pred (equal major-mode)) ,func) (funcall func) (lsp-deferred) t)
                      ((pred (equal major-mode)) (lsp-deferred) t)))
                  mo-lsp-enable-for-modes))))

  ;; Kill language server after the last associated buffer was closed
  (setq lsp-keep-workspace-alive nil)
  (setq lsp-session-file (mo-cache-path "lsp-session-v1"))
  (setq lsp-eslint-library-choices-file (mo-cache-path ".lsp-eslint-choices"))
  ;; Increase log size
  (setq lsp-log-max 100000)
  ;; Always ask before executing auto actions
  (setq lsp-auto-execute-action nil)
  ;; Force lsp mode to forget the workspace folders for multi root servers
  ;; so the folders are added on demand
  (advice-add 'lsp :before #'mo-lsp-forget-workspace-folders)
  ;; Flatten imenu results and show their respective types
  (setq lsp-imenu-index-function #'lsp-imenu-create-categorized-index)
  ;; Enable semantic token highlighting
  (setq lsp-semantic-tokens-enable t)
  ;; When completion is triggered inside symbols, prefer to insert than replace
  (setq lsp-completion-default-behaviour :insert)
  ;; Disable lenses
  (setq lsp-lens-enable nil)
  ;; Limit the number of signature doc lines
  (setq lsp-signature-doc-lines 5)
  ;; Set clangd default parameters
  (setq lsp-clients-clangd-args '( "--header-insertion-decorators=0"
                                   "--completion-style=detailed"))
  ;; Use clippy as the default linter
  (setq lsp-rust-analyzer-cargo-watch-command "clippy")
  ;; Set completion style to orderless
  (defun mo-lsp-mode-setup-completion ()
    (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
          '( orderless)))

  ;; Move lsp status from global mode string to modeline
  (defun mo-lsp-mode-move-global-string-to-mode-line (func &rest args)
    "Advice function that moves lsp global string modifications to modeline."
    ;; Make sure global-mode-string is a list
    (unless (listp global-mode-string)
      (setq global-mode-string (list global-mode-string)))

    (setq mo-lsp-mode-mode-line
          (cl-set-difference
           (unwind-protect
               (progn
                 (setq-local global-mode-string (append mo-lsp-mode-mode-line global-mode-string))
                 (apply func args)
                 global-mode-string)
             (kill-local-variable 'global-mode-string))
           global-mode-string
           :test #'equal)))

  (advice-add 'lsp-modeline-code-actions-mode :around
              #'mo-lsp-mode-move-global-string-to-mode-line)
  (advice-add 'lsp-modeline-diagnostics-mode :around
              #'mo-lsp-mode-move-global-string-to-mode-line)
  (advice-add 'lsp-modeline--enable-workspace-status :around
              #'mo-lsp-mode-move-global-string-to-mode-line)
  (advice-add 'lsp-modeline--disable-workspace-status :around
              #'mo-lsp-mode-move-global-string-to-mode-line)
  (advice-add 'lsp-on-progress-modeline :around
              #'mo-lsp-mode-move-global-string-to-mode-line)
  :hook
  ;; Postpone lsp load for after dir local vars are read
  ;; Do not load lsp if dir local vars are not enabled (e.g. on preview)
  ( hack-local-variables . mo-lsp-enable-when-local-vars-enabled)

  ;; Setup completion to use orderless
  ( lsp-completion-mode . mo-lsp-mode-setup-completion)
  ;; Temporarily disable the breadcrumb headerline when the buffer is in vdiff-mode.
  ( vdiff-mode . mo-lsp-disable-breadcrumb-on-vdiff)
  :config
  (defun mo-lsp-disable-breadcrumb-on-vdiff ()
    "Disable lsp breadcrumb when using vdiff."
    (when (and lsp-mode lsp-headerline-breadcrumb-enable)
      (if vdiff-mode
          (lsp-headerline-breadcrumb-mode -1)
        (lsp-headerline-breadcrumb-mode))))
  (defun mo-lsp-enable-when-local-vars-enabled ()
    "Enable lsp mode if local variables are enabled."
    (when enable-dir-local-variables
      (mo-maybe-enable-lsp)))
  (defun mo-lsp-forget-workspace-folders (&rest _args)
    "Force lsp mode to forget the workspace folders for multi root servers."
    (eval '(setf (lsp-session-server-id->folders (lsp-session)) (ht))))
  (defun mo-lsp-configure-theme (_theme)
    "Set lsp-mode theme configuration."
    ;; Distinguish between var reads and writes by underlining lsp write highlights
    (set-face-attribute 'lsp-face-highlight-write nil :underline t))
  ;; As embark actions, these prompt for an action or a new name, not the target
  (mo-embark-ignore-target 'lsp-execute-code-action 'lsp-rename)
  :commands lsp-deferred)

;; Init lsp-ui for an interactive lsp interface
(use-package lsp-ui
  :after lsp-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "C-i" #'lsp-ui-imenu
    "S-<f1>" #'lsp-ui-doc-focus-frame)
  ( :keymaps 'embark-identifier-map
    "g" #'lsp-ui-doc-glance)
  :hook
  ( enable-theme-functions . mo-lsp-ui-configure-theme)
  :config
  (defun mo-lsp-ui-configure-theme (_theme)
    "Set lsp-ui theme configuration."
    ;; Blend the buffer background toward blue so the peek stands out; the list
    ;; column is a touch deeper and the selection stronger still.
    (let ((bg (face-background 'default nil t)))
      (set-face-attribute 'lsp-ui-peek-peek nil :background (doom-blend "#5b8cff" bg 0.11))
      (set-face-attribute 'lsp-ui-peek-list nil :background (doom-blend "#5b8cff" bg 0.17))
      (set-face-attribute 'lsp-ui-peek-selection nil :background (doom-blend "#5b8cff" bg 0.30))))
  ;; Do not show documentation automatically
  (setq lsp-ui-doc-position 'at-point)
  (setq lsp-ui-doc-show-with-mouse nil)
  (setq lsp-ui-doc-max-height 60)
  (setq lsp-ui-peek-peek-height 40)
  (setq lsp-ui-peek-fontify 'always)
  (setq lsp-ui-peek-always-show t)
  ;; Show code actions in sideline
  (setq lsp-ui-sideline-show-code-actions t)
  ;; Show only symbols in headerline breadcrumb
  (setq lsp-headerline-breadcrumb-segments '(symbols)))

;; Init lsp-treemacs for an interactive lsp tree-like interface
(use-package lsp-treemacs
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "i" #'lsp-treemacs-symbols)
  :config
  (setf (alist-get 'side lsp-treemacs-symbols-position-params) 'right))

;; Init dape for interactive debugging
(use-package dape
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "d"
    "d" #'dape
    "c" #'dape-continue
    "n" #'dape-next
    "i" #'dape-step-in
    "o" #'dape-step-out
    "t" #'dape-select-thread
    "b b" #'dape-breakpoint-toggle
    "b e" #'dape-breakpoint-expression
    "b t" #'dape-breakpoint-log
    "b l" #'dape-breakpoint-load
    "b s" #'dape-breakpoint-save
    "b r" #'dape-breakpoint-remove-all
    "s" #'mo-dape-select-stack-ordered
    "SPC" #'dape-stack-select-down
    "RET" #'dape-stack-select-up
    "e" #'dape-evaluate-expression
    "r" #'dape-repl
    "C-r" #'dape-restart
    "m" #'dape-read-memory
    "p" #'dape-pause
    "k" #'dape-kill
    "w" #'dape-watch-dwim
    "q" #'dape-quit
    "C-q" #'dape-disconnect-quit
    ";" #'dape-info)
  ( :keymaps 'dape-info-parent-mode-map
    "<backtab>" #'dape--info-buffer-tab)
  ( :keymaps 'dape-repl-mode-map
    "C-<return>" #'newline)
  ( :keymaps 'override
    "<f2>" #'dape-next
    "<f3>" #'dape-step-in
    "<f4>" #'dape-step-out
    "<f5>" #'dape-continue
    "M-<f5>" #'dape-pause
    "M-<f2>" #'dape-breakpoint-toggle)
  :hook
  ;; Kill compile buffer on build success
  ( dape-compile-compile . kill-buffer)
  ;; Save buffers on startup, useful for interpreted languages
  ( dape-on-start . mo-dape--save-on-start)

  :custom
  ( dape-adapter-dir (mo-cache-path "debug-adapters"))
  ( dape-buffer-window-arrangement 'right)
  ( dape-info-variable-table-row-config
    `( (name . 0) (value . 0) (type . 0)))
  ( dape-request-timeout 60)
  ( dape-stack-trace-levels 1000) ; Retrieve all stack frames
  ( dape-default-breakpoints-file (mo-cache-path "dape-breakpoints"))

  :config
  (defun dape-read-pid ()
    "Read pid of active processes if possible."
    (if-let* ((pids (list-system-processes)))
        (let ((collection
               (mapcar (lambda (pid)
                         (let ((args (alist-get 'args (process-attributes pid))))
                           (cons (concat
                                  (format "%d" pid)
                                  (when args
                                    (format ": %s" args)))
                                 pid)))
                       pids)))
          (alist-get (completing-read "Pid: " collection)
                     collection nil nil 'equal))
      (read-number "Pid: ")))

  (defun mo-dape-select-stack-ordered ()
    "Dape select stack with stack ordering according to execution."
    (interactive)
    (let ((vertico-sort-function nil))
      (call-interactively #'dape-select-stack)))

  (defun mo-dape--save-on-start ()
    "Save dape buffers."
    (save-some-buffers t t))

  (dape-breakpoint-load)
  (add-hook 'kill-emacs-hook #'dape-breakpoint-save))

;; Init dap-mode for interactive debugging
(use-package dap-mode
  :custom
  ( dap-breakpoints-file (mo-cache-path ".dap-breakpoints")))

;; Init flycheck for on-the-fly syntax checking
(use-package flycheck
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "]" #'flycheck-next-error
    "[" #'flycheck-previous-error)
  ( :keymaps 'mo-quick-menu-map
    :prefix "l"
    "f" #'mo-flycheck-load-path-inherit-toggle)
  :init
  (global-flycheck-mode)
  :config
  (defun mo-flycheck-load-path-inherit-toggle ()
    "Toggle flycheck load path inherit setting."
    (interactive)
    (setq flycheck-emacs-lisp-load-path
          (if flycheck-emacs-lisp-load-path nil 'inherit))
    (message "Load path: %s" flycheck-emacs-lisp-load-path))
  ;; Update diagnostics on switching to buffer
  (add-to-list 'flycheck-check-syntax-automatically 'idle-buffer-switch))

;; Init consult-lsp for additional interacitve lsp commands
(use-package consult-lsp
  :after ( lsp-mode consult)
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "C-e" #'consult-lsp-diagnostics
    ";" #'consult-lsp-file-symbols
    "." #'mo-consult-lsp-project-symbols
    "," #'mo-consult-lsp-symbols-unsorted)
  :config

  (defun mo-consult-lsp-symbols-unsorted ()
    "Query workspace symbols, disabling vertico sorting."
    (interactive)
    (let ((vertico-sort-function nil))
      (call-interactively #'consult-lsp-symbols)))

  (defun mo-consult-lsp-project-symbols (arg)
    "Query project symbols. When ARG is set through prefix, query all workspaces."
    (interactive "P")
    (let* ((initial "")
           (all-workspaces? arg)
           (ws (or (and all-workspaces? (-uniq
                                         (-flatten
                                          (ht-values
                                           (lsp-session-folder->servers
                                            (lsp-session))))))
                   (lsp-workspaces)
                   (lsp-get (lsp-session-folder->servers (lsp-session))
                            (lsp-workspace-root default-directory)))))
      (unless ws
        (user-error "There is no active workspace!"))
      (consult--read
       (thread-first
         (consult--async-sink)
         (consult--async-refresh-immediate)
         (consult--async-map consult-lsp-symbols-transformer-function)
         (consult--async-filter #'mo-consult-lsp-project-symbol-filter)
         (consult-lsp--symbols--make-async-source ws)
         (consult--async-throttle)
         (consult--async-split))
       :prompt "LSP Symbols "
       :annotate (funcall consult-lsp-symbols-annotate-builder-function)
       :require-match t
       :history t
       :add-history (consult--async-split-thingatpt 'symbol)
       :initial (consult--async-split-initial initial)
       :category 'consult-lsp-symbols
       :lookup #'consult--lookup-candidate
       :group (consult--type-group consult-lsp-symbols-narrow)
       :narrow (consult--type-narrow consult-lsp-symbols-narrow)
       :state (consult-lsp--symbols--state))))

  (defun mo-consult-lsp-project-symbol-filter (symbol-info)
    "Filter SYMBOL-INFO that is only part of the current project."
    (let ((file (lsp--uri-to-path
                 (lsp:location-uri
                  (lsp:symbol-information-location symbol-info))))
          (project-dir (project-root (project-current t))))
      (file-in-directory-p file project-dir)))

  ;; Manual preview key for symbols results
  (consult-customize consult-lsp-symbols :preview-key "M-."))

;; Init compile for compiling from Emacs
(use-package compile
  :after term
  :straight nil
  :config
  (setq compilation-scroll-output t)
  (setq compilation-environment '("TERM=xterm-256color")))

;; Init fancy-compilation for terminal-like compilation output
(use-package fancy-compilation
  :commands fancy-compilation-mode
  :custom
  ( fancy-compilation-override-colors nil)
  ( fancy-compilation-term "")
  :init
  (with-eval-after-load 'compile
    (fancy-compilation-mode)))

;; Init rmsbolt for a compiler explorer in Emacs
(use-package rmsbolt
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "b" #'rmsbolt))

;; Init highlight-quoted for highlighting Emacs Lisp quoted symbols
(use-package highlight-quoted
  :hook ( emacs-lisp-mode . highlight-quoted-mode))

;; Init cc-mode for C/C++/Obj-C support
(use-package cc-mode
  :straight nil
  :general
  ( :keymaps 'c-mode-base-map
    "C-M-s-S-a" #'c-beginning-of-defun
    "C-M-s-S-e" #'c-end-of-defun
    "C-M-s-n" #'c-forward-conditional
    "C-M-s-p" #'c-backward-conditional
    "C-M-s-u" #'c-up-conditional
    "C-M-s-z" #'c-display-defun-name
    "C-M-s-a" #'c-beginning-of-statement
    "C-M-s-e" #'c-end-of-statement)
  :config
  ;; Associate objc-mode with Objective C files
  (add-to-list 'auto-mode-alist '( "\\.mm\\'" . objc-mode))
  ;; Set the default style
  (setf (alist-get 'other c-default-style) "stroustrup"))

;; Init c-ts-mode for C support using tree-sitter
(use-package c-ts-mode
  :straight nil
  :general
  ( :keymaps 'c-ts-mode-map
    "C-M-s-S-a" #'treesit-beginning-of-defun
    "C-M-s-S-e" #'treesit-end-of-defun)
  :config
  (setq c-ts-mode-indent-style 'bsd)
  (setq c-ts-indent-offset 4))

;; Init c++-ts-mode for C++ support using tree-sitter
(use-package c++-ts-mode
  :straight nil
  :general
  ( :keymaps 'c++-ts-mode-map
    "C-M-s-S-a" #'treesit-beginning-of-defun
    "C-M-s-S-e" #'treesit-end-of-defun))

;; Init google-c-style for Google's C/C++ style
(use-package google-c-style
  :defines google-c-style
  :config
  (c-add-style "Google" google-c-style))

;; Init yasnippets for adding code snippet templates
(use-package yasnippet
  :demand t
  :functions yas-global-mode
  :general
  ( :keymaps 'yas-keymap
    [tab] nil
    "TAB" nil
    [shift tab] nil
    [backtab] nil
    "M-n" (yas-filtered-definition #'yas-next-field)
    "M-p" (yas-filtered-definition #'yas-prev-field))
  :config
  (yas-global-mode 1))

;; Init yasnippet-snippets for common code templates
(use-package yasnippet-snippets)

;; Init consult-yasnippet for selecting snippets with preview
(use-package consult-yasnippet
  :general
  ( :keymaps 'override
    "C-+" #'consult-yasnippet))

;; Init rust-mode for Rust support
(use-package rust-mode
  :defines rust-mode-treesitter-derive
  :init
  (setq rust-mode-treesitter-derive t))

;; Init rustic for extended Rust support
(use-package rustic
  :after rust-mode
  :general
  ( :keymaps 'rustic-mode-map
    "C-M-s-;" #'rustic-docstring-dwim
    "C-M-s-b" #'rustic-cargo-build
    "C-M-s-t" #'rustic-cargo-test
    "C-M-s-S-t" #'rustic-cargo-current-test
    "C-M-s-o" #'rustic-cargo-outdated
    "C-M-s-c" #'rustic-open-dependency-file
    "C-M-s-S-f" #'rustic-cargo-clippy-fix
    "C-M-s-f" #'rustic-cargo-clippy
    "C-M-s-a" #'rustic-cargo-add
    "C-M-s-S-a" #'rustic-beginning-of-defun
    "C-M-s-S-e" #'rustic-end-of-defun
    "C-M-s-m" #'rustic-cargo-bench
    "C-M-s-x" #'rustic-cargo-clean
    "C-M-s-h" #'rustic-cargo-doc
    "C-M-s-i" #'rustic-cargo-init
    "C-M-s-n" #'rustic-cargo-new
    "C-M-s-e" #'rustic-cargo-expand
    "C-M-s-S-r" #'rustic-cargo-rm
    "C-M-s-u" #'rustic-cargo-upgrade
    "C-M-s-d" #'rust-dbg-wrap-or-unwrap
    "C-M-s-p" #'rustic-popup)
  (mo-quick-menu-definer
    :keymaps 'rustic-mode-map
    "c RET" #'rustic-cargo-run
    "c c" #'rustic-recompile
    "c C" #'rustic-compile)
  :config
  ;; Add mode to markdown code block highlighting (needed for docs)
  (add-to-list 'markdown-code-lang-modes '( "rust" . rustic-mode))
  (setq rustic-compile-directory-method #'rustic-buffer-workspace))

;; Init swift-mode for Swift support
(use-package swift-mode)

;; Init lsp-sourcekit for SourceKit language server
(use-package lsp-sourcekit
  :after lsp-mode
  :custom
  ( lsp-sourcekit-executable
    (string-trim
     (if (eq system-type 'darwin)
         (shell-command-to-string "xcrun --find sourcekit-lsp")
       "sourcekit-lsp"))))

;; Init haskell-mode for Haskell support
(use-package haskell-mode)

;; Init lsp-haskell for Haskell language server
(use-package lsp-haskell)

;; Init go-ts-mode for Go support using tree-sitter
(use-package go-ts-mode
  :straight nil
  :general
  ( :keymaps 'go-ts-mode-map
    "C-M-s-t" #'go-ts-mode-test-function-at-point
    "C-M-s-S-t" #'go-ts-mode-test-this-file
    "C-M-s-p" #'go-ts-mode-test-this-package))

;; Init csproj-mode for editing C# project files
(use-package csproj-mode)

;; Init lsp-java for Eclipse JDT language server
(use-package lsp-java
  :defer t
  :custom
  ( lsp-java-workspace-dir (mo-cache-path "workspace")))

;; Init python for Python support
(use-package python
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "r" #'run-python)
  :config
  (setq python-indent-guess-indent-offset-verbose nil)
  (setq python-shell-interpreter "ipython")
  (setq python-shell-interpreter-args "--simple-prompt -i")
  ;; Run a shared dedicated shell per project
  (setq python-shell-dedicated 'project))

;; Init lsp-pyright for pyright python language server
(use-package lsp-pyright)

;; Init pip-requirements for editing pip requirements files
(use-package pip-requirements)

;; Init pyvenv for activating python virtual environments
(use-package pyvenv)

;; Init pipenv for supporting pipenv projects and commands
(use-package pipenv
  :hook ( python-mode . pipenv-mode)
  :custom
  ;; We don't use projectile
  ( pipenv-with-projectile nil))

;; Init typescript-ts-mode for typescript support
(use-package typescript-ts-mode
  :straight nil
  :mode "\\.ts\\'")

;; Init julia-mode for Julia support
(use-package julia-mode)

;; Init lsp-julia for Julia language server
(use-package lsp-julia)

;; Init groovy-mode for Groovy support
(use-package groovy-mode)

;; Init jenkinsfile-mode for editing Jenkins files
(use-package jenkinsfile-mode)

;; Init web-mode for enhanced web files editing
(use-package web-mode
  :mode "\\.html?\\'" "\\.tsx\\'")

;; Init yaml-mode for enhanced YAML editing
(use-package yaml-mode)

;; Init powershell for editing PowerShell files
(use-package powershell)

;; Init dockerfile-mode for editing docker files
(use-package dockerfile-mode
  :mode "Dockerfile\\'")

;; Init docker for managing docker from Emacs
(use-package docker
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "d" #'docker))

;; Init nix-mode for editing nix files
(use-package nix-mode
  :mode "\\.nix\\'")

;; Init terraform-mode for editing terraform files
(use-package terraform-mode)

;; Init protobuf-mode for editing protobuf files
(use-package protobuf-mode)

;; Init csv-mode for editing CSV files
(use-package csv-mode)

;; Init sql-indent for indenting SQL statements
(use-package sql-indent)

;; Init markdown-mode for enhanced markdown editing
(use-package markdown-mode)

;; Init markdown-ts-mode for tree-sitter based markdown editing
(use-package markdown-ts-mode
  :straight nil
  :commands markdown-ts-mode
  :init
  ;; Open markdown files in the tree-sitter mode (not yet registered for
  ;; `treesit-enabled-modes')
  (add-to-list 'major-mode-remap-alist '( markdown-mode . markdown-ts-mode)))

;; Init cmake-mode for editing CMake files
(use-package cmake-mode)

;; Init bazel for editing Bazel related files
(use-package bazel
  :functions bazel-find-project
  :config
  (remove-hook 'project-find-functions #'bazel-find-project))

;; Init gn-mode for editing GN build files
(use-package gn-mode
  :straight ( gn-mode :type git :host nil :repo "https://gn.googlesource.com/gn"
              :local-repo "gn" :files ( "misc/emacs/gn-mode.el")))

;; Init just-mode for editing just files
(use-package just-mode)

;; Init restclient for sending rest requests from emacs
(use-package restclient)

;; Init logview for better viewing log files
(use-package logview
  :general
  ( :keymaps 'logview-mode-map
    "C-M-s-n" #'logview-add-include-name-filter
    "C-M-s-S-n" #'logview-add-exclude-name-filter
    "C-M-s-m" #'logview-add-include-message-filter
    "C-M-s-S-m" #'logview-add-exclude-message-filter
    "C-M-s-t" #'logview-add-include-thread-filter
    "C-M-s-S-t" #'logview-add-exclude-thread-filter
    "C-M-s-f" #'logview-edit-filters
    "C-M-s-r" #'logview-reset-all-filters
    "C-M-s-j" #'logview-next-timestamp-gap
    "C-M-s-k" #'logview-previous-timestamp-gap
    "C-M-s-l C-M-s-d" #'logview-show-errors-warnings-information-and-debug
    "C-M-s-l C-M-s-e" #'logview-show-only-errors
    "C-M-s-l C-M-s-i" #'logview-show-errors-warnings-and-information
    "C-M-s-l C-M-s-l" #'logview-show-all-levels
    "C-M-s-l C-M-s-w" #'logview-show-errors-and-warnings)
  :config
  (setq logview-views-file (mo-cache-path "logview.views"))
  (setq logview-cache-filename (mo-cache-path "logview-cache.extmap")))

;; Init syslog-mode for viewing syslog and strace files
(use-package syslog-mode)

;; Init journalctl-mode for viewing journalctl output
(use-package journalctl-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "j" #'journalctl)
  ( :keymaps 'journalctl-mode-map
    "C-M-s-m" #'journalctl
    "C-M-s-n" #'journalctl-next-chunk
    "C-M-s-p" #'journalctl-previous-chunk
    "C-M-s-q" #'journalctl-quit))

;; Init edit-indirect for editing regions in separate buffers
(use-package edit-indirect)

;; Init apheleia for code formatting
(use-package apheleia
  :demand t
  :commands apheleia-global-mode
  :defines apheleia-mode-alist
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "f" #'apheleia-mode
    "C-f" #'apheleia-format-buffer)
  :config
  (add-to-list 'apheleia-mode-alist '(lisp-data-mode . lisp-indent))
  (apheleia-global-mode))

;; Init dtrt-indent for auto indentation detection
(use-package dtrt-indent
  :hook
  ( prog-mode . dtrt-indent-mode)
  :custom
  ( dtrt-indent-verbosity 0))

;; Init indent-bars for showing indentation guides
(use-package indent-bars
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "|" #'indent-bars-mode))

;; Init display-fill-column-indicator for displaying fill column indicator
(use-package display-fill-column-indicator
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "\\" #'display-fill-column-indicator-mode))

;; Init editorconfig for applying EditorConfig settings
(use-package editorconfig
  :straight nil
  :config
  (editorconfig-mode 1))

;; Init so-long for mitigating performance issues in files with long lines
(use-package so-long
  :straight nil
  :config
  (global-so-long-mode))

;; Init url for url related functionality
(use-package url
  :straight nil
  :config
  ;; Set url configuration directory
  (setq url-configuration-directory (mo-cache-path "url")))

;; Init browse-url for configuring default openers for URLs
(use-package browse-url
  :straight nil
  :custom
  ( browse-url-handlers '( ( "hyperspec/body" . eww)
	                       ( "." . browse-url-default-browser))))

;; Init request for a HTTP function library in lisp
(use-package request
  :custom
  ( request-storage-directory (mo-cache-path "request")))

;; Init websocket for a websocket function library in lisp
(use-package websocket)

;; Init web-server for web server functionality in lisp
(use-package web-server)

;; Init warnings for displaying Emacs warnings and errors
(use-package warnings
  :straight nil
  :config
  (setq warning-minimum-level :error))

;; Init which-key for interactively displaying key bindings
(use-package which-key
  :straight nil
  :config
  (setq which-key-idle-delay 0.5)
  (setq which-key-add-column-padding 8)
  (setq which-key-use-C-h-commands nil)
  (which-key-mode))

;; Init help for built-in help system
(use-package help
  :straight nil
  :general
  ;; Unbind global help menu shortcut binding
  ( :keymaps 'global
    "<f1>" nil)
  ( :keymaps 'override
    "<f1>" #'mo-toggle-messages-buffer)
  :config
  (defun mo-toggle-messages-buffer ()
    "Toggle *Messages* buffer."
    (interactive)
    (let ((window (get-buffer-window "*Messages*")))
      (if window
          (quit-window nil window)
        (view-echo-area-messages))))
  ;; Always select help windows
  (setq help-window-select t)
  ;; Prevent binding help text from changing echo area height
  (set-face-attribute 'help-key-binding nil
                      :weight 'bold
                      :foreground 'unspecified
                      :background 'unspecified
                      :box 'unspecified
                      :inherit 'unspecified))

;; Init info for browsing documentation
(use-package info
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "i" #'info))

;; Init help-fns for help functions
(use-package help-fns
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "C-f" #'describe-face
    "s" #'describe-syntax
    "C-c" #'describe-char
    "C-b" #'describe-bindings)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "m" #'describe-mode))

;; Init helpful for better lisp help
(use-package helpful
  :general
  ( "C-h f" #'helpful-callable)
  ( "C-h v" #'helpful-variable)
  ( "C-h k" #'helpful-key)
  ( "C-h F" #'helpful-function)
  ( "C-h C" #'helpful-command)
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "f" #'helpful-callable
    "c" #'helpful-command
    "v" #'helpful-variable
    "k" #'helpful-key
    ;; Bind <escape> too, as escape events decoded on ttys skip the ESC translation
    "ESC" #'helpful-kill-buffers
    "<escape>" #'helpful-kill-buffers)
  :custom
  ( helpful-max-buffers 2))

;; Init eldoc for viewing documentation in echo area
(use-package eldoc
  :straight nil
  :config
  (setq eldoc-idle-delay 0.2))

;; Init eldoc-box for showing eldoc strings in a childframe
(use-package eldoc-box
  :general
  ( "C-=" #'eldoc-box-help-at-point))

;; Init devdocs for viewing online dev documentation
(use-package devdocs
  :general
  ( :keymaps 'embark-identifier-map
    "k" #'devdocs-lookup)
  :init
  ;; When run as an embark action, keep the target as editable initial input
  (mo-embark-edit-target 'devdocs-lookup)
  :config
  (setq devdocs-data-dir (mo-cache-path "devdocs")))

;; Init man for viewing man pages
(use-package man
  :straight nil
  :config
  ;; Read man pages on the remote host when in a remote directory
  (setq Man-support-remote-systems t))

;; Init re-builder for interactive regexp building
(use-package re-builder
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "x" #'re-builder)
  :config
  (setq reb-re-syntax 'string))

;; Init ffap for find-file-at-point
(use-package ffap
  :straight nil
  :config
  (setq ffap-machine-p-known 'reject))

;; Init engine-mode for querying search engines
(use-package engine-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "g" #'engine/search-google)
  :config
  (defengine google
    "https://www.google.com/search?q=%s"))

;; Init gptel for LLM support in Emacs
(use-package gptel
  :general
  ;; Bind TAB too, as tty frames send the tab key as a plain TAB character
  ( :keymaps 'mo-quick-menu-map
    "<tab>" #'gptel
    "TAB" #'gptel)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "<tab>" #'gptel-add
    "TAB" #'gptel-add)
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "<tab>" #'gptel-add-file
    "TAB" #'gptel-add-file)
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "<tab>" #'gptel-context-remove-all
    "TAB" #'gptel-context-remove-all)
  ( :keymaps 'gptel-mode-map
    "C-<return>" #'gptel-send
    "C-S-<return>" #'gptel-abort)
  ( :keymaps 'gptel-context-buffer-mode-map
    :states 'normal
    "RET" #'gptel-context-visit
    "C-M-s-c" #'gptel-context-confirm
    "C-M-s-k" #'gptel-context-quit
    "C-M-s-d" #'gptel-context-flag-deletion
    "C-M-s-n" #'gptel-context-next
    "C-M-s-p" #'gptel-context-previous)
  :hook
  ( gptel-mode . (lambda () (whitespace-mode -1)))
  :custom
  ( gptel-default-mode 'org-mode)
  ( gptel-response-prefix-alist '( ( markdown-mode . "AI:\n")
                                   ( org-mode . "AI:\n")
                                   ( text-mode . "AI:\n")))
  :config
  (setcdr (assoc 'default gptel-directives)
          "You are a large language model living in Emacs and a helpful assistant. \
Your output is viewed in an org mode buffer. \
Make sure to output code in src blocks.")
  (setq gptel--system-message (alist-get 'default gptel-directives))
  (add-to-list 'gptel-directives
               '( reviewer . "You are a large language model and a careful programmer. \
Your purpose is to help review and improve code. \
You live in Emacs and your output is viewed in an org mode buffer. \
Provide code changes as GNU diff format, followed by brief explanations for each change.")
               t)
  (add-hook 'gptel-post-response-functions #'gptel-end-of-response))

;; Init gptel-agent for tool use with gptel
(use-package gptel-agent
  :after gptel
  :functions gptel-agent-update
  :config
  (gptel-agent-update))

;; Init copilot for copilot support in Emacs
(use-package copilot
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "C-p" #'copilot-mode)
  ( :keymaps 'copilot-completion-map
    "M-<return>" #'copilot-accept-completion
    "C-p" #'copilot-previous-completion
    "C-n" #'copilot-next-completion)
  :custom
  ( copilot-max-char -1)
  ( copilot-indent-offset-warning-disable t))

;; Init rainbow-delimiters for highlighting parens by their depth
(use-package rainbow-delimiters
  :hook
  ( prog-mode . rainbow-delimiters-mode)
  ( sly-mrepl . rainbow-delimiters-mode))

;; Init paren for showing matching parentheses
(use-package paren
  :straight nil
  :hook
  ( enable-theme-functions . mo-paren-configure-theme)
  :config
  (defun mo-paren-configure-theme (_theme)
    "Set the offscreen context child frame border color."
    (set-face-background 'child-frame-border
                         (face-attribute 'default :foreground nil t)))
  ;; Show matching parentheses
  (setq show-paren-delay 0)
  ;; Show the context of an offscreen opening paren in a child frame
  (setq show-paren-context-when-offscreen 'child-frame)
  (show-paren-mode 1))

;; Init elec-pair for auto insertion of matching parentheses in code
(use-package elec-pair
  :straight nil
  :hook
  ( prog-mode . electric-pair-local-mode)
  ( lisp-data-mode . mo-electric-pair-disable-local)
  :config
  (defun mo-electric-pair-disable-local ()
    "Disable electric pair local mode."
    (electric-pair-local-mode -1)))

;; Init rainbow-mode for highlighting color strings
(use-package rainbow-mode
  :hook
  ( prog-mode . rainbow-mode))

;; Init auto-highlight-symbol for auto highlighting symbols in code.
;; This can be used when no LSP based highlighting is available.
(use-package auto-highlight-symbol
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "C-h" #'auto-highlight-symbol-mode)
  :custom-face
  ( ahs-face ( ( nil ( :inherit 'highlight))))
  ( ahs-face-unfocused ( ( nil ( :inherit 'highlight))))
  ( ahs-plugin-default-face ( ( nil ( :inherit 'highlight))))
  ( ahs-plugin-default-face-unfocused ( ( nil ( :inherit 'highlight))))
  :config
  (setq ahs-idle-interval 0.2))

;; Init highlight-numbers for highlighting numbers in code
(use-package highlight-numbers
  :hook ( prog-mode . highlight-numbers-mode))

;; Init vi-tilde-fringe for marking empty lines on the margin column
(use-package vi-tilde-fringe
  :hook
  ( prog-mode . vi-tilde-fringe-mode))

;; Init evil-nerd-commenter for comment editing
(use-package evil-nerd-commenter
  :after evil
  :general
  ( :states '( normal visual) "gc" #'evilnc-comment-operator))

;; Init string-inflection for changing style of word at point
(use-package string-inflection
  :general
  ( :states 'normal
    "z SPC" #'string-inflection-cycle))

;; Init hl-todo for highlighting specific keywords (e.g. TODO)
(use-package hl-todo
  :demand t
  :commands global-hl-todo-mode
  :config
  (global-hl-todo-mode))

;; Init posframe for child frame support
(use-package posframe
  :commands posframe-delete-all
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "p" #'posframe-delete-all)
  :hook
  ( enable-theme-functions . mo-posframe-configure-theme)
  :config
  (defun mo-posframe-configure-theme (_theme)
    "Delete all child frames on theme change."
    (posframe-delete-all)))

;; Init ace-window for fast window selection
(use-package ace-window
  :general
  ( :keymaps 'override
    "M-o" #'ace-window
    "C-M-o" #'mo-ace-window-with-action
    "C-M-S-o" #'mo-ace-selected-window-prefix)
  :hook
  ( enable-theme-functions . mo-ace-window-configure-theme)
  :config
  (defun mo-ace-window-configure-theme (_theme)
    "Set ace-window theme configuration."
    (set-face-attribute 'aw-leading-char-face nil :height 2.0))

  (defun mo-ace-window-with-action ()
    "Select window with dispatch action."
    (interactive)
    (let ((aw-dispatch-always t))
      (call-interactively #'ace-window)))

  (defun mo-ace-selected-window-prefix ()
    "Display the buffer of the next command in the selected window."
    (interactive)
    (let ((other-window-lambda
           (lambda (window)
             (display-buffer-override-next-command
              (lambda (buffer alist)
                (cons window 'reuse))
              nil "[selected-window]")
             (message "Display next command buffer in the selected window..."))))
      (aw-select " Ace - Other Window Prefix" other-window-lambda)))

  ;; Limit window selection to frames on the current terminal
  (defun mo--aw-on-other-terminal-p (window)
    "Return t if WINDOW is on a different terminal than the selected frame."
    (not (eq (frame-terminal (window-frame window)) (frame-terminal))))
  (advice-add #'aw-ignored-p :before-until #'mo--aw-on-other-terminal-p)

  (setq aw-keys '( ?a ?s ?d ?f ?g ?h ?j ?k ?l))
  ;; Posframe is supported on both graphical and tty frames
  (ace-window-posframe-mode))

;; Init shr for rendering html content
(use-package shr
  :straight nil
  :config
  ;; Reflow text with the window size instead of hard filling it
  (setq shr-fill-text nil))

;; Init eww for browsing the web using Emacs
(use-package eww
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "w" #'mo-eww-new-buffer)
  :config
  (defun mo-eww-new-buffer ()
    "Open URL in a new buffer."
    (interactive)
    (let ((current-prefix-arg '( 4)))
      (call-interactively #'eww)))

  (setq eww-search-prefix "https://www.google.com/search?q=")
  ;; Rename eww buffers after the page title
  (setq eww-auto-rename-buffer 'title))

;; Init erc for accessing IRC through Emacs
(use-package erc
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "i" #'erc)
  :custom
  ( erc-server "irc.libera.chat")
  ( erc-port 6667)
  ;; Hide other users' state change messages
  ( erc-hide-list '("JOIN" "PART" "QUIT" "NICK")))

;; Init newsticker for reading news feeds
(use-package newsticker
  :straight nil
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "n" #'mo-newsticker-show-news-in-tab)
  ( :keymaps 'newsticker-treeview-mode-map
    "q" #'mo-newsticker-quit-and-close-tab)
  ( :keymaps 'newsticker-treeview-mode-map
    :states 'normal
    "q" #'mo-newsticker-quit-and-close-tab)
  :hook
  ;; With shr hard filling disabled, reflow the rendered item text
  ( newsticker-treeview-item-mode . visual-line-mode)
  :config
  (setq newsticker-dir (mo-cache-path "newsticker"))
  (setq newsticker-treeview-listwindow-height 30)

  (defvar mo-newsticker-tab-name "Newsticker"
    "Newsticker tab name")

  (defun mo-newsticker-show-news-in-tab ()
    "Open newsticker in a new tab named 'Newsticker'."
    (interactive)
    (tab-bar-new-tab)
    (tab-bar-rename-tab mo-newsticker-tab-name)
    (newsticker-treeview))

  (defun mo-newsticker-quit-and-close-tab ()
    "Quit newsticker and close the tab if it's named 'Newsticker'."
    (interactive)
    (newsticker-treeview-quit)
    (when (string= (alist-get 'name (tab-bar--current-tab)) mo-newsticker-tab-name)
      (tab-bar-close-tab))))

;; Init nethack for NetHack in Emacs
(use-package nethack
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-n" #'mo-nethack-in-tab)
  ( :keymaps 'nethack-menu-mode-map
    :states 'normal
    "RET" #'nethack-menu-submit)
  :hook
  ( ( nethack-map-mode nethack-message-mode nethack-status-mode nethack-menu-mode)
    . mo-nethack-black-background)
  :config
  (defvar mo-nethack-tab-name "NetHack"
    "Name of the tab hosting the NetHack game.")
  (defun mo-nethack-in-tab ()
    "Run NetHack in its own tab, reusing the tab when it already exists."
    (interactive)
    (tab-bar-switch-to-tab mo-nethack-tab-name)
    (nethack))
  (defvar-local mo--nethack-black-background nil
    "Non-nil once the current buffer's background is remapped to black.")
  (defun mo-nethack-black-background ()
    "Remap the background and fringe of the current NetHack buffer to black."
    ;; Remap once per buffer even when a mode runs its hook more than once
    (unless mo--nethack-black-background
      (face-remap-add-relative 'default :background "#000000")
      (face-remap-add-relative 'fringe :background "#000000")
      (setq mo--nethack-black-background t)))
  (defun mo-nethack-buffer-p (buffer)
    "Return non-nil if BUFFER displays a NetHack game window."
    (memq (buffer-local-value 'major-mode buffer)
          '( nethack-map-mode nethack-message-mode nethack-status-mode nethack-menu-mode)))
  ;; Keep NetHack buffers lit when another window is selected
  (add-hook 'auto-dim-other-buffers-never-dim-buffer-functions #'mo-nethack-buffer-p))

;; Init app-launcher for launching desktop apps
(use-package app-launcher
  :straight ( :type git :host github :repo "SebastienWae/app-launcher")
  :after orderless
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "RET" #'mo-app-launcher-run-app-literal-prefix)
  :config
  (defun mo-app-launcher-run-app-literal-prefix ()
    "Launch applications matched by the literal prefix style."
    (interactive)
    (let ((orderless-matching-styles '( orderless-literal-prefix)))
      (call-interactively #'app-launcher-run-app))))

;; Init executalbe for handling script execution
(use-package executable
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "f"
    "x" #'executable-interpret)
  :config
  (add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p))

;; Init term for terminal support
(use-package term
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-t" #'ansi-term)
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "C-t" #'mo-ansi-term-project)
  :config
  (defun mo-ansi-term-project ()
    "Create an ansi-term buffer with current directory set to the active project root.
If project root cannot be found, use the buffer's default directory."
    (interactive)
    (mo-with-project-tab-scope
      (let* ((default-directory (mo-get-buffer-dir)))
        (call-interactively #'ansi-term))))
  (defun mo-term-handle-exit (&optional process-name msg)
    "Close term buffer after process has exited."
    (message "%s | %s" process-name msg)
    (kill-buffer (current-buffer)))

  (advice-add 'term-handle-exit :after #'mo-term-handle-exit)
  (setq term-buffer-maximum-size 100000))

;; Init tramp-term for launching term sessions with tramp
(use-package tramp-term
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "M-t" #'tramp-term))

;; Init ghostel for terminal emulation
(use-package ghostel
  :demand t
  :commands ghostel-compile-global-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "t" #'mo-ghostel-file
    "h" #'mo-run-htop)
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "t" #'mo-ghostel-project)
  ;; Keep the leader key reachable in terminal input modes
  ( :keymaps '( ghostel-char-mode-map ghostel-semi-char-mode-map)
    "S-<f1>" nil)
  :custom
  ;; Build a missing native module from source
  ( ghostel-module-auto-install 'compile)
  ;; Inject shell integration in remote sessions for directory tracking
  ( ghostel-tramp-shell-integration t)
  :config
  (defun mo-ghostel-zsh-history ()
    "Return the zsh history entries, newest first.
Locally, read the history file with a non-interactive zsh that skips the
startup files.  On a remote host, start an interactive zsh, which knows
the host's history file."
    (ghostel--shell-history-run
     (if (file-remote-p default-directory)
         "zsh -ic 'fc -R; fc -lnr 1'"
       "HISTSIZE=1000000000 zsh -fc 'setopt extendedhistory; fc -R ~/.history; fc -lnr 1'")))

  ;; Read local zsh history without starting an interactive shell
  (setf (alist-get 'zsh ghostel-shell-history-commands) #'mo-ghostel-zsh-history)

  (defun mo-ghostel-file ()
    "Create a new ghostel buffer with current directory set to the current buffer default directory."
    (interactive)
    (ghostel-new))

  (defun mo-ghostel-project ()
    "Create a new ghostel buffer with current directory set to the current project root directory."
    (interactive)
    (mo-with-project-tab-scope
      (ghostel-project-new)))

  (defun mo-run-htop ()
    "Run htop in a terminal buffer."
    (interactive)
    (with-current-buffer (ghostel-shell-command "htop" "*htop*")
      (kill-local-variable 'ghostel-kill-buffer-on-exit)))

  (ghostel-compile-global-mode 1))

;; Init evil-ghostel for supporting ghostel with evil mode
(use-package evil-ghostel
  :after ( ghostel evil)
  :hook ( ghostel-mode . evil-ghostel-mode))

;; Init consult-ghostel for picking shell history in terminals
(use-package consult-ghostel
  :demand t
  :commands consult-ghostel-mode
  :functions ( ghostel-command-running-p
               ghostel-send-key)
  :defines ( ghostel--shell-program
             marginalia-annotators)
  :general
  ;; Pick from shell history at the prompt, in semi-char mode and evil insert state
  ( :keymaps 'ghostel-semi-char-mode-map
    "C-r" #'mo-consult-ghostel-history-or-send-C-r)
  ( :definer 'minor-mode
    :keymaps 'evil-ghostel-mode
    :states 'insert
    "C-r" #'mo-consult-ghostel-history-or-send-C-r)
  :config
  (defun mo-consult-ghostel-history-or-send-C-r ()
    "Pick a shell history entry when the shell is at its prompt.
Otherwise, as when a program runs in the foreground or the terminal runs
a program instead of a shell, send C-r to the terminal."
    (interactive)
    (if (and ghostel--shell-program
             (not (ghostel-command-running-p)))
        (consult-ghostel-history)
      (ghostel-send-key "r" "ctrl")))

  (consult-ghostel-mode 1)

  ;; Keep the terminal title annotator out of marginalia, so buffer prompts keep
  ;; the project-aware annotator
  (with-eval-after-load 'marginalia
    (dolist (category '( buffer project-buffer))
      (setf (alist-get category marginalia-annotators)
            (delq 'consult-ghostel-marginalia-annotate
                  (alist-get category marginalia-annotators))))))

;; Init comint for general interpreter support
(use-package comint
  :demand t
  :straight nil
  :general
  ( :keymaps 'comint-mode-map
    "C-p" #'comint-previous-input
    "C-n" #'comint-next-input
    "C-M-s-c" #'comint-clear-buffer)
  :config
  ;; Prevent deleting the prompt
  (setq comint-prompt-read-only t)
  (setq comint-buffer-maximum-size 100000))

;; Init shell for terminal emulation
(use-package shell
  :demand t
  :straight nil
  :config
  (setq shell-kill-buffer-on-exit t)
  ;; Highlight undefined commands while typing
  (setq shell-highlight-undef-enable t)
  (setq-default explicit-shell-file-name "/bin/bash"))

;; Init eshell for terminal emulation
(use-package eshell
  :straight nil
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "e" #'mo-project-eshell)
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "e" #'eshell-new)
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-x" #'eshell-command)
  ( :keymaps 'eshell-mode-map
    "C-p" #'eshell-previous-matching-input-from-input
    "C-n" #'eshell-next-matching-input-from-input
    "C-M-s-c" #'eshell-clear)
  :config
  (defun mo-project-eshell ()
    "Start Eshell in the current tab's project, or in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'project-eshell)))

  (defun eshell-new()
    "Open a new instance of eshell."
    (interactive)
    (eshell 'N))
  (setq eshell-history-size 100000)
  (setq eshell-buffer-maximum-lines 100000)
  ;; Append to the history file on exit instead of overwriting it
  (setq eshell-history-append t)
  (defun eshell/ecat (&optional file)
    "Like `cat' but output with Emacs syntax highlighting."
    (if (stringp file)
        (with-temp-buffer
          (insert-file-contents file)
          (let ((buffer-file-name file))
            (delay-mode-hooks
              (set-auto-mode)
              (if (fboundp 'font-lock-ensure)
                  (font-lock-ensure)
                (with-no-warnings
                  (font-lock-fontify-buffer)))))
          (buffer-string))
      (error "Error: No file name was provided")))
  ;; Set shell prompt
  (setq eshell-prompt-function
        (lambda ()
          (concat (propertize (format-time-string "[%H:%M:%S] " (current-time))
                              'face '( :foreground "plum3" :weight bold))
                  (propertize (let ((dir-name (file-name-nondirectory
                                               (abbreviate-file-name (eshell/pwd)))))
                                (if (= (length dir-name) 0) "/" dir-name ))
                              'face '( :foreground "LightSeaGreen" :weight bold))
                  (propertize (if (or (= (user-uid) 0)
                                      (string= "sudo" (file-remote-p default-directory 'method)))
                                  " #" " λ")
                              'face (if (= eshell-last-command-status 0)
                                        '( :foreground "SteelBlue3" :weight bold)
                                      '( :foreground "coral3" :weight bold)))
                  " ")))
  (setq eshell-prompt-regexp "^[^#λ\n]* [#λ] ")
  ;; Remove login banner
  (delq 'eshell-banner eshell-modules-list)
  ;; Insert the tramp prefix on a leading forward slash in remote directories
  (add-to-list 'eshell-modules-list 'eshell-elecslash)
  ;; Set eshell cache directory
  (setq eshell-directory-name (file-name-as-directory (mo-cache-path "eshell")))
  ;; Clear visual command list as we use eat for terminal emulation
  (setq eshell-visual-commands nil))

;; Init bash-completion for shell completions based on bash completion
(use-package bash-completion
  :after ( eshell)
  :demand t
  :commands ( bash-completion-setup)
  :functions ( bash-completion-dynamic-complete-nocomint
               eshell-bol)
  :hook ( eshell-mode . mo-bash-completion-setup-eshell)
  :config
  (defun mo-bash-completion-setup-eshell ()
    "Setup bash completions in eshell."
    (add-hook 'completion-at-point-functions
              'mo-bash-completion-eshell-capf nil t))

  (defun mo-bash-completion-eshell-capf ()
    "Bash completion function for eshell."
    (let ((compl (bash-completion-dynamic-complete-nocomint
                  (save-excursion (eshell-bol))
                  (point) t)))
      (when compl
        (append compl '(:exclusive no)))))

  (bash-completion-setup))

;; Init copy-as-format for copying regions as formatted code
(use-package copy-as-format
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "c"
    "y" #'mo-copy-as-format-ask)
  :config
  (defun mo-copy-as-format-ask ()
    "Copy as format. Always ask for the format."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'copy-as-format))))

;; Init eat for terminal emulation
(use-package eat
  :demand t
  :after eshell
  :straight ( :files ("*.el" ("term" "term/*.el") "*.texi"
                      "*.ti" ("terminfo/e" "terminfo/e/*")
                      ("terminfo/65" "terminfo/65/*")
                      ("integration" "integration/*")
                      ( :exclude ".dir-locals.el" "*-tests.el")))
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-e" #'eat)
  ( :keymaps 'mo-quick-menu-map
    :prefix "j"
    "C-e" #'mo-eat-project)
  :custom
  ( eat-shell "/bin/zsh")
  ( eat-kill-buffer-on-exit t)
  :config
  (defun mo-eat-project ()
    "Start Eat in the current tab's project, or in the current project."
    (interactive)
    (mo-with-project-tab-scope
      (call-interactively #'eat-project)))

  (defun mo-eat-check-compile-terminfo ()
    "If needed, compile eat terminfo databases."
    (unless (file-directory-p eat-term-terminfo-directory)
      (eat-compile-terminfo)))

  (mo-eat-check-compile-terminfo)
  (eat-eshell-mode))

;; Init claude-code-ide for Claude Code IDE integration in Emacs
(use-package claude-code-ide
  :straight (:type git :host github :repo "manzaltu/claude-code-ide.el")
  :general
  ( :keymaps 'mo-quick-menu-map
    "SPC" #'claude-code-ide-menu)
  ( :keymaps 'override
    "C-:" #'claude-code-ide-send-prompt)
  :config
  (claude-code-ide-emacs-tools-setup)
  :custom
  ( claude-code-ide-focus-claude-after-ediff nil)
  ( claude-code-ide-terminal-backend 'ghostel))

;; Init claude-emacs-annotate for Claude Code inline file annotations
(use-package claude-emacs-annotate
  :straight ( :type git :host github :repo "manzaltu/claude-emacs-annotate"
              :files ("lisp/*.el"))
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    "r" #'claude-emacs-annotate-menu)
  ( :keymaps 'claude-emacs-annotate-table-mode-map
    :states 'normal
    "D" #'claude-emacs-annotate-table-delete
    "S" #'tabulated-list-sort
    "RET" #'claude-emacs-annotate-table-goto
    "r" #'claude-emacs-annotate-table-refresh
    "R" #'claude-emacs-annotate-table-reanchor
    "s" #'claude-emacs-annotate-table-set-status
    "t" #'claude-emacs-annotate-table-filter-by-tag
    "a" #'claude-emacs-annotate-table-filter-by-author
    "o" #'claude-emacs-annotate-table-filter-by-status
    "f" #'claude-emacs-annotate-filter-by-tag
    "q" #'quit-window)
  ( :keymaps 'claude-emacs-annotate-thread-mode-map
    :states 'normal
    "r" #'claude-emacs-annotate-thread-reply
    "e" #'claude-emacs-annotate-thread-edit-comment
    "s" #'claude-emacs-annotate-thread-set-status
    "D" #'claude-emacs-annotate-thread-delete-comment
    "RET" #'claude-emacs-annotate-thread-goto-source
    "gr" #'claude-emacs-annotate-thread-rerender
    "q" #'quit-window)
  ;; Always recenter after jumping to an annotation
  :recenter-jump-always
  ( claude-emacs-annotate-next
    claude-emacs-annotate-previous
    claude-emacs-annotate-jump
    claude-emacs-annotate-table-goto
    claude-emacs-annotate-thread-goto-source)
  :custom
  ( claude-emacs-annotate-directory (mo-cache-path "claude-emacs-annotate/"))
  ( claude-emacs-annotate-inline-fill-column 100)
  :config
  (claude-emacs-annotate-global-mode 1))

;; Init kind-icon for icon support in auto completion
(use-package kind-icon
  :after corfu
  :defines corfu-margin-formatters
  :functions kind-icon-margin-formatter
  :custom
  ;; Compute blended backgrounds correctly
  ( kind-icon-default-face 'corfu-default)
  ;; Don't use icons, but text symbols
  ( kind-icon-use-icons nil)
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

;; Init emoji for emoji support
(use-package emoji
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "e" #'emoji-search))

;; Init doom one theme
(use-package doom-themes
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "v" #'mo-toggle-light-dark-themes)
  :hook ( enable-theme-functions . mo-doom-themes-configure-theme)
  :config
  (defun mo-doom-themes-dim-bg ()
    "Return the dimmed background color of the current theme."
    (doom-darken (doom-color 'bg) 0.35))
  (defun mo-doom-themes-configure-theme (_theme)
    "Set doom-themes configuration on theme change."
    (set-face-attribute 'tab-bar nil :foreground (doom-color 'fg))
    (set-face-attribute 'fringe nil :background (mo-doom-themes-dim-bg))
    ;; Lift the modeline above the buffer background so window borders stand out
    (set-face-attribute 'mode-line nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.1))
    (set-face-attribute 'mode-line-inactive nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.05))
    (if (eq (car custom-enabled-themes) 'doom-one)
        ;; The empty truecolor clause keeps 24-bit ttys on the theme
        ;; background, as display specs can only express a minimum color count
        (face-spec-set 'default
                       '(( ( ( type tty) ( min-colors 16777216)))
                         ( ( ( type tty) ( min-colors 256) ( background dark))
                           :background "#1c1c1c")
                         ( t nil))
                       'face-override-spec)
      (face-spec-set 'default nil 'face-override-spec)))
  (defun mo-toggle-light-dark-themes ()
    "Toggle between light and dark themes"
    (interactive)
    (let ((theme (if (eq (car custom-enabled-themes) 'doom-one)
                     'doom-nord-light
                   'doom-one)))
      (mapc #'disable-theme custom-enabled-themes)
      (load-theme theme t)))
  ;; Global settings (defaults)
  (setq doom-themes-enable-bold t    ; if nil, bold is universally disabled
        doom-themes-enable-italic t) ; if nil, italics is universally disabled
  ;; Set brighter comments
  (setq doom-one-brighter-comments t)
  (setq doom-nord-light-brighter-comments t)
  (setq doom-one-light-brighter-comments t)
  (setq doom-solarized-light-brighter-comments t)
  ;; Break a face inheritance cycle with Emacs 31, where gnus-group-news-low
  ;; inherits by default from gnus-group-news-low-empty while the theme sets
  ;; the reverse. The cycle errors on every new frame creation once gnus is
  ;; loaded. See https://github.com/doomemacs/themes/issues/875
  (setcdr (assoc 'gnus-group-news-low-empty doom-themes-base-faces)
          '( :inherit 'gnus-group-mail-1-empty :weight 'normal))
  (load-theme 'doom-one t)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))

;; Init auto-dim-other-buffers for dimming unfocused buffers
(use-package auto-dim-other-buffers
  :demand t
  :commands auto-dim-other-buffers-mode
  :functions ( doom-color doom-darken)
  :hook
  ( enable-theme-functions . mo-auto-dim-configure-theme)
  :config
  (defun mo-auto-dim-configure-theme (_theme)
    "Set auto-dim-other-buffers-mode theme configuration."
    ;; Truecolor ttys can render the theme's dim color; keep snapping other
    ;; ttys to black, where the dim color cannot be approximated well
    (let ((dim-bg (doom-darken (doom-color 'bg) 0.35))
          (tty-bg "#000000"))
      (face-spec-set 'auto-dim-other-buffers
                     `(( ( ( type tty) ( min-colors 16777216))
                         :background ,dim-bg)
                       ( ( ( type tty)) :background ,tty-bg)
                       ( t :background ,dim-bg)))
      (face-spec-set 'auto-dim-other-buffers-hide
                     `(( ( ( type tty) ( min-colors 16777216))
                         :background ,dim-bg :foreground ,dim-bg)
                       ( ( ( type tty)) :background ,tty-bg :foreground ,tty-bg)
                       ( t :background ,dim-bg :foreground ,dim-bg)))))
  (auto-dim-other-buffers-mode))

;; Init text-mode for editing plain text
(use-package text-mode
  :straight nil
  :custom
  ;; Use cape-dict instead of built-in ispell completion
  ( text-mode-ispell-word-completion nil))

;; Init ispell for interfacing with spell checkers
(use-package ispell
  :straight nil
  :init
  (setq ispell-program-name "aspell")
  (setq ispell-dictionary "en_US")
  (setq ispell-extra-args '( "--camel-case")))

;; Init jinx for spell checking
(use-package jinx
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "s" #'jinx-correct-all
    "C-s" #'jinx-mode)
  ( :keymaps 'override
    "M-$" #'jinx-correct-word
    "M-+" #'jinx-correct-nearest)
  ;; Add spelling correction actions for any target at point
  ( :keymaps 'embark-general-map
    "$" #'jinx-correct-word
    "+" #'jinx-correct-nearest)
  ;; Override the default ispell binding, which would shadow the general action
  ( :keymaps 'embark-identifier-map
    "$" #'jinx-correct-word)
  :init
  ;; As embark actions, these prompt for the correction, not the target
  (mo-embark-ignore-target 'jinx-correct-word 'jinx-correct-nearest)
  :hook ( emacs-startup . global-jinx-mode))

;; Init powerthesaurus for finding synonyms, antonyms and related terms
(use-package powerthesaurus
  :general
  ( :keymaps 'embark-general-map
    "~" #'powerthesaurus-transient))

;; Init dictionary for a dictionary in Emacs
(use-package dictionary
  :straight nil
  :general
  ( :keymaps 'override
    "M--" #'dictionary-lookup-definition)
  :config
  (setq dictionary-server "dict.org"))

;; Init easysession for saving session configuration
(use-package easysession
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "d" #'easysession-switch-to
    "s" #'easysession-save)
  :defines ( easysession-directory easysession-save-interval)
  :functions easysession-save-mode
  :init
  (setq easysession-directory (mo-cache-path "sessions"))
  ;; Autosave the loaded session periodically, in addition to on exit
  (setq easysession-save-interval (* 10 60))
  :config
  ;; Autosave is inert until a session is loaded for the first time
  (easysession-save-mode))

;; Init frameset for preserving the tty client frame layout across reconnections
(use-package frameset
  :straight nil
  :config
  (defvar mo--tty-frame-layout nil
    "Window and tab layout of the last used tty client frame.")

  (defvar mo--tty-frame-layout-client-filters
    '( ( tty . :never)
       ( tty-type . :never)
       ( environment . :never))
    "Frameset filters for the parameters set from the attached client.
The layout is saved and restored without them, so that each client
frame keeps its own terminal and environment.")

  (defun mo--tty-frame-layout-save (frame)
    "Save the window and tab layout of FRAME if it is a tracked tty frame."
    ;; Skip child frames (e.g. posframe popups)
    (when (and (frame-parameter frame 'tty)
               (frame-parameter frame 'mo--tty-layout-tracked)
               (not (frame-parameter frame 'parent-frame)))
      (setq mo--tty-frame-layout
            (frameset-save (list frame)
                           :filters (append mo--tty-frame-layout-client-filters
                                            frameset-filter-alist)))))

  (defun mo--tty-frame-layout-restore ()
    "Restore the saved layout into the selected tty client frame.
Restore only in tty client frames that were opened without files. Mark
the frame for subsequent layout tracking."
    (when (frame-parameter nil 'tty)
      (let ((client (frame-parameter nil 'client))
            (frame (selected-frame)))
        (when (and mo--tty-frame-layout
                   (not (and (processp client)
                             (process-get client 'buffers))))
          ;; Skip client and size parameters on restore, keeping the frame on
          ;; the attached client's terminal and at the size it sets
          (frameset-restore mo--tty-frame-layout
                            :reuse-frames (lambda (f) (eq f frame))
                            :cleanup-frames nil
                            :filters (append
                                      mo--tty-frame-layout-client-filters
                                      '( ( width . :never)
                                         ( height . :never)
                                         ( frameset--text-pixel-width . :never)
                                         ( frameset--text-pixel-height . :never))
                                      frameset-filter-alist)))
        ;; Track the layout only after restoring, so that frame creation
        ;; does not overwrite the layout it is about to restore
        (set-frame-parameter frame 'mo--tty-layout-tracked t))))

  ;; Track the layout continuously, as tty hangup (e.g. on ssh disconnection)
  ;; deletes frames without running delete-frame-functions
  (add-hook 'window-state-change-functions #'mo--tty-frame-layout-save)
  (add-hook 'delete-frame-functions #'mo--tty-frame-layout-save)
  (add-hook 'server-after-make-frame-hook #'mo--tty-frame-layout-restore))

;; Init zoom-window for toggling window zoom
(use-package zoom-window
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "w" #'mo-zoom-window-zoom)
  :config
  (defun mo-zoom-window-zoom ()
    "Zoom the selected window, closing side windows as well."
    (interactive)
    (let ((ignore-window-parameters t))
      (zoom-window-zoom)))

  (setq zoom-window-mode-line-color "#3b404e"))

;; Init faces for face related functionality
(use-package faces
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "h"
    "l" #'read-color))

;; Init face-remap for remapping face properties
(use-package face-remap
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "z" #'global-text-scale-adjust)
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "z" #'text-scale-adjust))

;; Init focus for dimming surrounding text
(use-package focus
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "o o" #'focus-mode
    "o p" #'focus-pin
    "o u" #'focus-unpin
    "o c" #'focus-change-thing))

;; Init writeroom-mode for distraction free writing mode
(use-package writeroom-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "w" #'writeroom-mode)
  :config
  (setq writeroom-maximize-window nil)
  (setq writeroom-width 100))

;; Init buffer-move for moving buffers between windows
(use-package buffer-move
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "h" #'buf-move-left
    "j" #'buf-move-down
    "k" #'buf-move-up
    "l" #'buf-move-right)
  :config
  ;; We want to move, not to swap, the buffer
  (setq buffer-move-behavior 'move))

;; Init popper for managing popup windows
(use-package popper
  :after tab-bar
  :demand t
  :general
  ( :keymaps 'override
    "C-`" #'popper-toggle
    "M-`" #'popper-cycle
    "C-M-`" #'popper-cycle-backwards
    "M-~" #'popper-toggle-type
    "C-~" #'mo-popper-change-window-height)
  :init
  (defvar mo-popper-exclude-grouping '( "*Messages*" "*Warnings*" "*scratch*")
    "Buffer names to exclude from popper grouping.")

  (defun mo-popper-group-by-tab ()
    "Return an identifier (tab name) to group popups."
    (let ((buf-name (buffer-name)))
      ;; Group buffers if not in exclusion list
      (unless (member buf-name mo-popper-exclude-grouping)
        ;; We cannot simply use the current tab, as this function can be called during
        ;; tab switching, and that will incorrectly attach the popup to the newly
        ;; switched tab.
        (let ((tab-name (alist-get 'name (tab-bar-get-buffer-tab nil))))
          ;; Sometimes this function is called after the current buffer is hidden. In this
          ;; case, get the current tab. A null tab-name will not be returned when switching
          ;; tabs, hence there is no risk with just getting the current tab.
          (or tab-name
              (alist-get 'name (tab-bar--current-tab)))))))

  (defvar mo-popper-window-heights '( 0.2 0.33 0.5 0.66)
    "Popper window heights.")

  (defvar mo-popper-current-window-height-idx 1
    "An index into `mo-popper-window-heights' selecting the current popper window height.")

  (defun mo-popper-change-window-height (arg)
    "Toggle between lower and higher popup window heights."
    (interactive "P")
    (when popper-open-popup-alist
      (setq mo-popper-current-window-height-idx
            (mod (funcall (if arg '1- '1+) mo-popper-current-window-height-idx)
                 (length mo-popper-window-heights)))
      (setq popper-window-height
            (nth mo-popper-current-window-height-idx
                 mo-popper-window-heights))
      ;; Refresh popup
      (popper-toggle)
      (popper-toggle)))

  (defun mo-popper-eat-filter (buf)
    "Return t if BUF is an eat buffer that should be treated as a popup.
Excludes eat buffers with names matching *claude-code*."
    (buffer-match-p '( and (not "\\*claude-code") (derived-mode . eat-mode)) buf))

  (defun mo-popper-ghostel-filter (buf)
    "Return t if BUF is a ghostel buffer that should be treated as a popup.
Matches by either ghostel-mode or ghostel name pattern.
Excludes ghostel buffers with names matching *claude-code*."
    (buffer-match-p '( and (not "\\*claude-code")
                       (or (derived-mode . ghostel-mode)
                           "^\\*ghostel.*\\*$"))
                    buf))

  (setq popper-reference-buffers
        '( "\\*Messages\\*"
           "\\*Warnings\\*"
           "\\*scratch\\*"
           "Output\\*$"
           "\\*Async Shell Command\\*"
           "\\*ielm\\*"
           "^\\*HTTP Response .*\\*$"
           "^\\*.* Annotation\\*$"
           "\\*sly-description\\*"
           proced-mode
           process-menu-mode
           world-clock-mode
           compilation-mode
           ghostel-compile-view-mode
           rustic-compilation-mode
           rustic-cargo-run-mode
           rustic-cargo-plain-run-mode
           rustic-cargo-test-mode
           rustic-cargo-clippy-mode
           rustic-rustfix-mode
           rustic-cargo-install-mode
           rustic-cargo-expand-mode
           sly-mrepl-mode
           inferior-python-mode
           mo-popper-eat-filter
           shell-command-mode
           "^\\*\\(.+-\\)?eshell\\*.*$" eshell-mode
           "^\\*shell.*\\*.*$" shell-mode
           "^\\*term.*\\*$" term-mode
           mo-popper-ghostel-filter))
  ;; Set fractional height
  (setq popper-window-height (nth mo-popper-current-window-height-idx
                                  mo-popper-window-heights))
  ;; Group popups by tabs
  (setq popper-group-function #'mo-popper-group-by-tab)
  ;; Set 1 based dispatch keys
  (setq popper-echo-dispatch-keys '( "M-1" "M-2" "M-3" "M-4" "M-5" "M-6" "M-7" "M-8" "M-9"))

  (defun mo-popper-tab-line-refresh ()
    "Show the popup tab line in every open popup buffer."
    (when popper-tab-line-mode
      ;; Keep the dispatch key transient map from being armed on every call
      (cl-letf (((symbol-function 'popper-echo--activate-keymap) #'ignore))
        (cl-loop for (_ . buf) in popper-open-popup-alist do
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (popper-tab-line--ensure)))))))

  (advice-add 'popper--update-popups :after #'mo-popper-tab-line-refresh)

  (popper-mode +1)
  (popper-tab-line-mode +1))

;; Init transient for transient menus
(use-package transient
  :init
  (setq transient-levels-file (mo-cache-path "transient_levels.el"))
  (setq transient-values-file (mo-cache-path "transient_values.el"))
  (setq transient-history-file (mo-cache-path "transient_history.el")))

;; Enable winner-mode for window management
(use-package winner
  :straight nil
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "w"
    "u" #'winner-undo
    "r" #'winner-redo)
  ( :keymaps 'override
    "C-x 1" #'mo-toggle-delete-other-windows)
  :init
  (setq winner-dont-bind-my-keys t)
  :config
  (defun mo-toggle-delete-other-windows ()
    "Delete other windows in frame if any, or restore previous window config."
    (interactive)
    (if (equal (selected-window) (next-window))
        (winner-undo)
      (delete-other-windows)))
  (winner-mode 1))

;; Init mouse-avoidance for getting the mouse out of our way
(use-package avoid
  :straight nil
  :config
  (mouse-avoidance-mode 'banish))

;; Init follow-mode for scrolling buffer on multiple windows
(use-package follow-mode
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "v"
    "C-f" #'follow-mode))

;; Init time for showing time in the modeline
(use-package time
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "C-w" #'world-clock)
  :config
  (setq display-time-24hr-format t)
  ;; Remove average load time indicator from the modeline
  (setq display-time-default-load-average nil)
  ;; Add spacing at the beginning of the time format string
  (push " " display-time-string-forms)
  (display-time-mode 1))

;; Add poimap for showing a visual buffer map in the mode line
(use-package poimap
  :if (image-type-available-p 'svg)
  :demand t
  :straight ( :type git :host github :repo "florommel/poimap")
  :functions ( doom-color doom-blend)
  :hook
  ( enable-theme-functions . mo-poimap-configure-theme)
  :config
  ;; Show the map at the end of the mode line on graphical frames only
  (setq poimap-add-to-mode-line nil)
  (setq-default mode-line-format
                (append (default-value 'mode-line-format)
                        '( ( :eval (when (display-graphic-p) (poimap-string))))))

  ;; Draw the buffer background opaque, in the exact color set by the theme handler
  (setq poimap-background-alpha 1.0)
  (setq poimap-background-inactive-alpha 1.0)
  (defun mo-poimap-configure-theme (_theme)
    "Set poimap theme configuration."
    ;; Lift the buffer background above the mode line so the map stands out
    (set-face-attribute 'poimap-background-face nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.21))
    (set-face-attribute 'poimap-background-inactive-face nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.12))
    ;; Draw the visible window strip brighter than the buffer background
    (set-face-attribute 'poimap-visible-window-face nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.35))
    (set-face-attribute 'poimap-visible-window-inactive-face nil
                        :background (doom-blend (doom-color 'fg) (doom-color 'bg) 0.21)))

  (defun mo-poimap--ellipses (positions face)
    "Return SVG ellipse POIs at the buffer POSITIONS in the foreground of FACE."
    (let ((color (poimap-emacs-to-svg-color (face-foreground face nil 'default)))
          (svg nil))
      (dolist (position positions)
        (when-let* ((pos (poimap-map-position position)))
          (push (poimap-ellipse pos 0.6 3 color) svg)))
      (mapconcat #'identity (mapcan #'identity (nreverse svg)))))

  (defun mo-poimap--publish (category tag svg inhibit)
    "Publish the SVG POIs of provider CATEGORY unless they are unchanged.
While INHIBIT is non-nil, the current symbol POIs are hidden under inhibitor
TAG.  Otherwise the inhibitor is lifted and the current symbol POIs are
recalculated on the next update.  Return non-nil when the POIs changed."
    (if inhibit
        (poimap-current-symbol-inhibit tag)
      (when (memq tag poimap-current-symbol--inhibitors)
        (poimap-current-symbol-reactivate tag)
        (setq poimap-current-symbol--last nil)))
    (unless (equal svg (alist-get category poimap--pois))
      (poimap-update-pois category svg)))

  ;; Show evil search matches as POIs
  (defface mo-poimap-evil-search-face
    '((t :inherit font-lock-variable-name-face))
    "Face for poimap evil search POIs.")

  (defvar mo-poimap-evil-search-max-matches 1000
    "Maximum number of evil search matches shown as POIs.")

  (defvar-local mo-poimap-evil-search--last nil
    "Evil search pattern of the last POI update in this buffer.")

  (defun mo-poimap-evil-search--svg (pattern)
    "Return SVG POIs for all matches of evil search PATTERN in the buffer.
Return an empty string when there are more than
`mo-poimap-evil-search-max-matches'."
    (let ((regexp (evil-ex-pattern-regex pattern))
          (case-fold-search (evil-ex-pattern-ignore-case pattern))
          (count 0)
          (positions nil))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (condition-case nil
              (while (and (not (eobp))
                          (<= count mo-poimap-evil-search-max-matches)
                          (re-search-forward regexp nil t))
                (cl-incf count)
                (push (match-beginning 0) positions)
                ;; Step over zero-length matches
                (when (and (= (match-beginning 0) (match-end 0)) (not (eobp)))
                  (forward-char 1)))
            (invalid-regexp nil))
          (if (> count mo-poimap-evil-search-max-matches)
              ""
            (mo-poimap--ellipses (nreverse positions)
                                 'mo-poimap-evil-search-face))))))

  (defun mo-poimap-evil-search--update (force)
    "Update the evil search POIs of the current buffer.
The POIs follow the buffer's active evil search highlight and are
recalculated when its pattern changed or FORCE is non-nil.  The current
symbol POIs are hidden while the highlight is active."
    (let* ((hl (cdr (assq 'evil-ex-search evil-ex-active-highlights-alist)))
           (pattern (and hl (evil-ex-hl-pattern hl))))
      (cond
       ((null pattern)
        (when mo-poimap-evil-search--last
          (setq mo-poimap-evil-search--last nil)
          (mo-poimap--publish 'mo-poimap-evil-search 'evil-search "" nil)))
       ((or force (not (equal pattern mo-poimap-evil-search--last)))
        (setq mo-poimap-evil-search--last pattern)
        (mo-poimap--publish 'mo-poimap-evil-search 'evil-search
                            (mo-poimap-evil-search--svg pattern) t)))))

  ;; Show the consult candidates of the active completion session as POIs
  (defface mo-poimap-consult-face
    '((t :inherit warning))
    "Face for poimap consult candidate POIs.")

  (defvar mo-poimap-consult-max-candidates 1000
    "Maximum number of consult candidates shown as POIs.")

  (defvar-local mo-poimap-consult--last nil
    "Consult candidates of the last POI update in this buffer.
Set to t when the candidates produced no POIs.")

  (defun mo-poimap-consult--imenu-table ()
    "Return the cached `consult-imenu' items of the current buffer by name."
    (let ((table (make-hash-table :test #'equal)))
      (dolist (item (cdr (bound-and-true-p consult-imenu--cache)))
        (puthash (car item) (cdr item) table))
      table))

  (defun mo-poimap-consult--session (minibuffer)
    "Return the completion session of MINIBUFFER as a plist.
The plist holds the completion category, the session's default directory,
the names of the current buffer's file, and the lookup data of the category:
the `consult-imenu' items of the current buffer by name, or the LSP URI of
the current buffer."
    (let ((category (with-current-buffer minibuffer
                      (vertico--metadata-get 'category))))
      (list :category category
            :directory (buffer-local-value 'default-directory minibuffer)
            :files (and buffer-file-name
                        (list buffer-file-name
                              (expand-file-name buffer-file-truename)))
            :imenu-items (and (eq category 'imenu)
                              (mo-poimap-consult--imenu-table))
            :uri (and (eq category 'consult-lsp-symbols)
                      buffer-file-name
                      (lsp--buffer-uri)))))

  (defun mo-poimap-consult--current-file-p (file session)
    "Return non-nil when FILE of the completion SESSION is the current buffer's file.
FILE is relative to the session's default directory."
    (and file
         (member (expand-file-name file (plist-get session :directory))
                 (plist-get session :files))))

  (defun mo-poimap-consult--grep-line (candidate)
    "Return (line . LINE) of grep CANDIDATE, or nil for a context line."
    (let* ((file-end (next-single-property-change 0 'face candidate))
           (line-end (and file-end
                          (next-single-property-change (1+ file-end) 'face
                                                       candidate))))
      (when (and line-end (eq (aref candidate file-end) ?:))
        (cons 'line (string-to-number
                     (substring-no-properties candidate (1+ file-end) line-end))))))

  (defun mo-poimap-consult--xref-location (xref session)
    "Return the location of the XREF item in the completion SESSION, or nil.
Return a position in the current buffer or a (line . LINE) cons."
    (let ((location (xref-item-location xref)))
      (cond
       ((xref-buffer-location-p location)
        (and (eq (xref-buffer-location-buffer location) (current-buffer))
             (xref-buffer-location-position location)))
       ((and (xref-file-location-p location)
             (mo-poimap-consult--current-file-p
              (xref-file-location-file location) session))
        (cons 'line (xref-file-location-line location))))))

  (defun mo-poimap-consult--lsp-line (range)
    "Return (line . LINE) of the start of the LSP RANGE."
    (cons 'line (lsp-translate-line
                 (1+ (lsp:position-line (lsp:range-start range))))))

  (defun mo-poimap-consult--candidate-location (candidate session)
    "Return the location of consult CANDIDATE in the completion SESSION.
Return a position in the current buffer, a (line . LINE) cons for a line of
the current buffer's file, or nil."
    (pcase (plist-get session :category)
      ('consult-grep
       (when (mo-poimap-consult--current-file-p
              (get-text-property 0 'consult--group candidate) session)
         (mo-poimap-consult--grep-line candidate)))
      ('consult-xref
       (mo-poimap-consult--xref-location
        (get-text-property 0 'consult-xref candidate) session))
      ('consult-lsp-diagnostics
       (pcase-let ((`(,file . ,diagnostic)
                    (get-text-property 0 'consult--candidate candidate)))
         (when (mo-poimap-consult--current-file-p file session)
           (mo-poimap-consult--lsp-line (lsp:diagnostic-range diagnostic)))))
      ('consult-lsp-symbols
       (let ((location (lsp:symbol-information-location
                        (get-text-property 0 'consult--candidate candidate))))
         (when (equal (lsp:location-uri location) (plist-get session :uri))
           (mo-poimap-consult--lsp-line (lsp:location-range location)))))
      (_
       (pcase (or (car (get-text-property 0 'consult-location candidate))
                  (get-text-property 0 'consult--candidate candidate)
                  (when-let* ((table (plist-get session :imenu-items)))
                    (gethash candidate table)))
         ((and (pred markerp) marker)
          (and (eq (marker-buffer marker) (current-buffer))
               (marker-position marker)))
         (`(,(and (pred bufferp) buffer) . ,position)
          (and (eq buffer (current-buffer)) position))
         (`(,(and (pred markerp) marker) . ,_)
          (and (eq (marker-buffer marker) (current-buffer))
               (marker-position marker)))))))

  (defun mo-poimap-consult--line-positions (lines)
    "Return the buffer positions of the beginnings of the sorted LINES."
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((current 1)
              (positions nil))
          (dolist (line lines)
            (forward-line (- line current))
            (setq current line)
            (push (point) positions))
          positions))))

  (defun mo-poimap-consult--svg (candidates session)
    "Return SVG POIs for the consult CANDIDATES of SESSION in the current buffer."
    (let ((positions nil)
          (lines nil))
      (dolist (candidate candidates)
        (pcase (mo-poimap-consult--candidate-location candidate session)
          ((and (pred integerp) position)
           (push position positions))
          (`(line . ,(and (pred integerp) line))
           (push line lines))))
      (mo-poimap--ellipses
       (nconc positions (mo-poimap-consult--line-positions (sort lines #'<)))
       'mo-poimap-consult-face)))

  (defun mo-poimap-consult--update (force)
    "Update the consult candidate POIs of the current buffer.
The POIs follow the candidates of the active vertico completion session
and are recalculated when they changed or FORCE is non-nil.  The current
symbol POIs are hidden while candidates are shown."
    (let* ((window (active-minibuffer-window))
           (minibuffer (and window (window-buffer window)))
           (candidates (and minibuffer
                            (buffer-local-value 'vertico--candidates minibuffer))))
      (cond
       ((null candidates)
        (when mo-poimap-consult--last
          (setq mo-poimap-consult--last nil)
          (mo-poimap--publish 'mo-poimap-consult 'consult "" nil)))
       ((or force (not (eq candidates mo-poimap-consult--last)))
        (let ((svg (if (> (buffer-local-value 'vertico--total minibuffer)
                          mo-poimap-consult-max-candidates)
                       ""
                     (mo-poimap-consult--svg
                      candidates (mo-poimap-consult--session minibuffer)))))
          ;; Only hold on to candidate lists that produced POIs
          (setq mo-poimap-consult--last (if (string-empty-p svg) t candidates))
          (mo-poimap--publish 'mo-poimap-consult 'consult svg
                              (not (string-empty-p svg))))))))

  (poimap-mode 1)
  ;; POI providers must be enabled after the main mode
  (poimap-bookmark 1)
  (poimap-current-symbol 1)
  (poimap-diff-hl 1)
  (poimap-imenu 1)
  (poimap-register 1)
  (add-hook 'poimap-idle-update-functions #'mo-poimap-evil-search--update)
  (add-hook 'poimap-idle-update-functions #'mo-poimap-consult--update))

;; Init alarm-clock for an alarm clock in Emacs
(use-package alarm-clock
  :functions alarm-clock-turn-autosave-on
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "x"
    "a" #'alarm-clock-set
    "C-a" #'alarm-clock-list-view)
  :custom
  ( alarm-clock-cache-file (mo-cache-path ".alarm-clock.cache"))
  ( alarm-clock-play-sound nil)
  :config
  (alarm-clock-turn-autosave-on))

;; Init midnight for executing tasks during night time
(use-package midnight
  :demand t
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "DEL" #'clean-buffer-list)
  :config
  ;; Kill run code command buffers frequently
  (add-to-list 'clean-buffer-list-kill-regexps "^\\*Run Code Command\\*.*$")
  ;; Set to run at 4:30am. The delay must be a number; a string is scheduled
  ;; relative to load time instead of midnight.
  (midnight-delay-set 'midnight-delay 16200)
  (midnight-mode 1))

;; Init hi-lock for highlighting lines by regexp
(use-package hi-lock
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "l" #'highlight-lines-matching-regexp
    "C-l" #'unhighlight-regexp))

;; Init hilit-chg for highlighting changes in buffer
(use-package hilit-chg
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "c" #'highlight-changes-mode))

;; Init hl-line for highlighting the current line
(use-package hl-line
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "h" #'hl-line-mode)
  :hook
  ( text-mode . hl-line-mode)
  ( prog-mode . hl-line-mode))

;; Init display-line-numbers-mode for displaying line numbers
(use-package display-line-numbers-mode
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "C-n" #'display-line-numbers-mode))

;; Init whitespace for showing trailing whitespaces in code
(use-package whitespace
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "C-w" #'whitespace-mode)
  :config
  (setq whitespace-style '( face trailing))
  :hook
  ( prog-mode . whitespace-mode))

;; Init visual-fill-column for mimicking fill-column in visual-line-mode
(use-package visual-fill-column
  :demand t
  :defines visual-fill-column-mode
  :functions visual-fill-column-mode
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "b"
    "v" #'mo-toggle-visual-fill-column)
  :config
  (defun mo-toggle-visual-fill-column ()
    "Toggle wrapping lines visually around the fill column.
When enabling, prompt for the fill column first."
    (interactive)
    (if visual-fill-column-mode
        (progn
          (visual-fill-column-mode -1)
          (visual-line-mode -1))
      (call-interactively #'set-fill-column)
      (visual-line-mode 1)
      (visual-fill-column-mode 1))))

;; Init pixel-scroll for smooth scrolling
(use-package pixel-scroll
  :straight nil
  :config
  (pixel-scroll-precision-mode))

;; Init server for running Emacs as a server
(use-package server
  :straight nil
  :config
  ;; Start Emacs server. In daemon sessions the server is started after init
  ;; under the daemon's name; starting it here would collide with the default
  ;; server socket
  (unless (daemonp)
    (server-start)))

;; Init savehist for minibuffer history persistence over Emacs restarts
(use-package savehist
  :straight nil
  :config
  (setq savehist-file (mo-cache-path "history"))
  (add-to-list 'savehist-additional-variables 'kill-ring)
  (add-hook 'savehist-save-hook
            (lambda ()
              (setq kill-ring
                    (mapcar #'substring-no-properties
                            (cl-remove-if-not #'stringp kill-ring)))))
  (savehist-mode))

;; Init saveplace for saving the last visited location in buffers
(use-package saveplace
  :straight nil
  :init
  (setq save-place-file (mo-cache-path "places"))
  ;; Prevent eager loading and expansion of the saved places on library load
  (setq save-place-loaded t)
  :config
  ;; Restore lazy loading of the saved places
  (setq save-place-loaded nil)
  (setq save-place-limit 5000)
  (save-place-mode))

;; Init recentf for tracking recently opened files
(use-package recentf
  :straight nil
  :config
  (setq recentf-save-file (mo-cache-path "recentf"))
  ;; Enlarge the max size of the recent files list
  (setq recentf-max-saved-items 10000)
  ;; Keep remote files listed without checking their readability, as tramp
  ;; access might hang Emacs when the remote host is unreachable
  (add-to-list 'recentf-keep #'file-remote-p)
  (recentf-mode t)
  ;; Periodically save the list, which is otherwise saved only on a clean exit
  (setopt recentf-autosave-interval 300)
  ;; Don't announce the periodic save in the echo area
  (setq recentf-show-messages nil))

;; Init persist for persistent variables between sessions
(use-package persist
  :defines persist--directory-location
  :init
  (setq persist--directory-location (mo-cache-path "persist")))

;; Init persistent-scratch for preserving scratch buffer across sessions
(use-package persistent-scratch
  :demand t
  :commands persistent-scratch-setup-default
  :custom
  ( persistent-scratch-save-file (mo-cache-path ".persistent-scratch"))
  :config
  (persistent-scratch-setup-default))

;; Init multisession for multisession storage for variables
(use-package multisession
  :config
  (setq multisession-directory (mo-cache-path "multisession")))

;; Init autorevert for updating buffers that were changed on disk
(use-package autorevert
  :straight nil
  :config
  (setq auto-revert-verbose nil)
  (global-auto-revert-mode))

;; Init bookmark for managing bookmarks
(use-package bookmark
  :demand t
  :straight nil
  ;; Always recenter after jumping to a bookmark
  :recenter-jump-always
  ( bookmark-jump)
  :config
  ;; Save bookmarks after every change
  (setq bookmark-save-flag 1)
  (setq bookmark-file (mo-cache-path "bookmarks")))

;; Init bookmark+ for enhanced bookmark functionality
(use-package bookmark+
  :demand t
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "DEL"
    "RET" #'bookmark-bmenu-list
    "SPC" #'bmkp-bookmark-set-confirm-overwrite
    "f" #'bmkp-file-target-set
    "d" #'bmkp-delete-bookmarks
    "e" #'bmkp-edit-bookmark-name-and-location
    "C-e" #'bmkp-edit-bookmark-record))

;; Init bookmark-in-project for managing per-project bookmarks
(use-package bookmark-in-project
  :general
  ( :keymaps 'mo-quick-menu-map
    "<deletechar>" #'bookmark-in-project-jump)
  :custom
  ( bookmark-in-project-project-root
    (lambda () (project-root (project-current)))))

;; Init tramp for accessing remote files
(use-package tramp
  :after files
  :straight nil
  :general
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "c" #'tramp-cleanup-all-buffers)
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "C-c" #'tramp-cleanup-connection)
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "M-c" #'tramp-cleanup-bufferless-connections)
  ( :keymaps 'mo-quick-menu-map
    :prefix "a"
    "u" #'tramp-revert-buffer-with-sudo)
  :config
  (defun mo-tramp-disable-backup-predicate (name)
    "A predicate for disabling backup when using TRAMP."
    (not (file-remote-p name)))
  ;; Set default method to scp, which sends small files inline like ssh and
  ;; switches to faster out-of-band copying for large ones
  (setq tramp-default-method "scp")
  ;; Copy directly between two remote hosts instead of through the local host
  (setq tramp-use-scp-direct-remote-copying t)
  ;; Lower verbosity to avoid connection messages in the echo area
  (setq tramp-verbose 2)
  ;; Disable backup
  (setq backup-enable-predicate #'mo-tramp-disable-backup-predicate)
  ;; Make emacsclient on remote hosts open files in the local session
  (setq tramp-propagate-emacsclient-tramp t)
  ;; Don't purge a host's recentf entries when its connection is cleaned up,
  ;; which tramp also triggers automatically on failed connection attempts
  (remove-hook 'tramp-cleanup-connection-hook #'tramp-recentf-cleanup)
  (remove-hook 'tramp-cleanup-all-connections-hook #'tramp-recentf-cleanup-all)
  ;; Keep ssh connection sharing in compilation buffers for faster remote
  ;; compile and grep startup. It is disabled upstream to avoid a rare
  ;; output deadlock (bug#45518) that no longer appears in practice
  (with-eval-after-load 'compile
    (remove-hook 'compilation-mode-hook
                 #'tramp-compile-disable-ssh-controlmaster-options))
  ;; Preserve remote path value
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  ;; Run remote asynchronous processes directly for faster process startup
  (connection-local-set-profile-variables
   'mo-tramp-direct-async
   '( ( tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '( :application tramp :protocol "ssh")
   'mo-tramp-direct-async)
  (connection-local-set-profiles
   '( :application tramp :protocol "scp")
   'mo-tramp-direct-async))

;; Init tramp-cache for caching in tramp
(use-package tramp-cache
  :straight nil
  :config
  (setq tramp-persistency-file-name (mo-cache-path "tramp")))

;; Init tramp-gvfs for gvfs support in tramp
(use-package tramp-gvfs
  :straight nil
  :config
  (setq tramp-gvfs-enabled t))

;; Load customization file
(when (file-exists-p custom-file)
  (load custom-file))

;;; init.el ends here
