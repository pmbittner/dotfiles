;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;;;; IDENTITY

;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
;; (setq user-full-name "John Doe"
;;       user-mail-address "john@doe.com")

;;;; FONT

(defconst pb/font-size 18)
(defconst pb/big-font-size 20)
;; (defconst pb/font-size 22)
;; (defconst pb/big-font-size 24)
;; (defconst pb/font-size 26)
;; (defconst pb/big-font-size 32)
(setq
      doom-font (font-spec :family "JetBrainsMonoNL Nerd Font" :size pb/font-size)
      ;; doom-font (font-spec :family "CaskaydiaCove Nerd Font Mono" :size pb/font-size)
      doom-variable-pitch-font (font-spec :family "JetBrainsMonoNL Nerd Font" :size pb/font-size)
      doom-big-font (font-spec :family "JetBrainsMonoNL Nerd Font" :size pb/big-font-size)
      ;; Do not set size of unicode font or it wont scale on zoom.
      doom-symbol-font (font-spec :family "DejaVu Sans")) ;; doom-unicode-font

;;;; SOME GLOBAL KEYBINDINGS

;; Make "," be the local leader instead of SPC-m
(setq doom-localleader-key ",")
(setq doom-localleader-alt-key "M-SPC ,")

(map! "C-s" #'save-buffer) ;; Every app saves via C-s, so why not Emacs as well?

;; SPC s s: search buffer
(after! evil
  (map! :map (evil-normal-state-map evil-visual-state-map)
        ;; switch default bindings for "j" and "gj" and for "k" and "gk".
        "j" #'evil-next-visual-line
        "k" #'evil-previous-visual-line
        "gj" #'evil-next-line
        "gk" #'evil-previous-line
        ;; Some rebinds for faster avy.
        ;; Replace snipe by avy-goto-char:
        ;; I like snipe but it only jumps within a single line which is useless to me often.
        "s" #'evil-avy-goto-char-2
        "S" #'evil-avy-goto-char-timer
        ;; By default, "gss" is 'evil-avy-goto-char-2.
        ;; By default, "gs/" is 'evil-avy-goto-char-timer.
        ;; Let's add a similar binding for lines.
        "gsl" #'evil-avy-goto-line
        )
  ;; copy and paste like done by normal people
  ;; C-c copies in visual state only: in insert state there is nothing to copy,
  ;; and binding it there hides all C-c keys of modes (e.g. C-c C-c to finish
  ;; a commit message or capture), as evil's state keymaps come first.
  (map! :map evil-visual-state-map "C-c" #'evil-yank)
  (map! :map evil-insert-state-map "C-v" #'evil-paste-after)
  )

;; Build my own menu.
;; (SPC-d was free so I called it "Doom" and then just put a lot of custom global commands in there.)
;; Some functions bound here will be defined later in my config.
(map! :leader
      (:prefix ("d" . "Doom (Custom)")
               (:desc "Ranger" "." #'pb/open-ranger-here)
               (:desc "Paste from kill-ring" "p" #'consult-yank-pop)
               (:desc "Reload" "r" #'doom/reload)
               (:desc "Reload and restart server" "R" #'pb/doom-reload-and-restart-server)
               (:desc "config.el" "c" #'pb/goto-doom-config-file)
               (:desc "init.el" "i" #'pb/goto-doom-init-file)
               (:desc "wrap (fill-region)" "w" #'fill-region)
               ;; (:desc "Calendar" "C" #'calendar)
               (:desc "Help Search" "h" #'doom/help-search)
               (:prefix ("a" . "Agenda")
                        (:desc "open agenda file" "a" #'pb/open-main-agenda-file)
                        (:desc "open agenda" "A" #'org-agenda-list)
                        (:desc "export to file" "e" #'org-icalendar-combine-agenda-files)
                        (:desc "sync git" "s" #'pb/sync-org-agenda-to-git)
                        (:desc "sync to calender" "c" #'pb/sync-org-agenda-to-calendar-minimum)
                        (:prefix ("C" . "sync to calender (special)")
                                 (:desc "sync full" "f" #'pb/sync-org-agenda-to-calendar-full)
                                 (:desc "reset and sync anew" "r" #'pb/sync-org-agenda-to-calendar-anew)
                                 )
                        )
               (:prefix ("g" . "Dotfiles Git")
                 (:desc "status" "g" #'pb/dotfiles-status)
                 (:desc "stage current buffer's file" "s" #'pb/dotfiles-stage-buffer-file)
                 )
               (:prefix ("n" . "NixOS")
                 (:desc "rebuild + switch" "r" #'pb/nixos-rebuild-switch)
                 (:desc "config" "c" #'pb/goto-nix-config-file)
                 )
               (:desc "toggle input method" "t" #'toggle-input-method)
               )
      )

(map! :leader
  (:desc "Search+Replace in project" "r" #'projectile-replace)
  (:desc "Previous Buffer" "<left>" #'previous-buffer)
  (:desc "Next Buffer" "<right>" #'next-buffer)
)
(map! :leader
      (:desc "Make" "m" #'+make/run)
      (:desc "Kill compilation" "k" #'kill-compilation)
      )

(defun pb/comment-eclipse ()
  "Toggle line comments on the current line or all lines in the region.
Like Eclipse's Ctrl+/: every line touched by the region is affected,
except a final line that the region reaches only at column 0.
The region stays active afterwards."
  (interactive)
  (let (start end)
    (if (use-region-p)
        (let ((rbeg (region-beginning))
              (rend (region-end)))
          (setq start (save-excursion
                        (goto-char rbeg)
                        (line-beginning-position))
                end (save-excursion
                      (goto-char rend)
                      ;; Region ends at column 0: don't include that line.
                      (when (and (bolp) (> rend rbeg))
                        (backward-char))
                      (line-end-position))))
      (setq start (line-beginning-position)
            end   (line-end-position)))
    (when (< start end)
      (comment-or-uncomment-region start end))
    (setq deactivate-mark nil)))   ; keep the region selected
(map! :n "C-t" #'pb/comment-eclipse) ;; this keybinding is hard-wired in my brain

;; I like how I can move items in org mode with M-k and M-j.
;; Let's do this for lines of text everywhere else, too!
;; https://stackoverflow.com/questions/2423834/move-line-region-up-and-down-in-emacs
;; TODO: Generalize to regions instead of mere lines.
(defun pb/move-line-up ()
  (interactive)
  (transpose-lines 1)
  (forward-line -2))

(defun pb/move-line-down ()
  (interactive)
  (forward-line 1)
  (transpose-lines 1)
  (forward-line -1))

(map! :n "M-k" #'pb/move-line-up)
(map! :n "M-j" #'pb/move-line-down)

;;;; SOME MISCELLANEOUS GLOBAL SETTINGS AND FIXES

(setq emojify-display-style 'unicode)
(setq-default show-trailing-whitespace t)

;; line numbers
;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
;; Doom shows them in code, text and config buffers only, not in special
;; buffers like Magit, dired, neotree or the dashboard.
(setq display-line-numbers-type t)

;; disable annoying smartparens
(remove-hook 'doom-first-buffer-hook #'smartparens-global-mode)

;; disable scroll acceleration
(setq mouse-wheel-progressive-speed nil)
;; scroll two lines at a time but only one when pressing shift
(setq mouse-wheel-scroll-amount '(2 ((shift) 1) ((control) nil)))

;; Make which-key menu (the menu when pressing SPC) show up faster.
(setq which-key-idle-delay 0.5)

;; make scratch buffer be in elisp mode
(setq doom-scratch-initial-major-mode 'lisp-interaction-mode)

;; :ui modeline
;; An evil mode indicator is redundant with cursor shape
(setq doom-modeline-modal nil)
(setq doom-modeline-project-name t)

;; :editor evil
;; Focus new window after splitting
(setq evil-split-window-below t
      evil-vsplit-window-right t)

;; Unbind C-z which enters emacs-state and I am always confused when this accidentally happens
;; Apparently, I have no problem exiting Vim but Emacs!
(map! :nm "C-z" nil)

;; Unbind super key bindins that conflict with my window manager.
(map! "s-h" nil)
(map! "s-j" nil)
(map! "s-k" nil)
(map! "s-l" nil)

;; Bindings for font resizing
(map! :nv "C-+" #'text-scale-increase)
(map! :nv "C--" #'text-scale-decrease)
(map! :nv "C-0" #'doom/reset-font-size)

;; Code folding
(map! :nv "<backtab>" #'+fold/close)

;; fix weird behavior on SPC f p which requires to type at least two chars.
(defun pb/find-file-in-private-config ()
  "Search for a file in `doom-user-dir'."
  (interactive)
  (let ((default-directory (file-truename doom-user-dir)))
    (call-interactively #'find-file)))
(map! :leader "fp" #'pb/find-file-in-private-config)

;;;; THEME

(setq catppuccin-flavor
      ;; 'latte)
      'frappe)
      ;; 'macchiato)
      ;; 'mocha)

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function.
(setq doom-theme
  ;;;; Favorites
  ;; 'doom-tokyo-night-storm
  ;; 'catppuccin
  ;; 'doom-one
  ;; 'doom-one-light
  ;; 'doom-material
  ;; 'doom-ayu-light
  ;; 'doom-bluloco-dark
  'everforest-soft-dark
  ;; 'everforest-hard-dark
  ;; 'everforest-hard-light
  ;; 'doom-vibrant
  ;; 'doom-nova
  ;; 'kaolin-temple
  ;; 'kaolin-valley-light
  )

;; doom-themes itself is set up by the :ui doom module, which also applies
;; `doom-themes-org-config' on every theme load. These are additions.

;; Flash the mode-line on errors.
(doom-themes-visual-bell-config)

;; doom-themes' neotree theme (all-the-icons must be installed!).
(after! neotree
  (setq doom-themes-neotree-file-icons t
        doom-themes-neotree-enable-variable-pitch t
        ;; doom-themes-neotree-enable-folder-icons nil
        ;; neo-window-width 40
        neo-window-fixed-size nil)
  (doom-themes-neotree-config))

;;;; CUSTOMIZE THEMES

(defun pb/theme-color-green (theme)
  "This fetches the color that is considered to be green
   from the theme and returns it as a string."
  (cl-case theme
    (catppuccin (catppuccin-get-color 'green))
    (everforest-soft-dark  (everforest-soft-dark-with-color-variables  everforest-soft-dark-green))
    (everforest-hard-dark  (everforest-hard-dark-with-color-variables  everforest-hard-dark-green))
    (everforest-hard-light (everforest-hard-light-with-color-variables everforest-hard-light-cyan))
    (t (doom-color 'green))
    )
  )

(defun pb/theme-color-red (theme)
  "This fetches the color that is considered to be red
   from the theme and returns it as a string."
  (cl-case theme
    (catppuccin (catppuccin-get-color 'red))
    (everforest-soft-dark  (everforest-soft-dark-with-color-variables  everforest-soft-dark-red))
    (everforest-hard-dark  (everforest-hard-dark-with-color-variables  everforest-hard-dark-red))
    (everforest-hard-light (everforest-hard-light-with-color-variables everforest-hard-light-red))
    (t (doom-color 'red))
    )
  )

(defun pb/current-theme()
  "Return the name of the current theme."
  (car custom-enabled-themes)
  )

(defun pb/customize-current-theme ()
  "This function modifies the current theme to my liking. :)"
  (interactive)
  (let ((theme (pb/current-theme)))
    (pcase theme
      ('doom-one
        (custom-theme-set-faces! 'doom-one
          '(font-lock-comment-face :foreground
             "light slate gray")
             ;; "LightSteelBlue4")
             ;; "PaleTurquoise4")
             ;; "LightSkyBlue4")
          )
        )
      ;; The default everforest highlight colors are the same as for visual mode and that is annoying
      ('everforest-hard-dark
        (custom-theme-set-faces! 'everforest-hard-dark
          (list 'tab-line :inherit)
          (list 'region :background (everforest-hard-dark-with-color-variables everforest-hard-dark-border))))
      ('everforest-hard-light
        (custom-theme-set-faces! 'everforest-hard-light
          (list 'region :background (everforest-hard-light-with-color-variables everforest-hard-light-gutter))))
      )
    ;; define some faces I would like to have consistent across all themes.
    (let ((green (pb/theme-color-green theme))
          (red   (pb/theme-color-red   theme)))
      ;; (message "!!!!!!! Green: %s, Red: %s, Theme: %s" green red theme)
      (custom-set-faces!
        (list 'agda2-highlight-inductive-constructor-face :foreground green)
        (list 'git-commit-overlong-summary :foreground red)))
  )
)

;; Doom runs this hook after every theme is loaded or enabled.
(add-hook 'doom-load-theme-hook #'pb/customize-current-theme)

(pb/customize-current-theme)

;;;; DOOM MAIN DIR

(defun pb/doom-set-current-directory (dir)
  (interactive "D")
  (setq +dashboard-pwd-policy dir)
  (+dashboard-reload)
  )

;;;; DOOM SPLASH SCREEN

(defun pb/random-splash-screen-file ()
  "Returns a random image from the available splash screens within the `splashes'
   directory in the doom private configuration directory.
   The image is returned as a string containing an absolute path to that file.
   Returns nil if there are no image files in the `splashes' directory."
  (let* ((splash-dir (concat doom-user-dir (file-name-as-directory "splashes")))
         (image-file-names (directory-files splash-dir nil ".*\\.png")) ;; Currently, this only checks for PNGs. We might also want to allow other image types in the future.
         (num-available-splashscreens (length image-file-names)))
    (if (eq num-available-splashscreens 0)
        nil
        (concat splash-dir (nth (random num-available-splashscreens) image-file-names)))))

(let ((splash-screen (pb/random-splash-screen-file)))
  (when splash-screen
    (setq fancy-splash-image splash-screen)))

;; hide key recommendations
(remove-hook '+dashboard-functions '+dashboard-widget-shortmenu)
(remove-hook '+dashboard-functions '+dashboard-widget-footer)
(remove-hook '+dashboard-functions '+dashboard-widget-loaded)

;;;; DOOM RELOAD

;; hyprctl notify 1 2000 0 'begin emacs-sync' ;
;; hyprctl notify 1 2000 0 'emacs-sync done' ;
(defun pb/doom-reload-and-restart-server ()
  "1. Kills all emacs clients and servers.
   2. Runs doom sync
   3. Restarts the emacs server.
   4. Starts a new emacs client.
   Beware: This will kill your current client/emacs!"
  (interactive)
  (pb/start-process "zsh" "-c"
                    "source ~/.zshrc ;
                     kitty --hold --session launch-emacs-sync.kitty ;
                     emacsclient
                     ")
  )

(defun pb/goto-doom-config-file ()
  "Opens my doom config.
   There was a function for this in DOOM but apparently it's gone.
   So I implemented it myself here."
  (interactive)
  (find-file (concat doom-user-dir doom-module-config-file)))

(defun pb/goto-doom-init-file ()
  "Opens my doom init.el."
  (interactive)
  (find-file (concat doom-user-dir doom-module-init-file)))

;;;; PROJECTILE

(after! projectile
  (setq projectile-enable-caching t)
  (setq projectile-dirconfig-comment-prefix "#")
  ;; 'alien is the fastest but it does not respect any sorting.
  ;; So we do not set any sorting.
  (setq projectile-indexing-method 'alien
        ;; Default value: "git ls-files -zco --exclude-standard"
        ;; Without --exclude-standard, files ignored by .gitignore are listed,
        ;; too (local configs, own scripts). Only directories of generated
        ;; files are left out, as they can hold most files of a project (in my
        ;; Python projects, the .venv has 90% and more).
        projectile-git-command (concat "git ls-files -zco"
                                       " --exclude=.venv/ --exclude=node_modules/"
                                       " --exclude=__pycache__/ --exclude=.mypy_cache/"
                                       " --exclude=.direnv/")
        )

  ;; Sometimes, I want to see all files.
  ;; Whereas the 'alien sort oder exludes all the files from .gitignore
  ;; this will ignore only files ignored by .projectile (I think).
  ;; It definitely ignores .gitignore. ;)
  ;; (setq projectile-indexing-method 'native
  ;;       projectile-sort-order 'recently-active
  ;;       )
  )

;;;; Vertico

(after! vertico
  (setq vertico-resize 'grow-only))

;;;; scroll-on-jump

(after! scroll-on-jump
 (setq scroll-on-jump-duration 0.3
       scroll-on-jump-smooth t
       scroll-on-jump-curve 'smooth-out
       )
 )

(after! evil
  (scroll-on-jump-advice-add evil-undo)
  (scroll-on-jump-advice-add evil-redo)
  ;; (scroll-on-jump-advice-add evil-jump-item)
  ;; (scroll-on-jump-advice-add evil-jump-forward)
  ;; (scroll-on-jump-advice-add evil-jump-backward)
  ;; (scroll-on-jump-advice-add evil-ex-search-next)
  ;; (scroll-on-jump-advice-add evil-ex-search-previous)
  (scroll-on-jump-advice-add evil-forward-paragraph)
  (scroll-on-jump-advice-add evil-backward-paragraph)
  ;; (scroll-on-jump-advice-add evil-goto-mark)

  ;; Actions that themselves scroll.
  (scroll-on-jump-with-scroll-advice-add evil-goto-line)

  ;; (scroll-on-jump-with-scroll-advice-add evil-scroll-down)
  ;; (scroll-on-jump-with-scroll-advice-add evil-scroll-up)
  (scroll-on-jump-with-scroll-advice-add pb/evil-scroll-down)
  (scroll-on-jump-with-scroll-advice-add pb/evil-scroll-up)

  (scroll-on-jump-with-scroll-advice-add evil-scroll-line-to-center)
  (scroll-on-jump-with-scroll-advice-add evil-scroll-line-to-top)
  (scroll-on-jump-with-scroll-advice-add evil-scroll-line-to-bottom)
  )

(defun pb/evil-scroll-up ()
  (interactive)
  (evil-scroll-up 0)
  (recenter))
(defun pb/evil-scroll-down ()
  (interactive)
  (evil-scroll-down 0)
  (recenter))
(map! :nm "C-u" #'pb/evil-scroll-up)
(map! :nm "<prior>" #'pb/evil-scroll-up)  ;; Bild hoch
(map! :nm "C-d" #'pb/evil-scroll-down)
(map! :nm "<next>" #'pb/evil-scroll-down) ;; Bild runter

;;;; CENTAUR TABS

(after! centaur-tabs
  ;; (setq centaur-tabs-style "wave")
  (setq centaur-tabs-set-bar 'under)
  ;; (setq x-underline-at-descent-line t)
  (add-hook 'dired-mode-hook #'centaur-tabs-local-mode)
  ;; (setq centaur-tabs-excluded-prefixes
  ;;       (append centaur-tabs-excluded-prefixes '(
  ;;                "*doom"
  ;;                "*org-roam"
  ;;                )))

  ;; overwriting this functions is recommended by the centaur-tabs readme.
  ;; It is just a copy of the function as implemented in the package, extended by a few new
  ;; string-prefix-p filters. This is such a bad customization design, omg.
  (defun centaur-tabs-hide-tab (x)
    "Customized version of ~centaur-tabs-hide-tab~.
     This functions returns true if the buffer X should not be a tab."
    (let ((name (format "%s" x)))
      (or
       ;; Current window is not dedicated window.
       (window-dedicated-p (selected-window))

       ;; Buffer name not match below blacklist.
       (string-prefix-p "*epc" name)
       (string-prefix-p "*helm" name)
       (string-prefix-p "*Helm" name)
       (string-prefix-p "*Compile-Log*" name)
       (string-prefix-p "*lsp" name)
       (string-prefix-p "*company" name)
       (string-prefix-p "*Flycheck" name)
       (string-prefix-p "*tramp" name)
       (string-prefix-p " *Mini" name)
       (string-prefix-p "*help" name)
       (string-prefix-p "*straight" name)
       (string-prefix-p " *temp" name)
       (string-prefix-p "*Help" name)
       (string-prefix-p "*mybuf" name)

       ;; custom additions
       (string-prefix-p "*doom" name)
       (string-prefix-p "*org-roam" name)
       (string-prefix-p "*Messages" name)
       (string-prefix-p "*Native-compile-log" name)
       (string-prefix-p "*scratch" name)

       ;; Is not magit buffer.
       (and (string-prefix-p "magit" name)
            (not (file-name-extension name)))
       )))

  (defun pb/centaur-tabs-skip-special-groups-a (groups)
    (when (eq centaur-tabs-cycle-scope 'groups)
      (set groups (cl-remove-if
                   (lambda (group)
                     ;; group has type "Pair Buffer GroupName". Example: (*Async-native-compile-log* . Emacs)
                     (string-prefix-p "*" (buffer-name (car group)))
                     )
                   (symbol-value groups)))
      )
    ;; (message "%s" (symbol-value groups))
    groups
    )

  (advice-add 'centaur-tabs-get-tabsets-tabset :filter-return #'pb/centaur-tabs-skip-special-groups-a)

  (map! :map (evil-normal-state-map evil-visual-state-map)
        "ö"   #'centaur-tabs-backward
        "ä"   #'centaur-tabs-forward
        "C-h" #'centaur-tabs-backward
        "C-l" #'centaur-tabs-forward

        "Ö" #'centaur-tabs-move-current-tab-to-left
        "Ä" #'centaur-tabs-move-current-tab-to-right
        "H" #'centaur-tabs-move-current-tab-to-left
        "L" #'centaur-tabs-move-current-tab-to-right

        "C-ö" #'centaur-tabs-backward-group
        "C-ä" #'centaur-tabs-forward-group
        "S-C-h" #'centaur-tabs-backward-group
        "S-C-l" #'centaur-tabs-forward-group

        "C-ü" #'centaur-tabs-ace-jump
  )
)

;;;; TODO KEYWORDS

;; The :ui hl-todo module enables `global-hl-todo-mode' itself.
(map! :leader
      (:prefix "i"
       :desc "Todo" "t" #'hl-todo-insert))

;;;; NEOTREE

(defun pb/neotree-rename-node ()
  "Fixed version of neotree's 'neo-buffer--rename-node'"
  (interactive)
  (let* ((current-path (neo-buffer--get-filename-current-line))
         (buffer (find-buffer-visiting current-path))
         to-path
         msg)
    (unless (null current-path)
      (setq msg (format "Rename [%s] to: " (neo-path--file-short-name current-path)))
      (setq to-path (read-file-name msg (file-name-directory current-path)))
      (if (vc-registered current-path)
          (vc-rename-file current-path to-path)
        (progn
          (rename-file current-path to-path 1)
          (if buffer
              (with-current-buffer buffer
                (set-visited-file-name to-path nil t)))))
      (neo-buffer--refresh t)
      (message "Rename successful."))))

(defun pb/neotree-focused-p ()
  "Return t if NeoTree is the active window, nil otherwise."
  (and neo-global--window (eq (selected-window) neo-global--window)))

(defun pb/neotree-toggle-find-this-file()
  "Runs +neotree/find-this-file except when neotree is in focus.
   Otherwise closes neotree instead."
  (interactive)
  (require 'neotree)
  (if (pb/neotree-focused-p)
      (neotree-hide)
      (+neotree/find-this-file)))

;; Shortcut to toggle neotree view just with ü or SPC-e (as in NeoVim)
(map! :nv "ü" #'pb/neotree-toggle-find-this-file)
(map! :nv "Ü" #'neotree-hide)
(map! :leader :desc "Open Neotree" "e" #'pb/neotree-toggle-find-this-file)

(after! neotree
  ;; Make h and l not move the cursor in neotree but instead close or open directories.
  ;; The usual keybinds commented out below won't work well.
  ;; They will only work in insert mode in neotree for some reason.
  ;;   (map! :map 'evil-collection-neotree-maps "h" #'+neotree/collapse-or-up)
  ;;   (map! :map 'evil-collection-neotree-maps "l" #'+neotree/expand-or-open)
  ;; However, this works:
  (evil-collection-define-key 'normal 'neotree-mode-map
    "h" #'+neotree/collapse-or-up
    "l" #'+neotree/expand-or-open
    "r" #'pb/neotree-rename-node
    )

  ;; Update neotree whenever we switch buffers.
  (defun pb/refresh-neotree-h ()
    "Refresh NeoTree to display the current file's project if it does not already."
    (let* ((cur-buffer      (current-buffer))
           (cur-buffer-file (buffer-file-name cur-buffer))
           )
      ;; We refresh neotree only when all of the following conditions are met.
      ;; 1. The current buffer belongs to a file.
      ;; 2. Neotree is open.
      ;; 3. The current buffer is in a project. We use this condition
      ;;    to eliminate buffers like COMMIT_EDITMSG from magit that show a file
      ;;    but that file does not belong to a directory I want to show in neotree.
      ;; 4. Neotree is not already showing that buffer's project.
      (when (and cur-buffer-file
                 (neo-global--window-exists-p)
                 (projectile-project-root)
                 (not (neo-global--file-in-root-p cur-buffer-file))
                 )
        ;; (message "updateNeotree(%s)" cur-buffer-file)
        ;; Refresh neotree by:
        ;; 1. Explicitly changing the directory to the current project root because
        ;;    neotree sometimes picks the wrong root (chooses a subdirectory).
        (neotree-dir (doom-project-root))
        ;; 2. Opening our current file in neotree.
        (+neotree/find-this-file)
        ;; 3. Focusing the current buffer because +neotree/find-this-file switches
        ;;    focus to the neotree window.
        (select-window (get-buffer-window cur-buffer))
        )
      )
    )
  (add-hook 'doom-switch-buffer-hook #'pb/refresh-neotree-h)

    ;; hide some files in neotree
  (setq neo-hidden-regexp-list
        (append (list
                ;; latex aux files
                "\\.aux$"
                "\\.fdb_latexmk$"
                "\\.fls$"
                ;; "\\.log$"
                "\\.nav$"
                "\\.out$"
                "\\.snm$"
                "\\.synctex\\.gz$"
                "\\.toc$"
                "\\.vrb$"
                "\\.acn$"
                "\\.blg$"
                "\\.glo$"
                "\\.ist$"
                "\\.lof$"
                "\\.lot$"
                "\\.nto$"
                "\\.slnc$"
                "\\.tcc0$"
                "\\.tcc1$"
                "\\.tcc2$"
                "\\.tcc3$"
                "\\.tcc4$"
                "\\.tcc5$"
                "\\.wrt$"
                "\\.bcf$"
                "\\.synctex(busy)$"
                ;; agda build files
                "\\.agdai$"
                ;; python
                "__pycache__"
                ".mypy_cache"
                ;; MacOS
                "\\.DS_Store"
                )
        neo-hidden-regexp-list))
  (setq-default neo-show-hidden-files nil)
  )

;;;; RAINBOW MODE

;; Show color codes (e.g. #4078f2) in their color, in code, config files and
;; YAML (e.g. theme schemes). Not in other modes: there it colors text that only
;; looks like a color code (e.g. #123 or #add in notes and commit messages), and
;; it breaks the highlighting of special buffers like the org agenda.
(defun pb/rainbow-mode-h ()
  "Enable `rainbow-mode', except in Agda buffers.
rainbow-mode turns on font-lock, which agda2-mode must not use (see AGDA);
agda2-mode is a `prog-mode', so it would get it through `prog-mode-hook'."
  (unless (derived-mode-p 'agda2-mode)
    (rainbow-mode +1)))

(add-hook! '(prog-mode-hook conf-mode-hook yaml-mode-hook yaml-ts-mode-hook)
           #'pb/rainbow-mode-h)

;;;; DIRED

(setq dired-kill-when-opening-new-dired-buffer t)

;;;; OPENING EXTERNAL PROGRAMS

;; Open these file types in external programs instead of Emacs: with `open' on
;; macOS and `xdg-open' on Linux, which follows the system's default programs
;; (on NixOS defined in nix/modules/files.nix, see docs/DESKTOP.md).
(openwith-mode t)

(setq openwith-associations
      (let ((opener (if (eq system-type 'darwin) "open" "xdg-open")))
        (mapcar (lambda (extension)
                  (list (format "\\.%s\\'" extension) opener '(file)))
                '("pdf" "xlsx" "pptx" "docx" "ods" "odp" "odt" "numbers"))))

(defun pb/start-process (name &rest args)
  "Start the process called NAME with the given arguments ARGS.
   ARGS are variadic arguments (i.e., an inline list).
   On Linux, we use 'setsid' for opening external programs such that
   the new processes are not spawned as child processes of emacs.
   This makes the processes stay alive when we exit emacs / the emacs client.
   Otherwise, when we would close emacs / the emacs client, we would also
   kill all child processes, and hence any terminals or explorers we spawned.
   On Mac, setsid is not available."
  (let ((procspec (cons name args)))
    (unless (eq system-type 'darwin)
      (setq procspec (cons "setsid" procspec))
      )
    (message "%s" (mapconcat #'identity procspec " "))
    (apply #'start-process (cons name (cons nil procspec)))
    )
  )

(defun pb/open-terminal-here ()
  "Open a terminal at the current directory."
  (interactive)
  (pb/start-process "kitty" "--session" "launch-zsh.kitty"))

(defun pb/open-terminal-at-project-root ()
  "Open a terminal at the root of the current project.
Outside of a project, open it at the current directory."
  (interactive)
  (let* ((cur-buffer      (current-buffer))
         (cur-buffer-file (buffer-file-name cur-buffer))
         (dir             (if (and cur-buffer-file (projectile-project-root))
                              (doom-project-root)
                              "."
                            )
                          )
         )
    (pb/start-process "kitty" "--directory" dir "--session" "launch-zsh.kitty")))

(defun pb/open-explorer-here ()
  "Open the file manager at the current directory."
  (interactive)
  (if (eq system-type 'darwin)
      (pb/start-process "open" ".")
      (pb/start-process "thunar" ".")))

(defun pb/open-ranger-at (dir-string)
  "Open ranger in a new terminal at the directory DIR-STRING."
  (pb/start-process "kitty" "--directory" dir-string "--hold" "--session" "launch-ranger.kitty")
)

(defun pb/open-ranger-here ()
  "Open ranger in a new terminal at the current directory."
  (interactive)
  (pb/open-ranger-at ".")
  )

(map! :leader
      (:prefix "o"
               (:desc "Ranger here" "r" #'pb/open-ranger-here)
               (:desc "Explorer here" "e" #'pb/open-explorer-here)
               (:desc "Terminal at project root" "t" #'pb/open-terminal-at-project-root)
               (:desc "Terminal here" "T" #'pb/open-terminal-here)
               (:desc "Neotree" "n" #'+neotree/find-this-file)
               )
      )

;;;; MAGIT

(after! magit
  ;; Unbind this key so that we do not accidentally enter emacs state.
  (map! :map magit-mode-map :nv "C-z" nil)
  (setq magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1)
  )

;;;; MAGIT FOR MY DOTFILES

;; My dotfiles are a bare git repository: the git directory is ~/.myconfig.git
;; and the work tree is ~ (on the Linux machine only, see the README). Git
;; finds such a repository through GIT_DIR and GIT_WORK_TREE. Both are added to
;; the environment of every git process Magit starts in a directory that belongs
;; to the dotfiles: inside ~, but not inside another git repository. Nothing is
;; changed globally, so other repositories are not affected, no matter how
;; Magit is opened.

(defconst pb/dotfiles-git-dir (expand-file-name "~/.myconfig.git")
  "Git directory of my dotfiles, a bare repository.")

(defconst pb/dotfiles-work-tree (expand-file-name "~/")
  "Work tree of my dotfiles.")

(defvar pb/dotfiles-force nil
  "If non-nil, Magit uses the dotfiles repository in any directory.")

(defun pb/dotfiles-directory-p (&optional dir)
  "Return non-nil if DIR (default: `default-directory') belongs to my dotfiles.
That is, the dotfiles repository exists on this machine, and DIR is inside the
home directory but not inside another git repository."
  (let ((dir (or dir default-directory)))
    (and (not (file-remote-p dir))
         (file-directory-p pb/dotfiles-git-dir)
         (file-in-directory-p dir pb/dotfiles-work-tree)
         (not (locate-dominating-file dir ".git")))))

(defun pb/magit-dotfiles-environment-a (environment)
  "Add the dotfiles repository to the git ENVIRONMENT where it applies.
Used as advice on `magit-process-environment', which every git process that
Magit starts gets its environment from."
  (if (or pb/dotfiles-force (pb/dotfiles-directory-p))
      (append (list (concat "GIT_DIR=" pb/dotfiles-git-dir)
                    (concat "GIT_WORK_TREE=" pb/dotfiles-work-tree))
              environment)
    environment))

(advice-add 'magit-process-environment :filter-return
            #'pb/magit-dotfiles-environment-a)

(defun pb/dotfiles-status ()
  "Open Magit for my dotfiles, from any directory."
  (interactive)
  (unless (file-directory-p pb/dotfiles-git-dir)
    (user-error "There is no dotfiles repository at %s" pb/dotfiles-git-dir))
  (magit-status-setup-buffer pb/dotfiles-work-tree))

(defun pb/dotfiles-stage-buffer-file ()
  "Stage the file of the current buffer in my dotfiles, from any directory."
  (interactive)
  (unless (file-directory-p pb/dotfiles-git-dir)
    (user-error "There is no dotfiles repository at %s" pb/dotfiles-git-dir))
  (let ((pb/dotfiles-force t))
    (magit-stage-buffer-file)))

;;;; NIXOS

(defun pb/goto-nix-config-file ()
  "Opens my nix config."
  (interactive)
  (find-file "~/nix/configuration.nix"))


(defun pb/nixos-rebuild-switch ()
  "Opens a terminal, runs
   \='nix-os rebuild switch\=' (requires sudo)
   and shows the result."
  (interactive)
  (pb/start-process "kitty" "--hold" "--session" "launch-nix-rebuild.kitty"))


;;;; ORG

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/Documents/Notes/")

(after! org
  ;; TODO types
  (setq org-todo-keywords
        '((sequence "TODO(t)" "WAITING(w)" "|" "DONE(d)" "CANCELLED(c)")
          (sequence "|" "LOOP(l)" "🔁(L)") ;; These are reoccuring todos or events and have to determined ending.
          (sequence "[ ](T)" "[/](P)" "[?](W)" "|" "[X](D)" "[C](C)")))
  (setq org-todo-keyword-faces
        ;; TODO These faces do not exist in all themes. I can just set these to any color I like (maybe fetch from the particular theme
        '(("WAITING" . +org-todo-onhold)
          ("[/]" . +org-todo-active)
          ("[?]" . +org-todo-onhold)
          ("CANCELLED" . org-agenda-dimmed-todo-face)))

  ;; Capturing
  (setq org-refile-targets '(("Agenda.org" :maxlevel . 9)))
  (setq org-capture-templates
        '(("t" "todo" entry (file pb/org-capture-file)
           "* TODO %?\n - created on %U\n" :clock-resume t :empty-lines 1)
          ;; ("c" "note on current task" entry (clock)
          ;;  "* %?")
          ("n" "note" entry (file pb/org-capture-file) ;;(function +default/org-notes-headlines)
           "* Note taken on %U\n%?" :clock-resume t :empty-lines 1)
          ("m" "meeting" entry (file pb/org-capture-file)
           "* MEETING with %?\n%U" :clock-resume t :empty-lines 1)
          ))
)

;;;; ORG AGENDA

(defconst pb/org-agenda-directory (concat org-directory "Agenda/")
  "Directory of all my agenda files.")
(defconst pb/private-org-agenda-directory (concat pb/org-agenda-directory "Private/")
  "Directory of my private agenda files.")
(defconst pb/work-org-agenda-directory (concat pb/org-agenda-directory "Work/")
  "Directory of my work agenda files.")
(defconst pb/main-agenda-file (concat pb/private-org-agenda-directory "Agenda.org")
  "My private agenda.")
(defconst pb/work-agenda-file (concat pb/work-org-agenda-directory "Agenda.org")
  "My work agenda.")

(setq org-agenda-files (list pb/org-agenda-directory))
(setq org-icalendar-combined-agenda-file (concat pb/private-org-agenda-directory "org-agenda-export.ics"))
(setq org-agenda-scheduled-leaders '("🕰" "Sched.%2dx: "))
(defconst pb/org-capture-file (concat pb/private-org-agenda-directory "Capture.org")
  "Org file that captured todos, notes and meetings go to.")

(defun pb/open-main-agenda-file ()
  (interactive)
  (find-file pb/main-agenda-file))

(defun pb/open-work-agenda-file ()
  (interactive)
  (find-file pb/work-agenda-file))

(map! :leader (:desc "Agenda (Private)" "a" #'pb/open-main-agenda-file))
(map! :leader (:desc "Agenda (Work)"    "A" #'pb/open-work-agenda-file))

;;;; ORG CALDAV

;; Include my secret connection lisp file.
;; It sets the following variables:
;;   org-icalendar-timezone
;;   org-caldav-url
;;   org-caldav-calendar-id
;; The file is not in git, so it is missing on a new machine; then calendar
;; sync has no connection, but the rest of the config still loads.
(load! "secrets/org-caldav-connection.el" nil t)

(setq org-caldav-inbox (concat pb/private-org-agenda-directory "Inbox.org") ;; Org filename where new entries from calendar stored
      org-icalendar-include-todo 'all
      org-caldav-sync-todo t)
;; This ensures all org "deadlines" show up, and show up as due dates
(setq org-icalendar-use-deadline '(event-if-todo event-if-not-todo todo-due))
;; This ensures "scheduled" org items show up, and show up as start times
(setq org-icalendar-use-scheduled '(todo-start event-if-todo event-if-not-todo))
(setq org-icalendar-deadline-summary-prefix "[Deadline] ")
(setq org-icalendar-scheduled-summary-prefix "") ;; Do not put "S: " in front of every entry with a SCHEDULED.
(setq org-caldav-todo-percent-states
      '((0 "TODO") (0 "WAITING") (100 "DONE") (100 "CANCELLED")
        (100 "LOOP") (100 "🔁")
        (0 "[ ]") (50 "[/]") (0 "[?]") (100 "[X]")
      ))

(defun pb/set-org-caldav-files-to (filelist)
  (message "[SYNC] set org-caldav-files to %s" filelist)
  (setq org-caldav-files filelist))

(defun pb/org-caldav-files-full ()
  "Returns a list of all my org files relevant
for calendar synchronization.
The result value is meant to be used to set org-caldav-files to."
  ;; gather all files in my org directory, then remove ignored files
   (let ((org-files-for-caldav-sync (directory-files-recursively pb/private-org-agenda-directory ".*\\.org" t t)))
     (delete pb/org-capture-file org-files-for-caldav-sync) ;; remove captured todos from sync
     org-files-for-caldav-sync))

(defun pb/org-caldav-files-minimum ()
  "Returns a list of just the most recent / central
of my org files for calendar synchronization. The idea
is to speed up syncing by not syncing old, already synced
entries again, but just push the most recent changes.
The result value is meant to be used to set org-caldav-files to."
  (list
    pb/main-agenda-file
    (concat pb/private-org-agenda-directory "Events.org")
    ))

(defun pb/sync-org-agenda-to-calendar ()
  "Synchronizes the org entries from org-caldav-files to my calendar.
   Wraps org-caldav-sync with updating some
   internal state, and closing any org buffers
   opened by org-caldav-sync."
  ;; remember currently opened org buffers
  (let ((previously-open-org-buffers (doom-matching-buffers "\\.org"))
        )
    (message "[SYNC] Starting org-caldav sync")
    (message "[SYNC] Currently open buffers are: %s" previously-open-org-buffers)
    ;; run the actual syncing, catch any errors and store them in the "sync-error" variable
    (let ((sync-error
      (condition-case
         err
         (org-caldav-sync)
         (error err)
         )))
      ;; close all newly opened org buffers
      (message "[SYNC] Finished org-caldav sync. Killing new buffers...")
      (let* ((afterward-open-org-buffers (doom-matching-buffers "\\.org"))
             (new-org-buffers (seq-difference afterward-open-org-buffers previously-open-org-buffers))
             )
        (message "[SYNC] Killing buffers: %s" new-org-buffers)
        (dolist (e new-org-buffers)
          ;; `save-buffer' takes a prefix argument, not a buffer.
          (with-current-buffer e (save-buffer))
          (kill-buffer e)
          )
        )
      ;; report any errors that occurred during sync
      (when sync-error
        (message "[SYNC] %s" sync-error)
        )
      )
    )
  )

(defun pb/with-org-caldav-files (filelist body)
  "Temporarily sets org-caldav-files to FILELIST,
invokes BODY and then resets org-caldav-files to
its previous value."
  (require 'org-caldav)
  (let ((previous-org-caldav-files org-caldav-files))
    (pb/set-org-caldav-files-to filelist)
    (funcall body)
    (pb/set-org-caldav-files-to previous-org-caldav-files)
    ))

(defun pb/sync-org-agenda-to-calendar-full ()
  "Syncs all my org entries to the calendar."
  (interactive)
  (pb/with-org-caldav-files (pb/org-caldav-files-full)
    #'pb/sync-org-agenda-to-calendar))

(defun pb/sync-org-agenda-to-calendar-minimum ()
  "Syncs only the most recent org entries to my calendar.
Recentness is determined by being in my Agenda.org file or in my Events.org."
  (interactive)
  (require 'org-caldav)
  (let ((old-value org-caldav-delete-calendar-entries))
    (setq org-caldav-delete-calendar-entries 'never)
    (pb/with-org-caldav-files (pb/org-caldav-files-minimum)
      #'pb/sync-org-agenda-to-calendar)
    (setq org-caldav-delete-calendar-entries old-value)
    ))

(defun pb/sync-org-agenda-to-calendar-anew (sure)
  "Deletes the calendar entries and starts a new sync."
  (interactive (list (y-or-n-p "Are you sure to reset and restart calendar sync?")))
  (if sure
      (progn
        (require 'org-caldav)
        (pb/with-org-caldav-files (pb/org-caldav-files-full)
          (lambda ()
            (org-caldav-delete-everything "prefix")
            (pb/sync-org-agenda-to-calendar))))
      (message "Ok, I did nothing.")))

(after! org-caldav
  (setq org-caldav-delete-calendar-entries 'ask)
  (pb/set-org-caldav-files-to (pb/org-caldav-files-full))
  )

(defun pb/sync-git-repo (repo-dir)
  ;; (async-shell-command ;; <- alternatively use this one if you would like the window to not close so easily
  (compilation-start
   (concat
    (doom-path doom-user-dir "/sync-repo.sh")
    " "
    repo-dir)))

(defun pb/sync-org-agenda-to-git ()
  (interactive)
  (pb/sync-git-repo pb/private-org-agenda-directory))

(defun pb/sync-org-roam-to-git ()
  (interactive)
  (pb/sync-git-repo (expand-file-name org-roam-directory)))

;;;; ORG ROAM

;; do not ignore subdirectories that are ignored by .gitignore
;; https://org-roam.discourse.group/t/subdirectories-in-gitignore-are-not-picked-up-by-roam-db-sync/2628
(defun pb/org-roam-fd-ignored-files-a (args)
  "Add -I to the fd command of org-roam, so it also lists ignored files.
ARGS are the arguments of `org-roam--list-files-fd': (EXECUTABLE DIR). It is
an internal function, so if its arguments change, they are passed on as is."
  (pcase args
    (`(,exec ,path) (list (concat exec " -I") path))
    (_ args)))
(advice-add 'org-roam--list-files-fd :filter-args #'pb/org-roam-fd-ignored-files-a)

(defun pb/org-roam-open-page (str-pagename)
  "Open the org-roam page with the name STR-PAGENAME.
   The name should be given as a string."
  (interactive "sOrg-roam page: ")
  (require 'org-roam)
  (let ((node (org-roam-node-from-title-or-alias str-pagename)))
    (if node
      (org-roam-node-visit node)
      (user-error "There is no org roam node called \"%s\"!" str-pagename))))

(defun pb/org-roam-open-home-page ()
  "Open my org-roam home page."
  (interactive)
  (pb/org-roam-open-page "Home"))

(defun pb/org-roam-open-work-page ()
  "Open my org-roam home page for work."
  (interactive)
  (pb/org-roam-open-page "Work Home"))

(after! org-roam
  (setq org-roam-capture-templates
        '(
          ("d" "default" plain "%?"
           :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n")
           :unnarrowed t
           )
          ("w" "work" plain "%?"
           :target (file+head "work/%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n")
           :unnarrowed t
           )
          ("p" "private" plain "%?"
           :target (file+head "private/%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n")
           :unnarrowed t
           )
         ))
  )

(map! :leader
      :prefix "n" ;; "n" for "notes"
      (:desc "Find note"                  "f" #'org-roam-node-find) ;; "f" for "find"
      (:desc "Insert link to a note here" "i" #'org-roam-node-insert) ;; "i" for "insert"
      (:desc "New note"                   "n" #'org-roam-capture) ;; "n" for "note / new / new note"
      (:desc "Create alias"               "a" #'org-roam-alias-add) ;; "a" for "alias"
      (:desc "Promote heading to node"    "p" #'org-id-get-create) ;; "p" for "promote heading to node"
      (:desc "Open home page"             "h" #'pb/org-roam-open-home-page) ;; "h" for "home"
      (:desc "Open work home page"        "w" #'pb/org-roam-open-work-page) ;; "w" for "work"
      (:desc "Open work home page"        "H" #'pb/org-roam-open-work-page) ;; "H" to be symmetric to agenda keybindings
      (:desc "Sync roam git"              "s" #'pb/sync-org-roam-to-git)
      )
(map! :map doom-leader-insert-map "n" #'org-roam-node-insert) ;; "SPC i n" for "Insert Note"

;;;;;; PROGRAMMING and MARKUP LANGUAGES

;;;; AGDA

;; No font-lock in agda2-mode: Agda highlights the code itself after type
;; checking, and font-lock would re-highlight lazily, which needs the type
;; checker to run again (manually). agda2-mode turns font-lock off itself, but
;; `global-font-lock-mode' turns it on again after the mode starts, unless the
;; mode is excluded here. Other modes that turn font-lock on must be kept out
;; of Agda buffers, too: rainbow-mode does (see RAINBOW MODE).
(setq font-lock-global-modes '(not agda2-mode))

;; Which Agda: a project can bring its own Agda through direnv, with an .envrc
;; that contains `use nix' or `use flake' (on NixOS, nix-direnv caches it).
;; Envrc gives the project's buffers that environment, and agda2-mode starts
;; the agda process from the Agda buffer, so it uses that Agda. Projects
;; without an .envrc use the globally installed Agda.
;;
;; Which Agda mode: Agda only runs if its Emacs mode (agda2-mode) has exactly
;; its version, and Emacs can hold only one version of the mode at a time. So
;; Agda files are opened with `pb/agda-mode', which loads the Agda mode that
;; belongs to the file's Agda, and asks before replacing another loaded one.
;; The :lang agda module has the flag +local, so it does not install a fixed
;; version; it loads the mode of the global Agda at startup, if there is one.

(defun pb/direnv-environment (dir)
  "Return `process-environment' with DIR's .envrc applied.
Return nil if DIR has no .envrc, it is not allowed, or direnv is missing.
Like envrc, this uses `direnv export json', which prints the changes."
  (when (executable-find "direnv")
    (let ((default-directory dir))
      (with-temp-buffer
        (when (and (eq 0 (ignore-errors
                           (call-process "direnv" nil '(t nil) nil "export" "json")))
                   (> (buffer-size) 0))
          (goto-char (point-min))
          (let ((environment (copy-sequence process-environment)))
            (maphash (lambda (name value)
                       (setq environment
                             (setenv-internal environment name
                                              (and (stringp value) value) t)))
                     (json-parse-buffer :null-object nil))
            environment))))))

(defun pb/agda-locate-mode ()
  "Return the agda2.el of the Agda on `exec-path', or nil."
  (cl-some (lambda (command)
             (with-temp-buffer
               (and (ignore-errors
                      (eq 0 (apply #'call-process (car command) nil '(t nil) nil
                                   (cdr command))))
                    (let ((file (string-trim (buffer-string))))
                      (and (file-readable-p file) file)))))
           ;; Agda 2.8 and later locate their mode like this, older ones with
           ;; the agda-mode program.
           '(("agda" "--emacs-mode" "locate")
             ("agda-mode" "locate"))))

(defun pb/agda-load-mode (file)
  "Load the Agda mode whose agda2.el is FILE."
  (add-to-list 'load-path (file-name-directory file))
  (load file nil t)
  (require 'agda2-mode))

(defun pb/agda-unload-mode ()
  "Unload the loaded Agda mode and return the buffers that were in it.
These are the steps of Agda's own `agda2-set-program-version'."
  (let ((buffers (seq-filter (lambda (buffer)
                               (eq (buffer-local-value 'major-mode buffer)
                                   'agda2-mode))
                             (buffer-list))))
    (when buffers
      (with-current-buffer (car buffers)
        (ignore-errors (agda2-quit))))
    (dolist (buffer (list (bound-and-true-p agda2-info-buffer)
                          (bound-and-true-p agda2-debug-buffer)
                          (bound-and-true-p agda2-debug-buffer-name)))
      (when (and buffer (get-buffer buffer))
        (kill-buffer buffer)))
    (when (bound-and-true-p agda2-directory)
      (setq load-path (delete agda2-directory load-path)))
    (dolist (feature '(agda2-mode agda2 eri annotation agda-input
                       agda2-highlight agda2-abbrevs agda2-queue))
      (when (featurep feature)
        (unload-feature feature 'force)))
    buffers))

(defun pb/agda-warn-not-found (environment)
  "Explain in a warning why no Agda was found for the current directory.
ENVIRONMENT is what `pb/direnv-environment' returned for it."
  (let* ((dir (abbreviate-file-name default-directory))
         (envrc (locate-dominating-file default-directory ".envrc"))
         (reason
          (cond
           ((null envrc)
            (format-message "There is no .envrc. Add one with `use nix' (or \
`use flake') to the project and run `direnv allow' there, or install Agda \
globally."))
           ((not (executable-find "direnv"))
            (format-message "There is an .envrc in %s, but Emacs cannot find \
the direnv program." (abbreviate-file-name envrc)))
           ((null environment)
            (format-message "There is an .envrc in %s, but direnv did not \
load it. Run `direnv allow' there; `direnv status' shows why."
                            (abbreviate-file-name envrc)))
           (t
            (format-message "The .envrc in %s does not provide Agda: neither \
agda nor agda-mode are on its PATH. Check its nix setup."
                            (abbreviate-file-name envrc))))))
    (display-warning
     'agda
     (format-message "No Agda found for %s, so the file is opened without \
agda2-mode.\n%s\nAfterwards, reopen the file (M-x revert-buffer)." dir reason)
     :warning)))

(defun pb/agda-replace-mode (file)
  "Replace the loaded Agda mode with the one whose agda2.el is FILE.
Buffers that were in the old mode are switched to the new one."
  ;; Unloading the mode also removes its hook, which holds the settings of
  ;; `pb/customize-agda', so the hook is kept and restored.
  (let* ((hook (and (boundp 'agda2-mode-hook)
                    (default-value 'agda2-mode-hook)))
         (buffers (pb/agda-unload-mode)))
    (pb/agda-load-mode file)
    (set-default 'agda2-mode-hook hook)
    ;; Switch the buffers of the old mode to the new one, as Agda's own
    ;; version switch does. Each starts the agda process anew; Agda runs one
    ;; process at a time, so the last buffer (this file's) wins.
    (dolist (buffer buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (agda2-mode))))))

(defun pb/agda-mode ()
  "Enable `agda2-mode' with the Agda mode that belongs to this file's Agda.
If no Agda mode is loaded, load it. If one of another Agda is loaded, ask
before replacing it, as Agda does not run with the mode of another version.

The Agda is the one of the directory's .envrc, or the global one. Its
environment is used while the mode starts, as agda2-mode starts the agda
process right away; envrc applies it to the buffer only after that.

Without a usable Agda, the file is opened in `prog-mode' instead, and a
warning explains why: agda2-mode would only fail when starting agda."
  ;; Use the environment of the file's directory (its .envrc, through direnv)
  ;; for everything below. `let' binds the global values here, so the
  ;; temporary buffers of `pb/agda-locate-mode' and the new major mode see
  ;; them, too. Local values of this buffer would hide that binding, so they
  ;; are removed first; envrc sets them again once the major mode started.
  (kill-local-variable 'process-environment)
  (kill-local-variable 'exec-path)
  (let* ((environment (pb/direnv-environment default-directory))
         (process-environment (or environment process-environment))
         ;; Emacs finds programs through `exec-path', not through PATH, so
         ;; it gets the PATH of the environment, too.
         (exec-path (if environment
                        (append (parse-colon-path
                                 (getenv-internal "PATH" environment))
                                (list exec-directory))
                      exec-path))
         ;; The Agda mode (agda2.el) of the Agda in this environment, and
         ;; the directory of the Agda mode that is loaded now, if any.
         (file (pb/agda-locate-mode))
         (needed (and file (file-name-directory file)))
         (loaded (and (featurep 'agda2) (bound-and-true-p agda2-directory))))
    ;; Make sure the right Agda mode is loaded. The result says whether
    ;; agda2-mode can be enabled.
    (if (cond
         ;; No Agda in this environment: agda2-mode would fail.
         ((null needed)
          (pb/agda-warn-not-found environment)
          nil)
         ;; No Agda mode loaded yet: load the one of this Agda.
         ((null loaded)
          (pb/agda-load-mode file)
          t)
         ;; The loaded Agda mode is the one of this Agda.
         ((file-equal-p needed loaded)
          t)
         ;; The loaded one belongs to another Agda: replace it if allowed.
         ((y-or-n-p (format "This file needs the Agda mode in %s, but another \
one is loaded. Replace it? " (abbreviate-file-name needed)))
          (pb/agda-replace-mode file)
          t)
         ;; Not replaced: agda2-mode would fail with a version mismatch.
         (t
          (display-warning
           'agda
           (format-message "The loaded Agda mode (in %s) does not belong to \
this file's Agda (in %s), and Agda does not run with the mode of another \
version. So the file is opened without agda2-mode. Reopen it (M-x \
revert-buffer) to be asked again."
                           (abbreviate-file-name loaded)
                           (abbreviate-file-name needed))
           :warning)
          nil))
        ;; Enable agda2-mode, which starts the agda process right away.
        (agda2-mode)
      ;; Without a usable Agda, the file is still readable and editable.
      (prog-mode))))

;; agda2.el registers agda2-mode for these when it is loaded; that is undone
;; in `pb/customize-agda'.
(dolist (pattern '("\\.l?agda\\'" "\\.lagda\\.md\\'" "\\.lagda\\.tex\\'"))
  (add-to-list 'auto-mode-alist (cons pattern #'pb/agda-mode)))

(defun pb/agda-add-hole-pair-h ()
  "Make Agda holes, {! !}, a surround pair (key !) in the current buffer."
  (embrace-add-pair ?! "{!" "!}"))

(defun pb/agda-setup-buffer-h ()
  "Settings for every Agda buffer."
  (setq-local evil-shift-width 2)
  (activate-input-method "Agda"))

(defun pb/customize-agda ()
  "Configure the Agda mode. Runs whenever an Agda mode is loaded."
  (setq default-input-method "Agda")
  (add-hook 'agda2-mode-hook #'pb/agda-setup-buffer-h)
  ;; Add agda holes as evil-surround braces. The list of pairs is local to a
  ;; buffer, so the pair is added in every Agda buffer.
  (add-hook 'agda2-mode-hook #'pb/agda-add-hole-pair-h)
  ;; Agda files are opened with `pb/agda-mode' (see above).
  (setq auto-mode-alist (rassq-delete-all 'agda2-mode auto-mode-alist))
  ;; Make evil repeat (pressing .) ignore agda2-load.
  (evil-add-command-properties 'agda2-load :repeat 'ignore)

  (setq agda-input-user-translations `(
    ("ot"   . ("←"))
    ("==>"  . ("⇛"))
    ("nat"  . ("ℕ"))
    ("o="   . ("≗")) ;; I always misstype this.
    ("pand"   . ("∧"))
    ("por"   . ("∨"))
    ("pimplies"   . ("⇒"))
    ("pequiv"   . ("⇔"))

    ;; ("king" . ("♚" "♔"))
    ;; ("queen" . ("♛" "♕"))
    ;; ("rook" . ("♜" "♖"))
    ;; ("bishop" . ("♝" "♗"))
    ;; ("knight" . ("♞" "♘"))
    ;; ("pawn" . ("♟" "♙"))

    ;; ("kingb" . ("♚"))
    ;; ("queenb" . ("♛"))
    ;; ("rookb" . ("♜"))
    ;; ("bishopb" . ("♝"))
    ;; ("knightb" . ("♞"))
    ;; ("pawnb" . ("♟"))

    ;; ("kingw" . ("♔"))
    ;; ("queenw" . ("♕"))
    ;; ("rookw" . ("♖"))
    ;; ("bishopw" . ("♗"))
    ;; ("knightw" . ("♘"))
    ;; ("pawnw" . ("♙"))
  ))
)

(after! agda2
  (pb/customize-agda))

;;;; LEAN

;; Lean 4 comes from the :lang lean module (with +lsp): nael-mode, which uses
;; eglot like the other languages. Proof goals at point are shown through ElDoc,
;; briefly in the echo area and fully with C-h . (`eldoc-doc-buffer').
;; The language server is `lake serve'. Lean and lake come from elan, installed
;; globally (NixOS: nix/configuration.nix, macOS: Homebrew), which installs the
;; Lean version of each project's lean-toolchain file on first use. A project
;; can bring its own Lean through an .envrc (`use nix' or `use flake') instead;
;; envrc applies it before eglot starts, so nothing else is needed for that.

;;;; HASKELL

(after! haskell
 (map!
   :localleader
   :map haskell-mode-map
   (:desc "Check current buffer" "l" #'haskell-process-load-file)
 )
)

;;;; MARKDOWN

(after! markdown-mode
  (setq markdown-command "pandoc --standalone --embed-resource -c ~/.config/pandoc/github-markdown.css -f gfm+tex_math_dollars -t html5")
  (map! :map markdown-mode-map
        :localleader
        "v" #'markdown-preview)) ;; also bind preview to "<localleader> v" similar for viewing in latex

;;;; EGLOT

;; Use emacs-lsp-booster (the +booster flag of :tools lsp) only to buffer the
;; communication with the language servers. On Emacs 29, Doom also lets it
;; translate the servers' JSON into byte code, which eglot-booster reads with
;; `read'. That broke every non-ASCII character in the servers' answers, e.g.
;; the arrow in Lean goals showed as \342\206\222: jsonrpc receives the answers
;; as raw bytes, because its JSON parser decodes UTF-8 itself, but `read' does
;; not. eglot-booster is archived upstream, so this will not be fixed there.
;; Doom sets this variable right before it enables eglot-booster, when eglot
;; loads; so it is set again once eglot-booster is loaded, before the mode is on.
;; Doom uses eglot-booster on Emacs older than 30 only, so only there is this
;; needed.
(when (< emacs-major-version 30)
  (after! eglot-booster
    (setq eglot-booster-io-only t)))

;;;; PYTHON

;; The virtual environment of a project comes from its .envrc (direnv, see the
;; `direnv' module). Envrc gives the buffers of a project their own environment
;; and applies it before the language server starts; it restarts the server when
;; the environment changes. Doom's +uv flag is deliberately not used: it runs
;; `uv-mode-set' whenever a python buffer is shown, which changes PATH and
;; VIRTUAL_ENV with `setenv' and sets `python-shell-virtualenv-root' globally.
;; Envrc builds the environment of every buffer on top of the global one, so
;; the virtual environment of the first project leaked into all other projects.
;; Likewise, +pyright is not used: it only configures lsp-mode, not eglot.
;;
;; The python module (+lsp) starts the language server itself, no hook needed.
;; This only chooses the server: pyright, or ty if pyright is not installed.
(set-eglot-client! '(python-mode python-ts-mode)
                   '("pyright-langserver" "--stdio")
                   '("ty" "server"))

;; Without +uv, uv.lock is not recognized as toml.
(add-to-list 'auto-mode-alist '("/uv\\.lock\\'" . conf-toml-mode))

;;;; JAVA

(add-hook! 'java-mode-hook
  (setq c-basic-offset 4)
  ;; customize indentation
  (c-set-offset 'arglist-cont-nonempty '+)
  (c-set-offset 'arglist-intro '+)
  (c-set-offset 'arglist-close '0)
  (c-set-offset 'statement-cont '+)
  (c-set-offset 'case-label '+)
  )

;;;; WGSL

;; Where to get the WGSL grammar. wgsl-ts-mode is written for this grammar.
(after! treesit
  (add-to-list 'treesit-language-source-alist
               '(wgsl "https://github.com/szebniok/tree-sitter-wgsl")))

;; Prefer the tree-sitter mode when the grammar is installed.
(when (and (fboundp 'treesit-ready-p)
           (treesit-ready-p 'wgsl t))   ; t = don't warn if it's missing
  (add-to-list 'major-mode-remap-alist '(wgsl-mode . wgsl-ts-mode)))

(defun pb/wgsl-ensure-grammar-h ()
  "Offer to install the WGSL tree-sitter grammar, then switch to `wgsl-ts-mode'."
  (when (and (treesit-available-p)
             (not (treesit-language-available-p 'wgsl))
             (y-or-n-p "Install the tree-sitter grammar for WGSL? "))
    (treesit-install-language-grammar 'wgsl)
    (add-to-list 'major-mode-remap-alist '(wgsl-mode . wgsl-ts-mode))
    (wgsl-ts-mode)))

(add-hook 'wgsl-mode-hook #'pb/wgsl-ensure-grammar-h)

;;;; LATEX

;; TODO: We do not have to always load latex?
;; (require 'latex)
(add-to-list 'auto-mode-alist '("\\.tikz\\'" . latex-mode))
(setq-default TeX-master nil) ;; this will make auctex ask me which file is master whenever I open a tex file
(after! latex
  ;; Make evince and ocular known to the LaTeX module
  ;; Use okular to view build pdfs.
  ;; (setq TeX-view-program-selection '((output-pdf "Okular")))
  ;; Use evince to view build pdfs.

  (if (eq system-type 'darwin)
    (setq TeX-view-program-selection '((output-pdf "open")))
    (setq TeX-view-program-selection '((output-pdf "xdg-open"))))
  (setq TeX-newline-function #'electric-indent-just-newline)
  ;; (electric-indent-local-mode)

  (map!
   (:map (latex-mode-map LaTeX-mode-map)
    :localleader
    ;; (:desc "Compile" "l" #'TeX-command-run-all)
    (:desc "Compile (latexmk)" "L" #'pb/run-latexmk)
    ;; (:desc "Recompile" "l" #'recompile)
    (:desc "Compile (Make)" "l" #'+make/run)
    ;; (:desc "Compile" "L" #'compile)
    ;; (:desc "Compile" "L" #'+make/run)
    (:desc "Set Master File" "a" #'TeX-master-file-ask)
    (:desc "Next Error" "e" #'TeX-next-error)
    (:desc "View PDF" "v" #'TeX-view)
    (:desc "Compilation Log" "o" #'TeX-recenter-output-buffer)
    (:desc "Close Environment" "E" #'LaTeX-close-environment)
    ;; (:desc "\\item" "i" #'LaTeX-insert-item)
   )
  )
  )

(defun pb/demolish-tex-help ()
  (interactive)
  (if (get-buffer "*TeX Help*") ;; Tests if the buffer exists
      (progn ;; Do the following commands in sequence
        (if (get-buffer-window (get-buffer "*TeX Help*")) ;; Tests if the window exists
            (delete-window (get-buffer-window (get-buffer "*TeX Help*")))
          ) ;; That should close the window
        (kill-buffer "*TeX Help*") ;; This should kill the buffer
        )
    )
  )

(setq TeX-process-asynchronous nil
      TeX-source-correlate-mode t
      TeX-source-correlate-method 'synctex
      TeX-PDF-mode t
      )

;; Refresh the PDF buffer after compilation
;; We need the following only if we watch the pdf within emacs.
;; (add-hook 'TeX-after-compilation-finished-functions #'TeX-revert-document-buffer)

(defun pb/run-latexmk ()
  (interactive)
  (let ((TeX-save-query nil)
        (master-file (TeX-master-file nil nil t))
        (master-buffer (current-buffer)))
    (TeX-save-document "")
    ;; (TeX-command-run-all nil)
    (TeX-run-TeX "latexmk"
                 ;; (TeX-command-expand "make")
                 (TeX-command-expand "latexmk -pdflatex='pdflatex --file-line-error --synctex=1 --shell-escape' -pdf -interaction=nonstopmode %s")
                 master-file)
    ;; FIXME: For the condition, there actually exists the following function but it didnt work for some reason.
    ;;        (TeX-error-report-has-errors-p)
    (if (plist-get TeX-error-report-switches (intern master-file))
        (progn
          (TeX-next-error)
          (minibuffer-message "[ERROR] latexmk exited with errors")
          )
        (progn
          (with-current-buffer master-buffer
            (TeX-view))
          (pb/demolish-tex-help)
          (minibuffer-message "[SUCCESS] latexmk done")
          )
        )
    ))

;; from https://stackoverflow.com/questions/2477195/latex-indentation-formatting-in-emacs
;; to get 2 spaces indentation in evironments
(setq LaTeX-item-indent 0)

;; TODO Activate todo minor mode in latex major mode
;; (hl-todo-mode)

;;;; At the very last run any additional dynamic config ;;;;

;; This will dynamically run the code in $DOOMDIR/dynamic-args.el
;; on startup and whenever a client connects.
;; Also see my ~/.emacsrc.
(defun pb/load-dynamic-args (&optional frame)
  "Load my custom emacs lisp arguments on startup."
  (progn
    (if (equal frame nil)
      (message "[Server/Standalone Started] Loading dynamic-args.el")
      (message "[Client Connected] Loading dynamic-args.el"))
    (load! "dynamic-args")
  ))

;;;; Dynamic Args

;; Evaluate immediately for server/standalone emacs.
(pb/load-dynamic-args)
;; Register a hook for future clients.
(add-hook! 'after-make-frame-functions #'pb/load-dynamic-args)
