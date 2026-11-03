{
  pkgs,
  lib,
  config,
  osConfig,
  flake,
  ...
}:

let
  inherit (flake) inputs;
  inherit (inputs) minimal-emacs-d;
in
{
  imports = [
    ./consult.nix
    ./dape.nix
    ./denote.nix
    ./elfeed.nix
    ./rust.nix
    ./typescript.nix
    ./org-mode.nix
    ./tree-sitter.nix
  ];

  home.packages =
    with pkgs;
    lib.optionals (stdenv.hostPlatform.system == "x86_64-linux") [
      samba # for tramp
      mermaid-cli
    ]
    ++ [
      pkgs.rassumfrassum
      pkgs.nerd-fonts.fira-code
    ];

  programs.emacs = {
    enable = true;
    package = pkgs.emacs-nox;

    init = {
      enable = true;
      checkGeneratedConfig = true;
      recommendedGcSettings = false;

      prelude = builtins.readFile "${minimal-emacs-d}/init.el";
      earlyInit =
        (builtins.readFile "${minimal-emacs-d}/early-init.el")
        + "\n"
        + ''
          (defconst dw/is-termux (getenv "ANDROID_ROOT"))

          ;; list font families with `fc-list : family`
          (set-frame-font "FiraCode Nerd Font" nil t)
          (set-face-attribute 'default nil
                              :font "FiraCode Nerd Font"
                              :height 113)
          (add-hook
           'after-make-frame-functions
           (lambda (frame)
             (with-selected-frame frame
               (set-frame-font "FiraCode Nerd Font" nil t)
               (set-face-attribute 'default frame
                                   :font "FiraCode Nerd Font"
                                   :height 113))))

          ;; Add to your init.el before loading nix-ts-mode
          (setq treesit-font-lock-level 4)

          ;; When Delete Selection mode is enabled, typed text replaces the selection
          ;; if the selection is active.
          (delete-selection-mode 1)

          ;; Paren match highlighting
          (add-hook 'after-init-hook #'show-paren-mode)

          ;; Track changes in the window configuration, allowing undoing actions such as
          ;; closing windows.
          (add-hook 'after-init-hook #'winner-mode)

          ;; Window dividers separate windows visually. Window dividers are bars that can
          ;; be dragged with the mouse, thus allowing you to easily resize adjacent
          ;; windows.
          ;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Window-Dividers.html
          (add-hook 'after-init-hook #'window-divider-mode)

          ;; Constrain vertical cursor movement to lines within the buffer
          (setq dired-movement-style 'bounded-files)

          ;; Dired buffers: Automatically hide file details (permissions, size,
          ;; modification date, etc.) and all the files in the `dired-omit-files' regular
          ;; expression for a cleaner display.
          (add-hook 'dired-mode-hook #'dired-hide-details-mode)

          ;; Hide files from dired
          (setq dired-omit-files (concat "\\`[.]\\'"
                                         "\\|\\(?:\\.js\\)?\\.meta\\'"
                                         "\\|\\.\\(?:elc|a\\|o\\|pyc\\|pyo\\|swp\\|class\\)\\'"
                                         "\\|^\\.DS_Store\\'"
                                         "\\|^\\.\\(?:svn\\|git\\)\\'"
                                         "\\|^\\.ccls-cache\\'"
                                         "\\|^__pycache__\\'"
                                         "\\|^\\.project\\(?:ile\\)?\\'"
                                         "\\|^flycheck_.*"
                                         "\\|^flymake_.*"))
          (add-hook 'dired-mode-hook #'dired-omit-mode)

          ;; dired: Group directories first
          (with-eval-after-load 'dired
            (let ((args "--group-directories-first -ahlv"))
              (when (or (eq system-type 'darwin) (eq system-type 'berkeley-unix))
                (if-let* ((gls (executable-find "gls")))
                    (setq insert-directory-program gls)
                  (setq args nil)))
              (when args
                (setq dired-listing-switches args))))

          ;; Enables visual indication of minibuffer recursion depth after initialization.
          (add-hook 'after-init-hook #'minibuffer-depth-indicate-mode)

          ;; Configure Emacs to ask for confirmation before exiting
          (setq confirm-kill-emacs 'y-or-n-p)

          (global-set-key (kbd "C-S-d") #'duplicate-dwim)

          (defun my/save-without-formatting ()
            (interactive)
            (let ((before-save-hook nil))
              (save-buffer)))

          (global-set-key (kbd "C-x M-s") #'my/save-without-formatting)

          (setq completion-eager-update t)
          (setq completion-eager-display 'auto)
          (setq minibuffer-visible-completions 'up-down)
          (setq eldoc-help-at-pt t)
        '';
      postlude = ''
        (setq custom-file (locate-user-emacs-file "custom.el"))
        (load custom-file 'noerror)
      '';

      usePackage = {
        # logview.enable = true;

        ast-grep = {
          enable = true;
          extraPackages = [
            pkgs.ast-grep
          ];
        };

        benchmark-init = {
          enable = false;
          earlyInit = ''
            (require 'benchmark-init)
            (benchmark-init/activate)
          '';
        };

        space-tree = {
          enable = true;
          package = _epkgs: pkgs.emacsPackages.space-tree;
          bind = {
            "M-1" = "space-tree-to-1";
            "M-2" = "space-tree-to-2";
            "M-3" = "space-tree-to-3";
            # "M-a" = "space-tree-sub-1";
            # "M-b" = "space-tree-sub-2";
            # "M-c" = "space-tree-sub-3";
          };
          config = ''
            (space-tree-init)

            (with-eval-after-load 'doom-modeline
              (doom-modeline-def-segment space-tree
                (space-tree-modeline-lighter))

              (doom-modeline-add-segment 'space-tree 'major-mode :before))
          '';
        };

        journalctl-mode = {
          enable = true;
          defer = true;
          command = [ "journalctl-mode" ];
        };

        eww.enable = true;

        org-remark-global-tracking = {
          enable = true;
          hook = [ "(after-init . org-remark-global-tracking-mode)" ];
        };

        org-remark-eww = {
          enable = true;
          after = [
            "eww"
          ];
          config = ''
            (org-remark-eww-mode +1)
          '';
        };

        org-remark = {
          enable = true;
          bind = {
            "C-c n m" = "org-remark-mark";
            "C-c n l" = "org-remark-mark-line";
          };
          bindLocal = {
            org-remark-mode-map = {
              "C-c n o" = "org-remark-open";
              "C-c n ]" = "org-remark-view-next";
              "C-c n [" = "org-remark-view-prev";
              "C-c n r" = "org-remark-remove";
              "C-c n d" = "org-remark-delete";
            };
          };
        };

        project = {
          enable = true;
          defer = 1;
          command = [
            "project-find-file"
            "project-switch-to-buffer"
            "project-switch-project"
          ];
          custom = {
            "project-mode-line" = "t";
            "project-kill-buffers-display-buffer-list" = "t";
          };
          config = lib.optionalString config.programs.jujutsu.enable ''
            (add-to-list 'project-vc-extra-root-markers ".jj")
          '';
        };

        consult-project-extra = {
          enable = true;
          custom = {
            "consult-project-function" = "#'consult-project-extra-project-fn";
          };
          bind = {
            "C-c p f" = "consult-project-extra-find";
            "C-c p o" = "consult-project-extra-find-other-window";
          };
        };

        jinx = {
          enable = true;
          hook = [
            "(emacs-startup . global-jinx-mode)"
          ];
          bind = {
            "M-$" = "jinx-correct";
            "C-M-$" = "jinx-languages";
          };
          custom = {
            "jinx-languages" = ''"fr_CA en_CA"'';
          };
          config = ''
            ;; Documentation comments can share a face with string docstrings.
            (setf (alist-get 'prog-mode jinx-include-faces)
                  '(font-lock-comment-face font-lock-doc-face))
            (defun bbigras/jinx-skip-non-comments (pos)
              "Skip text outside comments in programming modes at POS."
              (and (derived-mode-p 'prog-mode)
                   (not (nth 4 (save-excursion (syntax-ppss pos))))))
            (add-hook 'jinx--predicates #'bbigras/jinx-skip-non-comments)
          '';
        };

        p-search = {
          enable = true;
          defer = true;
          command = [ "p-search" ];
          config = ''
            (require 'p-search-x-denote)
          '';
        };

        agent-shell = {
          enable = true;
          config = ''
            (setopt agent-shell-file-completion-enabled t)
          '';
        };

        dock = {
          enable = true;
          defer = true;
          command = [ "dock-set-needs-attention" ];
          init = ''
            (add-hook 'compilation-finish-functions
                       (lambda (_buf _msg) (dock-set-needs-attention)))
          '';
        };

        dired = {
          enable = true;
          earlyInit = ''
            (require 'dired-x)
            (require 'wdired)
            (require 'hl-line)
            (require 'mouse)
            (require 'image-dired)
            (require 'image-dired-dired)
          '';
          extraPackages = [
            pkgs.imagemagick
          ];
          bindLocal = {
            dired-mode-map = {
              "M-o" = "dired-omit-mode";
              "E" = "wdired-change-to-wdired-mode";
              "M-n" = "dired-next-dirline";
              "M-p" = "dired-prev-dirline";
              "]" = "dired-next-subdir";
              "[" = "dired-prev-subdir";
              "A-M-<mouse-1>" = "browse-url-of-dired-file";
              "<backtab>" = "dired-prev-subdir";
              "TAB" = "dired-next-subdir";
              "M-j" = "dired-goto-subdir";
              ";" = "image-dired-dired-toggle-marked-thumbs";
            };
            image-dired-thumbnail-mode-map = {
              "n" = "image-dired-display-next";
              "p" = "image-dired-display-previous";
            };
          };
          config = ''
            (add-hook 'dired-mode-hook 'hl-line-mode)
            (add-hook 'dired-mode-hook 'context-menu-mode)
            (add-hook 'dired-mode-hook 'dired-async-mode)
            (add-hook
             'dired-mode-hook
             (lambda ()
               (setq-local mouse-1-click-follows-link 'double)))
          '';
        };

        dired-subtree = {
          enable = true;
          after = [
            "dired"
          ];
          bindLocal = {
            dired-mode-map = {
              "<tab>" = "dired-subtree-toggle";
              "<backtab>" = "dired-subtree-cycle";
            };
          };
          custom = {
            "dired-subtree-use-backgrounds" = "nil";
            "dired-subtree-line-prefix" = ''"    "'';
          };
        };

        ghostel = {
          enable = true;
          bind = {
            "C-x m" = "ghostel";
          };
          bindLocal = {
            ghostel-semi-char-mode-map = {
              "<f7>" = "org-clock-goto";
              "C-s" = "consult-line";

              "C-k" = "my/ghostel-send-C-k-and-kill";

              # I'm used to go up/down the shell history with M-n/p from eshell
              # Simulate this behavior in ghostel by sending C-p and C-n
              "M-p" = ''(lambda () (interactive) (ghostel-send-key "p" "ctrl"))'';
              "M-n" = ''(lambda () (interactive) (ghostel-send-key "n" "ctrl"))'';

            };
            project-prefix-map = {
              "m" = "ghostel-project";
              "M" = "ghostel-project-list-buffers";
            };
          };
          config = ''
              (defun my/ghostel-send-C-k-and-kill ()
                "Send `C-k' to ghostel.
            Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
                (interactive)
                (kill-ring-save (point) (line-end-position))
                (ghostel-send-key "k" "ctrl"))

              (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
              (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
              (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))
          '';
        };

        ghostel-eshell = {
          enable = true;
          hook = [
            "(eshell-load-hook . ghostel-eshell-visual-command-mode)"
          ];
        };

        ghostel-compile = {
          enable = true;
          hook = [
            "(after-init . ghostel-compile-global-mode)"
          ];
        };

        ghostel-comint = {
          enable = true;
          hook = [
            "(after-init . ghostel-comint-global-mode)"
          ];
        };

        casual-suite = {
          enable = true;
          after = [
            "org-agenda"
          ];
          bind = {
            "C-o" = "casual-editkit-main-tmenu";

            "C-c w" = "casual-editkit-windows-tmenu";
            "C-c r" = "casual-editkit-rectangle-tmenu";
            "C-c g" = "casual-editkit-registers-tmenu";
            "C-c p" = "casual-editkit-project-tmenu";
          };
          bindLocal = {
            bookmark-bmenu-mode-map = {
              "C-o" = "casual-bookmarks-tmenu";
              "J" = "bookmark-jump";
            };
            calc-mode-map."C-o" = "casual-calc-tmenu";
            css-mode-map."M-m" = "casual-css-tmenu";
            csv-mode-map."M-m" = "casual-csv-tmenu";
            dired-mode-map = {
              "C-o" = "casual-dired-tmenu";
              "s" = "casual-dired-sort-by-tmenu";
              "/" = "casual-dired-search-replace-tmenu";
            };
            ediff-mode-map."C-o" = "casual-ediff-tmenu";
            isearch-mode-map."C-o" = "casual-isearch-tmenu";
            org-agenda-mode-map = {
              "C-o" = "casual-agenda-tmenu";
              "M-j" = "org-agenda-clock-goto";
              "J" = "bookmark-jump";
            };
            org-mode-map."M-m" = "casual-org-tmenu";
            org-table-fedit-map."M-m" = "casual-org-table-fedit-tmenu";
            reb-lisp-mode-map."C-o" = "casual-re-builder-tmenu";
            reb-mode-map."C-o" = "casual-re-builder-tmenu";
            symbol-overlay-map."C-o" = "casual-symbol-overlay-tmenu";

            compilation-mode-map."C-o" = "casual-compile-tmenu";
            grep-mode-map."C-o" = "casual-compile-tmenu";

            compilation-mode-map = {
              "k" = "compilation-previous-error";
              "j" = "compilation-next-error";
              "o" = "compilation-display-error";
              "[" = "compilation-previous-file";
              "]" = "compilation-next-file";
            };

            grep-mode-map = {
              "k" = "compilation-previous-error";
              "j" = "compilation-next-error";
              "o" = "compilation-display-error";
              "[" = "compilation-previous-file";
              "]" = "compilation-next-file";
            };

            html-ts-mode-map."M-m" = "casual-html-tmenu";
            html-ts-mode-map."C-c m" = "casual-html-tags-tmenu";
            image-mode-map."C-o" = "casual-image-tmenu";

            ibuffer-mode-map = {
              "C-o" = "casual-ibuffer-tmenu";
              "F" = "casual-ibuffer-filter-tmenu";
              "s" = "casual-ibuffer-sortby-tmenu";
              "{" = "ibuffer-backwards-next-marked";
              "}" = "ibuffer-forward-next-marked";
              "[" = "ibuffer-backward-filter-group";
              "]" = "ibuffer-forward-filter-group";
              "$" = "ibuffer-toggle-filter-group";
              "<double-mouse-1>" = "ibuffer-visit-buffer";
              "M-<double-mouse-1>" = "ibuffer-visit-buffer-other-window";
            };
          };

          # https://kickingvegas.github.io/casual/Ediff-Install.html
          config = ''
            (casual-ediff-install)
            (setq ediff-keep-variants nil
                  ediff-window-setup-function 'ediff-setup-windows-plain
                  ediff-split-window-function 'split-window-horizontally)

            (require 'hl-line)
            (add-hook 'bookmark-bmenu-mode-hook #'hl-line-mode)
            (add-hook 'ibuffer-mode-hook #'hl-line-mode)
            (add-hook 'ibuffer-mode-hook #'ibuffer-auto-mode)

            ;; disable line wrap
            (add-hook 'csv-mode-hook
                      (lambda ()
                        (visual-line-mode -1)
                        (toggle-truncate-lines 1)))

            ;; auto detect separator
            (add-hook 'csv-mode-hook #'csv-guess-set-separator)
            ;; turn on field alignment
            (add-hook 'csv-mode-hook #'csv-align-mode)
          '';
        };

        # inter-present-mode = {
        #   enable = true;
        #   package = _epkgs: pkgs.emacsPackages.inter-present-mode;
        #   command = [
        #     "inter-present-mode"
        #   ];
        #   # bindLocal = {
        #   #   emo-map."C-s" = "(lambda () (interactive) (inter-present-mode 'toggle))";
        #   # };
        #   config = ''
        #     (keymap-local-unset "C-z")
        #     (setopt inter-present-mode-keymap-prefix "C-z"
        #       inter-present-mode-face-height 280
        #       inter-present-mode-start-heading t)
        #   '';
        # };

        kele = {
          enable = true;
          defer = true;
          command = [
            "kele-mode"
            "kele-get"
          ];
        };

        eglot-multi-preset = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.eglot-multi-preset;
          extraPackages = with pkgs; [
            tailwindcss-language-server
            vscode-langservers-extracted
          ];
          config = ''
            (eglot-multi-preset-mode 1)
            ;; Preset mode replaces Eglot's default workspace configuration, so
            ;; nil otherwise receives null and repeatedly prompts to fetch flake inputs.
            (defun my/eglot-workspace-configuration (server)
              (let* ((config (eglot-multi-preset--workspace-configuration-function server))
                     (nil-config '(:nix (:flake (:autoArchive t)))))
                (cond
                 ((and (consp (car-safe config))
                       (not (or (assoc :nil config) (assoc 'nil config)
                                (assoc "nil" config))))
                  (append config (list (cons :nil nil-config))))
                 ((and (not (consp (car-safe config)))
                       (not (plist-member config :nil)))
                  (append config (list :nil nil-config)))
                 (t config))))
            (setq-default eglot-workspace-configuration #'my/eglot-workspace-configuration)
          '';
        };

        syncthing.enable = true;

        treesit-sexp = {
          enable = false;
          package = _epkgs: pkgs.emacs.pkgs.treesit-sexp;
          config = ''
            (global-treesit-sexp-mode 1)
          '';
        };

        excali = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.excali-mode;
          defer = true;
          command = [
            "excali-open"
            "excali-new"
          ];
        };

        excali-board = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.excali-mode;
          command = [
            "excali-board-new"
            "excali-board-open"
            "excali-board-add-heading"
            "excali-board-from-scene"
            "excali-board-return"
          ];
          init = ''
            (setq excali-board-vaults
                  '(("Personal" . "~/Documents/notes/")
                    ("Work" . "~/Documents/work/")
                    ("Research" . "~/Documents/research/")))
          '';
        };

        just-ts-mode.enable = true;

        git-modes.enable = true;

        wizard = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.wizard;
        };

        majutsu = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.majutsu;
          bind = {
            "C-x v s" = "majutsu";
            "C-x v d" = "majutsu-diff-dwim";
            "C-x v n" = "majutsu-new-dwim";
          };
          config = ''
            (setq majutsu-confirm-critical-actions t)
            (setq majutsu-diff-refine-hunk t)
          '';
        };

        majutsu-forge = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.majutsu;
          config = ''
            (add-to-list 'exec-path "${lib.makeBinPath [ pkgs.git ]}")
          '';
          extraPackages = with pkgs; [
            # gh
            git
          ];
        };

        # combobulate = {
        #   enable = true;
        #   package = _epkgs: pkgs.emacsPackages.combobulate;
        #   config = ''
        #     ;; You can customize Combobulate's key prefix here.
        #     ;; Note that you may have to restart Emacs for this to take effect!
        #     (setq combobulate-key-prefix "C-c o")

        #     ;; Optional, but recommended.
        #     ;;
        #     ;; You can manually enable Combobulate with `M-x
        #     ;; combobulate-mode'.
        #     :hook ((python-ts-mode . combobulate-mode)
        #            (js-ts-mode . combobulate-mode)
        #            (css-ts-mode . combobulate-mode)
        #            (rust-ts-mode . combobulate-mode)
        #            (yaml-ts-mode . combobulate-mode)
        #            (typescript-ts-mode . combobulate-mode)
        #            (tsx-ts-mode . combobulate-mode))
        #   '';
        # };

        disproject = {
          enable = true;
          bindLocal = {
            ctl-x-map."p" = "disproject-dispatch";
          };
        };

        pulsar = {
          enable = true;
          hook = [ "(after-init . pulsar-global-mode)" ];
          config = ''
            (add-hook 'next-error-hook #'pulsar-pulse-line)
            (add-hook 'minibuffer-setup-hook #'pulsar-pulse-line-blue)

            ;; integration with the `consult' package:
            (add-hook 'consult-after-jump-hook #'pulsar-recenter-top)
            (add-hook 'consult-after-jump-hook #'pulsar-reveal-entry)
          '';
        };

        dashboard = {
          enable = true;
          config = ''
            (setq dashboard-projects-backend 'project-el)
            (setq dashboard-items '((recents   . 5)
                                    (bookmarks . 5)
                                    (projects  . 5)
                                    (agenda    . 5)
                                    (registers . 5)))
            (setq dashboard-week-agenda t)
            (dashboard-setup-startup-hook)
          '';
        };

        # sqlformat = {
        #   enable = true;
        #   config = ''
        #     (setq sqlformat-command 'pgformatter)
        #   '';
        # };

        # activities = {
        #   enable = true;
        #   bind = {
        #     # "M-g d" = "dogears-go";
        #     "C-x C-a C-n" = "activities-new";
        #     "C-x C-a C-a" = "activities-resume";
        #     "C-x C-a C-s" = "activities-suspend";
        #     "C-x C-a C-k" = "activities-kill";
        #     "C-x C-a RET" = "activities-switch";
        #     "C-x C-a g" = "activities-revert";
        #     "C-x C-a l" = "activities-list";
        #   };
        #   init = ''
        #     ;; Prevent `edebug' default bindings from interfering.
        #     (setq edebug-inhibit-emacs-lisp-mode-bindings t)
        #   '';
        # };

        batppuccin-mocha-theme = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.batppuccin-emacs;
          config = ''
            (load-theme 'batppuccin-mocha t)
            ;; The theme's fake cursor color is too close to the background.
            (custom-set-faces
             '(mc/cursor-face ((t (:background "#f5e0dc" :foreground "#1e1e2e" :inverse-video nil)))))
          '';
        };

        dwim-shell-command = {
          enable = true;
          defer = true;
          command = [
            "dwim-shell-command"
            "dwim-shell-command-on-marked-files"
          ];
          extraPackages = [
            pkgs.curl
            pkgs.sendme
            pkgs.zrok
          ];
          config = ''
            (require 'dwim-shell-commands)

            (defun my/dwim-shell-commands-zrok-serve-dir ()
              "HTTP serve current directory."
              (interactive)
              (cond ((executable-find "zrok")
                     (dwim-shell-command-on-marked-files
                      "zrok serve current dir"
                      "zrok share public --backend-mode web --headless ."
                      :utils "zrok"
                      :focus-now t
                      :no-progress t))
                    (t
                     (error "zrok not found"))))

            (defun my/dwim-shell-commands-sendme-send ()
                          "Send current file or dir with sendme."
                          (interactive)
                          (cond ((executable-find "sendme")
                                (dwim-shell-command-on-marked-files
                                  "sendme send file or dir"
                                  "sendme send --clipboard '<<f>>'"
                                  :utils "sendme"
                                  ))
                                (t
                                (error "sendme not found"))))

            (defun my/syncthing-get-api-key ()
              "Get Syncthing API key from ~/.local/state/syncthing/config.xml."
              (let ((config-file (expand-file-name "~/.local/state/syncthing/config.xml")))
                (unless (file-exists-p config-file)
                  (error "Syncthing config not found: %s" config-file))
                (with-temp-buffer
                  (insert-file-contents config-file)
                  (goto-char (point-min))
                  (if (re-search-forward "<apikey>\\([^<]+\\)</apikey>" nil t)
                      (match-string 1)
                    (error "No <apikey> found in %s" config-file)))))

            (defun my/syncthing-get-folders ()
              "Fetch Syncthing folders via REST API."
              (require 'json)
              (let ((api-key (my/syncthing-get-api-key)))
                (unless api-key (error "No Syncthing API key found"))
                (with-temp-buffer
                  (insert (format "header \"X-API-Key: %s\"\n" api-key))
                  (let ((exit-code (call-process-region (point-min) (point-max)
                                                        "curl" t t nil
                                                        "-s" "--config" "-"
                                                        "http://localhost:8384/rest/config/folders")))
                    (unless (eq exit-code 0)
                      (error "curl failed with exit code %d: %s" exit-code (buffer-string)))
                    (goto-char (point-min))
                    (json-parse-buffer :object-type 'alist)))))

            (defun my/dwim-shell-commands-syncthing-copy ()
              "Copy file(s) to a Syncthing folder."
              (interactive)
              (let* ((folders (my/syncthing-get-folders))
                     (folder-alist (mapcar (lambda (f)
                                            (cons (or (alist-get 'label f)
                                                      (alist-get 'id f))
                                                  (alist-get 'path f)))
                                          folders))
                     (name (completing-read "Syncthing folder: "
                                            (mapcar #'car folder-alist) nil t))
                     (dest (expand-file-name (cdr (assoc name folder-alist)))))
                (dwim-shell-command-on-marked-files
                 (format "Copy to Syncthing folder '%s'" name)
                 (format "cp -r '<<f>>' '%s/'" dest)
                 :utils "cp"
                 :silent-success t)))
          '';
        };

        # consult-recoll.enable = true;

        tramp = {
          enable = false;
          custom = {
            "tramp-default-method" = ''"rsync"'';
          };
          config = ''
            (setq vc-ignore-dir-regexp
                  (format "\\(%s\\)\\|\\(%s\\)"
                          vc-ignore-dir-regexp
                          tramp-file-name-regexp))

            (setq remote-file-name-inhibit-locks t
                  remote-file-name-inhibit-auto-save-visited t)

            (setq tramp-copy-size-limit (* 1024 1024) ;; 1MB
                  tramp-verbose 2)
          '';
        };

        ultra-scroll = {
          enable = true;
          init = ''
            (setq scroll-conservatively 3 ; or whatever value you prefer, since v0.4
                  scroll-margin 0)        ; important: scroll-margin>0 not yet supported
          '';
          config = ''
            (ultra-scroll-mode 1)
          '';
        };

        # gptel = {
        #   enable = true;
        #   package = _epkgs: pkgs.emacs.pkgs.gptel;
        #   init = ''
        #     (setq gptel-model "gpt-4o")
        #   '';
        #   config = ''
        #     (require 'gptel-curl)
        #     (require 'auth-source)
        #     (require 'gptel-kagi)

        #     (defvar my-kagi-service "kagi-service-name") ;; Replace with your service name as in the auth-info file
        #     (defvar my-kagi-user "bigras.bruno@gmail.com") ;; Replace with your user name as in the auth-info file

        #     (let ((credential (auth-source-user-and-password my-kagi-service my-kagi-user)))
        #       (defvar gptel--kagi
        #         (gptel-make-kagi "Kagi" :key (if credential (cadr credential) ""))))

        #     ;; Function that requests kagi for a url summary and shows it in a side-window
        #     (defun my/kagi-summarize (url)
        #       (let ((gptel-backend gptel--kagi)
        #             (gptel-model "summarize:agnes")) ;or summarize:cecil, summarize:daphne, summarize:muriel
        #         (gptel-request
        #             url
        #           :callback
        #           (lambda (response info)
        #             (if response
        #                 (with-current-buffer (get-buffer-create "*Kagi Summary*")
        #                   (let ((inhibit-read-only t))
        #                     (erase-buffer)
        #                     (visual-line-mode 1)
        #                     (insert response)
        #                     (display-buffer
        #                      (current-buffer)
        #                      '((display-buffer-in-side-window
        #                         display-buffer-at-bottom)
        #                        (side . bottom))))
        #                   (special-mode 1))
        #                 (message "gptel-request failed with message: %s"
        #                          (plist-get info :status)))))))

        #     ;; Make this function available to Embark
        #     ;;(keymap-set embark-url-map "=" #'my/kagi-summarize)

        #     (cl-defun my/clean-up-gptel-refactored-code (beg end)
        #       "Clean up the code responses for refactored code in the current buffer.

        #                 The response is placed between BEG and END.  The current buffer is
        #                 guaranteed to be the response buffer."
        #       (when gptel-mode          ; Don't want this to happen in the dedicated buffer.
        #         (cl-return-from my/clean-up-gptel-refactored-code))
        #       (when (and beg end)
        #         (save-excursion
        #           (let ((contents
        #                  (replace-regexp-in-string
        #                   "\n*``.*\n*" ""
        #                   (buffer-substring-no-properties beg end))))
        #             (delete-region beg end)
        #             (goto-char beg)
        #             (insert contents))
        #           ;; Indent the code to match the buffer indentation if it's messed up.
        #           (indent-region beg end)
        #           (pulse-momentary-highlight-region beg end))))

        #     (add-hook 'gptel-post-response-functions #'my/clean-up-gptel-refactored-code)
        #   '';
        # };

        # # Save and restore frames and windows with their buffers in Emacs
        # burly.enable = true;

        autorevert = {
          enable = true;
          config = ''
            (global-auto-revert-mode 1)
          '';
        };

        # dogears = {
        #   enable = true;
        #   bind = {
        #     "M-g d" = "dogears-go";
        #     "M-g M-b" = "dogears-back";
        #     "M-g M-f" = "dogears-forward";
        #     "M-g M-d" = "dogears-list";
        #     "M-g M-D" = "dogears-sidebar";
        #   };
        #   config = ''
        #     (dogears-mode)
        #   '';
        # };

        # copy-as-format = {
        #   enable = true;
        #   command = [
        #     "copy-as-format"
        #     "copy-as-format-asciidoc"
        #     "copy-as-format-bitbucket"
        #     "copy-as-format-disqus"
        #     "copy-as-format-github"
        #     "copy-as-format-gitlab"
        #     "copy-as-format-hipchat"
        #     "copy-as-format-html"
        #     "copy-as-format-jira"
        #     "copy-as-format-markdown"
        #     "copy-as-format-mediawiki"
        #     "copy-as-format-org-mode"
        #     "copy-as-format-pod"
        #     "copy-as-format-rst"
        #     "copy-as-format-slack"
        #   ];
        # };

        # https://github.com/bbatsov/crux
        crux = {
          enable = true;
          bind = {
            "C-c o" = "crux-open-with";
            "S-<return>" = "crux-smart-open-line";
            "s-r" = "crux-recentf-find-file";
            "C-<backspace>" = "crux-kill-line-backwards";
          };
          config = ''
            (global-set-key [remap move-beginning-of-line] #'crux-move-beginning-of-line)
            (global-set-key [remap kill-whole-line] #'crux-kill-whole-line)
            (global-set-key [remap keyboard-quit] #'crux-keyboard-quit-dwim)

            (setq save-abbrevs 'silently)
            (setq-default abbrev-mode t)
          '';
        };

        stripspace = {
          enable = true;
          hook = [
            "(prog-mode . stripspace-local-mode)"
            "(text-mode . stripspace-local-mode)"
            "(conf-mode . stripspace-local-mode)"
          ];
        };

        deadgrep = {
          enable = true;
          bind = {
            "C-x f" = "deadgrep";
          };
        };

        copilot = {
          enable = true;
          hook = [
            "(prog-mode . copilot-mode)"
            "(prog-mode . copilot-nes-mode)"
          ];
          # bindLocal = {
          #   copilot-completion-map = {
          #     # "<tab>" = "copilot-accept-completion";
          #     # "TAB" = "copilot-accept-completion";
          #     # "C-<tab>" = "copilot-accept-completion-by-word";
          #     # "C-TAB" = "copilot-accept-completion-by-word";
          #     "C-n" = "copilot-next-completion";
          #     "C-p" = "copilot-previous-completion";
          #   };
          # };
          config = ''
            (keymap-unset copilot-completion-map "<tab>")
            (keymap-unset copilot-completion-map "TAB")
            (keymap-set copilot-completion-map "<right>" #'copilot-accept-completion)
            (keymap-set copilot-completion-map "C-f" #'copilot-accept-completion)
            (keymap-set copilot-completion-map "M-<right>" #'copilot-accept-completion-by-word)
            (keymap-set copilot-completion-map "M-f" #'copilot-accept-completion-by-word)
            (keymap-set copilot-completion-map "C-e" #'copilot-accept-completion-by-line)
            (keymap-set copilot-completion-map "<end>" #'copilot-accept-completion-by-line)
            (keymap-set copilot-completion-map "M-n" #'copilot-next-completion)
            (keymap-set copilot-completion-map "M-p" #'copilot-previous-completion)
          '';
        };

        ben = {
          enable = true;
          hook = [ "(after-init . ben-global-mode)" ];
          bind = {
            "C-c E" = "ben-command-map";
          };
          config = ''
            ;; There is a bug in doom-modeline where some squares appear if the icon is
            ;; propertized.
            (setq ben-indicator `(,(substring-no-properties (nerd-icons-faicon "nf-fa-cubes"))
                                  "[" (:eval (ben--status)) "]"))
          '';
        };

        # dockerfile-mode.enable = true;

        # eat = {
        #   enable = true;
        #   extraConfig = ''
        #     :hook ('eshell-load-hook #'eat-eshell-mode)
        #   '';
        # };

        # to use jj with doom-modeline
        vc-jj = {
          enable = config.programs.jujutsu.enable;
        };

        doom-modeline = {
          enable = true;
          hook = [ "(after-init . doom-modeline-mode)" ];
        };

        drag-stuff = {
          enable = true;
          config = ''
            (drag-stuff-global-mode 1)
            (drag-stuff-define-keys)
          '';
        };

        diff-hl = {
          enable = true;
          config = "(global-diff-hl-mode)";
        };

        # eldoc = {
        #   enable = true;
        #   command = [ "eldoc-mode" ];
        # };

        # eldoc-box = {
        #   enable = true;
        # };

        terraform-mode.enable = true;

        graphql-ts-mode.enable = true;

        # hydra = {
        #   enable = true;
        #   # after = [ "org-tempo" ];
        #   after = [
        #     "org"
        #     "org-tempo"
        #   ];
        #   config = ''
        #     (progn
        #       (defhydra hydra-org-template (:color blue :hint nil)
        #         "
        #                  _c_enter  _q_uote     _e_macs-lisp    _L_aTeX:
        #                  _l_atex   _E_xample   _p_erl          _i_ndex:
        #                  _a_scii   _v_erse     _P_erl tangled  _I_NCLUDE:
        #                  _s_rc     _n_ote      plant_u_ml      _H_TML:
        #                  _h_tml    ^ ^         ^ ^             _A_SCII:
        #                 "
        #         ("s" (hot-expand "<s"))
        #         ("E" (hot-expand "<e"))
        #         ("q" (hot-expand "<q"))
        #         ("v" (hot-expand "<v"))
        #         ("n" (hot-expand "<not"))
        #         ("c" (hot-expand "<c"))
        #         ("l" (hot-expand "<l"))
        #         ("h" (hot-expand "<h"))
        #         ("a" (hot-expand "<a"))
        #         ("L" (hot-expand "<L"))
        #         ("i" (hot-expand "<i"))
        #         ("e" (hot-expand "<s" "emacs-lisp"))
        #         ("p" (hot-expand "<s" "perl"))
        #         ("u" (hot-expand "<s" "plantuml :file CHANGE.png"))
        #         ("P" (hot-expand "<s" "perl" ":results output :exports both :shebang \"#!/usr/bin/env perl\"\n"))
        #         ("I" (hot-expand "<I"))
        #         ("H" (hot-expand "<H"))
        #         ("A" (hot-expand "<A"))
        #         ("<" self-insert-command "ins")
        #         ("o" nil "quit"))

        #       ;; Reset the org-template expnsion system, this is need after upgrading to org 9 for some reason
        #       (setq org-structure-template-alist (eval (car (get 'org-structure-template-alist 'standard-value))))
        #       (defun hot-expand (str &optional mod header)
        #         "Expand org template.

        #                 STR is a structure template string recognised by org like <s. MOD is a
        #                 string with additional parameters to add the begin line of the
        #                 structure element. HEADER string includes more parameters that are
        #                 prepended to the element after the #+HEADER: tag."
        #         (let (text)
        #           (when (region-active-p)
        #             (setq text (buffer-substring (region-beginning) (region-end)))
        #             (delete-region (region-beginning) (region-end))
        #             (deactivate-mark))
        #           (when header (insert "#+HEADER: " header) (forward-line))
        #           (insert str)
        #           (org-tempo-complete-tag)
        #           (when mod (insert mod) (forward-line))
        #           (when text (insert text))))

        #       (define-key org-mode-map "<"
        #         (lambda () (interactive)
        #           (if (or (region-active-p) (looking-back "^"))
        #               (hydra-org-template/body)
        #               (self-insert-command 1))))
        #       )
        #   '';
        # };

        # # Remember where we where in a previously visited file. Built-in.
        # saveplace = {
        #   enable = true;
        #   defer = 1;
        #   config = ''
        #     (setq-default save-place t)
        #     (setq save-place-file (locate-user-emacs-file "places"))
        #   '';
        # };

        # apheleia = {
        #   enable = true;
        #   config = ''
        #     (apheleia-global-mode +1)
        #   '';
        # };

        # which-key = {
        #   enable = true;
        #   command = [
        #     "which-key-mode"
        #     "which-key-add-major-mode-key-based-replacements"
        #   ];
        #   defer = 3;
        #   init = ''
        #     (which-key-mode)
        #   '';
        #   config = ''
        #     (setq which-key-idle-delay 0.3)
        #   '';
        # };

        # dired-plus = {
        #   enable = true;
        #   # package = _epkgs: pkgs.emacs.pkgs.dired-plus;
        # };

        pdf-tools = {
          enable = true;
        };

        dired-du = {
          enable = true;
          defer = true;
          command = [ "dired-du-mode" ];
        };

        gumshoe = {
          enable = true;
          init = ''
            ;; Enabing global-gumshoe-mode will initiate tracking
            (global-gumshoe-mode +1)
            ;; customize peruse slot display if you like
            (setf gumshoe-slot-schema '(time buffer position line))
            ;; personally, I use perspectives
            ;; (setf gumshoe-slot-schema '(perspective time buffer position line))
            ;; disable auto-cancel of backtracking
            (setf gumshoe-auto-cancel-backtracking-p nil)
          '';
        };

        consult-gumshoe = {
          enable = true;
          after = [
            "consult"
            "gumshoe"
          ];
        };

        buffer-terminator = {
          enable = true;
          custom = {
            # "buffer-terminator-prompt-on-kill" = "nil";
            "buffer-terminator-verbose" = "nil";
          };
          init = ''
            (buffer-terminator-mode 1)
          '';
        };

        nerd-icons = {
          enable = true;
        };

        nerd-icons-ibuffer = {
          enable = true;
          hook = [ "(ibuffer-mode . nerd-icons-ibuffer-mode)" ];
        };

        nerd-icons-dired = {
          enable = true;
          hook = [ "(dired-mode . nerd-icons-dired-mode)" ];
        };

        emacs = {
          enable = true;
          custom = {
            "tab-always-indent" = "'complete";
            "text-mode-ispell-word-completion" = "nil";
            "read-extended-command-predicate" = "#'command-completion-default-include-p";
          };
        };

        tempel = {
          enable = true;
          bind = {
            "M-+" = "tempel-complete";
            "M-*" = "tempel-insert";
          };
          init = ''
            ;; Setup completion at point
            (defun tempel-setup-capf ()
              ;; Add the Tempel Capf to `completion-at-point-functions'.  `tempel-expand'
              ;; only triggers on exact matches. We add `tempel-expand' *before* the main
              ;; programming mode Capf, such that it will be tried first.
              (setq-local completion-at-point-functions
                          (cons #'tempel-expand completion-at-point-functions))

              ;; Alternatively use `tempel-complete' if you want to see all matches.  Use
              ;; a trigger prefix character in order to prevent Tempel from triggering
              ;; unexpectly.
              ;; (setq-local corfu-auto-trigger "/"
              ;;             completion-at-point-functions
              ;;             (cons (cape-capf-trigger #'tempel-complete ?/)
              ;;                   completion-at-point-functions))
            )

            (add-hook 'conf-mode-hook 'tempel-setup-capf)
            (add-hook 'prog-mode-hook 'tempel-setup-capf)
            (add-hook 'text-mode-hook 'tempel-setup-capf)

            ;; Optionally make the Tempel templates available to Abbrev,
            ;; either locally or globally. `expand-abbrev' is bound to C-x '.
            ;; (add-hook 'prog-mode-hook #'tempel-abbrev-mode)
            ;; (global-tempel-abbrev-mode)
          '';
        };

        # surround = {
        #   enable = true;
        #   bind = {
        #     "M-'" = "surround-keymap";
        #   };
        # };

        dumb-jump = {
          enable = true;
          init = ''
            (setq xref-show-definitions-function #'xref-show-definitions-completing-read)
          '';

          config = ''
            (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
          '';
        };

        rainbow-delimiters = {
          enable = true;
          hook = [ "(prog-mode . rainbow-delimiters-mode)" ];
        };

        centaur-tabs = {
          enable = true;
          demand = true;
          config = ''
            (centaur-tabs-mode t)
          '';
          bind = {
            "C-<prior>" = "centaur-tabs-backward";
            "C-<next>" = "centaur-tabs-forward";
          };
        };

        tempel-collection = {
          enable = true;
          after = [ "tempel" ];
        };

        prescient = {
          enable = true;
          config = ''
            ;; to save your command history on disk, so the sorting gets more
            ;; intelligent over time
            (prescient-persist-mode +1)
          '';
          # (setq completion-preview-sort-function #'prescient-completion-sort)
        };

        # https://protesilaos.com/codelog/2026-07-19-emacs-completion-at-point-functions/#org8a380be
        completion-preview = {
          enable = false;
          hook = [ "(after-init . global-completion-preview-mode)" ];
          bindLocal = {
            completion-preview-active-mode-map = {
              "M-n" = "completion-preview-next-candidate";
              "M-p" = "completion-preview-prev-candidate";
              "M-<return>" = "completion-preview-insert";
              "<tab>" = "completion-preview-complete";
            };
          };
          custom = {
            completion-preview-commands = ''
              '(self-insert-command
                insert-char
                analyze-text-conversion
                completion-preview-insert-word)
            '';
            completion-preview-exact-match-only = "nil";
            completion-preview-idle-delay = 0.3;
            completion-preview-ignore-case = "t";
            completion-preview-minimum-symbol-length = 2;
            completion-preview-sort-function = "#'identity";
          };
        };

        edit-indirect.enable = true;

        corfu-prescient = {
          enable = true;
          after = [ "corfu" ];
          config = ''
            (corfu-prescient-mode 1)
          '';
        };

        vertico-prescient = {
          enable = true;
          after = [ "vertico" ];
          config = ''
            (vertico-prescient-mode 1)
          '';
        };

        corfu = {
          enable = true;
          hook = [ "(after-init . global-corfu-mode)" ];
          config = ''
            (corfu-popupinfo-mode)
            ;; Sane defaults to make Corfu feel like a modern, automatic popup
            (setq corfu-cycle t              ; Allow cycling through candidates
                  corfu-auto t               ; Enable auto-completion
                  corfu-preview-current nil  ; Don't preview current candidate
                  corfu-separator ?\s        ; Use space as separator
                  corfu-quit-at-boundary 'separator ; Hide popup when you type space
                  corfu-quit-no-match 'separator    ; Hide popup if there are no matches
                  corfu-auto-prefix 2        ; Start completion after 2 char
                  corfu-auto-delay 0.1       ; Wait 0.1s before showing popup
                  corfu-popupinfo-delay '(1.0 . 0.5)
                  )
          '';
        };

        nerd-icons-corfu = {
          enable = true;
          after = [ "corfu" ];
          config = ''
            (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter)
          '';
        };

        cape = {
          enable = true;
          # config = ''
          #   (add-to-list 'completion-at-point-functions #'cape-dabbrev) ; in-buffer
          #   (add-to-list 'completion-at-point-functions #'cape-file)    ; file paths
          # '';
          bind = {
            # "C-." = "embark-act";
            "C-c p" = "cape-prefix-map";
          };
          init = ''
            ;; Add to the global default value of `completion-at-point-functions' which is
            ;; used by `completion-at-point'.  The order of the functions matters, the
            ;; first function returning a result wins.  Note that the list of buffer-local
            ;; completion functions takes precedence over the global list.
            ;;(add-hook 'completion-at-point-functions #'cape-dabbrev)
            ;;(add-hook 'completion-at-point-functions #'cape-file)
            ;;(add-hook 'completion-at-point-functions #'cape-elisp-block)
            ;; (add-hook 'completion-at-point-functions #'cape-history)

            (defun my/eglot-capf ()
              (setq-local completion-at-point-functions
                          (list #'tempel-expand
                                #'eglot-completion-at-point
                                #'cape-emoji)))

            (add-hook 'eglot-managed-mode-hook #'my/eglot-capf)
          '';
        };

        marginalia = {
          enable = true;
          command = [ "marginalia-mode" ];
          # after = [ "vertico" ];
          defer = 1;
          config = "(marginalia-mode)";
        };

        # epkg-marginalia = {
        #   enable = true;
        #   # command = [ "marginalia-mode" ];
        #   # after = [ "vertico" ];
        #   defer = 1;
        #   # config = "(marginalia-mode)";
        #   config = ''
        #     (with-eval-after-load 'marginalia
        #       (cl-pushnew 'epkg-marginalia-annotate-package
        #                   (alist-get 'package marginalia-annotator-registry)))
        #   '';
        # };

        embark = {
          enable = true;
          bind = {
            "C-." = "embark-act";
            "M-." = "embark-dwim";
            "C-h B" = "embark-bindings";
          };
          init = ''
            ;; Optionally replace the key help with a completing-read interface
            (setq prefix-help-command #'embark-prefix-help-command)
          '';
          config = ''
            ;; Hide the mode line of the Embark live/completions buffers
            (add-to-list 'display-buffer-alist
                         '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                           nil
                           (window-parameters (mode-line-format . none))))

            (defun embark-magit-status (file)
              "Run `magit-status` on repo containing the embark target."
              (interactive "GFile: ")
              (magit-status (locate-dominating-file file ".git")))

            (defun embark-target-this-buffer-file ()
              (cons 'this-buffer-file (or (buffer-file-name) (buffer-name))))

            (add-to-list 'embark-target-finders #'embark-target-this-buffer-file 'append)

            (add-to-list 'embark-keymap-alist '(this-buffer-file . this-buffer-file-map))

            ;; ------------------------------------------------------------

            ; Colorize the current Vertico candidate differently when acting
            (defun embark-vertico-indicator ()
              (let ((fr face-remapping-alist))
                (lambda (&optional keymap _targets _prefix)
                  (when (bound-and-true-p vertico--input)
                    (setq-local face-remapping-alist
                                (if keymap
                                    (cons '(vertico-current . embark-target) fr)
                                  fr))))))

            (add-to-list 'embark-indicators #'embark-vertico-indicator)

            ; Automatically resizing auto-updating Embark Collect buffers to fit their contents
            (add-hook 'embark-collect-post-revert-hook
                      (defun resize-embark-collect-window (&rest _)
                        (when (memq embark-collect--kind '(:live :completions))
                          (fit-window-to-buffer (get-buffer-window)
                                                (floor (frame-height) 2) 1))))

            ; Switch between candidates and actions like in Helm
            (defun with-minibuffer-keymap (keymap)
              (lambda (fn &rest args)
                (minibuffer-with-setup-hook
                    (lambda ()
                      (use-local-map
                       (make-composed-keymap keymap (current-local-map))))
                  (apply fn args))))

            (defvar embark-completing-read-prompter-map
              (let ((map (make-sparse-keymap)))
                (define-key map (kbd "<tab>") 'abort-recursive-edit)
                map))

            (advice-add 'embark-completing-read-prompter :around
                        (with-minibuffer-keymap embark-completing-read-prompter-map))
            (define-key vertico-map (kbd "<tab>") 'embark-act-with-completing-read)

              (defun embark-act-with-completing-read (&optional arg)
                (interactive "P")
                (let* ((embark-prompter 'embark-completing-read-prompter)
                       (_act (propertize "Act" 'face 'highlight))
                       (embark-indicator (lambda (_keymap _targets) nil)))
                  (embark-act arg)))

            ; Show the current Embark target types in the modeline
            (defvar embark--target-mode-timer nil)
            (defvar embark--target-mode-string "")

            (defun embark--target-mode-update ()
              (setq embark--target-mode-string
                    (if-let (targets (embark--targets))
                        (format "[%s%s] "
                                (propertize (symbol-name (plist-get (car targets) :type)) 'face 'bold)
                                (mapconcat (lambda (x) (format ", %s" (plist-get x :type)))
                                           (cdr targets)
                                           ""))
                      "")))

            (define-minor-mode embark-target-mode
              "Shows the current targets in the modeline."
              :global t
              :group 'embark
              (setq mode-line-misc-info (assq-delete-all 'embark-target-mode mode-line-misc-info))
              (when embark--target-mode-timer
                (cancel-timer embark--target-mode-timer)
                (setq embark--target-mode-timer nil))
              (when embark-target-mode
                (push '(embark-target-mode (:eval embark--target-mode-string)) mode-line-misc-info)
                (setq embark--target-mode-timer
                      (run-with-idle-timer 0.1 t #'embark--target-mode-update))))
          '';

          bindLocal = {
            minibuffer-local-completion-map = {
              "M-o" = "embark-act";
            };
            embark-file-map = {
              "s" = "sudo-edit";
              "l" = "vlf";
            };
          };
        };

        # string-inflection = {
        #   enable = true;
        #   bind = {
        #     "C-c C-u" = "string-inflection-all-cycle";
        #   };
        # };

        secrets = {
          enable = true;
          defer = 1;
          config = ''
            (setq auth-sources '(
            "secrets:Mots de passe"
            ))
          '';
        };

        multiple-cursors = {
          enable = true;
          bind = {
            "C-S-c C-S-c" = "mc/edit-lines";
            "C-c m" = "mc/mark-all-like-this";
            "C->" = "mc/mark-next-like-this";
            "C-<" = "mc/mark-previous-like-this";
          };
        };

        avy = {
          enable = true;
          bind = {
            "M-j" = "avy-goto-char-timer";
          };
          command = [ "avy-process" ];
          config = ''
            (defun avy-action-kill-whole-line (pt)
              (save-excursion
                (goto-char pt)
                (kill-whole-line))
              (select-window
               (cdr
                (ring-ref avy-ring 0)))
              t)

            (setf (alist-get ?k avy-dispatch-alist) 'avy-action-kill-stay
                  (alist-get ?K avy-dispatch-alist) 'avy-action-kill-whole-line)

            (defun avy-action-copy-whole-line (pt)
              (save-excursion
                (goto-char pt)
                (cl-destructuring-bind (start . end)
                    (bounds-of-thing-at-point 'line)
                  (copy-region-as-kill start end)))
              (select-window
               (cdr
                (ring-ref avy-ring 0)))
              t)

            (defun avy-action-yank-whole-line (pt)
              (avy-action-copy-whole-line pt)
              (save-excursion (yank))
              t)

            (setf (alist-get ?y avy-dispatch-alist) 'avy-action-yank
                  (alist-get ?w avy-dispatch-alist) 'avy-action-copy
                  (alist-get ?W avy-dispatch-alist) 'avy-action-copy-whole-line
                  (alist-get ?Y avy-dispatch-alist) 'avy-action-yank-whole-line)

            (defun avy-action-teleport-whole-line (pt)
              (avy-action-kill-whole-line pt)
              (save-excursion (yank)) t)

            (setf (alist-get ?t avy-dispatch-alist) 'avy-action-teleport
                  (alist-get ?T avy-dispatch-alist) 'avy-action-teleport-whole-line)

            (defun avy-action-mark-to-char (pt)
              (activate-mark)
              (goto-char pt))

            (setf (alist-get ?  avy-dispatch-alist) 'avy-action-mark-to-char)

            (defun avy-action-flyspell (pt)
              (save-excursion
                (goto-char pt)
                (when (require 'flyspell nil t)
                  (flyspell-auto-correct-word)))
              (select-window
               (cdr (ring-ref avy-ring 0)))
              t)

            ;; Bind to semicolon (flyspell uses C-;)
            (setf (alist-get ?\; avy-dispatch-alist) 'avy-action-flyspell)

            (defun avy-action-embark (pt)
              (unwind-protect
                  (save-excursion
                    (goto-char pt)
                    (embark-act))
                (select-window
                 (cdr (ring-ref avy-ring 0))))
              t)

            (setf (alist-get ?. avy-dispatch-alist) 'avy-action-embark)

            (defun avy-action-exchange (pt)
              "Exchange sexp at PT with the one at point."
              (set-mark pt)
              (transpose-sexps 0))

            (add-to-list 'avy-dispatch-alist '(?e . avy-action-exchange))
          '';
        };

        undo-fu = {
          enable = true;
          config = ''
            (global-unset-key (kbd "C-z"))
            (global-unset-key (kbd "C-/"))
            (global-unset-key (kbd "C-x u"))
            (global-set-key (kbd "C-z")   'undo-fu-only-undo)
            (global-set-key (kbd "C-S-z") 'undo-fu-only-redo)
          '';
        };

        undo-fu-session = {
          enable = true;
          config = ''
            (setq undo-fu-session-incompatible-files '("/COMMIT_EDITMSG\\'" "/git-rebase-todo\\'"))
            (undo-fu-session-global-mode)
          '';
        };

        # hammy = {
        #   enable = true;
        #   config = ''
        #     (hammy-mode 1)
        #   '';
        # };

        expreg = {
          enable = true;
          bind = {
            # "C-c e" = "expreg-query-replace";
            "C-=" = "expreg-expand";
            "C--" = "expreg-contract";
          };
        };

        markdown-ts-mode = {
          enable = true;
          defer = true;
          package = "__emacs_builtin__"; # Built into Emacs.
          mode = [
            ''(rx ".md" eos)''
          ];
        };

        # pandoc-mode = {
        #   enable = true;
        #   after = [ "markdown-mode" ];
        #   hook = [ "markdown-mode" ];
        #   bindLocal = {
        #     markdown-mode-map = {
        #       "C-c C-c" = "pandoc-run-pandoc";
        #     };
        #   };
        # };

        # easysession = {
        #   enable = true;
        #   command = [
        #     "easysession-switch-to"
        #     "easysession-save-as"
        #     "easysession-save-mode"
        #     "easysession-load-including-geometry"
        #   ];
        #   custom = {
        #     easysession-mode-line-misc-info = "t";
        #     easysession-save-interval = "(* 10 60)";
        #   };
        #   init = ''
        #     (global-set-key (kbd "C-c l") 'easysession-switch-to)
        #     (global-set-key (kbd "C-c s") 'easysession-save-as)
        #     (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
        #     (add-hook 'emacs-startup-hook #'easysession-save-mode 103)
        #   '';
        # };

        eglot = {
          enable = true;
          command = [
            "eglot-ensure"
            "eglot-format-buffer"
            "eglot-rename"
          ];
          hook = [
            "(before-save-hook . (lambda () (when (eglot-managed-p) (eglot-format-buffer))))"
          ];
          # :hook ((svelte-ts-mode . eglot-ensure)
          #        (typescript-mode . eglot-ensure)
          #        (json-mode . eglot-ensure)
          #        (rustic-mode . eglot-ensure))
          config = ''
            (add-to-list 'eglot-server-programs
                           '(json-mode . ("vscode-json-languageserver" "--stdio")))
            (add-to-list 'eglot-server-programs
                          '((rust-ts-mode rust-mode) .
                            ("rust-analyzer" :initializationOptions (:check (:command "clippy")))))
            (add-to-list 'eglot-server-programs '(svelte-ts-mode . ("svelteserver" "--stdio")))
            (add-to-list 'eglot-server-programs
                          '(typescript-mode . ("typescript-language-server" "--stdio")))
            ;; Customize symbol highlight face for stronger background highlight
            (set-face-attribute 'eglot-highlight-symbol-face nil
                                :background (face-background 'region)
                                :weight 'bold)
            (setq eglot-documentation-renderer 'markdown-ts-view-mode)
          '';
        };

        eglot-x = {
          enable = true;
          package = _epkgs: pkgs.emacs.pkgs.eglot-x;
          after = [
            "eglot"
            "rust-ts-mode"
          ];
          bindLocal = {
            eglot-mode-map = {
              "s-." = "eglot-x-find-refs";
            };
          };
          config = ''
            (eglot-x-setup)
          '';
        };

        yaml-ts-mode =
          let
            my_helm_ls = pkgs.symlinkJoin {
              name = "wrapped-hello";
              paths = [ pkgs.helm-ls ];
              buildInputs = [ pkgs.makeWrapper ];
              postBuild = ''
                wrapProgram $out/bin/helm_ls \
                  --set YAMLLS_PATH "${lib.getExe pkgs.yaml-schema-router}"
              '';
            };
          in
          {
            enable = true;
            extraPackages = [
              pkgs.helm-ls
              pkgs.yaml-language-server
            ];
            mode = lib.mkForce [ ];
            hook = [
              "(yaml-ts-mode . eglot-ensure)"
              "(helm-ts-mode . eglot-ensure)"
            ];
            config = ''
              (defun my/yaml-ts-mode-setup ()
                (setq-local tab-width 2
                            indent-tabs-mode nil
                            yaml-indent-offset 2))
              (add-hook 'yaml-ts-mode-hook #'my/yaml-ts-mode-setup)

              (add-to-list 'eglot-server-programs
                '(yaml-ts-mode . ("${lib.getExe pkgs.yaml-schema-router}" "--stdio")))

              (add-to-list 'eglot-server-programs '(helm-ts-mode "${my_helm_ls}/bin/helm_ls" "serve"))
            '';
            init = ''
              (define-derived-mode helm-ts-mode yaml-ts-mode "helm"
                "Major mode for editing kubernetes helm templates")

              (add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-ts-mode))
              (add-to-list 'auto-mode-alist '("\\.yaml\\'" . yaml-ts-mode))
              (add-to-list 'auto-mode-alist '("values\\.yaml\\'" . helm-ts-mode))
            '';
          };

        toml-ts-mode = {
          enable = true;
          hook = [
            "(toml-ts-mode . eglot-ensure)"
          ];
          config = ''
            (with-eval-after-load 'eglot
              (setq eglot-server-programs
                    (cons '(toml-ts-mode . ("rass" "--" "crates-lsp"))
                    (assoc-delete-all 'toml-ts-mode eglot-server-programs))))

            (add-hook 'toml-ts-mode-hook
                      (lambda () (add-hook 'after-save-hook #'eglot-format nil t)))
          '';
        };

        caddyfile-mode.enable = true;

        nix-ts-mode = {
          enable = true;
          mode = [ ''"\\.nix\\'"'' ];
          hook = [
            "(nix-ts-mode . eglot-ensure)"
          ];
          config = ''
            (with-eval-after-load 'eglot
              (setq eglot-server-programs
              (cons '(nix-mode . ("rass"  "--" "nil" "--stdio" "--" "nixd"))
              (assoc-delete-all 'nix-mode eglot-server-programs))))
          '';
        };

        wgrep.enable = true;

        topsy = {
          enable = true;
          hook = [
            "(prog-mode . topsy-mode)"
            "(magit-section-mode . topsy-mode)"
          ];
        };

        # nginx-mode.enable = true;

        csv-mode = {
          enable = true;
          hook = [
            "(csv-mode-hook . csv-guess-set-separator)"
          ];
        };

        smerge-mode = {
          enable = true;
          init = ''
            (defvar-local my/smerge-suspended-flycheck nil
              "Whether smerge suspended Flycheck in this buffer.")

            (defun my/smerge-suspend-flycheck ()
              "Suspend Flycheck while smerge is active, including delayed starts."
              (when (and (bound-and-true-p smerge-mode)
                         (bound-and-true-p flycheck-mode))
                (setq my/smerge-suspended-flycheck t)
                (flycheck-mode -1)))

            (defun my/smerge-manage-flycheck ()
              "Suspend Flycheck during smerge and restore its previous state."
              (if (bound-and-true-p smerge-mode)
                  (my/smerge-suspend-flycheck)
                (when my/smerge-suspended-flycheck
                  (setq my/smerge-suspended-flycheck nil)
                  (flycheck-mode 1))))

            (defun my/smerge-maybe-enable ()
              "Enable smerge when the buffer contains a Git-style conflict."
              (save-excursion
                (goto-char (point-min))
                (when (and (re-search-forward "^<<<<<<< " nil t)
                           (save-excursion
                             (goto-char (match-beginning 0))
                             (require 'smerge-mode)
                             (condition-case nil
                                 (progn (smerge-match-conflict) t)
                               (error nil))))
                  (smerge-mode 1))))

            (add-hook 'smerge-mode-hook #'my/smerge-manage-flycheck)
            (add-hook 'flycheck-mode-hook #'my/smerge-suspend-flycheck)
            (add-hook 'find-file-hook #'my/smerge-maybe-enable)
            (add-hook 'after-revert-hook #'my/smerge-maybe-enable)
          '';
        };

        flycheck = {
          enable = true;
          config = ''
            ;; Keep diagnostics available without printing their full messages inline.
            (global-flycheck-eglot-mode 1)
          '';
        };

        breadcrumb = {
          enable = true;
        };

        savehist = {
          enable = true;
          init = ''
            (savehist-mode)
          '';
        };

        vertico = {
          enable = true;
          command = [ "vertico-mode" ];
          init = "(vertico-mode)";
          extraConfig = ''
            :bind (:map vertico-map
              ;; M-v is taken by vertico
              ("M-g M-c" . switch-to-completions)
              ;; Original tab binding, which we want sometimes when
              ;; using orderless completion.
              ("M-TAB" . vertico-insert))
          '';
        };

        vertico-directory = {
          enable = true;
          after = [
            "vertico"
          ];
          hook = [
            "(rfn-eshadow-update-overlay . vertico-directory-tidy)"
          ];
          bindLocal = {
            vertico-map = {
              #     "RET" = "vertico-directory-enter";
              #     "DEL" = "vertico-directory-delete-char";
              "M-DEL" = "vertico-directory-delete-word";
            };
          };
        };

        orderless = {
          enable = true;
          init = ''
            (setq completion-styles '(orderless partial-completion basic)
                              completion-category-defaults nil)

                              (setq completion-category-overrides '((eglot (styles orderless))
                                                                    (eglot-capf (styles orderless))))

            ;; Enable cache busting, depending on if your server returns
            ;; sufficiently many candidates in the first place.
            (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster)
          '';
        };

        # plantuml-mode.enable = true;

        # company = {
        #   enable = true;
        #   defer = 1;
        #   config = ''
        #     (global-company-mode t)

        #     (setq-default
        #      company-idle-delay 0.2
        #      ;;company-require-match nil
        #      ;;company-minimum-prefix-length 0

        #      ;; get only preview
        #      company-frontends '(company-preview-frontend)
        #      ;; also get a drop down
        #      company-frontends '(company-pseudo-tooltip-frontend company-preview-frontend)
        #      )
        #   '';
        # };

        # protobuf-mode = {
        #   enable = true;
        #   mode = [ ''"'\\.proto\\'"'' ];
        # };

        # yaml-mode.enable = true;

        # devdocs = {
        #   enable = true;
        #   bind = {
        #     "C-c D" = "devdocs-lookup";
        #   };
        # };

        # dirvish = {
        #   enable = true;
        #   config = ''
        #     (require 'dirvish-quick-access)
        #     (require 'dirvish-history)
        #     (require 'dirvish-ls)
        #     (require 'dirvish-extras)
        #     (require 'dirvish-emerge)
        #     (require 'dirvish-subtree)
        #     (require 'dirvish-vc)
        #     (require 'dirvish-yank)
        #     (require 'dirvish-fd)
        #     (require 'dirvish-narrow)
        #     (dirvish-override-dired-mode)

        #     (setq dirvish-emerge-groups '(("Recent" (predicate . ‘recent-files-2h’))
        #       ("README" (regex . "README"))
        #       ("PDF"    (extensions "pdf"))
        #       ("Documents" (extensions "pdf" "tex" "bib" "epub"))
        #       ("Video" (extensions "mp4" "mkv" "webm"))
        #       ("Pictures" (extensions "jpg" "png" "svg" "gif"))
        #       ("Audio" (extensions "mp3" "flac" "wav" "ape" "aac"))
        #       ("Archives" (extensions "gz" "rar" "zip"))
        #       ("LaTeX"  (extensions "tex" "bib"))))
        #   '';
        # };

        # recentf = {
        #   enable = true;
        #   command = [ "recentf-mode" ];
        #   config = ''
        #     (setq recentf-save-file (locate-user-emacs-file "recentf")
        #           recentf-max-menu-items 20
        #           recentf-max-saved-items 500
        #           recentf-exclude '("COMMIT_MSG" "COMMIT_EDITMSG"))

        #     ;; Save the file list every 10 minutes.
        #     (run-at-time nil (* 10 60) 'recentf-save-list)

        #     (recentf-mode)
        #   '';
        # };

        # nxml-mode = {
        #   enable = true;
        #   mode = [ ''"\\.xml\\'"'' ];
        #   config = ''
        #     (setq nxml-child-indent 4
        #           nxml-attribute-indent 4
        #           nxml-slash-auto-complete-flag t)
        #     (add-to-list 'rng-schema-locating-files
        #                  "~/.emacs.d/nxml-schemas/schemas.xml")
        #   '';
        # };

        # systemd = {
        #   enable = true;
        #   defer = true;
        # };

        # terraform-mode.enable = true;

        # visual-fill-column = {
        #   enable = true;
        #   command = [ "visual-fill-column-mode" ];
        # };
      };
    };
  }
  // lib.optionalAttrs (osConfig.services.displayManager.sddm.wayland.enable or false) {
    package = pkgs.emacs-git-pgtk;
  };
}
