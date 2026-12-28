# Overlay configuration
{ inputs, ... }:
let
  inherit (inputs.nixpkgs) lib;

  localOverlays = lib.mapAttrs' (
    f: _: lib.nameValuePair (lib.removeSuffix ".nix" f) (import (../../overlays + "/${f}"))
  ) (builtins.readDir ../../overlays);
in
{
  flake.overlays = localOverlays // {
    default = lib.composeManyExtensions (
      [
        inputs.agenix.overlays.default
        inputs.emacs-overlay.overlay
        inputs.nur.overlays.default
        (final: _: {
          inherit (inputs.nix-fast-build.packages.${final.stdenv.hostPlatform.system}) nix-fast-build;
        })
        (final: super: {
          emacs-lsp-booster =
            final.callPackage "${inputs.nixpkgs}/pkgs/by-name/em/emacs-lsp-booster/package.nix"
              {
                inherit (super) emacs;
              };
          television =
            final.callPackage "${inputs.nixpkgs_television}/pkgs/by-name/te/television/package.nix" {};
        })
        (_self: super: {
          emacs.pkgs = super.emacs.pkgs // {
            batppuccin-emacs = super.emacs.pkgs.trivialBuild {
              pname = "batppuccin-emacs";
              version = "git";
              src = inputs.batppuccin-emacs;
            };
            eglot-multi-preset = super.emacs.pkgs.trivialBuild {
              pname = "eglot-multi-preset";
              version = "git";
              src = inputs.eglot-multi-preset;
            };
            eglot-x = super.emacs.pkgs.trivialBuild {
              pname = "eglot-x";
              version = "git";
              src = inputs.eglot-x;
            };
            space-tree = super.emacs.pkgs.trivialBuild {
              pname = "space-tree";
              version = "git";
              src = inputs.space-tree;
            };
            treesit-sexp = super.emacs.pkgs.trivialBuild {
              pname = "treesit-sexp";
              version = "git";
              src = inputs.treesit-sexp;
            };
            # excali-mode builds a native module, so it must use the same Emacs
            # variant as the one that will load it.
            excali-mode = (super.emacsPackagesFor _self.emacs-git-pgtk).trivialBuild {
              pname = "excali-mode";
              version = "git";
              src = inputs.excali-mode;
              buildInputs = with super.pkgs; [
                cairo
                pango
              ];
              nativeBuildInputs = with super.pkgs; [
                pkg-config
              ];
              preBuild = ''
                make module
              '';
              installPhase = ''
                runHook preInstall

                LISPDIR=$out/share/emacs/site-lisp
                install -d "$LISPDIR"
                install *.el *.elc excali-module.* "$LISPDIR"

                runHook postInstall
              '';
            };
            majutsu = super.emacs.pkgs.trivialBuild {
              pname = "majutsu";
              version = "git";
              src = inputs.majutsu;
              # Keep this in sync with majutsu.el's Package-Requires; trivialBuild
              # needs dependencies available while byte-compiling all source files.
              packageRequires = [
                super.emacs.pkgs.compat
                super.emacs.pkgs.consult
                super.emacs.pkgs.forge
                super.emacs.pkgs.magit
                super.emacs.pkgs.plz
                super.emacs.pkgs.transient
              ];
            };
            wizard = super.emacs.pkgs.trivialBuild {
              pname = "wizard";
              version = "git";
              src = inputs.wizard_el;
            };
          };
        })
      ]
      ++ (lib.attrValues localOverlays)
    );
  };

  perSystem =
    { system, ... }:
    {
      _module.args.pkgs = import inputs.nixpkgs {
        inherit system;
        overlays = [ inputs.self.overlays.default ];
        config = {
          allowUnfree = true;
          allowAliases = true;
        };
      };
    };
}
