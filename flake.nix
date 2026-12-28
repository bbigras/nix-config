{
  description = "bbigras's NixOS config";

  nixConfig = rec {
    extra-substituters = [
      "https://bbigras-nix-config.cachix.org?priority=1"
      "https://nix-community.cachix.org?priority=2"
      "https://nix-on-droid.cachix.org?priority=3"
    ];
    extra-trusted-substituters = extra-substituters;
    extra-trusted-public-keys = [
      "bbigras-nix-config.cachix.org-1:aXL6Q9Oi0jyF79YAKRu17iVNk9HY0p23OZX7FA8ulhU="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "nix-on-droid.cachix.org-1:56snoMJTXmDRC1Ei24CmKoUqvHJ9XCp+nidK7qkMQrU="
    ];
  };

  inputs = {
    # Noctalia community plugins, pinned for both desktop and laptop.
    noctalia-community-plugins = {
      url = "github:noctalia-dev/community-plugins/2aa247e8fcfee57e520048e02eca3e33dfebfe67";
      flake = false;
    };

    # Core infrastructure
    nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    # Temporary overlay inputs are excluded from Renovate updates.
    nixpkgs_television.url = "github:nixos/nixpkgs?rev=269d1c39de16af0603baae3c5d415ec93883a1c3";
    niks3 = {
      url = "github:Mic92/niks3";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };

    # CI workflow generation
    actions-nix = {
      url = "github:nialov/actions.nix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-parts.follows = "flake-parts";
        git-hooks.follows = "git-hooks";
      };
    };

    # nixos-unified for unified configuration management
    nixos-unified.url = "github:srid/nixos-unified";

    # System modules
    nix-on-droid = {
      url = "github:nix-community/nix-on-droid";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Security and secrets
    agenix = {
      url = "github:ryantm/agenix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
    agenix-rekey = {
      url = "github:oddlama/agenix-rekey";
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
        pre-commit-hooks.follows = "git-hooks";
        treefmt-nix.follows = "treefmt-nix";
        flake-compat.follows = "flake-compat";
      };
    };

    # Disk management
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Persistence
    impermanence = {
      url = "github:nix-community/impermanence";
      inputs = {
        home-manager.follows = "home-manager";
        nixpkgs.follows = "nixpkgs";
      };
    };

    # Secure boot
    lanzaboote = {
      url = "github:nix-community/lanzaboote";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        pre-commit.follows = "git-hooks";
      };
    };

    # Build tools
    nix-fast-build = {
      url = "github:Mic92/nix-fast-build";
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
      };
    };

    # Package index
    nix-index-database = {
      url = "github:Mic92/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Hardware support
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    nixos-hardware.inputs.nixpkgs.follows = "nixpkgs";
    # Use only the direct bootloader modules; keep the existing Pi kernel and firmware.
    raspberry-pi-bootloader = {
      url = "github:nvmd/nixos-raspberrypi/main";
      flake = false;
    };
    nixos-facter-modules.url = "github:nix-community/nixos-facter-modules";

    # Development tools
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs = {
        flake-compat.follows = "flake-compat";
        nixpkgs.follows = "nixpkgs";
      };
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Utility inputs
    flake-compat = {
      url = "github:edolstra/flake-compat";
      flake = false;
    };
    systems.url = "github:nix-systems/default";

    # Theming
    catppuccin = {
      url = "github:catppuccin/nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    hermes-agent = {
      url = "github:NousResearch/hermes-agent/v1.1.2";
      inputs = {
        flake-parts.follows = "flake-parts";
        home-manager.follows = "home-manager";
      };
    };

    jj-mesh = {
      url = "github:baptiste0928/jj-mesh";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nur = {
      url = "github:nix-community/NUR";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
    };
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    minimal-emacs-d = {
      url = "github:jamescherti/minimal-emacs.d";
      flake = false;
    };

    # emacs packages
    batppuccin-emacs = {
      url = "github:bbatsov/batppuccin-emacs";
      flake = false;
    };
    eglot-multi-preset = {
      url = "github:kn66/eglot-multi-preset";
      flake = false;
    };
    eglot-x = {
      url = "github:nemethf/eglot-x";
      flake = false;
    };
    treesit-sexp = {
      url = "github:alexispurslane/treesit-sexp";
      flake = false;
    };
    majutsu = {
      url = "github:0WD0/majutsu";
      flake = false;
    };
    space-tree = {
      url = "github:chiply/space-tree";
      flake = false;
    };
    excali-mode = {
      url = "github:yibie/excali-mode";
      flake = false;
    };
    wizard_el = {
      url = "github:jamescherti/wizard.el";
      flake = false;
    };
  };

  outputs =
    inputs:
    inputs.nixos-unified.lib.mkFlake {
      inherit inputs;
      root = ./.;
      systems = [
        "aarch64-linux"
        "x86_64-linux"
      ];
    };
}
