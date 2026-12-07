{ pkgs, flake, ... }:

let
  inherit (flake) inputs self;
  nurNoPkgs = import inputs.nur {
    pkgs = null;
    nurpkgs = pkgs;
  };
in
{
  # Android assigns these IDs to the app. Verify with `id` after reinstalling it.
  user = {
    uid = 10591;
    gid = 10591;
    shell = "${pkgs.zsh}/bin/zsh";
  };

  # Test an older Nix while investigating profile symlink resolution on Android.
  nix.package = pkgs.nixVersions.nix_2_34;
  nix.extraOptions = ''
    experimental-features = nix-command flakes
  '';
  environment = {
    packages = with pkgs; [
      vim
      diffutils
      findutils
      tzdata
      hostname
      man
      gawk
      gnugrep
      gnupg
      gnused
      gnutar
      bzip2
      gzip
      xz
      zip
      unzip
      dnsutils
      which
    ];
    etcBackupExtension = ".bak";
    motd = null;
    etc."tmp-sshd".text = ''
      HostKey /data/data/com.termux.nix/files/home/ssh_host_ed25519_key
      Port 8022
    '';
  };

  android-integration = {
    am.enable = true;
    termux-open.enable = true;
    termux-open-url.enable = true;
    termux-setup-storage.enable = true;
    xdg-open.enable = true;
  };

  terminal = {
    font = "${pkgs.nerd-fonts.iosevka}/share/fonts/truetype/NerdFonts/IosevkaNerdFontMono-Regular.ttf";
    colors = {
      background = "#1e1e2e";
      foreground = "#cdd6f4";
      color0 = "#45475a";
      color8 = "#585b70";
      color1 = "#f38ba8";
      color9 = "#f38ba8";
      color2 = "#a6e3a1";
      color10 = "#a6e3a1";
      color3 = "#f9e2af";
      color11 = "#f9e2af";
      color4 = "#89b4fa";
      color12 = "#89b4fa";
      color5 = "#f5c2e7";
      color13 = "#f5c2e7";
      color6 = "#94e2d5";
      color14 = "#94e2d5";
      color7 = "#bac2de";
      color15 = "#a6adc8";
    };
  };

  time.timeZone = "America/Montreal";
  system.stateVersion = "20.09";

  home-manager = {
    # useGlobalPkgs = true;
    useUserPackages = true;
    extraSpecialArgs = { inherit flake; };
    sharedModules = [
      inputs.nix-index-database.homeModules.nix-index
      inputs.catppuccin.homeModules.catppuccin
      inputs.jj-mesh.homeModules.jj-mesh
      nurNoPkgs.repos.rycee.hmModules.emacs-init
      self.homeModules.default
      self.homeModules.emacs
    ];
  };

  home-manager.useGlobalPkgs = true;
  home-manager.config = { pkgs, lib, ... }: {
    imports = [
      # ../../../modules/home/zsh.nix
      # ../../../modules/home/emacs
    ];
    home = {
      stateVersion = "20.09";
      language.base = "fr_CA.UTF-8";
      packages = with pkgs; [
        libqalculate
        cachix
        croc
        sendme
        dumbpipe
        doggo
        fd
        hyperfine
        just
        mosh
        pwgen
        xh
        openssh
        prettyping
        kubernetes-helm
        k9s
        kubie
        kubectl
        kubectx
        kubelogin-oidc
        git-annex
        devpod
        natscli
        viddy
        zrok
        restic
        incus.client
        glasskube
        talosctl
        nix-output-monitor
        attic-client
        git-remote-gcrypt
      ];
    };
    programs = {
      atuin = {
        enable = true;
        settings.auto_sync = true;
      };
      bat.enable = true;
      carapace.enable = true;
      direnv = {
        enable = true;
        silent = true;
        nix-direnv.enable = true;
      };
      eza.enable = true;
      fzf = {
        enable = true;
        defaultCommand = "fd --type f";
        historyWidget.zsh.command = "";
      };
      git = {
        enable = true;
        settings.user = {
          name = "Bruno Bigras";
          email = "bigras.bruno@gmail.com";
        };
      };
      tmux.enable = true;
      yazi.enable = true;
      jq.enable = true;
      htop.enable = true;
      ripgrep.enable = true;
      pay-respects.enable = true;
      ssh = {
        enable = true;
        enableDefaultConfig = false;
        settings."*" = {
          ControlMaster = "auto";
          ControlPersist = lib.mkForce "10m";
          HashKnownHosts = true;
          AddKeysToAgent = "confirm";
        };
      };
      starship.enable = true;
      tealdeer.enable = true;
      zoxide.enable = true;
    };
  };
}
