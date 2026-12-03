{
  config,
  flake,
  lib,
  pkgs,
  ...
}:
let
  inherit (flake) self;
in
{
  imports = with self.nixosModules; [
    aspell
    common
    nix
    nixpkgs
    resolved
    tmux
  ];

  environment.systemPackages = with pkgs; [
    man-pages
    ghostty.terminfo
  ];

  boot.kernelParams = [ "log_buf_len=10M" ];
  boot.loader.timeout = 0;

  i18n.defaultLocale = "fr_CA.UTF-8";

  networking = {
    firewall = {
      trustedInterfaces = [ "tailscale0" ];
      allowedUDPPorts = [ ];
    };
    useDHCP = false;
    useNetworkd = true;
    wireguard.enable = true;
  };

  security = {
    # pam.services.sudo.u2fAuth = true;
    polkit.enable = true;
    sudo-rs = {
      enable = true;
      wheelNeedsPassword = true;
    };
  };

  services = {
    dbus.implementation = "broker";
    openssh = {
      enable = true;
      hostKeys = [
        {
          type = "mldsa44-ed25519";
          path = "/etc/ssh/ssh_host_mldsa44_ed25519_key";
        }
        # Keep the existing keys for client compatibility and agenix.
        {
          type = "ed25519";
          path = "/etc/ssh/ssh_host_ed25519_key";
        }
        {
          type = "rsa";
          bits = 4096;
          path = "/etc/ssh/ssh_host_rsa_key";
        }
      ];
      settings = {
        # Only allow hybrid post-quantum key exchange.
        KexAlgorithms = [
          "mlkem768x25519-sha256"
          "sntrup761x25519-sha512"
          "sntrup761x25519-sha512@openssh.com"
        ];
        PermitRootLogin = lib.mkDefault "no";
      };
    };
    smartd = {
      enable = true;
      notifications = {
        systembus-notify.enable = true;
      };
    };
    timesyncd.enable = false;
    ntpd-rs = {
      enable = true;
      settings = {
        observability.log-level = "warn";
        source = [
          {
            mode = "nts";
            address = "time.cloudflare.com";
          }
          {
            mode = "nts";
            address = "time1.mbix.ca";
          }
          {
            mode = "nts";
            address = "time.web-clock.ca";
          }
        ];
      };
    };
    tailscale = {
      enable = true;
      openFirewall = true;
      useRoutingFeatures = "client";
      disableUpstreamLogging = true;
    };
    fwupd.daemonSettings.EspLocation = config.boot.loader.efi.efiSysMountPoint;
  };

  system = {
    stateVersion = lib.mkDefault "26.05";
  };

  systemd = {
    network.wait-online.anyInterface = true;
    services.fwupd-refresh = {
      after = [ "polkit.service" ];
      wants = [ "polkit.service" ];
    };
  };

  time.timeZone = "America/Montreal";

  users.mutableUsers = false;
}
