{
  config,
  flake,
  lib,
  pkgs,
  ...
}:
let
  loader = flake.inputs.raspberry-pi-bootloader;
  bootUUID = "2175-794E";
  bootPath = config.boot.loader.raspberry-pi.firmwarePath;
in
{
  imports = [
    flake.inputs.disko.nixosModules.default
    flake.inputs.nixos-hardware.nixosModules.raspberry-pi-5
    (loader + "/modules/configtxt-config.nix")
    (loader + "/modules/system/boot/loader/raspberrypi")
    ./disko.nix
  ];

  nixpkgs.hostPlatform = "aarch64-linux";
  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];
  system.stateVersion = "26.05";

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/${bootUUID}";
    fsType = "vfat";
    options = [ "umask=0077" ];
  };

  hardware.raspberry-pi.configtxt.settings.all.arm_64bit = true;

  boot = {
    # The Pi kernel lacks tpm-crb, and the NVMe root doesn't use TPM unlocking.
    initrd.systemd.tpm2.enable = false;
    kernelParams = [ "console=tty0" ];
    loader = {
      generic-extlinux-compatible.enable = false;
      raspberry-pi = {
        enable = true;
        variant = "5";
        bootloader = "kernel";
        firmwarePath = "/boot";
        # Keep the diagnostic rpi5test/ directory and the old extlinux files out of GC's scope.
        nixosGenerationsDir = "rpi5-gen";
        configurationLimit = 4;
        # The working diagnostic boot uses vendor DTBs and overlays.
        useGenerationDeviceTree = false;
        configTxtPackage = pkgs.concatText "rpi5-config.txt" [
          config.hardware.raspberry-pi.configtxt.file
          (pkgs.writeText "rpi5-direct-boot.conf" config.hardware.raspberry-pi.config-generated)
        ];
      };
    };
  };

  # Don't let the bootloader write into an unmounted /boot or another card.
  system.build.installBootLoader = lib.mkForce (
    toString (
      pkgs.writeShellScript "install-rpi5-boot" ''
        if ! ${lib.getExe' pkgs.util-linux "findmnt"} --noheadings --mountpoint ${bootPath} --source UUID=${bootUUID} --types vfat > /dev/null; then
          echo "Expected the Raspberry Pi FAT partition (UUID=${bootUUID}) at ${bootPath}" >&2
          exit 1
        fi
        exec ${config.boot.loader.raspberry-pi.firmwarePopulateCmd} -f ${bootPath} -c "$@"
      ''
    )
  );

  networking = {
    hostName = "rpi5";
    useDHCP = false;
    interfaces.end0.useDHCP = true;
  };

  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "no";
    };
  };

  users.mutableUsers = false;
  users.users.bbigras = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys.keys = import ../../../users/bbigras/ssh-keys.nix;
  };

  # The admin account is SSH-key-only and has no password for sudo.
  security.sudo.wheelNeedsPassword = false;
}
