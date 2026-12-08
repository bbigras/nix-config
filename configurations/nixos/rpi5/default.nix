{ flake, ... }:
{
  imports = [
    flake.inputs.disko.nixosModules.default
    flake.inputs.nixos-hardware.nixosModules.raspberry-pi-5
    ./disko.nix
  ];

  nixpkgs.hostPlatform = "aarch64-linux";
  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];
  system.stateVersion = "26.05";

  # Keep both the Pi firmware and the extlinux generations on the boot card.
  fileSystems."/boot" = {
    device = "/dev/disk/by-label/RPI5_BOOT";
    fsType = "vfat";
    options = [ "umask=0077" ];
  };

  hardware.raspberry-pi.firmware = {
    enable = true;
    path = "/boot";
    uboot.enable = true;
  };

  # The Pi kernel lacks tpm-crb, and the NVMe root doesn't use TPM unlocking.
  boot.initrd.systemd.tpm2.enable = false;

  boot.loader = {
    timeout = 5;
    generic-extlinux-compatible.configurationLimit = 5;
  };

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
