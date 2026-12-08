{
  # Disko owns only the NVMe. The boot card is provisioned separately.
  disko.devices.disk.rpi5-nvme = {
    type = "disk";
    device = "/dev/disk/by-id/nvme-eui.00000000000000000026b7686c1c8855";
    content = {
      type = "gpt";
      partitions.nixos = {
        size = "100%";
        content = {
          type = "btrfs";
          subvolumes = {
            "@root" = {
              mountpoint = "/";
              mountOptions = [ "compress=zstd" ];
            };
            "@nix" = {
              mountpoint = "/nix";
              mountOptions = [ "compress=zstd" ];
            };
            "@home" = {
              mountpoint = "/home";
              mountOptions = [ "compress=zstd" ];
            };
          };
        };
      };
    };
  };
}
