# Raspberry Pi 5 (`rpi5`)

The boot microSD holds Raspberry Pi firmware, U-Boot, and up to five NixOS boot generations. The Kingston NVMe holds persistent Btrfs subvolumes for `/`, `/nix`, and `/home`. There is no UEFI, Secure Boot, or EEPROM change. Keep the installer microSD as the separate rescue card.

## Install from the current rescue card

1. Prepare a **spare** microSD with an MBR partition table and a first partition of at least 2 GiB formatted as FAT32 with the filesystem label `RPI5_BOOT`. Use another machine or a USB card reader on the running installer. Do not reformat the rescue card. Connect the spare card to the Pi via USB for the install, but move it to the Pi's microSD slot for normal boot.
2. On the Pi, from a checkout of this flake in the installer, run the following as root. First check `lsblk` and confirm that the by-id path in [`disko.nix`](disko.nix) resolves to the 1 TB Kingston NVMe, not the live installer. Confirm `/dev/disk/by-label/RPI5_BOOT` is the spare card and that there are no other mounts under `/mnt`.

   **The Disko command below erases both existing partitions on the Kingston NVMe.** It does not partition or format either microSD.

   ```sh
   lsblk -o NAME,SIZE,MODEL,FSTYPE,LABEL,MOUNTPOINTS
   readlink -f /dev/disk/by-id/nvme-eui.00000000000000000026b7686c1c8855
   readlink -f /dev/disk/by-label/RPI5_BOOT
   nix build --impure .#nixosConfigurations.rpi5.config.system.build.destroyFormatMount \
     --out-link /tmp/rpi5-disko
   /tmp/rpi5-disko/bin/disko-destroy-format-mount
   mkdir -p /mnt/boot
   mount -o umask=0077 /dev/disk/by-label/RPI5_BOOT /mnt/boot
   findmnt -R /mnt
   ```

3. Verify `/mnt`, `/mnt/nix`, and `/mnt/home` are Btrfs on the NVMe and `/mnt/boot` is FAT on the **spare** card. Then install and check that both firmware and extlinux files landed on the card:

   ```sh
   nixos-install --impure --flake .#rpi5 --no-root-passwd
   findmnt --mountpoint /mnt/boot
   ls -l /mnt/boot/{config.txt,u-boot.bin,extlinux/extlinux.conf}
   ```

4. Power off, remove the rescue card, and move the boot card into the Pi's microSD slot. Boot with Ethernet connected and look up the `rpi5` DHCP lease. Log in as `bbigras` with an existing authorized security key. SSH password and root login are disabled; `bbigras` uses passwordless `sudo`.

Before updates, verify `/boot` is mounted from the boot card. If a generation fails to boot, use the extlinux menu if you have a U-Boot console, or boot from the rescue card and mount the Btrfs subvolumes and boot card to repair the installation. A USB keyboard may not work in U-Boot on the Pi 5.
