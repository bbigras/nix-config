# Raspberry Pi 5 (`rpi5`)

Raspberry Pi firmware loads Linux directly from the microSD, without U-Boot or UEFI. The existing FAT partition (UUID `2175-794E`) mounts at `/boot`; Disko only owns the Kingston NVMe, with persistent Btrfs subvolumes for `/`, `/nix`, and `/home`. The EEPROM boot order is unchanged. `bbigras` uses the desktop password at the local console, via the Agenix hash rekeyed for this Pi. SSH stays key-only, and `sudo` is passwordless.

## Build without changing the running Pi

From a checkout on the Pi (or an AArch64-capable builder):

```sh
nix build --impure --out-link /tmp/rpi5-direct-system --expr \
  '(builtins.getFlake ("path:" + toString ./.)).nixosConfigurations.rpi5.config.system.build.toplevel'
```

The expression selects just this host so evaluation doesn't depend on the other hosts' private files. Building does not write anything to `/boot` or activate the system. Don't run Disko on the installed Pi: it erases the NVMe.

## First managed boot and recovery

The manual `rpi5test/` setup booted successfully. Do not overwrite the live boot config until the new system has built and you are ready to test a reboot. Verify `/boot` is mounted from the expected FAT partition first:

```sh
findmnt --mountpoint /boot --source UUID=2175-794E --types vfat
```

On bootloader installation, the generational loader writes `config.txt`, refreshes the Raspberry Pi firmware files, and writes or prunes generations **inside `/boot/rpi5-gen/`**. It does not touch `/boot/rpi5test/` or reformat the card. The new default is selected by `os_prefix=rpi5-gen/default/`; there's no interactive boot menu. Before rebooting, check that the new default contains `kernel.img`, `initrd`, `cmdline.txt`, and the Pi 5 device tree. With four retained generations plus the default, plan for at least five copies of the boot files.

To boot a retained generation when the default won't start, edit `os_prefix` in `config.txt` on the card to point to its directory, e.g. `rpi5-gen/2-default/`. For the first migration only, the manual `rpi5test/` files provide another fallback as long as their NixOS system remains in the NVMe's Nix store. To use them, remove `os_prefix`, set `kernel=rpi5test/kernel.img` and `cmdline=rpi5test/cmdline.txt`, and set `initramfs rpi5test/initrd followkernel`. Leave the other firmware settings in place. A later bootloader installation regenerates `config.txt`.
