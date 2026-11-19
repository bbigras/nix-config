# nix-config [![built with nix](https://builtwithnix.org/badge.svg)](https://builtwithnix.org) [![ci](https://github.com/bbigras/nix-config/actions/workflows/ci.yaml/badge.svg)](https://github.com/bbigras/nix-config/actions/workflows/ci.yaml)

WIP

# Features
- flakes
- deploy with deploy-rs
- use the zen Linux kernel
- use [nixos-hardware](https://github.com/NixOS/nixos-hardware)
- use [srvos](https://github.com/nix-community/srvos)
- Full disk encryption on laptop
- [emacs-init module](https://gitlab.com/rycee/nur-expressions/blob/master/hm-modules/emacs-init.nix) for home-manager. See `users/bbigras/dev/emacs.nix`
- overlays
  - emacs-overlay
  - nur
- split-dns with systemd-resolved (might be set in my privates files)
- tailscale

This is heavily based on https://github.com/lovesegfault/nix-config. Many files were copied directly from that repo.

Note that the license should include lovesegfault's copyright on many files. Not sure how to sort that yet.

## Build one host

```sh
nix build .#hosts.desktop --impure
```

## Pixel 6 (nix-on-droid)

The Pixel is a separate nix-on-droid configuration, not a NixOS host. Its
Android app UID and GID are recorded in `configurations/nix-on-droid/pixel6/default.nix` so desktop
and CI builds do not accidentally use the builder's IDs. After installing or
reinstalling nix-on-droid, run `id` on the phone and update those values if
necessary before activating.

Build on an aarch64 machine (or a machine with an aarch64 builder):

```sh
nix build --impure --accept-flake-config .#nixOnDroidConfigurations.pixel6.activationPackage
```

The nix-on-droid upstream configuration currently requires impure evaluation
and its Cachix cache for the prebuilt Android proot binary. CI builds the same
activation package and publishes it to the configured
Cachix cache. On the phone, configure that cache and activate the flake with:

```sh
nix-on-droid switch --flake github:bbigras/nix-config#pixel6
```

`nh` is used for supported hosts; it does not provide a nix-on-droid switch
command.
