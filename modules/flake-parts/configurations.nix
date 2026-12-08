# Configuration wiring using nixos-unified helpers
# Uses mkLinuxSystem/mkMacosSystem/mkHomeConfiguration for standardized setup
{
  self,
  inputs,
  ...
}:
let
  inherit (self.nixos-unified.lib) mkLinuxSystem;

  # We use home-manager = false because we have our own customized home-manager setup
  # in modules/nixos/default.nix and modules/darwin/default.nix
  mkNixos = mkLinuxSystem { home-manager = false; };
in
{
  flake = {
    nixosConfigurations = {
      desktop = mkNixos (self + "/configurations/nixos/desktop");
      laptop = mkNixos (self + "/configurations/nixos/laptop");
      rpi5 = mkNixos (self + "/configurations/nixos/rpi5");
      work = mkNixos (self + "/configurations/nixos/work");
    };

    nixOnDroidConfigurations.pixel6 = inputs.nix-on-droid.lib.nixOnDroidConfiguration {
      pkgs = import inputs.nixpkgs {
        system = "aarch64-linux";
        overlays = [ self.overlays.default ];
        config.allowUnfree = true;
      };
      extraSpecialArgs.flake = { inherit self inputs; };
      modules = [ (self + "/configurations/nix-on-droid/pixel6/default.nix") ];
    };

    homeConfigurations = {
    };
  };
}
