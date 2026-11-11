# Package definitions - exports host configurations for CI builds
# Merges with nixos-unified's packages (activate, update) via config.packages
{ self, ... }:
{
  perSystem =
    {
      pkgs,
      lib,
      system,
      ...
    }:
    let
      # Get derivations from all configuration types
      nixosDrvs = lib.mapAttrs (_: nixos: nixos.config.system.build.toplevel) (
        self.nixosConfigurations or { }
      );
      homeDrvs = lib.mapAttrs (_: home: home.activationPackage) (self.homeConfigurations or { });
      droidDrvs = lib.mapAttrs (_: droid: droid.activationPackage) (self.nixOnDroidConfigurations or { });
      hostDrvs = nixosDrvs // homeDrvs // droidDrvs;

      # Filter to hosts compatible with current system
      compatHostDrvs = lib.filterAttrs (
        name: _:
        let
          isNixos = (self.nixosConfigurations or { }) ? ${name};
          isHome = (self.homeConfigurations or { }) ? ${name};
          isDroid = (self.nixOnDroidConfigurations or { }) ? ${name};

          hostSystem =
            if isNixos then
              self.nixosConfigurations.${name}.pkgs.stdenv.hostPlatform.system
            else if isHome then
              self.homeConfigurations.${name}.pkgs.stdenv.hostPlatform.system
            else if isDroid then
              self.nixOnDroidConfigurations.${name}.pkgs.stdenv.hostPlatform.system
            else
              null;
        in
        hostSystem == system
      ) hostDrvs;

      # Create a linkFarm containing all compatible hosts
      compatHostsFarm = pkgs.linkFarm "hosts-${system}" (
        lib.mapAttrsToList (name: path: { inherit name path; }) compatHostDrvs
      );
    in
    {
      # Host configurations as packages (for CI)
      packages =
        compatHostDrvs
        // (lib.optionalAttrs (compatHostDrvs != { }) {
          default = compatHostsFarm;
        })
        // {
          inherit (pkgs) nix-fast-build;
        };
    };
}
