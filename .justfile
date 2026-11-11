build HOST:
  nix build .#nixosConfigurations.{{HOST}}.config.system.build.toplevel --log-format internal-json -v |& nom --json

# deploy HOST:
#   deploy -s ".#{{HOST}}" -- --impure

pixel6:
  nix build .#nixOnDroidConfigurations.pixel6.activationPackage --impure --accept-flake-config --log-format internal-json -v |& nom --json

# laptop:
#   nom build .#laptop --impure --extra-substituters http://192.168.68.6:8501 --extra-trusted-public-keys "192.168.68.6:zSAiwQJTX02yGP2NSof1Pin339R5YP+91Y5xdaqFsnU="
