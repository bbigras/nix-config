{ config, ... }:

{
  age.secrets.niks3-auth-token.rekeyFile = ../../secrets/niks3-auth-token.age;

  # The uploader connects to the local Nix daemon to restore queue GC roots.
  nix.settings.allowed-users = [ "niks3-auto-upload" ];

  services.niks3-auto-upload = {
    enable = true;
    serverUrl = "http://cade:5751";
    authTokenFile = config.age.secrets.niks3-auth-token.path;
  };
}
