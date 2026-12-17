{
  # networking = {
  #   firewall = {
  #     allowedUDPPorts = [
  #       22000 # syncthing
  #       21027 # syncthing discovery
  #     ];
  #     allowedTCPPorts = [
  #       22000 # syncthing
  #     ];
  #   };
  # };

  services.syncthing = {
    enable = true;
    # Re-enable once nixpkgs fixes the qtutilities patch hash mismatch.
    tray.enable = false;
  };
  systemd.user.services = {
    syncthing = {
      Service = {
        StandardOutput = "null";
      };
    };
  };
}
