{ pkgs, ... }:
{
  services.displayManager = {
    # The greeter runs before login, so it needs a system session entry.
    # Home Manager still configures the user's Niri session.
    sessionPackages = [ pkgs.niri ];

    noctalia-greeter = {
      enable = true;

      cursorTheme = {
        package = pkgs.catppuccin-cursors.mochaBlue;
        name = "catppuccin-mocha-blue-cursors";
      };

      settings = {
        cursor.size = 24;
        keyboard = {
          layout = "ca";
          variant = "fr";
        };
        session.default = "Niri";
      };
    };
  };
}
