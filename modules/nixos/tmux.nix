# System fallback for users without the Home Manager profile.
{
  imports = [ ../shared/tmux-defaults.nix ];

  programs.tmux = {
    enable = true;
    # Only the system config owns session startup; prefix+R reloads the personal profile.
    newSession = true;
    extraConfig = ''
      set -wg automatic-rename on
      set -g status-right '%a | %Y-%m-%d | %H:%M'
    '';
  };
}
