{
  config,
  pkgs,
  ...
}:
let
  # Compile the menu in the store instead of running the plugin's loader,
  # which expects writable config and data directories.
  whichKeyYaml =
    (pkgs.formats.yaml { }).generate "tmux-which-key.yaml"
      config.local.tmux.whichKeyMenu;
  whichKey = pkgs.buildPackages.tmuxPlugins.tmux-which-key;
  whichKeyInit = pkgs.runCommand "tmux-which-key-init.tmux" { } ''
    ${whichKey}/share/tmux-plugins/tmux-which-key/plugin/build.py \
      "${whichKeyYaml}" "$out"
  '';
in
{
  imports = [
    ../../shared/tmux-defaults.nix
    ./bindings.nix
  ];

  programs.tmux = {
    enable = true;
    prefix = "C-b";
    mouse = true;
    sensibleOnTop = true;
    plugins = with pkgs.tmuxPlugins; [
      extrakto # prefix+Tab: pick text/paths/URLs from scrollback
      fingers # prefix+F: copy visible text using hint labels
      tmux-window-name # name windows by directory and foreground program
    ];

    extraConfig = ''
      set -g extended-keys on
      set -g extended-keys-format csi-u

      # Home Manager appends extraConfig after the Catppuccin plugin.
      set -g status-right-length 100
      set -g status-left-length 100
      set -g status-left ""
      set -g status-right "#{E:@catppuccin_status_application}"
      set -agF status-right "#{E:@catppuccin_status_cpu}"
      set -ag status-right "#{E:@catppuccin_status_session}"
      set -ag status-right "#{E:@catppuccin_status_uptime}"
      set -agF status-right "#{E:@catppuccin_status_battery}"
      set -g popup-style bg=default

      ${config.local.tmux.bindLines}
      source-file "${whichKeyInit}"
    '';
  };
}
