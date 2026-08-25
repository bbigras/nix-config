# Common defaults for the system fallback and the standalone personal profile.
{ lib, ... }:
{
  programs.tmux = {
    aggressiveResize = true;
    clock24 = true;
    escapeTime = 0;
    historyLimit = 30000;
    keyMode = "emacs";
    terminal = "tmux-256color";

    extraConfig = lib.mkBefore ''
      # Use fixed slots beyond tmux's defaults: loading both configs or
      # reloading either one must not append duplicate terminal features.
      set -s 'terminal-features[100]' 'alacritty*:RGB:hyperlinks:usstyle:extkeys:clipboard'
      set -s 'terminal-features[101]' 'foot*:RGB:hyperlinks:usstyle:extkeys:clipboard'
      set -s 'terminal-features[102]' 'xterm*:RGB:hyperlinks:usstyle:extkeys:clipboard'

      set -g set-clipboard on
      set -g focus-events on
      set -g renumber-windows on
      set -wg automatic-rename on
      set -wg monitor-activity on
      set -g visual-activity off

      # When a session loses its last window, switch to a remaining session.
      set -g detach-on-destroy off
    '';
  };
}
