{ lib, pkgs, ... }:
{
  programs.fish = {
    enable = true;
    interactiveShellInit = lib.mkMerge [
      (lib.mkBefore ''
        set -g fish_escape_delay_ms 300
        set -g fish_greeting
        set -g async_prompt_functions fish_right_prompt

        # Don't show stale repository status while the right prompt refreshes.
        function fish_right_prompt_loading_indicator
          true
        end
      '')
      (lib.mkAfter ''
        ${pkgs.nix-your-shell}/bin/nix-your-shell --nom fish | source

        fish_default_key_bindings

        set -U __done_min_cmd_duration 5000
        set -U __done_notification_command "~/dev/send_pushover.sh \$title \$message"
      '')
    ];
    plugins = [
      {
        name = "autopair";
        inherit (pkgs.fishPlugins.autopair) src;
      }
      {
        name = "async-prompt";
        inherit (pkgs.fishPlugins.async-prompt) src;
      }
      {
        name = "done";
        inherit (pkgs.fishPlugins.done) src;
      }
    ];
  };
}
