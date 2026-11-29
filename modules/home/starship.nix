{
  config,
  lib,
  pkgs,
  ...
}:
{
  # Home Manager loads Starship's Fish integration only in interactive shells.
  # The async worker is non-interactive and needs an autoloadable right prompt.
  programs.fish.functions.fish_right_prompt = ''
    if test "$TERM" != dumb -a "$TERM" != linux
      ${lib.getExe config.programs.starship.package} prompt --right
    end
  '';

  programs.starship = {
    enable = true;
    settings = {
      right_format = "\${custom.jj}";
      custom = {
        jj = {
          when = "${lib.getExe pkgs.jj-starship} detect";
          shell = [ "${lib.getExe pkgs.jj-starship}" ];
          format = "$output ";
        };
      };
      git_branch.disabled = true;
      git_status.disabled = true;
    };
    presets = [
      "nerd-font-symbols"
      "pure-preset"
    ];
  };
}
