{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
# nsp>dupd|jdupes|rmlint|fpart|czkawka
# nsp>dupd npkg#dupd
# nsp>jdupes npkg#jdupes
# nsp>rmlint npkg#rmlint
# nsp>fpart npkg#fpart
# nsp>czkawka npkg#czkawka
let
  cfg = config.gc;
  user = config.attributes.mainUser.name;
in {
  options = {
    gc = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable automated 'housekeeping'.";
      };
      expired.enable = mkOption {
        type = types.bool;
        default = false;
        description = ''
          Whether to enable $HOME/.cache and $HOME/.config
          temporary files cleaning.
        '';
      };
      expired.cacheDepth = mkOption {
        type = types.str;
        default = "";
        example = "7d";
        description = "Time delta to consider cache files being older expired.";
      };
      expired.tempDepth = mkOption {
        type = types.str;
        default = "";
        example = "30d";
        description = "Time delta to consider temporary files being older expired.";
      };
      expired.calendarTimespec = mkOption {
        type = types.str;
        default = "";
        description = "Timestamp of service activation (in systemd format).";
      };
    };
  };

  config = mkMerge [
    (mkIf (cfg.enable && cfg.expired.enable) {
      assertions = [
        {
          assertion = cfg.expired.enable && cfg.expired.calendarTimespec != "";
          message = "gc: must schedule trash cleaning once it was enabled.";
        }
      ];

      systemd.user.services."purge-home-cache" = {
        description = "Purge homedir cache";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = ''
            ${lib.getExe pkgs.fd} --no-ignore \
                              --changed-before ${cfg.expired.cacheDepth} \
                              . ${homePrefix user ".cache"} \
                              --exec rm -f {}
          '';
          StandardOutput = "journal";
          StandardError = "journal";
        };
      };
      systemd.user.timers."purge-home-cache" =
        renderTimer "Purge homedir cache" "" "" cfg.expired.calendarTimespec false "";

      systemd.user.services."purge-temp-files" = {
        description = "Purge temporary files";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = ''
            ${lib.getExe pkgs.fd} --no-ignore \
                              --changed-before ${cfg.expired.tempDepth} \
                              --type f --type e \
                              . ${homePrefix user ".config"} \
                              --exec ${lib.getExe' pkgs.trash-cli "trash-put"} {}
          '';
          StandardOutput = "journal";
          StandardError = "journal";
        };
      };
      systemd.user.timers."purge-temp-files" =
        renderTimer "Purge temporary files" "" "" cfg.expired.calendarTimespec false "";
    })
  ];
}
