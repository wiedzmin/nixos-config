{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.ext.networking.vpn;
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
in {
  options = {
    ext.networking.vpn = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable VPN support";
      };
      meta = mkOption {
        type = types.attrs;
        description = "VPN metadata.";
        default = {};
      };
      wm.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable WM keybindings.";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      workstation.systemtraits.instructions = ''
        ${lib.getExe' pkgs.redis "redis-cli"} set net/vpn_meta ${mkRedisJSON cfg.meta}
      '';
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = [
        {
          key = [ "v" ];
          cmd = "${lib.getExe' nurpkgs.toolbox "vpn"} --status";
          mode = "network";
        }
        {
          key = [ "Shift" "v" ];
          cmd = "${lib.getExe' nurpkgs.toolbox "vpn"} --stop-all";
          mode = "network";
        }
      ];
    })
  ];
}
