{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.packaging.fhs;
  user = config.attributes.mainUser.name;
in {
  options = {
    packaging.fhs = {
      enable = mkOption {
        type = types.bool;
        default = true;
        description = ''
          Whether to enable FHS packaging (i.e.
          Golang, Rust/Cargo, etc.) configuration
          to maintain useful tools/binaries not yet
          added into Nixpkgs.
        '';
      };
      cargo.home = mkOption {
        type = types.str;
        default = ''''${HOME}/.cargo'';
        description = "Cargo home directory";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      home-manager.users."${user}" = {
        home.packages = with pkgs; [
          cargo
        ];
        home.sessionPath = [ "${cfg.cargo.home}/bin" ];
      };
      attributes.cargoBin = "${cfg.cargo.home}/bin";
      shell.core.variables = [
        {
          CARGO_HOME = cfg.cargo.home;
          global = true;
        }
      ];
    })
  ];
}
