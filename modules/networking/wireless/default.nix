{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.ext.networking.wireless;
  user = config.attributes.mainUser.name;
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
in {
  options = {
    ext.networking.wireless = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable networking wireless support";
      };
      backend = mkOption {
        type = types.enum [ "iwd" "wpa_supplicant" ];
        default = "iwd";
        description = "Which system module to use";
      };
      macAddress = mkOption {
        type = types.str;
        default = "";
        description = ''
          MAC address for wifi interface to use.

          Highly usable for hardware independence (ex.: laptop cages swapping).
        '';
      };
      ifacesMap = mkOption {
        type = types.attrs;
        default = {};
        description = "WLAN interface-to-device mapping";
      };
      wireless.driver = mkOption {
        type = types.str;
        default = "nl80211";
        description = "Driver name for `wireless` system module";
      };
      bluetooth.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable Bluetooth support";
      };
      bluetooth.devices = mkOption {
        type = types.attrs;
        default = {};
        description = "Bluetooth devices metadata";
      };
      bluetooth.defaultHeadset = mkOption {
        type = types.str;
        default = "";
        description = "Default Bluetooth headset to use";
      };
      tools.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable network monitoring/debug tools";
      };
      wm.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable WM tools/keybindings";
      };
      wm.dmenu.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable dmenu frontend(s)";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      nixpkgs.config.packageOverrides = _: {
        wifi-status = pkgs.writeShellApplication {
          name = "wifi-status";
          runtimeInputs = with pkgs; [ gawk wirelesstools ];
          text = builtins.readFile ./scripts/wifi-status.sh;
        };
      };

      boot.extraModprobeConfig = ''
        options iwlwifi 11n_disable=1 power_save=1 power_level=2
      '';

      # FIXME: udev rule(s) against `networking.wlanInterfaces` are failing for some reason, see button below
      # "~/workspace/repos/github.com/NixOS/nixpkgs/nixos/modules/tasks/network-interfaces.nix:L1943:C75"
      # networking.wlanInterfaces = optionalAttrs (cfg.ifacesMap != { }) cfg.ifacesMap;
      networking.networkmanager.wifi.macAddress = optionalString (cfg.macAddress != "") cfg.macAddress;
    })
    (mkIf (cfg.enable && cfg.backend == "iwd") {
      networking.wireless.iwd.enable = true;
      networking.networkmanager.wifi.backend = "iwd";
      home-manager.users."${user}" = { home.packages = with pkgs; [ iwgtk iwmenu ]; };
    })
    (mkIf (cfg.enable && cfg.backend == "wireless") {
      networking.wireless = {
        enable = true;
        inherit (cfg.wireless) driver;
        userControlled.enable = true;
        interfaces = builtins.attrNames cfg.ifacesMap;
      };
    })
    (mkIf (cfg.enable && cfg.bluetooth.enable) {
      hardware = {
        bluetooth = {
          enable = true;
          powerOnBoot = true;
          package = pkgs.bluez;
          settings = {
            General = {
              Enable = "Source,Sink,Media,Socket";
              Experimental = true;
            };
          };
        };
      };
      services.blueman.enable = true;
      home-manager.users."${user}" = { home.packages = with pkgs; [ bluetooth_battery ]; };
      workstation.systemtraits.instructions = ''
        ${lib.getExe' pkgs.redis "redis-cli"} set networking/wireless/headsets ${
          mkRedisJSON (lib.mapAttrsToList (_: mac: mac) cfg.bluetooth.devices)
        }
      '';
    })
    (mkIf (cfg.enable && cfg.tools.enable) { programs.wavemon.enable = true; })
    (mkIf (cfg.enable && cfg.wm.enable) {
      programs.nm-applet.enable =
        if (config.wm.i3.enable || !config.attributes.wms.enabled)
        then true
        else false;

      home-manager.users."${user}" = {
        home.packages = with pkgs;
          optionals (cfg.backend == "wireless") [ wpa_supplicant_gui ]
          ++ optionals (cfg.backend == "networkmanager" && cfg.wm.dmenu.enable) [ nurpkgs.dmenu-ng ];
      };
      wmCommon.wsMapping.rules = [
        {
          class = appWindowClass config.attributes.vt.default.traits;
          title = "bluetuith";
          float = true;
        }
      ];
      wmCommon.keybindings.entries =
        optionals (cfg.backend == "networkmanager") [
          ({
              key = [ "Shift" "w" ];
              mode = "network";
            }
            // optionalAttrs (cfg.backend == "networkmanager") {
              cmd = appTUICmd "nmtui" (lib.getExe' pkgs.networkmanager "nmtui") config.attributes.vt.default.traits.terminal.wrapper.template;
            }
            // optionalAttrs (cfg.backend == "wireless") {
              cmd = appTUICmd "wpa_cli" (lib.getExe' pkgs.wpa_supplicant "wpa_cli") config.attributes.vt.default.traits.terminal.wrapper.template;
            })
        ]
        ++ optionals (cfg.backend == "networkmanager" && cfg.wm.dmenu.enable) [
          {
            key = [ "w" ];
            cmd = ''${pkgs.runtimeShell} -l -c "exec ${lib.getExe pkgs.networkmanager_dmenu}"'';
            mode = "network";
          }
        ]
        ++ optionals cfg.bluetooth.enable [
          {
            key = [ "b" ];
            mode = "network";
            cmd = "${lib.getExe pkgs.bzmenu} --launcher rofi"; #  FIXME: parameterize launcher somehow
          }
          {
            key = [ "Shift" "b" ];
            mode = "network";
            cmd = appTUICmd "bluetuith" (lib.getExe pkgs.bluetuith) config.attributes.vt.default.traits.terminal.wrapper.template;
          }
          {
            key = [ "h" ];
            mode = "network";
            cmd = "${lib.getExe' pkgs.bluez "bluetoothctl"} connect ${with cfg.bluetooth; devices.${defaultHeadset}}";
          }
          {
            key = [ "Shift" "h" ];
            mode = "network";
            cmd = "${lib.getExe' pkgs.bluez "bluetoothctl"} disconnect ${with cfg.bluetooth; devices.${defaultHeadset}}";
          }
          {
            key = [ "," ];
            mode = "network";
            cmd = "${lib.getExe' pkgs.bluez "bluetoothctl"} power off";
          }
          {
            key = [ "." ];
            mode = "network";
            cmd = "${lib.getExe' pkgs.bluez "bluetoothctl"} power on";
          }
        ]
        ++ optionals (cfg.backend == "iwd") [
          {
            key = [ "i" ];
            mode = "network";
            cmd = lib.getExe pkgs.iwgtk;
          }
          {
            key = [ "w" ];
            mode = "network";
            cmd = "${lib.getExe pkgs.iwmenu} --launcher rofi"; #  FIXME: parameterize launcher somehow
          }
        ];
    })
    (mkIf (cfg.enable && config.attributes.debug.exposeScripts) {
      home-manager.users."${user}" = { home.packages = with pkgs; [ wifi-status ]; };
    })
  ];
}
