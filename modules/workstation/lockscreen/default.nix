{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.workstation.lockscreen;
  user = config.attributes.mainUser.name;
in {
  options = {
    workstation.lockscreen = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable automatic screen locking";
      };
      respect.playback = mkOption {
        type = types.bool;
        default = true;
        description = "Do not lock, while playing media";
      };
      respect.fullscreen = mkOption {
        type = types.bool;
        default = true;
        description = "Do not lock, when active window is fullscreen";
      };
      notification.urgency = mkOption {
        type = types.enum [ "normal" "critical" ];
        default = "critical";
        description = "Notification urgency level";
      };
      notification.timeout = mkOption {
        type = types.int;
        default = 7000;
        description = "Notification timeout";
      };
      timers.alert = mkOption {
        type = types.int;
        default = 150;
        description = "Seconds of idle time, before notification fires";
      };
      timers.lock = mkOption {
        type = types.int;
        default = 30;
        description = "Seconds of idle time between alert and locking.";
      };
      command.notify = mkOption {
        type = types.str;
        default = ''
          ${lib.getExe' pkgs.libnotify "notify-send"} -t ${builtins.toString cfg.notification.timeout} \
                                     -u ${cfg.notification.urgency} 'Locking in ${builtins.toString cfg.timers.lock} seconds' '';
        description = "Command to use for notification display";
      };
      command.lock.bg = mkOption {
        type = types.str;
        default = "232729";
        description = "`rrggbbaa` for i3lock background";
      };
      command.lock.textColor = mkOption {
        type = types.str;
        default = "ffffff";
        description = "`rrggbbaa` for i3lock text";
      };
      command.lock.wallpaper = mkOption {
        type = types.str;
        default =
          optionalString
          (config.appearance.wallpaper.current != "")
          (with config.appearance.wallpaper; "${rootDir}/${current}");
        description = "Wallpaper image for i3lock";
      };
      command.lock.manual = mkOption {
        type = types.str;
        default = ''${lib.getExe pkgs.i3lock-color} --keylayout 2 -c ${cfg.command.lock.bg} ${
            optionalString (cfg.command.lock.wallpaper != "") "-i ${cfg.command.lock.wallpaper} -F"
          } --layout-color=${
            cfg.command.lock.textColor
          } --time-color=${
            cfg.command.lock.textColor
          } --date-color=${
            cfg.command.lock.textColor
          } --greeter-color=${
            cfg.command.lock.textColor
          } --pass-media-keys --date-str="%Y/%m/%d %a" && ${lib.getExe pkgs.xset} dpms force off'';
        description = "Command for locking screen manually";
      };
      command.lock.lid = mkOption {
        type = types.str;
        default = ''${lib.getExe pkgs.i3lock-color} --nofork --keylayout 2 -c ${cfg.command.lock.bg} ${
            optionalString (cfg.command.lock.wallpaper != "") "-i ${cfg.command.lock.wallpaper} -F"
          } --layout-color=${
            cfg.command.lock.textColor
          } --time-color=${
            cfg.command.lock.textColor
          } --date-color=${
            cfg.command.lock.textColor
          } --greeter-color=${
            cfg.command.lock.textColor
          } --pass-media-keys --date-str="%Y/%m/%d %a"'';
        description = "Command for locking screen on lid close";
      };
      commands.preLock = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "List of commands to perform before screen locking";
      };
      commands.postUnlock = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "List of commands to perform after screen unlocking";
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
      home-manager.users."${user}" = {
        services.xidlehook = {
          enable = true;
          not-when-fullscreen = cfg.respect.fullscreen;
          not-when-audio = cfg.respect.playback;
          detect-sleep = true;
          timers = [
            {
              delay = cfg.timers.alert;
              command = cfg.command.notify;
            }
            {
              delay = cfg.timers.lock;
              command = cfg.command.lock.manual;
              canceller = ''${lib.getExe' pkgs.libnotify "notify-send"} "Idle" "Resuming activity"'';
            }
          ];
        };
      };
      systemd.services.screenlocker = {
        description = "Lock screen before going asleep";
        environment = { DISPLAY = ":0"; };
        serviceConfig = {
          User = "${user}";
          StandardOutput = "journal";
          StandardError = "journal";
          ExecStartPre = lib.concatStringsSep " && " cfg.commands.preLock;
        };
        script = cfg.command.lock.lid;
        before = [ "sleep.target" "suspend.target" "hibernate.target" "hybrid-sleep.target" ];
        wantedBy = [ "sleep.target" "suspend.target" "hibernate.target" "hybrid-sleep.target" ];
      };
      security.pam.services.i3lock.enable = true;
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = [
        {
          key =
            if config.attributes.hardware.dmiSystemVersion == "ThinkPad X270"
            then [ "XF86Tools" ]
            else [ "XF86ScreenSaver" ];
          cmd = [
            (lib.concatStringsSep " && " cfg.commands.preLock)
            cfg.command.lock.manual
            (lib.concatStringsSep " && " cfg.commands.postUnlock)
          ];
          mode = "root";
        }
      ];
    })
  ];
}
