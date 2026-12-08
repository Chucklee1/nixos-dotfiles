{
  inputs,
  extlib,
  target,
  ...
}: {
  univ = [
    ({pkgs, ...}: {
      nixpkgs.overlays = [inputs.niri.overlays.niri];
      programs.niri.enable = true;
      programs.niri.package = pkgs.niri-unstable;
    })
  ];

  nix = [
    inputs.niri.nixosModules.niri
    # addition on nix-level
    ({pkgs, ...}: {
      environment.systemPackages = with pkgs; [
        egl-wayland
        qt5.qtwayland
        qt6.qtwayland
        wev
        xwayland-satellite
        xwayland
        xwayland-run
        wl-clipboard
        brightnessctl
      ];
    })
  ];

  home =
    (extlib.homeOrNot target [
      inputs.niri.homeModules.niri
      inputs.niri.homeModules.stylix
    ])
    ++ [
      # addition on home-level
      ({
        config,
        pkgs,
        ...
      }: {
        programs.swaylock = {
          enable = true;
          package = pkgs.swaylock-effects;
        };

        services.swaync = {
          enable = true;
        };

        services.wpaperd = {
          enable = true;
          settings.any.path = "${config.stylix.image}";
        };

        services.wlsunset = {
          enable = true;
          temperature.day = 4201;
          temperature.night = 4200;
          # Kivalliq Region, Nunavut, Canada
          latitude = 65.726;
          longitude = -94.806;
        };
      })
      # session vars
      {
        home.sessionVariables = {
          NIXOS_OZONE_WL = "1";
          MOZ_ENABLE_WAYLAND = "1";
          DISPLAY = ":0";
          _JAVA_AWT_WM_NONREPARENTING = "1";
          QT_QPA_PLATFORM = "wayland;xcb";
          QT_WAYLAND_DISABLE_WINDOWDECORATION = "1";
          QT_AUTO_SCREEN_SCALE_FACTOR = "1";
        };
      }
      # custom scripts
      ({
        config,
        pkgs,
        ...
      }:
        with config.lib.stylix.colors.withHashtag; {
          home.packages = [
            (pkgs.writeShellScriptBin "wmenuScript" ''
              ${pkgs.wmenu}/bin/wmenu-run \
              -N "${base00}" \
              -n "${base07}" \
              -S "${base0D}" \
              -s "${base00}"
            '')
            (pkgs.writeShellScriptBin "toggleWaybar" ''
              if [ "$(systemctl is-active --user waybar)" == "active" ]; then
                  systemctl --user stop waybar
              else
                  systemctl --user start waybar
              fi
            '')
          ];
        })
      # niri config
      ({
        lib,
        config,
        pkgs,
        machine,
        ...
      }: {
        programs.niri.settings = with config.lib.niri.actions; let
          vms = machine == "umbra" || machine == "arm-vmware";
          # helpers
          get = pkg: lib.getExe pkgs.${pkg};
          sh = x: {action = spawn-sh x;};
          notify = x: {spawn = ["notify-send" x];};
          vars = config.home.sessionVariables;
        in {
          # general
          hotkey-overlay.skip-at-startup = !vms;
          prefer-no-csd = true;
          screenshot-path = "~/Pictures/Screenshots/Screenshot-%Y%m%d-%H%M%S.png";
          xwayland-satellite.path = get "xwayland-satellite-unstable";
          # can't be set in ewm
          environment.EDITOR = "emacseditor";

          spawn-at-startup = [
            {sh = "systemctl --user restart waybar";}
            {sh = "emacs --fg-daemon";}
          ];
          switch-events = {
            tablet-mode-on.action = notify "tablet-mode-on";
            tablet-mode-off.action = notify "tablet-mode-off";
            lid-open.action = notify "lid-open";
            lid-close.action = notify "lid-close";
          };

          # input
          input.mod-key =
            if vms
            then "Alt"
            else "Super";
          input.keyboard.xkb.options = "ctrl:nocaps";
          input.keyboard.numlock = true;
          input.mouse.accel-speed = 0.0;
          input.touchpad = {
            tap = true;
            dwt = false;
            natural-scroll = true;
            click-method = "clickfinger";
          };
          cursor.hide-after-inactive-ms = 5000;

          # layout n theming
          layout = {
            gaps = 0;
            border.width = 2;
            always-center-single-column = false;
          };
          # disable annoying hot-corners
          gestures.hot-corners = {
            bottom-left = false;
            bottom-right = false;
            top-left = false;
            top-right = false;
          };

          layer-rules = [
            {
              matches = [{namespace = "^waybar$";}];
              background-effect.blur = true;
            }
          ];

          window-rules = let
            r = 1.0;
          in [
            {
              geometry-corner-radius = {
                top-left = r;
                top-right = r;
                bottom-left = r;
                bottom-right = r;
              };
              clip-to-geometry = true;
            }
            {
              matches = [{app-id = "^org.kde.polkit-kde-authentication-agent$";}];
              block-out-from = "screen-capture";
              open-floating = true;
            }
            {
              matches = [{app-id = "^xdg-desktop-portal-gtk$";}];
              open-floating = true;
            }
            {
              matches = [
                {app-id = "^(?i)emacs$";}
                {app-id = "^kitty$";}
              ];
              background-effect.blur = true;
            }
          ];

          # keybinds
          binds = {
            # programs
            "Mod+Return" = sh "${vars.TERMINAL or "alacritty"}";
            "Mod+E" = sh "${vars.EDITOR or "emacseditor"}";
            "Mod+Shift+B" = sh "${vars.BROWSER or "firefox"}";
            "Mod+Space" = sh "wmenuScript";
            "XF86Search" = sh "wmenuScript";
            "Mod+Shift+L" = sh "swaylock";
            "Mod+Shift+C" = sh "${get "wl-color-picker"}";
            "Mod+W" = sh "toggleWaybar";

            # media keys
            "XF86AudioRaiseVolume" = sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.05+";
            "XF86AudioLowerVolume" = sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.05-";
            "XF86AudioMute" = sh "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle";
            "XF86AudioPlay" = sh "${get "playerctl"} play-pause";
            "XF86AudioPrev" = sh "${get "playerctl"} previous";
            "XF86AudioNext" = sh "${get "playerctl"} next";
            "XF86MonBrightnessUp" = sh "${get "brightnessctl"} set 5%+";
            "XF86MonBrightnessDown" = sh "${get "brightnessctl"} set 5%-";
            "XF86KbdBrightnessUp" = sh "${get "brightnessctl"} --device=smc::kbd_backlight set 10%+";
            "XF86KbdBrightnessDown" = sh "${get "brightnessctl"} --device=smc::kbd_backlight set 10%-";
            # builtin misc actions
            "Print".action.screenshot = [];
            "Mod+Print".action.screenshot-window = [];
            "XF86Explorer".action.toggle-overview = [];
            "Mod+Shift+slash".action.show-hotkey-overlay = [];
            # quits
            "Mod+Q".action.close-window = [];
            "Ctrl+Mod+BackSpace" = sh "systemctl suspend";
            "Ctrl+Mod+Delete".action.quit = [];
            "Ctrl+Shift+Mod+Delete".action.quit = {skip-confirmation = true;};

            # moving
            "Mod+Up".action.focus-window-or-workspace-up = [];
            "Mod+Down".action.focus-window-or-workspace-down = [];
            "Mod+Shift+Up".action.move-window-up-or-to-workspace-up = [];
            "Mod+Shift+Down".action.move-window-down-or-to-workspace-down = [];
            "Mod+Left".action.focus-column-left = [];
            "Mod+Right".action.focus-column-right = [];
            "Mod+Shift+Left".action.move-column-left = [];
            "Mod+Shift+Right".action.move-column-right = [];

            # column width - using = since + needs shift
            "Mod+Minus".action = set-column-width "-10%";
            "Mod+Equal".action = set-column-width "+10%";
            "Mod+Shift+Minus".action = set-column-width "-1%";
            "Mod+Shift+Equal".action = set-column-width "+1%";
            "Mod+Ctrl+Minus".action = set-window-height "-10%";
            "Mod+Ctrl+Equal".action = set-window-height "+10%";
            # window presets
            "Mod+R".action.switch-preset-column-width = [];
            "Mod+M".action.expand-column-to-available-width = [];
            "Mod+Ctrl+M".action.maximize-column = [];
            "Mod+Shift+M".action.fullscreen-window = [];
            "Mod+Period".action.consume-or-expel-window-right = [];
            "Mod+Comma".action.consume-or-expel-window-left = [];
            # layouts
            "Mod+t".action.toggle-column-tabbed-display = [];
            "Mod+f".action.switch-focus-between-floating-and-tiling = [];
            "Mod+Shift+f".action.toggle-window-floating = [];
          };
        };
      })
    ];
}
