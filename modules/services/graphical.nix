{
  nix = [
    ({
      lib,
      pkgs,
      ...
    }: {
      # gpu
      hardware.graphics =
        {
          enable = true;
          extraPackages = with pkgs; [
            libvdpau-va-gl
            vulkan-tools
            vulkan-loader
            vulkan-validation-layers
          ];
        }
        // (lib.mkIf pkgs.stdenv.hostPlatform.isx86_64 {
          enable32Bit = true;
          extraPackages32 = [pkgs.pkgsi686Linux.vulkan-loader];
        });

      # input
      services.libinput.enable = true;
      services.libinput.touchpad = {
        naturalScrolling = true;
      };

      # audio
      security.rtkit.enable = true;
      services.pipewire = {
        enable = true;
        alsa.enable = true;
        alsa.support32Bit = true;
        pulse.enable = true;
        jack.enable = true;
      };

      # polkit
      security.polkit.enable = true;

      # portals
      xdg.portal = {
        enable = true;
        xdgOpenUsePortal = true;
        extraPortals = [
          pkgs.xdg-desktop-portal-gtk
          pkgs.xdg-desktop-portal-gnome
        ];
        config = {
          common.default = ["gtk"];
        };
      };
      # specific apps require a gui file manager for xdg-open
      # (cough cough steam)
      programs.thunar.enable = true;
      programs.thunar.plugins = [pkgs.thunar-volman];
      xdg.mime.defaultApplications = {
        "inode/directory" = "thunar.desktop";
      };

      # bluetooth
      hardware.bluetooth.enable = true;
      services.blueman.enable = true;

      # gnome-related
      services.gnome = {
        gnome-keyring.enable = true;
        gnome-settings-daemon.enable = true;
      };

      # misc
      environment.systemPackages = with pkgs; [
        xdg-utils
        udisks
        mpv-unwrapped
        pavucontrol
        pulseaudio
        alsa-utils
        playerctl
        libnotify
        usbutils
      ];
      programs.dconf.enable = true;
      services = {
        printing.enable = true;
        gvfs.enable = true;
      };
    })
  ];

  home = [
    {
      xdg.enable = true;
      xdg.mimeApps.enable = true;
    }
  ];
}
