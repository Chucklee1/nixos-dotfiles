{mod, ...}:
with mod; {
  system = "x86_64-linux";
  type = "nixos";
  user = "goat";
  modules = [
    programs.discord
    programs.emacs
    programs.nixvim
    programs.git
    programs.jujutsu
    programs.kitty
    programs.niri
    programs.obs
    programs.waybar
    programs.yazi
    programs.chromium
    programs.zen-browser

    games.fluorine
    games.hytale
    games.openmw
    games.osu
    games.prismLauncher
    games.steam

    hardware.uinput

    software.dev
    software.java
    software.texlive

    system.boot
    system.home
    system.impermanence
    system.network
    system.pkgconfig
    system.sops
    system.core
    system.users

    services.graphical
    services.syncthing
    services.tailscale
    services.midi

    shell.fish
    shell.nushell
    shell.variables

    theming.blockgame
    theming.stylix

    virt.podman
    virt.qemu
  ];

  extraConfig = let
    WD = "ff111615-41d4-4836-8adc-c9374e08bee9";
    EFI = "5F4E-A7BB"; # on same device as WD
    EVO = "5a5dcb04-31cb-4fae-8fbe-1e8e83a83501";
    SEGATE = "0896390c-3618-46ea-a7cf-1f063694afb7";
    # passing fsType first to allow for specifying mkfs.fsType when calling
    # if there are no options, pass an empty list
    mkfs' = fsType: path: device: options: {
      fileSystems."${path}" =
        {
          inherit device fsType;
        }
        // (
          if (options == null)
          then {}
          else {inherit options;}
        );
    };

    mkfs = {
      btrfs = path: uuid: options: mkfs' "btrfs" path "/dev/disk/by-uuid/${uuid}" options;
      ext4 = path: uuid: options: mkfs' "ext4" path "/dev/disk/by-uuid/${uuid}" options;
      vfat = path: uuid: options: mkfs' "vfat" path "/dev/disk/by-uuid/${uuid}" options;
    };
  in [
    (mkfs.vfat "/boot/efi" EFI ["fmask=0077" "dmask=0077"])
    (mkfs.btrfs "/boot" WD ["subvol=WD/nixos/boot" "noatime"])
    (mkfs.btrfs "/persist" WD ["subvol=WD/nixos/persist" "noatime" "compress=zstd:1"])
    (mkfs.btrfs "/nix" WD ["subvol=WD/nix" "noatime" "compress=zstd:1"])

    (mkfs.btrfs "/" WD ["subvol=WD/nixos/root" "noatime" "compress=zstd:1"])

    (mkfs.btrfs "/opt" EVO ["subvol=EVO/opt" "noatime"])
    (mkfs.btrfs "/opt/Games" EVO ["subvol=EVO/Games" "noatime"])
    (mkfs.btrfs "/opt/Steam" EVO ["subvol=EVO/Steam" "noatime"])

    (mkfs.btrfs "/srv" EVO ["subvol=EVO/srv" "noatime" "compress=zstd:1"])

    (mkfs.btrfs "/.snapshots/WD" WD ["subvol=WD/.snapshots" "noatime" "compress=zstd:1"])
    (mkfs.btrfs "/.snapshots/EVO" EVO ["subvol=EVO/.snapshots" "noatime" "compress=zstd"])

    (mkfs.ext4 "/srv/media" SEGATE ["noatime" "nofail"])

    ({
      lib,
      config,
      user,
      ...
    }: {
      swapDevices = [];
      boot.loader.efi.efiSysMountPoint = "/boot/efi";
      # kernel
      boot.initrd.availableKernelModules = [
        "xhci_pci"
        "ahci"
        "nvme"
        "usbhid"
        "usb_storage"
        "sd_mod"
      ];
      boot.initrd.kernelModules = [
        "vfio_pci"
        "vfio"
        "vfio_iommu_type1"
        "ntsync"
      ];

      boot.supportedFilesystems = ["btrfs" "ext4" "ntfs"];

      # vm stuff
      boot.kernelModules = [
        "kvm"
        "kvmfr"
        "kvm_amd"
      ];
      boot.kernelParams = [
        "amd_iommu=on"
        "iommu=pt"
        "video=efifb:off"
        "vfio-pci.ids=10de:2503,10de:228e"
      ];
      boot.blacklistedKernelModules = [
        "nouveau"
        "nvidia"
        "nvidia_drm"
        "nvidia_modeset"
        "nvidiafb"
      ];

      boot.extraModulePackages = [config.boot.kernelPackages.kvmfr];
      boot.extraModprobeConfig = ''
        options kvmfr static_size_mb=32
      '';

      hardware.keyboard.qmk.enable = true;
      hardware.keyboard.qmk.keychronSupport = true;
      services.udev.extraRules = ''
        SUBSYSTEM=="kvmfr", OWNER="${user}", GROUP="kvm", MODE="0660"
      '';

      virtualisation.libvirtd.qemu.verbatimConfig = ''
        cgroup_device_acl = [
            "/dev/null", "/dev/full", "/dev/zero",
            "/dev/random", "/dev/urandom",
            "/dev/ptmx", "/dev/kvm",
            "/dev/kvmfr0"
        ]
      '';

      security.pam.loginLimits = [
        {
          domain = "@kvm";
          item = "memlock";
          type = "-";
          value = "unlimited";
        }
      ];

      # cpu
      hardware.cpu.amd.updateMicrocode = true;
      hardware.enableRedistributableFirmware = true;

      # gpu
      services.xserver.videoDrivers = lib.mkForce ["amdgpu"];
    })
    # impermenance setup
    {
      # persistance stuff
      services.impermanence = {
        device = "/dev/disk/by-label/WD";
        root = {
          target = "WD/nixos/root";
          blank = "WD/nixos/root_blank";
        };
        persist = {
          system.directories = [
            "/var/lib/tailscale"
            "/var/lib/libvirt"
          ];
          user.directories = [
            ".cache/zen"
            ".config/discord"
            ".config/fluorine"
            ".config/mo2-lint"
            ".config/nicotine"
            ".config/obs-studio"
            ".config/zen"
            ".local/share/direnv"
            ".local/share/fluorine"
            ".local/share/mo2-lint"
            ".local/share/nicotine"
            ".local/state/syncthing"
            ".local/share/Terraria"
            ".local/share/zoxide"
            ".factorio"
          ];
        };
      };
    }
    # pkgs
    ({pkgs, ...}: {
      environment.systemPackages = with pkgs; [
        nicotine-plus
        picard
        qbittorrent
        teams-for-linux
        zoom-us
      ];

      networking.firewall.allowedTCPPorts = [2234 2242];
    })
    # sops
    ({
      config,
      user,
      ...
    }: {
      sops.age.keyFile = "/persist/secrets/age.keys.txt";
      users.users.${user}.hashedPasswordFile = config.sops.secrets."gregtrain/goat".path;
    })
    ({
      lib,
      user,
      ...
    }: let
      mon = {
        name = "HKC OVERSEAS LIMITED 24E4 0000000000001";
        w = 1920;
        h = 1080;
        r = 165.001;
      };
      mouse.accelSpeed = -0.75;
    in {
      # for x11
      services.libinput.mouse.accelSpeed = "${toString mouse.accelSpeed}";

      # symlink setup on login
      home-manager.users.${user} = {
        # actually open zoom apps
        xdg.mimeApps.defaultApplications = {
          "x-scheme-handler/zoommtg" = "Zoom.desktop";
          "x-scheme-handler/zoomus" = "Zoom.desktop";
        };

        programs.fish.loginShellInit = ''
          sln $HOME/Repos/nixos-dotfiles $HOME/
          sln $HOME/Repos/nixos-dotfiles/pkgs/emacs/config.el $HOME/.emacs.d/init.el
          sln $HOME/Repos/nixos-dotfiles/pkgs/emacs/snippets $HOME/.emacs.d/

          sln /srv/media/Music $HOME/
          sln /srv/media/Pictures $HOME/
          sln /srv/media/Videos $HOME/

          sln /opt/Steam $HOME/.local/share/
          for it in /opt/Games/*
            sln $it $HOME/.local/share/
          end

          sln /opt/Games/r2modman/data $HOME/.config/r2modman
          sln /opt/Games/r2modman/local $HOME/.config/r2modmanPlus-local



          if test -f $HOME/.local/share/fluorine/bin/fluorine-manager
            mkdir -p $HOME/.local/bin
            sln $HOME/.local/share/fluorine/bin/fluorine-manager $HOME/.local/bin/fluorine-manager
          end
        '';

        # monitor configuration
        programs.niri.settings = {
          # must use {} since niri does not like "key = function -float;"
          input.mouse = lib.mkForce {accel-speed = -0.75;};
          # no clue why my monitor has so many 0's...
          outputs."${mon.name}".mode = {
            width = mon.w;
            height = mon.h;
            refresh = mon.r;
          };
        };
      };
    })
  ];
}
# {
#   boot.loader.grub.useOSProber = true;
#   # dual boot entry so I dont need a seperate bootloader for arch
#   boot.loader.grub.extraEntries = ''
#     menuentry "arch" {
#         insmod btrfs
#         search --no-floppy --fs-uuid --set=root ${WD}
#         linux /WD/arch/boot/vmlinuz-linux root=UUID=${WD} rw rootflags=subvol=WD/arch/root
#         initrd /WD/arch/boot/initramfs-linux.img
#     }
#   '';
# }

