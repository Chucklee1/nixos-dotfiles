{nix = [({pkgs, ...}: {environment.systemPackages = [(pkgs.osu-lazer-bin.override {nativeWayland = true;})];})];}
