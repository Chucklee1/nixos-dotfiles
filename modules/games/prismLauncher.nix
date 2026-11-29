{inputs, ...}: {
  nix = [{nixpkgs.overlays = [inputs.prismlauncher.overlays.default];}];

  home = [
    ({pkgs, ...}: {
      home.packages = [
        # it can be a pain so I just wrote a script
        # (pkgs.writeShellScriptBin "getJDK" (builtins.readFile "${self}/assets/scripts/getJDK"))
        (pkgs.prismlauncher.override {
          jdks = [
            pkgs.temurin-bin-21
            pkgs.temurin-bin-26
          ];
        })
      ];
    })
  ];
}
