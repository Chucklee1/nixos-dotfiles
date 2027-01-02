{
  nix = [
    ({pkgs, npkgs, ...}: {
      environment.systemPackages = [
        npkgs.openmw
        (pkgs.momw-tools-pack.override {generateFishCompletions = true;})
      ];
    })
  ];
}
