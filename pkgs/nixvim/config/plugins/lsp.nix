{pkgs, ...}: {
  # ---- LANG QOL ----
  plugins = {
    # color preview
    colorizer = {
      enable = true;
      settings.user_default_options.names = false;
    };
    # inline code
    otter.enable = true;
  };

  extraPlugins = with pkgs.vimPlugins; [plenary-nvim];
}
