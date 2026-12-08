{
  home = [
    {
      programs.kitty = {
        enable = true;
        settings = {
          # disable blinking
          cursor_blink_interval = 0;
          confirm_os_window_close = 0;
          enable_audio_bell = "no";
          cursor_shape = "beam";
          tab_bar_edge = "bottom";
          tab_bar_style = "separator";
          tab_separator = "\"\"";
          tab_title_template = "\" {title} \"";
        };
      };
    }
    {home.sessionVariables.TERMINAL = "kitty";}
    # qol aliases, maybe will ad more later
    {
      home.shellAliases = {
        kssh = "kitten ssh";
        kdiff = "kitten diff";
        kedit = "kitten edit-in-kitty";
      };
    }
  ];
}
