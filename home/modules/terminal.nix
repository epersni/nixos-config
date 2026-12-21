{ ... }:

{
  programs.alacritty = {
    enable = true;
    settings = {
      font = {
        normal.family = "DejaVu Sans Mono";
        size = 8;
      };
      colors = {
        primary = {
          background = "#ffffff";
          foreground = "#222222";
        };
        cursor = {
          text = "#ffffff";
          cursor = "#222222";
        };
        normal = {
          black = "#222222";
          red = "#b00020";
          green = "#176b2c";
          yellow = "#795500";
          blue = "#005bbb";
          magenta = "#8b3fa8";
          cyan = "#007c83";
          white = "#dddddd";
        };
        bright = {
          black = "#555555";
          red = "#d32f2f";
          green = "#218838";
          yellow = "#9a6b00";
          blue = "#1565c0";
          magenta = "#a64ca6";
          cyan = "#008b8b";
          white = "#ffffff";
        };
      };
    };
  };
}
