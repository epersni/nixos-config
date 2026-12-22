{ ... }:

{
  imports = [
    ../modules/bash.nix
    ../modules/corsair_headset.nix
    ../modules/firefox.nix
    ../modules/git.nix
    ../modules/packages.nix
    ../modules/screen.nix
    ../modules/terminal.nix
    ../modules/vim.nix
    ../modules/xmonad.nix
  ];

  programs.home-manager.enable = true;

  home.username = "nicklas";
  home.homeDirectory = "/home/nicklas";
  home.stateVersion = "24.05";
  home.sessionVariables = {
    LC_CTYPE = "en_US.UTF-8";
    XMODIFIERS = "@im=local";
  };

  programs.xmonadConfig.xmobar = ''
    Config { font = "xft:DejaVu Sans Mono:size=10"
        , borderColor = "black"
        , border = TopB
        , bgColor = "black"
        , fgColor = "grey"
        , position = TopW L 100
        , commands = [  Run Cpu ["-L","3","-H","50","--normal","green","--high","red"] 10
                        , Run Memory ["-t","Mem: <usedratio>%"] 10
                        , Run BatteryP ["BAT0"] ["-t","<acstatus> Battery: <leftbar> <left>%", "-L","20", "-H","80", "-l","red", "-n","yellow", "-h","green", "--", "-O", "Charging", "-o", ""] 10
                        , Run Swap [] 10
                        , Run DiskU [("/", "root: <used>(<size>)")] ["-L", "20", "-H", "50", "-m", "1", "-p", "3"] 20
                        , Run Com "uname" ["-s","-r"] "" 36000
                        , Run Date "%a %b %_d %Y %H:%M:%S" "date" 10
                        , Run StdinReader
                        ]
        , sepChar = "%"
        , alignSep = "}{"
        , template = "%StdinReader% | %cpu% | %memory%, %swap% | %disku% | %battery% }{<fc=#ee9a00>%date%</fc> | %uname% "
        , lowerOnStart = True
      }
  '';
}
