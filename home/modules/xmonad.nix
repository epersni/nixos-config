{ config, lib, pkgs, ... }:

let
  cfg = config.programs.xmonadConfig;
in

{
  options.programs.xmonadConfig = {
    xmonad = lib.mkOption {
      type = lib.types.lines;
      default = ''
        import XMonad
        import XMonad.Util.Run (spawnPipe)
        import XMonad.Hooks.ManageDocks
        import XMonad.Hooks.DynamicLog
        import System.IO (hPutStrLn)

        main = do
          xmproc <- spawnPipe "${pkgs.xmobar}/bin/xmobar"
          xmonad defaultConfig
            { manageHook = manageDocks <+> manageHook defaultConfig
            , terminal = "alacritty"
            , layoutHook = avoidStruts $ layoutHook defaultConfig
            , handleEventHook = handleEventHook defaultConfig <+> docksEventHook
            , logHook = dynamicLogWithPP xmobarPP
                { ppOutput = hPutStrLn xmproc
                , ppTitle = xmobarColor "green" "" . shorten 50
                }
            , modMask = mod4Mask
            }
      '';
      description = "XMonad configuration source.";
    };

    xmobar = lib.mkOption {
      type = lib.types.lines;
      default = "";
      description = "Xmobar configuration source.";
    };
  };

  config = {
    fonts.fontconfig.enable = true;
    home.packages = [ pkgs.dejavu_fonts ];

    xsession.enable = true;
    xsession.windowManager.xmonad = {
      enable = true;
      extraPackages = hpkgs: [ hpkgs.xmonad-contrib ];
      config = pkgs.writeText "xmonad.hs" cfg.xmonad;
    };

    programs.xmobar = {
      enable = true;
      extraConfig = cfg.xmobar;
    };
  };
}
