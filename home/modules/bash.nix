{ pkgs, ... }:

{
  programs.bash.enable = true;
  programs.bash.shellAliases = {
    ll = "ls -alh --color --group-directories-first";
    ncopy = "xclip -selection clipboard";
    npaste = "xclip -selection clipboard -o";
    prettyjson = "python -m json.tool";
  };
  home.packages = [ pkgs.xclip ];
  programs.bash.historyControl = [ "ignoredups" "erasedups" ];
  programs.bash.sessionVariables = { MANWIDTH = 80; };
  programs.bash.initExtra = ''
    PS1='\u@\h:\w\$ '
  '';
}
