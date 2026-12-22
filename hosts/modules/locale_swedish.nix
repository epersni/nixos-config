{ ... }:

{
  time.timeZone = "Europe/Stockholm";

  services.xserver.xkb = {
    layout = "se";
    variant = "";
    options = "caps:none";
  };
  console.keyMap = "sv-latin1";
}
