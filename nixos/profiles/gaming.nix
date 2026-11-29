{ config, pkgs, ... }:
{
  environment.systemPackages = with pkgs; [
    (steam.override {
      extraPkgs = pkgs: [ openldap gdk-pixbuf ];
    }).run
    winetricks
  ];

  programs.steam = {
    enable = true;
    # GE-Proton selectable per game (e.g. RBR / RallySimFans as non-Steam game)
    extraCompatPackages = [ pkgs.proton-ge-bin ];
    # Install dotnet48, vcrun etc. into Proton prefixes
    protontricks.enable = true;
  };
}
