{ pkgs, unstable, username, ... }:
let
  sources = import ../../lon.nix;
in
{
  # The Hyprland desktop: the compositor, the programs around it (waybar, rofi,
  # dunst, wlogout, the Pokémon) and the themes (style.nix). A machine imports
  # exactly one desktop module (switching needs a reboot).
  imports = [
    (import sources.stylix).nixosModules.stylix # used in ../style.nix
    ../style.nix
    ../hardware/monitors.nix
  ];

  # The programs whose config home-manager manages (see ../home.nix and
  # docs/STYLE.md); their colors and fonts come from stylix (../style.nix).
  home-manager.users.${username}.imports = [
    ../home/dunst.nix
    ../home/hyprland.nix
    ../home/kitty.nix
    ../home/rofi.nix
    ../home/waybar.nix
    ../home/waybar-pokemon.nix
    ../home/wlogout.nix
  ];

  # File manager. xfconf stores Thunar's settings, tumbler creates the
  # thumbnails of images. (Gnome brings its own file manager.)
  programs.thunar.enable = true;
  programs.xfconf.enable = true;
  services.tumbler.enable = true;

  # Blueman: installs blueman-manager (the GTK window for pairing, trusting,
  # connecting and removing devices) and the D-Bus service it needs.
  # Opened by clicking the bluetooth module in waybar. We do not use the tray
  # applet (blueman-applet), as waybar shows the status itself.
  services.blueman.enable = true;

  # Use Hyprland
  programs.hyprland = {
    enable = true;
    package = unstable.hyprland;
    # Keep the portal in sync with the Hyprland version.
    portalPackage = unstable.xdg-desktop-portal-hyprland;
    xwayland.enable = true;
  };
  # No login screen: greetd starts Hyprland directly as the user on boot.
  services.greetd = {
    enable = true;
    settings = {
      default_session = {
        command = "start-hyprland";
        user = username;
      };
    };
  };
  # XDG takes care of inter-app communication and link opening and so on.
  # programs.hyprland already adds xdg-desktop-portal-hyprland (portalPackage).
  # The GTK portal adds what the Hyprland portal lacks, e.g. file pickers.
  xdg.portal = {
    enable = true;
    extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
  };
  # Some variables necessary to run Hyprland.
  # Note: WLR_NO_HARDWARE_CURSORS is a wlroots variable that Hyprland ignores.
  # Use cursor.no_hardware_cursors in hyprland.lua instead (default: auto,
  # which already disables hardware cursors on nvidia).
  environment.sessionVariables = {
    # Hint electron apps to use wayland
    NIXOS_OZONE_WL = "1";
  };

  environment.systemPackages = with pkgs; [
    #### hyprland
    ## Lua LSP
    lua-language-server
    ## Notifications
    libnotify
    ## Screenshots (bin/screenshot.sh): wayfreeze freezes the screen, slurp
    ## selects a region, grim captures it, swappy shows and edits it.
    grim
    slurp
    swappy
    wayfreeze
    ## Wallpapers: choose exactly one of
    # hyprpaper
    # swaybg
    # wpaperd
    # mpvpaper
    unstable.awww
    ## Thumbnails for the wallpaper menu (bin/wallpaper.sh menu): vipsthumbnail
    vips
  ];
}
