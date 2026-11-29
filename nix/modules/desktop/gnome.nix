{ pkgs, ... }:
{
  # The Gnome desktop, plain as it comes, with its login screen (GDM). A
  # machine imports exactly one desktop module (switching needs a reboot).
  # Gnome runs on Wayland; it has no X11 session anymore.
  services.xserver.enable = true;
  services.displayManager.gdm.enable = true;
  services.desktopManager.gnome.enable = true;

  # "Open in terminal" in Nautilus, Gnome's file manager, opens kitty.
  programs.nautilus-open-any-terminal = {
    enable = true;
    terminal = "kitty";
  };

  # The Emacs daemon, for emacsclient. Hyprland starts it in its autostart
  # (hyprland.lua); Gnome has no such place in the dotfiles, so systemd
  # starts it.
  services.emacs = {
    enable = true;
    package = pkgs.emacs;
  };

  environment.systemPackages = with pkgs; [
    gnome-tweaks # settings that Gnome's own settings app does not show
  ];
}
