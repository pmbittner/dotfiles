{ ... }:
{
  # Bluetooth stack (BlueZ). Without this, no adapter shows up at all.
  # The window to pair and connect devices comes with the desktop (blueman in
  # desktop/hyprland.nix, Gnome's settings).
  hardware.bluetooth = {
    enable = true;
    powerOnBoot = true; # adapter is on after boot; toggle it in the desktop
  };
}
