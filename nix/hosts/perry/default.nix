# perry: desktop PC with an Nvidia card and two monitors, Hyprland.
{ pkgs, unstable, username, ... }:
{
  imports = [
    # Results of the hardware scan (`nixos-generate-config --show-hardware-config`).
    ./hardware-configuration.nix
    ../../common.nix
    ../../modules/hardware/zsa-keyboard.nix
    ../../modules/hardware/nvidia.nix
    ../../modules/desktop/hyprland.nix
  ];

  # The machine's name is also its attribute in ../../system.nix.
  networking.hostName = "perry";

  # Monitors (see modules/hardware/monitors.nix).
  dotfiles.monitors = {
    main = "DP-4";
    left = "DP-2";
  };

  # German formats for dates, numbers, units etc.; the language stays English.
  i18n.extraLocaleSettings = {
    LC_ADDRESS = "de_DE.UTF-8";
    LC_IDENTIFICATION = "de_DE.UTF-8";
    LC_MEASUREMENT = "de_DE.UTF-8";
    LC_MONETARY = "de_DE.UTF-8";
    LC_NAME = "de_DE.UTF-8";
    LC_NUMERIC = "de_DE.UTF-8";
    LC_PAPER = "de_DE.UTF-8";
    LC_TELEPHONE = "de_DE.UTF-8";
    LC_TIME = "de_DE.UTF-8";
  };

  # Secure Boot via lanzaboote (pinned with lon in ../../lon.lock, frozen).
  # Disabled for now: in the Windows dual boot, both systems reported Secure
  # Boot as active, but some games on Windows still crashed.
  # To re-enable: import lanzaboote's module here,
  #   (import (import ../../lon.nix).lanzaboote { inherit pkgs; }).nixosModules.lanzaboote
  # (add `pkgs` and `lib` to the arguments of this file), uncomment the block
  # below, add sbctl to environment.systemPackages, and set
  #   boot.loader.systemd-boot.enable = lib.mkForce false;
  # since lanzaboote replaces the systemd-boot module.
  # boot.lanzaboote = {
  #   enable = true;
  #   pkiBundle = "/var/lib/sbctl"; # path to where we generated our keys
  # };

  # Releases of the first install of NixOS and of home-manager on this
  # machine. Never change them, not even on upgrades (see
  # `man configuration.nix`).
  system.stateVersion = "25.11";
  home-manager.users.${username}.home.stateVersion = "25.11";

  users.users.${username}.packages = with pkgs; [
    unstable.opencode-desktop
    thunderbird
  ];
}
