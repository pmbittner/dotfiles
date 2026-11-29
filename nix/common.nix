{ config, pkgs, ... }:
let
  # The configuration shared by all machines. Each machine has its own
  # directory in ./hosts/ with its name, hardware, desktop and everything
  # else that differs; it imports this file. ./system.nix lists the machines.
  #
  # lon pins all sources (./lon.nix, ./lon.lock): nixpkgs, nixpkgs-unstable,
  # home-manager, stylix, nixos-hardware, lanzaboote (Secure Boot, disabled
  # for now, see hosts/perry) and waybar-pokemon (used in modules/home).
  # Update the pins with `pb-nixos-update-pins`.
  # The system itself is built from the pinned nixpkgs through the entry
  # point ./system.nix.
  # Modules of pinned sources are imported directly where they are used
  # (here, in a host or in a desktop module). They cannot be passed to other
  # modules via _module.args, since imports must not depend on module
  # arguments.
  sources = import ./lon.nix;

  # The one user of every machine. Passed to all modules as `username`.
  username = "paul";

  unstable = import sources.nixpkgs-unstable {
    config = config.nixpkgs.config;
  };
in
{
  _module.args = {
    inherit unstable username;
  };
  imports =
    [ # Pinned with lon (see above)
      "${sources.home-manager}/nixos" # used in modules/home.nix

      ./modules/hardware/keyboard.nix
      ./modules/files.nix
      ./modules/network.nix
      ./modules/bluetooth.nix
      ./modules/sound.nix
      ./modules/home.nix

      # The desktop is chosen by each machine (hosts/<name>): exactly one of
      # ./modules/desktop/.
    ];

  # Bootloader.
  boot.loader.systemd-boot.enable = true;
  # Show at most this many generations in the boot menu (the newest ones). Older
  # ones are removed from the menu with the next rebuild, but stay in the system
  # profile until pb-nixos-delete-outdated-generations deletes them.
  boot.loader.systemd-boot.configurationLimit = 5;
  boot.loader.efi.canTouchEfiVariables = true;

  # nixpkgs comes from lon (see the top of this file), not from channels.
  # <nixpkgs> and <nixpkgs-unstable> (e.g. in nix-shell) point to the pins,
  # so nix-shell uses the same packages as the system.
  nix.channel.enable = false;
  nix.nixPath = [
    "nixpkgs=${sources.nixpkgs}"
    "nixpkgs-unstable=${sources.nixpkgs-unstable}"
  ];
  # nixos-rebuild looks for /etc/nixos/system.nix when no file is given. It
  # forwards to this machine's system in ./system.nix in the home directory
  # (a string, not a Nix path, so it always reads the current file instead of
  # a copy in the store). A machine's attribute in system.nix is its host
  # name, so after the first build, every rebuild picks the right machine.
  environment.etc."nixos/system.nix".text = ''
    (import ${config.users.users.${username}.home}/nix/system.nix).${config.networking.hostName}
  '';
  # Warn if the system was built from another nixpkgs than the pinned one,
  # e.g. by calling nixos-rebuild with another entry point than system.nix.
  warnings =
    if toString pkgs.path != toString sources.nixpkgs then
      [ "nixpkgs is not the version pinned in nix/lon.lock. Rebuild with pb-nixos-rebuild-switch." ]
    else
      [ ];

  # Set your time zone.
  time.timeZone = "Europe/Berlin";

  # Select internationalisation properties.
  # Formats of dates, numbers etc. are set per machine
  # (i18n.extraLocaleSettings in hosts/<name>).
  i18n.defaultLocale = "en_US.UTF-8";

  # Keyboard layout. This is shared by all desktops and by the console
  # (via console.useXkbConfig), so it lives here and not in a desktop module.
  # Setting it does not enable X11.
  services.xserver.xkb = {
    layout = "de";
    variant = "";
    options = "caps:escape";
  };

  # Configure console keymap
  console.useXkbConfig = true;

  programs.firefox.enable = true;

  # zsh as login shell. oh-my-zsh in ~/.zshrc runs compinit itself,
  # so skip the global one to avoid running it twice.
  programs.zsh = {
    enable = true;
    enableGlobalCompInit = false;
  };

  # direnv with nix-direnv (enabled by default) and shell hooks
  programs.direnv.enable = true;

  # Allow unfree packages
  nixpkgs.config.allowUnfree = true;

  # The user account, the same on every machine. Programs that only one
  # machine needs are added in hosts/<name>.
  users.users.${username} = {
    isNormalUser = true;
    description = "Paul Bittner";
    extraGroups = [ "networkmanager" "wheel" ];
    shell = pkgs.zsh;
    packages = with pkgs; [
      lm_sensors # for checking CPU temp
      kitty
      ranger

      vlc

      # keyboard
      keymapp

      # Emacs
      emacs
      ripgrep
      fd
      clang
      emacs-lsp-booster
      (aspellWithDicts
        (dicts: with dicts; [ de en en-computers en-science ]))

      # Lean: elan installs the Lean version (lean, lake) that a project's
      # lean-toolchain file asks for, on first use. See LEAN in the Doom config.
      elan

      shellcheck
      nixfmt

      # fun
      (pkgs.callPackage ./packages/pokemon-colorscripts.nix {})
    ];
  };

  environment.systemPackages = with pkgs; [
    # Absolute Basics
    vim
    wget
    git
    git-lfs
    gnupg
    gnumake
    lon # pins sources outside of nixpkgs, see pb-nixos-update-pins
    usbutils
    jmtpfs

    # Basics
    # fzf
    skim

    nixd # Nix LSP
    # nil # another Nix LSP
  ];

  # System fonts. Icons in waybar and elsewhere come from the Nerd Font.
  fonts.packages = with pkgs; [
    nerd-fonts.jetbrains-mono
    nerd-fonts.symbols-only
    dejavu_fonts
    symbola # fallback font for emacs
  ];

  # Settings store of GTK apps. Needed by the stylix GTK target (see
  # docs/STYLE.md), do not remove.
  programs.dconf.enable = true;

  # system.stateVersion is the release of a machine's first install, so it
  # is set per machine (hosts/<name>).
}
