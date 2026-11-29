# gucky: Dell XPS 13 7390 laptop, Gnome.
{ pkgs, unstable, username, ... }:
let
  sources = import ../../lon.nix;
in
{
  imports = [
    # Results of the hardware scan (`nixos-generate-config --show-hardware-config`).
    ./hardware-configuration.nix
    # Settings for this laptop model: CPU, power, SSD, sleep, firmware updates.
    "${sources.nixos-hardware}/dell/xps/13-7390"
    ../../common.nix
    ../../modules/desktop/gnome.nix
  ];

  # The machine's name is also its attribute in ../../system.nix.
  networking.hostName = "gucky";

  # Printing (CUPS).
  services.printing.enable = true;

  # Programs only needed on this machine, in addition to the shared ones in
  # common.nix.
  users.users.${username}.packages = with pkgs; [
    # Documents and office
    pdftk
    imagemagick
    ghostscript
    texliveFull
    pandoc
    graphviz
    libreoffice
    inkscape
    kdePackages.kolourpaint

    # Communication and media
    thunderbird
    telegram-desktop
    spotify
    unstable.signal-desktop
    unstable.zoom-us

    # Tools
    powertop
    ccrypt
    fzf
    sqlite # for org-roam
    coreutils # basic GNU utilities, for Doom Emacs

    # Programming: Java (with its language server), Agda, Python
    jdk25
    jdt-language-server
    maven
    (agda.withPackages [ agdaPackages.standard-library ])
    python3
    python3Packages.bibtexparser
    python3Packages.pygments # pygmentize for LaTeX minted
    python3Packages.grip # markdown preview in Doom Emacs

    # VS Code
    (vscode-with-extensions.override {
      vscodeExtensions = with vscode-extensions; [ ms-python.python ];
    })
  ];

  fonts.packages = with pkgs; [
    emacs-all-the-icons-fonts
  ];

  environment.sessionVariables = {
    EDITOR = "emacsclient -c -a 'emacs'";
    # Better font rendering in Java programs, see https://nixos.wiki/wiki/Java
    _JAVA_OPTIONS = "-Dawt.useSystemAAFontSettings=lc";
    # For Emacs' Java language server (eglot).
    JDTLS_PATH = "${pkgs.jdt-language-server}/share/java";
  };

  # Releases of the first install of NixOS and of home-manager on this
  # machine. Never change them, not even on upgrades (see
  # `man configuration.nix`).
  system.stateVersion = "24.11";
  home-manager.users.${username}.home.stateVersion = "26.05";
}
