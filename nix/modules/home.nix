{ username, ... }:
{
  # Home-manager manages the config of programs that are only used with a
  # desktop on NixOS (and are therefore not part of the portable dotfiles).
  # Each program has its own file in ./home/; the desktop module lists the
  # ones it uses (e.g. ./desktop/hyprland.nix). Colors and fonts of these
  # programs come from stylix, see style.nix. What is managed and why is
  # documented in docs/STYLE.md.
  # The home-manager NixOS module itself is imported in common.nix.
  home-manager = {
    useGlobalPkgs = true; # use the system nixpkgs (and its overlays)
    useUserPackages = true;
    # If a file that home-manager wants to manage already exists, it is moved
    # to <name>.hm-backup instead of aborting the rebuild.
    backupFileExtension = "hm-backup";
    # home.stateVersion, the release of the first home-manager setup, is set
    # per machine (hosts/<name>), like system.stateVersion.
    users.${username} = { };
  };
}
