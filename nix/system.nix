# Entry point for nixos-rebuild (NixOS 26.05 and later).
#
# One system per machine, each built from the nixpkgs pinned with lon
# (./lon.lock) instead of a channel or <nixpkgs>. A machine's attribute is its
# host name; its configuration is ./hosts/<name>.
#
# The first build of a machine names it explicitly:
#   sudo nixos-rebuild switch --file ~/nix/system.nix --attr <name>
# After that, the machine's /etc/nixos/system.nix (written by common.nix)
# selects its own attribute, so a plain `sudo nixos-rebuild switch` works,
# and pb-nixos-rebuild-switch passes `--attr $(hostname)`.
let
  sources = import ./lon.nix;
  machine = name: import "${sources.nixpkgs}/nixos" { configuration = ./hosts/${name}; };
in
{
  perry = machine "perry";
  gucky = machine "gucky";
}
