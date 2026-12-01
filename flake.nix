# Copyright Mark Hayter.
# SPDX-License-Identifier: MIT
{
  description = "Generator for SpinalHDL UsbOhci as configured for lowRISC Mocha";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      forAll = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});
    in {
      # sbt fetches SpinalHDL and Scala from Maven when it runs, so generation happens in this
      # shell (scripts/regen.sh), not in a sandboxed nix build. Versions are pinned in build.sbt
      # and project/build.properties; the output is committed in gen/.
      devShells = forAll (pkgs: {
        default = pkgs.mkShell {
          packages = [ pkgs.jdk21 (pkgs.sbt.override { jre = pkgs.jdk21; }) pkgs.verilator ];
        };
      });
    };
}
