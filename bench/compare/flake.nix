{
  description = "Ephemeral toolchain for the ax cross-framework benchmark harness";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { nixpkgs, ... }:
    let
      forAllSystems = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
    in
    {
      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              # HTTP load generator
              oha
              # Rust (axum) server toolchain
              cargo
              rustc
              # Go (gin) server toolchain
              go
              # TypeScript (hono) runtime + package manager
              bun
              # Healthchecks, port picking, RSS sampling.
              # NB: the ax server is built with the *opam* ocamlfind on PATH
              # (links against opam-installed ax/ax-yojson), so no nix ocaml.
              python3
            ];
          };
        }
      );
    };
}
