{
  description = "Clam: a successor to C23 with an OCaml-style module system";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAllSystems (pkgs: {
        default = pkgs.ocamlPackages.buildDunePackage {
          pname = "clam";
          version = "0.1.0";
          src = ./.;
          buildInputs = [
            pkgs.ocamlPackages.ppx_expect
            pkgs.ocamlPackages.cmdliner
            pkgs.ocamlPackages.grace
            pkgs.ocamlPackages.zarith
            pkgs.ocamlPackages.otoml
            pkgs.ocamlPackages.linol
            pkgs.ocamlPackages.ctypes
            pkgs.ocamlPackages.ctypes-foreign
            pkgs.llvmPackages.libclang
          ];
          nativeCheckInputs = [
            pkgs.ninja
            pkgs.git
          ];
          doCheck = true;
        };
      });

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          inputsFrom = [ self.packages.${pkgs.stdenv.hostPlatform.system}.default ];
          packages = [
            pkgs.ocamlPackages.utop
            pkgs.ocamlformat
            (pkgs.ocamlPackages.buildDunePackage {
              pname = "ocaml-index";
              inherit (pkgs.ocamlPackages.merlin) version src;
              buildInputs = [ pkgs.ocamlPackages.merlin-lib ];
            })
          ];
        };
      });
    };
}
