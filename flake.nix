{
  description = "Clam: a successor to C23 with an OCaml-style module system";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    # cmt2scip reads only what the OCaml it was built with compiled, so both use our nixpkgs.
    git-nit.url = "github:andyyu-io/git-nit";
    git-nit.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      git-nit,
    }:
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
        # nixpkgs does not have it.
        bechamel = pkgs.ocamlPackages.buildDunePackage rec {
          pname = "bechamel";
          version = "0.5.0";
          src = pkgs.fetchurl {
            url = "https://github.com/mirage/bechamel/releases/download/v${version}/bechamel-${version}.tbz";
            hash = "sha256-L5qlRDlfpi6gZzUngpiL+U2XcWLU0+5uMh5JopxeyGg=";
          };
          propagatedBuildInputs = [ pkgs.ocamlPackages.fmt ];
        };

        default = pkgs.ocamlPackages.buildDunePackage {
          pname = "clam";
          version = "0.1.0";
          src = ./.;
          buildInputs = [
            pkgs.ocamlPackages.ppx_expect
            pkgs.ocamlPackages.cmdliner
            pkgs.ocamlPackages.grace
            pkgs.ocamlPackages.zarith
            pkgs.ocamlPackages.trace
            pkgs.ocamlPackages.trace-tef
            pkgs.ocamlPackages.otoml
            pkgs.ocamlPackages.linol
            pkgs.ocamlPackages.dune-glob
            pkgs.ocamlPackages.eio_main
            pkgs.ocamlPackages.ctypes
            pkgs.ocamlPackages.ctypes-foreign
            pkgs.ocamlPackages.pbrt
            pkgs.llvmPackages.libclang
          ];
          checkInputs = [ self.packages.${pkgs.stdenv.hostPlatform.system}.bechamel ];
          # It makes the encoding of SCIP from lib/scip_proto/scip_proto.proto.
          nativeBuildInputs = [ pkgs.ocamlPackages.ocaml-protoc ];
          nativeCheckInputs = [
            # `clam` compiles its C with it. This is nix's wrapper, which knows where
            # libc is, for the LLVM of `libclang` above.
            pkgs.llvmPackages.clang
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
            pkgs.tree-sitter
            # CI links the programs of the tests with it, as it is faster.
            pkgs.llvmPackages.lld
            (pkgs.ocamlPackages.buildDunePackage {
              pname = "ocaml-index";
              inherit (pkgs.ocamlPackages.merlin) version src;
              buildInputs = [ pkgs.ocamlPackages.merlin-lib ];
            })
            git-nit.packages.${pkgs.stdenv.hostPlatform.system}.cmt2scip
          ];
        };
      });
    };
}
