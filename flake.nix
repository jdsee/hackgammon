{
  description = "An OCaml development environment for Hackgammon";

  inputs.nixpkgs.url = "https://flakehub.com/f/NixOS/nixpkgs/0.1.*.tar.gz";

  outputs = { self, nixpkgs }:
    let
      supportedSystems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forEachSupportedSystem = f: nixpkgs.lib.genAttrs supportedSystems (system: f {
        pkgs = import nixpkgs { inherit system; };
      });
    in
    {
      devShells = forEachSupportedSystem ({ pkgs }: {
        default = pkgs.mkShell {
          packages = with pkgs; [
            ocaml
            ocamlformat
            opam
          ] ++
          (with pkgs.ocamlPackages; [
            dune_3
            ocaml-lsp
            odoc
          ]);

          # OPAMROOT = "${self}/.opam";
          shellHook = ''
            # mkdir -p "$OPAMROOT"

            # if [ ! -f "~/.opam" ]; then
            #   opam init --bare
            # fi
            #
            # if [ ! -d "_opam" ]; then
            #   opam switch create . ocaml-base-compiler.$(ocamlc -version)
            # fi

            eval $(opam env)
          '';
        };
      });
    };
}
