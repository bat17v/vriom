{
    description = "Vriom text editor";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    };

    outputs = { self, nixpkgs } :
        let
            forAllSystems = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
        in
        {
            devShells = forAllSystems (system:
                let
                    pkgs = nixpkgs.legacyPackages.${system};
                    ocamlPackages = pkgs.ocamlPackages;
                in
                {
                    default = pkgs.mkShell {
                        packages = with pkgs; [
                            pkg-config
                            ocaml
                            SDL2
                            SDL2_ttf
                        ] ++ (with ocamlPackages; [
                            dune_3
                            utop
                            findlib
                            ocaml-lsp
                            ocamlformat
                            tsdl
                            tsdl-ttf
                            uutf
                            uuseg
                        ]);
                    };
                });
        };
}
