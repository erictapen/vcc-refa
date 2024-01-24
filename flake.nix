{
  description = "Visualizing Cultural Collections - Restaging Fashion";

  inputs = {
    nixpkgs.url = "github:NixOS/Nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachSystem
      [ "x86_64-linux" "aarch64-linux" ]
      (system:
        let pkgs = nixpkgs.legacyPackages.${system}; in

        {

          defaultPackage.x86_64-linux = self.packages.x86_64-linux.webapp;

          packages = {
            default = self.packages.${system}.webapp;
            webapp = import ./default.nix {
              inherit nixpkgs;
              config = { inherit system; };
              revision = self.rev or "dirty";
            };
          };

          devShells.default = pkgs.mkShell {
            buildInputs = with pkgs; with elmPackages; [
              elm
              elm-format
              elm-test
              elm-json
              elm2nix
              elm-review
              (python3.withPackages (ps: with ps; [
                pandas
              ]))
              (inkscape-with-extensions.override {
                inkscapeExtensions = with inkscape-extensions; [
                  applytransforms
                ];
              })
              (import ./nginx.nix pkgs)
            ];
          };

        });
}
