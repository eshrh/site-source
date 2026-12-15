{
  description = "Hakyll site generator and publishing commands";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forEachSystem = nixpkgs.lib.genAttrs systems;
      packages = forEachSystem (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          source = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./site.cabal ./site.hs ];
          };
          site = pkgs.haskellPackages.callCabal2nix "site" source { };
          meiseki = pkgs.callPackage ./nix/iosevka-meiseki.nix { };
          publish = pkgs.writeShellApplication {
            name = "publish-site";
            runtimeInputs = [ pkgs.git site ];
            text = builtins.readFile ./nix/publish.sh;
          };
        in
        {
          inherit site meiseki publish;
          default = site;
        });
    in
    {
      inherit packages;
      apps = forEachSystem (system: {
        site = {
          type = "app";
          program = "${packages.${system}.site}/bin/site";
        };
        publish = {
          type = "app";
          program = "${packages.${system}.publish}/bin/publish-site";
        };
      });
    };
}
