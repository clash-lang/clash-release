{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    qlog.url = "github:QBayLogic/qlog";
    qlog.inputs.nixpkgs.follows = "nixpkgs";
    qlog.inputs.flake-utils.follows = "flake-utils";
  };

  outputs = { nixpkgs, flake-utils, qlog, ... }:
    flake-utils.lib.eachSystem [ "aarch64-darwin" "aarch64-linux" "x86_64-linux" ] (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hs = pkgs.haskellPackages;
        tools = with pkgs; [ cabal-install git curl gnutar gzip coreutils qlog.packages.${system}.default ];
        release = hs.callCabal2nix "clash-release" ./. { };
      in {
        packages.default = pkgs.runCommand "clash-release" {
          nativeBuildInputs = [ pkgs.makeWrapper ];
        } ''
          makeWrapper ${release}/bin/clash-release "$out/bin/clash-release" \
            --prefix PATH : "${pkgs.lib.makeBinPath tools}"
        '';
        devShells.default = hs.shellFor {
          packages = _: [ release ];
          nativeBuildInputs = tools ++ [ pkgs.actionlint pkgs.shellcheck ];
        };
      });
}
