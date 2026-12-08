{
  description = "Jekyll website template";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
      in
      {
        formatter = pkgs.nixpkgs-fmt;
        devShells.default = pkgs.mkShell {
          buildInputs = [
            pkgs.ruby
            pkgs.jekyll
            pkgs.rubyPackages.jekyll-feed
            pkgs.rubyPackages.jekyll-gist
            pkgs.rubyPackages.jekyll-paginate
            pkgs.rubyPackages.jekyll-sitemap
            pkgs.rubyPackages.jekyll-redirect-from
            pkgs.rubyPackages.jemoji
            pkgs.rubyPackages.minima
          ];
        };

        checks.default = self.packages.${system}.default;

        packages.default = pkgs.stdenv.mkDerivation {
          name = "deltachat-pages";
          src = ./.;
          buildInputs = [
            pkgs.ruby
            pkgs.jekyll
            pkgs.rubyPackages.jekyll-feed
            pkgs.rubyPackages.jekyll-gist
            pkgs.rubyPackages.jekyll-paginate
            pkgs.rubyPackages.jekyll-sitemap
            pkgs.rubyPackages.jekyll-redirect-from
            pkgs.rubyPackages.jemoji
          ];
          buildPhase = ''
            jekyll build
          '';
          installPhase = ''cp -r _site $out'';
        };
      });
}
