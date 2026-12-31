{
  description = "A flake for coalton";
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    cl-nix-lite = {
      # XXX: Wait for #108 in cl-nix-lite.
      url = "github:judah-sotomayor/cl-nix-lite/feat-better-overrides";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
        flake-parts.follows = "flake-parts";
      };
    };
  };
  outputs =
    inputs@{ flake-parts, nixpkgs, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = with inputs; [
        treefmt-nix.flakeModule
        flake-parts.flakeModules.easyOverlay
        cl-nix-lite.flakeModule
      ];
      systems = nixpkgs.lib.platforms.all;
      perSystem =
        {
          config,
          pkgs,
          system,
          ...
        }:
        let

          # Lisp must either be a lisp known to cl-nix-lite (SBCL, ECL, CLISP, Clasp, ABCL)
          # or a function that takes a lisp script and runs it.
          coaltonFor =
            lpl: with lpl; rec {
              coalton = lispDerivation (self: {
                version = (builtins.replaceStrings [ ''"'' ] [ "" ] (builtins.readFile ./VERSION.txt));
                src = pkgs.lib.cleanSource ./.;
                lispSystem = "coalton";
                lispDependencies = [
                  alexandria
                  computable-reals
                  concrete-syntax-tree
                  eclector
                  eclector-concrete-syntax-tree
                  float-features
                  named-readtables
                  trivial-garbage
                  trivial-gray-streams
                ]
                ++ pkgs.lib.optionals (self.doCheck or false) [ coalton-doc ];

                # XXX: Add any necessary libraries here
                nativeBuildInputs = [ ];
              });

              coalton-doc = coalton.overrideAttrs {
                lispSystems = [ "coalton/doc" ];
                lispDependencies = [
                  coalton
                  html-entities
                  yason
                  spinneret
                ];
              };

              coalton-testing = coalton.overrideAttrs {
                lispSystems = [ "coalton/testing" ];
                lispDependencies = [
                  coalton
                  fiasco
                ];
              };

              coalton-examples = coalton.overrideAttrs {
                lispSystems = [
                  "fractal"
                  "parallel-numerics"
                  "quil-coalton"
                  "raytrace"
                  "small-coalton-programs"
                  "thih-coalton"
                ];
                lispDependencies = [
                  config.packages.coalton
                  fiasco
                ];
                nativeBuildInputs = [ pkgs.SDL ];
              };
            };
          suffixed =
            suffix: set:
            builtins.listToAttrs (
              map (n: {
                name = "${n}-${suffix}";
                value = set.${n};
              }) (builtins.attrNames set)
            );
        in
        with pkgs.lispPackagesLite;
        {
          cl-nix-lite.enable = true;
          cl-nix-lite.setPkgs = true;
          treefmt.programs.nixfmt.enable = true;
          treefmt.programs.nixfmt.strict = true;

          overlayAttrs = {
            inherit (config.packages)
              coalton-sbcl
              coalton-doc-sbcl
              coalton-testing-sbcl
              coalton-examples-sbcl
              coaltonn-ccl
              coalton-doc-ccl
              coalton-testing-ccl
              coalton-examples-ccl
              coaltonFor
              ;
          };

          packages = suffixed "sbcl" (coaltonFor (pkgs.lispPackagesLiteFor pkgs.sbcl)) // suffixed "ccl" (coaltonFor (pkgs.lispPackagesLiteFor pkgs.ccl));
        };
    };
}
