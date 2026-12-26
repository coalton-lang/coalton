# Getting started
There are innumerable ways to use nix, so this documentation will try to provide just a few easy ways to get going with Coalton and nix.
It assumes you are familiar with nix, flakes, and common lisp.
See the [nix tutorial](nix-tutorial.md) for more background information. 

## Easy: cl-nix-lite
If you just want to get started with coalton on your nix box, Hraban's [cl-nix-lite](https://github.com/hraban/cl-nix-lite) already packages Coalton.
This is the absolute easiest way to get started managing lisp packages with nix, numerous other packages are already in the ecosystem and pull requests are easy to make if something's missing.
```nix
{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/release-unstable";
    cl-nix-lite = {
      url = "github:hraban/cl-nix-lite";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };
  outputs = inputs:
    let
      system = "x86_64-linux";  # or "aarch64-darwin"
      pkgs = import inputs.nixpkgs {
        inherit system;
        overlays = [
          inputs.cl-nix-lite.overlays.default
        ];
      };
      in {
      packages.${system}.my-package = with pkgs.lispPackagesLite; 
      lispDerivation {
        src = pkgs.lib.cleanSource ./.;
        lispSystem = "dev";
        lispDependencies = [ coalton ];
      };
    };
}
```


## Easy: cl-nix-lite + coalton flake packages
Obviously third-party nix inputs can sometimes lag behind, if you want coalton straight from the source you can add the coalton flake as an input.
The coalton flake provides both `coalton-sbcl` and `coalton-ccl` in its packages output, both of which can integrate directly into cl-nix-lite's `lispDerivation` function.
```nix
{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/release-unstable";
    cl-nix-lite = {
      url = "github:hraban/cl-nix-lite";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    coalton = {
      url = "github:coalton-lang/coalton";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.cl-nix-lite.follows = "cl-nix-lite";
    };
  };
  outputs = inputs:
    let
      system = "x86_64-linux";  # or "aarch64-darwin"
      pkgs = import inputs.nixpkgs {
        inherit system;
        overlays = [
          inputs.cl-nix-lite.overlays.default
        ];
      };
      in {
      packages.${system}.my-package = with pkgs.lispPackagesLite; 
      lispDerivation {
        src = pkgs.lib.cleanSource ./.;
        lispSystem = "dev";
        lispDependencies = [ inputs.coalton.packages.${system}.coalton-sbcl ];
      };
    };
}
```

## Difficult: cl-nix-lite + coalton flake `coaltonFor`
Maybe you want to use a different lisp implementation (miser? 👀)
The coalton flake provides `coaltonFor` as part of its overlay, which takes lispPackagesLite as an input, allowing something like this:
```nix
coalton-pkgs = (pkgs.coaltonFor (pkgs.lispPackagesLiteFor pkgs.sbcl))
```

Note that `lispPackagesLiteFor` allows compiling cl-nix-lite's version of coalton for any lisp, either those packaged in nixpkgs or a custom implementation provided with a function:
```nix
let
    myLisp = file: "${lib.getExe myLisp} --script ${lib.escapeShellArg file}";
in 
(pkgs.lispPackagesLiteFor myLisp)
```

However, this assumes cl-nix-lite has a recent enough coalton to help you.
In future it would be nice to find a better way of integrating external packages into `lispPackagesLiteFor`, perhaps the reader would be interested in taking a stab.

For more help, you can also examine `mine/default.nix` in the main coalton repository to see how things are done internally.
