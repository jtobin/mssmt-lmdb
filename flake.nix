{
  description = "An LMDB-backed Merkle-Sum Sparse Merkle Tree.";

  inputs = {
    mssmt = {
      type = "git";
      url  = "git://git.jtobin.io/mssmt.git";
      ref  = "master";
      inputs.ppad-base16.follows = "ppad-base16";
      inputs.ppad-sha256.follows = "ppad-sha256";
      inputs.ppad-nixpkgs.follows = "ppad-nixpkgs";
    };
    ppad-lmdb = {
      type = "git";
      url  = "git://git.ppad.tech/lmdb.git";
      ref  = "master";
      inputs.ppad-nixpkgs.follows = "ppad-nixpkgs";
    };
    ppad-base16 = {
      type = "git";
      url  = "git://git.ppad.tech/base16.git";
      ref  = "master";
      inputs.ppad-nixpkgs.follows = "ppad-nixpkgs";
    };
    ppad-sha256 = {
      type = "git";
      url  = "git://git.ppad.tech/sha256.git";
      ref  = "master";
      inputs.ppad-base16.follows = "ppad-base16";
      inputs.ppad-nixpkgs.follows = "ppad-nixpkgs";
    };
    ppad-nixpkgs = {
      type = "git";
      url  = "git://git.ppad.tech/nixpkgs.git";
      ref  = "master";
    };
    flake-utils.follows = "ppad-nixpkgs/flake-utils";
    nixpkgs.follows = "ppad-nixpkgs/nixpkgs";
  };

  outputs = { self, nixpkgs, flake-utils, ppad-nixpkgs
            , mssmt, ppad-lmdb, ppad-base16, ppad-sha256
            }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        lib = "mssmt-lmdb";

        pkgs  = import nixpkgs { inherit system; };
        hlib  = pkgs.haskell.lib;
        llvm  = pkgs.llvmPackages_19.llvm;
        clang = pkgs.llvmPackages_19.clang;

        with-llvm = p:
          hlib.addBuildTools (hlib.enableCabalFlag p "llvm") [ llvm clang ];

        hpkgs = pkgs.haskell.packages.ghc910.extend (new: old: {
          ppad-base16 = with-llvm ppad-base16.packages.${system}.default;
          ppad-sha256 = with-llvm ppad-sha256.packages.${system}.default;
          ppad-lmdb   = with-llvm ppad-lmdb.packages.${system}.default;
          mssmt       = with-llvm mssmt.packages.${system}.default;
          ${lib} = new.callCabal2nix lib ./. {
            mssmt     = new.mssmt;
            ppad-lmdb = new.ppad-lmdb;
          };
        });

        cc    = pkgs.stdenv.cc;
        ghc   = hpkgs.ghc;
        cabal = hpkgs.cabal-install;
      in
        {
          packages.default = hpkgs.${lib};

          devShells.default = hpkgs.shellFor {
            packages = p: [
              (hlib.doBenchmark p.${lib})
            ];

            buildInputs = [
              cabal
              cc
              llvm
              clang
            ];

            doBenchmark = true;

            shellHook = ''
              PS1="[${lib}] \w$ "
              echo "entering ${system} shell, using"
              echo "cc:    $(${cc}/bin/cc --version | head -1)"
              echo "ghc:   $(${ghc}/bin/ghc --version)"
              echo "cabal: $(${cabal}/bin/cabal --version | head -1)"
              echo "llc:   $(${llvm}/bin/llc --version | head -2 | tail -1)"
            '';
          };
        }
      );
}
