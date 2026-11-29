{ config, lib, pkgs, ... }:
let
  cfg = config.my-settings.scala;
  my-metals = pkgs.stdenv.mkDerivation (finalAttrs: {
    # copied from https://github.com/NixOS/nixpkgs/issues/485281
    name = "metals";
    version = "1.6.9";

    deps = pkgs.stdenv.mkDerivation {
      name = "metals-deps";
      version = finalAttrs.version;
      buildCommand = ''
        export COURSIER_CACHE=$(pwd)
        mkdir -p $out/bin
        ${pkgs.coursier}/bin/cs bootstrap org.scalameta:metals_2.13:${finalAttrs.version} \
          -r bintray:scalacenter/releases \
          -r sonatype:snapshots \
          --repository "https://central.sonatype.com/repository/maven-snapshots" \
          --standalone \
          -o $out/bin/metals-launcher
      '';
      outputHashMode = "recursive";
      outputHashAlgo = "sha256";
      outputHash = "sha256-fGrQrqRr4hZClI6aYJopCrp1umK+MMTdRrPzT1sLdTo=";
    };

    nativeBuildInputs = [ pkgs.makeWrapper ];
    buildInputs = [ finalAttrs.deps ];
    dontUnpack = true;
    extraJavaOpts = 
      "-XX:+UseG1GC" +
      "-XX:+UseStringDeduplication" +
      "-Xss4m" +
      "-Xms100m";

    installPhase = ''
      mkdir -p $out/bin

      makeWrapper ${finalAttrs.deps}/bin/metals-launcher $out/bin/metals \
        --set JAVA_HOME ${pkgs.jre} --add-flags ${finalAttrs.extraJavaOpts}
    '';
  });
  my-sbt = pkgs.sbt.overrideAttrs (prev : rec {
    version = "2.0.11";
    src = prev.src.overrideAttrs (_: {
      url = "https://github.com/sbt/sbt/releases/download/v${version}/sbt-${version}.tgz";
      hash = "sha256-2ECaJE6Xw4OfJ8T0NfSUIRlsEmpFDTD0z1NSLTnjw3k=";
    });
  });
  nixpkgs2411 = import (builtins.fetchGit {
    url = "https://github.com/NixOS/nixpkgs/";
    ref = "refs/tags/24.11";
    rev = "8b27c1239e5c421a2bbc2c65d52e4a6fbf2ff296";
    shallow = true;
  }) {};
  sn-bindgen = pkgs.stdenv.mkDerivation {
    name = "sn-bindgen";
    version = "0.4.5";
    src = pkgs.fetchurl {
      url = "https://github.com/indoorvivants/sn-bindgen/releases/download/v0.4.5/sn-bindgen-x86_64-pc-linux";
      sha256 = "sha256-oCWK1V95/Mx5PF5cA0RU4WZXT+ilCcaagmpJNJEMTjU=";
    };

    dontUnpack = true;

    buildInputs = [
      nixpkgs2411.llvmPackages_17.libclang
    ];

    nativeBuildInpust = [
    ];

    installPhase = ''
          install -D -m 0755 $src $out/bin/sn-bindgen
          patchelf --set-interpreter $(cat $NIX_CC/nix-support/dynamic-linker) $out/bin/sn-bindgen
          patchelf --replace-needed libclang-17.so.17 libclang.so.17 $out/bin/sn-bindgen
          patchelf --set-rpath ${pkgs.lib.makeLibraryPath [nixpkgs2411.llvmPackages_17.libclang]} $out/bin/sn-bindgen
    '';
  };
in
{
  options.my-settings.scala = {
    disable = lib.mkOption {
      default = false;
      type = lib.types.bool;
    };
  };

  config = lib.mkIf (!cfg.disable) {
    home.packages = with pkgs; [
      my-sbt
      graalvmPackages.graalvm-ce-musl
      (pkgs.writeShellScriptBin "metals"
        ''exec ${pkgs.emacs-lsp-booster}/bin/emacs-lsp-booster --disable-bytecode -- ${my-metals}/bin/metals "$@"'')
      scala-cli
      sn-bindgen
    ];
  };
}
