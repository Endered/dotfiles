{ pkgs ? import <nixpkgs> {}}:
let
  puresrc = pkgs.nix-gitignore.gitignoreSource [] ./.;
  develop = import ./develop.nix { pkgs = pkgs; };
  buildInputs = develop.buildInputs ++ [
    pkgs.which
    pkgs.sbt
    pkgs.clang
  ];
  build-cache = pkgs.stdenv.mkDerivation {
    name = "scala-tools-cache";
    src = puresrc;

    buildInputs = buildInputs;

    buildPhase = ''
      sbt -Dsbt.coursier.home=./sbtcache updateFull
    '';

    installPhase = ''
      mkdir -p $out
      cp -r ./sbtcache $out
    '';

    outputHash = "sha256-KYwOxYGVvbBQrdhFIphJzytw0IKV66LSXPtuVRfT/+c=";
    outputHashMode = "recursive";
    outputHashAlgo = "sha256";
  };
  scala-tools = pkgs.stdenv.mkDerivation {
    name = "scala-tools";
    src = puresrc;

    buildInputs = buildInputs;

    buildPhase = ''
    cp -r ${build-cache}/sbtcache ./sbtcache
    sbt -Dsbt.coursier.home=./sbtcache -mem 4096 nativeLinkReleaseFull
    '';

    installPhase = ''
      install -D -m 0755 target/out/native0.5/scala-3.8.3/root/root-release-full $out/bin/scala-tools
    '';
  };
in
pkgs.runCommand "wrapped-scala-tools" {} ''
        mkdir -p $out/bin
        ln -s ${scala-tools}/bin/scala-tools $out/bin/my-cpu-measure-tool
        ln -s ${scala-tools}/bin/scala-tools $out/bin/sound-changer
        ln -s ${scala-tools}/bin/scala-tools $out/bin/bluetooth-battery-watcher
      ''
