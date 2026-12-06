# @ts: Pkgs
{ writers, babashka, lib }:

(writers.writeBabashkaBin "claude-roam-index" { } (builtins.readFile ./main.clj)).overrideAttrs
  (old: {
    # makeBinWriter's buildCommand does not eval $checkPhase, so append the
    # test run to the build itself.
    buildCommand = old.buildCommand + ''
      HOME="$TMPDIR" MAIN=${./main.clj} ${lib.getExe babashka} ${./test.clj}
    '';
  })
