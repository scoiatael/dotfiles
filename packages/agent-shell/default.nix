# @ts: Pkgs
{ writers, babashka, lib }:

(writers.writeBabashkaBin "agent-shell" { } (builtins.readFile ./main.clj)).overrideAttrs (old: {
  # makeBinWriter's buildCommand does not eval $checkPhase, so append the
  # links and the test run to the build itself.
  buildCommand = old.buildCommand + ''
    mkdir -p $out/libexec/agent-shell
    for util in $($out/bin/agent-shell --list-utils); do
      ln -s ../../bin/agent-shell $out/libexec/agent-shell/$util
    done
    MAIN=${./main.clj} BIN="$out/bin/agent-shell" ${lib.getExe babashka} ${./test.clj}
  '';
})
