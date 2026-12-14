# ghc-debug-stub carrying fixes not yet released upstream. The patches are
# `git format-patch` output against ghc-debug's own repository, where the stub
# lives under stub/, so they go upstream unchanged; -p2 strips that prefix to
# apply them to the sdist.
{ haskell, haskellPackages }:

(haskell.lib.appendPatch haskellPackages.ghc-debug-stub
  ./ghc-debug-stub-survive-disconnect.patch).overrideAttrs (_: {
  patchFlags = [ "-p2" ];
})
