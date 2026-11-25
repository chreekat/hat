# Generate modules of top-level String literals (each one a string-literal
# CAF) and a Batches module listing them, R batches of K.
import sys

R, K, PER = int(sys.argv[1]), int(sys.argv[2]), 50   # PER batches per module
mods = []
for m in range(0, R, PER):
    name = "Lits%d" % (m // PER)
    mods.append(name)
    with open(name + ".hs", "w") as f:
        f.write("module %s (batches) where\n" % name)
        for r in range(m, min(R, m + PER)):
            for k in range(K):
                f.write("l_%d_%d :: String\nl_%d_%d = \"%d.%d\"\n{-# NOINLINE l_%d_%d #-}\n"
                        % (r, k, r, k, r, k, r, k))
        f.write("batches :: [[String]]\nbatches =\n")
        for i, r in enumerate(range(m, min(R, m + PER))):
            f.write("    %s [%s]\n" % ("[" if i == 0 else ",",
                                         ", ".join("l_%d_%d" % (r, k) for k in range(K))))
        f.write("    ]\n")
with open("Batches.hs", "w") as f:
    f.write("module Batches (batches) where\n")
    for n in mods:
        f.write("import qualified %s\n" % n)
    f.write("batches :: [[String]]\nbatches = concat [%s]\n" % ", ".join(n + ".batches" for n in mods))
