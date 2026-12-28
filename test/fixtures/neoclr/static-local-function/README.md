# neoCLR static local functions

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to check both engines.

Two functions declare an identically named local with the same signature.
The first calls a sibling declared later. The second calls a nested function.
The interpreter and JIT must print 8 and 6 on separate lines.
