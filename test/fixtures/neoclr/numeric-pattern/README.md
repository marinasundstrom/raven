# neoCLR numeric patterns

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to check the interpreter
and JIT.

The fixture tests a lower bound, exclusive and inclusive upper bounds,
and an open range. The four finite inputs contribute 2, 4, 4 and 32.
A runtime NaN must fail every ordered test and contribute zero.
Both engines must print 42.
