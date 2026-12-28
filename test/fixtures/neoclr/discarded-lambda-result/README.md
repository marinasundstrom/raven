# neoCLR discarded lambda results

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to check both engines.

A callback stored in a local and a callback passed as an argument both
return `unit`. Each body calls a function that prints and returns an
integer. Both engines must print 8 and 6 on separate lines, exactly once.
