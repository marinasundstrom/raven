# neoCLR tuple patterns

Run `bash verify.sh` with `NeoClrBundleRoot` set to the development SDK and
`RAVEN_COMPILER` set to the path of the experimental rvnc.dll.

Both the interpreter and JIT must print 42. The first call matches integer
constants against long and double elements, skips a discard and returns a
captured element. The next two calls each fail a different comparison.
