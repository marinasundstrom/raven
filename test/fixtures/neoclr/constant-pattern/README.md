# neoCLR constant patterns

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to check the interpreter
and JIT.

A runtime NaN matches `Double.NaN` and contributes 40. The double value
42.0 matches the integer literal 42 and contributes 2. A fractional value
must match neither pattern. Signed and unsigned native integers must each
match 42 and reject 43 before the floating-point checks run. Both engines
must print 42.
