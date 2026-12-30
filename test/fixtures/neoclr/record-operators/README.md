# neoCLR record operators

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the Raven driver DLL. Run `./verify.sh` to compile the program once and
check the interpreter and JIT.

Unary negation produces a record that the binary operator takes as its
right operand. A computed getter on a second record doubles the result.
Both engines must print `value=42, twice=84` through the same conditional
and interpolated string.
