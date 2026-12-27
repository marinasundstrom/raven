# neoCLR sequence pattern

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to compile the fixture
and check the interpreter and JIT.

The custom sequence prints each index it reads. The pattern tests the first
and last values, skips index 1 and captures indices 2 and 3 in the middle.
A nested array pattern checks the captured values. Each engine must print
0, 2, 3, 4 and 42 on separate lines.
