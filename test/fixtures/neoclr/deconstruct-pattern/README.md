# neoCLR deconstruction captures

Set `NeoClrBundleRoot` to the neoCLR development SDK and `RAVEN_COMPILER` to
the experimental Raven driver DLL. Run `./verify.sh` to build the fixture
and check the interpreter and JIT.

Each engine prints 42 twice. The first line combines a captured record
with one output of its synthesized method. The second checks that a
user-defined `Deconstruct` can mutate its working copy without changing
the captured struct. Each check also receives a value that must fail
its constant subpattern and contribute zero.
