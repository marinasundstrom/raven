# Competing overloads with a dependent interface bound

Run the app on .NET by compiling both Raven source files together. For neoCLR,
set `NeoClrBundleRoot`, compile `contract/Contract.rvnproj` and then
`app/Overloads.rvnproj` with the native-enabled driver. Run the app on the
interpreter and JIT, supplying Contract.dll as a module alongside the core.
The separate library exercises the native backend's imported interface bound.

Exit code 0 means all four calls selected the expected overload. Codes 1–4
identify the failed assertion in source order. The semantic tests also reverse
the declaration order and inspect the inferred type argument.
