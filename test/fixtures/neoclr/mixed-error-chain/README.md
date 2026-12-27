# Mixed-error Result member chaining

This neoCLR fixture uses a small endpoint builder. Its setup contract
is `WebApplicationError : System.Error`. A standalone `MapGet` exposes
`RouteError`, and `WithName` exposes `NameError`. The unannotated local in
`Configure` shows where the error types meet.

```raven
let result = app.MapGet(fail)?
    .WithName(app.NameArgument(name))
```

The inferred type is `Result<Registration, WebApplicationError>`. Success keeps
the builder. A route failure skips both the argument and the call to `WithName`.
A name failure retains the original error instance. A caller at the common
boundary can read `Message` through the interface. Recovering a particular
union case requires identifying the concrete error type first.

The fixture also runs `func Main(args: string[]) -> Result<(), Error>`. A standalone `?`
widens a setup failure at that boundary. The checks exercise the same widening
on a failing startup call, attach diagnostic context with `WithContext`, and
verify that the reported cause is the original error instance. The verifier
then passes a guest argument to return that failure from Main. Both engines
must exit with status 1 and write the endpoint context followed by the
original cause to standard error.

The binder considers interfaces in the `System.Error` hierarchy and chooses a
shared interface only if it specializes every other shared error interface.
Identical error types keep their existing composition. With no unique shared
error interface the existing nesting rule applies. Composition targets the
canonical native `System.Result` and uses its output and residual accessors.
The expression produces a local result. A trailing standalone `?` can
propagate it at a later boundary.

The fixture also calls a function returning `Result<Registration, RouteError | NameError>`.
A standalone `?` propagates either alternative to `WebApplicationError`; both retain
object identity. Common-interface inference for a fluent call whose receiver
already carries a structural union is a separate case. That expression currently
retains a nested Result. Use a standalone propagation at that boundary.

Set `NeoClrBundleRoot` to a development neoCLR SDK and `RAVEN_COMPILER` to the
compiler’s `rvnc.dll`, then run `./verify.sh` from this directory.
