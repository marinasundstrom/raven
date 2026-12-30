# Nominal callable declarations on neoCLR

A nominal callable gives each declaration an identity and an underlying structural
function signature. The generic constraint applies when constructing the nominal
type. Lambda parameters acquire their types from a target or from compatible
overload signatures. Specifying a nominal type selects its overload.

```raven
public type Adder<T> = (left: T, right: T) -> T where T : Number
public type Multiplier<T> = (left: T, right: T) -> T where T : Number

let plus: Adder<int> = (left, right) => left + right
let sum = plus(6, 7)
```

The neoCLR target emits a distinct value type for each declaration, with
structural function storage, an implicit conversion and an Invoke method.
The native TypeDef carries a typed invocation signature. Imported hover uses
the declaration’s parameters, result and generic constraints. The language server presents that declaration at the type name and
shows a local’s nominal type and substituted invocation signature at a use site.
The neoCLR target supports generic and non-generic declarations with by-value parameters.

The hover probe opens the consumer project with Raven's native metadata
provider and exercises the language server's hover presentation. Build
`hover/HoverProbe.csproj` with `-p:Driver=COMPILER_DIRECTORY` and
`-p:Server=LANGUAGE_SERVER_DIRECTORY` pointing to matching builds. Supply
the resulting HoverProbe.dll to the neoCLR fixture's `--hover-probe` option.

The Neo.Web fixture supplies `--request` to the probe to check the declaration,
its imported name and the local handler’s asynchronous invocation signature.

## Named method capture

Run `bash capture/verify.sh /path/to/rvnc.dll /path/to/neoCLR-sdk` from this
directory with a native-enabled compiler. The fixture converts a named function
and a bound instance method to the same callable type. Each closure escapes
its declaring function. Mutating the receiver before invocation checks that
the bound method still refers to the original object. Both the interpreter
and JIT should print `Captured method passed`.
