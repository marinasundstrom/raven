# What the MoneyRate experiment established

## Imported operators on neoCLR

The original experiment paired Raven `9323b0074` with neoCLR `718a88ba86`.
Raven main already has the more general implementation in `7314eb7cd`.
It records which operand supplies the receiver and preserves argument order,
including when the receiver is on the right. See the [native encoding and
Storage probe](../compiler/neoclr-cli-bridge.md#native-extension-operator-receivers-2026-12-29).
Reapplying the experimental patch would lose that distinction.

Keep the two-provider test independent of the public billing API.
The consumer references both libraries in every case. Each library defines
a static extension operator on `Money` with the same operands, returning a
different type. The billing library also extends `MoneyRate` with multiplication.

| Imports | Expected result |
| --- | --- |
| Billing alone | USD 100 divided by one hour, then multiplied by 90 minutes, yields USD 150 |
| Alternative alone | The consumer binds to the other provider |
| Neither | `RAV0024` on division |
| Both, in either order | `RAV0121` naming both candidates |

To replay, extract `docs/experiments/money-rate` from neoCLR commit
`718a88ba86` and run `python3 verify.py <bundle> <rvnc.dll>` there without
applying the prototype patch. The fixture builds the providers separately,
checks the diagnostics and executes both successful consumers on the
interpreter and JIT.

All five cases passed with the C# driver from `10159e7ba` and the
Raven-built compiler from `033f4ed77`. Both runs used the same local
native System.Runtime image and a bundle restricted to the core reference.
This checks the original two extension operators. The Neo.Units proposal
places multiplication on the record itself, so its own consumer tests
remain useful.

## Implications for Neo.Units

An hourly rate is useful for elapsed-time billing. Keeping it in the
Neo.Units extension lets the core Money API stay independent of billing.
Importing `Neo.Units.*` for lengths and speeds also brings the operator into
scope. Document the ambiguity above for consumers with their own billing
libraries. A separate billing namespace would allow a more selective import
if conflicts become common. The prototype preserves currency but does not
implement the `Quantity` display contract.

Retain the arithmetic tests for signed durations, zero elapsed time,
zero divisors, different currencies and one-tick intervals. For future changes, consider
whether to retain the original amount and period,
when to round a charge and how to report invalid input. Normalizing every
fee to an hourly Decimal can round twice. Multiplying by 36 billion ticks
before dividing can overflow even if the final hourly amount fits.

## Separate native control-flow regression

The following library needs only System.Runtime. It reproduces a failure in
the same control-flow shape as the Neo.Units formatters.

```raven
module Test
import System.*

public func Choose(format: string) -> int {
    let unit = match format {
        "m" => 1
        "km" => 2
        _ => Panic("Unsupported format")
    }
    return unit + 1
}
```

With the C# compiler from `10159e7ba` and the Raven compiler from
`033f4ed77`, native encoding reported `NEOMETA003` for a local loaded
before a store. In the C# run, replacing the fallback with `0` succeeded
and wrapping the panic in `Never.Absurd<int>(...)` still failed.

Both versions of `MatchLowering.AssignResult` omit the assignment on an
abrupt path. Check how native call termination reaches the metadata flow
verifier. Preserve definite assignment checks on paths that can return.
A fix should compile both the reduced case and the original formatters,
return 2 and 3 for the valid inputs, and fail through the original panic
for invalid input on both engines.
