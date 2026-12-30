# neoCLR guarded patterns

Run `bash verify.sh` with `NeoClrBundleRoot` set to the development SDK
and `RAVEN_COMPILER` set to the experimental rvnc.dll path.

The first payload uses a comparison guard. The second uses a Boolean
expression that reads both captures. A match contributes 42, while a
failed first guard, a failed second guard and an empty case contribute
zero. Both the interpreter and JIT must print 42.
