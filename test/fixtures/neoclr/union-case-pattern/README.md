# neoCLR union case patterns

Run `bash verify.sh` with `NeoClrBundleRoot` set to the development SDK
and `RAVEN_COMPILER` set to the experimental rvnc.dll path.

Both engines must print 42. A failed constant test proceeds to a second
arm that captures the payload. The remaining calls cover a matching
constant and the empty case. The first parameter is always discarded.
