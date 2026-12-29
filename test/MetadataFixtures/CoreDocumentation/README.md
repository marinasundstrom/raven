# Raven.Core documentation fixture

These 14 Markdown entries and the manifest are a subset of the existing
Raven.Core sidecar used by the compiler tests. The parity projects copy
them beside Raven.Core.dll so both compilers read identical metadata on a
clean build. The tests cover the error property, error helpers, Result and
the ten single-string TryParse adapters.

When a tested declaration changes, copy its Markdown entry from the
corresponding Raven.Core.docs output. Preserve the relative path and check
the xref in the front matter. Run MetadataStaticExtensionMemberSemanticTests
on both implementations. This fixture exercises reading external documentation.
The ordinary Raven.Core build and its end-to-end tests own documentation generation.
