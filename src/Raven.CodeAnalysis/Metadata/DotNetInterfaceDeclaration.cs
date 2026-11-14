using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Metadata;

internal readonly record struct DotNetInterfaceDeclaration(
    Type Type, ImmutableArray<byte> NullableFlags, bool UniformFlags);
