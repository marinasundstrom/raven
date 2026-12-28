using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed record TaggedTemplateSite(InterpolatedStringExpressionSyntax Syntax, ImmutableArray<string> Segments, ImmutableArray<string> RawSegments, MethodSymbol Factory);
