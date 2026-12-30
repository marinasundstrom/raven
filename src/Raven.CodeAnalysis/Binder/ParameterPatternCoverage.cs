using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ParameterPatternServices
{
    SequencePatternServices Sequence { get; }
    PositionalPatternServices Positional { get; }
    TypeSymbol Unwrap(TypeSymbol input);
    bool CanBeNull(TypeSymbol input);
    bool CanAssign(TypeSymbol target, TypeSymbol source);
    bool Equivalent(TypeSymbol left, TypeSymbol right);
    ImmutableArray<TypeSymbol> TupleElements(TypeSymbol input);
    PatternAssignmentServices Assignments { get; }
    BoundPattern? CachedPattern(PatternSyntax syntax);
}

internal readonly record struct ParameterPatternFailure(TypeSymbol InputType, BoundPattern Pattern);

internal static class ParameterPatternCoverage
{
    internal static void Validate(ParameterPatternServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, TypeSymbol input, BoundPattern pattern)
    {
        // An existing binding error already explains an invalid shape or type.
        foreach (var diagnostic in diagnostics.AsEnumerable())
        {
            if (diagnostic.Severity == DiagnosticSeverity.Error &&
                diagnostic.Location.SourceTree == syntax.SyntaxTree &&
                syntax.Span.Contains(diagnostic.Location.SourceSpan))
                return;
        }

        if (FindFailure(services, input, pattern) is not { } failure)
        {
            if (!CanEmit(pattern))
                diagnostics.ReportParameterPatternContextNotSupported("with this nested pattern form", syntax.GetLocation());
            return;
        }

        var failedSyntax = syntax;
        foreach (var node in syntax.DescendantNodesAndSelf())
        {
            if (node is PatternSyntax candidate && ReferenceEquals(services.CachedPattern(candidate), failure.Pattern))
            {
                failedSyntax = candidate;
                break;
            }
        }
        diagnostics.ReportRefutableParameterPattern(
            failure.InputType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), failedSyntax.GetLocation());
    }

    private static bool CanEmit(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundDeclarationPattern or BoundDiscardPattern:
                return true;
            case BoundPositionalPattern positional:
                foreach (var element in positional.Elements)
                    if (!CanEmit(element))
                        return false;
                return true;
            case BoundDeconstructPattern deconstruction:
                foreach (var argument in deconstruction.Arguments)
                    if (!CanEmit(argument))
                        return false;
                return true;
            case BoundPropertyPattern property:
                foreach (var member in property.Properties)
                    if (!CanEmit(member.Pattern))
                        return false;
                return true;
            case BoundDictionaryPattern dictionary:
                foreach (var entry in dictionary.Entries)
                    if (!CanEmit(entry.Pattern))
                        return false;
                return true;
            default:
                return false;
        }
    }

    internal static ParameterPatternFailure? FindFailure(ParameterPatternServices services, TypeSymbol source, BoundPattern pattern)
    {
        var input = services.Unwrap(source);
        if (input.TypeKind == TypeKind.Error || pattern.Type?.TypeKind == TypeKind.Error || pattern.Reason != BoundExpressionReason.None)
            return null;

        switch (pattern)
        {
            case BoundPositionalPattern positional:
                if (services.CanBeNull(input))
                    return new ParameterPatternFailure(input, pattern);
                if (positional.IsSequence)
                    return CheckSequence(services, input, positional);

                var types = services.Positional.GetElementTypes(input);
                if (types.Length != positional.Elements.Length)
                    return new ParameterPatternFailure(input, pattern);
                for (var i = 0; i < types.Length; i++)
                    if (FindFailure(services, types[i], positional.Elements[i]) is { } failure)
                        return failure;
                return null;

            case BoundDeconstructPattern deconstruction:
                if (services.CanBeNull(input) || deconstruction.NarrowedType is { } receiver && !services.CanAssign(receiver, input))
                    return new ParameterPatternFailure(input, pattern);

                var method = deconstruction.DeconstructMethod;
                var parameters = method.Parameters;
                var offset = method.IsExtensionMethod ? 1 : 0;
                if (parameters.Length - offset != deconstruction.Arguments.Length)
                    return new ParameterPatternFailure(input, pattern);
                for (var i = 0; i < deconstruction.Arguments.Length; i++)
                    if (FindFailure(services, parameters[i + offset].Type, deconstruction.Arguments[i]) is { } failure)
                        return failure;
                return null;

            case BoundPropertyPattern property:
                if (services.CanBeNull(input) || property.NarrowedType is { } narrowed && !services.CanAssign(narrowed, input))
                    return new ParameterPatternFailure(input, pattern);
                foreach (var member in property.Properties)
                    if (FindFailure(services, member.Type, member.Pattern) is { } failure)
                        return failure;
                return null;

            case BoundDictionaryPattern dictionary:
                // No key is guaranteed to exist.
                return services.CanBeNull(input) || !dictionary.Entries.IsEmpty ? new ParameterPatternFailure(input, pattern) : null;

            default:
                return IsTotal(services, input, pattern) ? null : new ParameterPatternFailure(input, pattern);
        }
    }

    // Logical operands are tested for totality without reporting a failure on either operand.
    private static bool IsTotal(ParameterPatternServices services, TypeSymbol input, BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundDiscardPattern:
                return true;
            case BoundConstantPattern constant:
                return input.SpecialType == SpecialType.System_Unit && constant.Expression is BoundUnitExpression;
            case BoundDeclarationPattern declaration:
                var declared = services.Unwrap(declaration.DeclaredType);
                return declared.TypeKind == TypeKind.Error || input.TypeKind == TypeKind.Error ||
                    services.Equivalent(declared, input) || services.CanAssign(declared, input);
            case BoundPositionalPattern tuple:
                var types = services.TupleElements(input);
                if (types.IsEmpty)
                    return input.SpecialType == SpecialType.System_Unit && tuple.Elements.IsEmpty;
                if (types.Length != tuple.Elements.Length)
                    return false;
                for (var i = 0; i < types.Length; i++)
                    if (!IsTotal(services, services.Unwrap(types[i]), tuple.Elements[i]))
                        return false;
                return true;
            case BoundDeconstructPattern nominal:
                if (services.CanBeNull(input) || nominal.NarrowedType is { } receiver && !services.CanAssign(receiver, input))
                    return false;
                var method = nominal.DeconstructMethod;
                var parameters = method.Parameters;
                var offset = method.IsExtensionMethod ? 1 : 0;
                if (parameters.Length - offset != nominal.Arguments.Length)
                    return false;
                for (var i = 0; i < nominal.Arguments.Length; i++)
                    if (!IsTotal(services, services.Unwrap(parameters[i + offset].Type), nominal.Arguments[i]))
                        return false;
                return true;
            case BoundPropertyPattern property:
                if (services.CanBeNull(input) || property.NarrowedType is { } narrowed && !services.CanAssign(narrowed, input))
                    return false;
                foreach (var member in property.Properties)
                    if (!IsTotal(services, services.Unwrap(member.Type), member.Pattern))
                        return false;
                return true;
            case BoundOrPattern either:
                return IsTotal(services, input, either.Left) || IsTotal(services, input, either.Right);
            case BoundAndPattern both:
                return IsTotal(services, input, both.Left) && IsTotal(services, input, both.Right);
            default:
                return false;
        }
    }

    private static ParameterPatternFailure? CheckSequence(ParameterPatternServices services, TypeSymbol input, BoundPositionalPattern pattern)
    {
        var required = 0;
        foreach (var width in pattern.ElementWidths)
            if (width > 0)
                required += width;

        var rest = pattern.RestIndex >= 0;
        var length = (input as ArrayTypeSymbol)?.FixedLength;
        var covered = length is int size ? rest ? required <= size : required == size : rest && required == 0;
        if (!covered || services.Sequence.GetElementType(input) is not { } item)
            return new ParameterPatternFailure(input, pattern);

        for (var i = 0; i < pattern.Elements.Length; i++)
        {
            var expected = SequencePatternBinding.ElementType(services.Sequence, input, item, length,
                pattern.ElementKinds[i], pattern.ElementWidths[i], required);
            if (FindFailure(services, expected, pattern.Elements[i]) is { } failure)
                return failure;
        }
        return null;
    }
}
