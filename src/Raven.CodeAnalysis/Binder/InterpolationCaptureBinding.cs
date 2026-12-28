using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class InterpolationCaptureBinding
{
    internal static BoundExpression Formattable(StringInterpolationServices host, InterpolatedStringExpressionSyntax syntax)
    {
        var objectType = host.Compilation.GetSpecialType(SpecialType.System_Object);
        var arrayType = host.Compilation.CreateArrayTypeSymbol(objectType);
        var create = FormattableFactory(host.Compilation, arrayType);
        if (create is null)
        {
            host.Diagnostics.ReportNoOverloadForMethod("method", "FormattableStringFactory.Create", 2, syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        var format = new StringBuilder();
        var values = new List<BoundExpression>();
        var argumentType = objectType.GetNullableType();
        foreach (var part in InterpolationParts.Read(syntax))
        {
            if (part.Content is not InterpolationSyntax hole)
            {
                format.Append(part.Text?.Replace("{", "{{").Replace("}", "}}"));
                continue;
            }

            format.Append('{').Append(values.Count.ToString(CultureInfo.InvariantCulture));
            if (hole.AlignmentExpression is { } width)
            {
                if (!host.Constant(host.Operand(width, null), width, out var constant) || constant is not int alignment)
                {
                    host.Diagnostics.ReportInvalidExpressionTerm(width.ToString(), width.GetLocation());
                    return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
                }
                format.Append(',').Append(alignment.ToString(CultureInfo.InvariantCulture));
            }
            var clause = hole.FormatClauseToken.Text;
            if (!string.IsNullOrEmpty(clause) && (clause[0] != ':' || clause.Contains('{') || clause.Contains('}')))
            {
                host.Diagnostics.ReportInvalidExpressionTerm(clause, hole.GetLocation());
                return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
            }
            format.Append(clause).Append('}');
            var value = host.CaptureValue(hole.Expression, argumentType);
            if (value is BoundErrorExpression)
                return value;
            values.Add(value);
        }
        return new BoundInvocationExpression(create, [
            new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, format.ToString(), create.Parameters[0].Type),
            new BoundCollectionExpression(arrayType, values)
        ]);
    }

    internal static BoundExpression Tagged(StringInterpolationServices host, InterpolatedStringExpressionSyntax syntax, NamedTypeSymbol target)
    {
        var shapeType = target.ContainingAssembly?.GetTypeByMetadataName("System.Text.TemplateShape");
        var factory = ShapeFactory(shapeType);
        var bind = factory is null ? null : TemplateFactory(target, shapeType);
        if (factory is null || bind is null)
        {
            host.Diagnostics.ReportNoOverloadForMethod("method", factory is null ? "TemplateShape.Create" : "TaggedTemplate.Bind",
                2, syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        var segments = ImmutableArray.CreateBuilder<string>();
        var rawSegments = ImmutableArray.CreateBuilder<string>();
        var literal = new StringBuilder();
        var rawLiteral = new StringBuilder();
        var values = new List<BoundExpression>();
        var element = ((ArrayTypeSymbol)bind.Parameters[1].Type).ElementType.GetNullableType();
        foreach (var part in InterpolationParts.Read(syntax, includeEmptyText: true))
        {
            if (part.Content is not InterpolationSyntax hole)
            {
                literal.Append(part.Text);
                rawLiteral.Append(((InterpolatedStringTextSyntax)part.Content).Token.Text);
                continue;
            }

            FinishSegment();
            if (hole.AlignmentExpression is { } width &&
                (!host.Constant(host.Operand(width, null), width, out var constant) || constant is not int))
            {
                host.Diagnostics.ReportInvalidExpressionTerm(width.ToString(), width.GetLocation());
                return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
            }
            var value = host.CaptureValue(hole.Expression, element);
            if (value is BoundErrorExpression)
                return value;
            values.Add(value);
        }
        FinishSegment();
        var site = new TaggedTemplateSite(syntax, segments.ToImmutable(), rawSegments.ToImmutable(), factory);
        return new BoundInvocationExpression(bind, [
            new BoundLiteralExpression(BoundLiteralExpressionKind.TaggedTemplateShape, site, factory.ReturnType),
            new BoundCollectionExpression(bind.Parameters[1].Type, values)
        ]);

        void FinishSegment()
        {
            segments.Add(literal.ToString());
            rawSegments.Add(rawLiteral.ToString());
            literal.Clear();
            rawLiteral.Clear();
        }
    }

    private static bool IsFactory(MethodSymbol method) =>
        method.IsStatic && method.DeclaredAccessibility == Accessibility.Public && method.Parameters.Length == 2;

    private static MethodSymbol? FormattableFactory(Compilation compilation, TypeSymbol arrayType)
    {
        var type = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.FormattableStringFactory");
        if (type is null)
            return null;
        foreach (var member in type.GetMembers("Create"))
        {
            if (member is MethodSymbol method && IsFactory(method) &&
                method.Parameters[0].Type.SpecialType == SpecialType.System_String &&
                SymbolEqualityComparer.IgnoringNullability.Equals(method.Parameters[1].Type, arrayType) &&
                compilation.IsFormattableInterpolationTarget(method.ReturnType) && method.ReturnType.TypeKind == TypeKind.Class)
                return method;
        }
        return null;
    }

    private static MethodSymbol? ShapeFactory(NamedTypeSymbol? type)
    {
        if (type is null)
            return null;
        foreach (var member in type.GetMembers("Create"))
        {
            if (member is MethodSymbol method && IsFactory(method) &&
                method.Parameters[0].Type is ArrayTypeSymbol { ElementType.SpecialType: SpecialType.System_String } &&
                method.Parameters[1].Type is ArrayTypeSymbol { ElementType.SpecialType: SpecialType.System_String } &&
                SymbolEqualityComparer.Default.Equals(method.ReturnType, type))
                return method;
        }
        return null;
    }

    private static MethodSymbol? TemplateFactory(NamedTypeSymbol target, NamedTypeSymbol? shape)
    {
        foreach (var member in target.GetMembers("Bind"))
        {
            if (member is MethodSymbol method && IsFactory(method) &&
                method.Parameters[1].Type is ArrayTypeSymbol array &&
                array.ElementType.GetNonNullableType().SpecialType == SpecialType.System_Object &&
                SymbolEqualityComparer.IgnoringNullability.Equals(method.Parameters[0].Type, shape) &&
                SymbolEqualityComparer.IgnoringNullability.Equals(method.ReturnType, target))
                return method;
        }
        return null;
    }
}
