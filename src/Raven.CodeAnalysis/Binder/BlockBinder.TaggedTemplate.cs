using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private BoundExpression BindTaggedTemplate(InterpolatedStringExpressionSyntax syntax, INamedTypeSymbol target)
    {
        var shapeType = target.ContainingAssembly.GetTypeByMetadataName("System.Text.TemplateShape");
        var factory = shapeType?.GetMembers("Create").OfType<IMethodSymbol>().FirstOrDefault(m =>
            m.IsStatic && m.DeclaredAccessibility == Accessibility.Public &&
            m.Parameters is [{ Type: IArrayTypeSymbol { ElementType.SpecialType: SpecialType.System_String } },
                { Type: IArrayTypeSymbol { ElementType.SpecialType: SpecialType.System_String } }] &&
            SymbolEqualityComparer.Default.Equals(m.ReturnType, shapeType));
        var bind = target.GetMembers("Bind").OfType<IMethodSymbol>().FirstOrDefault(m =>
            m.IsStatic && m.DeclaredAccessibility == Accessibility.Public &&
            m.Parameters is [var shape, { Type: IArrayTypeSymbol { } array }] &&
            array.ElementType.GetNonNullableType().SpecialType == SpecialType.System_Object &&
            SymbolEqualityComparer.IgnoringNullability.Equals(shape.Type, shapeType) &&
            SymbolEqualityComparer.IgnoringNullability.Equals(m.ReturnType, target));
        if (factory is null || bind is null)
        {
            _diagnostics.ReportNoOverloadForMethod("method", factory is null ? "TemplateShape.Create" : "TaggedTemplate.Bind",
                2, syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        var segments = ImmutableArray.CreateBuilder<string>();
        var rawSegments = ImmutableArray.CreateBuilder<string>();
        var literal = new StringBuilder();
        var rawLiteral = new StringBuilder();
        var values = new List<BoundExpression>();
        var element = ((IArrayTypeSymbol)bind.Parameters[1].Type).ElementType.GetNullableType();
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
                (!TryEvaluateConstant(BindExpression(width), width, out var constant) || constant is not int))
            {
                _diagnostics.ReportInvalidExpressionTerm(width.ToString(), width.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
            }
            var value = BindExpression(hole.Expression);
            if (value is BoundErrorExpression) return value;
            if (value.Type is INamedTypeSymbol { IsRefLikeType: true } || !IsAssignable(element, value, out var conversion))
            {
                ReportCannotConvertExpressionToType(value, element, hole.Expression.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            }
            values.Add(ApplyConversion(value, element, conversion, hole.Expression));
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
}

internal sealed record TaggedTemplateSite(InterpolatedStringExpressionSyntax Syntax, ImmutableArray<string> Segments, ImmutableArray<string> RawSegments, IMethodSymbol Factory);
