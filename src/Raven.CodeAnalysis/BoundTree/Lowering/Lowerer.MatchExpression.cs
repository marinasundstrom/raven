using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : MatchLoweringServices
{
    public override BoundNode? VisitMatchStatement(BoundMatchStatement node)
        => new MatchLowering(this, this).RewriteStatement(node);

    public override BoundNode? VisitMatchExpression(BoundMatchExpression node)
        => new MatchLowering(this, this).RewriteExpression(node);

    TypeSymbol MatchLoweringServices.NullType => GetCompilation().NullTypeSymbol;
    TypeSymbol MatchLoweringServices.ErrorType => GetCompilation().ErrorTypeSymbol;
    TypeSymbol MatchLoweringServices.BooleanType => GetCompilation().GetSpecialType(SpecialType.System_Boolean);
    TypeSymbol MatchLoweringServices.UnitType => GetCompilation().GetSpecialType(SpecialType.System_Unit);

    LocalSymbol MatchLoweringServices.CreateLocal(string name, TypeSymbol type, bool isMutable)
        => CreateTempLocal(name, type, isMutable);

    LabelSymbol MatchLoweringServices.CreateEndLabel() => CreateLabel("match_end");

    BoundExpression MatchLoweringServices.ConvertResult(BoundExpression expression, TypeSymbol type)
        => ApplyConversionIfNeeded(expression, type, GetCompilation());

    BoundStatement MatchLoweringServices.CreateFallback()
    {
        var compilation = GetCompilation();
        var exceptionType = compilation.GetTypeByMetadataName("System.InvalidOperationException") as NamedTypeSymbol;
        var constructor = exceptionType?
            .Constructors
            .FirstOrDefault(static ctor => !ctor.IsStatic && ctor.Parameters.Length == 0);

        if (constructor is null)
            return new BoundThrowStatement(new BoundDefaultValueExpression(compilation.GetSpecialType(SpecialType.System_Exception)), compilerFailure: "Non-exhaustive match");

        var creation = new BoundObjectCreationExpression(constructor, ImmutableArray<BoundExpression>.Empty);
        return new BoundThrowStatement(creation, compilerFailure: "Non-exhaustive match");
    }
}
