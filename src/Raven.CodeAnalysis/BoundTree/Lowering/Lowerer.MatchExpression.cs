using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : MatchLoweringServices
{
    public override BoundNode? VisitMatchStatement(BoundMatchStatement node)
        => new MatchLowering(this, this).RewriteStatement(node);

    public override BoundNode? VisitMatchExpression(BoundMatchExpression node)
        => new MatchLowering(this, this).RewriteExpression(node);

    TypeSymbol MatchLoweringServices.NullType => _context.NullTypeSymbol;
    TypeSymbol MatchLoweringServices.ErrorType => _context.ErrorTypeSymbol;
    TypeSymbol MatchLoweringServices.BooleanType => _context.GetSpecialType(SpecialType.System_Boolean);
    TypeSymbol MatchLoweringServices.UnitType => _context.GetSpecialType(SpecialType.System_Unit);

    LocalSymbol MatchLoweringServices.CreateLocal(string name, TypeSymbol type, bool isMutable)
        => CreateTempLocal(name, type, isMutable);

    LabelSymbol MatchLoweringServices.CreateEndLabel() => CreateLabel("match_end");

    BoundExpression MatchLoweringServices.ConvertResult(BoundExpression expression, TypeSymbol type)
        => ApplyConversionIfNeeded(expression, type, _context.Operators);

    BoundStatement MatchLoweringServices.CreateFallback()
    {
        const string failure = "Non-exhaustive match";
        if (_context.MatchFailureType is { } exceptionType)
        {
            foreach (var constructor in exceptionType.Constructors)
            {
                if (!constructor.IsStatic && constructor.Parameters.IsEmpty)
                {
                    var creation = new BoundObjectCreationExpression(constructor, ImmutableArray<BoundExpression>.Empty);
                    return new BoundThrowStatement(creation, compilerFailure: failure);
                }
            }
        }

        return new BoundThrowStatement(new BoundDefaultValueExpression(_context.GetSpecialType(SpecialType.System_Exception)),
            compilerFailure: failure);
    }
}
