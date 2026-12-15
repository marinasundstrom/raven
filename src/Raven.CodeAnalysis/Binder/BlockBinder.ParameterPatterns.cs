using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class BlockBinder : ParameterPatternServices
{
    internal ImmutableArray<BoundStatement> BindNamedParameterPatterns(MethodSymbol method)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var names = new HashSet<string>(method.Parameters.Where(parameter => !parameter.HasImplicitName)
            .Select(parameter => parameter.Name));
        foreach (var parameter in method.Parameters)
        {
            if (parameter.RefKind.IsByRef)
                continue;
            if (parameter.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax() is not ParameterSyntax { Pattern: { } pattern })
                continue;

            foreach (var designation in pattern.DescendantNodesAndSelf().OfType<SingleVariableDesignationSyntax>())
            {
                var name = designation.Identifier.ValueText;
                if (name != "_" && !names.Add(name))
                    _diagnostics.ReportVariableAlreadyDefined(name, designation.GetLocation());
            }

            var assignment = BindPatternAssignment(pattern, new BoundParameterAccess(parameter), pattern, SyntaxKind.ValKeyword);
            if (assignment is BoundPatternAssignmentExpression patternAssignment)
                ValidateParameterPattern(pattern, parameter.Type, patternAssignment.Pattern);
            statements.Add(new BoundExpressionStatement(assignment));
        }

        return statements.ToImmutable();
    }

    private BoundPattern BindStructuralParameterPattern(
        PatternSyntax syntax, TypeSymbol inputType, SyntaxKind bindingKeyword)
    {
        var previousKeyword = _ambientPatternDeclarationBindingKeyword;
        _ambientPatternDeclarationBindingKeyword = bindingKeyword;
        try
        {
            return BindPattern(syntax, inputType);
        }
        finally
        {
            _ambientPatternDeclarationBindingKeyword = previousKeyword;
        }
    }

    private void ValidateParameterPattern(PatternSyntax syntax, TypeSymbol inputType, BoundPattern pattern)
        => ParameterPatternCoverage.Validate(this, _diagnostics, syntax, inputType, pattern);

    SequencePatternServices ParameterPatternServices.Sequence => this;

    PositionalPatternServices ParameterPatternServices.Positional => this;

    TypeSymbol ParameterPatternServices.Unwrap(TypeSymbol input) => UnwrapAlias(input);

    bool ParameterPatternServices.CanBeNull(TypeSymbol input) => CanBeNull(input);

    bool ParameterPatternServices.CanAssign(TypeSymbol target, TypeSymbol source) => IsAssignable(target, source, out _);

    bool ParameterPatternServices.IsTotal(TypeSymbol input, BoundPattern pattern) => IsTotalPattern(input, pattern);

    BoundPattern? ParameterPatternServices.CachedPattern(PatternSyntax syntax) => TryGetCachedBoundNode(syntax) as BoundPattern;
}
