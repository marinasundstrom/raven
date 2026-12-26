using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetPropertySubpatternMemberSymbol(IdentifierNameSyntax identifier, [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;

        var subpattern = identifier.Parent switch
        {
            PropertySubpatternSyntax segment => segment,
            NameColonSyntax { Parent: PropertySubpatternSyntax terminal } => terminal,
            _ => null
        };
        if (subpattern?.Parent?.Parent is not PropertyPatternSyntax propertyPattern)
            return false;

        var segmentIndex = 0;
        var path = subpattern.MemberPath;
        if (IsSameSyntaxNode(subpattern.NameColon.Name, identifier))
        {
            segmentIndex = path.Count;
        }
        else
        {
            while (segmentIndex < path.Count && !IsSameSyntaxNode(path[segmentIndex], identifier))
                segmentIndex++;
            if (segmentIndex == path.Count)
                return false;
        }

        BindPatternContextForSemanticQuery(propertyPattern);
        if (TryGetCachedBoundNode(propertyPattern) is not BoundPropertyPattern boundPattern)
            return false;

        var properties = propertyPattern.PropertyPatternClause.Properties;
        var propertyIndex = -1;
        for (var i = 0; i < properties.Count; i++)
        {
            if (IsSameSyntaxNode(properties[i], subpattern))
            {
                propertyIndex = i;
                break;
            }
        }

        if ((uint)propertyIndex >= (uint)boundPattern.Properties.Length)
            return false;

        var boundProperty = boundPattern.Properties[propertyIndex];
        for (var i = 0; i < segmentIndex; i++)
        {
            if (boundProperty.Pattern is not BoundPropertyPattern nestedPattern ||
                nestedPattern.Properties.Length != 1)
            {
                return false;
            }

            boundProperty = nestedPattern.Properties[0];
        }

        if (boundProperty.Member.Kind is SymbolKind.Error or SymbolKind.ErrorType)
            return false;

        symbol = boundProperty.Member;
        return true;
    }

    private bool TryGetCasePatternPathSymbol(MemberPatternPathSyntax pathSyntax, [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;

        if (pathSyntax.Parent is not MemberPatternSyntax memberPattern ||
            !IsSameSyntaxNode(memberPattern.Path, pathSyntax))
        {
            return false;
        }

        if (TryGetCasePatternSymbol(memberPattern, out symbol))
            return true;

        return TryResolveCasePatternSymbolFromContext(memberPattern, pathSyntax.Identifier.ValueText, out symbol);
    }

    private bool TryGetCasePatternHeadSymbol(SimpleNameSyntax nameSyntax, [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;

        PatternSyntax? patternNode = nameSyntax.Parent switch
        {
            NominalDeconstructionPatternSyntax nominal when IsSameSyntaxNode(nominal.Type, nameSyntax) => nominal,
            DeclarationPatternSyntax declaration when IsSameSyntaxNode(declaration.Type, nameSyntax) => declaration,
            ConstantPatternSyntax constant when IsSameSyntaxNode(constant.Expression, nameSyntax) => constant,
            _ => null
        };

        if (patternNode is null)
            return false;

        if (TryGetCasePatternSymbol(patternNode, out symbol))
            return true;

        return TryResolveCasePatternSymbolFromContext(patternNode, nameSyntax.Identifier.ValueText, out symbol);
    }

    private bool TryGetCasePatternSymbol(PatternSyntax patternNode, [NotNullWhen(true)] out Symbol? symbol)
    {
        var bound = TryGetCachedBoundNode(patternNode);
        if (bound is not BoundCasePattern)
        {
            BindPatternContextForSemanticQuery(patternNode);
            bound = TryGetCachedBoundNode(patternNode);
        }

        if (bound is BoundCasePattern pattern)
        {
            symbol = pattern.CaseSymbol;
            return true;
        }

        symbol = null;
        return false;
    }

    private void BindPatternContextForSemanticQuery(PatternSyntax patternNode)
    {
        Compilation.EnsureSourceDeclarationsDeclared();
        BindPatternOwner(patternNode);
    }

    private bool TryResolveCasePatternSymbolFromContext(PatternSyntax patternNode, string caseName, [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;
        if (string.IsNullOrWhiteSpace(caseName) || !TryGetPatternScrutineeType(patternNode, out var inputType))
            return false;

        var union = inputType.TryGetUnion()
            ?? inputType.TryGetUnionCase()?.Union;

        if (union is null)
            return false;

        foreach (var caseSymbol in union.DeclaredCaseTypes)
        {
            if (!string.Equals(caseSymbol.Name, caseName, StringComparison.Ordinal))
                continue;

            symbol = TryProjectCasePatternSymbol(inputType, caseSymbol, out var projectedCase) ? projectedCase : caseSymbol;
            return true;
        }

        return false;
    }

    private bool TryGetProjectedPatternTypeSymbol(TypeSyntax typeSyntax, [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;

        if (!TryGetPatternNodeForType(typeSyntax, out var patternNode))
            return false;

        BindPatternContextForSemanticQuery(patternNode);

        var bound = TryGetCachedBoundNode(patternNode);
        switch (bound)
        {
            case BoundUnionMemberPattern { MemberType: NamedTypeSymbol memberType } when memberType.TypeKind != TypeKind.Error:
                symbol = memberType;
                return true;
            case BoundDeclarationPattern { DeclaredType: NamedTypeSymbol declaredType } when declaredType.TypeKind != TypeKind.Error:
                symbol = declaredType;
                return true;
        }

        if (!TryGetPatternScrutineeType(patternNode, out var scrutineeType) ||
            !TryBindPatternTypeSyntax(typeSyntax, out var patternType) ||
            !IsOpenGenericPatternType(patternType) ||
            !TryProjectOpenGenericPatternType(patternType, scrutineeType, out var projectedPatternType))
        {
            return false;
        }

        symbol = projectedPatternType;
        return true;
    }

    private static bool TryGetPatternNodeForType(TypeSyntax typeSyntax, [NotNullWhen(true)] out PatternSyntax? patternNode)
    {
        patternNode = typeSyntax.Parent switch
        {
            DeclarationPatternSyntax declaration when IsSameSyntaxNode(declaration.Type, typeSyntax) => declaration,
            NominalDeconstructionPatternSyntax nominal when IsSameSyntaxNode(nominal.Type, typeSyntax) => nominal,
            _ => null
        };

        return patternNode is not null;
    }

    private bool TryGetPatternScrutineeType(PatternSyntax patternNode, [NotNullWhen(true)] out TypeSymbol? scrutineeType)
    {
        // The nearest owner determines the input even inside another match.
        var expression = FindPatternOwner(patternNode) switch
        {
            MatchExpressionSyntax match => match.Expression,
            PostfixMatchExpressionSyntax postfix => postfix.Expression,
            MatchStatementSyntax statement => statement.Expression,
            IsPatternExpressionSyntax test => test.Expression,
            IfPatternStatementSyntax conditional => conditional.Expression,
            IfPatternExpressionSyntax branch => branch.Value,
            WhilePatternStatementSyntax loop => loop.Expression,
            _ => null
        };

        scrutineeType = expression is null ? null : GetPatternScrutineeType(expression);
        return scrutineeType is { TypeKind: not TypeKind.Error };
    }

    private bool TryBindPatternTypeSyntax(TypeSyntax typeSyntax, [NotNullWhen(true)] out NamedTypeSymbol? patternType)
    {
        patternType = null;

        Compilation.EnsureSourceDeclarationsDeclared();

        var binder = GetBinder(typeSyntax);
        try
        {
            var result = binder.BindTypeSyntax(typeSyntax);
            if (!result.Success || result.ResolvedType is not NamedTypeSymbol namedType)
                return false;

            patternType = namedType;
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static bool IsOpenGenericPatternType(NamedTypeSymbol patternType)
    {
        var definition = TypeSubstitution.GetDefinitionForSubstitution(patternType);
        if (definition.TypeParameters.IsDefaultOrEmpty)
            return false;

        var arguments = TypeSubstitution.GetShallowTypeArguments(patternType);
        return arguments.IsDefaultOrEmpty ||
               arguments.All(static argument => argument is TypeParameterSymbol);
    }

    private static bool TryProjectOpenGenericPatternType(
        NamedTypeSymbol patternType,
        TypeSymbol scrutineeType,
        [NotNullWhen(true)] out NamedTypeSymbol? projectedPatternType)
    {
        projectedPatternType = null;

        if (scrutineeType is not NamedTypeSymbol scrutineeNamed ||
            scrutineeNamed.TypeArguments.IsDefaultOrEmpty ||
            scrutineeNamed.TypeArguments.Any(static argument => argument is TypeParameterSymbol))
        {
            return false;
        }

        var patternDefinition = TypeSubstitution.GetDefinitionForSubstitution(patternType);
        var patternParameters = patternDefinition.TypeParameters;
        if (patternParameters.IsDefaultOrEmpty)
            return false;

        foreach (var view in EnumeratePatternTypeViews(patternType))
        {
            if (!TryProjectOpenGenericPatternTypeFromView(
                    patternDefinition,
                    patternParameters,
                    view,
                    scrutineeNamed,
                    out projectedPatternType))
            {
                continue;
            }

            return true;
        }

        return false;
    }

    private static IEnumerable<NamedTypeSymbol> EnumeratePatternTypeViews(NamedTypeSymbol patternType)
    {
        yield return patternType;

        for (var baseType = patternType.BaseType; baseType is not null; baseType = baseType.BaseType)
            yield return baseType;

        foreach (var interfaceType in patternType.AllInterfaces)
            yield return interfaceType;
    }

    private static bool TryProjectOpenGenericPatternTypeFromView(
        NamedTypeSymbol patternDefinition,
        ImmutableArray<TypeParameterSymbol> patternParameters,
        NamedTypeSymbol patternView,
        NamedTypeSymbol scrutineeType,
        [NotNullWhen(true)] out NamedTypeSymbol? projectedPatternType)
    {
        projectedPatternType = null;

        var patternViewDefinition = TypeSubstitution.GetDefinitionForSubstitution(patternView);
        var scrutineeDefinition = TypeSubstitution.GetDefinitionForSubstitution(scrutineeType);
        if (!SymbolEqualityComparer.Default.Equals(patternViewDefinition, scrutineeDefinition))
            return false;

        var viewArguments = TypeSubstitution.GetShallowTypeArguments(patternView);
        var scrutineeArguments = TypeSubstitution.GetShallowTypeArguments(scrutineeType);
        if (viewArguments.IsDefaultOrEmpty ||
            scrutineeArguments.IsDefaultOrEmpty ||
            viewArguments.Length != scrutineeArguments.Length)
        {
            return false;
        }

        var inferredArguments = CopyMutableTypeArguments(ImmutableArray<TypeSymbol>.CastUp(patternParameters));

        var inferredAny = false;
        for (var i = 0; i < viewArguments.Length; i++)
        {
            if (viewArguments[i] is not TypeParameterSymbol viewParameter)
                continue;

            var patternParameterIndex = IndexOfEquivalentTypeParameter(patternParameters, viewParameter);
            if (patternParameterIndex < 0)
                continue;

            inferredArguments[patternParameterIndex] = scrutineeArguments[i];
            inferredAny = true;
        }

        if (!inferredAny ||
            inferredArguments.Any(static argument => argument is TypeParameterSymbol))
        {
            return false;
        }

        projectedPatternType = (NamedTypeSymbol)patternDefinition.Construct(inferredArguments);
        return true;
    }

    private static int IndexOfEquivalentTypeParameter(
        ImmutableArray<TypeParameterSymbol> typeParameters,
        TypeParameterSymbol typeParameter)
    {
        for (var i = 0; i < typeParameters.Length; i++)
        {
            if (TypeSubstitution.AreEquivalentTypeParameters(typeParameters[i], typeParameter))
                return i;
        }

        return -1;
    }

    private TypeSymbol? GetPatternScrutineeType(ExpressionSyntax expression)
    {
        var typeInfo = GetTypeInfo(expression);
        var expressionType = typeInfo.ConvertedType ?? typeInfo.Type;

        if (GetSymbolInfo(expression).Symbol is { } symbol &&
            TryGetValueSymbolType(symbol) is { } symbolType &&
            ShouldPreferValueSymbolTypeForPattern(expressionType, symbolType))
        {
            return symbolType;
        }

        return expressionType;
    }

    private static bool ShouldPreferValueSymbolTypeForPattern(TypeSymbol? expressionType, TypeSymbol symbolType)
    {
        if (expressionType is null || expressionType.TypeKind == TypeKind.Error)
            return true;

        if (ContainsUnboundTypeParameter(expressionType) &&
            !ContainsUnboundTypeParameter(symbolType))
        {
            return true;
        }

        return expressionType.TryGetUnionCase() is not null &&
               (symbolType.TryGetUnion() is not null || symbolType.TryGetUnionCase() is not null);
    }

    private static bool ContainsUnboundTypeParameter(TypeSymbol type)
    {
        return type switch
        {
            TypeParameterSymbol => true,
            NamedTypeSymbol named when !named.TypeArguments.IsDefaultOrEmpty =>
                named.TypeArguments.Any(ContainsUnboundTypeParameter),
            ArrayTypeSymbol array => ContainsUnboundTypeParameter(array.ElementType),
            PointerTypeSymbol pointer => ContainsUnboundTypeParameter(pointer.PointedAtType),
            AddressTypeSymbol address => ContainsUnboundTypeParameter(address.ReferencedType),
            _ => false
        };
    }

    private static TypeSymbol? TryGetValueSymbolType(Symbol symbol)
        => symbol switch
        {
            LocalSymbol local => local.Type,
            ParameterSymbol parameter => parameter.Type,
            FieldSymbol field => field.Type,
            PropertySymbol property => property.Type,
            _ => null
        };

    private static bool TryProjectCasePatternSymbol(
        TypeSymbol inputType,
        UnionCaseTypeSymbol caseSymbol,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out UnionCaseTypeSymbol? projectedCase)
    {
        projectedCase = null;

        var unionType = inputType.TryGetUnion() as NamedTypeSymbol;
        if (unionType is null &&
            inputType is NamedTypeSymbol inputCaseType &&
            inputCaseType.TryGetUnionCase() is { } inputCaseSymbol &&
            UnionCarrierInference.Project(inputCaseType, inputCaseSymbol) is { } projectedUnion)
        {
            unionType = projectedUnion;
        }

        if (unionType is null || unionType.TypeArguments.IsDefaultOrEmpty)
            return false;

        var caseDefinition = caseSymbol.OriginalDefinition as UnionCaseTypeSymbol ?? caseSymbol;
        if (caseDefinition is not NamedTypeSymbol caseDefinitionNamed ||
            caseDefinitionNamed.TypeParameters.IsDefaultOrEmpty)
        {
            return false;
        }

        var unionDefinition = unionType.OriginalDefinition as NamedTypeSymbol ?? unionType;
        if (unionDefinition.TypeParameters.IsDefaultOrEmpty ||
            unionDefinition.TypeParameters.Length != unionType.TypeArguments.Length)
        {
            return false;
        }

        var parameters = caseDefinitionNamed.TypeParameters;
        var arguments = unionType.TypeArguments;
        var slots = unionDefinition.TypeParameters;
        TypeSymbol[]? projected = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (!UnionFacts.TryProjectCaseTypeParameterFromUnionArguments(
                    caseDefinition, parameters[i], slots, arguments, out var mapped))
                continue;

            projected ??= CopyMutableTypeArguments(ImmutableArray<TypeSymbol>.CastUp(parameters));
            projected[i] = mapped;
        }

        if (projected is null)
            return false;

        projectedCase = (UnionCaseTypeSymbol)caseDefinitionNamed.Construct(projected);
        return true;
    }
}
