using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class LambdaParameterBinding
{
    internal static ImmutableArray<SuppressedLambdaDiagnostic> Bind(LambdaBodyServices host, DiagnosticBag diagnostics,
        FunctionExpressionBinder binder, SourceLambdaSymbol symbol, FunctionExpressionSyntax syntax,
        ImmutableArray<ParameterSyntax> inputs, MethodSymbol? signature, ImmutableArray<NamedTypeSymbol> candidates)
    {
        if (syntax is ParenthesizedFunctionExpressionSyntax { TypeParameterList: { Parameters.Count: > 0 } list } function)
        {
            var container = symbol.ContainingType as NamedTypeSymbol ?? host.Returns.GetSpecialType(SpecialType.System_Object);
            TypeParameterInitializer.InitializeLambdaTypeParameters(symbol, container, list, function.ConstraintClauses,
                syntax.SyntaxTree, diagnostics);
            binder.EnsureTypeParameterConstraintTypesResolved(symbol.TypeParameters);
        }

        var symbols = ImmutableArray.CreateBuilder<ParameterSymbol>(inputs.Length);
        ImmutableArray<SuppressedLambdaDiagnostic>.Builder? suppressed = null;
        var optional = false;
        for (var i = 0; i < inputs.Length; i++)
        {
            var input = inputs[i];
            var kind = ParameterSyntaxUtilities.GetRefKind(input);
            var location = LambdaBodyReplay.ParameterLocation(input);
            TypeSymbol type;
            if (input.TypeAnnotation?.Type is { } annotation)
            {
                if (annotation is ByRefTypeSyntax byRef)
                {
                    if (input.RefKindKeyword.Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword or SyntaxKind.InKeyword)
                        diagnostics.ReportParameterModifierCannotBeCombinedWithByRefType(
                            DiagnosticName(input, i), input.RefKindKeyword.Text, annotation.GetLocation());
                    annotation = byRef.ElementType;
                }
                type = binder.BindTypeSyntaxAndReport(annotation, refKindHint: RefKind.None);
            }
            else
            {
                var target = signature is not null && i < signature.Parameters.Length ? signature.Parameters[i] : null;
                var parameter = target ?? Infer(candidates, i);
                type = parameter?.Type ?? host.Returns.ErrorTypeSymbol;
                if (kind == RefKind.None && parameter is not null)
                    kind = parameter.RefKind;
                if (target is not null && type is TypeParameterSymbol generic)
                    binder.EnsureTypeParameterConstraintTypesResolved(ImmutableArray.Create(generic));
                if (target is null && type.TypeKind == TypeKind.Error)
                {
                    var name = DiagnosticName(input, i);
                    if (candidates.IsDefaultOrEmpty)
                        diagnostics.ReportLambdaParameterTypeCannotBeInferred(name, location);
                    else
                    {
                        suppressed ??= ImmutableArray.CreateBuilder<SuppressedLambdaDiagnostic>();
                        suppressed.Add(new SuppressedLambdaDiagnostic(name, location));
                    }
                }
            }

            var defaults = default(ParameterDefaults.Evaluation);
            if (optional || input.DefaultValue is not null)
                defaults = ParameterDefaults.Process(input.DefaultValue, type, DiagnosticName(input, i), location,
                    diagnostics, ref optional, context: binder);
            symbols.Add(new SourceParameterSymbol(LambdaBodyReplay.ParameterName(input, i), type, symbol, symbol.ContainingType,
                symbol.ContainingNamespace, [location], host.References(input), kind,
                defaults.HasExplicitDefaultValue, defaults.ExplicitDefaultValue,
                isMutable: kind is RefKind.Ref or RefKind.Out, scopedKind: ParameterSyntaxUtilities.GetScopedKind(input, type, diagnostics)));
        }
        symbol.SetParameters(symbols.MoveToImmutable());
        return suppressed?.ToImmutable() ?? [];
    }

    private static string DiagnosticName(ParameterSyntax input, int index) =>
        string.IsNullOrEmpty(input.Identifier.ValueText) ? $"parameter{index + 1}" : input.Identifier.ValueText;

    private static ParameterSymbol? Infer(ImmutableArray<NamedTypeSymbol> candidates, int index)
    {
        ParameterSymbol? inferred = null;
        foreach (var candidate in candidates)
        {
            if (candidate.GetDelegateInvokeMethod() is not { } invoke || index >= invoke.Parameters.Length)
                continue;
            var parameter = invoke.Parameters[index];
            if (inferred is not null && !SameParameter(inferred, parameter))
                return null;
            inferred ??= parameter;
        }
        return inferred;
    }

    internal static bool Matches(ImmutableArray<ParameterSymbol> inputs, ImmutableArray<ParameterSymbol> targets)
    {
        if (inputs.Length != targets.Length)
            return false;
        for (var i = 0; i < inputs.Length; i++)
            if (!SameParameter(inputs[i], targets[i]))
                return false;
        return true;
    }

    private static bool SameParameter(ParameterSymbol left, ParameterSymbol right) =>
        left.RefKind == right.RefKind && SymbolEqualityComparer.Default.Equals(left.Type, right.Type);
}
