using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private bool HasTruthOperatorPartner(OperatorDeclarationSyntax declaration, SyntaxKind partner, TypeSymbol operand, MethodBinder binder)
    {
        foreach (var reference in _containingType.DeclaringSyntaxReferences)
        {
            var owner = reference.GetSyntax();
            foreach (var member in owner.ChildNodes())
            {
                if (member is not OperatorDeclarationSyntax op || op.OperatorToken.Kind != partner ||
                    op.ParameterList.Parameters.Count != 1 || op.ParameterList.Parameters[0].TypeAnnotation is not { } annotation)
                    continue;

                var scope = owner == declaration.Parent ? binder : RequiredSemanticModel.GetOperatorSignatureBinder(owner);
                if (SymbolEqualityComparer.Default.Equals(ResolveTypeSyntaxForSignature(scope, annotation.Type, RefKind.None), operand))
                    return true;
            }
        }

        return false;
    }

    private void ValidateCheckedOperatorPair(
        BaseMethodDeclarationSyntax declaration,
        string ordinaryName,
        string operatorText,
        TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] parameters,
        MethodBinder binder,
        bool isStatic)
    {
        if (OperatorFacts.GetCheckedMetadataName(ordinaryName) is null)
        {
            _diagnostics.ReportCheckedOperatorNotSupported(operatorText, declaration.GetLocation());
            return;
        }

        // Inspect syntax to avoid recursively binding sibling methods.
        foreach (var reference in _containingType.DeclaringSyntaxReferences)
        {
            var owner = reference.GetSyntax();
            foreach (var member in owner.ChildNodes())
            {
                if (member is not BaseMethodDeclarationSyntax candidate ||
                    !IsOrdinaryPartner(candidate, declaration, ordinaryName))
                    continue;

                var syntax = candidate.ParameterList.Parameters;
                if (syntax.Count != parameters.Length || candidate.Modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword) != isStatic)
                    continue;

                var scope = owner == declaration.Parent ? binder : RequiredSemanticModel.GetOperatorSignatureBinder(owner);
                var result = candidate is OperatorDeclarationSyntax op
                    ? op.ReturnType : ((ConversionOperatorDeclarationSyntax)candidate).ReturnType;
                var type = result is null ? BindingRuntime.GetSpecialType(SpecialType.System_Unit)
                    : ResolveTypeSyntaxForSignature(scope, result.Type, RefKind.None);
                if (SymbolEqualityComparer.Default.Equals(returnType, type) && OperatorParametersMatch(scope, syntax, parameters))
                    return;
            }
        }

        _diagnostics.ReportCheckedOperatorPairRequired(operatorText, declaration.GetLocation());
    }

    private static bool IsOrdinaryPartner(BaseMethodDeclarationSyntax candidate, BaseMethodDeclarationSyntax declaration, string ordinaryName)
        => candidate switch
        {
            OperatorDeclarationSyntax op when declaration is OperatorDeclarationSyntax =>
                op.CheckedKeyword.Kind != SyntaxKind.CheckedKeyword &&
                OperatorFacts.TryGetUserDefinedOperatorInfo(op, out var info) && info.MetadataName == ordinaryName,
            ConversionOperatorDeclarationSyntax conversion when declaration is ConversionOperatorDeclarationSyntax =>
                conversion.CheckedKeyword.Kind != SyntaxKind.CheckedKeyword &&
                OperatorFacts.TryGetConversionOperatorMetadataName(conversion, out var name) && name == ordinaryName,
            _ => false
        };

    private bool OperatorParametersMatch(Binder scope, SeparatedSyntaxList<ParameterSyntax> syntax, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = syntax[i];
            var (type, refKind) = parameters[i];
            if (parameter.TypeAnnotation is not { } annotation || ParameterSyntaxUtilities.GetRefKind(parameter) != refKind ||
                !SymbolEqualityComparer.Default.Equals(type, ResolveParameterTypeSyntaxForSignature(scope, annotation.Type, refKind)))
                return false;
        }

        return true;
    }
}
