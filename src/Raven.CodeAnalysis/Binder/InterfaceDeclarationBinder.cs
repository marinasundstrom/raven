using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class InterfaceDeclarationBinder : TypeDeclarationBinder
{
    public InterfaceDeclarationBinder(Binder parent, INamedTypeSymbol containingType, InterfaceDeclarationSyntax syntax)
        : base(parent, containingType, syntax)
    {
        if (syntax.TypeParameterList?.Parameters.Any(parameter => parameter.Identifier.ValueText == "Self") == true)
            return;
        var seenReceiver = false;
        foreach (var clause in syntax.ConstraintClauses)
        {
            if (clause.TypeParameter.Identifier.ValueText != "Self")
                continue;
            if (!Compilation.HasNativeSelfContract || seenReceiver ||
                clause.Constraints.Count != 1 || clause.Constraints[0] is not StructConstraintSyntax)
                Diagnostics.ReportInvalidSelfReceiverConstraint(clause.GetLocation());
            seenReceiver = true;
        }
    }
}
