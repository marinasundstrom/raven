using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ConstantPatternServices
{
    TypeSymbol ConstantPatternServices.NullType => Compilation.NullTypeSymbol;

    bool ConstantPatternServices.HasConversion(TypeSymbol source, TypeSymbol target)
        => Compilation.ClassifyConversion(source, target).Exists;

    TypeSymbol ConstantPatternServices.ResolveQualifier(TypeSyntax syntax)
        => BindTypeSyntaxAndReport(syntax);

    BoundExpression ConstantPatternServices.ResolveValue(MemberPatternPathSyntax path, TypeSymbol target)
        => ImplicitMemberBinding.Resolve(this, path.Identifier, null, target, allowEventAccess: false);
}
