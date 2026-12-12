namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal SpecialType GetSourceCoreSpecialType(NamedTypeSymbol type)
        => GetSourceCoreSpecialType(_target.RuntimeContract, type);

    internal bool UsesSourceObjectRoot => _target.RuntimeContract.UsesSourceObjectRoot;

    internal bool IsSourceObjectRoot(NamedTypeSymbol type)
        => UsesSourceObjectRoot && IsSelectedObjectRoot(type);

    internal string? GetSourceObjectRootError()
    {
        if (!UsesSourceObjectRoot)
            return null;

        EnsureSourceDeclarationsComplete();
        return ValidateSourceObjectRoot();
    }

    private void SelectSourceObjectRoot()
    {
        if (UsesSourceObjectRoot && !_sourceTypeDeclarationsDeclared)
            BindSourceObjectRoot(Assembly);
    }
}
