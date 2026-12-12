namespace Raven.CodeAnalysis;

public partial class Compilation : SourceTypeDeclarationServices
{
    void SourceTypeDeclarationServices.EnsureSourceDeclarationsComplete() => EnsureSourceDeclarationsComplete();

    SpecialType SourceTypeDeclarationServices.GetSourceTypeSpecialType(NamedTypeSymbol type)
        => GetSourceTypeSpecialType(_target.RuntimeContract, type);

    NamedTypeSymbol? SourceTypeDeclarationServices.GetArrayShape(NamedTypeSymbol sourceType, ArrayTypeSymbol array)
        => GetArrayShape(this, sourceType, array);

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
