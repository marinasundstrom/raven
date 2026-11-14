namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionNamespaceTypeProvider
{
    bool UsesModuleDeclarations { get; }

    bool IsSelectedDeclaration(Symbol symbol);
}
