using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : IndexerAccessServices
{
    IndexerResolution ImplicitIndexServices.OrdinaryIndexer(TypeSymbol type, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter) =>
        IndexerOverloadResolution.Resolve(this, type, arguments, syntax, setter, getter);

    bool ImplicitIndexServices.IsIndex(TypeSymbol type) => SymbolEqualityComparer.Default.Equals(type, GetIndexType());

    TypeSymbol ImplicitIndexServices.IntegerType => Compilation.GetSpecialType(SpecialType.System_Int32);

    bool IndexerAccessibility.Accessible(Symbol symbol) => IsSymbolAccessible(symbol);

    LocalSymbol ImplicitIndexServices.IndexTemp(TypeSymbol type, SyntaxNode syntax) =>
        CreateTempLocal("indexLocation", type, syntax);
}
