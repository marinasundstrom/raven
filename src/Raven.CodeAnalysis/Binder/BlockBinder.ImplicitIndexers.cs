using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ImplicitIndexServices
{
    PropertySymbol? ImplicitIndexServices.OrdinaryIndexer(TypeSymbol type, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter, out BoundExpression[] converted) =>
        ResolveIndexer(type, arguments, syntax, setter, out converted, getter);

    bool ImplicitIndexServices.IsIndex(TypeSymbol type) => SymbolEqualityComparer.Default.Equals(type, GetIndexType());

    TypeSymbol ImplicitIndexServices.IntegerType => Compilation.GetSpecialType(SpecialType.System_Int32);

    bool ImplicitIndexServices.Accessible(Symbol symbol) => IsSymbolAccessible(symbol);

    LocalSymbol ImplicitIndexServices.IndexTemp(TypeSymbol type, SyntaxNode syntax) =>
        CreateTempLocal("indexLocation", type, syntax);

    private BoundIndexerAccessExpression CreateIndexerAccess(BoundExpression receiver, IndexerResolution resolution,
        PropertySymbol indexer, SyntaxNode syntax)
    {
        var converted = ConvertExtensionIndexerReceiver(receiver, indexer, syntax);
        return ImplicitIndexBinding.Access(this, converted, receiver.Type!, resolution, indexer, syntax);
    }
}
