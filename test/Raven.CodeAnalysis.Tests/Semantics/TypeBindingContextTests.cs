using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Host = Raven.CodeAnalysis.TypeBindingHost;
using BindingRuntime = Raven.CodeAnalysis.TypeBindingRuntime;

namespace Raven.CodeAnalysis.Tests;

public sealed class TypeBindingContextTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("int")]
    [InlineData("()")]
    public void BuiltInsSkipImportsAndSubstitutions(string source)
    {
        var (host, runtime) = Create();
        var builtIn = Named("Runtime", "BuiltIn");
        Set(runtime, "GetSpecialType", builtIn);
        ((IdentityProxy)host).Values.Remove("get_ContainingSymbol");
        Assert.Same(builtIn, ResolveTypeSyntax(host, Parse(source), null).ResolvedType);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ExplicitScopesAndPrecedenceReachNestedGenericArrayArguments(bool preferBinder)
    {
        var (host, runtime) = Create();
        var local = Parameter("T", 0);
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(owner, "get_TypeParameters", ImmutableArray.Create(local));
        Set(host, "get_ContainingSymbol", owner);
        var supplied = Named("Library", "Supplied");
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imports");
        var box = Definition("Box", 1);
        var closed = Named("Library", "Constructed");
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(box));
        Set(runtime, "GetTypeByMetadataName", null);
        Set(runtime, "IsRuntimeArrayShape", false);
        Set(box, "Construct", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(preferBinder ? local : supplied, Assert.Single((TypeSymbol[])args![0]!));
            return closed;
        }));
        Set(runtime, "CreateArrayTypeSymbol", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(closed, args![0]);
            Assert.Equal(1, args[1]);
            return array;
        }));

        var result = ResolveTypeSyntax(host, Parse("Box<T>[]"), new TypeResolutionOptions
        {
            ImportedScopesOverride = [scope],
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol> { ["T"] = supplied },
            SubstitutionPrecedence = preferBinder ? SubstitutionPrecedence.BinderWins : SubstitutionPrecedence.OptionsWin
        });

        Assert.Same(array, result.ResolvedType);
    }

    [Fact, Trait("Target", "Shared")]
    public void EmptyOverrideSkipsLocalAndNamespaceLookupButKeepsMetadataFallback()
    {
        var (host, runtime) = Create();
        var definition = Definition("Library.Box", 1);
        var queries = new List<string>();
        Set(runtime, "GetTypeByMetadataName", new Func<object?[]?, object?>(args =>
        {
            var name = (string)args![0]!;
            queries.Add(name);
            return name == "Library.Box`1" ? definition : null;
        }));

        var result = ResolveTypeSyntax(host, Parse("Library.Box<>"), new TypeResolutionOptions { ImportedScopesOverride = [] });
        Assert.Same(definition, result.ResolvedType);
        Assert.Equal(new[] { "Library", "Library.Box`1" }, queries);
    }

    [Fact, Trait("Target", "Shared")]
    public void DefaultScopeResolvesAnImportedTypeAfterLocalLookupMisses()
    {
        var (host, runtime) = CreateRoot();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imported");
        var definition = Definition("Item", 0);
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(definition));
        Set(host, "get_TypeScopeImports", new[] { scope });
        Set(host, "LookupType", null);
        Set(runtime, "get_GlobalNamespace", scope);
        Set(runtime, "GetTypeByMetadataName", null);
        ((IdentityProxy)scope).ReadOnce.Add("GetMembers");
        Assert.Same(definition, ResolveTypeSyntax(host, Parse("Item"), null).ResolvedType);
    }

    [Fact, Trait("Target", "Shared")]
    public void SuppressedCompletionDeclaresOnlyTheRequestedMemberAndUsesMetadataOnlyLookup()
    {
        var (host, runtime) = CreateRoot();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var canonical = Definition("Library.Item", 0);
        Set(host, "ResolveNamespace", scope);
        Set(host, "get_SymbolLookup", new CompilationSymbolLookup(runtime));
        Set(runtime, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", true);
        Set(runtime, "get_SourceGlobalNamespace", null);
        Set(runtime, "get_ReferencedAssemblySymbols", ImmutableArray<AssemblySymbol>.Empty);
        Set(runtime, "DeclareIndexedSourceType", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(scope, args![0]);
            Assert.Equal("Item", args[1]);
            Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(Definition("Library.Item", 0)));
            return null;
        }));
        Set(runtime, "TryGetMetadataReferenceTypeByMetadataName", canonical);

        Assert.Same(canonical, ResolveTypeSyntax(host, Parse("Library.Item"), null).ResolvedType);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrProjectionResolvesItsStructuralOperandInTheSameContext()
    {
        var (host, runtime) = Create();
        var integer = Named("Runtime", "Int32");
        Set(runtime, "get_SupportsFunctionReturnTypeProjection", true);
        Set(runtime, "GetSpecialType", integer);
        Set(runtime, "CreateFunctionTypeSymbol", new Func<object?[]?, object?>(args =>
        {
            Assert.Empty((TypeSymbol[])args![0]!);
            Assert.Same(integer, args[1]);
            return new StructuralFunctionTypeSymbol([], [], integer, Named("Runtime", "Object"));
        }));

        var result = ResolveTypeSyntax(host, Parse("ReturnType<() -> int>"), new TypeResolutionOptions { ImportedScopesOverride = [] });
        Assert.Same(integer, result.ResolvedType);
    }

    private static (Host, BindingRuntime) CreateRoot()
    {
        var (host, runtime) = Create();
        Set(host, "get_Compilation", runtime);
        Set(host, "get_ParentTypeScope", null);
        Set(host, "get_DeclaredNamespace", null);
        Set(host, "get_TypeScopeImports", null);
        return (host, runtime);
    }

    private static (Host, BindingRuntime) Create()
    {
        var host = Make<Host>(SymbolKind.Assembly, "Binder");
        var runtime = Make<BindingRuntime>(SymbolKind.Assembly, "Compilation");
        Set(host, "get_Runtime", runtime);
        ((IdentityProxy)host).ReadOnce.Add("get_Runtime");
        Set(runtime, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        Set(runtime, "get_AllowNullableValueTypes", true);
        Set(runtime, "get_ErrorTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Set(runtime, "NormalizeResolvedTypeForTarget", new Func<object?[]?, object?>(args =>
            ((TypeSymbol)args![0]!, (NamedTypeSymbol?)args[1])));
        return (host, runtime);
    }

    private static NamedTypeSymbol Definition(string name, int arity)
    {
        var type = Named("Library", name);
        Set(type, "get_Arity", arity);
        Set(type, "get_ConstructedFrom", null);
        return type;
    }

    private static TypeSyntax Parse(string text)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(text))), true);
        var syntax = Assert.IsAssignableFrom<TypeSyntax>(parser.ParseTypeName().CreateRed());
        Assert.Empty(parser.Diagnostics);
        return syntax;
    }
}
