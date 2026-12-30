using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncProtectedRegionTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void SuspensionPreservesCompletionAndTheEnclosingScope(bool suspendCatch, bool suspendFinally)
    {
        var services = new Services();
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Run");
        Set(owner, "get_ReturnType", services.GetSpecialType(SpecialType.System_Threading_Tasks_Task));
        Set(owner, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(owner, "get_Locations", ImmutableArray<Location>.Empty);
        Set(owner, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(owner, "get_Arity", 0);
        Set(owner, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(owner, "get_MethodKind", MethodKind.Ordinary);
        var exception = services.GetSpecialType(SpecialType.System_Exception);
        var caught = Make<LocalSymbol>(SymbolKind.Local, "caught");
        Set(caught, "get_Type", exception);
        var pattern = new BoundDeclarationPattern(exception, new BoundSingleVariableDesignator(caught));
        var guard = new BoundLiteralExpression(BoundLiteralExpressionKind.TrueLiteral, true, services.GetSpecialType(SpecialType.System_Boolean));
        var handler = new BoundCatchClause(exception, caught, pattern, guard,
            new BoundBlockStatement([Effect(suspendCatch), new BoundThrowStatement(null)]));
        var cleanup = new BoundBlockStatement([Effect(suspendFinally)]);
        var region = new BoundTryStatement(new BoundBlockStatement([]), [handler], cleanup);
        var body = new BoundBlockStatement([region], introduceILScope: false);

        var rewritten = AsyncProtectedRegionLowerer.Rewrite(services, owner, body);

        Assert.False(rewritten.IntroduceILScope);
        Assert.Equal(suspendCatch || suspendFinally, BoundAwaitAnalysis.ContainsAwait(rewritten));
        Assert.Equal(suspendCatch || suspendFinally, AsyncProtectedExits.Collect(rewritten).HasReturn);
        Assert.Equal(suspendCatch || suspendFinally ? 1 : 0, services.DispatchLookups);
        Assert.False(AsyncRethrowRewriter.ContainsRethrow(rewritten));
    }

    private static BoundStatement Effect(bool suspend)
    {
        var type = Named("Core", "Value");
        BoundExpression expression = new BoundDefaultValueExpression(type);
        if (suspend)
        {
            expression = new BoundAwaitExpression(expression, type, type,
                Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"), Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
                Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));
        }
        return new BoundExpressionStatement(expression);
    }

    private sealed class Services : AsyncProtectedRegionServices
    {
        private readonly Dictionary<SpecialType, NamedTypeSymbol> _types = [];
        internal int DispatchLookups { get; private set; }
        public RuntimeIterationContract? RuntimeIterationContract => null;
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException();
        public bool HasRuntimeSelfContract => false;
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) => null;
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new InvalidOperationException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => new(isIdentity: ReferenceEquals(source, destination));

        public NamedTypeSymbol GetSpecialType(SpecialType kind)
        {
            if (_types.TryGetValue(kind, out var type))
                return type;

            type = Named("Core", kind.ToString());
            var reference = kind is SpecialType.System_Object or SpecialType.System_Exception or SpecialType.System_Threading_Tasks_Task;
            Set(type, "get_SpecialType", kind);
            Set(type, "get_IsNullable", false);
            Set(type, "get_IsValueType", !reference);
            Set(type, "get_IsReferenceType", reference);
            Set(type, "get_TypeKind", reference ? TypeKind.Class : TypeKind.Struct);
            Set(type, "get_EnumUnderlyingType", null);
            Set(type, "get_BaseType", null);
            Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
            _types.Add(kind, type);
            return type;
        }

        public NamedTypeSymbol GetTypeByMetadataName(string name)
        {
            Assert.Equal("System.Runtime.ExceptionServices.ExceptionDispatchInfo", name);
            DispatchLookups++;
            var type = Named("Core", name);
            Set(type, "get_IsNullable", false);
            Set(type, "get_IsValueType", false);
            Set(type, "get_IsReferenceType", true);
            Set(type, "get_EnumUnderlyingType", null);
            Set(type, "get_BaseType", GetSpecialType(SpecialType.System_Object));
            Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "GetMembers", new Func<object?[]?, object?>(args =>
            {
                if (args is not [string member] || member is not ("Capture" or "Throw"))
                    return ImmutableArray<Symbol>.Empty;
                var method = Make<MethodSymbol>(SymbolKind.Method, member);
                Set(method, "get_IsStatic", member == "Capture");
                Set(method, "get_ReturnType", member == "Capture" ? type : GetSpecialType(SpecialType.System_Unit));
                Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
                Set(method, "get_Parameters", member == "Capture"
                    ? ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "exception"))
                    : ImmutableArray<ParameterSymbol>.Empty);
                return ImmutableArray.Create<Symbol>(method);
            }));
            return type;
        }
    }
}
