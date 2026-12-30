using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class UseDisposalContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SynchronousInterfaceResolvesRegardlessOfAsyncPreference(bool preferAsync)
    {
        var services = new Services();
        var (type, method) = Protocol("IDisposable");
        services.Types[("System.IDisposable", null)] = type;
        Assert.True(UseDisposalUtilities.SupportsUseDisposal(services, type, preferAsync));
        Assert.True(UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, preferAsync, out var selected, out var useAwait));
        Assert.Same(method, selected);
        Assert.False(useAwait);
    }

    [Theory]
    [InlineData("valid", true)]
    [InlineData("static", false)]
    [InlineData("generic", false)]
    [InlineData("private", false)]
    [InlineData("parameters", false)]
    [InlineData("return", false)]
    public void ConfiguredProtocolEnforcesItsMethodContract(string mutation, bool valid)
    {
        var services = new Services { DisposalContract = new("Native.Core", "Native.Disposable") };
        var (type, method) = Protocol("Disposable");
        services.Types[("Native.Disposable", "Native.Core")] = type;
        switch (mutation)
        {
            case "static": Set(method, "get_IsStatic", true); break;
            case "generic": Set(method, "get_IsGenericMethod", true); break;
            case "private": Set(method, "get_DeclaredAccessibility", Accessibility.Private); break;
            case "parameters": Set(method, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "p"))); break;
            case "return": Set(method.ReturnType, "get_SpecialType", SpecialType.System_Int32); break;
        }
        Assert.Equal(valid, UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, true, out var selected, out var useAwait));
        Assert.Same(valid ? method : null, selected);
        Assert.False(useAwait);
        Assert.Equal(new[] { ("Native.Disposable", (string?)"Native.Core") }, services.Lookups);
        Assert.Equal("Native.Disposable", UseDisposalUtilities.GetExpectedUseTargetDisplay(services, true));
    }

    [Fact]
    public void ErrorTypeDoesNotRequestRuntimeTypes()
    {
        var services = new Services();
        var type = Make<TypeSymbol>(SymbolKind.Type, "error", TypeKind.Error);
        Assert.False(UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, true, out var method, out var useAwait));
        Assert.Null(method);
        Assert.False(useAwait);
        Assert.Empty(services.Lookups);
    }

    [Fact]
    public void MissingRuntimeTypesUseTheDefaultDiagnosticName()
    {
        var services = new Services();
        Assert.Equal("IDisposable", UseDisposalUtilities.GetExpectedUseTargetDisplay(services, true));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AsyncInterfaceRequiresAnAwaitableReturn(bool validAwaiter)
    {
        var services = new Services();
        var (type, method) = Protocol("IAsyncDisposable");
        services.Types[("System.IAsyncDisposable", null)] = type;
        var result = Make<TypeSymbol>(SymbolKind.Type, "Task", TypeKind.Struct);
        var awaiter = Make<TypeSymbol>(SymbolKind.Type, "Awaiter", TypeKind.Struct);
        var getAwaiter = Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter");
        Set(getAwaiter, "get_IsStatic", false);
        Set(getAwaiter, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(getAwaiter, "get_ReturnType", awaiter);
        var completed = Make<PropertySymbol>(SymbolKind.Property, "IsCompleted");
        var boolean = Make<TypeSymbol>(SymbolKind.Type, "bool", TypeKind.Struct);
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(completed, "get_IsStatic", false);
        Set(completed, "get_Type", boolean);
        var getResult = Make<MethodSymbol>(SymbolKind.Method, "GetResult");
        Set(getResult, "get_IsStatic", false);
        Set(getResult, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var voidType = Make<TypeSymbol>(SymbolKind.Type, "void", TypeKind.Struct);
        Set(voidType, "get_SpecialType", SpecialType.System_Void);
        Set(voidType, "get_IsValueType", true);
        Set(getResult, "get_ReturnType", voidType);
        Set(result, "get_IsValueType", true);
        Set(awaiter, "get_IsValueType", true);
        Set(type, "get_IsValueType", false);
        Set(result, "GetMembers", validAwaiter ? ImmutableArray.Create<Symbol>(getAwaiter) : ImmutableArray<Symbol>.Empty);
        Set(awaiter, "GetMembers", (Func<object?[]?, object?>)(args =>
            ImmutableArray.Create<Symbol>((string)args![0]! == "IsCompleted" ? completed : getResult)));
        Set(method, "get_ReturnType", result);
        Assert.Equal(validAwaiter, UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, true, out var selected, out var useAwait));
        Assert.Same(validAwaiter ? method : null, selected);
        Assert.Equal(validAwaiter, useAwait);
        var receiver = new BoundUnitExpression(type);
        var ordinary = UseDisposalUtilities.CreateDisposeInvocationExpression(services, receiver, method, true);
        var blocking = UseDisposalUtilities.CreateBlockingDisposeInvocationExpression(services, receiver, method, true);
        if (validAwaiter)
        {
            var awaited = Assert.IsType<BoundAwaitExpression>(ordinary);
            Assert.Same(services.Unit, awaited.ResultType);
            Assert.Same(getAwaiter, awaited.GetAwaiterMethod);
            var resultCall = Assert.IsType<BoundInvocationExpression>(blocking);
            Assert.Same(getResult, resultCall.Method);
            Assert.True(resultCall.RequiresReceiverAddress);
            var awaiterCall = Assert.IsType<BoundInvocationExpression>(resultCall.Receiver);
            Assert.Same(getAwaiter, awaiterCall.Method);
            Assert.True(awaiterCall.RequiresReceiverAddress);
        }
        else
        {
            Assert.Same(method, Assert.IsType<BoundInvocationExpression>(ordinary).Method);
            Assert.Same(method, Assert.IsType<BoundInvocationExpression>(blocking).Method);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BlockingSynchronousCallPreservesReceiverAddressRequirement(bool valueType)
    {
        var services = new Services();
        var (type, method) = Protocol("IDisposable");
        Set(type, "get_IsValueType", valueType);
        var receiver = new BoundUnitExpression(type);
        var ordinary = Assert.IsType<BoundInvocationExpression>(UseDisposalUtilities.CreateDisposeInvocationExpression(services, receiver, method, false));
        var blocking = Assert.IsType<BoundInvocationExpression>(UseDisposalUtilities.CreateBlockingDisposeInvocationExpression(services, receiver, method, false));
        Assert.Same(receiver, ordinary.Receiver);
        Assert.Same(method, blocking.Method);
        Assert.Same(receiver, blocking.Receiver);
        Assert.Empty(blocking.Arguments);
        Assert.False(ordinary.RequiresReceiverAddress);
        Assert.Equal(valueType, blocking.RequiresReceiverAddress);
    }

    internal static (NamedTypeSymbol Type, MethodSymbol Method) Protocol(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Interface);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Dispose");
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var result = Make<TypeSymbol>(SymbolKind.Type, "unit", TypeKind.Struct);
        Set(result, "get_SpecialType", SpecialType.System_Unit);
        Set(result, "get_IsValueType", true);
        Set(method, "get_ReturnType", result);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(method));
        return (type, method);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    public void GroupedResourcesProtectLaterAcquisitionsAndDisposeInReverse(int value)
    {
        var mode = (UseDisposalMode)value;
        var services = new Services();
        var (type, method) = Protocol("IDisposable");
        services.Types[("System.IDisposable", null)] = type;
        Set(type, "get_IsReferenceType", false);
        Set(type, "get_IsValueType", true);
        var first = Local("first", type);
        var second = Local("second", type);
        var other = Local("other", type);
        var before = new BoundBlockStatement([]);
        var after = new BoundBlockStatement([]);
        var a = new BoundVariableDeclarator(first, null);
        var b = new BoundVariableDeclarator(second, null);
        var declaration = new BoundLocalDeclarationStatement([a, b], true);
        var scope = new UseDeclarationLowering(services, mode).Rewrite([before, declaration, after], [first, other, second]);

        Assert.Same(other, Assert.Single(scope.LocalsToDispose));
        Assert.Same(before, scope.Statements[0]);
        var inner = CheckLifetime(scope.Statements.Skip(1), a);
        var body = CheckLifetime(inner, b);
        Assert.Same(after, Assert.Single(body));

        IEnumerable<BoundStatement> CheckLifetime(IEnumerable<BoundStatement> statements, BoundVariableDeclarator resource)
        {
            var acquisition = Assert.IsType<BoundLocalDeclarationStatement>(statements.First());
            Assert.Same(resource, Assert.Single(acquisition.Declarators));
            Assert.False(acquisition.IsUsing);
            var lifetime = Assert.IsType<BoundTryStatement>(statements.Last());
            Assert.Equal(mode == UseDisposalMode.Await, lifetime.Kind == BoundTryStatementKind.UsingLifetime);
            var cleanup = Assert.IsType<BoundExpressionStatement>(Assert.Single(lifetime.FinallyBlock!.Statements));
            var call = Assert.IsType<BoundInvocationExpression>(cleanup.Expression);
            Assert.Same(resource.Local, Assert.IsType<BoundLocalAccess>(call.Receiver).Local);
            Assert.Same(method, call.Method);
            return lifetime.TryBlock.Statements;
        }
    }

    [Theory]
    [InlineData((int)UseDisposalMode.Synchronous)]
    [InlineData((int)UseDisposalMode.Await)]
    [InlineData((int)UseDisposalMode.Blocking)]
    public void ReferenceCleanupTestsNullWithoutBindingAnOperator(int mode)
    {
        var services = new Services();
        var (type, method) = Protocol("IDisposable");
        services.Types[("System.IDisposable", null)] = type;
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsValueType", false);
        var local = Local("resource", type);
        var cleanup = new UseDeclarationLowering(services, (UseDisposalMode)mode)
            .Cleanup(new BoundVariableDeclarator(local, null));
        var guard = Assert.IsType<BoundIfStatement>(cleanup);
        var test = Assert.IsType<BoundIsPatternExpression>(guard.Condition);
        Assert.Same(local, Assert.IsType<BoundLocalAccess>(test.Expression).Local);
        var constant = Assert.IsType<BoundConstantPattern>(Assert.IsType<BoundNotPattern>(test.Pattern).Pattern);
        Assert.Same(services.NullTypeSymbol, Assert.IsType<BoundLiteralExpression>(constant.Expression).Type);
        var body = Assert.IsType<BoundBlockStatement>(guard.ThenNode);
        var call = Assert.IsType<BoundExpressionStatement>(Assert.Single(body.Statements));
        Assert.Same(method, Assert.IsType<BoundInvocationExpression>(call.Expression).Method);
    }

    [Fact]
    public void OrdinaryDeclarationsReuseTheOriginalScope()
    {
        var local = Local("other", new Services().Unit);
        ImmutableArray<BoundStatement> statements = [new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)])];
        ImmutableArray<LocalSymbol> locals = [local];
        var scope = new UseDeclarationLowering(new Services(), UseDisposalMode.Synchronous).Rewrite(statements, locals);
        Assert.True(statements == scope.Statements);
        Assert.True(locals == scope.LocalsToDispose);
    }

    [Fact]
    public void FixedCleanupClearsThePinWithoutResolvingDisposal()
    {
        var services = new Services();
        var pinned = Local("pin", services.Unit);
        var item = new BoundVariableDeclarator(Local("pointer", services.Unit), null, fixedPinnedLocal: pinned);
        var cleanup = new UseDeclarationLowering(services, UseDisposalMode.Synchronous).Cleanup(item);
        var assignment = Assert.IsType<BoundAssignmentStatement>(cleanup);
        Assert.Same(pinned, Assert.IsType<BoundLocalAssignmentExpression>(assignment.Expression).Local);
        Assert.Empty(services.Lookups);
    }

    private static LocalSymbol Local(string name, TypeSymbol type)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", type);
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        Set(local, "get_Locations", ImmutableArray<Location>.Empty);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return local;
    }

    internal sealed class Services : UseLoweringServices
    {
        public NamedTypeSymbol UnitTypeSymbol => Unit;
        public TypeSymbol NullTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        public TypeSymbol ErrorTypeSymbol => throw new NotSupportedException();
        public RuntimeDisposalContract? DisposalContract { get; init; }
        internal Dictionary<(string Name, string? Assembly), NamedTypeSymbol> Types { get; } = new();
        internal List<(string Name, string? Assembly)> Lookups { get; } = new();
        public NamedTypeSymbol? GetDisposalType(string metadataName, string? assemblyName = null)
        {
            Lookups.Add((metadataName, assemblyName));
            return Types.GetValueOrDefault((metadataName, assemblyName));
        }
        internal NamedTypeSymbol Unit { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "unit", TypeKind.Struct);
        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
            => specialType switch
            {
                SpecialType.System_Unit => Unit,
                SpecialType.System_Boolean => Make<NamedTypeSymbol>(SymbolKind.Type, "bool", TypeKind.Struct),
                _ => Make<NamedTypeSymbol>(SymbolKind.Type, "missing", TypeKind.Error)
            };
    }
}
