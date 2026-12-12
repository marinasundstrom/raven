using System.Collections.Immutable;

using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

public sealed class LockLoweringContractTests
{
    private sealed class Context : BoundTreeRewriter, ObjectCreationLoweringServices
    {
        public TypeSymbol UnitType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
        public NamedTypeSymbol Root { get; } = Named("Core", "System.Object");
        public List<BoundNode> Visits { get; } = [];
        public LocalSymbol? TemporaryLocal { get; private set; }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            Visits.Add(node!);
            return node;
        }

        public override BoundStatement VisitStatement(BoundStatement statement)
        {
            Visits.Add(statement);
            return statement;
        }

        public LocalSymbol Temporary(string name, TypeSymbol type, bool mutable)
        {
            Assert.Null(TemporaryLocal);
            Assert.False(mutable);
            TemporaryLocal = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(TemporaryLocal, "get_Type", type);
            return TemporaryLocal;
        }

        public BoundExpression ConvertValue(BoundExpression value, TypeSymbol type)
        {
            Assert.Same(Root, type);
            Assert.Same(TemporaryLocal, Assert.IsType<BoundLocalAccess>(value).Local);
            return value;
        }

        public MethodSymbol Method(string name)
        {
            Set(Root, "get_SpecialType", SpecialType.System_Object);
            Set(UnitType, "get_SpecialType", SpecialType.System_Unit);
            Set(UnitType, "get_IsValueType", true);
            Set(UnitType, "get_IsReferenceType", false);
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_IsStatic", true);
            Set(method, "get_IsAbstract", false);
            Set(method, "get_DeclaredAccessibility", Accessibility.Public);
            Set(method, "get_Arity", 0);
            Set(method, "get_ReturnType", UnitType);
            Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "gate");
            Set(parameter, "get_Type", Root);
            Set(parameter, "get_RefKind", RefKind.None);
            Set(method, "get_Parameters", ImmutableArray.Create(parameter));
            return method;
        }
    }

    private static NamedTypeSymbol Monitor(ImmutableArray<Symbol> enter, ImmutableArray<Symbol> exit)
    {
        var monitor = Named("Core", "System.Threading.Monitor");
        Set(monitor, "get_DeclaredAccessibility", Accessibility.Public);
        Set(monitor, "GetMembers", (Func<object?[]?, object?>)(args => (string)args![0]! switch
        {
            "Enter" => enter,
            "Exit" => exit,
            _ => ImmutableArray<Symbol>.Empty
        }));
        return monitor;
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_LockRequiresMonitorMethods() =>
        CheckLockContract(new DotNetRuntimeContract(CompilationOptions.DotNet));

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoCLR_CliLockRequiresMonitorMethods() =>
        CheckLockContract(new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR));

    private static void CheckLockContract(CliRuntimeContract contract)
    {
        var services = Make<RuntimeContractServices>(SymbolKind.Type, "services");
        Set(services, "GetTypeByMetadataName", null);
        Assert.Null(contract.ResolveLockMethods(services));

        var context = new Context();
        var enter = context.Method("Enter");
        var exit = context.Method("Exit");
        var result = Named("Core", "System.Void");
        Set(result, "get_SpecialType", SpecialType.System_Void);
        Set(enter, "get_ReturnType", result);
        Set(exit, "get_ReturnType", result);
        var monitor = Monitor([enter], [exit]);
        Set(services, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
            (string)args![0]! == "System.Threading.Monitor" ? monitor : null));
        var methods = contract.ResolveLockMethods(services);
        Assert.Same(enter, methods!.Enter);
        Assert.Same(exit, methods.Exit);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void MissingOrAmbiguousOperationsAreUnsupported()
    {
        var context = new Context();
        var enter = context.Method("Enter");
        var exit = context.Method("Exit");
        Assert.Null(LockMethods.Resolve(null));
        Assert.Null(LockMethods.Resolve(Monitor([], [exit])));
        Assert.Null(LockMethods.Resolve(Monitor([enter], [])));
        Assert.Null(LockMethods.Resolve(Monitor([enter, context.Method("Enter")], [exit])));
        Assert.Null(LockMethods.Resolve(Monitor([enter], [exit, context.Method("Exit")])));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("get_IsStatic", false)]
    [InlineData("get_IsAbstract", true)]
    [InlineData("get_Arity", 1)]
    [InlineData("get_DeclaredAccessibility", Accessibility.Private)]
    public void InvalidOverloadsDoNotCompeteWithTheRuntimeOperation(string member, object value)
    {
        var context = new Context();
        var enter = context.Method("Enter");
        var other = context.Method("Enter");
        var exit = context.Method("Exit");
        Set(other, member, value);
        Assert.Null(LockMethods.Resolve(Monitor([other], [exit])));
        var methods = LockMethods.Resolve(Monitor([other, enter], [exit]));
        Assert.Same(enter, methods!.Enter);
        Assert.Same(exit, methods.Exit);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void RejectsRefParametersAndUnexpectedResults()
    {
        var context = new Context();
        var enter = context.Method("Enter");
        var exit = context.Method("Exit");
        Set(enter.Parameters[0], "get_RefKind", RefKind.Ref);
        Assert.Null(LockMethods.Resolve(Monitor([enter], [exit])));
        Set(exit, "get_ReturnType", context.Root);
        Assert.Null(LockMethods.Resolve(Monitor([context.Method("Enter")], [exit])));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void VisitsGateOnceBeforeBodyAndCapturesItsOriginalType(bool block)
    {
        var context = new Context();
        var methods = new LockMethods(context.Method("Enter"), context.Method("Exit"));
        var gate = new BoundUnitExpression(Named("A", "Example.Gate"));
        BoundStatement body = new BoundExpressionStatement(new BoundUnitExpression(context.UnitType));
        if (block)
            body = new BoundBlockStatement([body]);

        new LockLowering(context, context).Lower(new BoundLockStatement(gate, body), methods);
        Assert.Collection(context.Visits, first => Assert.Same(gate, first), second => Assert.Same(body, second));
        Assert.Same(gate.Type, context.TemporaryLocal!.Type);
    }
}
