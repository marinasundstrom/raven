using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class RuntimeAsyncContractTests
{
    [Theory]
    [InlineData(SpecialType.System_Threading_Tasks_Task, "System.Threading.Tasks.Task")]
    [InlineData(SpecialType.System_Threading_Tasks_Task_T, "System.Threading.Tasks.Task`1")]
    public void TaskUsesSpecialTypeIdentity(SpecialType kind, string expected)
    {
        var alias = Named("Core", "Alias");
        Set(alias, "get_IsNullable", false);
        Set(alias, "get_SpecialType", kind);
        Assert.Equal(expected, DotNetRuntimeAsync.DirectAwaitParameter(alias));
    }

    [Theory]
    [InlineData("System.Threading.Tasks.ValueTask", true)]
    [InlineData("System.Threading.Tasks.ValueTask`1", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredTaskAwaitable", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable`1", true)]
    [InlineData("System.Threading.Tasks.Task", false)]
    [InlineData("Example.ValueTask", false)]
    [InlineData("System.Threading.Tasks.ValueTask`2", false)]
    public void DirectAwaitUsesOriginalDefinition(string name, bool direct)
    {
        var definition = Named("Core", name);
        var constructed = Named("Core", "Constructed");
        Set(constructed, "get_IsNullable", false);
        Set(constructed, "get_OriginalDefinition", definition);
        Assert.Equal(direct ? name : null, DotNetRuntimeAsync.DirectAwaitParameter(constructed));
    }

    [Fact]
    public void DirectAwaitKeepsItsIdentityWithoutLookingUpSuspensionHelpers()
    {
        var services = new Services();
        var rewriter = new RuntimeAsyncLowerer(services, Make<MethodSymbol>(SymbolKind.Method, "Owner"));
        var node = services.Await(services.GetSpecialType(SpecialType.System_Threading_Tasks_Task), "TaskAwaiter", true);
        Assert.Same(node, rewriter.VisitAwaitExpression(node));
        Assert.Equal(0, services.Lookups);
    }

    [Fact]
    public void CustomAwaitersReuseDefinitionsButConstructForEachAwaiterType()
    {
        var services = new Services();
        var rewriter = new RuntimeAsyncLowerer(services, Make<MethodSymbol>(SymbolKind.Method, "Owner"));
        var custom = Named("App", "Custom");
        Set(custom, "get_IsNullable", false);
        foreach (var (name, critical) in new[] { ("A", false), ("B", true), ("C", false), ("D", true) })
        {
            var node = services.Await(custom, name, critical);
            var rewritten = Assert.IsAssignableFrom<BoundExpression>(rewriter.VisitAwaitExpression(node));
            Assert.Same(node.ResultType, rewritten.Type);
        }

        Assert.Equal(1, services.Lookups);
        Assert.Equal(["AwaitAwaiter", "UnsafeAwaitAwaiter"], services.Definitions);
        Assert.Equal(["AwaitAwaiter:A", "UnsafeAwaitAwaiter:B", "AwaitAwaiter:C", "UnsafeAwaitAwaiter:D"], services.Constructions);
    }

    internal sealed class Services : RuntimeAsyncServices
    {
        private readonly Dictionary<SpecialType, NamedTypeSymbol> _types = [];
        internal int Lookups { get; private set; }
        internal List<string> Definitions { get; } = [];
        internal List<string> Constructions { get; } = [];
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException();

        public NamedTypeSymbol GetSpecialType(SpecialType kind)
        {
            if (!_types.TryGetValue(kind, out var type))
            {
                type = Named("Core", kind.ToString());
                Set(type, "get_SpecialType", kind);
                Set(type, "get_IsNullable", false);
                Set(type, "get_IsValueType", kind != SpecialType.System_Threading_Tasks_Task);
                Set(type, "get_EnumUnderlyingType", null);
                _types.Add(kind, type);
            }
            return type;
        }

        public NamedTypeSymbol GetTypeByMetadataName(string name)
        {
            Assert.Equal("System.Runtime.CompilerServices.AsyncHelpers", name);
            Lookups++;
            var helpers = Named("Core", name);
            Set(helpers, "GetMembers", new Func<object?[]?, object?>(args =>
            {
                var helperName = (string)args![0]!;
                Definitions.Add(helperName);
                var method = Method(helperName, GetSpecialType(SpecialType.System_Unit));
                Set(method, "get_IsStatic", true);
                Set(method, "get_Arity", 1);
                Set(method, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "awaiter")));
                Set(method, "Construct", new Func<object?[]?, object?>(arguments =>
                {
                    var type = Assert.Single((TypeSymbol[])arguments![0]!);
                    Constructions.Add($"{helperName}:{type.Name}");
                    return method;
                }));
                return ImmutableArray.Create<Symbol>(method);
            }));
            return helpers;
        }

        internal BoundAwaitExpression Await(NamedTypeSymbol input, string name, bool critical)
        {
            var awaiter = Named("App", name);
            Set(awaiter, "get_IsValueType", true);
            Set(awaiter, "get_AllInterfaces", critical
                ? ImmutableArray.Create(Named("Core", "System.Runtime.CompilerServices.ICriticalNotifyCompletion"))
                : ImmutableArray<NamedTypeSymbol>.Empty);
            var completed = Make<PropertySymbol>(SymbolKind.Property, "IsCompleted");
            Set(completed, "get_Type", GetSpecialType(SpecialType.System_Boolean));
            var result = GetSpecialType(SpecialType.System_Int32);
            return new BoundAwaitExpression(new BoundDefaultValueExpression(input), result, awaiter,
                Method("GetAwaiter", awaiter), Method("GetResult", result), completed);
        }

        private static MethodSymbol Method(string name, TypeSymbol result)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ReturnType", result);
            return method;
        }
    }
}
