using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class AwaitablePatternContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullAndErrorInputsReportAwaiterTypeError(bool errorType)
    {
        TypeSymbol? type = errorType ? Make<TypeSymbol>(SymbolKind.Type, "error", TypeKind.Error) : null;
        Assert.False(AwaitablePattern.TryFind(type, null, out var info, out var failure, out var awaiter));
        Assert.Equal(AwaitablePatternFailure.AwaiterTypeError, failure);
        Assert.Null(awaiter);
        Assert.Equal(default, info);
    }

    [Theory]
    [InlineData("GetAwaiter", (int)AwaitablePatternFailure.GetAwaiterMissing)]
    [InlineData("IsCompleted", (int)AwaitablePatternFailure.IsCompletedMissing)]
    [InlineData("GetResult", (int)AwaitablePatternFailure.GetResultMissing)]
    public void InaccessibleMembersReportTheOwningStage(string rejected, int expected)
    {
        var fixture = new Fixture();
        Assert.False(AwaitablePattern.TryFind(fixture.Input, member => member.Name != rejected,
            out var info, out var failure, out var awaiter));
        Assert.Equal((AwaitablePatternFailure)expected, failure);
        Assert.Equal(default, info);
        Assert.Same(rejected == "GetAwaiter" ? null : fixture.Awaiter, awaiter);
    }

    [Fact]
    public void SuccessfulDiscoveryPreservesMemberIdentitiesAndOrder()
    {
        var fixture = new Fixture();
        var visited = new List<Symbol>();
        Assert.True(AwaitablePattern.TryFind(fixture.Input, member => { visited.Add(member); return true; },
            out var info, out var failure, out var awaiter));
        Assert.Equal(AwaitablePatternFailure.None, failure);
        Assert.Same(fixture.Awaiter, awaiter);
        Assert.Same(fixture.GetAwaiter, info.GetAwaiterMethod);
        Assert.Same(fixture.IsCompleted, info.IsCompletedProperty);
        Assert.Same(fixture.GetResult, info.GetResultMethod);
        Assert.Same(fixture.Awaiter, info.AwaiterType);
        Assert.Equal(new Symbol[] { fixture.GetAwaiter, fixture.IsCompleted, fixture.GetResult }, visited);
        Assert.True(AwaitablePattern.TryFind(fixture.Input, null, out var unrestricted, out _, out _));
        Assert.Equal(info, unrestricted);
        Assert.True(info == unrestricted);
        Assert.False(info != unrestricted);
        Assert.Equal(info.GetHashCode(), unrestricted.GetHashCode());
    }

    [Theory]
    [InlineData("GetAwaiter")]
    [InlineData("IsCompleted")]
    [InlineData("GetResult")]
    public void StaticMembersAreRejectedBeforeAccessibilityIsConsulted(string memberName)
    {
        var fixture = new Fixture();
        var member = fixture.Member(memberName);
        Set(member, "get_IsStatic", true);
        Assert.False(AwaitablePattern.TryFind(fixture.Input, symbol =>
        {
            Assert.NotSame(member, symbol);
            return true;
        }, out _, out _, out _));
    }

    [Fact]
    public void NonBooleanCompletionPropertyIsRejected()
    {
        var fixture = new Fixture();
        Set(fixture.Boolean, "get_SpecialType", SpecialType.System_Int32);
        Assert.False(AwaitablePattern.TryFind(fixture.Input, null, out _, out var failure, out _));
        Assert.Equal(AwaitablePatternFailure.IsCompletedMissing, failure);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingOrErrorAwaiterReturnTypeIsReported(bool errorType)
    {
        var fixture = new Fixture();
        TypeSymbol? result = errorType ? Make<TypeSymbol>(SymbolKind.Type, "error", TypeKind.Error) : null;
        Set(fixture.GetAwaiter, "get_ReturnType", result);
        Assert.False(AwaitablePattern.TryFind(fixture.Input, null, out _, out var failure, out var awaiter));
        Assert.Equal(AwaitablePatternFailure.AwaiterTypeError, failure);
        Assert.Same(result, awaiter);
    }

    [Fact]
    public void ValueRecordDistinguishesMemberSelections()
    {
        var fixture = new Fixture();
        var first = new AwaitablePatternInfo(fixture.GetAwaiter, fixture.IsCompleted, fixture.GetResult);
        var otherResult = Make<MethodSymbol>(SymbolKind.Method, "OtherResult");
        var second = new AwaitablePatternInfo(fixture.GetAwaiter, fixture.IsCompleted, otherResult);
        Assert.NotEqual(first, second);
        Assert.True(first != second);
    }

    [Theory]
    [InlineData("GetAwaiter")]
    [InlineData("GetResult")]
    public void MethodsWithParametersAreRejected(string memberName)
    {
        var fixture = new Fixture();
        Set(fixture.Member(memberName), "get_Parameters",
            ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "argument")));
        Assert.False(AwaitablePattern.TryFind(fixture.Input, null, out _, out var failure, out _));
        Assert.Equal(memberName == "GetAwaiter" ? AwaitablePatternFailure.GetAwaiterMissing : AwaitablePatternFailure.GetResultMissing, failure);
    }

    [Theory]
    [InlineData("getAwaiterMethod")]
    [InlineData("isCompletedProperty")]
    [InlineData("getResultMethod")]
    [InlineData("ReturnType")]
    public void ValueRecordRetainsConstructorValidation(string missing)
    {
        var fixture = new Fixture();
        if (missing == "ReturnType")
            Set(fixture.GetAwaiter, "get_ReturnType", null);
        var exception = Assert.Throws<ArgumentNullException>(() => new AwaitablePatternInfo(
            missing == "getAwaiterMethod" ? null! : fixture.GetAwaiter,
            missing == "isCompletedProperty" ? null! : fixture.IsCompleted,
            missing == "getResultMethod" ? null! : fixture.GetResult));
        Assert.Equal(missing, exception.ParamName);
    }

    internal sealed class Fixture
    {
        internal TypeSymbol Input { get; } = Make<TypeSymbol>(SymbolKind.Type, "Input", TypeKind.Class);
        internal TypeSymbol Awaiter { get; } = Make<TypeSymbol>(SymbolKind.Type, "Awaiter", TypeKind.Struct);
        internal TypeSymbol Boolean { get; } = Make<TypeSymbol>(SymbolKind.Type, "Boolean", TypeKind.Struct);
        internal MethodSymbol GetAwaiter { get; } = Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter");
        internal PropertySymbol IsCompleted { get; } = Make<PropertySymbol>(SymbolKind.Property, "IsCompleted");
        internal MethodSymbol GetResult { get; } = Make<MethodSymbol>(SymbolKind.Method, "GetResult");

        internal Fixture()
        {
            Set(Boolean, "get_SpecialType", SpecialType.System_Boolean);
            Set(GetAwaiter, "get_ReturnType", Awaiter);
            Set(IsCompleted, "get_Type", Boolean);
            foreach (var member in new Symbol[] { GetAwaiter, IsCompleted, GetResult })
                Set(member, "get_IsStatic", false);
            Set(GetAwaiter, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(GetResult, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(Input, "GetMembers", (Func<object?[]?, object?>)(_ => ImmutableArray.Create<Symbol>(GetAwaiter)));
            Set(Awaiter, "GetMembers", (Func<object?[]?, object?>)(args =>
                ImmutableArray.Create(Member((string)args![0]!))));
        }

        internal Symbol Member(string name) => name switch
        {
            "GetAwaiter" => GetAwaiter,
            "IsCompleted" => IsCompleted,
            "GetResult" => GetResult,
            _ => throw new ArgumentOutOfRangeException(nameof(name))
        };
    }
}
