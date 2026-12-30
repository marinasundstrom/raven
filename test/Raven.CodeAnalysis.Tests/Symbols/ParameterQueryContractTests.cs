using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ParameterQueryContractTests
{
    internal interface Provider : MethodSymbol, IMethodParameterInfo, IParameterConversionClassifier { }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingSignatureIsDistinctFromEmptySignature(bool available)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_Parameters", available ? ImmutableArray<ParameterSymbol>.Empty : default);
        Assert.Equal(available, MethodParameterQueries.TryGetCount(method, out var count));
        Assert.Equal(0, count);
        Assert.False(MethodParameterQueries.TryGetType(method, 0, out var type));
        Assert.Null(type);
        Assert.Equal(available, MethodParameterQueries.TryGetRequiredCount(method, 0, out var required, out var variadic));
        Assert.Equal(0, required);
        Assert.False(variadic);
    }

    [Fact]
    public void RequiredCountUsesSingleSignatureSnapshot()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "values");
        Set(parameter, "get_IsVarParams", true);
        ((IdentityProxy)(object)parameter).ReadOnce.Add("get_IsVarParams");
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        Assert.True(MethodParameterQueries.TryGetRequiredCount(method, 0, out var required, out var variadic));
        Assert.Equal(0, required);
        Assert.True(variadic);
    }

    [Theory]
    [InlineData(0, 1, true)]
    [InlineData(1, 0, true)]
    [InlineData(3, 0, false)]
    public void LazyParameterFactsAvoidSignatureMaterialization(int offset, int required, bool variadic)
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        var type = Make<TypeSymbol>(SymbolKind.Type, "int", TypeKind.Struct);
        Set(method, "TryGetParameterCount", (Func<object?[]?, object?>)(args => { args![0] = 3; return true; }));
        Set(method, "TryGetParameterType", (Func<object?[]?, object?>)(args => { Assert.Equal(2, args![0]); args[1] = type; return true; }));
        Set(method, "TryGetParameterUsage", (Func<object?[]?, object?>)(args =>
        {
            args![1] = (int)args[0]! == 1;
            args[2] = (int)args[0]! == 2;
            return true;
        }));
        Assert.True(MethodParameterQueries.TryGetCount(method, out var count));
        Assert.Equal(3, count);
        Assert.True(MethodParameterQueries.TryGetRequiredCount(method, offset, out var actual, out var hasParams));
        Assert.Equal(required, actual);
        Assert.Equal(variadic, hasParams);
        Assert.True(MethodParameterQueries.TryGetType(method, 2, out var found));
        Assert.Same(type, found);
    }

    [Theory]
    [InlineData(-1, true)]
    [InlineData(4, true)]
    [InlineData(0, false)]
    public void UnavailableCountAndInvalidOffsetsDoNotReadUsage(int offset, bool available)
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        Set(method, "TryGetParameterCount", (Func<object?[]?, object?>)(args => { args![0] = 3; return available; }));
        Assert.False(MethodParameterQueries.TryGetRequiredCount(method, offset, out var required, out var variadic));
        Assert.Equal(0, required);
        Assert.False(variadic);
    }

    [Fact]
    public void UnavailableTypeAndUsageDoNotFallBackToParameters()
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        Set(method, "TryGetParameterCount", (Func<object?[]?, object?>)(args => { args![0] = 1; return true; }));
        Set(method, "TryGetParameterType", (Func<object?[]?, object?>)(args => { args![1] = null; return false; }));
        Set(method, "TryGetParameterUsage", (Func<object?[]?, object?>)(args => { args![1] = false; args[2] = false; return false; }));
        Assert.False(MethodParameterQueries.TryGetType(method, 0, out var type));
        Assert.Null(type);
        Assert.False(MethodParameterQueries.TryGetRequiredCount(method, 0, out _, out _));
    }

    [Theory]
    [InlineData(-1, false)]
    [InlineData(0, true)]
    [InlineData(1, true)]
    [InlineData(2, true)]
    [InlineData(3, false)]
    public void OrdinarySignatureUsesParameterFactsAndChecksBounds(int index, bool inBounds)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        var type = Make<TypeSymbol>(SymbolKind.Type, "int", TypeKind.Struct);
        var parameters = Enumerable.Range(0, 3).Select(i =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "p" + i);
            Set(parameter, "get_Type", type);
            Set(parameter, "get_IsVarParams", i == 2);
            Set(parameter, "get_HasExplicitDefaultValue", i == 1);
            return parameter;
        }).ToImmutableArray();
        Set(method, "get_Parameters", parameters);
        Assert.True(MethodParameterQueries.TryGetRequiredCount(method, 0, out var required, out var variadic));
        Assert.Equal(1, required);
        Assert.True(variadic);
        Assert.Equal(inBounds, MethodParameterQueries.TryGetType(method, index, out var found));
        Assert.Same(inBounds ? type : null, found);
    }

    [Theory]
    [InlineData(0, true, 0, false, true)]
    [InlineData(1, true, 8, true, true)]
    [InlineData(2, true, 5, true, true)]
    [InlineData(3, true, 4, true, true)]
    [InlineData(1, false, 0, false, false)]
    public void ConversionAvailabilityRejectionAndScoringRemainDistinct(int kind, bool available, int delta, bool accepted, bool expectedHandled)
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        var type = Make<TypeSymbol>(SymbolKind.Type, "int", TypeKind.Struct);
        Set(method, "TryClassifyParameterConversion", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(type, args![0]);
            Assert.Equal(2, args[1]);
            args[2] = (ParameterConversionKind)kind;
            return available;
        }));
        var score = 7;
        Assert.Equal(accepted, ParameterConversionQueries.TryScore(type, method, 2, ref score, out var handled));
        Assert.Equal(expectedHandled, handled);
        Assert.Equal(7 + delta, score);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullAndErrorArgumentsDoNotInvokeClassifier(bool errorType)
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        TypeSymbol? type = errorType ? Make<TypeSymbol>(SymbolKind.Type, "error", TypeKind.Error) : null;
        var score = 7;
        Assert.False(ParameterConversionQueries.TryScore(type, method, 0, ref score, out var handled));
        Assert.False(handled);
        Assert.Equal(7, score);
    }
}
