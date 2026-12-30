using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class PortableSignatureContractTests
{
    [Fact]
    public void PrimitiveValuesAndNoResultStayDistinct()
    {
        foreach (var primitive in Enum.GetValues<EmissionPrimitiveType>().Where(p => p != EmissionPrimitiveType.NoResult))
        {
            var special = Enum.Parse<SpecialType>("System_" + primitive);
            Assert.True(EmissionPrimitiveTypes.TryGetValueType(Type(special), out var value));
            Assert.Equal(primitive, value);
            Assert.True(EmissionPrimitiveTypes.TryGetReturnType(Type(special), out var result));
            Assert.Equal(primitive, result);
        }
        foreach (var special in new[] { SpecialType.System_Void, SpecialType.System_Unit })
        {
            Assert.False(EmissionPrimitiveTypes.TryGetValueType(Type(special), out var value));
            Assert.Equal(EmissionPrimitiveType.NoResult, value);
            Assert.True(EmissionPrimitiveTypes.TryGetReturnType(Type(special), out var result));
            Assert.Equal(EmissionPrimitiveType.NoResult, result);
        }
        foreach (var special in new[] { SpecialType.None, SpecialType.System_Object, SpecialType.System_Decimal, SpecialType.System_Char })
        {
            Assert.False(EmissionPrimitiveTypes.TryGetValueType(Type(special), out _));
            Assert.False(EmissionPrimitiveTypes.TryGetReturnType(Type(special), out _));
        }
    }

    [Theory]
    [InlineData("valid")]
    [InlineData("unit")]
    [InlineData("void")]
    [InlineData("generic")]
    [InlineData("extension")]
    [InlineData("async")]
    [InlineData("badReturn")]
    [InlineData("badParameter")]
    [InlineData("ref")]
    [InlineData("default")]
    [InlineData("params")]
    public void PrimitiveSignaturePreservesTheAdmissionRules(string shape)
    {
        var method = Method(shape);
        var admitted = PrimitiveCallableSignature.TryCreate(method, out var signature);
        Assert.Equal(shape is "valid" or "unit" or "void", admitted);
        if (!admitted) { Assert.Null(signature); return; }
        Assert.NotNull(signature);
        Assert.Equal(1, signature.ParameterCount);
        Assert.Equal(EmissionPrimitiveType.Int32, Assert.Single(signature.ParameterTypes));
        Assert.Equal(shape == "valid", signature.ReturnsValue);
        Assert.Equal(shape == "valid" ? EmissionPrimitiveType.Int32 : EmissionPrimitiveType.NoResult, signature.ReturnType);
    }

    [Fact]
    public void SignatureRecordPreservesCopyAndArrayStorageEquality()
    {
        var parameters = ImmutableArray.Create(EmissionPrimitiveType.Int32);
        var original = new PrimitiveCallableSignature(EmissionPrimitiveType.NoResult, parameters);
        var changed = original with { ReturnType = EmissionPrimitiveType.String };
        var (result, copiedParameters) = changed;
        Assert.Equal(EmissionPrimitiveType.String, result);
        Assert.Equal(parameters, copiedParameters);
        Assert.False(original.ReturnsValue);
        Assert.True(changed.ReturnsValue);
        Assert.Equal(original, new PrimitiveCallableSignature(EmissionPrimitiveType.NoResult, parameters));
        Assert.NotEqual(original, new PrimitiveCallableSignature(EmissionPrimitiveType.NoResult, ImmutableArray.Create(EmissionPrimitiveType.Int32)));
    }

    [Fact]
    public void DeclarationsAndImportsKeepTheirHandleIdentity()
    {
        var calls = 0;
        var imported = new object();
        var table = new CallableReferenceTable<object>(_ => { calls++; return imported; });
        var first = Method("valid");
        var second = Method("unit");
        var declared = new object();
        table.Declare(first, declared);
        Assert.Same(declared, table.Resolve(first));
        Assert.Equal(0, calls);
        Assert.Same(imported, table.Resolve(second));
        Assert.Same(imported, table.Resolve(second));
        Assert.Equal(1, calls);
        Assert.Throws<ArgumentException>(() => table.Declare(first, new object()));
    }

    [Fact]
    public void FailedImportDoesNotPoisonALaterResolution()
    {
        var calls = 0;
        var handle = new object();
        var method = Method("valid");
        var table = new CallableReferenceTable<object>(_ => ++calls == 1 ? throw new InvalidOperationException("retry") : handle);
        Assert.Throws<InvalidOperationException>(() => table.Resolve(method));
        Assert.Same(handle, table.Resolve(method));
        Assert.Same(handle, table.Resolve(method));
        Assert.Equal(2, calls);
    }

    [Fact]
    public void EquivalentSymbolsReuseDeclaredHandles()
    {
        var calls = 0;
        var handle = new object();
        var table = new CallableReferenceTable<object>(_ => { calls++; return new object(); });
        table.Declare(Method("valid"), handle);
        Assert.Same(handle, table.Resolve(Method("valid")));
        Assert.Equal(0, calls);
    }

    [Fact]
    public void EqualMethodNamesInDifferentOwnersRemainDistinct()
    {
        var first = Method("valid");
        var second = Method("valid");
        MetadataSymbolFixture.Set(first, "get_ContainingSymbol", Type(SpecialType.System_Int32));
        MetadataSymbolFixture.Set(second, "get_ContainingSymbol", Type(SpecialType.System_Int64));
        var table = new CallableReferenceTable<object>(_ => new object());
        var firstHandle = table.Resolve(first);
        var secondHandle = table.Resolve(second);
        Assert.NotSame(firstHandle, secondHandle);
        Assert.Same(firstHandle, table.Resolve(first));
        Assert.Same(secondHandle, table.Resolve(second));
    }

    [Fact]
    public void TryCreatePublishesNullableOutputContract()
    {
        var method = typeof(PrimitiveCallableSignature).GetMethod("TryCreate", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)!;
        var output = method.GetParameters()[1];
        var condition = (System.Diagnostics.CodeAnalysis.NotNullWhenAttribute)Assert.Single(output.GetCustomAttributes(typeof(System.Diagnostics.CodeAnalysis.NotNullWhenAttribute), false));
        Assert.True(condition.ReturnValue);
        Assert.Equal(System.Reflection.NullabilityState.Nullable, new System.Reflection.NullabilityInfoContext().Create(output).WriteState);
    }

    private static TypeSymbol Type(SpecialType special)
    {
        var type = MetadataSymbolFixture.Named("Core", "Example.Type");
        MetadataSymbolFixture.Set(type, "get_SpecialType", special);
        return type;
    }

    private static MethodSymbol Method(string shape)
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Run");
        MetadataSymbolFixture.Set(method, "get_MethodKind", MethodKind.Ordinary);
        MetadataSymbolFixture.Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        MetadataSymbolFixture.Set(method, "get_IsGenericMethod", shape == "generic");
        MetadataSymbolFixture.Set(method, "get_IsExtensionMethod", shape == "extension");
        MetadataSymbolFixture.Set(method, "get_IsAsync", shape == "async");
        MetadataSymbolFixture.Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        MetadataSymbolFixture.Set(method, "get_ReturnType", Type(shape switch { "unit" => SpecialType.System_Unit, "void" => SpecialType.System_Void, "badReturn" => SpecialType.System_Object, _ => SpecialType.System_Int32 }));
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(parameter, "get_Type", Type(shape == "badParameter" ? SpecialType.System_Unit : SpecialType.System_Int32));
        MetadataSymbolFixture.Set(parameter, "get_RefKind", shape == "ref" ? RefKind.Ref : RefKind.None);
        MetadataSymbolFixture.Set(parameter, "get_HasExplicitDefaultValue", shape == "default");
        MetadataSymbolFixture.Set(parameter, "get_IsVarParams", shape == "params");
        MetadataSymbolFixture.Set(parameter, "get_MacroRole", Activator.CreateInstance(typeof(ParameterSymbol).GetProperty("MacroRole")!.PropertyType));
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }
}
