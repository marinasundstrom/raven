using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearValueContractTests
{
    [Fact]
    public void EmissionTypeDefaultsDoNotInventARepresentation()
    {
        var value = new EmissionType();
        Assert.Null(value.Primitive);
        Assert.Null(value.Nominal);
        Assert.Null(value.Array);
        Assert.Null(value.MethodParameter);
        Assert.Null(value.OwnerParameter);
        Assert.Null(value.Pointer);
        Assert.Null(value.Composition);
        Assert.Null(value.CompositionProducer);
        Assert.Null(value.FunctionReturn);
        Assert.False(value.IsByReference);
        Assert.Equal(default, value);
    }

    [Fact]
    public void EmissionTypeCopyKeepsTheOriginalAndValueEquality()
    {
        var original = new EmissionType(Primitive: EmissionPrimitiveType.Int32);
        var copy = original with { IsByReference = true };
        Assert.False(original.IsByReference);
        Assert.True(copy.IsByReference);
        Assert.Equal(original.Primitive, copy.Primitive);
        Assert.NotEqual(original, copy);
        Assert.Equal(original, copy with { IsByReference = false });
        Assert.Equal(original.GetHashCode(), (copy with { IsByReference = false }).GetHashCode());
        Assert.True(original == new EmissionType(Primitive: EmissionPrimitiveType.Int32));
        Assert.True(original != copy);
    }

    [Fact]
    public void InstructionDefaultsRetainItsSourceLocation()
    {
        var syntax = SyntaxTree.ParseText("let value = 42").GetRoot();
        var instruction = new LinearInstruction(LinearInstructionKind.Constant, syntax);
        Assert.Same(syntax, instruction.Syntax);
        Assert.Equal(0, instruction.Integer);
        Assert.Equal(0L, instruction.Long);
        Assert.Null(instruction.Method);
        Assert.Null(instruction.Text);
        Assert.Null(instruction.Field);
        Assert.Null(instruction.Type);
        Assert.Null(instruction.TemplateSite);
    }

    [Fact]
    public void InstructionCopyAndDeconstructionPreservePayload()
    {
        var syntax = SyntaxTree.ParseText("let value = 42").GetRoot();
        var original = new LinearInstruction(LinearInstructionKind.Constant64, syntax, Integer: 17, Text: "payload", Long: long.MaxValue);
        var copy = original with { Long = long.MinValue };
        var (kind, node, integer, method, text, number, field, type, templateSite) = copy;
        Assert.Equal(LinearInstructionKind.Constant64, kind);
        Assert.Same(syntax, node);
        Assert.Equal(17, integer);
        Assert.Equal("payload", text);
        Assert.Equal(long.MinValue, number);
        Assert.Equal(long.MaxValue, original.Long);
        Assert.Null(method);
        Assert.Null(field);
        Assert.Null(type);
        Assert.Null(templateSite);
        Assert.Equal(original, copy with { Long = long.MaxValue });
        Assert.Equal(original.GetHashCode(), (copy with { Long = long.MaxValue }).GetHashCode());
        Assert.True(original != copy);
    }

    [Fact]
    public void FailureRecordRetainsItsSourceAndCopySemantics()
    {
        var syntax = SyntaxTree.ParseText("let value = 42").GetRoot();
        var original = new LinearBodyFailure("unsupported", syntax);
        var copy = original with { Detail = "different" };
        Assert.Equal("unsupported", original.Detail);
        Assert.Same(syntax, copy.Syntax);
        var (detail, node) = copy;
        Assert.Equal("different", detail);
        Assert.Same(syntax, node);
        Assert.Equal(original, copy with { Detail = "unsupported" });
        Assert.NotSame(original, copy);
        Assert.True(typeof(LinearBodyFailure).IsSealed);
    }

    [Fact]
    public void EmissionTypeCopyPreservesAllSymbolIdentities()
    {
        var nominal = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Owner");
        var array = MetadataSymbolFixture.Make<ArrayTypeSymbol>(SymbolKind.Type, "Array");
        var methodParameter = MetadataSymbolFixture.Make<TypeParameterSymbol>(SymbolKind.Type, "TMethod");
        var ownerParameter = MetadataSymbolFixture.Make<TypeParameterSymbol>(SymbolKind.Type, "TOwner");
        var pointer = MetadataSymbolFixture.Make<PointerTypeSymbol>(SymbolKind.Type, "Pointer");
        var composition = MetadataSymbolFixture.Make<TypeSymbol>(SymbolKind.Type, "Composition");
        var producer = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Produce");
        var functionReturn = MetadataSymbolFixture.Make<FunctionReturnTypeSymbol>(SymbolKind.Type, "Result");
        var original = new EmissionType(Nominal: nominal, Array: array, MethodParameter: methodParameter,
            OwnerParameter: ownerParameter, Pointer: pointer, Composition: composition,
            CompositionProducer: producer, FunctionReturn: functionReturn);
        var copy = original with { IsByReference = true };
        Assert.Same(nominal, copy.Nominal);
        Assert.Same(array, copy.Array);
        Assert.Same(methodParameter, copy.MethodParameter);
        Assert.Same(ownerParameter, copy.OwnerParameter);
        Assert.Same(pointer, copy.Pointer);
        Assert.Same(composition, copy.Composition);
        Assert.Same(producer, copy.CompositionProducer);
        Assert.Same(functionReturn, copy.FunctionReturn);
        Assert.False(original.IsByReference);
    }

    [Fact]
    public void InstructionCopyPreservesTaggedTemplateSite()
    {
        var syntax = SyntaxTree.ParseText("let text = \"value=\\n${42}\"").GetRoot()
            .DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();
        var factory = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Create");
        var site = new TaggedTemplateSite(syntax, ["value=\n", ""], ["value=\\n", ""], factory);
        var original = new LinearInstruction(LinearInstructionKind.TaggedTemplateShape, syntax, Method: factory, TemplateSite: site);
        var copy = original with { Text = "label" };

        Assert.Same(site, copy.TemplateSite);
        Assert.Equal("value=\n", copy.TemplateSite.Segments[0]);
        Assert.Equal("value=\\n", copy.TemplateSite.RawSegments[0]);
        Assert.NotEqual(original, original with { TemplateSite = null });
    }

    [Fact]
    public void InstructionCopyPreservesSymbolPayloads()
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Call");
        var field = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, "Storage");
        var type = MetadataSymbolFixture.Make<TypeSymbol>(SymbolKind.Type, "Value");
        var syntax = SyntaxTree.ParseText("let value = 42").GetRoot();
        var original = new LinearInstruction(LinearInstructionKind.Call, syntax, Method: method, Field: field, Type: type);
        var copy = original with { Text = "label" };
        Assert.Same(method, copy.Method);
        Assert.Same(field, copy.Field);
        Assert.Same(type, copy.Type);
        Assert.Same(syntax, copy.Syntax);
        Assert.Null(original.Text);
    }

    [Theory]
    [InlineData(typeof(LinearInstruction))]
    [InlineData(typeof(EmissionType))]
    public void ValueRecordsPublishReadOnlyAndInitMetadata(Type type)
    {
        Assert.True(type.IsValueType);
        Assert.Contains(type.CustomAttributes, a => a.AttributeType.FullName == "System.Runtime.CompilerServices.IsReadOnlyAttribute");
        foreach (var property in type.GetProperties(BindingFlags.Public | BindingFlags.Instance))
        {
            Assert.NotNull(property.SetMethod);
            Assert.Contains(property.SetMethod.ReturnParameter.GetRequiredCustomModifiers(),
                modifier => modifier.FullName == "System.Runtime.CompilerServices.IsExternalInit");
        }
    }

    [Fact]
    public void BuilderContractUsesOnlyLogicalCompilerValues()
    {
        var methods = typeof(ILinearMethodBuilder).GetMethods();
        Assert.Equal(3, methods.Length);
        Assert.Equal(typeof(void), typeof(ILinearMethodBuilder).GetMethod("DefineLabel")!.ReturnType);
        Assert.Empty(typeof(ILinearMethodBuilder).GetMethod("DefineLabel")!.GetParameters());
        Assert.Equal(typeof(EmissionType), Assert.Single(typeof(ILinearMethodBuilder).GetMethod("DeclareLocal")!.GetParameters()).ParameterType);
        Assert.Equal(typeof(LinearInstruction), Assert.Single(typeof(ILinearMethodBuilder).GetMethod("Emit")!.GetParameters()).ParameterType);
    }
}
