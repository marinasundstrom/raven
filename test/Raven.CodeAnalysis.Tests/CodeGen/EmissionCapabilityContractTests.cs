using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class EmissionCapabilityContractTests
{
    [Fact]
    public void CollectionsAreSnapshottedAndAdmissionIsExplicit()
    {
        var types = new List<EmissionPrimitiveType> { EmissionPrimitiveType.Int32 };
        var instructions = new List<LinearInstructionKind> { LinearInstructionKind.Return };
        var declarations = new List<EmissionDeclarationKind> { EmissionDeclarationKind.StaticType };
        var visibility = new List<Accessibility> { Accessibility.Public };
        var capabilities = new EmissionCapabilities(types, instructions, declarations, visibility, visibility, visibility);
        types.Clear(); instructions.Clear(); declarations.Clear(); visibility.Clear();
        Assert.True(capabilities.Allows(EmissionPrimitiveType.Int32));
        Assert.False(capabilities.Allows(EmissionPrimitiveType.Int64));
        Assert.True(capabilities.Allows(LinearInstructionKind.Return));
        Assert.False(capabilities.Allows(LinearInstructionKind.Call));
        Assert.True(capabilities.Allows(EmissionDeclarationKind.StaticType));
        Assert.False(capabilities.Allows(EmissionDeclarationKind.RootClass));
        Assert.True(capabilities.AllowsTypeVisibility(Accessibility.Public));
        Assert.True(capabilities.AllowsMethodVisibility(Accessibility.Public));
        Assert.True(capabilities.AllowsFunctionVisibility(Accessibility.Public));
        Assert.False(capabilities.AllowsTypeVisibility(Accessibility.Private));
    }

    [Fact]
    public void EmptyCapabilitiesDoNotAdmitTypesOrOptionalFeatures()
    {
        var empty = new EmissionCapabilities([], []);
        Assert.False(empty.Allows(default(EmissionType)));
        Assert.False(empty.Allows(new EmissionType(Primitive: EmissionPrimitiveType.Int32)));
        Assert.False(empty.AllowsUnmanagedPointers);
        Assert.False(empty.AllowsArrays);
        Assert.False(empty.AllowsManagedReferences);
        Assert.False(empty.AllowsFunctionValues);
        Assert.False(empty.AllowsImportedCompositionCalls);
        Assert.False(empty.AllowsFunctionVisibility(Accessibility.Public));
    }

    [Fact]
    public void ManagedReferenceRequiresBothTheFeatureAndUnderlyingType()
    {
        var value = new EmissionType(Primitive: EmissionPrimitiveType.Int32, IsByReference: true);
        Assert.False(new EmissionCapabilities([EmissionPrimitiveType.Int32], []).Allows(value));
        Assert.False(new EmissionCapabilities([], [], allowsManagedReferences: true).Allows(value));
        Assert.True(new EmissionCapabilities([EmissionPrimitiveType.Int32], [], allowsManagedReferences: true).Allows(value));
    }

    [Fact]
    public void PrimitiveSignaturesRequireReturnAndEveryParameter()
    {
        var signature = new PrimitiveCallableSignature(EmissionPrimitiveType.NoResult, ImmutableArray.Create(EmissionPrimitiveType.Int32));
        Assert.False(new EmissionCapabilities([EmissionPrimitiveType.Int32], []).Allows(signature));
        Assert.False(new EmissionCapabilities([EmissionPrimitiveType.NoResult], []).Allows(signature));
        Assert.True(new EmissionCapabilities([EmissionPrimitiveType.NoResult, EmissionPrimitiveType.Int32], []).Allows(signature));
    }

    [Fact]
    public void ValueCaptureCallbackRunsOnlyForEligibleValues()
    {
        var type = MetadataSymbolFixture.Named("Owner", "Example.Value");
        MetadataSymbolFixture.Set(type, "get_IsValueType", false);
        MetadataSymbolFixture.Set(type, "get_IsRefLikeType", false);
        int called = 0;
        var capabilities = new EmissionCapabilities([], [], allowsValueCapture: argument => { Assert.Same(type, argument); called++; return true; });
        Assert.False(capabilities.AllowsValueCapture(type));
        Assert.Equal(0, called);
        MetadataSymbolFixture.Set(type, "get_IsValueType", true);
        MetadataSymbolFixture.Set(type, "get_IsRefLikeType", true);
        Assert.False(capabilities.AllowsValueCapture(type));
        Assert.Equal(0, called);
        MetadataSymbolFixture.Set(type, "get_IsRefLikeType", false);
        Assert.True(capabilities.AllowsValueCapture(type));
        Assert.Equal(1, called);
    }

    [Fact]
    public void OptionalPredicatesDenyByDefaultAndReceiveTheOriginalSymbol()
    {
        var type = MetadataSymbolFixture.Named("Owner", "Example.Value");
        var empty = new EmissionCapabilities([], []);
        Assert.False(empty.AllowsRefLikeType(type));
        Assert.False(empty.AllowsDefaultEmptyCollection(type));
        var configured = new EmissionCapabilities([], [], allowsRefLikeType: argument => ReferenceEquals(type, argument), allowsDefaultEmptyCollection: argument => ReferenceEquals(type, argument));
        Assert.True(configured.AllowsRefLikeType(type));
        Assert.True(configured.AllowsDefaultEmptyCollection(type));
    }
}
