using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class LinearConversionsTests
{
    private struct Emitter(bool accept) : LinearOperandEmitter
    {
        public int Visits { get; private set; }
        public bool Boundary { get; private set; }
        public string? Error { get; private set; }

        public SyntaxNode OperandSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Visits++;
            Boundary = atStatementBoundary;
            Assert.Null(expected);
            return accept;
        }

        public bool RejectOperand(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly CompilationConversionServices context = Make<CompilationConversionServices>(SymbolKind.Assembly, "Context");
    private readonly NamedTypeSymbol integer = Scalar("System.Int32", SpecialType.System_Int32);
    private readonly NamedTypeSymbol wide = Scalar("System.Int64", SpecialType.System_Int64);
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearBodyTypes types;
    private readonly LinearBodyMembers members;
    private readonly LinearOperandLowering operands;
    private readonly LinearBodyBuilder builder;

    public LinearConversionsTests()
    {
        var target = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.Enum]);
        types = new(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        members = new(Make<MethodSymbol>(SymbolKind.Method, "Run"), types);
        builder = new(target);
        operands = new(types, new(), builder, Make<IntrinsicTypeServices>(SymbolKind.Assembly, "Core"));
        Set(context, "get_ErasedValueCarrierMetadataName", null);
    }

    private static NamedTypeSymbol Scalar(string name, SpecialType special)
    {
        var type = Named("Core", name);
        Set(type, "get_SpecialType", special);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsRefLikeType", false);
        Set(type, "get_IsValueType", true);
        Set(type, "get_IsReferenceType", false);
        return type;
    }

    private LinearConversionKind Classify(TypeSymbol source, TypeSymbol destination, Conversion conversion) =>
        new LinearConversions(types, members, context).Classify(
            new BoundConversionExpression(new BoundDefaultValueExpression(source), destination, conversion), source, destination);

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("Core", true)]
    [InlineData("Application", false)]
    [InlineData(null, false)]
    public void NeoCLR_UnpackRequiresTheSelectedCoreOwner(string? owner, bool expected)
    {
        var core = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        var root = Named("Core", "System.Object");
        var carrier = Scalar("System.Runtime.Value", SpecialType.None);
        Set(root, "get_ContainingAssembly", owner is null ? null : core);
        Set(carrier, "get_ContainingAssembly", owner switch
        {
            "Core" => core,
            null => null,
            _ => Make<AssemblySymbol>(SymbolKind.Assembly, owner)
        });
        Set(context, "GetSpecialType", root);
        Set(context, "get_ErasedValueCarrierMetadataName", "System.Runtime.Value");
        var kind = Classify(carrier, integer, new Conversion(isUnboxing: true));
        Assert.Equal(expected ? LinearConversionKind.ValueUnpack : LinearConversionKind.Unsupported, kind);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DoesNotRecognizeAnErasedCarrierByName()
    {
        var carrier = Scalar("System.Runtime.Value", SpecialType.None);
        Assert.Equal(LinearConversionKind.Unsupported, Classify(carrier, integer, new Conversion(isUnboxing: true)));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void NumericConversionEvaluatesOnceAndHonorsOperandFailure(bool boundary, bool accept)
    {
        var node = new BoundConversionExpression(new BoundDefaultValueExpression(integer), wide, new Conversion(isNumeric: true));
        var emitter = new Emitter(accept);
        Assert.Equal(accept, operands.Convert(ref emitter, node, members, context, syntax, boundary));
        Assert.Equal(1, emitter.Visits);
        Assert.Equal(boundary, emitter.Boundary);
        Assert.Equal(accept, builder.LastKind.HasValue);
    }

    [Fact, Trait("Target", "Shared")]
    public void MissingSourceTypeRejectsBeforeEvaluation()
    {
        var node = new BoundConversionExpression(new BoundEmptyCollectionExpression(), integer, new Conversion(isNumeric: true));
        var emitter = new Emitter(true);
        Assert.False(operands.Convert(ref emitter, node, members, context, syntax, true));
        Assert.Equal("conversion requires a source type", emitter.Error);
        Assert.Equal(0, emitter.Visits);
        Assert.Null(builder.LastKind);
    }

    [Fact, Trait("Target", "Shared")]
    public void EnumConversionPreservesDirectionAndRequiresInt32Storage()
    {
        var choice = Make<NamedTypeSymbol>(SymbolKind.Type, "Choice", TypeKind.Enum);
        Set(choice, "get_EnumUnderlyingType", integer);
        var conversion = new Conversion(isImplicit: false);
        Assert.Equal(LinearConversionKind.EnumFromInt32, Classify(integer, choice, conversion));
        Assert.Equal(LinearConversionKind.EnumToInt32, Classify(choice, integer, conversion));
        Set(choice, "get_EnumUnderlyingType", wide);
        Assert.Equal(LinearConversionKind.Unsupported, Classify(integer, choice, conversion));
    }
}
