using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearReceiversTests
{
    private struct Emitter : LinearReceiverEmitter
    {
        public int Evaluations { get; private set; }
        public BoundExpression? Value { get; private set; }
        public BoundExpression? Reference { get; private set; }
        public FieldSymbol? AddressedField { get; private set; }
        public string? Error { get; private set; }

        public bool ReceiverValue(BoundExpression expression)
        {
            Evaluations++;
            Value = expression;
            return true;
        }

        public bool ReceiverReference(BoundExpression expression)
        {
            Reference = expression;
            return true;
        }

        public bool ReceiverArrayAddress(BoundArrayAccessExpression array) => throw new InvalidOperationException();

        public bool ReceiverFieldAddress(BoundExpression? receiver, FieldSymbol member, SyntaxNode syntax)
        {
            AddressedField = member;
            return true;
        }

        public bool ProjectsArray(ArrayTypeSymbol array, NamedTypeSymbol owner) => throw new InvalidOperationException();

        public bool RejectReceiver(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly NamedTypeSymbol integer = Make<NamedTypeSymbol>(SymbolKind.Type, "Int32", TypeKind.Struct);
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");

    public LinearReceiversTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsReferenceType", false);
        Set(integer, "get_IsValueType", true);
        Set(integer, "get_IsRefLikeType", false);
        Set(integer, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(integer, "get_DeclaredAccessibility", Accessibility.Public);
    }

    private LinearReceivers Receivers(params Symbol[] captures)
    {
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var function = new BoundFunctionExpression([], integer, new BoundDefaultValueExpression(integer), source, integer, captures, []);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], [LinearInstructionKind.LocalAddress],
            allowsArrays: true, allowsManagedReferences: true, allowsExternalValueInstanceCalls: true);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        return new(source, new LinearBodyFrame(source, function, false), types, new LinearBodyMembers(source, types),
            new LinearBodyLocals(), new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ParenthesesPreserveLocalStorageAndCaptureIsolation(bool captured)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", integer);
        var access = new BoundLocalAccess(local);
        BoundExpression receiver = access;
        for (var i = 0; i < 128; i++)
            receiver = new BoundParenthesizedExpression(receiver);
        var emitter = new Emitter();
        var receivers = captured ? Receivers(local) : Receivers();
        Assert.True(receivers.Lower(ref emitter, receiver, integer, syntax), emitter.Error);
        Assert.Equal(captured ? 1 : 0, emitter.Evaluations);
        if (captured)
        {
            Assert.Same(access, emitter.Value);
            Assert.Null(emitter.Reference);
        }
        else
            Assert.Same(access, Assert.IsType<BoundAddressOfExpression>(emitter.Reference).Storage);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void OnlyWritableFieldsProvideOriginalStorage(bool readOnly, bool constant)
    {
        var member = Make<FieldSymbol>(SymbolKind.Field, "value");
        Set(member, "get_Type", integer);
        Set(member, "get_IsReadOnly", readOnly);
        Set(member, "get_IsConst", constant);
        var access = new BoundFieldAccess(member);
        var emitter = new Emitter();
        Assert.True(Receivers().Lower(ref emitter, access, integer, syntax), emitter.Error);
        var copy = readOnly || constant;
        Assert.Equal(copy ? 1 : 0, emitter.Evaluations);
        Assert.Same(copy ? access : null, emitter.Value);
        Assert.Same(copy ? null : member, emitter.AddressedField);
    }

    [Fact]
    public void UntypedReceiverIsRejectedBeforeEvaluation()
    {
        var owner = Named("App", "Example.Container");
        Set(owner, "get_IsValueType", false);
        var emitter = new Emitter();
        Assert.False(Receivers().Lower(ref emitter, new BoundEmptyCollectionExpression(), owner, syntax));
        Assert.Equal("receiver requires a type", emitter.Error);
        Assert.Equal(0, emitter.Evaluations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyStaticAccessorsCanOmitTheContainingType(bool isStatic)
    {
        var accessor = Make<MethodSymbol>(SymbolKind.Method, "get_Value");
        Set(accessor, "get_IsStatic", isStatic);
        var emitter = new Emitter();
        Assert.Equal(isStatic, Receivers().Property(ref emitter, null, accessor, syntax));
        Assert.Equal(isStatic ? null : "instance property requires a containing type", emitter.Error);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConstantReadsSkipReceiverWhileInstanceFieldsEvaluateItOnce(bool constant)
    {
        var owner = Named("App", "Example.Container");
        Set(owner, "get_IsValueType", false);
        Set(owner, "get_SpecialType", SpecialType.None);
        Set(owner, "get_Arity", 0);
        var receiver = new BoundDefaultValueExpression(owner);
        var member = Make<FieldSymbol>(SymbolKind.Field, "value");
        Set(member, "get_Type", integer);
        Set(member, "get_IsConst", constant);
        Set(member, "get_IsStatic", constant);
        Set(member, "GetConstantValue", 42);
        Set(member, "get_ContainingType", owner);
        var access = new BoundFieldAccess(receiver, member);
        var emitter = new Emitter();
        Assert.True(Receivers().ReadField(ref emitter, access, member, receiver, syntax), emitter.Error);
        Assert.Equal(constant ? 0 : 1, emitter.Evaluations);
        Assert.Same(constant ? null : receiver, emitter.Value);
    }

    [Fact]
    public void MissingFieldOwnerRejectsBeforeReceiverEvaluation()
    {
        var member = Make<FieldSymbol>(SymbolKind.Field, "value");
        Set(member, "get_Type", integer);
        Set(member, "get_IsConst", false);
        Set(member, "get_IsStatic", false);
        Set(member, "get_ContainingType", null);
        var receiver = new BoundDefaultValueExpression(integer);
        var access = new BoundFieldAccess(receiver, member);
        var emitter = new Emitter();
        Assert.False(Receivers().ReadField(ref emitter, access, member, receiver, syntax));
        Assert.Equal("instance field requires a containing type", emitter.Error);
        Assert.Equal(0, emitter.Evaluations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void WriteOnlyMembersRejectBeforeReceiverOrArgumentEvaluation(bool indexer)
    {
        var member = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(member, "get_Type", integer);
        Set(member, "get_GetMethod", null);
        var receiver = new BoundDefaultValueExpression(integer);
        var emitter = new Emitter();
        if (indexer)
        {
            var access = new BoundIndexerAccessExpression(receiver, [receiver], member);
            Assert.False(Receivers().ReadIndexer(ref emitter, access, syntax));
            Assert.Equal("lowered expression BoundIndexerAccessExpression", emitter.Error);
        }
        else
        {
            var access = new BoundMemberAccessExpression(receiver, member);
            Assert.False(Receivers().ReadProperty(ref emitter, access, member, receiver, Compilation.Create("Test"), syntax));
            Assert.Equal("lowered expression BoundMemberAccessExpression", emitter.Error);
        }
        Assert.Equal(0, emitter.Evaluations);
    }

    [Fact]
    public void StructuralInspectionRejectsMissingReceiverBeforeContractLookup()
    {
        var current = Make<MethodSymbol>(SymbolKind.Method, "Current");
        var resolver = Make<MethodSymbol>(SymbolKind.Method, "Resolve");
        var member = new StructuralFunctionPropertySymbol(integer, new(integer, current, resolver));
        var access = new BoundMemberAccessExpression(null, member);
        var emitter = new Emitter();
        Assert.False(Receivers().ReadProperty(ref emitter, access, member, null, Compilation.Create("Test"), syntax));
        Assert.Equal("structural function inspection requires a receiver", emitter.Error);
        Assert.Equal(0, emitter.Evaluations);
    }

    [Fact]
    public void ArrayLengthEvaluatesReceiverOnceWithoutCallingAnAccessor()
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "int[]", TypeKind.Array);
        Set(array, "get_ElementType", integer);
        Set(array, "get_Rank", 1);
        Set(array, "get_FixedLength", null);
        Set(array, "get_IsNullable", false);
        var owner = Named("Core", "System.Array");
        Set(owner, "get_SpecialType", SpecialType.System_Array);
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_Length");
        Set(getter, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var length = Make<PropertySymbol>(SymbolKind.Property, "Length");
        Set(length, "get_ContainingType", owner);
        Set(length, "get_IsStatic", false);
        Set(length, "get_Type", integer);
        Set(length, "get_GetMethod", getter);
        var receiver = new BoundDefaultValueExpression(array);
        var access = new BoundMemberAccessExpression(receiver, length);
        var emitter = new Emitter();
        Assert.True(Receivers().ReadProperty(ref emitter, access, length, receiver, Compilation.Create("Test"), syntax), emitter.Error);
        Assert.Equal(1, emitter.Evaluations);
        Assert.Same(receiver, emitter.Value);
    }
}
