using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearMethodBodyContractTests
{
    [Fact]
    public void NamedAndAnonymousLabelsShareOneStableNumberingSpace()
    {
        var builder = new LinearBodyBuilder(null);
        var label = Make<LabelSymbol>(SymbolKind.Label, "repeat");
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var start = builder.DefineLabel();
        var repeat = builder.Label(label);
        Assert.NotEqual(start, repeat);
        Assert.Equal(repeat, builder.Label(label));
        Assert.True(builder.TryBuild(new LinearBodyLocals(), out var body, out var failure), failure?.Detail);

        var backend = new CoverageBuilder();
        body!.Emit(backend);
        Assert.Equal(2, backend.LabelCount);
        Assert.Empty(body.Functions);
    }

    [Fact]
    public void UnsupportedOperationsKeepTheirSourceEvenAfterATerminalStatement()
    {
        var builder = new LinearBodyBuilder(new EmissionCapabilities([], [LinearInstructionKind.Return]));
        var rejected = SyntaxFactory.IdentifierName("unsupported");
        builder.Emit(LinearInstructionKind.Return, SyntaxFactory.IdentifierName("end"));
        builder.Emit(LinearInstructionKind.Call, rejected);

        Assert.False(builder.TryBuild(new LinearBodyLocals(), out var body, out var failure));
        Assert.Null(body);
        Assert.Same(rejected, failure!.Syntax);
        Assert.Equal("target does not support instruction Call", failure.Detail);
    }

    [Fact]
    public void BuiltPlansSnapshotFunctionAndLocalRegistrations()
    {
        var builder = new LinearBodyBuilder(null);
        var locals = new LinearBodyLocals();
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var type = Integer();
        var function = new BoundFunctionExpression([], type, new BoundDefaultValueExpression(type), method, type, [], []);
        var syntax = SyntaxFactory.IdentifierName("first");
        builder.BindFunction(function, method, syntax);
        locals.Reserve(new(EmissionPrimitiveType.Int32));
        Assert.True(builder.TryBuild(locals, out var body, out var failure), failure?.Detail);

        builder.BindFunction(function, method, SyntaxFactory.IdentifierName("second"));
        locals.Reserve(new(EmissionPrimitiveType.Boolean));
        var (registered, location) = Assert.Single(body!.Functions);
        Assert.Same(function, registered);
        Assert.Same(syntax, location);
        var backend = new CoverageBuilder();
        body.Emit(backend);
        Assert.Equal(EmissionPrimitiveType.Int32, Assert.Single(backend.Locals).Primitive);
        Assert.Same(syntax, Assert.Single(backend.Sources));
    }

    [Fact]
    public void EmptyBodyCanBeReplayed()
    {
        var body = new LinearMethodBody([], [], 0, []);
        var builder = new CoverageBuilder();
        body.Emit(builder);
        body.Emit(builder);
        Assert.Empty(builder.Sources);
        Assert.Empty(body.Functions);
    }

    [Fact]
    public void StraightLineBodyPreservesSourceAcrossBackends()
    {
        var source = SyntaxFactory.IdentifierName("result");
        var body = new LinearMethodBody([new(LinearInstructionKind.Return, source)], [], 0, []);
        var first = new CoverageBuilder();
        var second = new CoverageBuilder();
        body.Emit(first);
        body.Emit(second);
        Assert.Same(source, Assert.Single(first.Sources));
        Assert.Same(source, Assert.Single(second.Sources));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LoopKeepsBothPathsAndLabelIdentitiesWithoutDeadSource(bool onTrue)
    {
        var entry = SyntaxFactory.IdentifierName("entry");
        var repeat = SyntaxFactory.IdentifierName("repeat");
        var exit = SyntaxFactory.IdentifierName("exit");
        var unusedLabel = SyntaxFactory.IdentifierName("unusedLabel");
        var dead = SyntaxFactory.IdentifierName("dead");
        var body = new LinearMethodBody([
            new(LinearInstructionKind.Label, entry, 0),
            new(onTrue ? LinearInstructionKind.BranchTrue : LinearInstructionKind.BranchFalse, entry, 2),
            new(LinearInstructionKind.Branch, repeat, 0),
            new(LinearInstructionKind.Label, unusedLabel, 1),
            new(LinearInstructionKind.Return, dead),
            new(LinearInstructionKind.Label, entry, 2),
            new(LinearInstructionKind.Return, exit),
            new(LinearInstructionKind.Return, dead)
        ], [new(EmissionPrimitiveType.Int32)], 3, []);

        var builder = new CoverageBuilder();
        body.Emit(builder);
        Assert.Equal(3, builder.LabelCount);
        Assert.Equal(EmissionPrimitiveType.Int32, Assert.Single(builder.Locals).Primitive);
        Assert.True(builder.Sources.SetEquals([entry, repeat, unusedLabel, exit]));
    }

    [Fact]
    public void CompilerFailureEndsFallthrough()
    {
        var failure = SyntaxFactory.IdentifierName("failure");
        var dead = SyntaxFactory.IdentifierName("dead");
        var body = new LinearMethodBody([
            new(LinearInstructionKind.CompilerFailure, failure),
            new(LinearInstructionKind.Return, dead)
        ], [], 0, []);

        var builder = new CoverageBuilder();
        body.Emit(builder);
        Assert.Same(failure, Assert.Single(builder.Sources));
    }

    [Theory]
    [InlineData("Func", true)]
    [InlineData("Action", false)]
    public void GenericDelegateProjectionDistinguishesValueAndVoid(string name, bool returnsValue)
    {
        var owner = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Delegate);
        var original = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(original, "get_ReturnType", Make<TypeParameterSymbol>(SymbolKind.TypeParameter, "T"));
        var method = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_OriginalDefinition", original);
        var result = Named("Core", "System.Void");
        Set(result, "get_IsNullable", false);
        Set(result, "get_SpecialType", SpecialType.System_Void);
        Set(method, "get_ReturnType", result);
        Assert.Equal(returnsValue, LinearMethodBody.ReturnsValue(method));
    }

    [Fact]
    public void FixedLengthLocalUsesVectorStorageWithoutRelaxingSignatureAdmission()
    {
        var context = Make<LoweringContext>(SymbolKind.Assembly, "Context");
        var element = Integer();
        var vector = ArrayOf(element, null);
        var fixedArray = ArrayOf(element, 4);
        Set(context, "CreateArrayTypeSymbol", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(element, args![0]);
            Assert.Equal(1, args[1]);
            Assert.Null(args[2]);
            return vector;
        }));
        var capabilities = new EmissionCapabilities([], [], allowsArrays: true);
        var types = new LinearBodyTypes(context, capabilities);

        Assert.True(types.TryType(fixedArray, false, out var storage));
        Assert.Same(vector, storage.Array);
        Assert.False(CallableSignature.TryType(fixedArray, false, out _, capabilities));
        Assert.Equal(4, fixedArray.FixedLength);
    }

    [Fact]
    public void ManagedReferencesRequireCapabilityAndRejectReturnsAndNestedReferences()
    {
        var context = Make<LoweringContext>(SymbolKind.Assembly, "Context");
        var address = new AddressTypeSymbolImplementation(Integer());
        var types = new LinearBodyTypes(context, new EmissionCapabilities([], [], allowsManagedReferences: true));

        Assert.False(new LinearBodyTypes(context, null).TryType(address, false, out _));
        Assert.True(types.TryType(address, false, out var storage));
        Assert.True(storage.IsByReference);
        Assert.Equal(EmissionPrimitiveType.Int32, storage.Primitive);
        Assert.False(types.TryType(address, true, out var rejected));
        Assert.Equal(default, rejected);
        Assert.False(types.TryType(new AddressTypeSymbolImplementation(address), false, out rejected));
        Assert.Equal(default, rejected);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FunctionReturnProjectionIsCapabilityDependent(bool enabled)
    {
        var context = Make<LoweringContext>(SymbolKind.Assembly, "Context");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        var original = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(original, "get_DeclaredFunctionType", null);
        Set(original, "get_ReturnType", Make<FunctionReturnTypeSymbol>(SymbolKind.Type, "Result"));
        Set(method, "get_DeclaredFunctionType", null);
        Set(method, "get_OriginalDefinition", original);
        var result = Named("Core", "System.Void");
        Set(result, "get_IsNullable", false);
        Set(result, "get_SpecialType", SpecialType.System_Void);
        Set(method, "get_ReturnType", result);
        var types = new LinearBodyTypes(context, new EmissionCapabilities([], [], allowsFunctionReturnProjection: enabled));

        Assert.Equal(enabled, types.ReturnsValue(method));
    }

    [Fact]
    public void SameNameTemporariesHaveIndependentBindingsAndStableStorage()
    {
        var locals = new LinearBodyLocals();
        var first = Make<LocalSymbol>(SymbolKind.Local, "temp");
        var second = Make<LocalSymbol>(SymbolKind.Local, "temp");
        Assert.Empty(locals.ToImmutable());
        Assert.False(locals.TryGetSlot(first, out _));

        var left = locals.Reserve(new(EmissionPrimitiveType.Int32));
        locals.Bind(first, left);
        var snapshot = locals.ToImmutable();
        var right = locals.Reserve(new(EmissionPrimitiveType.Boolean));
        locals.Bind(second, right);
        Assert.True(locals.TryGetSlot(first, out var slot));
        Assert.Equal(left, slot);
        locals.Unbind(first);
        Assert.False(locals.TryGetSlot(first, out _));
        Assert.True(locals.TryGetSlot(second, out slot));
        Assert.Equal(right, slot);

        var storage = locals.ToImmutable();
        Assert.Single(snapshot);
        Assert.Equal(EmissionPrimitiveType.Int32, storage[left].Primitive);
        Assert.Equal(EmissionPrimitiveType.Boolean, storage[right].Primitive);
    }

    [Fact]
    public void CompositionProducerFollowsOnlyIdentityConversionsOfBoundLocals()
    {
        var locals = new LinearBodyLocals();
        var source = Make<MethodSymbol>(SymbolKind.Method, "Caller");
        Set(source, "get_IsStatic", true);
        Set(source, "get_IsGenericMethod", false);
        var producer = Make<MethodSymbol>(SymbolKind.Method, "Produce");
        var type = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "A | B");
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", type);
        locals.Bind(local, locals.Reserve(new(Composition: type, CompositionProducer: producer)));
        var access = new BoundLocalAccess(local);
        var identity = new BoundConversionExpression(access, type, new Conversion(isImplicit: true, isIdentity: true));
        var reference = new BoundConversionExpression(access, type, new Conversion(isImplicit: true, isReference: true));
        var capabilities = new EmissionCapabilities([], [], allowsImportedCompositionCalls: true);

        Assert.False(locals.TryCompositionLocal(source, identity, null, out _));
        Assert.False(locals.TryCompositionLocal(source, reference, capabilities, out _));
        Assert.True(locals.TryCompositionLocal(source, identity, capabilities, out var storage));
        Assert.Same(type, storage.Composition);
        Assert.Same(producer, storage.CompositionProducer);
        Set(source, "get_IsGenericMethod", true);
        Assert.False(locals.TryCompositionLocal(source, identity, capabilities, out _));
        Set(source, "get_IsGenericMethod", false);
        locals.Unbind(local);
        Assert.False(locals.TryCompositionLocal(source, access, capabilities, out _));
    }

    [Theory]
    [InlineData(true, false, false, true)]
    [InlineData(false, false, false, false)]
    [InlineData(false, true, false, true)]
    [InlineData(true, true, true, false)]
    public void ArgumentSlotsAccountForTheActualReceiver(bool sourceStatic, bool lambda, bool forceInstance, bool expectedStatic)
    {
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(source, "get_IsStatic", sourceStatic);
        Set(source, "get_Parameters", ImmutableArray.Create(parameter));
        var type = Integer();
        var function = lambda ? new BoundFunctionExpression([], type, new BoundDefaultValueExpression(type), source, type, [], []) : null;
        var frame = new LinearBodyFrame(source, function, forceInstance);

        Assert.Equal(expectedStatic, frame.IsStatic);
        Assert.Equal(expectedStatic ? 0 : 1, frame.ArgumentIndex(parameter));
        Assert.Equal(-1, frame.CaptureIndex(parameter));
        Set(source, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.Equal(-1, frame.ArgumentIndex(parameter));
    }

    [Fact]
    public void CaptureSnapshotKeepsReceiverAndBaseInTheSameSlot()
    {
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var owner = Named("App", "Example.Child");
        var parent = Named("App", "Example.Parent");
        Set(owner, "get_BaseType", parent);
        Set(source, "get_ContainingType", owner);
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Symbol[] captures = [local, owner];
        var function = new BoundFunctionExpression([], owner, new BoundSelfExpression(owner), source, owner, captures, []);
        var frame = new LinearBodyFrame(source, function, false);
        captures[1] = parent;

        Assert.False(frame.IsStatic);
        Assert.Equal(0, frame.CaptureIndex(local));
        Assert.Equal(1, frame.ReceiverIndex(owner));
        Assert.Equal(1, frame.BaseReceiverIndex(parent));
        Assert.Equal(-1, frame.ReceiverIndex(null));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void FunctionResultPreservesExpressionAndCleanup(bool returnsUnit, bool blockBody)
    {
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var result = Integer();
        if (returnsUnit)
            Set(result, "get_SpecialType", SpecialType.System_Unit);
        var resource = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var expression = new BoundDefaultValueExpression(result);
        var original = new BoundExpressionStatement(expression);
        BoundExpression body = blockBody ? new BoundBlockExpression([original], result, [resource]) : expression;
        var function = new BoundFunctionExpression([], result, body, source, result, [], []);

        var block = LinearBodyFrame.FunctionBlock(function);
        var statement = Assert.Single(block.Statements);
        if (returnsUnit)
            Assert.Same(expression, Assert.IsType<BoundExpressionStatement>(statement).Expression);
        else
            Assert.Same(expression, Assert.IsType<BoundReturnStatement>(statement).Expression);
        if (body is BoundBlockExpression input)
        {
            Assert.Same(resource, Assert.Single(block.LocalsToDispose));
            Assert.Same(original, Assert.Single(input.Statements));
        }
        else
            Assert.Empty(block.LocalsToDispose);
    }

    private static NamedTypeSymbol Integer()
    {
        var type = Named("Core", "System.Int32");
        Set(type, "get_IsNullable", false);
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        return type;
    }

    private static ArrayTypeSymbol ArrayOf(TypeSymbol element, int? length)
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "int[]", TypeKind.Array);
        Set(array, "get_IsNullable", false);
        Set(array, "get_ElementType", element);
        Set(array, "get_Rank", 1);
        Set(array, "get_FixedLength", length);
        return array;
    }

    private sealed class CoverageBuilder : ILinearMethodBuilder
    {
        internal HashSet<SyntaxNode> Sources { get; } = new(ReferenceEqualityComparer.Instance);
        internal List<EmissionType> Locals { get; } = [];
        internal int LabelCount { get; private set; }

        public void DeclareLocal(EmissionType type) => Locals.Add(type);
        public void DefineLabel() => LabelCount++;
        public void Emit(LinearInstruction instruction) => Sources.Add(instruction.Syntax);
    }
}
