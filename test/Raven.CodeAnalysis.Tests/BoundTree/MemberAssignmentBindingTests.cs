using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class MemberAssignmentBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void InputNullabilityDoesNotChangeStorageType(bool field)
    {
        var host = new Services();
        if (field)
        {
            Set(host.Storage, "GetAttributes", AllowNull());
        }
        else
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "GetAttributes", AllowNull());
            var setter = Make<MethodSymbol>(SymbolKind.Method, "set_Value");
            Set(setter, "get_Parameters", ImmutableArray.Create(parameter));
            Set(host.Property, "get_SetMethod", setter);
        }
        var result = host.Bind(field);
        Assert.True(host.Target?.IsNullable);
        Assert.Same(host.Target, host.Input);
        Assert.Same(host.Type, host.Destination);
        if (field)
            Assert.Same(host.Owner, Assert.IsType<BoundFieldAssignmentExpression>(result).Receiver);
        else
            Assert.Same(host.Owner, Assert.IsType<BoundPropertyAssignmentExpression>(result).Receiver);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EmptyCollectionUsesDeclaredTypeWithoutRebinding(bool field)
    {
        var host = new Services();
        var result = Assert.IsAssignableFrom<BoundAssignmentExpression>(host.Bind(field, new BoundEmptyCollectionExpression()));
        Assert.Same(host.Type, Assert.IsType<BoundEmptyCollectionExpression>(result.Right).Type);
        Assert.Null(host.Target);
        Assert.Null(host.Destination);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FieldOnlyAndConstructorWritesUseProjectedStorage(bool fieldOnly)
    {
        var host = new Services { UseField = fieldOnly, Constructor = !fieldOnly, Setter = false };
        var write = Assert.IsType<BoundFieldAssignmentExpression>(host.Bind(false));
        Assert.Same(host.Storage, write.Field);
        Assert.Same(host.Owner, write.Receiver);
        Assert.True(host.CheckedField);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(false, true)]
    public void CompoundWriteReadsAndWritesSameMember(bool field, bool projected)
    {
        var host = new Services { UseField = projected };
        var result = host.Bind(field, binary: SyntaxKind.PlusToken);
        Assert.Same(host.Type, host.Target);
        Assert.Same(host.Type, host.Destination);
        Assert.Null(host.Input);
        if (field || projected)
        {
            var read = Assert.IsType<BoundFieldAccess>(host.Read);
            var store = Assert.IsType<BoundFieldAssignmentExpression>(result);
            Assert.Same(host.Storage, read.Field);
            Assert.Same(read.Field, store.Field);
            Assert.Same(host.Owner, read.Receiver);
            Assert.Same(read.Receiver, store.Receiver);
            Assert.True(host.CheckedField);
        }
        else
        {
            var read = Assert.IsType<BoundMemberAccessExpression>(host.Read);
            var store = Assert.IsType<BoundPropertyAssignmentExpression>(result);
            Assert.Same(host.Property, read.Member);
            Assert.Same(read.Member, store.Property);
            Assert.Same(host.Owner, read.Receiver);
            Assert.Same(read.Receiver, store.Receiver);
        }
    }

    [Theory]
    [InlineData(true, SyntaxKind.None)]
    [InlineData(false, SyntaxKind.None)]
    [InlineData(true, SyntaxKind.PlusToken)]
    [InlineData(false, SyntaxKind.PlusToken)]
    public void InvalidPropertyWriteStopsBeforeBindingRight(bool init, SyntaxKind binary)
    {
        var host = new Services { InvalidInitialization = init, Setter = init };
        var error = Assert.IsType<BoundErrorExpression>(host.Bind(false, binary: binary));
        Assert.Equal(init ? BoundExpressionReason.UnsupportedOperation : BoundExpressionReason.NotFound, error.Reason);
        Assert.Equal("RAV0200", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.Null(host.Target);
    }

    [Fact]
    public void ConstantFieldRejectsAssignmentBeforeBindingRight()
    {
        var host = new Services();
        Set(host.Storage, "get_IsConst", true);
        Assert.IsType<BoundErrorExpression>(host.Bind(true));
        Assert.Equal("RAV0027", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.Null(host.Target);
    }

    private static ImmutableArray<AttributeData> AllowNull()
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "CodeAnalysis");
        Set(scope, "ToMetadataName", "System.Diagnostics.CodeAnalysis");
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "AllowNullAttribute", TypeKind.Class);
        Set(type, "get_ContainingNamespace", scope);
        return [new AttributeData(type, Make<MethodSymbol>(SymbolKind.Method, ".ctor"), [], [], null)];
    }

    private sealed class Services : MemberAssignmentServices, BoundNodeTypeProvider
    {
        public Services()
        {
            Factory = new BoundNodeFactory(this);
            Set(Type, "get_IsNullable", false);
            Set(Type, "get_IsReferenceType", true);
            Set(Type, "get_IsValueType", false);
            Set(Type, "get_BaseType", null);
            Set(Storage, "get_Type", Type);
            Set(Storage, "get_IsConst", false);
            Set(Storage, "GetAttributes", ImmutableArray<AttributeData>.Empty);
            Set(Property, "get_Type", Type);
            Set(Property, "get_SetMethod", null);
            Set(Property, "GetAttributes", ImmutableArray<AttributeData>.Empty);
        }

        public void CheckImportedRange(Symbol slot, TypeSymbol type, BoundExpression value, SyntaxNode? site) { }

        public BoundNodeFactory Factory { get; }
        public NamedTypeSymbol UnitTypeSymbol { get; } = Named("A", "Unit");
        public TypeSymbol NullTypeSymbol => throw new InvalidOperationException();
        public TypeSymbol ErrorTypeSymbol { get; } = Named("A", "Error");
        public TypeSymbol Type { get; } = Named("A", "Value");
        public BoundExpression Owner { get; } = new BoundTypeExpression(Named("A", "Box"));
        public FieldSymbol Storage { get; } = Make<FieldSymbol>(SymbolKind.Field, "field");
        public PropertySymbol Property { get; } = Make<PropertySymbol>(SymbolKind.Property, "Value");
        public DiagnosticBag Diagnostics { get; } = new();
        public TypeSymbol? Target { get; private set; }
        public TypeSymbol? Input { get; private set; }
        public TypeSymbol? Destination { get; private set; }
        public bool CheckedField { get; private set; }
        public bool UseField { get; init; }
        public bool Constructor { get; init; }
        public bool Setter { get; init; } = true;
        public bool InvalidInitialization { get; init; }

        public BoundExpression? Read { get; private set; }

        public BoundExpression Bind(bool field, BoundExpression? supplied = null, SyntaxKind binary = SyntaxKind.None)
        {
            BoundExpression left = field ? new BoundFieldAccess(Owner, Storage) : new BoundMemberAccessExpression(Owner, Property);
            var syntax = SyntaxTree.ParseText("box.Value = item").GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Last();
            return MemberAssignmentBinding.Bind(this, Diagnostics, left, syntax, syntax, supplied, binary);
        }

        public BoundExpression Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary)
        {
            Target = target;
            return new BoundTypeExpression(target);
        }

        public BoundExpression Value(BoundExpression left, BoundExpression right, TypeSymbol target,
            SyntaxKind binary, ExpressionSyntax syntax)
        {
            Assert.Equal(SyntaxKind.PlusToken, binary);
            Read = left;
            Destination = target;
            return right;
        }

        public BoundExpression ConvertInput(BoundExpression value, TypeSymbol input, TypeSymbol storage, ExpressionSyntax syntax)
        {
            Input = input;
            Destination = storage;
            return value;
        }

        public bool CanRead(PropertySymbol property, SyntaxNode syntax) => true;

        public bool CanWrite(FieldSymbol member, BoundExpression? receiver, SyntaxNode syntax)
        {
            Assert.Same(Owner, receiver);
            CheckedField = true;
            return true;
        }

        public bool InvalidInit(PropertySymbol property, BoundExpression? receiver) => InvalidInitialization;
        public bool HasSetter(PropertySymbol property, BoundExpression? receiver) => Setter;
        public FieldSymbol? FieldOnly(PropertySymbol property) => UseField ? Storage : null;
        public FieldSymbol? WritableBacking(PropertySymbol property, BoundExpression left) => Constructor ? Storage : null;
    }
}
