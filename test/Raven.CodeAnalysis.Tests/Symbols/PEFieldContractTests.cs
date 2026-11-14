using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEFieldContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeResolutionCachesResolvedOrErrorType(bool missing)
    {
        var provider = new Provider();
        provider.ResolvedType = missing ? null : MetadataSymbolFixture.Named("Fields", "Example.Value");
        var field = Create(nameof(Fields.Mutable), provider);
        Assert.Same(provider.ResolvedType ?? provider.ErrorTypeSymbol, field.Type);
        Assert.Same(field.Type, field.Type);
        Assert.Equal(1, provider.TypeReads);
    }

    [Fact]
    public void RuntimeResolutionRetriesAbsenceAndCachesSuccess()
    {
        var provider = new Provider();
        var field = Create(nameof(Fields.Mutable), provider);
        var original = typeof(Fields).GetField(nameof(Fields.Mutable))!;
        Assert.Same(original, field.GetFieldInfo());
        Assert.Same(original, field.GetFieldInfo());
        Assert.Equal(2, provider.RuntimeReads);
        provider.RuntimeField = typeof(Fields).GetField(nameof(Fields.ReadOnly));
        Assert.Same(provider.RuntimeField, field.GetFieldInfo());
        Assert.Same(provider.RuntimeField, field.GetFieldInfo());
        Assert.Equal(3, provider.RuntimeReads);
    }

    [Theory]
    [InlineData(nameof(Fields.Mutable), false, false, false, false)]
    [InlineData(nameof(Fields.ReadOnly), false, true, false, false)]
    [InlineData(nameof(Fields.Constant), true, true, true, false)]
    [InlineData(nameof(Fields.Required), false, false, false, true)]
    public void ReflectionFlagsAndConstantsArePreserved(string name, bool isConst, bool readOnly, bool isStatic, bool required)
    {
        var field = Create(name, new Provider());
        Assert.Equal(name, field.Name);
        Assert.Equal(name, field.MetadataName);
        Assert.Equal(SymbolKind.Field, field.Kind);
        Assert.Equal(Accessibility.Public, field.DeclaredAccessibility);
        Assert.Equal(RefKind.None, field.RefKind);
        Assert.Equal(isConst, field.IsConst);
        Assert.Equal(readOnly, field.IsReadOnly);
        Assert.Equal(isStatic, field.IsStatic);
        Assert.Equal(required, field.IsRequired);
        Assert.Equal(required, field.IsRequired);
        Assert.Equal(isConst ? 42 : null, field.GetConstantValue());
        Assert.EndsWith("." + name, field.DocumentationMemberId);
    }

    [Fact]
    public void GeneratedVisitorsDispatchToField()
    {
        var field = Create(nameof(Fields.Mutable), new Provider());
        var visitor = new Visitor();
        field.Accept(visitor);
        Assert.Same(field, visitor.Seen);
        Assert.Same(field, field.Accept(new ReturningVisitor()));
    }

    private static PEFieldSymbol Create(string name, Provider provider)
        => new(provider, typeof(Fields).GetField(name)!, MetadataSymbolFixture.Named("Fields", "Example.Fields"), []);

    private sealed class Provider : ReflectionFieldTypeProvider
    {
        public TypeSymbol ErrorTypeSymbol { get; } = MetadataSymbolFixture.Named("Fields", "Example.Error");
        public TypeSymbol? ResolvedType { get; set; }
        public FieldInfo? RuntimeField { get; set; }
        public int TypeReads { get; private set; }
        public int RuntimeReads { get; private set; }

        public TypeSymbol? ResolveType(FieldInfo field)
        {
            TypeReads++;
            return ResolvedType;
        }

        public FieldInfo? ResolveRuntimeField(FieldInfo field)
        {
            RuntimeReads++;
            return RuntimeField;
        }
    }

    private sealed class Visitor : SymbolVisitor
    {
        public FieldSymbol? Seen { get; private set; }
        public override void VisitField(FieldSymbol symbol) => Seen = symbol;
    }

    private sealed class ReturningVisitor : SymbolVisitor<FieldSymbol>
    {
        public override FieldSymbol VisitField(FieldSymbol symbol) => symbol;
    }

    public sealed class Fields
    {
        public int Mutable;
        public readonly int ReadOnly;
        public const int Constant = 42;
        public required int Required;
    }
}
