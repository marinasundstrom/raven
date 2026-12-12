using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionReceiverApplicabilityTests
{
    internal interface Provider : MethodSymbol, IMethodParameterInfo { }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void InstancePropertyUsesProviderReceiverWithoutReadingSignature(bool getter)
    {
        var receiver = Named("Lib", "Receiver");
        var accessor = Method(receiver);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_GetMethod", getter ? accessor : null);
        Set(property, "get_SetMethod", getter ? null : accessor);
        var services = new Services();
        Assert.True(new ExtensionReceiverApplicability(services).MatchProperty(property, receiver, false).HasValue);
        Assert.Empty(services.Conversions);
    }

    [Fact]
    public void MissingAccessorSignatureCannotSupplyReceiver()
    {
        var accessor = Make<MethodSymbol>(SymbolKind.Method, "Getter");
        Set(accessor, "get_IsExtensionMethod", true);
        Set(accessor, "get_Parameters", default(ImmutableArray<ParameterSymbol>));
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_GetMethod", accessor);
        Assert.False(new ExtensionReceiverApplicability(new Services()).MatchProperty(property, Reference(), false).HasValue);
    }

    [Fact]
    public void CyclicTypeArgumentsStopAtVisitedType()
    {
        var receiver = Named("Lib", "Recursive");
        Set(receiver, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(receiver));
        Assert.True(new ExtensionReceiverApplicability(new Services()).MatchMethod(Method(receiver), receiver, false).HasValue);
    }

    [Fact]
    public void RecoveryAndPartialLookupDoNotReadParameters()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        var eligibility = new ExtensionReceiverApplicability(new Services());
        Assert.True(eligibility.MatchMethod(method, null, false).HasValue);
        Assert.True(eligibility.MatchMethod(method, Named("Lib", "Receiver"), true).HasValue);
        Assert.True(eligibility.MatchMethod(method, Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error), false).HasValue);
    }

    [Fact]
    public void StaticLookupRequiresReceiverEvenForPartialMatches()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_IsExtensionMethod", false);
        var eligibility = new ExtensionReceiverApplicability(new Services());
        Assert.False(eligibility.MatchStatic(method, null, true).HasValue);
        var container = Make<Container>(SymbolKind.Type, "Extensions", TypeKind.Class);
        var receiver = Named("Lib", "Receiver");
        Set(container, "get_ExtensionReceiverType", receiver);
        Set(method, "get_ContainingType", container);
        Assert.True(eligibility.MatchStatic(method, receiver, false).HasValue);
    }

    internal interface Container : NamedTypeSymbol, IExtensionTypeInfo { }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConcreteReceiverAllowsOnlyStandardImplicitConversions(bool implicitConversion)
    {
        var parameter = Named("Lib", "Parameter");
        var receiver = Named("Lib", "Receiver");
        var services = new Services { ConversionResult = new Conversion(isImplicit: implicitConversion) };
        Assert.Equal(implicitConversion, new ExtensionReceiverApplicability(services).MatchMethod(Method(parameter), receiver, false).HasValue);
        var conversion = Assert.Single(services.Conversions);
        Assert.Same(receiver, conversion.Source);
        Assert.Same(parameter, conversion.Destination);
        Assert.False(conversion.UserDefined);
    }

    [Theory]
    [InlineData(TypeParameterConstraintKind.ReferenceType, true)]
    [InlineData(TypeParameterConstraintKind.ValueType, false)]
    [InlineData(TypeParameterConstraintKind.NotNull, true)]
    [InlineData(TypeParameterConstraintKind.FunctionType, false)]
    public void GenericReceiverChecksInferredArgument(TypeParameterConstraintKind kind, bool expected)
    {
        var parameter = Parameter("T", 0);
        Set(parameter, "get_ConstraintKind", kind);
        var method = Method(parameter);
        Set(method, "get_TypeParameters", ImmutableArray.Create(parameter));
        var services = new Services();
        Assert.Equal(expected, new ExtensionReceiverApplicability(services).MatchMethod(method, Reference(), false).HasValue);
        Assert.Same(parameter, Assert.Single(services.Resolved));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ContainerChecksRefLikeArgumentBeforeMethod(bool allowed)
    {
        var parameter = Parameter("T", 0);
        Set(parameter, "get_ConstraintKind", allowed ? TypeParameterConstraintKind.AllowByRefLike : TypeParameterConstraintKind.None);
        var container = Named("Lib", "Extensions");
        Set(container, "get_TypeParameters", ImmutableArray.Create(parameter));
        var method = Method(parameter);
        Set(method, "get_ContainingType", container);
        var other = Parameter("U", 1);
        Set(method, "get_TypeParameters", ImmutableArray.Create(other));
        var argument = Named("Lib", "ByRef");
        Set(argument, "get_IsRefLikeType", true);
        var services = new Services();
        Assert.Equal(allowed, new ExtensionReceiverApplicability(services).MatchMethod(method, argument, false).HasValue);
        Assert.Equal(allowed ? new[] { parameter, other } : new[] { parameter }, services.Resolved);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyResolvedBoundsReachTargetPolicy(bool satisfies)
    {
        var parameter = Parameter("T", 0);
        var pending = Parameter("U", 1);
        var constraint = Named("Lib", "Constraint");
        Set(parameter, "get_ConstraintKind", TypeParameterConstraintKind.TypeConstraint);
        Set(parameter, "get_ConstraintTypes", ImmutableArray.Create<TypeSymbol>(pending, constraint));
        var method = Method(parameter);
        Set(method, "get_TypeParameters", ImmutableArray.Create(parameter));
        var services = new Services { Satisfies = satisfies };
        var argument = Reference();
        Assert.Equal(satisfies, new ExtensionReceiverApplicability(services).MatchMethod(method, argument, false).HasValue);
        var checkedBound = Assert.Single(services.Bounds);
        Assert.Same(argument, checkedBound.Argument);
        Assert.Same(constraint, checkedBound.Constraint);
    }

    internal static Provider Method(TypeSymbol type)
    {
        var method = Make<Provider>(SymbolKind.Method, "Method");
        Set(method, "get_IsExtensionMethod", true);
        Set(method, "TryGetParameterType", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal(0, args![0]);
            args[1] = type;
            return true;
        }));
        ((IdentityProxy)(object)method).ReadOnce.Add("TryGetParameterType");
        return method;
    }

    internal static NamedTypeSymbol Reference()
    {
        var type = Named("Lib", "Reference");
        Set(type, "get_IsRefLikeType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsNullable", false);
        return type;
    }

    internal sealed class Services : ExtensionConstraintServices
    {
        public Conversion ConversionResult { get; init; }
        public bool Satisfies { get; init; }
        public List<TypeParameterSymbol> Resolved { get; } = [];
        public List<(TypeSymbol Source, TypeSymbol Destination, bool UserDefined)> Conversions { get; } = [];
        public List<(TypeSymbol Argument, TypeSymbol Constraint)> Bounds { get; } = [];

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Conversions.Add((source, destination, includeUserDefined));
            return ConversionResult;
        }

        public void ResolveConstraints(ImmutableArray<TypeParameterSymbol> parameters) => Resolved.AddRange(parameters);

        public TypeSymbol SubstituteConstraint(TypeSymbol constraint, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
            => constraint is TypeParameterSymbol variable && substitutions.TryGetValue(variable, out var type) ? type : constraint;

        public bool SatisfiesTypeConstraint(TypeSymbol argument, TypeSymbol constraint)
        {
            Bounds.Add((argument, constraint));
            return Satisfies;
        }
    }
}
