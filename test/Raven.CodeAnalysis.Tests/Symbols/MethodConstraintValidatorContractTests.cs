using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MethodConstraintValidatorContractTests
{
    [Theory]
    [InlineData(TypeParameterConstraintKind.ReferenceType, true, false, false, false, "class")]
    [InlineData(TypeParameterConstraintKind.ValueType, false, false, false, false, "struct")]
    [InlineData(TypeParameterConstraintKind.NotNull, false, true, false, false, "notnull")]
    [InlineData(TypeParameterConstraintKind.Constructor, false, false, false, false, "new()")]
    [InlineData(TypeParameterConstraintKind.FunctionType, false, false, false, false, "func")]
    [InlineData(TypeParameterConstraintKind.ReferenceType, false, false, false, true, null)]
    [InlineData(TypeParameterConstraintKind.ValueType, true, false, false, true, null)]
    [InlineData(TypeParameterConstraintKind.NotNull, false, false, false, true, null)]
    [InlineData(TypeParameterConstraintKind.Constructor, true, false, false, true, null)]
    [InlineData(TypeParameterConstraintKind.Constructor, false, false, true, true, null)]
    public void SimpleFlagsPreserveAcceptanceAndFailureEvidence(TypeParameterConstraintKind flags,
        bool valueType, bool nullable, bool constructor, bool accepted, string? constraint)
    {
        var parameter = ConstraintParameter("T", 0, flags);
        var method = Method(parameter);
        var argument = Argument(valueType, nullable, constructor);
        var services = new Services();
        Assert.Equal(accepted, MethodConstraintValidator.SatisfiesMethodConstraints(method, [argument], services, out var failure));
        Assert.Empty(services.Calls);
        if (accepted) Assert.Null(failure);
        else
        {
            Assert.NotNull(failure);
            Assert.Equal(constraint, failure.Value.Constraint);
            Assert.Equal("T", failure.Value.TypeParameter);
            Assert.NotEmpty(failure.Value.TypeArgument);
            Assert.Contains("Run", failure.Value.GenericName);
        }
    }

    [Fact]
    public void FunctionConstrainedParameterSuppliesTheCallableGuarantee()
    {
        var parameter = ConstraintParameter("T", 0, TypeParameterConstraintKind.FunctionType);
        var argument = ConstraintParameter("F", 0, TypeParameterConstraintKind.FunctionType);
        Assert.True(MethodConstraintValidator.SatisfiesMethodConstraints(Method(parameter), [argument], new Services(), out var failure));
        Assert.Null(failure);
    }

    [Fact]
    public void ArityMismatchDefersValidationWithoutCallingServices()
    {
        var services = new Services();
        Assert.True(MethodConstraintValidator.SatisfiesMethodConstraints(
            Method(ConstraintParameter("T", 0, TypeParameterConstraintKind.ReferenceType)), [], services, out var failure));
        Assert.Null(failure);
        Assert.Empty(services.Calls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SubstitutedTypeConstraintsUseTheRuntimeContract(bool accepted)
    {
        var bound = ConstraintParameter("U", 1, TypeParameterConstraintKind.None);
        var parameter = ConstraintParameter("T", 0, TypeParameterConstraintKind.TypeConstraint, bound);
        var argument = Argument(false, false, false);
        var constraint = Argument(true, false, false);
        var services = new Services { Accepted = accepted };
        Assert.Equal(accepted, MethodConstraintValidator.SatisfiesMethodConstraints(Method(parameter, bound), [argument, constraint], services, out var failure));
        var call = Assert.Single(services.Calls);
        Assert.Same(argument, call.Argument);
        Assert.Same(constraint, call.Constraint);
        Assert.Equal(!accepted, failure.HasValue);
    }

    [Fact]
    public void UnmappedTypeParameterConstraintIsDeferred()
    {
        var external = ConstraintParameter("External", 5, TypeParameterConstraintKind.None);
        var parameter = ConstraintParameter("T", 0, TypeParameterConstraintKind.TypeConstraint, external);
        var services = new Services { Accepted = false };
        Assert.True(MethodConstraintValidator.SatisfiesMethodConstraints(Method(parameter), [Argument(false, false, false)], services, out var failure));
        Assert.Null(failure);
        Assert.Empty(services.Calls);
    }

    [Fact]
    public void FirstSimpleConstraintFailurePrecedesRuntimeValidation()
    {
        var parameter = ConstraintParameter("T", 0,
            TypeParameterConstraintKind.ReferenceType | TypeParameterConstraintKind.TypeConstraint, Argument(false, false, false));
        var services = new Services();
        Assert.False(MethodConstraintValidator.SatisfiesMethodConstraints(Method(parameter), [Argument(true, false, false)], services, out var failure));
        Assert.Equal("class", failure!.Value.Constraint);
        Assert.Empty(services.Calls);
    }

    private static TypeParameterSymbol ConstraintParameter(string name, int ordinal, TypeParameterConstraintKind flags, params TypeSymbol[] constraints)
    {
        var parameter = Parameter(name, ordinal);
        Set(parameter, "get_ConstraintKind", flags);
        Set(parameter, "get_ConstraintTypes", constraints.ToImmutableArray());
        return parameter;
    }

    private static MethodSymbol Method(params TypeParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_ReturnType", Argument(true, false, false));
        Set(method, "get_TypeParameters", parameters.ToImmutableArray());
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsAbstract", false);
        Set(method, "get_IsFinal", false);
        Set(method, "get_IsOverride", false);
        Set(method, "get_IsVirtual", false);
        Set(method, "get_IsAsync", false);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_IsLambda", false);
        Set(method, "get_ExplicitInterfaceImplementations", ImmutableArray<MethodSymbol>.Empty);
        Set(method, "get_IsGenericMethod", true);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        return method;
    }

    private static NamedTypeSymbol Argument(bool valueType, bool nullable, bool constructor)
    {
        var type = Named("A", "Argument");
        Set(type, "get_TypeKind", valueType ? TypeKind.Struct : TypeKind.Class);
        Set(type, "get_IsValueType", valueType);
        Set(type, "get_IsReferenceType", !valueType);
        Set(type, "get_IsNullable", nullable);
        Set(type, "get_IsAbstract", false);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(ctor, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(ctor, "get_DeclaredAccessibility", Accessibility.Public);
        Set(type, "get_InstanceConstructors", constructor ? ImmutableArray.Create(ctor) : ImmutableArray<MethodSymbol>.Empty);
        return type;
    }

    private sealed class Services : MethodConstraintServices
    {
        internal bool Accepted { get; init; } = true;
        internal List<(TypeSymbol Argument, TypeSymbol Constraint)> Calls { get; } = [];
        public bool SatisfiesTypeConstraint(TypeSymbol argument, TypeSymbol constraint)
        {
            Calls.Add((argument, constraint));
            return Accepted;
        }
    }
}
