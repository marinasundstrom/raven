using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ConstructorServices
{
    private BoundExpression BindConstructorInvocation(
        NamedTypeSymbol typeSymbol,
        InvocationExpressionSyntax invocation,
        SyntaxNode receiverSyntax,
        BoundExpression? receiver = null)
        => ConstructorBinding.Bind(this, typeSymbol, invocation, receiverSyntax, receiver);

    ImmutableArray<MethodSymbol> ConstructorServices.Filter(ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments) =>
        FilterInvocationCandidatesForArgumentBinding(methods, arguments);

    bool ConstructorServices.ValidateConstraints(NamedTypeSymbol type, Location location) =>
        ValidateTypeArgumentConstraints(type, type.TypeArguments, _ => location);

    TypeSymbol? ConstructorServices.Target(SyntaxNode call) =>
        GetTargetType(call) is { TypeKind: not TypeKind.Error } target ? UnwrapTaskLikeTargetType(UnwrapAlias(target)) : null;

    bool ConstructorServices.Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda) =>
        EnsureLambdaCompatible(parameter, lambda);

    bool ConstructorServices.Accessible(MethodSymbol constructor, Location location) =>
        EnsureMemberAccessible(constructor, location, "constructor");

    void ConstructorServices.ReportUse(MethodSymbol constructor, Location location) => ReportMemberUseDiagnostics(constructor, location);

    BoundExpression[] ConstructorServices.Convert(MethodSymbol constructor, BoundArgument[] arguments, SyntaxNode call) =>
        ConvertArguments(constructor.Parameters, arguments, call);

    BoundObjectInitializer ConstructorServices.Initialize(NamedTypeSymbol type, ObjectInitializerExpressionSyntax syntax) =>
        BindObjectInitializer(type, syntax);

    void ConstructorServices.ClearLambdas(InvocationExpressionSyntax invocation) => InitialLambdaBinding.ClearBody(this, invocation);

    protected static MethodSymbol EnsureConstructedConstructor(MethodSymbol constructor, NamedTypeSymbol typeSymbol)
    {
        ArgumentNullException.ThrowIfNull(constructor);
        ArgumentNullException.ThrowIfNull(typeSymbol);

        if (constructor is SubstitutedMethodSymbol or ConstructedMethodSymbol)
            return constructor;

        if (typeSymbol is not ConstructedNamedTypeSymbol constructed)
            return constructor;

        if (constructed.ConstructedFrom is not NamedTypeSymbol originalDefinition)
            return constructor;

        if (constructor.ContainingType is not NamedTypeSymbol containingDefinition)
            return constructor;

        if (!SymbolEqualityComparer.Default.Equals(containingDefinition, originalDefinition))
            return constructor;

        return new SubstitutedMethodSymbol(constructor, constructed);
    }
}
