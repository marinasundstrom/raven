using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : MemberAccessServices
{
    ImmutableArray<MethodSymbol> MemberReceiverServices.ReceiverMethods(string name, TypeSymbol receiverType, Location location, bool isStatic)
    {
        var compilation = Compilation;
        if (compilation.Options.FrameworkProjectionMode == FrameworkProjectionMode.Standard &&
            FrameworkProjectionCatalog.TryGetStandard(receiverType, name, out _))
        {
            var resolution = FrameworkProjectionCatalog.ResolveStandardMethods(compilation, receiverType, name);
            foreach (var failure in resolution.Failures)
                _diagnostics.ReportFrameworkProjectionUnavailable(failure.ProjectionId, failure.Reason, location);
            return resolution.Methods;
        }

        return new SymbolQuery(name, receiverType, IsStatic: isStatic)
            .LookupMethods(this)
            .ToImmutableArray();
    }

    private TypeSymbol EnsureSourceMemberSignatureDeclaredForExactLookup(TypeSymbol receiverType, string memberName)
    {
        // Suppressing broad namespace completion must not suppress the exact
        // signature needed by a member expression during a document-only query.
        if (string.IsNullOrEmpty(memberName) ||
            receiverType is not NamedTypeSymbol namedReceiverType)
        {
            return receiverType;
        }

        if (!Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
            Compilation.EnsureSourceTypeDeclarationsDeclared();
        return PrepareSourceMember(namedReceiverType, memberName, includeBaseTypes: true);
    }

    private TypeSymbol PrepareSourceMember(NamedTypeSymbol receiver, string memberName, bool includeBaseTypes)
    {
        if (Compilation.GetSourceMemberLookupType(receiver) is not { } selected)
            return Compilation.ErrorTypeSymbol;

        if (SemanticModel is not { } model)
            return selected;

        var result = model.TryEnsureSourceTypeMemberSignatureDeclared(selected, memberName, out var ensured)
            ? ensured : selected;
        if (includeBaseTypes)
        {
            for (var current = selected.BaseType; current is not null; current = current.BaseType)
                model.TryEnsureSourceTypeMemberSignatureDeclared(current, memberName, out _);
        }

        return result;
    }

    private ImmutableArray<PropertySymbol> GetAccessibleProperties(
        ImmutableArray<PropertySymbol> properties,
        Location location)
    {
        var visible = MemberCandidates.Accessible(this, properties);
        if (!properties.IsDefaultOrEmpty && visible.IsEmpty)
            EnsureMemberAccessible(properties[0], location, "property");
        return visible;
    }

    private BoundExpression BindMethodGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location)
        => BindAccessibleMethodGroup(receiver, MethodCandidates.Distinct(methods), location);

    protected override bool HasUnreachableEndPoint(BlockStatementSyntax block)
    {
        var flow = RequiredSemanticModel.AnalyzeControlFlowInternal(
            new ControlFlowRegion(block),
            block,
            analyzeJumpPoints: false);
        return flow is { Succeeded: true, EndPointIsReachable: false };
    }

    private BoundExpression BindMemberAccessExpression(MemberAccessExpressionSyntax memberAccess,
        bool preferMethods = false, bool allowEventAccess = false, bool deferNullableMethodGroupCheck = false)
        => MemberReceiverBinding.Bind(this, memberAccess, preferMethods, allowEventAccess, deferNullableMethodGroupCheck);

    Symbol? MemberReceiverServices.ReceiverSymbol(IdentifierNameSyntax identifier, string name)
        => IdentifierContext.UsedBeforeDeclaration(identifier, name) ? null : LookupIdentifierSymbol(identifier, name);

    TypeSymbol MemberReceiverServices.PrepareReceiver(TypeSymbol type, string name)
        => EnsureSourceMemberSignatureDeclaredForExactLookup(type, name);

    void MemberReceiverServices.RememberType(ExpressionSyntax syntax, BoundTypeExpression receiver)
        => CacheBoundNode(syntax, receiver);

    BoundExpression MemberReceiverServices.ReadMember(BoundExpression receiver, SimpleNameSyntax name,
        bool preferMethods, bool allowEventAccess, TypeSymbol? lookup)
        => BindMemberAccessOnReceiver(receiver, name, preferMethods, allowEventAccess,
            suppressNullWarning: true, receiverTypeForLookup: lookup, forceExtensionReceiver: false);

    void MemberReceiverServices.CheckNullableReceiver(BoundExpression receiver, ExpressionSyntax syntax)
        => ReportNullableValueMemberAccess(receiver, syntax);

    /// <summary>
    /// Shared member-access core used by both '.' and '?.' so conditional access can see extensions.
    /// </summary>
    private BoundExpression BindMemberAccessOnReceiver(
        BoundExpression receiver,
        SimpleNameSyntax simpleName,
        bool preferMethods,
        bool allowEventAccess,
        bool suppressNullWarning,
        TypeSymbol? receiverTypeForLookup,
        bool forceExtensionReceiver)
        => MemberAccessBinding.Bind(this, receiver, simpleName, preferMethods, allowEventAccess,
            suppressNullWarning, receiverTypeForLookup, forceExtensionReceiver);

    NamedTypeSymbol? MemberAccessServices.NamespaceType(NamespaceSymbol owner, string name, int arity)
        => LookupCanonicalNamespaceType(owner, name, arity);

    ImmutableArray<TypeSymbol> MemberAccessServices.MemberArguments(GenericNameSyntax generic)
    {
        _ = BindTypeSyntax(generic);
        return MethodCandidates.TypeArguments(this, generic);
    }

    TypeSymbol? MemberAccessServices.ConstructMember(NamedTypeSymbol type, GenericNameSyntax syntax,
        ImmutableArray<TypeSymbol> arguments, bool requireConstruction)
    {
        if (!ValidateTypeArgumentConstraints(type, arguments,
            i => GetTypeArgumentLocation(syntax.TypeArgumentList.Arguments, syntax.GetLocation(), i)))
            return null;
        return TryConstructGeneric(type, arguments, type.Arity) as NamedTypeSymbol ?? (requireConstruction ? null : type);
    }

    BoundExpression MemberAccessServices.MemberGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location)
        => BindMethodGroup(receiver, methods, location);

    BoundExpression MemberAccessServices.InvokeGetter(MethodSymbol getter, BoundExpression receiver, SyntaxNode syntax)
    {
        var arguments = Array.Empty<BoundArgument>();
        var chosen = OverloadResolver.ApplyTypeArgumentInference(getter, receiver, arguments,
            Compilation, this, ImmutableArray<TypeSymbol>.Empty) ?? getter;
        var converted = ConvertInvocationArguments(chosen, arguments, receiver, syntax, syntax, out var extensionReceiver);
        ReportMemberUseDiagnostics(chosen, syntax.GetLocation());
        return new BoundInvocationExpression(chosen, converted, receiver: null, extensionReceiver);
    }
}
