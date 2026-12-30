using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IdentifierServices : MemberAccessServices
{
    Symbol? LookupAt(IdentifierNameSyntax syntax, string name);
    bool NeedsTypeArguments(NamedTypeSymbol type);
    LocalSymbol? RebindLocal(VariableDeclaratorSyntax declaration);
    BoundExpression Narrow(BoundExpression access, Symbol symbol);
    IEnumerable<Symbol> MethodCandidatesNamed(string name);
    bool HasCase(string name);
    void CacheFailure(IdentifierNameSyntax syntax, BoundErrorExpression error);
}

internal static class IdentifierBinding
{
    internal static BoundExpression Bind(IdentifierServices host, IdentifierNameSyntax syntax,
        bool allowEventAccess, bool applyFlowNarrowing)
    {
        var scope = host.Scope;
        var identifier = syntax.Identifier;
        var name = identifier.ValueText;
        if (identifier.Text == "field")
        {
            if (IdentifierContext.BackingField(scope.ContainingSymbol, scope.Diagnostics, syntax) is { } storage)
                return storage;
            return Failure(host, syntax);
        }

        if (IdentifierContext.UsedBeforeDeclaration(syntax, name))
        {
            scope.Diagnostics.ReportVariableUsedBeforeDeclaration(name, identifier.GetLocation());
            return Failure(host, syntax);
        }

        var symbol = host.LookupAt(syntax, name);
        if (symbol is NamedTypeSymbol { IsAlias: false } named && host.NeedsTypeArguments(named))
        {
            var resolution = scope.BindTypeSyntax(syntax);
            if (resolution.Success)
                symbol = resolution.ResolvedType;
            else if (resolution.IsAmbiguous)
                return new BoundTypeExpression(scope.BindTypeSyntaxAndReport(syntax));
        }

        // A constructor parameter must not read the property it initializes.
        if (symbol is LocalSymbol local)
        {
            var resolved = local.Type.ContainsErrorType() ? Recover(host, local) : local;
            if (resolved is SourceFunctionValueSymbol function)
                return Group(host, ImmutableArray.Create(function.TargetMethod), identifier.GetLocation());

            var access = new BoundLocalAccess(resolved);
            return applyFlowNarrowing ? host.Narrow(access, resolved) : access;
        }
        if (symbol is ParameterSymbol parameter)
        {
            var access = new BoundParameterAccess(parameter);
            return applyFlowNarrowing ? host.Narrow(access, parameter) : access;
        }

        var expected = host.Expected(syntax);
        var target = expected is null ? null : host.ValueTarget(expected);
        if (target is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumeration)
            symbol = EnumField(scope, enumeration, name) ?? symbol;

        if (InstanceReceiverBinding.Member(scope, name, allowEventAccess) is { } member)
            return member;

        var callee = syntax.Parent is InvocationExpressionSyntax invocation && ReferenceEquals(invocation.Expression, syntax);
        if (callee && symbol is (FieldSymbol or PropertySymbol) and { IsStatic: false } &&
            scope.ContainingSymbol is MethodSymbol { IsStatic: true } &&
            MemberReceiverBinding.MatchingType(host, name, symbol) is { } constructor)
            symbol = constructor;

        var location = identifier.GetLocation();
        if (symbol is null || symbol is TypeSymbol && symbol is not AliasSymbol)
        {
            if (symbol is TypeSymbol known && HiddenCase(host, name, known))
                return Missing(host, syntax);
            if (!callee && target is not null && host.HasCase(name) &&
                UnionCaseValueBinding.Lookup(host, target, name, location) is { } contextual)
                return contextual;

            if (symbol is TypeSymbol type)
                return TypeValue(host, type, location);
            if (scope.LookupType(name) is { } fallback && !HiddenCase(host, name, fallback))
                return TypeValue(host, fallback, location);
            if (scope.LookupNamespace(name) is { } space)
                return new BoundNamespaceExpression(space);
            return Missing(host, syntax);
        }

        switch (symbol)
        {
            case MethodSymbol:
                var methods = MethodCandidates.Current(host.MethodCandidatesNamed(name).OfType<MethodSymbol>().ToImmutableArray());
                return Group(host, methods, location);
            case AliasSymbol { UnderlyingSymbol: TypeSymbol alias }:
                return HiddenCase(host, name, alias) ? Missing(host, syntax) : TypeValue(host, alias, location);
            case NamespaceSymbol space:
                return new BoundNamespaceExpression(space);
            case FieldSymbol or PropertySymbol or EventSymbol:
                if (!host.CheckMember(symbol, location))
                    return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.Inaccessible);
                host.UseMember(symbol, location);
                if (symbol is PropertySymbol { IsExtensionProperty: true } extension)
                {
                    if (InstanceReceiverBinding.Self(scope) is { } receiver)
                        return new BoundMemberAccessExpression(receiver, extension);

                    scope.Diagnostics.ReportSelfNotAvailableInStaticContext(location);
                    return Failure(host, syntax);
                }

                return symbol switch
                {
                    FieldSymbol field => new BoundFieldAccess(field),
                    PropertySymbol property when MemberWriteAccess.FieldOnly(property) is { } storage => new BoundFieldAccess(storage),
                    PropertySymbol property => new BoundPropertyAccess(property),
                    EventSymbol evt when !allowEventAccess => InvocationCalleeBinding.ReadEvent(host, evt, null, location),
                    _ => new BoundMemberAccessExpression(null, symbol)
                };
            default:
                return Failure(host, syntax);
        }
    }

    private static LocalSymbol Recover(IdentifierServices host, LocalSymbol local)
    {
        foreach (var reference in local.DeclaringSyntaxReferences)
        {
            var root = reference.SyntaxTree.GetRoot();
            var span = reference.Span;
            var declaration = root.FindNode(span, getInnermostNodeForTie: true).FirstAncestorOrSelf<VariableDeclaratorSyntax>()
                ?? root.FindToken(span.Start).Parent?.FirstAncestorOrSelf<VariableDeclaratorSyntax>();
            if (declaration is not null && host.RebindLocal(declaration) is { } rebound && !rebound.Type.ContainsErrorType())
                return rebound;
        }
        return local;
    }

    private static FieldSymbol? EnumField(Binder scope, NamedTypeSymbol target, string name)
    {
        foreach (var symbol in scope.LookupSymbols(name))
        {
            if (symbol is not FieldSymbol field)
                continue;
            var owner = field.ContainingType;
            if ((field.IsConst || owner?.TypeKind == TypeKind.Enum) && SymbolEqualityComparer.Default.Equals(owner, target))
                return field;
        }
        return null;
    }

    private static BoundExpression Group(IdentifierServices host, ImmutableArray<MethodSymbol> methods, Location location)
    {
        if (methods.IsDefaultOrEmpty)
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.NotFound);
        var receiver = InstanceReceiverBinding.MethodGroup(host.Scope, methods);
        return receiver is BoundErrorExpression error ? error : host.MemberGroup(receiver, methods, location);
    }

    private static bool HiddenCase(IdentifierServices host, string name, TypeSymbol type)
        => type is NamedTypeSymbol named && named.TryGetUnionCase() is not null && !host.HasCase(name);

    private static BoundExpression TypeValue(IdentifierServices host, TypeSymbol type, Location location)
        => UnionCaseValueBinding.FromType(type, null) ?? new BoundTypeExpression(host.AccessibleType(type, location));

    private static BoundExpression Missing(IdentifierServices host, IdentifierNameSyntax syntax)
    {
        host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(syntax.Identifier.ValueText, syntax.Identifier.GetLocation());
        return Failure(host, syntax);
    }

    private static BoundExpression Failure(IdentifierServices host, IdentifierNameSyntax syntax)
    {
        var error = new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.NotFound);
        host.CacheFailure(syntax, error);
        return error;
    }
}
