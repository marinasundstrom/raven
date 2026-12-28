using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface WithExpressionServices : ObjectInitializerServices
{
    string RecordCloneName { get; }
    ImmutableArray<MethodSymbol> Methods(NamedTypeSymbol owner, string name);
    bool Visible(Symbol member);
    bool Assignable(TypeSymbol target, TypeSymbol source);
    OverloadResolutionResult Resolve(ImmutableArray<MethodSymbol> methods, BoundExpression value,
        BoundExpression receiver, WithExpressionSyntax syntax);
}

internal readonly struct WithExpressionBinding(WithExpressionServices host, DiagnosticBag diagnostics,
    WithExpressionSyntax syntax, BoundExpression receiver, ImmutableArray<WithUpdate> updates)
{
    internal BoundWithExpression Bind(TypeSymbol type)
    {
        if (type.TypeKind == TypeKind.Error)
            return Error(BoundExpressionReason.OtherError);
        if (type is not NamedTypeSymbol owner)
            return Unsupported(type);

        if (owner.IsValueType)
            return Copy(owner, BoundWithStrategyKind.Clone, null, null);

        foreach (var member in owner.GetMembers(host.RecordCloneName))
        {
            if (member is MethodSymbol { IsStatic: false, Parameters.IsEmpty: true, DeclaredAccessibility: Accessibility.Public } clone)
                return Copy(owner, BoundWithStrategyKind.RecordClone, clone, null);
        }

        if (owner is SourceNamedTypeSymbol { IsRecord: true } or
            ConstructedNamedTypeSymbol { OriginalDefinition: SourceNamedTypeSymbol { IsRecord: true } })
        {
            if (CopyConstructor(owner) is { } constructor)
                return Copy(owner, BoundWithStrategyKind.RecordClone, null, constructor);
        }

        var convention = Convention(owner, "Update", BoundWithStrategyKind.UpdateMethod)
            ?? Convention(owner, "With", BoundWithStrategyKind.WithMethod);
        if (convention is not null)
            return convention;

        var calls = MemberCalls(owner, out var failure);
        if (calls is not null)
            return calls;

        if (CloneMethod(owner) is { } method)
            return Copy(method.ReturnType, BoundWithStrategyKind.Clone, method, null);
        if (CopyConstructor(owner) is { } copy)
            return Copy(owner, BoundWithStrategyKind.Clone, null, copy);

        if (failure is not null)
            diagnostics.Report(failure);
        return Unsupported(owner);
    }

    private ImmutableArray<BoundWithAssignment> Assignments()
    {
        if (updates.IsEmpty)
            return [];
        var result = ImmutableArray.CreateBuilder<BoundWithAssignment>(updates.Length);
        foreach (var update in updates)
            result.Add(update.BoundNode);
        return result.MoveToImmutable();
    }

    private BoundWithExpression Unsupported(TypeSymbol type)
    {
        diagnostics.ReportTypeDoesNotSupportWithExpression(
            type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.WithKeyword.GetLocation());
        return Error(BoundExpressionReason.UnsupportedOperation);
    }

    private BoundWithExpression Error(BoundExpressionReason reason) =>
        new(receiver, Assignments(), BoundWithStrategyKind.UpdateMethod, null, [], [], null, null, host.ErrorType, reason);

    private BoundWithExpression Copy(TypeSymbol type, BoundWithStrategyKind strategy, MethodSymbol? clone, MethodSymbol? constructor)
    {
        WithAssignmentBinding.CheckCopy(host, diagnostics, updates);
        return new BoundWithExpression(receiver, Assignments(), strategy, null, [], [], clone, constructor, type);
    }

    private MethodSymbol? CopyConstructor(NamedTypeSymbol owner)
    {
        foreach (var ctor in owner.InstanceConstructors)
        {
            if (!ctor.IsStatic && ctor.Parameters.Length == 1 && ctor.Parameters[0].RefKind == RefKind.None &&
                SymbolEqualityComparer.Default.Equals(ctor.Parameters[0].Type, owner) && host.CanAccess(ctor))
                return ctor;
        }
        return null;
    }

    private MethodSymbol? CloneMethod(NamedTypeSymbol owner)
    {
        MethodSymbol? selected = null;
        foreach (var method in host.Methods(owner, "Clone"))
        {
            if (!method.Parameters.IsEmpty || method.IsGenericMethod || !host.CanAccess(method) ||
                !host.Assignable(owner, method.ReturnType))
                continue;
            if (selected is not null)
            {
                diagnostics.ReportCallIsAmbiguous("Clone", [selected, method], syntax.WithKeyword.GetLocation());
                return null;
            }
            selected = method;
        }
        return selected;
    }

    private BoundWithExpression? Convention(NamedTypeSymbol owner, string name, BoundWithStrategyKind strategy)
    {
        MethodSymbol? selected = null;
        ImmutableArray<Symbol> members = [];
        foreach (var method in host.Methods(owner, name))
        {
            if (method.IsGenericMethod || method.Parameters.Length < updates.Length ||
                !host.CanAccess(method) || !host.Assignable(owner, method.ReturnType))
                continue;

            var mapped = MapParameters(owner, method);
            if (mapped.IsDefault)
                continue;
            if (selected is not null)
            {
                diagnostics.ReportCallIsAmbiguous(name, [selected, method], syntax.WithKeyword.GetLocation());
                return new BoundWithExpression(receiver, Assignments(), strategy, null, [], [], null, null,
                    owner, BoundExpressionReason.Ambiguous);
            }
            selected = method;
            members = mapped;
        }
        return selected is null ? null : new BoundWithExpression(receiver, Assignments(), strategy,
            selected, [], members, null, null, selected.ReturnType);
    }

    private ImmutableArray<Symbol> MapParameters(NamedTypeSymbol owner, MethodSymbol method)
    {
        var members = ImmutableArray.CreateBuilder<Symbol>(method.Parameters.Length);
        var seen = method.Parameters.Length > 1 ? new HashSet<Symbol>(SymbolEqualityComparer.Default) : null;
        // Lowering also keys replacements by symbol, independent of parameter spelling.
        Dictionary<Symbol, BoundWithAssignment>? replacements = null;
        if (updates.Length > 1)
        {
            replacements = new(updates.Length, SymbolEqualityComparer.Default);
            foreach (var update in updates)
                replacements[update.BoundNode.Member] = update.BoundNode;
        }

        var matched = 0;
        foreach (var parameter in method.Parameters)
        {
            if (parameter.RefKind != RefKind.None || string.IsNullOrEmpty(parameter.Name))
                return default;
            var name = parameter.Name;
            var initial = char.ToUpperInvariant(name[0]);
            var member = initial == name[0] ? null : Readable(owner, initial + name[1..]);
            member ??= Readable(owner, name);
            if (member is null || (seen is not null && !seen.Add(member)))
                return default;

            members.Add(member);
            BoundWithAssignment? replacement = null;
            if (replacements is not null)
                replacements.TryGetValue(member, out replacement);
            else if (updates.Length == 1 && SymbolEqualityComparer.Default.Equals(updates[0].BoundNode.Member, member))
                replacement = updates[0].BoundNode;

            TypeSymbol source;
            if (replacement is not null)
            {
                matched++;
                source = replacement.Value.Type ?? host.ErrorType;
            }
            else
                source = member is FieldSymbol field ? field.Type : ((PropertySymbol)member).Type;
            if (!host.Assignable(parameter.Type, source))
                return default;
        }
        return matched == updates.Length ? members.MoveToImmutable() : default;
    }

    private Symbol? Readable(NamedTypeSymbol owner, string name)
    {
        var member = ObjectInitializerBinding.Select(host.Members(owner, name));
        if (member is null || !host.Visible(member))
            return null;
        if (member is PropertySymbol property)
            return property.GetMethod is { } getter && host.CanAccess(getter) ? property : null;
        return member as FieldSymbol;
    }

    private BoundWithExpression? MemberCalls(NamedTypeSymbol owner, out Diagnostic? failure)
    {
        failure = null;
        if (updates.IsEmpty)
            return null;

        var methods = ImmutableArray.CreateBuilder<MethodSymbol>(updates.Length);
        foreach (var update in updates)
        {
            var assignment = update.BoundNode;
            var name = "With" + assignment.Member.Name;
            var candidates = host.Methods(owner, name);
            var applicable = ImmutableArray.CreateBuilder<MethodSymbol>(candidates.Length);
            var visible = false;
            foreach (var candidate in candidates)
            {
                if (!host.CanAccess(candidate))
                    continue;
                visible = true;
                if (candidate.Parameters.Length == 1 && host.Assignable(owner, candidate.ReturnType))
                    applicable.Add(candidate);
            }

            if (applicable.Count == 0)
            {
                if (visible || candidates.IsEmpty)
                    failure = Diagnostic.Create(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext,
                        update.Syntax.Name.GetLocation(), name);
                return null;
            }

            var matches = applicable.DrainToImmutable();
            var resolution = host.Resolve(matches, assignment.Value, receiver, syntax);
            if (resolution.IsAmbiguous)
            {
                diagnostics.ReportCallIsAmbiguous(name, resolution.AmbiguousCandidates, syntax.WithKeyword.GetLocation());
                return null;
            }
            if (resolution.Method is not { } method)
            {
                var expected = matches[0].Parameters[0].Type;
                var actual = assignment.Value.Type ?? host.ErrorType;
                if (actual.TypeKind != TypeKind.Error && expected.TypeKind != TypeKind.Error)
                    failure = Diagnostic.Create(CompilerDiagnostics.CannotConvertFromTypeToType,
                        update.Syntax.Expression.GetLocation(), actual, expected);
                return null;
            }
            methods.Add(method);
        }

        var result = methods.MoveToImmutable();
        return new BoundWithExpression(receiver, Assignments(), BoundWithStrategyKind.WithMemberMethods,
            null, result, [], null, null, result[^1].ReturnType);
    }
}
