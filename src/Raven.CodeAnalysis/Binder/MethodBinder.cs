using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal class MethodBinder(MethodSymbol methodSymbol, Binder parent)
    : TypeMemberBinder(parent, methodSymbol.ContainingType!)
{
    private readonly object _scopeStateGate = new();
    private MethodScopeState? _scopeState;
    private int _scopeStateBuildCount;

    public override Symbol ContainingSymbol => methodSymbol;

    public override TypeSymbol? LookupType(string name)
    {
        // Signature binding can look up a type before the value parameters are complete.
        foreach (var parameter in methodSymbol.TypeParameters)
        {
            if (parameter.Name == name)
                return parameter;
        }

        return base.LookupType(name);
    }

    public override Symbol? LookupSymbol(string name)
    {
        if (GetScopeState().ParametersByName.TryGetValue(name, out var parameter))
            return parameter;

        return base.LookupSymbol(name) ?? BindingRuntime.SymbolLookup.GetGlobalMembersSourceFirst(name).FirstOrDefault();
    }

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        if (node is ParameterSyntax parameter)
            return SyntaxReferenceKey.TryCreate(parameter, out var key) &&
                GetScopeState().ParametersBySyntax.TryGetValue(key, out var symbol) ? symbol : null;

        return node switch
        {
            MethodDeclarationSyntax or ConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax
                or InitializerBlockDeclarationSyntax or FinallyDeclarationSyntax or OperatorDeclarationSyntax
                or ConversionOperatorDeclarationSyntax or AccessorDeclarationSyntax or PropertyDeclarationSyntax
                or ArrowTypeClauseSyntax => methodSymbol,
            _ => base.BindDeclaredSymbol(node),
        };
    }

    public MethodSymbol GetMethodSymbol() => methodSymbol;

    internal ImmutableArray<ParameterSymbol> GetCachedParametersForTesting() => GetScopeState().Parameters;

    internal int ScopeStateBuildCountForTesting => _scopeStateBuildCount;

    private int SignatureVersion => methodSymbol is SourceMethodSymbol source ? source.SignatureVersion : 0;

    private MethodScopeState GetScopeState()
    {
        var state = Volatile.Read(ref _scopeState);
        if (state is not null && state.SignatureVersion == SignatureVersion)
            return state;

        lock (_scopeStateGate)
        {
            var version = SignatureVersion;
            if (_scopeState is { } current && current.SignatureVersion == version)
                return current;

            var created = CreateScopeState(version);
            _scopeStateBuildCount++;
            Volatile.Write(ref _scopeState, created);
            return created;
        }
    }

    private MethodScopeState CreateScopeState(int version)
    {
        var parameters = methodSymbol.Parameters;
        var names = new Dictionary<string, ParameterSymbol>(parameters.Length, StringComparer.Ordinal);
        var declarations = new Dictionary<SyntaxReferenceKey, ParameterSymbol>(parameters.Length);
        foreach (var parameter in parameters)
        {
            if (parameter.Name != "_" && !parameter.HasImplicitName)
                names.TryAdd(parameter.Name, parameter);

            foreach (var reference in parameter.DeclaringSyntaxReferences)
                declarations.TryAdd(new SyntaxReferenceKey(reference.SyntaxTree, reference.Span), parameter);
        }

        return new MethodScopeState(version, parameters, names, declarations);
    }

    // The dictionaries are built privately and never mutated after publication.
    private sealed record MethodScopeState(
        int SignatureVersion,
        ImmutableArray<ParameterSymbol> Parameters,
        IReadOnlyDictionary<string, ParameterSymbol> ParametersByName,
        IReadOnlyDictionary<SyntaxReferenceKey, ParameterSymbol> ParametersBySyntax);

    protected override bool IsInUnsafeContext
    {
        get
        {
            if (methodSymbol.IsUnsafe)
                return true;

            foreach (var reference in methodSymbol.DeclaringSyntaxReferences)
            {
                var modifiers = reference.GetSyntax() switch
                {
                    MethodDeclarationSyntax method => method.Modifiers,
                    ConstructorDeclarationSyntax constructor => constructor.Modifiers,
                    ParameterlessConstructorDeclarationSyntax initializer => initializer.Modifiers,
                    InitializerBlockDeclarationSyntax block => block.Modifiers,
                    FinallyDeclarationSyntax finalizer => finalizer.Modifiers,
                    FunctionStatementSyntax function => function.Modifiers,
                    _ => SyntaxTokenList.Empty
                };
                if (modifiers.Any(static m => m.Kind == SyntaxKind.UnsafeKeyword))
                    return true;
            }

            return base.IsInUnsafeContext;
        }
    }
}
