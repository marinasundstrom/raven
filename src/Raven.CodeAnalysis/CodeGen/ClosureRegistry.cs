using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

// Each emitting type owns its frames. A lambda's incoming environment and the
// locals captured during one invocation of that lambda have separate lifetimes.
internal sealed class ClosureRegistry(TypeGenerator host)
{
    private readonly Dictionary<LambdaSymbol, LambdaClosure> _lambdas = new(SymbolEqualityComparer.Default);
    private readonly Dictionary<MethodSymbol, LambdaClosure> _methods = new(SymbolEqualityComparer.Default);
    private readonly Dictionary<MethodSymbol, LambdaClosure> _activations = new(SymbolEqualityComparer.Default);
    private readonly HashSet<LambdaSymbol> _shared = new(SymbolEqualityComparer.Default);

    internal LambdaClosure? FindLambda(LambdaSymbol lambda) =>
        _lambdas.TryGetValue(lambda, out var frame) ? frame : null;

    internal LambdaClosure? FindMethod(MethodSymbol method)
    {
        if (_methods.TryGetValue(method, out var frame))
            return frame;

        return method.UnderlyingSymbol is MethodSymbol underlying && !ReferenceEquals(underlying, method) &&
            _methods.TryGetValue(underlying, out var original) ? original : null;
    }

    private TypeGenerator? OtherHost(NamedTypeSymbol? type)
    {
        if (type is null || SymbolEqualityComparer.Default.Equals(type, host.TypeSymbol))
            return null;

        var generator = host.CodeGen.GetOrCreateTypeGenerator(type);
        return ReferenceEquals(generator, host) ? null : generator;
    }

    internal LambdaClosure EnsureLambda(SourceLambdaSymbol lambda)
    {
        if (lambda.ClosureFrameType is null)
            lambda.SetClosureFrameType(ClosureFrameSymbolFactory.Create(lambda));

        if (host.TypeSymbol is SynthesizedAsyncStateMachineTypeSymbol machine)
        {
            var owner = OtherHost(machine.AsyncMethod.ContainingType) ??
                OtherHost(machine.AsyncMethod.ContainingSymbol as NamedTypeSymbol);
            if (owner is not null)
                return owner.EnsureLambdaClosure(lambda);
        }

        if (_shared.Contains(lambda))
            return _lambdas[lambda];

        var captures = OuterCaptures(lambda);
        // Iteration temporaries require a fresh environment on each evaluation.
        if (HasIterationLocal(captures))
            return OwnFrame(lambda, captures);

        var scope = FirstOwner(captures);
        if (scope is not MethodSymbol)
        {
            // A captureless lambda may still depend on the enclosing method's type slots.
            for (var current = lambda.ContainingSymbol; current is not null; current = current.ContainingSymbol)
            {
                if (current is SourceMethodSymbol generic && !generic.TypeParameters.IsDefaultOrEmpty)
                {
                    scope = generic;
                    break;
                }
            }
        }

        LambdaClosure frame;
        if (SourceOwner(scope) is { } method)
        {
            if (OtherHost(method.ContainingType) is { } generator)
                return generator.EnsureLambdaClosure(lambda);
            frame = EnsureMethod(method, captures);
        }
        else if (scope is SourceLambdaSymbol parent && !SymbolEqualityComparer.Default.Equals(parent, lambda))
        {
            frame = EnsureLambda(parent);
            frame.EnsureFields(captures);
        }
        else
        {
            return OwnFrame(lambda, captures);
        }

        _lambdas[lambda] = frame;
        return frame;
    }

    private LambdaClosure OwnFrame(SourceLambdaSymbol lambda, ImmutableArray<Symbol> captures)
    {
        if (_lambdas.TryGetValue(lambda, out var frame))
        {
            frame.EnsureFields(captures);
            return frame;
        }

        var created = host.CreateClosure(lambda, captures, true);
        _lambdas.Add(lambda, created);
        return created;
    }

    internal LambdaClosure Activation(MethodSymbol owner, ImmutableArray<Symbol> captures)
    {
        if (_activations.TryGetValue(owner, out var frame))
        {
            frame.EnsureFields(captures);
            return frame;
        }

        if (owner is SourceMethodSymbol { ClosureFrameType: null } source)
            source.SetClosureFrameType(ClosureFrameSymbolFactory.Create(owner));

        var created = host.CreateClosure(owner, captures, owner is not LambdaSymbol);
        _activations.Add(owner, created);
        return created;
    }

    internal LambdaClosure EnsureMethod(SourceMethodSymbol method, ImmutableArray<Symbol> captures)
    {
        if (method.ClosureFrameType is null)
            method.SetClosureFrameType(ClosureFrameSymbolFactory.Create(method));

        var owner = NearestOwner(captures, out var multiple);
        if (multiple)
        {
            var owned = ImmutableArray.CreateBuilder<Symbol>();
            foreach (var capture in captures)
            {
                if (SymbolEqualityComparer.Default.Equals(capture.ContainingSymbol, owner))
                    owned.Add(capture);
            }
            captures = owned.ToImmutable();
        }

        // A self-only local function still belongs to the enclosing method.
        var scope = owner ?? FirstOwner(captures);
        if (scope is not MethodSymbol && Declaration(method) is FunctionStatementSyntax function)
        {
            var model = host.Compilation.GetSemanticModel(function.SyntaxTree);
            foreach (var ancestor in function.Ancestors())
            {
                if (model.GetDeclaredSymbol(ancestor) is MethodSymbol enclosing)
                {
                    scope = enclosing;
                    break;
                }
            }
        }

        LambdaClosure frame;
        if (SourceOwner(scope) is { } source && !SymbolEqualityComparer.Default.Equals(source, method))
        {
            if (OtherHost(source.ContainingType) is { } generator)
                return generator.Closures.Activation(source, captures);
            frame = Activation(source, captures);
        }
        else if (FindMethod(method) is { } existing)
        {
            existing.EnsureFields(captures);
            frame = existing;
        }
        else
        {
            frame = Activation(method, captures);
        }

        _methods[method] = frame;
        return frame;
    }

    internal LambdaClosure Share(MethodSymbol owner, ImmutableArray<Symbol> captures,
        IReadOnlyList<LambdaSymbol> lambdas, IReadOnlyList<SourceMethodSymbol>? functions)
    {
        var frame = Activation(owner, captures);
        foreach (var lambda in lambdas)
        {
            if (lambda is SourceLambdaSymbol source && !HasIterationLocal(source.CapturedVariables))
            {
                _lambdas[source] = frame;
                _shared.Add(source);
            }
        }

        if (functions is not null)
        {
            foreach (var function in functions)
                _methods[function] = frame;
        }

        return frame;
    }

    internal void CreateTypes()
    {
        foreach (var frame in _lambdas.Values)
            frame.CreateType();
        foreach (var frame in _activations.Values)
            frame.CreateType();
    }

    private static SourceMethodSymbol? SourceOwner(Symbol? owner) =>
        owner as SourceMethodSymbol ?? (owner as MethodSymbol)?.UnderlyingSymbol as SourceMethodSymbol;

    private static Symbol? FirstOwner(ImmutableArray<Symbol> captures)
    {
        foreach (var capture in captures)
        {
            if (capture?.ContainingSymbol is { } owner)
                return owner;
        }
        return null;
    }

    private static SourceMethodSymbol? NearestOwner(ImmutableArray<Symbol> captures, out bool multiple)
    {
        SourceMethodSymbol? nearest = null;
        multiple = false;
        foreach (var capture in captures)
        {
            if (capture is not (LocalSymbol or ParameterSymbol) || capture.ContainingSymbol is not SourceMethodSymbol candidate)
                continue;

            if (nearest is not null)
            {
                if (SymbolEqualityComparer.Default.Equals(nearest, candidate))
                    continue;

                multiple = true;
                if (SpanLength(candidate) >= SpanLength(nearest))
                    continue;
            }

            nearest = candidate;
        }
        return nearest;
    }

    private static int SpanLength(MethodSymbol method)
    {
        var references = method.DeclaringSyntaxReferences;
        return references.IsDefaultOrEmpty ? int.MaxValue : references[0].Span.Length;
    }

    private static bool HasIterationLocal(ImmutableArray<Symbol> captures)
    {
        foreach (var capture in captures)
        {
            if (capture is LocalSymbol { IsImplicitlyDeclared: true })
                return true;
        }
        return false;
    }

    private static ImmutableArray<Symbol> OuterCaptures(SourceLambdaSymbol lambda)
    {
        // Nested lambdas can capture this lambda's own locals. Keep them off its incoming frame.
        var captures = lambda.CapturedVariables;
        ImmutableArray<Symbol>.Builder? filtered = null;
        for (var i = 0; i < captures.Length; i++)
        {
            if (DeclaredWithin(captures[i], lambda))
            {
                if (filtered is null)
                {
                    filtered = ImmutableArray.CreateBuilder<Symbol>();
                    filtered.AddRange(captures, i);
                }
            }
            else
            {
                filtered?.Add(captures[i]);
            }
        }
        return filtered?.ToImmutable() ?? captures;
    }

    private static bool DeclaredWithin(Symbol capture, SourceLambdaSymbol lambda)
    {
        if (SymbolEqualityComparer.Default.Equals(capture.ContainingSymbol, lambda))
            return true;

        foreach (var reference in capture.DeclaringSyntaxReferences)
        {
            foreach (var declaration in lambda.DeclaringSyntaxReferences)
            {
                if (reference.SyntaxTree == declaration.SyntaxTree && declaration.Span.Contains(reference.Span))
                    return true;
            }
        }
        return false;
    }

    private static SyntaxNode? Declaration(MethodSymbol method)
    {
        var references = method.DeclaringSyntaxReferences;
        return references.IsDefaultOrEmpty ? null : references[0].GetSyntax();
    }

    internal static ImmutableArray<Symbol> Captures(Compilation compilation, SourceMethodSymbol method)
    {
        var captures = method.CapturedVariables;
        if (!captures.IsDefaultOrEmpty)
            return captures;

        return Declaration(method) is FunctionStatementSyntax function
            ? compilation.GetSemanticModel(function.SyntaxTree).GetCapturedVariables(function)
            : ImmutableArray<Symbol>.Empty;
    }
}
