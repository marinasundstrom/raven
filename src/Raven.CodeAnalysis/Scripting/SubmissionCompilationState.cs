using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Threading;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Scripting;

internal interface SubmissionServices
{
    SubmissionCompilationState? Previous { get; }
    MetadataReference? PreviousReference { get; }
    AssemblySymbol Assembly { get; }
    AssemblySymbol? ResolveReference(MetadataReference reference);
    IEnumerable<Symbol> GetDeclarations();
}

internal sealed class SubmissionCompilationState(SubmissionServices services)
{
    private readonly SubmissionServices _services = services;
    private readonly object _declarationsGate = new();
    private readonly Dictionary<LocalSymbol, SubmissionVariableSymbol> _variables = new(SymbolEqualityComparer.Default);
    private ImmutableArray<Symbol> _visibleDeclarations;
    private int _variableCount;
    private bool _initialized;

    internal ImmutableArray<Symbol> GetPreviousDeclarations()
    {
        var declarations = _services.Previous?.GetVisibleDeclarations() ?? [];
        ImmutableArray<Symbol>.Builder? mapped = null;
        for (var i = 0; i < declarations.Length; i++)
        {
            if (declarations[i] is MethodSymbol method && MapPreviousMethod(method) is { } replacement)
            {
                mapped ??= declarations.ToBuilder();
                mapped[i] = replacement;
            }
        }

        return mapped?.MoveToImmutable() ?? declarations;
    }

    internal bool TryGetVariable(LocalSymbol local, [NotNullWhen(true)] out SubmissionVariableSymbol? variable)
    {
        EnsureDeclarations();
        return _variables.TryGetValue(local, out variable);
    }

    internal int VariableCount
    {
        get
        {
            EnsureDeclarations();
            return _variableCount;
        }
    }

    internal bool IsPreviousAssembly(AssemblySymbol? assembly)
    {
        if (assembly is null)
            return false;

        for (var previous = _services.Previous; previous is not null; previous = previous._services.Previous)
            if (SymbolEqualityComparer.Default.Equals(previous._services.Assembly, assembly))
                return true;

        return false;
    }

    internal ImmutableArray<Symbol> GetVisibleDeclarations()
    {
        EnsureDeclarations();
        return _visibleDeclarations;
    }

    private void EnsureDeclarations()
    {
        if (Volatile.Read(ref _initialized))
            return;

        lock (_declarationsGate)
        {
            if (_initialized)
                return;

            var values = new Dictionary<string, Symbol>(StringComparer.Ordinal);
            var functions = new List<MethodSymbol>();
            var nextSlot = 0;
            if (_services.Previous is { } previous)
            {
                foreach (var declaration in previous.GetVisibleDeclarations())
                {
                    if (declaration is MethodSymbol method)
                        functions.Add(method);
                    else
                        values[declaration.Name] = declaration;
                }
                nextSlot = previous.VariableCount;
            }

            foreach (var declaration in _services.GetDeclarations())
            {
                switch (declaration)
                {
                    case LocalSymbol local:
                        if (!_variables.TryGetValue(local, out var variable))
                        {
                            variable = new SubmissionVariableSymbol(local, nextSlot);
                            _variables.Add(local, variable);
                        }
                        nextSlot = Math.Max(nextSlot, variable.Slot + 1);
                        values[variable.Name] = variable;
                        break;

                    case MethodSymbol method:
                        functions.Add(method);
                        break;
                }
            }

            var visible = ImmutableArray.CreateBuilder<Symbol>(values.Count + functions.Count);
            visible.AddRange(values.Values);
            visible.AddRange(functions);
            _visibleDeclarations = visible.MoveToImmutable();
            _variableCount = nextSlot;
            Volatile.Write(ref _initialized, true);
        }
    }

    private MethodSymbol? MapPreviousMethod(MethodSymbol method)
    {
        if (method.ContainingAssembly is not { } source || method.ContainingType is not { } owner)
            return null;

        var current = this;
        while (current._services.Previous is { } previous)
        {
            if (current._services.PreviousReference is { } reference && ReferenceEquals(previous._services.Assembly, source))
            {
                var type = _services.ResolveReference(reference)?.GetTypeByMetadataName(owner.MetadataName);
                if (type is not null)
                    foreach (var member in type.GetMembers(method.MetadataName))
                        if (member is MethodSymbol candidate && HaveEquivalentSignature(method, candidate))
                            return candidate;
                break;
            }
            current = previous;
        }

        return null;
    }

    private static bool HaveEquivalentSignature(MethodSymbol source, MethodSymbol metadata)
    {
        var left = source.Parameters;
        var right = metadata.Parameters;
        if (source.Arity != metadata.Arity || left.Length != right.Length)
            return false;

        for (var i = 0; i < left.Length; i++)
            if (left[i].RefKind != right[i].RefKind || !HaveEquivalentType(left[i].Type, right[i].Type))
                return false;

        return true;
    }

    private static bool HaveEquivalentType(TypeSymbol source, TypeSymbol metadata)
    {
        if (ReferenceEquals(source, metadata))
            return true;
        if (source is ArrayTypeSymbol || metadata is ArrayTypeSymbol)
            return source is ArrayTypeSymbol a && metadata is ArrayTypeSymbol b &&
                a.Rank == b.Rank && HaveEquivalentType(a.ElementType, b.ElementType);

        var special = source.SpecialType;
        if (special != metadata.SpecialType)
            return false;
        if (special != SpecialType.None && source is not NamedTypeSymbol { IsGenericType: true })
            return true;

        if (source is TypeParameterSymbol || metadata is TypeParameterSymbol)
            return source is TypeParameterSymbol x && metadata is TypeParameterSymbol y &&
                x.OwnerKind == y.OwnerKind && x.Ordinal == y.Ordinal;

        if (source.MetadataName != metadata.MetadataName)
            return false;
        if (source is not NamedTypeSymbol left || metadata is not NamedTypeSymbol right)
            return source is not NamedTypeSymbol && metadata is not NamedTypeSymbol;

        // A submission and its emitted image have distinct symbol instances.
        if (left.ContainingType is { } owner)
        {
            if (right.ContainingType is not { } other || !HaveEquivalentType(owner, other))
                return false;
        }
        else if (right.ContainingType is not null ||
            left.ContainingNamespace?.ToMetadataName() != right.ContainingNamespace?.ToMetadataName())
        {
            return false;
        }

        var arguments = left.TypeArguments;
        var candidates = right.TypeArguments;
        if (arguments.Length != candidates.Length)
            return false;
        for (var i = 0; i < arguments.Length; i++)
            if (!HaveEquivalentType(arguments[i], candidates[i]))
                return false;

        return true;
    }
}
