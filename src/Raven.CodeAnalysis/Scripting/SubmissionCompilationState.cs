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
        if (source.Arity != metadata.Arity || source.Parameters.Length != metadata.Parameters.Length)
            return false;

        for (var i = 0; i < source.Parameters.Length; i++)
        {
            if (source.Parameters[i].RefKind != metadata.Parameters[i].RefKind ||
                !HaveEquivalentType(source.Parameters[i].Type, metadata.Parameters[i].Type))
            {
                return false;
            }
        }

        return true;
    }

    private static bool HaveEquivalentType(TypeSymbol source, TypeSymbol metadata)
    {
        if (source.SpecialType != SpecialType.None || metadata.SpecialType != SpecialType.None)
            return source.SpecialType == metadata.SpecialType;

        if (!string.Equals(source.MetadataName, metadata.MetadataName, StringComparison.Ordinal))
            return false;

        return source is not NamedTypeSymbol sourceNamed ||
            metadata is not NamedTypeSymbol metadataNamed ||
            sourceNamed.TypeArguments.Length == metadataNamed.TypeArguments.Length;
    }
}
