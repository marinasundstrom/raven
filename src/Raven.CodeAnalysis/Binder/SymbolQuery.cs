using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct SymbolQuery(
    string Name,
    TypeSymbol? ContainingType = null,
    int? Arity = null,
    bool? IsStatic = null)
{
    public IEnumerable<Symbol> Lookup(Binder binder)
    {
        IEnumerable<Symbol> symbols;
        var containingType = NormalizeContainingType(ContainingType);
        if (containingType is TypeParameterSymbol typeParameter)
        {
            symbols = LookupTypeParameterMembers(binder, typeParameter);
        }
        else if (containingType is not null)
        {
            symbols = IsStatic == true
                ? ResolveStaticMembersIncludingBaseTypes(containingType, Name)
                : ResolveInstanceMembersIncludingInterfaces(binder, containingType, Name);
        }
        else
        {
            symbols = binder.LookupSymbols(Name);
        }

        var isStatic = IsStatic;
        var arity = Arity;

        if (isStatic.HasValue)
        {
            var requireStatic = isStatic.Value;
            symbols = symbols.Where(symbol =>
            {
                if (symbol is TypeSymbol)
                    return requireStatic;

                return symbol.IsStatic == requireStatic;
            });
        }

        if (arity.HasValue)
            symbols = symbols.Where(s => s is MethodSymbol m && SupportsArgumentCount(m.Parameters, arity.Value));

        // Indexers are accessed through element access, never by their metadata name.
        symbols = symbols.Where(static symbol =>
            symbol is not PropertySymbol { IsIndexer: true } &&
            (symbol is not MethodSymbol method || !IsNeverInvocableRuntimeMethod(method)));

        if (containingType?.TypeKind == TypeKind.Interface &&
            ((TypeBindingHost)binder).Runtime is RuntimeSelfTypeServices { HasNativeSelfContract: true } runtime)
            symbols = symbols.Where(symbol => symbol switch
            {
                MethodSymbol method => !RuntimeSelfTypes.Contains(runtime, method),
                PropertySymbol property => !RuntimeSelfTypes.Contains(runtime, property.Type),
                _ => true
            });
        return symbols;
    }

    public IEnumerable<MethodSymbol> LookupMethods(Binder binder) =>
        Lookup(binder).OfType<MethodSymbol>();

    private static bool IsNeverInvocableRuntimeMethod(MethodSymbol method)
    {
        return string.Equals(method.Name, "Finalize", StringComparison.Ordinal);
    }

    private static IEnumerable<Symbol> ResolveInstanceMembersIncludingInterfaces(Binder binder, TypeSymbol type, string name)
    {
        // For interface-typed receivers we need to flatten inherited interface members because
        // reflection-backed GetMembers(name) does not reliably include members from base interfaces
        // (for example IEnumerator<T>.MoveNext()).
        //
        // For concrete receivers, however, implemented interface members must not leak into
        // ordinary member lookup. In particular, explicit interface members like IList.Add(object)
        // on ImmutableList<T> should only be callable when the receiver is typed as the interface.

        if (type is not NamedTypeSymbol named)
            return type.GetMembers(name);

        var seen = new HashSet<Symbol>(SignatureComparer.Instance);
        var results = new List<Symbol>();
        var overrides = new OverrideLookup();

        void AddFrom(NamedTypeSymbol t)
        {
            foreach (var m in t.GetMembers(name))
            {
                if (IsExplicitInterfaceImplementation(m))
                    continue;

                if (m is MethodSymbol method && !overrides.TryInclude(method))
                    continue;

                // Ignore return type for the purpose of de-duplication; this matches .NET interface hiding patterns.
                if (seen.Add(m))
                    results.Add(m);
            }
        }

        // 1) Declared + base types (class/struct inheritance). These should win over interface members.
        for (NamedTypeSymbol? t = named; t is not null; t = t.BaseType)
            AddFrom(t);

        // 2) Only interface receivers flatten their inherited interfaces.
        if (named.TypeKind == TypeKind.Interface)
        {
            foreach (var iface in named.AllInterfaces)
                AddFrom(iface);

            var objectType = ((TypeBindingHost)binder).Runtime.GetSpecialType(SpecialType.System_Object);
            if (objectType is not ErrorTypeSymbol)
                AddFrom(objectType);
        }

        return results;
    }

    private static IEnumerable<Symbol> ResolveStaticMembersIncludingBaseTypes(TypeSymbol type, string name)
    {
        if (type is not NamedTypeSymbol named || named.TypeKind == TypeKind.Interface)
            return type.GetMembers(name);

        var seen = new HashSet<Symbol>(SignatureComparer.Instance);
        var results = new List<Symbol>();

        for (NamedTypeSymbol? current = named; current is not null; current = current.BaseType)
        {
            foreach (var member in current.GetMembers(name))
            {
                if (IsExplicitInterfaceImplementation(member))
                    continue;

                if (seen.Add(member))
                    results.Add(member);
            }
        }

        return results;
    }

    private IEnumerable<Symbol> LookupTypeParameterMembers(Binder binder, TypeParameterSymbol typeParameter)
    {
        binder.EnsureTypeParameterConstraintTypesResolved(ImmutableArray.Create(typeParameter));

        var preferStaticMembers = IsStatic == true;
        var runtime = ((TypeBindingHost)binder).Runtime;
        var constraintTypes = GetConstraintLookupTypes(runtime, typeParameter, includeObjectMembers: !preferStaticMembers);
        if (constraintTypes.IsDefaultOrEmpty)
            return Enumerable.Empty<Symbol>();

        var seenSignatures = new HashSet<Symbol>(SignatureComparer.Instance);
        var results = new List<Symbol>(typeParameter.GetMembers(Name).Where(m => m.IsStatic == preferStaticMembers));

        foreach (var constraint in constraintTypes)
        {
            var members = preferStaticMembers
                ? GetStaticAbstractConstraintMembers(constraint)
                : ResolveInstanceMembersIncludingInterfaces(binder, constraint, Name);

            foreach (var member in members)
            {
                if (!seenSignatures.Add(member))
                    continue;

                if (runtime is RuntimeSelfTypeServices { HasNativeSelfContract: true } services)
                {
                    if (member is MethodSymbol method && RuntimeSelfTypes.Contains(services, method))
                    {
                        results.Add(new NativeSelfMethodSymbol(services, typeParameter, method));
                        continue;
                    }
                    if (member is PropertySymbol property && RuntimeSelfTypes.Contains(services, property.Type))
                    {
                        results.Add(new NativeSelfPropertySymbol(services, typeParameter, property));
                        continue;
                    }
                }
                results.Add(member);
            }
        }

        return results;
    }

    private IEnumerable<Symbol> GetStaticAbstractConstraintMembers(TypeSymbol constraint)
    {
        if (constraint.TypeKind != TypeKind.Interface)
            return Enumerable.Empty<Symbol>();

        var interfaces = constraint is NamedTypeSymbol named
            ? new[] { constraint }.Concat(named.AllInterfaces)
            : new[] { constraint };
        var name = Name;
        return interfaces.SelectMany(type => type.GetMembers(name)).Where(IsStaticAbstractMember);
    }

    private static bool IsStaticAbstractMember(Symbol member)
    {
        if (!member.IsStatic)
            return false;

        return member switch
        {
            MethodSymbol method => method.IsAbstract,
            PropertySymbol property => property.GetMethod?.IsAbstract == true || property.SetMethod?.IsAbstract == true,
            _ => false
        };
    }

    internal static bool IsExplicitInterfaceImplementation(Symbol member)
    {
        return member switch
        {
            MethodSymbol method => !method.ExplicitInterfaceImplementations.IsDefaultOrEmpty,
            PropertySymbol property => !property.ExplicitInterfaceImplementations.IsDefaultOrEmpty,
            EventSymbol @event => !@event.ExplicitInterfaceImplementations.IsDefaultOrEmpty,
            _ => false
        };
    }

    private static ImmutableArray<TypeSymbol> GetConstraintLookupTypes(
        TypeBindingRuntime runtime,
        TypeParameterSymbol typeParameter,
        bool includeObjectMembers)
    {
        var builder = ImmutableArray.CreateBuilder<TypeSymbol>();
        var seen = new HashSet<TypeSymbol>(SymbolEqualityComparer.Default);
        var hasValueTypeConstraint = (typeParameter.ConstraintKind & TypeParameterConstraintKind.ValueType) != 0;
        var hasReferenceTypeConstraint = (typeParameter.ConstraintKind & TypeParameterConstraintKind.ReferenceType) != 0;

        foreach (var constraint in typeParameter.ConstraintTypes)
        {
            if (constraint is ErrorTypeSymbol)
                continue;

            if (seen.Add(constraint))
                builder.Add(constraint);
        }

        if (hasValueTypeConstraint)
        {
            var valueType = runtime.GetSpecialType(SpecialType.System_ValueType);
            if (seen.Add(valueType))
                builder.Add(valueType);
        }

        if (hasReferenceTypeConstraint || (includeObjectMembers && !hasValueTypeConstraint))
        {
            var objectType = runtime.GetSpecialType(SpecialType.System_Object);
            if (seen.Add(objectType))
                builder.Add(objectType);
        }

        return builder.DrainToImmutable();
    }

    private static TypeSymbol? NormalizeContainingType(TypeSymbol? type)
    {
        while (type is AliasSymbol alias && alias.UnderlyingSymbol is TypeSymbol aliasType)
            type = aliasType;

        if (type is LiteralTypeSymbol literal)
            return literal.UnderlyingType;

        if (type is NullableTypeSymbol nullable)
            return nullable.UnderlyingType;

        return type;
    }

    // The most-derived declaration wins when only the return type differs.
    private sealed class SignatureComparer : IEqualityComparer<Symbol>
    {
        internal static readonly SignatureComparer Instance = new();

        public bool Equals(Symbol? x, Symbol? y)
        {
            if (ReferenceEquals(x, y))
                return true;
            if (x is null || y is null || x.Kind != y.Kind || x.Name != y.Name)
                return false;
            if (x is not MethodSymbol left || y is not MethodSymbol right)
                return true;
            if (left.Arity != right.Arity || left.Parameters.Length != right.Parameters.Length)
                return false;

            // Compare generic methods in the same type parameter scope.
            if (left.Arity != 0)
                right = right.Construct(left.TypeParameters.Cast<TypeSymbol>().ToArray());
            return OverloadSignatureComparison.HaveEquivalentParameterTypes(left.Parameters, right.Parameters);
        }

        public int GetHashCode(Symbol symbol) => symbol is MethodSymbol method
            ? HashCode.Combine(method.Name, method.Arity, method.Parameters.Length)
            : HashCode.Combine(symbol.Kind, symbol.Name);
    }

    private static bool SupportsArgumentCount(ImmutableArray<ParameterSymbol> parameters, int argumentCount)
    {
        var hasParamsParameter = parameters.Length > 0 && parameters[^1].IsVarParams;
        if (!hasParamsParameter && argumentCount > parameters.Length)
            return false;

        var required = parameters.Length;
        while (required > 0 &&
               (parameters[required - 1].HasExplicitDefaultValue || parameters[required - 1].IsVarParams))
            required--;

        return argumentCount >= required;
    }
}
