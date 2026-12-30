using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TypeExpressionServices
{
    Binder Scope { get; }
    bool UnsafeEnabled { get; }
    TypeSymbol Accessible(TypeSymbol type, Location location);
    NamedTypeSymbol? Find(string name, int arity);
    NamedTypeSymbol? Canonical(NamespaceSymbol owner, string name, int arity);
    TypeSymbol? Construct(NamedTypeSymbol definition, GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments);
}

internal static class TypeExpressionBinding
{
    internal static BoundExpression Bind(TypeExpressionServices host, TypeSyntax syntax)
    {
        while (syntax is ParenthesizedTypeSyntax group)
            syntax = group.Type;

        var scope = host.Scope;
        var compilation = scope.Compilation;
        var expression = syntax switch
        {
            NullTypeSyntax => new BoundTypeExpression(compilation.NullTypeSymbol),
            UnitTypeSyntax => new BoundTypeExpression(compilation.GetSpecialType(SpecialType.System_Unit)),
            PredefinedTypeSyntax predefined => new BoundTypeExpression(compilation.ResolvePredefinedType(predefined)),
            FunctionTypeSyntax or UnionTypeSyntax or NullableTypeSyntax or IntersectionTypeSyntax or AssociatedTypeSyntax
                => new BoundTypeExpression(scope.BindTypeSyntaxAndReport(syntax)),
            IdentifierNameSyntax id => Identifier(host, id),
            GenericNameSyntax generic => Name(host, generic, Arguments(host, generic)),
            QualifiedNameSyntax qualified => Qualified(host, qualified),
            PointerTypeSyntax pointer => Element(host, pointer.ElementType, pointer),
            ArrayTypeSyntax array => Element(host, array.ElementType, array),
            TupleTypeSyntax tuple => Tuple(host, tuple),
            _ => Error(host, BoundExpressionReason.NotFound)
        };

        if (expression is BoundTypeExpression type && compilation.Options.RuntimeUnitContract is { MapClrVoidToUnit: true } &&
            type.TypeSymbol.SpecialType == SpecialType.System_Void)
            return new BoundTypeExpression(compilation.GetSpecialType(SpecialType.System_Unit));

        return expression;
    }

    private static BoundExpression Error(TypeExpressionServices host, BoundExpressionReason reason = BoundExpressionReason.TypeMismatch)
        => new BoundErrorExpression(host.Scope.Compilation.ErrorTypeSymbol, null, reason);

    private static BoundExpression Element(TypeExpressionServices host, TypeSyntax element, TypeSyntax syntax)
    {
        if (syntax is PointerTypeSyntax && !host.UnsafeEnabled)
        {
            host.Scope.Diagnostics.ReportPointerTypeRequiresUnsafe(syntax.GetLocation());
            return Error(host);
        }

        if (Bind(host, element) is not BoundTypeExpression bound)
            return Error(host);
        if (bound.TypeSymbol.ContainsErrorType())
            return bound;
        var compilation = host.Scope.Compilation;
        return new BoundTypeExpression(syntax is ArrayTypeSyntax array
            ? Binder.ApplyArrayRanks(compilation, array, bound.TypeSymbol)
            : compilation.CreatePointerTypeForTarget(bound.TypeSymbol));
    }

    private static BoundExpression Tuple(TypeExpressionServices host, TupleTypeSyntax syntax)
    {
        var elements = syntax.Elements;
        var types = new (string? name, TypeSymbol type)[elements.Count];
        for (var i = 0; i < elements.Count; i++)
        {
            var element = elements[i];
            if (Bind(host, element.Type) is not BoundTypeExpression bound)
                return Error(host);
            types[i] = (element.NameColon?.Name.Identifier.ValueText, bound.TypeSymbol);
        }
        return new BoundTypeExpression(host.Scope.Compilation.CreateTupleTypeSymbol(types));
    }

    internal static ImmutableArray<TypeSymbol> Arguments(TypeExpressionServices host, GenericNameSyntax generic)
    {
        var list = generic.TypeArgumentList;
        if (TypeNameSyntaxFacts.HasOmittedTypeArguments(list))
            return [];

        var inputs = list.Arguments;
        if (inputs.Count != TypeNameSyntaxFacts.Arity(generic))
            return default;

        var builder = ImmutableArray.CreateBuilder<TypeSymbol>(inputs.Count);
        foreach (var input in inputs)
        {
            if (input.Type.IsMissing || Bind(host, input.Type) is not BoundTypeExpression bound)
                return default;
            builder.Add(bound.TypeSymbol);
        }
        return builder.MoveToImmutable();
    }

    private static BoundExpression Identifier(TypeExpressionServices host, IdentifierNameSyntax syntax)
    {
        var resolution = host.Scope.BindTypeSyntax(syntax);
        if (resolution.Success)
            return new BoundTypeExpression(host.Accessible(resolution.ResolvedType!, syntax.GetLocation()));
        if (resolution.IsAmbiguous)
        {
            host.Scope.ReportResolveTypeResultDiagnostics(resolution, syntax);
            return new BoundTypeExpression(host.Scope.Compilation.ErrorTypeSymbol);
        }
        return Name(host, syntax, []);
    }

    internal static BoundExpression Name(TypeExpressionServices host, SimpleNameSyntax syntax, ImmutableArray<TypeSymbol> arguments)
    {
        if (arguments.IsDefault)
            return Error(host);

        var name = syntax.Identifier.ValueText;
        var generic = syntax as GenericNameSyntax;
        var arity = generic is null ? 0 : TypeNameSyntaxFacts.Arity(generic);
        var symbol = host.Scope.LookupType(name);
        if (symbol is null && generic is null && host.Scope.LookupNamespace(name) is { } ns)
            return new BoundNamespaceExpression(ns);

        var location = syntax.GetLocation();
        if (symbol is NamedTypeSymbol named)
        {
            // A constructed alias already supplies its arguments.
            if (named.ConstructedFrom is { } original && !SymbolEqualityComparer.Default.Equals(original, named))
            {
                if (arguments.IsEmpty)
                    return new BoundTypeExpression(host.Accessible(named, location));
                host.Scope.Diagnostics.ReportTypeRequiresTypeArguments(name, 0, location);
                return Error(host);
            }
            var definition = named.ConstructedFrom as NamedTypeSymbol ?? named;
            if (definition.Arity == arity)
                return Finish(host, definition, syntax, arguments);
        }
        else if (symbol is not null)
        {
            return new BoundTypeExpression(host.Accessible(symbol, location));
        }

        if (host.Find(name, arity) is { } alternate)
            return Finish(host, alternate, syntax, arguments);
        if (symbol is NamedTypeSymbol other)
        {
            host.Scope.Diagnostics.ReportTypeRequiresTypeArguments(name, other.Arity, location);
            return Error(host);
        }

        host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, location);
        return Error(host, BoundExpressionReason.NotFound);
    }

    private static BoundExpression Qualified(TypeExpressionServices host, QualifiedNameSyntax syntax)
    {
        var left = Bind(host, syntax.Left);
        var ns = (left as BoundNamespaceExpression)?.Namespace;
        var owner = (left as BoundTypeExpression)?.TypeSymbol;
        if (ns is null && (owner is null || owner.ContainsErrorType()))
            return Error(host, BoundExpressionReason.NotFound);

        if (syntax.Right is not SimpleNameSyntax right)
            return Error(host, BoundExpressionReason.NotFound);
        var name = right.Identifier.ValueText;
        var generic = right as GenericNameSyntax;
        var arguments = generic is null ? ImmutableArray<TypeSymbol>.Empty : Arguments(host, generic);
        if (arguments.IsDefault)
            return Error(host);
        var arity = generic is null ? 0 : TypeNameSyntaxFacts.Arity(generic);
        var members = ns is null ? owner!.GetMembers(name) : ns.GetMembers(name);
        foreach (var member in members)
        {
            if (ns is not null && generic is null && member is NamespaceSymbol child)
                return new BoundNamespaceExpression(child);
            if (member is NamedTypeSymbol type && type.Arity == arity)
                return Finish(host, type, right, arguments);
        }

        if (ns is not null)
        {
            if (arguments.IsEmpty && host.Canonical(ns, name, arity) is { TypeKind: not TypeKind.Error } metadata)
                return Finish(host, metadata, right, arguments);
            host.Scope.Diagnostics.ReportTypeOrNamespaceNameDoesNotExistInTheNamespace(name, ns.Name, right.GetLocation());
        }
        else
        {
            host.Scope.Diagnostics.ReportMemberDoesNotContainDefinition(owner!.Name, name, right.GetLocation());
        }
        return Error(host, BoundExpressionReason.NotFound);
    }

    private static BoundExpression Finish(TypeExpressionServices host, NamedTypeSymbol definition, SimpleNameSyntax syntax,
        ImmutableArray<TypeSymbol> arguments)
    {
        if (host.Accessible(definition, syntax.GetLocation()).TypeKind == TypeKind.Error)
            return Error(host);
        if (arguments.IsEmpty)
            return new BoundTypeExpression(definition);

        var type = host.Construct(definition, (GenericNameSyntax)syntax, arguments);
        if (type is null)
            return Error(host);

        if (syntax.Parent is QualifiedNameSyntax && type is ConstructedNamedTypeSymbol nested &&
            nested.TypeArguments.Any(static argument => argument is TypeParameterSymbol) &&
            nested.Construct(arguments.ToArray()) is NamedTypeSymbol substituted)
            return new BoundTypeExpression(substituted);
        return new BoundTypeExpression(type);
    }
}
