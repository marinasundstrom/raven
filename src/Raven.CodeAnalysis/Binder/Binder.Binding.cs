using System;
using System.Diagnostics.CodeAnalysis;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    protected NamedTypeSymbol? LookupCanonicalNamespaceType(NamespaceSymbol owner, string name, int arity)
        => ExpressionNameBinding.NamespaceType(Compilation, owner, name, arity);

    public bool TryBindMemberAccessExpressionAsType(MemberAccessExpressionSyntax syntax, out TypeSymbol type)
    {
        type = ExpressionNameBinding.AsType(this, syntax) ?? Compilation.ErrorTypeSymbol;
        return type.TypeKind != TypeKind.Error;
    }

    public bool TryBindTypeSyntaxAsMemberAccessExpression(TypeSyntax syntax, [NotNullWhen(true)] out BoundExpression? expression)
    {
        expression = ExpressionNameBinding.AsExpression(this, syntax);
        return expression is not null;
    }

    internal BoundExpression BindStaticMethodGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location)
    {
        var accessibleMethods = GetAccessibleMethods(methods, location);

        if (accessibleMethods.IsDefaultOrEmpty)
            return ErrorExpression(reason: BoundExpressionReason.Inaccessible);

        return CreateMethodGroup(receiver, accessibleMethods);
    }

    private BoundMethodGroupExpression CreateMethodGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods)
    {
        Func<TypeSymbol?>? delegateFactory = null;

        if (!methods.IsDefaultOrEmpty && methods.Length == 1)
        {
            var method = methods[0];
            delegateFactory = () => Compilation.GetMethodReferenceDelegate(method);
        }

        return BoundFactory.MethodGroupExpression(receiver, methods, delegateFactory);
    }

    protected ImmutableArray<MethodSymbol> GetAccessibleMethods(
        ImmutableArray<MethodSymbol> methods,
        Location location,
        bool reportIfInaccessible = true)
    {
        if (methods.IsDefaultOrEmpty)
            return methods;

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();

        foreach (var method in methods)
        {
            if (IsSymbolAccessible(method))
                builder.Add(method);
        }

        if (builder.Count > 0)
            return builder.ToImmutable();

        if (reportIfInaccessible)
            EnsureMemberAccessible(methods[0], location, "method");
        return ImmutableArray<MethodSymbol>.Empty;
    }

    protected virtual bool EnsureMemberAccessible(Symbol symbol, Location location, string symbolKind)
    {
        if (symbol is null)
            return true;

        if (symbol.DeclaredAccessibility == Accessibility.NotApplicable)
            return true;

        if (IsSymbolAccessible(symbol))
            return true;

        return false;
    }

    protected void ReportMemberUseDiagnostics(Symbol symbol, Location location)
    {
        if (symbol.ContainingAssembly is PEAssemblySymbol && symbol switch
        {
            MethodSymbol method => method.ReturnType is UnsupportedTupleSignatureType || method.Parameters.Any(p => p.Type is UnsupportedTupleSignatureType),
            PropertySymbol property => property.Type is UnsupportedTupleSignatureType || property.Parameters.Any(p => p.Type is UnsupportedTupleSignatureType),
            FieldSymbol field => field.Type is UnsupportedTupleSignatureType,
            EventSymbol @event => @event.Type is UnsupportedTupleSignatureType,
            _ => false
        })
        {
            _diagnostics.ReportInvalidTupleElementNameMetadata(symbol.Name, location);
            return;
        }
        if (!TryGetObsoleteInfo(symbol, out var message, out var isError))
            return;

        var symbolKind = symbol.Kind.ToString().ToLowerInvariant();
        var display = symbol.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var text = string.IsNullOrWhiteSpace(message)
            ? "No additional details provided."
            : message;

        _diagnostics.ReportObsoleteMember(
            symbolKind,
            display,
            text,
            location,
            isError ? DiagnosticSeverity.Error : DiagnosticSeverity.Warning);
    }

    private static bool TryGetObsoleteInfo(Symbol symbol, out string? message, out bool isError)
    {
        message = null;
        isError = false;

        foreach (var attribute in symbol.GetAttributes())
        {
            var attributeClass = attribute.AttributeClass;
            if (attributeClass is null)
                continue;

            if (!string.Equals(attributeClass.Name, "ObsoleteAttribute", StringComparison.Ordinal) &&
                !string.Equals(attributeClass.Name, "Obsolete", StringComparison.Ordinal))
            {
                continue;
            }

            if (attribute.ConstructorArguments.Length >= 1 &&
                attribute.ConstructorArguments[0].Value is string constructorMessage)
            {
                message = constructorMessage;
            }

            if (attribute.ConstructorArguments.Length >= 2 &&
                attribute.ConstructorArguments[1].Value is bool constructorIsError)
            {
                isError = constructorIsError;
            }

            foreach (var (name, value) in attribute.NamedArguments)
            {
                if (string.Equals(name, "Message", StringComparison.Ordinal) &&
                    value.Value is string namedMessage)
                {
                    message = namedMessage;
                    continue;
                }

                if (string.Equals(name, "IsError", StringComparison.Ordinal) &&
                    value.Value is bool namedIsError)
                {
                    isError = namedIsError;
                }
            }

            return true;
        }

        return false;
    }
}
