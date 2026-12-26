using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class AttributeBinder(Symbol owner, Binder parent) : BlockBinder(owner, parent)
{
    public override Symbol ContainingSymbol { get; } = owner;

    public override BoundNode GetOrBind(SyntaxNode node)
    {
        if (node is AttributeSyntax attribute)
            return BindAttribute(attribute);

        return base.GetOrBind(node);
    }

    public override SymbolInfo BindSymbol(SyntaxNode node)
    {
        if (node is AttributeSyntax attribute)
        {
            var bound = BindAttribute(attribute);
            return bound.GetSymbolInfo();
        }

        return base.BindSymbol(node);
    }

    internal BoundExpression BindAttribute(AttributeSyntax attribute)
    {
        // Source-core declarations include the attribute classes themselves. Do not
        // retain an early result before their constructors and constants are bound.
        var canCache = Compilation.Options.MetadataImportOptions?.UseSourceCore != true ||
            Compilation.SourceDeclarationsComplete;
        if (canCache && TryGetCachedBoundNode(attribute) is BoundExpression cached)
            return cached;

        var bound = BindAttributeCore(attribute);
        if (canCache)
            CacheBoundNode(attribute, bound);
        return bound;
    }

    private BoundExpression BindAttributeCore(AttributeSyntax attribute)
    {
        if (HasIncompleteAttributeName(attribute.Name))
            return ErrorExpression(reason: BoundExpressionReason.NotFound);

        var attributeType = BindAttributeType(attribute.Name);

        if (attributeType is null)
        {
            var typeExpression = BindTypeSyntaxAsExpression(attribute.Name);

            if (typeExpression is not BoundTypeExpression boundType || boundType.Type is not NamedTypeSymbol resolvedType)
                return ErrorExpression(reason: BoundExpressionReason.NotFound);

            attributeType = resolvedType;
        }

        if (attributeType.TypeKind != TypeKind.Error)
        {
            var validated = EnsureTypeAccessible(attributeType, attribute.Name.GetLocation());
            if (validated.TypeKind == TypeKind.Error)
                return new BoundErrorExpression(attributeType, null, BoundExpressionReason.Inaccessible);
        }

        var argumentList = attribute.ArgumentList;
        var argumentSyntaxes = argumentList?.Arguments ?? SeparatedSyntaxList<ArgumentSyntax>.Empty;

        var buffer = argumentSyntaxes.Count == 0 ? Array.Empty<BoundArgument>() : new BoundArgument[argumentSyntaxes.Count];
        var count = 0;
        var position = 0;
        ImmutableArray<BoundObjectInitializerEntry>.Builder? namedAssignments = null;
        var hasErrors = false;

        foreach (var argumentSyntax in argumentSyntaxes)
        {
            var name = argumentSyntax.NameColon?.Name.Identifier.ValueText;
            if (!string.IsNullOrEmpty(name) &&
                BindNamedArgument(attributeType, name, argumentSyntax.Expression, ref hasErrors) is { } assignment)
            {
                (namedAssignments ??= ImmutableArray.CreateBuilder<BoundObjectInitializerEntry>()).Add(assignment);
                continue;
            }

            // Only positional arguments advance the target parameter index.
            var index = argumentSyntax.NameColon is null ? position++ : -1;
            var targetType = GetParameterType(attributeType, index, enumOnly: false);
            var enumTargetType = targetType ?? GetParameterType(attributeType, index, enumOnly: true);
            BoundExpression boundArgumentExpression;
            if (enumTargetType is not null &&
                TryBindAttributeEnumConstant(argumentSyntax.Expression, enumTargetType, out var enumConstant))
            {
                boundArgumentExpression = enumConstant;
            }
            else if (TryBindImportedAttributeEnumConstant(argumentSyntax.Expression, out enumConstant))
            {
                boundArgumentExpression = enumConstant;
            }
            else
            {
                boundArgumentExpression = targetType is null
                    ? BindExpression(argumentSyntax.Expression)
                    : BindAttributeArgumentExpression(argumentSyntax.Expression, targetType);
            }

            var hasArgumentErrors = boundArgumentExpression is BoundErrorExpression ||
                boundArgumentExpression.Type?.ContainsErrorType() == true;

            if (hasArgumentErrors)
            {
                hasErrors = true;
            }
            else if (!AttributeDataFactory.TryCreateTypedConstant(boundArgumentExpression, out _))
            {
                _diagnostics.ReportAttributeArgumentMustBeConstant(argumentSyntax.Expression.GetLocation());
                boundArgumentExpression = new BoundErrorExpression(
                    boundArgumentExpression.Type ?? Compilation.ErrorTypeSymbol,
                    null,
                    BoundExpressionReason.ConstantExpected);
                hasErrors = true;
            }

            if (string.IsNullOrEmpty(name))
                name = null;

            var isSpread = argumentSyntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken;
            buffer[count++] = new BoundArgument(boundArgumentExpression, RefKind.None, name, argumentSyntax, isSpread);
        }

        if (hasErrors)
            return new BoundErrorExpression(attributeType, null, BoundExpressionReason.ArgumentBindingFailed);

        var arguments = count == buffer.Length ? buffer : buffer[..count];
        var resolution = OverloadResolver.ResolveOverload(attributeType.Constructors, arguments, Compilation, binder: this, callSyntax: attribute);

        if (resolution.Success)
        {
            var constructor = resolution.Method!;

            if (!EnsureMemberAccessible(constructor, attribute.Name.GetLocation(), "constructor"))
                return new BoundErrorExpression(attributeType, constructor, BoundExpressionReason.Inaccessible);

            var converted = ConvertArguments(constructor.Parameters, arguments, attribute);
            var initializer = namedAssignments is not null
                ? new BoundObjectInitializer(namedAssignments.ToImmutable())
                : null;
            return new BoundObjectCreationExpression(constructor, converted, initializer: initializer);
        }

        if (resolution.IsAmbiguous)
        {
            _diagnostics.ReportCallIsAmbiguous(attributeType.Name, resolution.AmbiguousCandidates, attribute.GetLocation());
            return new BoundErrorExpression(
                attributeType,
                null,
                BoundExpressionReason.Ambiguous,
                ImmutableArray.CreateRange(resolution.AmbiguousCandidates, static c => (Symbol)c));
        }

        _diagnostics.ReportNoOverloadForMethod("constructor for type", attributeType.Name, arguments.Length, attribute.GetLocation());
        return new BoundErrorExpression(attributeType, null, BoundExpressionReason.OverloadResolutionFailed);
    }

    private BoundExpression BindAttributeArgumentExpression(ExpressionSyntax expression, TypeSymbol targetType)
    {
        using var _ = PushTargetType(targetType, expression);
        return BindExpression(expression);
    }

    private bool TryBindAttributeEnumConstant(ExpressionSyntax expression, TypeSymbol targetType, out BoundExpression bound)
    {
        bound = null!;

        targetType = targetType.UnwrapLiteralType() ?? targetType;
        if (targetType is not NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType)
            return false;

        var memberName = expression switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            MemberBindingExpressionSyntax memberBinding => memberBinding.Name.Identifier.ValueText,
            _ => null
        };

        if (string.IsNullOrEmpty(memberName))
            return false;

        var field = GetFieldsByName(enumType, memberName)
            .FirstOrDefault()
            ?? new SymbolQuery(memberName, enumType, IsStatic: true)
                .Lookup(this)
                .OfType<FieldSymbol>()
                .FirstOrDefault();
        if (field is null)
            return false;

        bound = new BoundMemberAccessExpression(new BoundTypeExpression(enumType), field);
        return true;
    }

    private static IEnumerable<FieldSymbol> GetFieldsByName(NamedTypeSymbol type, string name)
    {
        foreach (var member in type.GetMembers(name).OfType<FieldSymbol>())
            yield return member;

        foreach (var member in type.GetMembers().OfType<FieldSymbol>())
        {
            if (member.Name == name)
                yield return member;
        }
    }

    private bool TryBindImportedAttributeEnumConstant(ExpressionSyntax expression, out BoundExpression bound)
    {
        bound = null!;

        if (expression is not IdentifierNameSyntax identifier)
            return false;

        var memberName = identifier.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return false;

        var field = LookupSymbols(memberName)
            .OfType<FieldSymbol>()
            .FirstOrDefault(static field => field.ContainingType?.TypeKind == TypeKind.Enum);
        if (field?.ContainingType is not NamedTypeSymbol enumType)
            return false;

        bound = new BoundMemberAccessExpression(new BoundTypeExpression(enumType), field);
        return true;
    }

    private static TypeSymbol? GetParameterType(NamedTypeSymbol attributeType, int position, bool enumOnly)
    {
        if (position < 0)
            return null;

        TypeSymbol? target = null;
        foreach (var constructor in attributeType.Constructors)
        {
            if (constructor.IsStatic || constructor.Parameters.Length <= position)
                continue;

            var candidate = constructor.Parameters[position].Type;
            if (enumOnly)
            {
                candidate = candidate.UnwrapLiteralType() ?? candidate;
                if (candidate is not NamedTypeSymbol { TypeKind: TypeKind.Enum })
                    continue;
            }

            if (target is not null && !HaveSameTypeIdentity(target, candidate))
                return null;

            if (target is null || enumOnly)
                target = candidate;
        }

        return target;
    }

    private static bool HaveSameTypeIdentity(TypeSymbol left, TypeSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left is NamedTypeSymbol leftNamed &&
            right is NamedTypeSymbol rightNamed)
        {
            return string.Equals(
                leftNamed.ToFullyQualifiedMetadataName(),
                rightNamed.ToFullyQualifiedMetadataName(),
                StringComparison.Ordinal);
        }

        return false;
    }

    private NamedTypeSymbol? BindAttributeType(TypeSyntax attributeName)
    {
        var hasSuffix = HasAttributeSuffix(attributeName);
        if (!hasSuffix)
        {
            var suffixed = TryAppendAttributeSuffix(attributeName);
            if (suffixed is not null && TryBindAttributeTypeCore(suffixed, out var resolved))
                return resolved;
        }

        if (TryBindAttributeTypeCore(attributeName, out var unsuffixedResolved))
            return unsuffixedResolved;

        return TryResolveAttributeTypeFallback(attributeName, hasSuffix);
    }

    private bool TryBindAttributeTypeCore(
        TypeSyntax attributeName,
        out NamedTypeSymbol? resolved)
    {
        if (TryBindNamedTypeFromTypeSyntax(attributeName, out resolved, reportDiagnostics: false))
            return true;

        resolved = null;
        return false;
    }

    private NamedTypeSymbol? TryResolveAttributeTypeFallback(TypeSyntax attributeName, bool hasAttributeSuffix)
    {
        if (!hasAttributeSuffix)
        {
            var withSuffix = TryLookupAttributeType(attributeName, appendAttributeSuffix: true);
            if (withSuffix is not null)
                return withSuffix;
        }

        return TryLookupAttributeType(attributeName, appendAttributeSuffix: false);
    }

    private static bool HasIncompleteAttributeName(TypeSyntax attributeName)
        => attributeName.DescendantTokens().Any(static token => token.IsMissing);

    private BoundObjectInitializerAssignmentEntry? BindNamedArgument(
        NamedTypeSymbol attributeType, string name, ExpressionSyntax expression, ref bool hasErrors)
    {
        var member = FindAttributeNamedMember(attributeType, name);
        if (member is null)
            return null;

        var memberKind = member is PropertySymbol ? "property" : "field";
        if (!EnsureMemberAccessible(member, expression.GetLocation(), memberKind))
            hasErrors = true;

        var boundValue = BindExpression(expression);
        if (boundValue is BoundErrorExpression)
        {
            hasErrors = true;
        }
        else if (!AttributeDataFactory.TryCreateTypedConstant(boundValue, out _))
        {
            _diagnostics.ReportAttributeArgumentMustBeConstant(expression.GetLocation());
            boundValue = new BoundErrorExpression(
                boundValue.Type ?? Compilation.ErrorTypeSymbol,
                null,
                BoundExpressionReason.ConstantExpected);
            hasErrors = true;
        }

        return new BoundObjectInitializerAssignmentEntry(member, boundValue);
    }

    private static Symbol? FindAttributeNamedMember(NamedTypeSymbol attributeType, string name)
    {
        for (NamedTypeSymbol? current = attributeType; current is not null; current = current.BaseType as NamedTypeSymbol)
        {
            FieldSymbol? fallback = null;
            foreach (var member in current.GetMembers(name))
            {
                if (member.IsStatic)
                    continue;

                if (member is PropertySymbol { SetMethod: not null })
                    return member;

                if (member is FieldSymbol field)
                    fallback ??= field;
            }

            if (fallback is not null)
                return fallback;
        }

        return null;
    }

    private static TypeSyntax? TryAppendAttributeSuffix(TypeSyntax syntax)
    {
        return syntax switch
        {
            IdentifierNameSyntax identifier => SyntaxFactory.IdentifierName(
                SyntaxFactory.Identifier(AppendAttributeSuffix(identifier.Identifier.ValueText))),
            GenericNameSyntax generic => SyntaxFactory.GenericName(
                SyntaxFactory.Identifier(AppendAttributeSuffix(generic.Identifier.ValueText)),
                generic.TypeArgumentList),
            QualifiedNameSyntax qualified => TryAppendAttributeSuffix(qualified.Right) is UnqualifiedNameSyntax suffixedRight
                ? SyntaxFactory.QualifiedName(qualified.Left, qualified.DotToken, suffixedRight)
                : null,
            AliasQualifiedNameSyntax aliasQualified => TryAppendAttributeSuffix(aliasQualified.Name) is SimpleNameSyntax suffixedName
                ? SyntaxFactory.AliasQualifiedName(aliasQualified.Alias, aliasQualified.ColonColonToken, suffixedName)
                : null,
            _ => null
        };
    }

    private NamedTypeSymbol? TryLookupAttributeType(TypeSyntax attributeName, bool appendAttributeSuffix)
    {
        switch (attributeName)
        {
            case IdentifierNameSyntax identifier:
                {
                    var candidateName = AppendAttributeSuffixIfNeeded(identifier.Identifier.ValueText, appendAttributeSuffix);
                    return FindAccessibleNamedType(candidateName, 0);
                }

            case GenericNameSyntax generic:
                {
                    var candidateName = AppendAttributeSuffixIfNeeded(generic.Identifier.ValueText, appendAttributeSuffix);
                    return FindAccessibleNamedType(candidateName, TypeNameSyntaxFacts.Arity(generic));
                }

            case QualifiedNameSyntax qualified when qualified.Right is IdentifierNameSyntax rightIdentifier:
                {
                    var container = TryLookupNamespaceOrType(qualified.Left);
                    if (container is null)
                        return null;

                    var candidateName = AppendAttributeSuffixIfNeeded(rightIdentifier.Identifier.ValueText, appendAttributeSuffix);
                    return TryLookupNestedNamedType(container, candidateName, arity: 0);
                }

            case QualifiedNameSyntax qualified when qualified.Right is GenericNameSyntax rightGeneric:
                {
                    var container = TryLookupNamespaceOrType(qualified.Left);
                    if (container is null)
                        return null;

                    var candidateName = AppendAttributeSuffixIfNeeded(rightGeneric.Identifier.ValueText, appendAttributeSuffix);
                    return TryLookupNestedNamedType(container, candidateName, TypeNameSyntaxFacts.Arity(rightGeneric));
                }

            case AliasQualifiedNameSyntax aliasQualified:
                {
                    var container = TryLookupAliasTarget(aliasQualified.Alias);
                    if (container is null)
                        return null;

                    switch (aliasQualified.Name)
                    {
                        case IdentifierNameSyntax identifierName:
                            {
                                var candidateName = AppendAttributeSuffixIfNeeded(identifierName.Identifier.ValueText, appendAttributeSuffix);
                                return TryLookupNestedNamedType(container, candidateName, arity: 0);
                            }
                        case GenericNameSyntax genericName:
                            {
                                var candidateName = AppendAttributeSuffixIfNeeded(genericName.Identifier.ValueText, appendAttributeSuffix);
                                return TryLookupNestedNamedType(container, candidateName, TypeNameSyntaxFacts.Arity(genericName));
                            }
                    }

                    break;
                }
        }

        return null;
    }

    private NamespaceOrTypeSymbol? TryLookupNamespaceOrType(TypeSyntax syntax)
    {
        switch (syntax)
        {
            case IdentifierNameSyntax identifier:
                {
                    var ns = LookupNamespace(identifier.Identifier.ValueText);
                    if (ns is not null)
                        return ns;

                    var type = FindAccessibleNamedType(identifier.Identifier.ValueText, 0);
                    if (type is not null)
                        return type;

                    return LookupType(identifier.Identifier.ValueText) as NamespaceOrTypeSymbol;
                }

            case AliasQualifiedNameSyntax aliasQualified:
                {
                    return TryLookupAliasTarget(aliasQualified.Alias);
                }

            case QualifiedNameSyntax qualified when qualified.Right is IdentifierNameSyntax rightIdentifier:
                {
                    var left = TryLookupNamespaceOrType(qualified.Left);
                    if (left is null)
                        return null;

                    if (left is NamespaceSymbol namespaceSymbol)
                    {
                        var nestedNamespace = namespaceSymbol.LookupNamespace(rightIdentifier.Identifier.ValueText);
                        if (nestedNamespace is not null)
                            return nestedNamespace;
                    }

                    return TryLookupNestedNamedType(left, rightIdentifier.Identifier.ValueText, arity: 0);
                }
        }

        return null;
    }

    private NamespaceOrTypeSymbol? TryLookupAliasTarget(IdentifierNameSyntax alias)
    {
        var symbol = LookupSymbol(alias.Identifier.ValueText);
        return symbol switch
        {
            NamespaceSymbol namespaceSymbol => namespaceSymbol,
            NamedTypeSymbol typeSymbol => typeSymbol,
            _ => null
        };
    }

    private static NamedTypeSymbol? TryLookupNestedNamedType(NamespaceOrTypeSymbol container, string name, int arity)
    {
        return TypeLookupUtilities.SelectBestNamedTypeByArity(
            container.GetTypeMembers(name, arity).Select(NormalizeDefinition),
            arity);
    }

    private static string AppendAttributeSuffix(string name)
    {
        return name.EndsWith("Attribute", StringComparison.Ordinal)
            ? name
            : string.Concat(name, "Attribute");
    }

    private static string AppendAttributeSuffixIfNeeded(string name, bool append)
    {
        if (!append)
            return name;

        return AppendAttributeSuffix(name);
    }

    private static bool HasAttributeSuffix(TypeSyntax syntax)
    {
        return syntax switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText.EndsWith("Attribute", StringComparison.Ordinal),
            GenericNameSyntax generic => generic.Identifier.ValueText.EndsWith("Attribute", StringComparison.Ordinal),
            QualifiedNameSyntax qualified => HasAttributeSuffix(qualified.Right),
            AliasQualifiedNameSyntax aliasQualified => HasAttributeSuffix(aliasQualified.Name),
            _ => false
        };
    }
}
