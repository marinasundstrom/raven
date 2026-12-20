using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : CollectionBuilderServices, CollectionBuilderLookup
{
    BoundExpression? CollectionExpressionServices.BindRuntimeMap(SyntaxNode syntax, SeparatedSyntaxList<CollectionElementSyntax> elements,
        NamedTypeSymbol target)
    {
        if (Compilation.ResolveMapLiteral(target) is not { } binding)
            return null;
        var services = (DictionaryExpressionServices)this;
        var keyType = target.TypeArguments[0];
        var valueType = target.TypeArguments[1];
        // Copy through HashMap's checked bulk constructor so a duplicate key cannot silently overwrite a value.
        var statements = new List<BoundStatement>();
        BoundLocalAccess Capture(string name, BoundExpression expression)
        {
            var local = CreateTempLocal(name, expression.Type!, syntax);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, expression)]));
            return new BoundLocalAccess(local);
        }

        DictionaryEntryBinding BindDictionaryEntryElement(ExpressionSyntax key, ExpressionSyntax value, TypeSymbol kt, TypeSymbol vt)
            => new(services.ConvertPart(key, services.BindPart(key, kt), kt), services.ConvertPart(value, services.BindPart(value, vt), vt));

        var items = Capture("entries", new BoundObjectCreationExpression(binding.ListConstructor, []));
        foreach (var element in elements)
        {
            var entry = element switch
            {
                DictionaryElementSyntax item => BindDictionaryEntryElement(item.Key, item.Value, keyType, valueType),
                DictionarySpreadElementSyntax item => BindDictionaryEntryElement(item.Key, item.Value, keyType, valueType),
                _ => null
            };
            if (entry is null)
            {
                ReportCannotConvertFromTypeToType("collection spread or comprehension", target.ToDisplayString(), element.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            }

            var key = Capture("key", entry.Key);
            var value = Capture("value", entry.Value);
            var itemPair = new BoundObjectCreationExpression(binding.PairConstructor, [key, value]);
            statements.Add(new BoundExpressionStatement(new BoundInvocationExpression(binding.AddPair, [itemPair], items)));
        }
        var result = new BoundObjectCreationExpression(binding.MapConstructor, [items, new BoundPropertyAccess(binding.Comparer)]);
        statements.Add(new BoundExpressionStatement(ApplyConversion(result, target, Compilation.ClassifyConversion(result.Type!, target), syntax)));
        return new BoundBlockExpression(statements, target);
    }

    NamedTypeSymbol? CollectionBuilderLookup.LookupBuilder(string metadataName)
        => Compilation.GetTypeByMetadataName(metadataName);

    TypeSymbol? CollectionExpressionServices.SpanItem(TypeSymbol? target)
        => TryGetSpanElementType(target, out var item) ? item : null;

    bool CollectionExpressionServices.HasBuilder(NamedTypeSymbol target)
        => CollectionBuilderDiscovery.Find(this, target) is not null;

    bool CollectionExpressionServices.AcceptsArray(NamedTypeSymbol target)
    {
        if (!TryGetIEnumerableElementType(target, out var item))
            return false;
        var conversion = Compilation.ClassifyConversion(Compilation.CreateArrayTypeSymbol(item), target);
        return conversion.Exists && conversion.IsImplicit;
    }

    (string Exposed, string Implementation) CollectionDefaultServices.ItemDefaults => Compilation.DefaultItemCollectionTypes;

    (string Exposed, string Implementation) CollectionDefaultServices.KeyedDefaults => Compilation.DefaultKeyedCollectionTypes;

    NamedTypeSymbol? CollectionDefaultServices.LookupProvider(string metadataName) => Compilation.GetTypeByMetadataName(metadataName);

    bool CollectionDefaultServices.CanAccessProviderMember(MethodSymbol member) => IsSymbolAccessible(member);

    MethodSymbol? CollectionDefaultServices.LookupAdd(NamedTypeSymbol target, int parameterCount)
    {
        foreach (var member in new SymbolQuery("Add", target, IsStatic: false).Lookup(this))
        {
            if (member is MethodSymbol method && method.Parameters.Length == parameterCount && IsSymbolAccessible(method))
                return method;
        }
        return null;
    }

    void CollectionDefaultServices.ReportInvalidProvider(SyntaxNode syntax, string destination)
        => ReportCannotConvertFromTypeToType("collection literal", destination, syntax.GetLocation());

    BoundExpression CollectionExpressionServices.ConvertUnion(BoundExpression expression, TypeSymbol target, SyntaxNode syntax)
        => expression.Type is { } source && IsAssignable(target, source, out var conversion)
            ? ApplyConversion(expression, target, conversion, syntax) : expression;

    BoundExpression? CollectionExpressionServices.Build(SyntaxNode syntax, TypeSymbol target,
        IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
    {
        if (target is not NamedTypeSymbol named || CollectionBuilderDiscovery.Find(this, named) is not { } factory)
            return null;

        var methods = factory.Builder.GetMembers(factory.Method).OfType<MethodSymbol>().Where(static method => method.IsStatic).ToImmutableArray();
        if (methods.IsDefaultOrEmpty)
            return null;

        var accessible = GetAccessibleMethods(methods, syntax.GetLocation(), reportIfInaccessible: false);
        return CollectionBuilderBinding.Bind(this, syntax, named, accessible, elements, nodes);
    }

    MethodSymbol CollectionBuilderServices.ConstructFactory(MethodSymbol method, ImmutableArray<TypeSymbol> arguments)
    {
        try
        {
            return method.Construct(arguments.ToArray());
        }
        catch
        {
            // Keep the open candidate available for ordinary inference.
            return method;
        }
    }

    ImmutableArray<MethodSymbol> CollectionBuilderServices.DistinctFactories(ImmutableArray<MethodSymbol> methods)
        => DistinctMethodCandidates(methods);

    MethodSymbol? CollectionBuilderServices.ResolveFactory(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode syntax)
    {
        var result = OverloadResolver.ResolveOverload(methods, arguments, Compilation,
            binder: this, canBindLambda: EnsureLambdaCompatible, callSyntax: syntax);
        return result.Success ? result.Method : null;
    }

    MethodSymbol? CollectionBuilderServices.InferFactory(MethodSymbol method, BoundArgument[] arguments)
        => OverloadResolver.ApplyTypeArgumentInference(method, null, arguments, Compilation, this, ImmutableArray<TypeSymbol>.Empty);

    TypeSymbol? CollectionBuilderServices.ParamsItem(TypeSymbol type)
        => TryGetVarParamsElementType(type, out var element) ? element : null;

    int? CollectionBuilderServices.ArgumentCost(TypeSymbol source, TypeSymbol target)
        => IsAssignable(target, source, out var conversion) ? conversion.IsIdentity ? 0 : 1 : null;

    int? CollectionBuilderServices.ReturnCost(TypeSymbol source, TypeSymbol target)
    {
        var conversion = Compilation.ClassifyConversion(source, target);
        return conversion.Exists && conversion.IsImplicit ? conversion.IsIdentity ? 0 : 1 : null;
    }

    BoundExpression? CollectionBuilderServices.InvokeFactory(MethodSymbol method, BoundArgument[] arguments,
        NamedTypeSymbol target, SyntaxNode syntax)
    {
        var converted = ConvertArguments(method.Parameters, arguments, syntax);
        BoundExpression invocation = new BoundInvocationExpression(method, converted);
        if (!SymbolEqualityComparer.Default.Equals(method.ReturnType, target))
        {
            var conversion = Compilation.ClassifyConversion(method.ReturnType, target);
            if (!conversion.Exists || !conversion.IsImplicit)
                return null;
            invocation = ApplyConversion(invocation, target, conversion, syntax);
        }

        ReportMemberUseDiagnostics(method, syntax.GetLocation());
        return invocation;
    }

    BoundExpression? CollectionExpressionServices.BindEnumerable(SyntaxNode syntax, NamedTypeSymbol target,
        IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
    {
        if (!TryGetIEnumerableElementType(target, out var item))
            return null;

        var array = Compilation.CreateArrayTypeSymbol(item);
        var conversion = Compilation.ClassifyConversion(array, target);
        if (!conversion.Exists || !conversion.IsImplicit)
            return null;

        var converted = CollectionExpressionBinding.ConvertItems(this, elements, nodes, item, syntax);
        return ApplyConversion(new BoundCollectionExpression(array, converted), target, conversion, syntax);
    }

    BoundExpression CollectionExpressionServices.ConvertItem(BoundExpression item, TypeSymbol target, SyntaxNode node, SyntaxNode? diagnosticSite)
    {
        if (target.TypeKind == TypeKind.Error || !ShouldAttemptConversion(item))
            return item;
        if (IsAssignable(target, item, out var conversion))
            return ApplyConversion(item, target, conversion, node);
        if (diagnosticSite is not null && item.Type is { } source)
            ReportCollectionConversion(diagnosticSite, source, target);
        return item;
    }

    void CollectionExpressionServices.ValidateSpread(TypeSymbol source, TypeSymbol target, SyntaxNode syntax)
    {
        if (!IsAssignable(target, source, out _))
            ReportCollectionConversion(syntax, source, target);
    }

    int? CollectionExpressionServices.KnownLength(IReadOnlyList<BoundExpression> elements, SyntaxNode syntax)
        => GetKnownArrayLength(elements, syntax);

    TypeSymbol CollectionExpressionServices.InferredArray(TypeSymbol element, int? length)
        => Compilation.CreateArrayTypeSymbol(element, fixedLength: length);

    BoundExpression CollectionExpressionServices.InvalidCollection(SyntaxNode syntax, TypeSymbol? invalidArray)
    {
        if (invalidArray is not null)
            ReportCannotConvertFromTypeToType("array expression",
                invalidArray.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
    }
}
