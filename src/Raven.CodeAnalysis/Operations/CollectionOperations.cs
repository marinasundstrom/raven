using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class CollectionOperationImplementation(
    SemanticModel semanticModel,
    BoundCollectionExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Collection, syntax, bound.Type, isImplicit), CollectionOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var syntaxElements = (Syntax as CollectionExpressionSyntax)?.Elements ?? default;
        var elements = ImmutableArray.CreateRange(bound.Elements);
        var aligned = elements.Length == syntaxElements.Count;
        var builder = ImmutableArray.CreateBuilder<Operation>(elements.Length);
        for (var i = 0; i < elements.Length; i++)
        {
            var source = aligned ? syntaxElements[i] : Syntax;
            builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, elements[i], source));
        }

        return builder.DrainToImmutable();
    }
}

internal sealed class DictionaryOperationImplementation(
    SemanticModel semanticModel,
    BoundDictionaryExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Dictionary, syntax, bound.Type, isImplicit), DictionaryOperation
{
    public ImmutableArray<Operation> Elements => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not CollectionExpressionSyntax collection)
            return [];

        var syntaxElements = collection.Elements;
        var elements = ImmutableArray.CreateRange(bound.Elements);
        if (elements.Length != syntaxElements.Count)
            return [];

        var builder = ImmutableArray.CreateBuilder<Operation>(elements.Length);
        for (var i = 0; i < elements.Length; i++)
        {
            var source = syntaxElements[i];
            Operation child = elements[i] switch
            {
                DictionaryEntryBinding entry => new DictionaryElementOperationImplementation(SemanticModel, entry, source, isImplicit: false),
                DictionarySpreadBinding spread => new DictionarySpreadElementOperationImplementation(SemanticModel, spread, source, isImplicit: false),
                DictionaryComprehensionBinding comprehension => new DictionaryComprehensionOperationImplementation(SemanticModel, comprehension, source, isImplicit: false)
            };
            builder.Add(child);
        }

        return builder.DrainToImmutable();
    }
}

internal sealed class CollectionComprehensionOperationImplementation(
    SemanticModel semanticModel,
    BoundCollectionComprehensionExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.CollectionComprehension, syntax, bound.Type, isImplicit), CollectionComprehensionOperation
{
    public LocalSymbol IterationLocal => bound.IterationLocal;

    public TypeSymbol ElementType => bound.ElementType;

    private Operation? _source;

    public Operation? Source
    {
        get
        {
            _ = ChildOperations;
            return _source;
        }
    }

    private Operation? _condition;

    public Operation? Condition
    {
        get
        {
            _ = ChildOperations;
            return _condition;
        }
    }

    private Operation? _selector;

    public Operation? Selector
    {
        get
        {
            _ = ChildOperations;
            return _selector;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var comprehension = Syntax as CollectionComprehensionElementSyntax;
        _source = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Source, comprehension?.Source ?? Syntax);
        _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Condition, comprehension?.Condition ?? Syntax);
        _selector = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Selector, comprehension?.Selector ?? Syntax);

        return ImmutableArray.CreateBuilder<Operation>(_condition is null ? 2 : 3)
            .AddIfNotNull(_source)
            .AddIfNotNull(_condition)
            .AddIfNotNull(_selector)
            .DrainToImmutable();
    }
}

internal sealed class DictionaryComprehensionOperationImplementation(
    SemanticModel semanticModel,
    DictionaryComprehensionBinding bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.DictionaryComprehension, syntax, null, isImplicit), DictionaryComprehensionOperation
{
    public LocalSymbol IterationLocal => bound.IterationLocal;

    public TypeSymbol KeyType => bound.KeyType;

    public TypeSymbol ValueType => bound.ValueType;

    private Operation? _source;

    public Operation? Source
    {
        get
        {
            _ = ChildOperations;
            return _source;
        }
    }

    private Operation? _condition;

    public Operation? Condition
    {
        get
        {
            _ = ChildOperations;
            return _condition;
        }
    }

    private Operation? _keySelector;

    public Operation? KeySelector
    {
        get
        {
            _ = ChildOperations;
            return _keySelector;
        }
    }

    private Operation? _valueSelector;

    public Operation? ValueSelector
    {
        get
        {
            _ = ChildOperations;
            return _valueSelector;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var comprehension = Syntax as DictionaryComprehensionElementSyntax;
        _source = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Source, comprehension?.Source ?? Syntax);
        _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Condition, comprehension?.Condition ?? Syntax);
        _keySelector = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.KeySelector, comprehension?.KeySelector ?? Syntax);
        _valueSelector = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.ValueSelector, comprehension?.ValueSelector ?? Syntax);

        return ImmutableArray.CreateBuilder<Operation>(_condition is null ? 3 : 4)
            .AddIfNotNull(_source)
            .AddIfNotNull(_condition)
            .AddIfNotNull(_keySelector)
            .AddIfNotNull(_valueSelector)
            .DrainToImmutable();
    }
}

internal sealed class DictionaryElementOperationImplementation(
    SemanticModel semanticModel,
    DictionaryEntryBinding bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.DictionaryElement, syntax, bound.Value.Type, isImplicit), DictionaryElementOperation
{
    private Operation? _key;

    public Operation? Key
    {
        get
        {
            _ = ChildOperations;
            return _key;
        }
    }

    private Operation? _value;

    public Operation? Value
    {
        get
        {
            _ = ChildOperations;
            return _value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return Syntax switch
        {
            DictionaryElementSyntax entry => BindEntry(entry.Key, entry.Value),
            DictionarySpreadElementSyntax spread => BindEntry(spread.Key, spread.Value),
            _ => BindEntry(Syntax, Syntax)
        };
    }

    private ImmutableArray<Operation> BindEntry(SyntaxNode keySyntax, SyntaxNode valueSyntax)
    {
        _key = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Key, keySyntax);
        _value = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Value, valueSyntax);
        return ImmutableArray.CreateBuilder<Operation>(2)
            .AddIfNotNull(_key)
            .AddIfNotNull(_value)
            .DrainToImmutable();
    }
}

internal sealed class SpreadElementOperationImplementation(
    SemanticModel semanticModel,
    BoundSpreadElement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.SpreadElement, syntax, bound.Type, isImplicit), SpreadElementOperation
{
    public Operation? Expression => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(
            SemanticModel, bound.Expression, (Syntax as SpreadElementSyntax)?.Expression ?? Syntax));
}

internal sealed class DictionarySpreadElementOperationImplementation(
    SemanticModel semanticModel,
    DictionarySpreadBinding bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.DictionarySpreadElement, syntax, bound.Expression.Type, isImplicit), DictionarySpreadElementOperation
{
    public Operation? Expression => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(
            SemanticModel, bound.Expression, (Syntax as SpreadElementSyntax)?.Expression ?? Syntax));
}

internal sealed class ArrayCreationOperationImplementation(
    SemanticModel semanticModel,
    BoundArrayCreationExpression bound,
    InvocationExpressionSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ArrayCreation, syntax, bound.Type, isImplicit), ArrayCreationOperation
{
    public Operation Length => ChildOperations[0];

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var invocation = (InvocationExpressionSyntax)Syntax;
        var length = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Length, invocation.ArgumentList.Arguments[0].Expression)
            ?? throw new InvalidOperationException("Array length operation is unavailable.");
        return [length];
    }
}
