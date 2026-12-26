using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal abstract class PatternOperationBase(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit), PatternOperation;

internal sealed class DiscardPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundDiscardPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.DiscardPattern, syntax, bound.Type, isImplicit), DiscardPatternOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal abstract class DesignatorOperationBase(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit), DesignatorOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class SingleVariableDesignatorOperationImplementation(
    SemanticModel semanticModel,
    BoundSingleVariableDesignator bound,
    SyntaxNode syntax,
    bool isImplicit)
    : DesignatorOperationBase(semanticModel, OperationKind.SingleVariableDesignator, syntax, bound.Type, isImplicit), SingleVariableDesignatorOperation
{
    public LocalSymbol Local { get; } = bound.Local;
}

internal sealed class DiscardDesignatorOperationImplementation(
    SemanticModel semanticModel,
    BoundDiscardDesignator bound,
    SyntaxNode syntax,
    bool isImplicit)
    : DesignatorOperationBase(semanticModel, OperationKind.DiscardDesignator, syntax, bound.Type, isImplicit), DiscardDesignatorOperation;

internal sealed class CollectionOperationImplementation : OperationBase, CollectionOperation
{
    private readonly BoundCollectionExpression _bound;
    private ImmutableArray<Operation>? _elements;

    internal CollectionOperationImplementation(SemanticModel semanticModel, BoundCollectionExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.Collection, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (_elements.HasValue)
            return _elements.Value;

        var syntaxElements = Syntax is CollectionExpressionSyntax collectionSyntax
            ? collectionSyntax.Elements.ToArray()
            : [];
        var boundElements = _bound.Elements.ToArray();
        var builder = ImmutableArray.CreateBuilder<Operation>();

        if (boundElements.Length == syntaxElements.Length)
        {
            for (var i = 0; i < boundElements.Length; i++)
                builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, boundElements[i], syntaxElements[i]));
        }
        else
        {
            foreach (var boundElement in boundElements)
                builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, boundElement, Syntax));
        }

        _elements = builder.ToImmutable();
        return _elements.Value;
    }
}

internal sealed class CollectionComprehensionOperationImplementation : OperationBase, CollectionComprehensionOperation
{
    private readonly BoundCollectionComprehensionExpression _bound;
    private Operation? _source;
    private Operation? _condition;
    private Operation? _selector;
    private bool _conditionInitialized;

    internal CollectionComprehensionOperationImplementation(
        SemanticModel semanticModel,
        BoundCollectionComprehensionExpression bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.CollectionComprehension, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public Operation? Source
    {
        get
        {
            if (_source is not null)
                return _source;

            var fallback = Syntax is CollectionComprehensionElementSyntax comprehension
                ? comprehension.Source
                : Syntax;
            _source = OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.Source, fallback);
            return _source;
        }
    }

    public Operation? Condition
    {
        get
        {
            if (_conditionInitialized)
                return _condition;

            _conditionInitialized = true;
            if (_bound.Condition is null)
                return null;

            var fallback = Syntax is CollectionComprehensionElementSyntax comprehension && comprehension.Condition is not null
                ? comprehension.Condition
                : Syntax;
            _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.Condition, fallback);
            return _condition;
        }
    }

    public Operation? Selector
    {
        get
        {
            if (_selector is not null)
                return _selector;

            var fallback = Syntax is CollectionComprehensionElementSyntax comprehension
                ? comprehension.Selector
                : Syntax;
            _selector = OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.Selector, fallback);
            return _selector;
        }
    }

    public LocalSymbol IterationLocal => _bound.IterationLocal;

    public TypeSymbol ElementType => _bound.ElementType;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return ImmutableArray.CreateBuilder<Operation>()
            .AddIfNotNull(Source)
            .AddIfNotNull(Condition)
            .AddIfNotNull(Selector)
            .ToImmutable();
    }
}

internal sealed class DictionaryOperationImplementation : OperationBase, DictionaryOperation
{
    private readonly BoundDictionaryExpression _bound;
    private ImmutableArray<Operation>? _elements;

    internal DictionaryOperationImplementation(SemanticModel semanticModel, BoundDictionaryExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.Dictionary, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public ImmutableArray<Operation> Elements
    {
        get
        {
            if (_elements.HasValue)
                return _elements.Value;

            var syntaxElements = Syntax is CollectionExpressionSyntax collectionSyntax
                ? collectionSyntax.Elements.ToArray()
                : [];
            var boundElements = _bound.Elements.ToArray();
            var builder = ImmutableArray.CreateBuilder<Operation>();

            if (boundElements.Length == syntaxElements.Length)
            {
                for (var i = 0; i < boundElements.Length; i++)
                {
                    Operation? operation = boundElements[i] switch
                    {
                        DictionaryEntryBinding entry => new DictionaryElementOperationImplementation(SemanticModel, entry, syntaxElements[i], isImplicit: false),
                        DictionarySpreadBinding spread => new DictionarySpreadElementOperationImplementation(SemanticModel, spread, syntaxElements[i], isImplicit: false),
                        DictionaryComprehensionBinding comprehension => new DictionaryComprehensionOperationImplementation(SemanticModel, comprehension, syntaxElements[i], isImplicit: false),
                        _ => null
                    };

                    builder.AddIfNotNull(operation);
                }
            }

            _elements = builder.ToImmutable();
            return _elements.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => Elements;
}

internal sealed class DictionaryElementOperationImplementation : OperationBase, DictionaryElementOperation
{
    private readonly DictionaryEntryBinding _bound;
    private Operation? _key;
    private Operation? _value;

    internal DictionaryElementOperationImplementation(SemanticModel semanticModel, DictionaryEntryBinding bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.DictionaryElement, syntax, bound.Value.Type, isImplicit)
    {
        _bound = bound;
    }

    public Operation? Key => _key ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.Key,
        Syntax switch
        {
            DictionaryElementSyntax entry => entry.Key,
            DictionarySpreadElementSyntax spreadEntry => spreadEntry.Key,
            _ => Syntax
        });

    public Operation? Value => _value ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.Value,
        Syntax switch
        {
            DictionaryElementSyntax entry => entry.Value,
            DictionarySpreadElementSyntax spreadEntry => spreadEntry.Value,
            _ => Syntax
        });

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return ImmutableArray.CreateBuilder<Operation>()
            .AddIfNotNull(Key)
            .AddIfNotNull(Value)
            .ToImmutable();
    }
}

internal sealed class DictionarySpreadElementOperationImplementation : OperationBase, DictionarySpreadElementOperation
{
    private readonly DictionarySpreadBinding _bound;
    private Operation? _expression;

    internal DictionarySpreadElementOperationImplementation(SemanticModel semanticModel, DictionarySpreadBinding bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.DictionarySpreadElement, syntax, bound.Expression.Type, isImplicit)
    {
        _bound = bound;
    }

    public Operation? Expression => _expression ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.Expression,
        Syntax is SpreadElementSyntax spreadElement ? spreadElement.Expression : Syntax);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return Expression is null
            ? ImmutableArray<Operation>.Empty
            : ImmutableArray.Create(Expression);
    }
}

internal sealed class DictionaryComprehensionOperationImplementation : OperationBase, DictionaryComprehensionOperation
{
    private readonly DictionaryComprehensionBinding _bound;
    private Operation? _source;
    private Operation? _condition;
    private Operation? _keySelector;
    private Operation? _valueSelector;
    private bool _conditionInitialized;

    internal DictionaryComprehensionOperationImplementation(SemanticModel semanticModel, DictionaryComprehensionBinding bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.DictionaryComprehension, syntax, null, isImplicit)
    {
        _bound = bound;
    }

    public Operation? Source => _source ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.Source,
        Syntax is DictionaryComprehensionElementSyntax comprehension ? comprehension.Source : Syntax);

    public Operation? Condition
    {
        get
        {
            if (_conditionInitialized)
                return _condition;

            _conditionInitialized = true;
            if (_bound.Condition is null)
                return null;

            _condition = OperationUtilities.CreateOperationFromBound(
                SemanticModel,
                _bound.Condition,
                Syntax is DictionaryComprehensionElementSyntax comprehension && comprehension.Condition is not null
                    ? comprehension.Condition
                    : Syntax);
            return _condition;
        }
    }

    public Operation? KeySelector => _keySelector ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.KeySelector,
        Syntax is DictionaryComprehensionElementSyntax comprehension ? comprehension.KeySelector : Syntax);

    public Operation? ValueSelector => _valueSelector ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.ValueSelector,
        Syntax is DictionaryComprehensionElementSyntax comprehension ? comprehension.ValueSelector : Syntax);

    public LocalSymbol IterationLocal => _bound.IterationLocal;

    public TypeSymbol KeyType => _bound.KeyType;

    public TypeSymbol ValueType => _bound.ValueType;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return ImmutableArray.CreateBuilder<Operation>()
            .AddIfNotNull(Source)
            .AddIfNotNull(Condition)
            .AddIfNotNull(KeySelector)
            .AddIfNotNull(ValueSelector)
            .ToImmutable();
    }
}

internal sealed class EmptyCollectionOperationImplementation : OperationBase, EmptyCollectionOperation
{
    internal EmptyCollectionOperationImplementation(SemanticModel semanticModel, BoundEmptyCollectionExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.EmptyCollection, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class SpreadElementOperationImplementation : OperationBase, SpreadElementOperation
{
    private readonly BoundSpreadElement _bound;
    private Operation? _expression;

    internal SpreadElementOperationImplementation(SemanticModel semanticModel, BoundSpreadElement bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.SpreadElement, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public Operation? Expression => _expression ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel,
        _bound.Expression,
        Syntax is SpreadElementSyntax spreadElement ? spreadElement.Expression : Syntax);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return Expression is null
            ? ImmutableArray<Operation>.Empty
            : ImmutableArray.Create(Expression);
    }
}

internal sealed class TypeOperationImplementation : OperationBase, TypeOperation
{
    internal TypeOperationImplementation(SemanticModel semanticModel, BoundTypeExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.TypeExpression, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class NamespaceOperationImplementation : OperationBase, NamespaceOperation
{
    internal NamespaceOperationImplementation(SemanticModel semanticModel, BoundNamespaceExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.NamespaceExpression, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class SelfOperationImplementation : OperationBase, SelfOperation
{
    internal SelfOperationImplementation(SemanticModel semanticModel, BoundSelfExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.SelfReference, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class UnitOperationImplementation : OperationBase, UnitOperation
{
    internal UnitOperationImplementation(
        SemanticModel semanticModel,
        BoundUnitExpression bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.Unit, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class InvalidOperationImplementation : OperationBase, InvalidOperation
{
    internal InvalidOperationImplementation(
        SemanticModel semanticModel,
        BoundErrorExpression bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.Invalid, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
    }
}

internal sealed class ArrayCreationOperationImplementation : OperationBase, ArrayCreationOperation
{
    private readonly BoundArrayCreationExpression _bound;
    private readonly InvocationExpressionSyntax _syntax;
    private Operation? _length;

    internal ArrayCreationOperationImplementation(SemanticModel semanticModel, BoundArrayCreationExpression bound,
        InvocationExpressionSyntax syntax, bool isImplicit)
        : base(semanticModel, OperationKind.ArrayCreation, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
        _syntax = syntax;
    }

    public Operation Length => _length ??= OperationUtilities.CreateOperationFromBound(
        SemanticModel, _bound.Length, _syntax.ArgumentList.Arguments[0].Expression)
        ?? throw new InvalidOperationException("Array length operation is unavailable.");

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray.Create(Length);
}

internal sealed class ConditionalAccessInstanceOperationImplementation : OperationBase, ConditionalAccessInstanceOperation
{
    internal ConditionalAccessInstanceOperationImplementation(SemanticModel semanticModel, BoundConditionalReceiverExpression bound, SyntaxNode syntax)
        : base(semanticModel, OperationKind.ConditionalAccessInstance, syntax, bound.Type, isImplicit: true)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}
