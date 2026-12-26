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

internal sealed class CasePatternOperationImplementation : PatternOperationBase, CasePatternOperation
{
    private readonly BoundCasePattern _bound;
    private ImmutableArray<Operation>? _arguments;

    internal CasePatternOperationImplementation(
        SemanticModel semanticModel,
        BoundCasePattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.CasePattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public UnionCaseTypeSymbol CaseSymbol => _bound.CaseSymbol;

    public MethodSymbol TryGetMethod => _bound.TryGetMethod;

    public ImmutableArray<Operation> Arguments
    {
        get
        {
            if (_arguments.HasValue)
                return _arguments.Value;

            var builder = ImmutableArray.CreateBuilder<Operation>();
            foreach (var argument in _bound.Arguments)
            {
                var syntax = SemanticModel.GetSyntax(argument);
                if (syntax is null)
                    continue;

                builder.AddIfNotNull(SemanticModel.GetOperation(syntax));
            }

            _arguments = builder.ToImmutable();
            return _arguments.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => Arguments;
}

internal sealed class DeclarationPatternOperationImplementation : PatternOperationBase, DeclarationPatternOperation
{
    private readonly BoundDeclarationPattern _bound;
    private Operation? _designator;

    internal DeclarationPatternOperationImplementation(
        SemanticModel semanticModel,
        BoundDeclarationPattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.DeclarationPattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public TypeSymbol DeclaredType => _bound.DeclaredType;

    public Operation? Designator
    {
        get
        {
            if (_designator is not null)
                return _designator;

            var designatorSyntax = SemanticModel.GetSyntax(_bound.Designator);
            _designator = designatorSyntax is null ? null : SemanticModel.GetOperation(designatorSyntax);

            return _designator;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<Operation>();

        builder.AddRange(OperationUtilities.CreateChildOperations(SemanticModel, Syntax));
        builder.AddIfNotNull(Designator);

        return builder.ToImmutable();
    }
}

internal sealed class PositionalPatternOperationImplementation : PatternOperationBase, PositionalPatternOperation
{
    private ImmutableArray<Operation>? _subpatterns;

    internal PositionalPatternOperationImplementation(
        SemanticModel semanticModel,
        BoundPositionalPattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.PositionalPattern, syntax, bound.Type, isImplicit)
    {
    }

    public ImmutableArray<Operation> Subpatterns
    {
        get
        {
            if (_subpatterns.HasValue)
                return _subpatterns.Value;

            _subpatterns = Syntax is PositionalPatternSyntax positionalPattern
                ? OperationUtilities.CreateChildOperations(SemanticModel, positionalPattern.Elements.Select(element => element.Pattern))
                : ImmutableArray<Operation>.Empty;

            return _subpatterns.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => Subpatterns;
}

internal sealed class RecursivePatternOperationImplementation : PatternOperationBase, RecursivePatternOperation
{
    private readonly BoundDeconstructPattern _bound;
    private ImmutableArray<Operation>? _arguments;

    internal RecursivePatternOperationImplementation(
        SemanticModel semanticModel,
        BoundDeconstructPattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.RecursivePattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public TypeSymbol ReceiverType => _bound.ReceiverType;

    public TypeSymbol? NarrowedType => _bound.NarrowedType;

    public MethodSymbol DeconstructMethod => _bound.DeconstructMethod;

    public ImmutableArray<Operation> Arguments
    {
        get
        {
            if (_arguments.HasValue)
                return _arguments.Value;

            var syntaxArguments = Syntax switch
            {
                NominalDeconstructionPatternSyntax nominalPattern => nominalPattern.ArgumentList.Arguments.Select(argument => argument.Pattern).ToImmutableArray(),
                PositionalPatternSyntax positionalPattern => positionalPattern.Elements.Select(element => element.Pattern).ToImmutableArray(),
                _ => ImmutableArray<PatternSyntax>.Empty
            };

            var builder = ImmutableArray.CreateBuilder<Operation>();

            if (_bound.Arguments.Length == syntaxArguments.Length)
            {
                for (var i = 0; i < _bound.Arguments.Length; i++)
                {
                    builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(
                        SemanticModel,
                        _bound.Arguments[i],
                        syntaxArguments[i]));
                }
            }
            else
            {
                foreach (var argumentSyntax in syntaxArguments)
                    builder.AddIfNotNull(SemanticModel.GetOperation(argumentSyntax));
            }

            _arguments = builder.ToImmutable();
            return _arguments.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => Arguments;
}

internal sealed class RangePatternOperationImplementation : PatternOperationBase, RangePatternOperation
{
    private readonly BoundRangePattern _bound;
    private Operation? _lowerBound;
    private Operation? _upperBound;
    private bool _lowerBoundInitialized;
    private bool _upperBoundInitialized;

    internal RangePatternOperationImplementation(
        SemanticModel semanticModel,
        BoundRangePattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.RangePattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public Operation? LowerBound
    {
        get
        {
            if (_lowerBoundInitialized)
                return _lowerBound;

            _lowerBoundInitialized = true;
            var fallback = Syntax is RangePatternSyntax rangePattern && rangePattern.LowerBound is not null
                ? rangePattern.LowerBound
                : Syntax;
            _lowerBound = OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.LowerBound, fallback);
            return _lowerBound;
        }
    }

    public Operation? UpperBound
    {
        get
        {
            if (_upperBoundInitialized)
                return _upperBound;

            _upperBoundInitialized = true;
            var fallback = Syntax is RangePatternSyntax rangePattern && rangePattern.UpperBound is not null
                ? rangePattern.UpperBound
                : Syntax;
            _upperBound = OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.UpperBound, fallback);
            return _upperBound;
        }
    }

    public bool IsUpperExclusive => _bound.IsUpperExclusive;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return ImmutableArray.CreateBuilder<Operation>()
            .AddIfNotNull(LowerBound)
            .AddIfNotNull(UpperBound)
            .ToImmutable();
    }
}

internal sealed class PropertyPatternOperationImplementation : PatternOperationBase, PropertyPatternOperation
{
    private readonly BoundPropertyPattern _bound;
    private Operation? _designator;
    private bool _designatorInitialized;
    private ImmutableArray<Symbol>? _members;
    private ImmutableArray<Operation>? _subpatterns;

    internal PropertyPatternOperationImplementation(
        SemanticModel semanticModel,
        BoundPropertyPattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.PropertyPattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public TypeSymbol ReceiverType => _bound.ReceiverType;

    public TypeSymbol? NarrowedType => _bound.NarrowedType;

    public Operation? Designator
    {
        get
        {
            if (_designatorInitialized)
                return _designator;

            _designatorInitialized = true;
            _designator = _bound.Designator is null
                ? null
                : OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.Designator, Syntax);
            return _designator;
        }
    }

    public ImmutableArray<Symbol> Members => _members ??= _bound.Properties.Select(property => property.Member).ToImmutableArray();

    public ImmutableArray<Operation> Subpatterns
    {
        get
        {
            if (_subpatterns.HasValue)
                return _subpatterns.Value;

            var syntaxSubpatterns = Syntax is PropertyPatternSyntax propertyPattern
                ? propertyPattern.PropertyPatternClause.Properties.Select(property => property.Pattern).ToImmutableArray()
                : ImmutableArray<PatternSyntax>.Empty;

            var builder = ImmutableArray.CreateBuilder<Operation>();

            if (syntaxSubpatterns.IsEmpty && _bound.Properties.Length > 0)
            {
                foreach (var property in _bound.Properties)
                {
                    builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(
                        SemanticModel,
                        property.Pattern,
                        Syntax));
                }

                _subpatterns = builder.ToImmutable();
                return _subpatterns.Value;
            }

            if (_bound.Properties.Length == syntaxSubpatterns.Length)
            {
                for (var i = 0; i < _bound.Properties.Length; i++)
                {
                    builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(
                        SemanticModel,
                        _bound.Properties[i].Pattern,
                        syntaxSubpatterns[i]));
                }
            }
            else
            {
                foreach (var pattern in syntaxSubpatterns)
                    builder.AddIfNotNull(SemanticModel.GetOperation(pattern));
            }

            _subpatterns = builder.ToImmutable();
            return _subpatterns.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<Operation>();
        builder.AddIfNotNull(Designator);
        builder.AddRange(Subpatterns);
        return builder.ToImmutable();
    }
}

internal sealed class DictionaryPatternOperationImplementation : PatternOperationBase, DictionaryPatternOperation
{
    private readonly BoundDictionaryPattern _bound;
    private Operation? _designator;
    private bool _designatorInitialized;
    private ImmutableArray<Operation>? _keys;
    private ImmutableArray<Operation>? _subpatterns;

    internal DictionaryPatternOperationImplementation(
        SemanticModel semanticModel,
        BoundDictionaryPattern bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.DictionaryPattern, syntax, bound.Type, isImplicit)
    {
        _bound = bound;
    }

    public TypeSymbol ReceiverType => _bound.ReceiverType;

    public TypeSymbol? NarrowedType => null;

    public TypeSymbol KeyType => _bound.KeyType;

    public TypeSymbol ValueType => _bound.ValueType;

    public Operation? Designator
    {
        get
        {
            if (_designatorInitialized)
                return _designator;

            _designatorInitialized = true;
            _designator = _bound.Designator is null
                ? null
                : OperationUtilities.CreateOperationFromBound(SemanticModel, _bound.Designator, Syntax);
            return _designator;
        }
    }

    public ImmutableArray<Operation> Keys
    {
        get
        {
            if (_keys.HasValue)
                return _keys.Value;

            var syntaxEntries = Syntax is DictionaryPatternSyntax dictionaryPattern
                ? dictionaryPattern.Entries.ToImmutableArray()
                : ImmutableArray<DictionaryPatternEntrySyntax>.Empty;

            var builder = ImmutableArray.CreateBuilder<Operation>();

            if (_bound.Entries.Length == syntaxEntries.Length)
            {
                for (var i = 0; i < _bound.Entries.Length; i++)
                {
                    builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(
                        SemanticModel,
                        _bound.Entries[i].Key,
                        syntaxEntries[i].Key));
                }
            }
            else
            {
                foreach (var entry in syntaxEntries)
                    builder.AddIfNotNull(SemanticModel.GetOperation(entry.Key));
            }

            _keys = builder.ToImmutable();
            return _keys.Value;
        }
    }

    public ImmutableArray<Operation> Subpatterns
    {
        get
        {
            if (_subpatterns.HasValue)
                return _subpatterns.Value;

            var syntaxEntries = Syntax is DictionaryPatternSyntax dictionaryPattern
                ? dictionaryPattern.Entries.ToImmutableArray()
                : ImmutableArray<DictionaryPatternEntrySyntax>.Empty;

            var builder = ImmutableArray.CreateBuilder<Operation>();

            if (_bound.Entries.Length == syntaxEntries.Length)
            {
                for (var i = 0; i < _bound.Entries.Length; i++)
                {
                    builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(
                        SemanticModel,
                        _bound.Entries[i].Pattern,
                        syntaxEntries[i].Pattern));
                }
            }
            else
            {
                foreach (var entry in syntaxEntries)
                    builder.AddIfNotNull(SemanticModel.GetOperation(entry.Pattern));
            }

            _subpatterns = builder.ToImmutable();
            return _subpatterns.Value;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<Operation>();
        builder.AddIfNotNull(Designator);
        builder.AddRange(Keys);
        builder.AddRange(Subpatterns);
        return builder.ToImmutable();
    }
}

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
