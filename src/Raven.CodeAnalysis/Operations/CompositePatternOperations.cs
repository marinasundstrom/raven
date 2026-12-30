using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class PositionalPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundPositionalPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.PositionalPattern, syntax, bound.Type, isImplicit), PositionalPatternOperation
{
    public ImmutableArray<Operation> Subpatterns => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not PositionalPatternSyntax positional)
            return [];

        var elements = positional.Elements;
        var builder = ImmutableArray.CreateBuilder<Operation>(elements.Count);
        foreach (var element in elements)
            builder.AddIfNotNull(SemanticModel.GetOperation(element.Pattern));

        return builder.DrainToImmutable();
    }
}

internal sealed class RecursivePatternOperationImplementation(
    SemanticModel semanticModel,
    BoundDeconstructPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.RecursivePattern, syntax, bound.Type, isImplicit), RecursivePatternOperation
{
    public TypeSymbol ReceiverType => bound.ReceiverType;

    public TypeSymbol? NarrowedType => bound.NarrowedType;

    public MethodSymbol DeconstructMethod => bound.DeconstructMethod;

    public ImmutableArray<Operation> Arguments => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var arguments = Syntax switch
        {
            NominalDeconstructionPatternSyntax nominal => nominal.ArgumentList.Arguments,
            PositionalPatternSyntax positional => positional.Elements,
            _ => SeparatedSyntaxList<PositionalPatternElementSyntax>.Empty
        };
        var builder = ImmutableArray.CreateBuilder<Operation>(arguments.Count);
        var aligned = bound.Arguments.Length == arguments.Count;
        for (var i = 0; i < arguments.Count; i++)
        {
            var source = arguments[i].Pattern;
            var child = aligned
                ? OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Arguments[i], source)
                : SemanticModel.GetOperation(source);
            builder.AddIfNotNull(child);
        }

        return builder.DrainToImmutable();
    }
}

internal sealed class RangePatternOperationImplementation(
    SemanticModel semanticModel,
    BoundRangePattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.RangePattern, syntax, bound.Type, isImplicit), RangePatternOperation
{
    public bool IsUpperExclusive => bound.IsUpperExclusive;

    private Operation? _lowerBound;

    public Operation? LowerBound
    {
        get
        {
            _ = ChildOperations;
            return _lowerBound;
        }
    }

    private Operation? _upperBound;

    public Operation? UpperBound
    {
        get
        {
            _ = ChildOperations;
            return _upperBound;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var range = Syntax as RangePatternSyntax;
        _lowerBound = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.LowerBound, range?.LowerBound ?? Syntax);
        _upperBound = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.UpperBound, range?.UpperBound ?? Syntax);
        return ImmutableArray.CreateBuilder<Operation>(2)
            .AddIfNotNull(_lowerBound)
            .AddIfNotNull(_upperBound)
            .DrainToImmutable();
    }
}

internal sealed class PropertyPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundPropertyPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.PropertyPattern, syntax, bound.Type, isImplicit), PropertyPatternOperation
{
    public TypeSymbol ReceiverType => bound.ReceiverType;

    public TypeSymbol? NarrowedType => bound.NarrowedType;

    private Operation? _designator;

    public Operation? Designator
    {
        get
        {
            _ = ChildOperations;
            return _designator;
        }
    }

    private ImmutableArray<Operation> _subpatterns;

    public ImmutableArray<Operation> Subpatterns
    {
        get
        {
            _ = ChildOperations;
            return _subpatterns;
        }
    }

    public ImmutableArray<Symbol> Members { get; } = GetMembers(bound);

    private static ImmutableArray<Symbol> GetMembers(BoundPropertyPattern pattern)
    {
        var builder = ImmutableArray.CreateBuilder<Symbol>(pattern.Properties.Length);
        foreach (var property in pattern.Properties)
            builder.Add(property.Member);

        return builder.DrainToImmutable();
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        _designator = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Designator, Syntax);
        var properties = (Syntax as PropertyPatternSyntax)?.PropertyPatternClause.Properties ?? default;
        var builder = ImmutableArray.CreateBuilder<Operation>(bound.Properties.Length);
        if (properties.Count == 0)
        {
            foreach (var property in bound.Properties)
                builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, property.Pattern, Syntax));
        }
        else
        {
            var aligned = properties.Count == bound.Properties.Length;
            for (var i = 0; i < properties.Count; i++)
            {
                var source = properties[i].Pattern;
                var child = aligned
                    ? OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Properties[i].Pattern, source)
                    : SemanticModel.GetOperation(source);
                builder.AddIfNotNull(child);
            }
        }

        _subpatterns = builder.DrainToImmutable();
        return _designator is null ? _subpatterns : _subpatterns.Insert(0, _designator);
    }
}

internal sealed class DictionaryPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundDictionaryPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.DictionaryPattern, syntax, bound.Type, isImplicit), DictionaryPatternOperation
{
    public TypeSymbol ReceiverType => bound.ReceiverType;

    public TypeSymbol? NarrowedType => null;

    public TypeSymbol KeyType => bound.KeyType;

    public TypeSymbol ValueType => bound.ValueType;

    private Operation? _designator;

    public Operation? Designator
    {
        get
        {
            _ = ChildOperations;
            return _designator;
        }
    }

    private ImmutableArray<Operation> _keys;

    public ImmutableArray<Operation> Keys
    {
        get
        {
            _ = ChildOperations;
            return _keys;
        }
    }

    private ImmutableArray<Operation> _subpatterns;

    public ImmutableArray<Operation> Subpatterns
    {
        get
        {
            _ = ChildOperations;
            return _subpatterns;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        _designator = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Designator, Syntax);
        var entries = (Syntax as DictionaryPatternSyntax)?.Entries ?? default;
        var keys = ImmutableArray.CreateBuilder<Operation>(entries.Count);
        var patterns = ImmutableArray.CreateBuilder<Operation>(entries.Count);
        var aligned = entries.Count == bound.Entries.Length;
        for (var i = 0; i < entries.Count; i++)
        {
            var source = entries[i];
            if (aligned)
            {
                var entry = bound.Entries[i];
                keys.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, entry.Key, source.Key));
                patterns.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, entry.Pattern, source.Pattern));
            }
            else
            {
                keys.AddIfNotNull(SemanticModel.GetOperation(source.Key));
                patterns.AddIfNotNull(SemanticModel.GetOperation(source.Pattern));
            }
        }

        _keys = keys.DrainToImmutable();
        _subpatterns = patterns.DrainToImmutable();
        var children = ImmutableArray.CreateBuilder<Operation>(_keys.Length + _subpatterns.Length + (_designator is null ? 0 : 1));
        children.AddIfNotNull(_designator);
        children.AddRange(_keys);
        children.AddRange(_subpatterns);
        return children.DrainToImmutable();
    }
}

internal sealed class CasePatternOperationImplementation(
    SemanticModel semanticModel,
    BoundCasePattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.CasePattern, syntax, bound.Type, isImplicit), CasePatternOperation
{
    public UnionCaseTypeSymbol CaseSymbol => bound.CaseSymbol;

    public MethodSymbol TryGetMethod => bound.TryGetMethod;

    public ImmutableArray<Operation> Arguments => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<Operation>(bound.Arguments.Length);
        foreach (var argument in bound.Arguments)
        {
            if (SemanticModel.GetSyntax(argument) is { } source)
                builder.AddIfNotNull(SemanticModel.GetOperation(source));
        }

        return builder.DrainToImmutable();
    }
}

internal sealed class DeclarationPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundDeclarationPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.DeclarationPattern, syntax, bound.Type, isImplicit), DeclarationPatternOperation
{
    public TypeSymbol DeclaredType => bound.DeclaredType;

    private Operation? _designator;

    public Operation? Designator
    {
        get
        {
            _ = ChildOperations;
            return _designator;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var children = OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
        foreach (var child in children)
        {
            if (child is DesignatorOperation)
            {
                _designator = child;
                return children;
            }
        }

        if (SemanticModel.GetSyntax(bound.Designator) is not { } source || SemanticModel.GetOperation(source) is not { } designator)
            return children;

        _designator = designator;
        return children.Add(designator);
    }
}
