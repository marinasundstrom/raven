
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
namespace Raven.CodeAnalysis;

internal sealed partial class BoundObjectCreationExpression : BoundExpression
{
    public MethodSymbol Constructor { get; }
    public IEnumerable<BoundExpression> Arguments { get; }
    public BoundExpression? Receiver { get; }
    public BoundObjectInitializer? Initializer { get; }

    public BoundObjectCreationExpression(MethodSymbol constructor, IEnumerable<BoundExpression> arguments, BoundExpression? receiver = null, BoundObjectInitializer? initializer = null)
           : base(constructor.ContainingType, constructor, BoundExpressionReason.None)
    {
        Constructor = constructor;
        Arguments = arguments;
        Initializer = initializer;
        Receiver = receiver;
    }

    public override string ToString()
    {
        var args = string.Join(", ", Arguments.Select(a => a.ToString()));
        var init = Initializer is null ? string.Empty : " { ... }";
        var owner = Constructor.ContainingType ?? throw new System.InvalidOperationException("An object constructor must have a containing type.");
        return $"new {owner.Name}({args}){init}";
    }
}


internal sealed partial class BoundObjectInitializer : BoundNode
{
    public IEnumerable<BoundObjectInitializerEntry> Entries { get; }

    public BoundObjectInitializer(IEnumerable<BoundObjectInitializerEntry> entries)
    {
        Entries = entries is ImmutableArray<BoundObjectInitializerEntry> a
            ? a
            : ImmutableArray.CreateRange(entries);
    }
}

internal closed partial class BoundObjectInitializerEntry : BoundNode
{
}

/// <summary>
/// A member assignment entry: <c>Name = Expression</c> or <c>Name op= Expression</c>.
/// </summary>
internal sealed partial class BoundObjectInitializerAssignmentEntry : BoundObjectInitializerEntry
{
    public Symbol Member { get; }
    public SyntaxKind OperatorTokenKind { get; }
    public BoundExpression Value { get; }
    public InitializerOperation? Compound { get; }

    public BoundObjectInitializerAssignmentEntry(Symbol member, SyntaxKind operatorTokenKind, BoundExpression value,
        InitializerOperation? compound = null)
    {
        Member = member;
        OperatorTokenKind = operatorTokenKind;
        Value = value;
        Compound = compound;
    }

    public BoundObjectInitializerAssignmentEntry(Symbol member, BoundExpression value)
        : this(member, SyntaxKind.EqualsToken, value)
    {
    }
}

/// <summary>
/// A content entry: a standalone expression (typically a nested object construction),
/// to be forwarded to the parent's content target during lowering.
/// </summary>
internal sealed partial class BoundObjectInitializerExpressionEntry : BoundObjectInitializerEntry
{
    public BoundExpression Expression { get; }

    public BoundObjectInitializerExpressionEntry(BoundExpression expression)
    {
        Expression = expression;
    }
}
