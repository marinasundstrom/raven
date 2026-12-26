using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

public abstract class SymbolReferenceOperationBase<TSymbol> : OperationBase, SymbolReferenceOperation<TSymbol> where TSymbol : Symbol
{
    internal SymbolReferenceOperationBase(
        SemanticModel semanticModel,
        OperationKind kind,
        SyntaxNode syntax,
        TSymbol symbol,
        TypeSymbol? type,
        bool isImplicit)
        : base(semanticModel, kind, syntax, type, isImplicit)
    {
        Symbol = symbol;
    }

    public TSymbol Symbol { get; }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class LocalReferenceOperationImplementation : SymbolReferenceOperationBase<LocalSymbol>, LocalReferenceOperation
{
    internal LocalReferenceOperationImplementation(SemanticModel semanticModel, BoundLocalAccess bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.LocalReference, syntax, bound.Local, bound.Type, isImplicit)
    {
    }

    public LocalSymbol Local => Symbol;
}

internal sealed class VariableReferenceOperationImplementation : SymbolReferenceOperationBase<LocalSymbol>, VariableReferenceOperation
{
    internal VariableReferenceOperationImplementation(SemanticModel semanticModel, BoundVariableExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.VariableReference, syntax, bound.Variable, bound.Type, isImplicit)
    {
    }

    public LocalSymbol Variable => Symbol;
}

internal sealed class ParameterReferenceOperationImplementation : SymbolReferenceOperationBase<ParameterSymbol>, ParameterReferenceOperation
{
    internal ParameterReferenceOperationImplementation(SemanticModel semanticModel, BoundParameterAccess bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.ParameterReference, syntax, bound.Parameter, bound.Type, isImplicit)
    {
    }

    public ParameterSymbol Parameter => Symbol;
}

internal sealed class FieldReferenceOperationImplementation : SymbolReferenceOperationBase<FieldSymbol>, FieldReferenceOperation
{
    internal FieldReferenceOperationImplementation(SemanticModel semanticModel, BoundFieldAccess bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.FieldReference, syntax, bound.Field, bound.Type, isImplicit)
    {
    }

    public FieldSymbol Field => Symbol;
}

internal sealed class PropertyReferenceOperationImplementation : SymbolReferenceOperationBase<PropertySymbol>, PropertyReferenceOperation
{
    internal PropertyReferenceOperationImplementation(SemanticModel semanticModel, BoundPropertyAccess bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.PropertyReference, syntax, bound.Property, bound.Type, isImplicit)
    {
    }

    public PropertySymbol Property => Symbol;
}

internal sealed class MethodReferenceOperationImplementation : SymbolReferenceOperationBase<MethodSymbol>, MethodReferenceOperation
{
    internal MethodReferenceOperationImplementation(SemanticModel semanticModel, BoundMethodGroupExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(
            semanticModel,
            OperationKind.MethodReference,
            syntax,
            bound.SelectedMethod ?? bound.Methods[0],
            bound.Type,
            isImplicit)
    {
    }

    public MethodSymbol Method => Symbol;
}

internal sealed class MemberReferenceOperationImplementation(
    SemanticModel semanticModel, OperationKind kind, SyntaxNode syntax, Symbol member,
    TypeSymbol? type, BoundExpression? receiver, bool isImplicit)
    : SymbolReferenceOperationBase<Symbol>(semanticModel, kind, syntax, member, type, isImplicit), MemberReferenceOperation
{
    public Operation? Instance => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() => Symbol.IsStatic
        ? []
        : OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(SemanticModel, receiver, Syntax));
}
