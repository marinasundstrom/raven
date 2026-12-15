using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class BoundIsPatternExpression : BoundExpression
{
    public BoundExpression Expression { get; }
    public BoundPattern Pattern { get; }
    public TypeSymbol BooleanType { get; }

    public BoundIsPatternExpression(
        BoundExpression expression,
        BoundPattern pattern,
        TypeSymbol booleanType,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(booleanType, null, reason)
    {
        BooleanType = booleanType;
        Expression = expression;
        Pattern = pattern;
    }
}

internal closed class BoundPattern : BoundExpression
{
    public override TypeSymbol Type => base.Type ?? throw new System.InvalidOperationException("A bound pattern must have a type.");

    public BoundPattern(TypeSymbol type, BoundExpressionReason reason = BoundExpressionReason.None) : base(type, null, reason)
    {

    }

    public virtual IEnumerable<BoundDesignator> GetDesignators() => [];
}

internal sealed class BoundGuardedPattern : BoundPattern
{
    public BoundGuardedPattern(
        BoundPattern pattern,
        BoundPattern? guardPattern,
        BoundExpression? guardExpression,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(pattern.Type, reason)
    {
        Pattern = pattern;
        GuardPattern = guardPattern;
        GuardExpression = guardExpression;
    }

    public BoundPattern Pattern { get; }

    public BoundPattern? GuardPattern { get; }

    public BoundExpression? GuardExpression { get; }

    public override IEnumerable<BoundDesignator> GetDesignators() => Pattern.GetDesignators();

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.VisitGuardedPattern(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.VisitGuardedPattern(this);
    }
}

internal sealed class BoundCasePattern : BoundPattern
{
    public BoundCasePattern(
        UnionCaseTypeSymbol caseSymbol,
        MethodSymbol tryGetMethod,
        ImmutableArray<BoundPattern> arguments,
        BoundDesignator? designator = null,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(caseSymbol, reason)
    {
        CaseSymbol = caseSymbol;
        TryGetMethod = tryGetMethod;
        Arguments = arguments;
        Designator = designator;
    }

    public UnionCaseTypeSymbol CaseSymbol { get; }

    public MethodSymbol TryGetMethod { get; }

    public ImmutableArray<BoundPattern> Arguments { get; }
    public BoundDesignator? Designator { get; }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;

        foreach (var argument in Arguments)
        {
            foreach (var designator in argument.GetDesignators())
                yield return designator;
        }
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.DefaultVisit(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.DefaultVisit(this);
    }
}

internal sealed class BoundUnionMemberPattern : BoundPattern
{
    public BoundUnionMemberPattern(
        TypeSymbol unionType,
        TypeSymbol memberType,
        MethodSymbol tryGetMethod,
        BoundPattern pattern,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(unionType, reason)
    {
        UnionType = unionType;
        MemberType = memberType;
        TryGetMethod = tryGetMethod;
        Pattern = pattern;
    }

    public TypeSymbol UnionType { get; }
    public TypeSymbol MemberType { get; }
    public MethodSymbol TryGetMethod { get; }
    public BoundPattern Pattern { get; }

    public override IEnumerable<BoundDesignator> GetDesignators() => Pattern.GetDesignators();

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.VisitUnionMemberPattern(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.VisitUnionMemberPattern(this);
    }
}

internal closed class BoundUnaryPattern : BoundPattern
{
    public BoundPattern Pattern { get; }

    public BoundUnaryPatternKind Kind { get; }

    public BoundUnaryPattern(BoundUnaryPatternKind kind, BoundPattern pattern)
        : base(pattern.Type)
    {
        Kind = kind;
        Pattern = pattern;
    }
}

enum BoundUnaryPatternKind
{
    Not
}

internal sealed partial class BoundNotPattern : BoundUnaryPattern
{
    public BoundNotPattern(BoundPattern pattern)
        : base(BoundUnaryPatternKind.Not, pattern)
    {

    }
}

internal closed class BoundBinaryPattern : BoundPattern
{
    public BoundBinaryPattern(BoundPatternKind kind, BoundPattern left, BoundPattern right)
    : base(left.Type)
    {
        Kind = kind;
        Left = left;
        Right = right;
    }

    public BoundPatternKind Kind { get; }
    public BoundPattern Left { get; }
    public BoundPattern Right { get; }
}

enum BoundPatternKind
{
    And,
    Or
}

internal sealed partial class BoundAndPattern : BoundBinaryPattern
{
    public BoundAndPattern(BoundPattern left, BoundPattern right)
        : base(BoundPatternKind.And, left, right)
    {
    }

    public override IEnumerable<BoundDesignator> GetDesignators()
        => Left.GetDesignators().Concat(Right.GetDesignators());
}

internal sealed partial class BoundOrPattern : BoundBinaryPattern
{
    public BoundOrPattern(BoundPattern left, BoundPattern right)
        : base(BoundPatternKind.Or, left, right)
    {
    }
}

internal sealed partial class BoundDeclarationPattern : BoundPattern
{
    public TypeSymbol DeclaredType { get; }
    public BoundDesignator Designator { get; }

    public BoundDeclarationPattern(
        TypeSymbol declaredType,
        BoundDesignator designator,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(declaredType, reason)
    {
        DeclaredType = declaredType;
        Designator = designator;
    }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not BoundDiscardDesignator)
            yield return Designator;
    }
}

internal sealed class BoundPositionalPattern : BoundPattern
{
    internal enum SequenceElementKind
    {
        Single = 0,
        FixedSegment = 1,
        RestSegment = 2,
    }

    public BoundPositionalPattern(
        TypeSymbol tupleType,
        ImmutableArray<BoundPattern> elements,
        BoundDesignator? designator = null,
        BoundExpressionReason reason = BoundExpressionReason.None,
        int restIndex = -1,
        ImmutableArray<int> elementWidths = default,
        ImmutableArray<SequenceElementKind> elementKinds = default,
        bool isSequence = false)
        : base(tupleType, reason)
    {
        Elements = elements;
        Designator = designator;
        RestIndex = restIndex;
        ElementWidths = elementWidths.IsDefaultOrEmpty
            ? ImmutableArray.CreateRange(Enumerable.Repeat(1, elements.Length))
            : elementWidths;
        ElementKinds = elementKinds.IsDefaultOrEmpty
            ? ImmutableArray.CreateRange(Enumerable.Repeat(SequenceElementKind.Single, elements.Length))
            : elementKinds;
        IsSequence = isSequence;
    }

    public ImmutableArray<BoundPattern> Elements { get; }
    public BoundDesignator? Designator { get; }
    public int RestIndex { get; }
    public ImmutableArray<int> ElementWidths { get; }
    public ImmutableArray<SequenceElementKind> ElementKinds { get; }
    public bool IsSequence { get; }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;

        foreach (var element in Elements)
        {
            foreach (var designator in element.GetDesignators())
                yield return designator;
        }
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.DefaultVisit(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.DefaultVisit(this);
    }
}

internal sealed class BoundDeconstructPattern : BoundPattern
{
    public BoundDeconstructPattern(
        TypeSymbol inputType,
        TypeSymbol receiverType,
        TypeSymbol? narrowedType,
        MethodSymbol deconstructMethod,
        ImmutableArray<BoundPattern> arguments,
        BoundDesignator? designator = null,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(inputType, reason)
    {
        InputType = inputType;
        ReceiverType = receiverType;
        NarrowedType = narrowedType;
        DeconstructMethod = deconstructMethod;
        Arguments = arguments;
        Designator = designator;
    }

    public TypeSymbol InputType { get; }
    public TypeSymbol ReceiverType { get; }
    public TypeSymbol? NarrowedType { get; }
    public MethodSymbol DeconstructMethod { get; }
    public ImmutableArray<BoundPattern> Arguments { get; }
    public BoundDesignator? Designator { get; }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;

        foreach (var argument in Arguments)
        {
            foreach (var designator in argument.GetDesignators())
                yield return designator;
        }
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.DefaultVisit(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.DefaultVisit(this);
    }
}

internal sealed class BoundConstantPattern : BoundPattern
{
    // Literal-backed constant pattern (fast path)
    public BoundConstantPattern(
        LiteralTypeSymbol literalType,
        BoundDesignator? designator = null,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(literalType, reason)
    {
        LiteralType = literalType;
        Expression = null;
        Designator = designator;
    }

    // Expression-backed value pattern (e.g. matching against an in-scope variable)
    public BoundConstantPattern(
        BoundExpression expression,
        BoundDesignator? designator = null,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(expression.Type ?? throw new System.ArgumentNullException(nameof(expression.Type)), reason)
    {
        Expression = expression;
        LiteralType = null;
        Designator = designator;
    }

    /// <summary>
    /// When non-null, this constant pattern was produced from a literal and can be treated as a compile-time constant.
    /// </summary>
    public LiteralTypeSymbol? LiteralType { get; }

    /// <summary>
    /// When non-null, this constant pattern compares against a runtime value expression.
    /// </summary>
    public BoundExpression? Expression { get; }
    public BoundDesignator? Designator { get; }

    public object? ConstantValue => LiteralType?.ConstantValue ?? TryGetExpressionConstantValue(Expression);

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;
    }

    private static object? TryGetExpressionConstantValue(BoundExpression? expression)
    {
        return expression switch
        {
            BoundLiteralExpression literal => literal.Value,
            BoundConversionExpression conversion => TryGetExpressionConstantValue(conversion.Expression),
            BoundFieldAccess fieldAccess => fieldAccess.Field.GetConstantValue(),
            BoundMemberAccessExpression memberAccess => memberAccess.Member switch
            {
                FieldSymbol field => field.GetConstantValue(),
                _ => null
            },
            _ => null
        };
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.DefaultVisit(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.DefaultVisit(this);
    }
}

internal sealed class BoundDiscardPattern : BoundPattern
{
    public BoundDiscardPattern(TypeSymbol type, BoundExpressionReason reason = BoundExpressionReason.None)
        : base(type, reason)
    {
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.VisitDiscardPattern(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.VisitDiscardPattern(this);
    }
}

internal closed class BoundDesignator : BoundExpression
{
    protected BoundDesignator(TypeSymbol type, Symbol? symbol = null, BoundExpressionReason reason = BoundExpressionReason.None) : base(type, symbol, reason)
    {
    }
}

internal sealed partial class BoundSingleVariableDesignator : BoundDesignator
{
    public BoundSingleVariableDesignator(LocalSymbol local, BoundExpressionReason reason = BoundExpressionReason.None)
        : base(local.Type, local, reason)
    {
        Local = local;
    }

    public LocalSymbol Local { get; }
}

internal sealed class BoundDiscardDesignator : BoundDesignator
{
    public BoundDiscardDesignator(TypeSymbol type, BoundExpressionReason reason = BoundExpressionReason.None)
        : base(type, null, reason)
    {
    }

    public override void Accept(BoundTreeVisitor visitor)
    {
        visitor.VisitDiscardDesignator(this);
    }

    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor)
    {
        return visitor.VisitDiscardDesignator(this);
    }
}

internal partial class BlockBinder
{
    public override BoundPattern BindPattern(PatternSyntax syntax, TypeSymbol? inputType = null)
    {
        var bound = syntax switch
        {
            ConstantPatternSyntax constant => PatternNameBinding.BindConstant(this, _diagnostics, constant, inputType),
            VariablePatternSyntax variable => BindVariablePattern(variable, inputType),
            DeclarationPatternSyntax d => PatternNameBinding.BindDeclaration(this, _diagnostics, d, inputType),
            PositionalPatternSyntax t => BindPositionalPattern(t, inputType),
            SequencePatternSyntax s => BindSequencePattern(s, inputType),
            DictionaryPatternSyntax d => BindDictionaryPattern(d, inputType),
            MemberPatternSyntax c => ConstantPatternBinding.BindMember(this, _diagnostics, c, inputType),
            NominalDeconstructionPatternSyntax r => BindNominalDeconstructionPattern(r, inputType),
            PropertyPatternSyntax p => BindPropertyPattern(p, inputType),
            _ => PatternOperatorBinding.Bind(this, _diagnostics, syntax, inputType)
        };

        CacheBoundNode(syntax, bound);
        return bound;
    }

    private BoundPattern BindPositionalPattern(PositionalPatternSyntax syntax, TypeSymbol? inputType)
        => PositionalPatternBinding.Bind(this, _diagnostics, syntax, inputType, null);

    private BoundPattern BindSequencePattern(SequencePatternSyntax syntax, TypeSymbol? inputType)
        => SequencePatternBinding.Bind(this, _diagnostics, syntax,
            inputType ?? Compilation.GetSpecialType(SpecialType.System_Object), null);

    private BoundPattern BindDictionaryPattern(DictionaryPatternSyntax syntax, TypeSymbol? inputType)
        => DictionaryPatternBinding.Bind(this, _diagnostics, syntax,
            inputType ?? Compilation.GetSpecialType(SpecialType.System_Object), null);

    private BoundPattern BindPositionalPatternElement(PatternSyntax syntax, TypeSymbol? expectedType)
    {
        expectedType ??= Compilation.GetSpecialType(SpecialType.System_Object);

        return BindPattern(syntax, expectedType);
    }

    private BoundPattern BindNominalDeconstructionPattern(NominalDeconstructionPatternSyntax syntax, TypeSymbol? inputType)
        => NominalPatternDispatch.Bind(this, _diagnostics, syntax, inputType);

    private MethodSymbol? FindDeconstructMethod(TypeSymbol inputType, int parameterCount)
        => DeconstructLookup.Find(this, inputType, parameterCount).Method;

    private static int GetDeconstructParameterOffset(MethodSymbol deconstructMethod)
    {
        return deconstructMethod.IsExtensionMethod ? 1 : 0;
    }

    private BoundPattern BindPropertyPattern(PropertyPatternSyntax syntax, TypeSymbol? inputType)
        => PropertyPatternBinding.Bind(this, _diagnostics, syntax, inputType);

    private static TypeSymbol StripNullableReference(TypeSymbol type)
        => type is NullableTypeSymbol { IsValueType: false } nullable ? nullable.UnderlyingType : type;

    private bool CanPatternMatchInputType(TypeSymbol inputType, TypeSymbol targetType)
    {
        inputType = StripNullableReference(UnwrapAlias(inputType));
        targetType = StripNullableReference(UnwrapAlias(targetType));

        if (inputType.TypeKind == TypeKind.Error || targetType.TypeKind == TypeKind.Error)
            return true;

        if (TypeCoverageHelper.CanTypeParameterMatchPattern(inputType, targetType))
            return true;

        return Compilation.ClassifyConversion(inputType, targetType).Exists ||
               Compilation.ClassifyConversion(targetType, inputType).Exists;
    }
}

internal partial class BlockBinder
{
    private BoundExpression BindIsPatternExpression(IsPatternExpressionSyntax syntax)
    {
        var expression = BindExpression(syntax.Expression);
        var pattern = BindPattern(syntax.Pattern, expression.Type);

        var booleanType = Compilation.GetSpecialType(SpecialType.System_Boolean);

        return new BoundIsPatternExpression(expression, pattern, booleanType);
    }

    private BoundSingleVariableDesignator? BindSingleVariableDesignation(SingleVariableDesignationSyntax single)
        => VariablePatternBinding.BindStandalone(this, _diagnostics, single) as BoundSingleVariableDesignator;
}

internal sealed class BoundPropertyPattern : BoundPattern
{
    public BoundPropertyPattern(
        TypeSymbol inputType,
        TypeSymbol receiverType,
        TypeSymbol? narrowedType,
        BoundDesignator? designator,
        ImmutableArray<BoundPropertySubpattern> properties,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(inputType, reason)
    {
        InputType = inputType;
        ReceiverType = receiverType;
        NarrowedType = narrowedType;
        Designator = designator;
        Properties = properties;
    }

    public TypeSymbol InputType { get; }
    public TypeSymbol ReceiverType { get; }
    public TypeSymbol? NarrowedType { get; }
    public BoundDesignator? Designator { get; }
    public ImmutableArray<BoundPropertySubpattern> Properties { get; }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;

        foreach (var p in Properties)
            foreach (var d in p.Pattern.GetDesignators())
                yield return d;
    }

    public override void Accept(BoundTreeVisitor visitor) => visitor.DefaultVisit(this);
    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor) => visitor.DefaultVisit(this);
}

internal sealed class BoundDictionaryPattern : BoundPattern
{
    public BoundDictionaryPattern(
        TypeSymbol inputType,
        TypeSymbol receiverType,
        TypeSymbol keyType,
        TypeSymbol valueType,
        BoundDesignator? designator,
        ImmutableArray<BoundDictionarySubpattern> entries,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(inputType, reason)
    {
        InputType = inputType;
        ReceiverType = receiverType;
        KeyType = keyType;
        ValueType = valueType;
        Designator = designator;
        Entries = entries;
    }

    public TypeSymbol InputType { get; }
    public TypeSymbol ReceiverType { get; }
    public TypeSymbol KeyType { get; }
    public TypeSymbol ValueType { get; }
    public BoundDesignator? Designator { get; }
    public ImmutableArray<BoundDictionarySubpattern> Entries { get; }

    public override IEnumerable<BoundDesignator> GetDesignators()
    {
        if (Designator is not null && Designator is not BoundDiscardDesignator)
            yield return Designator;

        foreach (var entry in Entries)
        {
            foreach (var designator in entry.Pattern.GetDesignators())
                yield return designator;
        }
    }

    public override void Accept(BoundTreeVisitor visitor) => visitor.DefaultVisit(this);
    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor) => visitor.DefaultVisit(this);
}

internal readonly record struct BoundDictionarySubpattern(
    BoundExpression Key,
    BoundPattern Pattern);

internal readonly record struct BoundPropertySubpattern(
    Symbol Member,
    TypeSymbol Type,
    BoundPattern Pattern);

internal enum BoundComparisonPatternOperator
{
    Equals,
    NotEquals,
    LessThan,
    LessThanOrEqual,
    GreaterThan,
    GreaterThanOrEqual,
}

internal sealed class BoundComparisonPattern : BoundPattern
{
    public BoundComparisonPattern(
        TypeSymbol inputType,
        BoundComparisonPatternOperator @operator,
        BoundExpression value,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(inputType, reason)
    {
        InputType = inputType;
        Operator = @operator;
        Value = value;
    }

    public TypeSymbol InputType { get; }
    public BoundComparisonPatternOperator Operator { get; }
    public BoundExpression Value { get; }

    public override void Accept(BoundTreeVisitor visitor) => visitor.VisitComparisonPattern(this);
    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor) => visitor.VisitComparisonPattern(this);
}

internal sealed class BoundRangePattern : BoundPattern
{
    public BoundRangePattern(
        TypeSymbol inputType,
        BoundExpression? lowerBound,
        BoundExpression? upperBound,
        bool isUpperExclusive = true,
        BoundExpressionReason reason = BoundExpressionReason.None)
        : base(inputType, reason)
    {
        LowerBound = lowerBound;
        UpperBound = upperBound;
        IsUpperExclusive = isUpperExclusive;
    }

    /// <summary>Lower inclusive bound expression, or null for open-ended lower bound.</summary>
    public BoundExpression? LowerBound { get; }

    /// <summary>Upper bound expression, or null for open-ended upper bound.</summary>
    public BoundExpression? UpperBound { get; }

    public bool IsUpperExclusive { get; }

    public override IEnumerable<BoundDesignator> GetDesignators() => [];

    public override void Accept(BoundTreeVisitor visitor) => visitor.VisitRangePattern(this);
    public override TResult Accept<TResult>(BoundTreeVisitor<TResult> visitor) => visitor.VisitRangePattern(this);
}
