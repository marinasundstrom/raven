using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : MemberAccessServices, ConstructorServices, MethodGroupServices, AssignmentServices, ElementAccessServices, IndexerOverloadServices
{
    ImmutableArray<MethodSymbol> MemberReceiverServices.ReceiverMethods(string name, TypeSymbol receiverType, Location location, bool isStatic)
    {
        if (Compilation.Options.FrameworkProjectionMode == FrameworkProjectionMode.Standard &&
            FrameworkProjectionCatalog.TryGetStandard(receiverType, name, out _))
        {
            var resolution = FrameworkProjectionCatalog.ResolveStandardMethods(Compilation, receiverType, name);
            foreach (var failure in resolution.Failures)
                _diagnostics.ReportFrameworkProjectionUnavailable(failure.ProjectionId, failure.Reason, location);
            return resolution.Methods;
        }

        return new SymbolQuery(name, receiverType, IsStatic: isStatic)
            .LookupMethods(this)
            .ToImmutableArray();
    }

    private TypeSymbol EnsureSourceMemberSignatureDeclaredForExactLookup(TypeSymbol receiverType, string memberName)
    {
        // Suppressing broad namespace completion must not suppress the exact
        // signature needed by a member expression during a document-only query.
        if (string.IsNullOrEmpty(memberName) ||
            receiverType is not NamedTypeSymbol namedReceiverType)
        {
            return receiverType;
        }

        if (!Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
            Compilation.EnsureSourceTypeDeclarationsDeclared();
        if (Compilation.GetSourceMemberLookupType(namedReceiverType) is not { } selectedReceiverType)
            return Compilation.ErrorTypeSymbol;
        receiverType = namedReceiverType = selectedReceiverType;

        var semanticModel = SemanticModel;
        if (semanticModel is null)
            return receiverType;

        var result = receiverType;
        for (NamedTypeSymbol? current = namedReceiverType; current is not null; current = current.BaseType)
        {
            if (!semanticModel.TryEnsureSourceTypeMemberSignatureDeclared(current, memberName, out var ensuredType))
                continue;

            if (SymbolEqualityComparer.Default.Equals(current, namedReceiverType))
                result = ensuredType;
        }

        return result;
    }

    private BoundExpression BindInvocationOnMethodGroup(BoundMethodGroupExpression methodGroup, InvocationExpressionSyntax syntax)
        => (_invocationResolver ??= new MethodGroupBinding(this)).Bind(_diagnostics, methodGroup, syntax);

    TypeSymbol? MethodGroupServices.Target(InvocationExpressionSyntax syntax) => GetScopedTargetType(syntax);

    TypeSymbol MethodGroupServices.TypeArgument(TypeSyntax syntax) =>
        BindTypeSyntaxAsExpression(syntax).Type ?? Compilation.ErrorTypeSymbol;

    bool MethodGroupServices.ArgumentErrors(BoundArgument[] bound, SeparatedSyntaxList<ArgumentSyntax> arguments) =>
        HasArgumentBindingErrors(bound) || HasExistingArgumentErrors(arguments);

    BoundExpression MethodGroupServices.Construct(NamedTypeSymbol type, InvocationExpressionSyntax syntax) =>
        BindConstructorInvocation(type, syntax, receiverSyntax: syntax.Expression, receiver: null);

    BoundInvocationExpression MethodGroupServices.Invoke(MethodSymbol method, BoundArgument[] arguments,
        BoundExpression? receiver, BoundExpression? extension, SyntaxNode receiverSyntax, InvocationExpressionSyntax syntax)
    {
        var converted = ConvertInvocationArguments(method, arguments, extension, receiverSyntax, syntax, out var source);
        ReportMemberUseDiagnostics(method, syntax.Expression.GetLocation());
        return new BoundInvocationExpression(method, converted, receiver, source);
    }

    private ImmutableArray<MethodSymbol> FilterInvocationCandidatesForArgumentBinding(
        ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments, BoundExpression? receiver = null)
        => MethodGroupBinding.Filter(Compilation, methods, arguments.Count, receiver);

    protected BoundArgument[] BindInvocationArgumentsWithCandidateTargetTypes(
        ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        out bool hasErrors,
        BoundExpression? receiver = null,
        TypeSymbol? pipeReceiverType = null,
        ImmutableArray<TypeSymbol> explicitTypeArguments = default)
        => InvocationArgumentBinding.Bind(this, methods, arguments, out hasErrors, receiver, pipeReceiverType, explicitTypeArguments);

    Binder InvocationArgumentServices.Scope => this;

    TypeSymbol InvocationArgumentServices.NormalizeTarget(TypeSymbol type) => UnwrapAlias(UnwrapTaskLikeTargetType(type));

    bool InvocationArgumentServices.IsNaturalValue(ExpressionSyntax expression)
    {
        BoundExpression value;
        using (_diagnostics.CreateNonReportingScope())
            value = BindExpression(expression);
        RemoveCachedBoundNode(expression);
        return value is not BoundMethodGroupExpression && !HasExpressionErrors(value);
    }

    BoundExpression InvocationArgumentServices.BindArgument(ArgumentSyntax argument, TypeSymbol? target, RefKind kind) =>
        InvocationOperandBinding.Bind(this, _diagnostics, argument, target, kind);

    bool InvocationArgumentServices.HasErrors(BoundExpression expression) => HasExpressionErrors(expression);

    void InvocationArgumentServices.Forget(ExpressionSyntax expression) => RemoveCachedBoundNode(expression);

    void InvocationArgumentServices.RecordTargets(FunctionExpressionSyntax lambda, ImmutableArray<MethodSymbol> methods,
        int index, bool extension, TypeSymbol? receiver, bool pipe, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions) =>
        RecordLambdaTargets(lambda, methods, index, extension, receiver, pipe, substitutions);

    private BoundExpression BindConstructorInvocation(
        NamedTypeSymbol typeSymbol,
        InvocationExpressionSyntax invocation,
        SyntaxNode receiverSyntax,
        BoundExpression? receiver = null)
        => ConstructorBinding.Bind(this, typeSymbol, invocation, receiverSyntax, receiver);

    ImmutableArray<MethodSymbol> ConstructorServices.Filter(ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments) =>
        FilterInvocationCandidatesForArgumentBinding(methods, arguments);

    bool ConstructorServices.ValidateConstraints(NamedTypeSymbol type, Location location) =>
        ValidateTypeArgumentConstraints(type, type.TypeArguments, _ => location);

    TypeSymbol? ConstructorServices.Target(SyntaxNode call) =>
        GetTargetType(call) is { TypeKind: not TypeKind.Error } target ? UnwrapTaskLikeTargetType(UnwrapAlias(target)) : null;

    bool ConstructorServices.Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda) =>
        EnsureLambdaCompatible(parameter, lambda);

    bool ConstructorServices.Accessible(MethodSymbol constructor, Location location) =>
        EnsureMemberAccessible(constructor, location, "constructor");

    void ConstructorServices.ReportUse(MethodSymbol constructor, Location location) => ReportMemberUseDiagnostics(constructor, location);

    BoundExpression[] ConstructorServices.Convert(MethodSymbol constructor, BoundArgument[] arguments, SyntaxNode call) =>
        ConvertArguments(constructor.Parameters, arguments, call);

    BoundObjectInitializer ConstructorServices.Initialize(NamedTypeSymbol type, ObjectInitializerExpressionSyntax syntax) =>
        BindObjectInitializer(type, syntax);

    void ConstructorServices.ReportSuppressed(BoundArgument[] arguments) => ReportSuppressedLambdaDiagnostics(arguments);

    void ConstructorServices.ClearLambdas(InvocationExpressionSyntax invocation) => InitialLambdaBinding.ClearBody(this, invocation);

    protected static MethodSymbol EnsureConstructedConstructor(MethodSymbol constructor, NamedTypeSymbol typeSymbol)
    {
        if (constructor is null)
            throw new ArgumentNullException(nameof(constructor));
        if (typeSymbol is null)
            throw new ArgumentNullException(nameof(typeSymbol));

        if (constructor is SubstitutedMethodSymbol || constructor is ConstructedMethodSymbol)
            return constructor;

        if (typeSymbol is not ConstructedNamedTypeSymbol constructed)
            return constructor;

        if (constructed.ConstructedFrom is not NamedTypeSymbol originalDefinition)
            return constructor;

        if (constructor.ContainingType is not NamedTypeSymbol containingDefinition)
            return constructor;

        if (!SymbolEqualityComparer.Default.Equals(containingDefinition, originalDefinition))
            return constructor;

        return new SubstitutedMethodSymbol(constructor, constructed);
    }

    // ============================
    // Conditional access helpers
    // ============================

    private BoundExpression BindConditionalAccessExpression(ConditionalAccessExpressionSyntax syntax)
    {
        var receiver = BindExpressionAllowingEvent(syntax.Expression);
        return ApplyConditionalCallPolicy(ConditionalAccessBinding.Bind(this, _diagnostics, syntax, receiver), syntax);
    }

    NamedTypeSymbol? ConditionalAccessServices.CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right)
    {
        static IEnumerable<NamedTypeSymbol> Interfaces(TypeSymbol type) =>
            type is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract
                ? type.AllInterfaces.Prepend(contract)
                : type.AllInterfaces;

        if (Compilation.Options.MetadataImportOptions?.UseNativeMetadata != true ||
            !SymbolEqualityComparer.Default.Equals(carrier.OriginalDefinition, Compilation.GetTypeByMetadataName("System.Result`2")))
            return null;

        var comparer = SymbolEqualityComparer.Default;
        if (Compilation.GetTypeByMetadataName("System.Error") is not NamedTypeSymbol errorInterface)
            return null;

        var rightInterfaces = Interfaces(right).ToHashSet(comparer);
        var common = Interfaces(left).Where(i => rightInterfaces.Contains(i) &&
            (comparer.Equals(i, errorInterface) || i.AllInterfaces.Contains(errorInterface, comparer))).ToArray();
        return common.FirstOrDefault(candidate =>
            common.All(other => comparer.Equals(candidate, other) || candidate.AllInterfaces.Contains(other, comparer)));
    }

    BoundExpression ConditionalAccessServices.BindContinuation(ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup)
        => ConditionalChainBinding.Bind(this, _diagnostics, syntax, receiver, lookup);

    BoundExpression ConditionalAccessServices.EventReceiver(EventSymbol symbol, BoundMemberAccessExpression access, ExpressionSyntax syntax)
        => InvocationCalleeBinding.EventReceiver(this, symbol, access, syntax);

    BoundExpression ConditionalChainServices.Member(BoundExpression receiver, SimpleNameSyntax name,
        bool preferMethods, bool conditional, TypeSymbol? lookup)
        => BindMemberAccessOnReceiver(receiver, name, preferMethods, allowEventAccess: !preferMethods,
            suppressNullWarning: conditional, receiverTypeForLookup: lookup, forceExtensionReceiver: conditional);

    BoundExpression ConditionalChainServices.Pointer(BoundExpression receiver, MemberAccessExpressionSyntax member, bool preferMethods)
        => MemberReceiverBinding.Pointer(this, member, preferMethods, !preferMethods, receiver);

    BoundExpression ConditionalChainServices.Element(BoundExpression receiver, BracketedArgumentListSyntax arguments,
        ExpressionSyntax syntax, bool conditional)
        => BindElementAccessExpression(receiver, arguments, syntax, suppressNullWarning: conditional);

    BoundExpression ConditionalChainServices.Invoke(BoundExpression target, InvocationExpressionSyntax syntax)
        => target is BoundMethodGroupExpression methods
            ? BindInvocationOnMethodGroup(methods, syntax)
            : DispatchInvocation(target, "Invoke", syntax);

    void ConditionalChainServices.Cache(ExpressionSyntax syntax, BoundExpression result)
        => CacheBoundNode(syntax, result);

    BoundExpression ConditionalChainServices.HasValue(BoundExpression receiver)
        => CreateNullableHasValueCondition(receiver);

    BoundExpression ConditionalChainServices.Assign(BoundExpression target, ExpressionSyntax right, SyntaxNode node,
        ConditionalAccessExpressionSyntax left, SyntaxKind op)
        => new AssignmentBinding(this, this, _diagnostics).BoundTarget(target, right, node, left, op);

    private BoundExpression BindElementAccessExpression(ElementAccessExpressionSyntax syntax)
    {
        var receiver = BindExpression(syntax.Expression);
        return BindElementAccessExpression(receiver, syntax.ArgumentList, syntax, suppressNullWarning: false);
    }

    private BoundExpression BindElementAccessExpression(
        BoundExpression receiver,
        BracketedArgumentListSyntax argumentList,
        SyntaxNode syntax,
        bool suppressNullWarning)
    {
        if (!suppressNullWarning)
            ReportNullableValueMemberAccess(receiver, syntax);

        return ElementAccessBinding.Read(this, _diagnostics, receiver, argumentList, syntax);
    }

    TypeSymbol ElementAccessServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    BoundExpression ElementAccessServices.BindIndex(ExpressionSyntax syntax) => BindExpression(syntax);

    BoundExpression ElementAccessServices.ReadIndexer(BoundExpression receiver, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node)
    {
        var resolution = ImplicitIndexBinding.Resolve(this, receiver.Type!, arguments, syntax, setter: false, getter: false);
        if (resolution.Indexer is { } indexer)
            return CreateIndexerAccess(receiver, resolution, indexer, node);
        if (resolution.Ambiguous)
            return new BoundErrorExpression(Compilation.ErrorTypeSymbol, null, BoundExpressionReason.Ambiguous);
        ReportIndexerResolutionFailure(receiver.Type!, arguments, node.GetLocation());
        return new BoundErrorExpression(receiver.Type!, null, BoundExpressionReason.NotFound);
    }

    TypeSymbol ElementAccessServices.RangeType => GetRangeType();

    BoundExpression ElementAccessServices.ConvertRange(BoundExpression range, TypeSymbol type, ExpressionSyntax syntax)
    {
        if (type.TypeKind == TypeKind.Error || !ShouldAttemptConversion(range))
            return range;
        if (IsAssignable(type, range.Type, out var conversion))
            return ApplyConversion(range, type, conversion, syntax);
        ReportCannotConvertFromTypeToType(
            range.Type.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            type.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return new BoundErrorExpression(type, null, BoundExpressionReason.TypeMismatch);
    }

    MethodSymbol? ElementAccessServices.ArraySlice(ArrayTypeSymbol array, TypeSymbol rangeType)
        => Compilation.ResolveArraySliceMethod(array, rangeType);

    Targets.RuntimeRangeSliceMembers? ElementAccessServices.RuntimeSlice(TypeSymbol receiver, TypeSymbol range)
        => receiver.SpecialType == SpecialType.System_String
            ? Compilation.ResolveStringSliceMembers(range)
            : Compilation.ResolveSpanSliceMembers(receiver, range);

    LocalSymbol ElementAccessServices.SliceTemp(TypeSymbol type, SyntaxNode syntax) => CreateTempLocal("slice", type, syntax);

    private BoundExpression ConvertExtensionIndexerReceiver(BoundExpression receiver, PropertySymbol indexer, SyntaxNode? syntax)
    {
        if (!indexer.IsExtensionProperty) return receiver;
        var target = (indexer.GetMethod ?? indexer.SetMethod)!.Parameters[0].Type;
        var conversion = Compilation.ClassifyConversion(receiver.Type!, target);
        return ApplyConversion(receiver, target, conversion, syntax);
    }

    IEnumerable<PropertySymbol> IndexerOverloadServices.Candidates(TypeSymbol type, bool setter, bool getter, bool extensions) =>
        extensions
            ? LookupExtensionProperties("Item", type).Where(p => IndexerCandidateLookup.Extension(this, p, setter, getter))
            : IndexerCandidateLookup.Instance(this, type, setter, getter);

    bool IndexerOverloadServices.AcceptsArray(TypeSymbol type, BoundExpression argument) =>
        argument.Type is { } source && IsAssignable(type, source, out _);

    BoundExpression? IndexerOverloadServices.ConvertArgument(BoundExpression argument, TypeSymbol type,
        ExpressionSyntax syntax, bool expanded, out bool identity)
    {
        identity = true;
        if (!expanded && (type.TypeKind == TypeKind.Error || !ShouldAttemptConversion(argument)))
            return argument;
        var bound = BindLambdaToDelegateIfNeeded(argument, type);
        if (bound.Type is not { } source || !IsAssignable(type, source, out var conversion))
            return null;
        identity = conversion.IsIdentity;
        return ApplyConversion(bound, type, conversion, syntax);
    }

    void IndexerOverloadServices.Ambiguous(PropertySymbol first, PropertySymbol second, bool setter,
        SeparatedSyntaxList<ArgumentSyntax> syntax)
    {
        static string Describe(PropertySymbol property, bool setter)
        {
            var accessor = setter ? property.SetMethod ?? property.GetMethod : property.GetMethod;
            var owner = (accessor?.ContainingType ?? property.ContainingType)?.ToDisplayStringKeywordAware(
                SymbolDisplayFormat.MinimallyQualifiedFormat);
            var parameters = string.Join(", ", property.Parameters.Select(static p =>
                p.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)));
            return owner is null ? $"self[{parameters}]" : $"{owner}.self[{parameters}]";
        }

        _diagnostics.ReportCallIsAmbiguous(Describe(first, setter), Describe(second, setter),
            syntax.Count > 0 ? syntax[0].GetLocation() : Location.None);
    }

    private void ReportIndexerResolutionFailure(
        TypeSymbol receiverType,
        BoundExpression[] arguments,
        Location location)
    {
        var candidates = IndexerCandidateLookup.Instance(this, receiverType, setter: false, getter: true);
        var receiverTypeText = FormatIndexableReceiverType(receiverType);

        if (candidates.Count == 0)
        {
            _diagnostics.ReportCannotApplyIndexingWithToAnExpressionOfType(receiverTypeText, location);
            return;
        }

        _diagnostics.ReportNoMatchingIndexer(
            receiverTypeText,
            FormatIndexerArgumentTypes(arguments),
            FormatIndexerParameterTypes(candidates),
            location);
    }

    private static string FormatIndexableReceiverType(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);

    private static string FormatIndexerArgumentTypes(BoundExpression[] arguments)
    {
        if (arguments.Length == 0)
            return "no arguments";

        return string.Join(", ", arguments.Select(argument => argument.Type is { } type
            ? type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)
            : "unknown"));
    }

    private static string FormatIndexerParameterTypes(IEnumerable<PropertySymbol> candidates)
        => string.Join("; ", candidates
            .Select(FormatIndexerParameterTypes)
            .Distinct(StringComparer.Ordinal));

    private static string FormatIndexerParameterTypes(PropertySymbol indexer)
    {
        var parameters = indexer.Parameters;
        if (parameters.Length == 0)
            return "none";

        var parameterTypes = parameters.Select(parameter =>
            $"'{parameter.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)}'");

        return parameters.Length == 1
            ? parameterTypes.Single()
            : $"({string.Join(", ", parameterTypes)})";
    }

    protected override BoundExpression BindAssignment(ExpressionSyntax leftSyntax, ExpressionSyntax rightSyntax,
        SyntaxNode node, SyntaxKind operatorTokenKind, BoundExpression? boundRight = null) =>
        new AssignmentBinding(this, this, _diagnostics).Bind(leftSyntax, rightSyntax, node, operatorTokenKind, boundRight);

    BoundExpression AssignmentServices.BindLeft(ExpressionSyntax syntax) => BindExpressionAllowingEvent(syntax);

    bool AssignmentServices.CanSubscribe(MethodSymbol accessor, SyntaxNode syntax) =>
        EnsureMemberAccessible(accessor, syntax.GetLocation(), GetSymbolKindForDiagnostic(accessor));

    private BoundExpression ConvertValueForAssignment(BoundExpression value, TypeSymbol targetType, SyntaxNode syntax)
    {
        if (targetType.TypeKind == TypeKind.Error || value.Type is null || !ShouldAttemptConversion(value))
            return value;

        value = BindLambdaToDelegateIfNeeded(value, targetType);

        if (!IsAssignable(targetType, value, out var conversion))
        {
            ReportCannotAssignFromTypeToType(value.Type, targetType, syntax.GetLocation());
            return new BoundErrorExpression(targetType, null, BoundExpressionReason.TypeMismatch);
        }

        return ApplyConversion(value, targetType, conversion, syntax);
    }

    protected override bool HasUnreachableEndPoint(BlockStatementSyntax block)
    {
        var flow = SemanticModel.AnalyzeControlFlowInternal(
            new ControlFlowRegion(block),
            block,
            analyzeJumpPoints: false);
        return flow is { Succeeded: true, EndPointIsReachable: false };
    }

    private BoundExpression BindMemberAccessExpression(MemberAccessExpressionSyntax memberAccess,
        bool preferMethods = false, bool allowEventAccess = false, bool deferNullableMethodGroupCheck = false)
        => MemberReceiverBinding.Bind(this, memberAccess, preferMethods, allowEventAccess, deferNullableMethodGroupCheck);

    Symbol? MemberReceiverServices.ReceiverSymbol(IdentifierNameSyntax identifier, string name)
        => IdentifierContext.UsedBeforeDeclaration(identifier, name) ? null : LookupIdentifierSymbol(identifier, name);

    TypeSymbol MemberReceiverServices.PrepareReceiver(TypeSymbol type, string name)
        => EnsureSourceMemberSignatureDeclaredForExactLookup(type, name);

    void MemberReceiverServices.RememberType(ExpressionSyntax syntax, BoundTypeExpression receiver)
        => CacheBoundNode(syntax, receiver);

    BoundExpression MemberReceiverServices.ReadMember(BoundExpression receiver, SimpleNameSyntax name,
        bool preferMethods, bool allowEventAccess, TypeSymbol? lookup)
        => BindMemberAccessOnReceiver(receiver, name, preferMethods, allowEventAccess,
            suppressNullWarning: true, receiverTypeForLookup: lookup, forceExtensionReceiver: false);

    void MemberReceiverServices.CheckNullableReceiver(BoundExpression receiver, ExpressionSyntax syntax)
        => ReportNullableValueMemberAccess(receiver, syntax);

    /// <summary>
    /// Shared member-access core used by both '.' and '?.' so conditional access can see extensions.
    /// </summary>
    private BoundExpression BindMemberAccessOnReceiver(
        BoundExpression receiver,
        SimpleNameSyntax simpleName,
        bool preferMethods,
        bool allowEventAccess,
        bool suppressNullWarning,
        TypeSymbol? receiverTypeForLookup,
        bool forceExtensionReceiver)
        => MemberAccessBinding.Bind(this, receiver, simpleName, preferMethods, allowEventAccess,
            suppressNullWarning, receiverTypeForLookup, forceExtensionReceiver);

    NamedTypeSymbol? MemberAccessServices.NamespaceType(NamespaceSymbol owner, string name, int arity)
        => LookupCanonicalNamespaceType(owner, name, arity);

    ImmutableArray<TypeSymbol> MemberAccessServices.MemberArguments(GenericNameSyntax generic)
    {
        _ = BindTypeSyntax(generic);
        return MethodCandidates.TypeArguments(this, generic);
    }

    TypeSymbol? MemberAccessServices.ConstructMember(NamedTypeSymbol type, GenericNameSyntax syntax,
        ImmutableArray<TypeSymbol> arguments, bool requireConstruction)
    {
        if (!ValidateTypeArgumentConstraints(type, arguments,
            i => GetTypeArgumentLocation(syntax.TypeArgumentList.Arguments, syntax.GetLocation(), i)))
            return null;
        return TryConstructGeneric(type, arguments, type.Arity) as NamedTypeSymbol ?? (requireConstruction ? null : type);
    }

    BoundExpression MemberAccessServices.MemberGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location)
        => BindMethodGroup(receiver, methods, location);

    BoundExpression MemberAccessServices.InvokeGetter(MethodSymbol getter, BoundExpression receiver, SyntaxNode syntax)
    {
        var arguments = Array.Empty<BoundArgument>();
        var chosen = OverloadResolver.ApplyTypeArgumentInference(getter, receiver, arguments,
            Compilation, this, ImmutableArray<TypeSymbol>.Empty) ?? getter;
        var converted = ConvertInvocationArguments(chosen, arguments, receiver, syntax, syntax, out var extensionReceiver);
        ReportMemberUseDiagnostics(chosen, syntax.GetLocation());
        return new BoundInvocationExpression(chosen, converted, receiver: null, extensionReceiver);
    }

    private BoundExpression BindMemberBindingExpression(MemberBindingExpressionSyntax binding, bool allowEventAccess = false)
        => ImplicitMemberBinding.Bind(this, binding, allowEventAccess);

    private BoundExpression BindMemberBindingExpression(MemberBindingExpressionSyntax binding, TypeSymbol expectedType, bool allowEventAccess = false)
        => ImplicitMemberBinding.Resolve(this, binding.Name.Identifier, binding.Name, expectedType, allowEventAccess);

    private BoundExpression? TryBindDiscriminatedUnionCase(TypeSymbol? receiverType, string memberName, Location location)
        => UnionCaseValueBinding.Lookup(this, receiverType, memberName, location);

    private TypeSymbol UnwrapTaskLikeTargetType(TypeSymbol type)
    {
        if (type is null)
            return Compilation.ErrorTypeSymbol;

        // Normalize literals first.
        type = type.UnwrapLiteralType() ?? type;

        if (type is NamedTypeSymbol named && !named.TypeArguments.IsDefaultOrEmpty)
        {
            // Unwrap common task-like wrappers so target-typed members bind to the underlying value.
            // This is important for constructs like `return .None` in an `async` method returning `Task<Optional<T>>`.
            var ns = named.ContainingNamespace?.ToDisplayString(SymbolDisplayFormat.RavenErrorMessageFormat
                .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces));
            if (ns == "System.Threading.Tasks" && (named.Name == "Task" || named.Name == "ValueTask"))
                return named.TypeArguments[0];
        }

        return type;
    }
}
