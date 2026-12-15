using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    protected override BoundStatement BindMacroStatement(FreestandingMacroExpressionSyntax macroExpression)
    {
        var expansion = GetFreestandingMacroExpansion(macroExpression);
        if (expansion?.Statement is not { } expansionStatement)
            return new BoundExpressionStatement(ErrorExpression(reason: BoundExpressionReason.NotFound));

        SemanticModel.RegisterMacroReplacementSyntaxTree(macroExpression, expansionStatement);
        var boundStatement = BindStatement(expansionStatement);
        CacheBoundNode(expansionStatement, boundStatement);
        return boundStatement;
    }

    protected override bool HasLockMethods => Compilation.GetLockMethods() is not null;

    protected override MethodSymbol? ResolveLocalFunction(FunctionStatementSyntax function)
        => (SemanticModel.GetBinder(function, this) as FunctionBinder)?.GetMethodSymbol();

    protected override SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement)
        => SemanticModel.EnsureLocalTypeDeclarationBound(statement.Declaration, this);

    protected override void ReportUnreachableStatements(SyntaxNode block)
    {
        if (!SemanticModel.IsCollectingBindingDiagnosticsForCurrentFlow)
            return;

        var controlFlow = block switch
        {
            BlockStatementSyntax statementBlock => SemanticModel.AnalyzeControlFlowInternal(new ControlFlowRegion(statementBlock), statementBlock, analyzeJumpPoints: false),
            BlockSyntax expressionBlock when expressionBlock.Statements.Count > 0 => SemanticModel.AnalyzeControlFlowInternal(expressionBlock, analyzeJumpPoints: false),
            _ => null
        };

        if (controlFlow is not { Succeeded: true })
            return;

        foreach (var statement in controlFlow.UnreachableStatements)
            _diagnostics.ReportUnreachableCodeDetected(statement.GetLocation());
    }

    private BoundStatement BindForStatement(ForStatementSyntax forStmt)
    {
        var semanticModel = SemanticModel;
        var loopBinder = semanticModel is null || forStmt.SyntaxTree is null
            ? this
            : semanticModel.GetBinder(forStmt, this) as BlockBinder ?? this;
        using var loopExecutionScope = EnterNestedBinderExecutionScope(loopBinder);
        return BindForLoop(forStmt, loopBinder);
    }

    protected override void ReportInvalidIterationTarget(TypeSymbol source, TypeSymbol target, Location location)
        => ReportCannotAssignFromTypeToType(source, target, location);

    protected override AttributeValidationServices AttributeServices => Compilation;

    protected override ForIterationInfo ClassifyForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (collection is BoundRangeExpression range)
            return ClassifyRangeIteration(range, iterationSyntax);

        if (collectionType is ArrayTypeSymbol arrayType)
            return ForIterationInfo.ForArray(arrayType);

        if (Compilation.Options.RuntimeIterationContract is { } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                contract.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            TryClassifyForEnumerator(collectionType, out var iteration))
        {
            return iteration;
        }

        var enumerableType = Compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            enumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    protected override ForIterationInfo ClassifyAwaitForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (Compilation.Options.RuntimeIterationContract is { Async: { } selected } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason, async: true))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                selected.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            TryClassifyAwaitForEnumerator(collectionType, out var iteration))
        {
            return iteration;
        }

        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        var asyncEnumerableDefinition = Compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1") as NamedTypeSymbol;
        var asyncEnumerableType = asyncEnumerableDefinition is not null
            ? (TypeSymbol)asyncEnumerableDefinition.Construct(objectType)
            : Compilation.ErrorTypeSymbol;

        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            asyncEnumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    protected override bool TryClassifyAwaitForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (Compilation.Options.RuntimeIterationContract is { Async: not null } contract)
            return TryClassifyTargetIteration(collectionType, contract, out iteration, out _, async: true);
        if (collectionType is NamedTypeSymbol namedType)
        {
            if (TryClassifyAsyncPatternGetEnumerator(namedType, out iteration))
                return true;

            if (TryClassifyAsyncEnumerableInterface(namedType, out iteration))
                return true;
        }

        if (collectionType is TypeParameterSymbol typeParameter)
        {
            foreach (var constraintType in typeParameter.ConstraintTypes)
            {
                if (TryClassifyAwaitForEnumerator(constraintType, out iteration))
                    return true;
            }
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyAsyncPatternGetEnumerator(
        NamedTypeSymbol receiverType,
        out ForIterationInfo iteration)
    {
        foreach (var getAsyncEnumerator in receiverType
                     .GetMembers("GetAsyncEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic))
        {
            if (!IsSymbolAccessible(getAsyncEnumerator))
                continue;

            if (!CanInvokeAsyncEnumeratorFactoryWithoutArguments(getAsyncEnumerator))
                continue;

            if (!TryResolveAsyncEnumeratorMembers(getAsyncEnumerator.ReturnType, out var moveNextAsyncMethod, out var currentGetter, out var disposeAsyncMethod))
                continue;

            iteration = ForIterationInfo.ForAsync(
                currentGetter.ReturnType,
                getAsyncEnumerator,
                moveNextAsyncMethod,
                currentGetter,
                disposeAsyncMethod,
                BindAsyncFactoryArguments(getAsyncEnumerator));
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyAsyncEnumerableInterface(NamedTypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (!TryGetGenericAsyncEnumerableInterface(collectionType, out var asyncEnumerableInterface))
        {
            iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
            return false;
        }

        foreach (var getAsyncEnumeratorMethod in asyncEnumerableInterface
                     .GetMembers("GetAsyncEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic))
        {
            if (!CanInvokeAsyncEnumeratorFactoryWithoutArguments(getAsyncEnumeratorMethod))
                continue;

            if (!TryResolveAsyncEnumeratorMembers(getAsyncEnumeratorMethod.ReturnType, out var moveNextAsyncMethod, out var currentGetter, out var disposeAsyncMethod))
                continue;

            var elementType = asyncEnumerableInterface.TypeArguments.Length == 1
                ? asyncEnumerableInterface.TypeArguments[0]
                : currentGetter.ReturnType;

            iteration = ForIterationInfo.ForAsync(
                elementType,
                getAsyncEnumeratorMethod,
                moveNextAsyncMethod,
                currentGetter,
                disposeAsyncMethod,
                BindAsyncFactoryArguments(getAsyncEnumeratorMethod));
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryResolveAsyncEnumeratorMembers(
        TypeSymbol enumeratorType,
        out MethodSymbol moveNextAsyncMethod,
        out MethodSymbol currentGetter,
        out MethodSymbol? disposeAsyncMethod)
    {
        moveNextAsyncMethod = null!;
        currentGetter = null!;
        disposeAsyncMethod = null;

        if (enumeratorType is not NamedTypeSymbol namedEnumerator)
            return false;

        foreach (var method in namedEnumerator.GetMembers("MoveNextAsync").OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (!IsAsyncMoveNextReturnType(method.ReturnType))
                continue;

            if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter))
            {
                moveNextAsyncMethod = method;
                disposeAsyncMethod = TryResolveAsyncDisposeMethod(namedEnumerator);
                return true;
            }
        }

        foreach (var interfaceType in namedEnumerator.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            foreach (var method in interfaceType.GetMembers("MoveNextAsync").OfType<MethodSymbol>())
            {
                if (method.IsStatic || method.Parameters.Length != 0)
                    continue;

                if (!IsAsyncMoveNextReturnType(method.ReturnType))
                    continue;

                if (TryResolveEnumeratorCurrentGetter(interfaceType, out currentGetter))
                {
                    moveNextAsyncMethod = method;
                    disposeAsyncMethod = TryResolveAsyncDisposeMethod(interfaceType) ?? TryResolveAsyncDisposeMethod(namedEnumerator);
                    return true;
                }
            }
        }

        return false;
    }

    private bool IsAsyncMoveNextReturnType(TypeSymbol returnType)
    {
        if (!AwaitablePattern.TryFind(returnType, IsSymbolAccessible, out var awaitable, out _, out _))
            return false;

        return awaitable.GetResultMethod.ReturnType.SpecialType == SpecialType.System_Boolean;
    }

    private ImmutableArray<BoundExpression> BindAsyncFactoryArguments(MethodSymbol method)
    {
        var parameters = method.Parameters;
        if (parameters.IsEmpty)
            return default;

        var arguments = ImmutableArray.CreateBuilder<BoundExpression>(parameters.Length);
        foreach (var parameter in parameters)
        {
            arguments.Add(parameter.HasExplicitDefaultValue
                ? CreateOptionalArgument(parameter)
                : new BoundDefaultValueExpression(parameter.Type));
        }
        return arguments.MoveToImmutable();
    }

    private static bool CanInvokeAsyncEnumeratorFactoryWithoutArguments(MethodSymbol method)
    {
        if (method.Parameters.Length == 0)
            return true;

        return method.Parameters.All(static p => p.IsOptional);
    }

    private MethodSymbol? TryResolveAsyncDisposeMethod(NamedTypeSymbol enumeratorType)
    {
        foreach (var method in new[] { enumeratorType }.Concat(enumeratorType.AllInterfaces).SelectMany(type => type.GetMembers("DisposeAsync")).OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (!IsSymbolAccessible(method))
                continue;

            if (AwaitablePattern.TryFind(method.ReturnType, IsSymbolAccessible, out _, out _, out _))
                return method;
        }

        return null;
    }

    private bool TryClassifyForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (collectionType is NamedTypeSymbol namedType)
        {
            if ((IsGenericIEnumerableType(namedType) ||
                 namedType.SpecialType == SpecialType.System_Collections_IEnumerable) &&
                TryClassifyEnumerableInterface(namedType, out iteration))
            {
                return true;
            }

            if (TryClassifyPatternGetEnumerator(namedType, includeExtensions: false, out iteration))
                return true;

            if (TryClassifyPatternGetEnumerator(namedType, includeExtensions: true, out iteration))
                return true;

            if (TryClassifyEnumerableInterface(namedType, out iteration))
                return true;
        }

        if (collectionType is TypeParameterSymbol typeParameter)
        {
            foreach (var constraintType in typeParameter.ConstraintTypes)
            {
                if (TryClassifyForEnumerator(constraintType, out iteration))
                    return true;
            }
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyPatternGetEnumerator(
        NamedTypeSymbol receiverType,
        bool includeExtensions,
        out ForIterationInfo iteration)
    {
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        ForIterationInfo? fallbackIteration = null;

        IEnumerable<MethodSymbol> candidates = includeExtensions
            ? LookupExtensionMethods("GetEnumerator", receiverType)
            : receiverType
                .GetMembers("GetEnumerator")
                .OfType<MethodSymbol>()
                .Where(static method => !method.IsStatic);

        foreach (var getEnumerator in candidates)
        {
            if (!IsSymbolAccessible(getEnumerator))
                continue;

            if (includeExtensions)
            {
                if (!getEnumerator.IsExtensionMethod || getEnumerator.Parameters.Length != 1)
                    continue;
            }
            else if (getEnumerator.Parameters.Length != 0)
            {
                continue;
            }

            if (!TryResolveEnumeratorMembers(getEnumerator.ReturnType, out var moveNextMethod, out var currentGetter))
                continue;

            var candidateIteration = CreatePatternIteration(getEnumerator, moveNextMethod, currentGetter);
            if (!SymbolEqualityComparer.Default.Equals(candidateIteration.ElementType, objectType))
            {
                iteration = candidateIteration;
                return true;
            }

            fallbackIteration ??= candidateIteration;
        }

        if (fallbackIteration is not null)
        {
            iteration = fallbackIteration;
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyEnumerableInterface(NamedTypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (TryGetGenericEnumerableInterface(collectionType, out var genericEnumerable) &&
            TryResolveInterfaceEnumeratorPattern(genericEnumerable, out iteration))
        {
            return true;
        }

        var nonGenericEnumerable = Compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        if (nonGenericEnumerable is NamedTypeSymbol nonGenericEnumerableInterface &&
            ImplementsInterface(collectionType, nonGenericEnumerableInterface) &&
            TryResolveInterfaceEnumeratorPattern(nonGenericEnumerableInterface, out iteration))
        {
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryResolveInterfaceEnumeratorPattern(
        NamedTypeSymbol enumerableInterface,
        out ForIterationInfo iteration)
    {
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        ForIterationInfo? fallbackIteration = null;

        foreach (var getEnumeratorMethod in enumerableInterface
                     .GetMembers("GetEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic && method.Parameters.Length == 0))
        {
            if (!TryResolveEnumeratorMembers(getEnumeratorMethod.ReturnType, out var moveNextMethod, out var currentGetter))
                continue;

            ForIterationInfo candidateIteration;
            if (IsGenericIEnumerableType(enumerableInterface) &&
                enumerableInterface.TypeArguments.Length == 1 &&
                enumerableInterface.TypeArguments[0].TypeKind != TypeKind.Error &&
                getEnumeratorMethod.ReturnType is NamedTypeSymbol enumeratorInterface)
            {
                candidateIteration = ForIterationInfo.ForGeneric(
                    enumerableInterface,
                    enumeratorInterface,
                    getEnumeratorMethod,
                    moveNextMethod,
                    currentGetter);
            }
            else
            {
                candidateIteration = ForIterationInfo.ForNonGeneric(
                    currentGetter.ReturnType,
                    getEnumeratorMethod,
                    moveNextMethod,
                    currentGetter);
            }

            if (!SymbolEqualityComparer.Default.Equals(candidateIteration.ElementType, objectType))
            {
                iteration = candidateIteration;
                return true;
            }

            fallbackIteration ??= candidateIteration;
        }

        if (fallbackIteration is not null)
        {
            iteration = fallbackIteration;
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private ForIterationInfo CreatePatternIteration(
        MethodSymbol getEnumeratorMethod,
        MethodSymbol moveNextMethod,
        MethodSymbol currentGetter)
    {
        if (currentGetter.ReturnType.SpecialType == SpecialType.System_Object)
        {
            return ForIterationInfo.ForNonGeneric(
                currentGetter.ReturnType,
                getEnumeratorMethod,
                moveNextMethod,
                currentGetter);
        }

        return new ForIterationInfo(
            ForIterationKind.Generic,
            currentGetter.ReturnType,
            GetEnumeratorMethod: getEnumeratorMethod,
            MoveNextMethod: moveNextMethod,
            CurrentGetter: currentGetter);
    }

    private bool TryResolveEnumeratorMembers(
        TypeSymbol enumeratorType,
        out MethodSymbol moveNextMethod,
        out MethodSymbol currentGetter)
    {
        if (enumeratorType is not NamedTypeSymbol namedEnumerator)
        {
            moveNextMethod = null!;
            currentGetter = null!;
            return false;
        }

        foreach (var method in namedEnumerator.GetMembers("MoveNext").OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter))
            {
                moveNextMethod = method;
                return true;
            }
        }

        foreach (var interfaceType in namedEnumerator.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            foreach (var method in interfaceType.GetMembers("MoveNext").OfType<MethodSymbol>())
            {
                if (method.IsStatic || method.Parameters.Length != 0)
                    continue;

                if (method.ReturnType.SpecialType != SpecialType.System_Boolean)
                    continue;

                // Prefer Current from the original enumerator type (e.g. IEnumerator<T> returns T)
                // over the interface that declared MoveNext (e.g. IEnumerator returns object).
                if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter) ||
                    TryResolveEnumeratorCurrentGetter(interfaceType, out currentGetter))
                {
                    moveNextMethod = method;
                    return true;
                }
            }
        }

        moveNextMethod = null!;
        currentGetter = null!;
        return false;
    }

    private static bool TryResolveEnumeratorCurrentGetter(
        NamedTypeSymbol enumeratorType,
        out MethodSymbol currentGetter)
    {
        MethodSymbol? objectGetter = null;

        foreach (var property in enumeratorType.GetMembers("Current").OfType<PropertySymbol>())
        {
            if (property.IsStatic)
                continue;

            if (property.GetMethod is not MethodSymbol getter)
                continue;

            if (getter.IsStatic || getter.Parameters.Length != 0)
                continue;

            if (getter.ReturnType.SpecialType != SpecialType.System_Object)
            {
                currentGetter = getter;
                return true;
            }

            objectGetter ??= getter;
        }

        if (objectGetter is not null)
        {
            currentGetter = objectGetter;
            return true;
        }

        currentGetter = null!;
        return false;
    }

    private bool TryGetGenericEnumerableInterface(NamedTypeSymbol type, out NamedTypeSymbol enumerableInterface)
    {
        if (IsGenericIEnumerableType(type) &&
            type.TypeArguments.Length == 1)
        {
            enumerableInterface = type;
            return true;
        }

        foreach (var interfaceType in type.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            if (IsGenericIEnumerableType(interfaceType) &&
                interfaceType.TypeArguments.Length == 1)
            {
                enumerableInterface = interfaceType;
                return true;
            }
        }

        enumerableInterface = null!;
        return false;
    }

    private bool TryGetGenericAsyncEnumerableInterface(NamedTypeSymbol type, out NamedTypeSymbol enumerableInterface)
    {
        if (IsGenericIAsyncEnumerableType(type) &&
            type.TypeArguments.Length == 1)
        {
            enumerableInterface = type;
            return true;
        }

        foreach (var interfaceType in type.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            if (IsGenericIAsyncEnumerableType(interfaceType) &&
                interfaceType.TypeArguments.Length == 1)
            {
                enumerableInterface = interfaceType;
                return true;
            }
        }

        enumerableInterface = null!;
        return false;
    }

    private static bool ImplementsInterface(NamedTypeSymbol type, NamedTypeSymbol interfaceType)
    {
        if (SymbolEqualityComparer.Default.Equals(type, interfaceType))
            return true;

        foreach (var implementedInterface in type.AllInterfaces)
        {
            if (SymbolEqualityComparer.Default.Equals(implementedInterface, interfaceType))
                return true;
        }

        return false;
    }

    private static bool IsGenericIEnumerableType(NamedTypeSymbol type)
    {
        if (type.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T)
            return true;

        var definition = type.OriginalDefinition as NamedTypeSymbol
            ?? type.ConstructedFrom as NamedTypeSymbol
            ?? type;

        return definition.MetadataName == "IEnumerable`1" &&
               IsInNamespace(definition.ContainingNamespace, "System.Collections.Generic");
    }

    private static bool IsGenericIAsyncEnumerableType(NamedTypeSymbol type) =>
        IteratorAnalysis.Kind(type) == IteratorMethodKind.AsyncEnumerable;

    private static bool IsInNamespace(NamespaceSymbol? namespaceSymbol, string qualifiedNamespace)
    {
        if (namespaceSymbol is null)
            return false;

        var remaining = qualifiedNamespace;

        while (!namespaceSymbol.IsGlobalNamespace)
        {
            var dot = remaining.LastIndexOf('.');
            var segment = dot >= 0 ? remaining[(dot + 1)..] : remaining;

            if (!string.Equals(namespaceSymbol.Name, segment, StringComparison.Ordinal))
                return false;

            if (dot < 0)
                return namespaceSymbol.ContainingNamespace?.IsGlobalNamespace ?? false;

            remaining = remaining[..dot];
            if (namespaceSymbol.ContainingNamespace is not { } containingNamespace)
                return false;

            namespaceSymbol = containingNamespace;
        }

        return false;
    }

    private NamedTypeSymbol GetGenericEnumeratorDefinition()
        => (NamedTypeSymbol)Compilation.GetSpecialType(
            SpecialType.System_Collections_Generic_IEnumerator_T);

    private NamedTypeSymbol GetNonGenericEnumeratorDefinition()
        => (NamedTypeSymbol)Compilation.GetSpecialType(
            SpecialType.System_Collections_IEnumerator);
}
