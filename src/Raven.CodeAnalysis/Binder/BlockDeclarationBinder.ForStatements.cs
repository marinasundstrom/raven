using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract bool IsAwaitExpressionAllowed();
    protected abstract ForIterationInfo ClassifyAwaitForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax);
    protected abstract (BoundExpression Collection, ForIterationInfo Iteration) BindForRangeIteration(
        ForStatementSyntax statement, RangeExpressionSyntax range);
    protected abstract void ReportInvalidIterationTarget(TypeSymbol source, TypeSymbol target, Location location);

    protected BoundForStatement BindForLoop(ForStatementSyntax statement, BlockDeclarationBinder loop)
    {
        var source = statement.Expression;
        var isAsync = statement.AwaitKeyword.Kind == SyntaxKind.AwaitKeyword;
        if (isAsync && !IsAwaitExpressionAllowed())
            _diagnostics.ReportAwaitExpressionRequiresAsyncContext(statement.AwaitKeyword.GetLocation());

        BoundExpression collection;
        ForIterationInfo iteration;
        if (!isAsync && source is RangeExpressionSyntax range)
        {
            (collection, iteration) = loop.BindForRangeIteration(statement, range);
        }
        else
        {
            collection = BindExpression(source);
            iteration = isAsync ? ClassifyAwaitForIteration(collection, source) : ClassifyForIteration(collection, source);
            if (statement.ByKeyword.Kind == SyntaxKind.ByKeyword)
                _diagnostics.ReportRangeForLoopByClauseRequiresRange(statement.ByKeyword.GetLocation());
        }

        CacheBoundNode(source, collection);
        return loop.BindForTarget(statement, iteration, collection);
    }

    private BoundForStatement BindForTarget(ForStatementSyntax statement, ForIterationInfo iteration, BoundExpression collection)
    {
        var element = iteration.ElementType;
        LocalSymbol? local = null;
        BoundIsPatternExpression? filter = null;
        switch (statement.Target)
        {
            case null or DiscardPatternSyntax:
                break;
            case IdentifierNameSyntax name:
                local = BindForLocal(statement, name.Identifier, null, statement, element);
                break;
            case VariablePatternSyntax
            {
                BindingKeyword.Kind: SyntaxKind.None,
                Designation: TypedVariableDesignationSyntax { Designation: SingleVariableDesignationSyntax single } typed
            }:
                local = BindForLocal(statement, single.Identifier, typed.TypeAnnotation, single, element);
                break;
            case PatternSyntax pattern:
                // The element slot belongs to the loop, never to source name lookup.
                local = new SourceLocalSymbol($"<forPattern>{statement.Span.Start}", element, false, _containingSymbol,
                    _containingSymbol.ContainingType as NamedTypeSymbol, _containingSymbol.ContainingNamespace,
                    [statement.GetLocation()], GetDeclaringSyntaxReferences(statement), isImplicitlyDeclared: true);
                if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(statement.BindingKeyword.Kind))
                    CheckPatternBindingKeyword(statement.BindingKeyword, pattern);
                filter = BindPatternTest(statement.BindingKeyword, pattern, new BoundLocalAccess(local));
                break;
            default:
                _diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(statement.Target.GetLocation());
                break;
        }

        var body = BindLoopBody(statement.Body);
        if (filter is not null)
            body = new BoundIfStatement(filter, body);
        return new BoundForStatement(local, iteration, collection, body);
    }

    private SourceLocalSymbol? BindForLocal(ForStatementSyntax statement, SyntaxToken identifier,
        TypeAnnotationClauseSyntax? annotation, SyntaxNode declaration, TypeSymbol element)
    {
        if (statement.BindingKeyword.Kind == SyntaxKind.VarKeyword)
            _diagnostics.ReportForIdentifierBindingKeywordMustBeValOrLet(identifier.ValueText, statement.BindingKeyword.GetLocation());

        var type = BindForIterationTargetType(annotation, element);
        if (string.IsNullOrEmpty(identifier.ValueText) || identifier.Text == "_")
            return null;

        var local = CreateLocalSymbol(declaration, identifier.ValueText, false, type);
        if (declaration is SingleVariableDesignationSyntax single)
            CacheBoundNode(single, new BoundSingleVariableDesignator(local));
        return local;
    }

    private TypeSymbol BindForIterationTargetType(TypeAnnotationClauseSyntax? annotation, TypeSymbol element)
    {
        var normalized = TypeSymbolNormalization.NormalizeForInference(element);
        if (annotation is null)
            return normalized.TypeKind == TypeKind.Error ? ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol : normalized;

        var location = annotation.Type.GetLocation();
        var target = ValidateLocalType(BindTypeSyntaxAndReport(annotation.Type), location);
        var source = normalized.UnwrapLiteralType() ?? normalized;
        if (!target.ContainsErrorType() && !source.ContainsErrorType())
        {
            var conversion = BindingRuntime.ClassifyConversion(source, target, true);
            if (!conversion.Exists || !conversion.IsImplicit)
            {
                ReportInvalidIterationTarget(source, target, location);
                return ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
            }
        }
        return target;
    }
}
