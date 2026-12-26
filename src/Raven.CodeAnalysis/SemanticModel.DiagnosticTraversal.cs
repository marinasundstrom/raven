using System;
using System.Collections.Generic;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private void TraverseDiagnosticBody(SyntaxNode body, Binder bodyBinder, bool requireCompleteDeclarations,
        CancellationToken cancellationToken)
    {
        Traverse(body, bodyBinder);

        void Traverse(SyntaxNode node, Binder currentBinder)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (node is TypeSyntax)
                return;

            BindDeclarationAttributes(node, currentBinder);
            if (node is BaseTypeDeclarationSyntax or DelegateDeclarationSyntax &&
                currentBinder is TypeDeclarationBinder typeDeclarationBinder)
                typeDeclarationBinder.EnsureTypeParameterConstraintTypesResolved(typeDeclarationBinder.ContainingSymbol.TypeParameters);

            if (node is TypeDeclarationSyntax typeDeclaration)
                ValidatePrimaryConstructorParameters(typeDeclaration, currentBinder);

            if (node is GlobalStatementSyntax { Statement: FunctionStatementSyntax globalFunction } &&
                TryBindDiagnosticFunction(globalFunction, currentBinder, bindAttributes: true))
                return;

            if (node is FunctionStatementSyntax function &&
                TryBindDiagnosticFunction(function, currentBinder, bindAttributes: false))
                return;

            if (node is MacroDeclarationSyntax macro)
            {
                var macroBinder = currentBinder as MacroBinder
                    ?? GetBinderForDiagnostics(macro, currentBinder) as MacroBinder;
                if (macroBinder is not null)
                    BindMacroBody(macro, macroBinder);

                return;
            }

            if (TryTraverseTypeMemberDeclaration(node, currentBinder))
                return;

            if (node is AccessorListSyntax)
            {
                foreach (var child in node.ChildNodes())
                {
                    cancellationToken.ThrowIfCancellationRequested();

                    var childBinder = GetBinderForDiagnostics(child, currentBinder);
                    Traverse(child, childBinder);
                }

                return;
            }

            if (node is ArrowExpressionClauseSyntax && currentBinder is MethodBodyBinder)
            {
                currentBinder.GetOrBind(node);
                return;
            }

            if (node is ExpressionSyntax or StatementSyntax)
            {
                currentBinder.GetOrBind(node);
                BindStatementAttributeSyntaxes(node, currentBinder);
                return;
            }

            var children = node is UnionDeclarationSyntax { AttributeLists.Count: > 0 } union
                ? GetUnionDiagnosticChildren(union)
                : node.ChildNodes();
            foreach (var child in children)
            {
                cancellationToken.ThrowIfCancellationRequested();

                // Union member registration already diagnosed these declarations and
                // deliberately created no type symbol for a child binder to use.
                if (node is UnionDeclarationSyntax && child is BaseTypeDeclarationSyntax or DelegateDeclarationSyntax)
                    continue;

                var childBinder = GetBinderForDiagnostics(child, currentBinder);

                if (child is AttributeSyntax attributeSyntax)
                {
                    if (attributeSyntax.IsMacroAttribute())
                    {
                        _ = GetMacroExpansion(attributeSyntax);
                        continue;
                    }

                    // Attribute names/arguments have attribute-specific binding rules.
                    // Binding descendant expressions directly can produce bogus name lookup
                    // diagnostics (e.g. [Obsolete] resolving as an identifier expression).
                    _ = GetAttributeBinder(childBinder).BindAttribute(attributeSyntax);
                    continue;
                }

                if (child is GlobalStatementSyntax global)
                {
                    if (global.Statement is FunctionStatementSyntax topLevel &&
                        TryBindDiagnosticFunction(topLevel, childBinder, bindAttributes: true))
                        continue;

                    // Bind the contained statement so locals are registered.
                    childBinder.GetOrBind(global.Statement);
                    BindStatementAttributeSyntaxes(global, childBinder);
                    continue;
                }

                if (child is FunctionStatementSyntax localFunction &&
                    TryBindDiagnosticFunction(localFunction, childBinder, bindAttributes: true))
                    continue;

                if (TryTraverseTypeMemberDeclaration(child, childBinder))
                    continue;

                // Accessor lists are expressions, but their accessors need individual binders.
                if (child is AccessorListSyntax)
                {
                    Traverse(child, childBinder);
                    continue;
                }

                if (child is TypeSyntax)
                    continue;

                if (child is ExpressionSyntax || child is StatementSyntax)
                {
                    childBinder.GetOrBind(child);
                    BindStatementAttributeSyntaxes(child, childBinder);
                    continue;
                }

                Traverse(child, childBinder);
            }

            if (node is TypeDeclarationSyntax && currentBinder is ClassDeclarationBinder classBinder)
                classBinder.ValidateImplicitBaseConstructors();
        }

        bool TryBindDiagnosticFunction(FunctionStatementSyntax function, Binder parent, bool bindAttributes)
        {
            var binder = parent as FunctionBinder ?? GetBinderForDiagnostics(function, parent) as FunctionBinder;
            if (binder is null)
                return false;

            if (bindAttributes)
                BindDeclarationAttributes(function, binder);

            ValidateRegularParameters(function.ParameterList.Parameters, binder.Diagnostics);

            var methodSymbol = binder.GetMethodSymbol();
            var methodBinder = binder.GetMethodBodyBinder();
            methodBinder.EnsureTypeParameterConstraintTypesResolved(methodSymbol.TypeParameters);
            // A reused method symbol can outlive the binder that resolved its signature.
            // Revalidate annotations on the current diagnostic path, as for parameters.
            if (function.ReturnType is { } returnType)
                _ = methodBinder.BindTypeSyntaxAndReport(returnType.Type, additionalDiagnostics: binder.Diagnostics);

            foreach (var parameter in function.ParameterList.Parameters)
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (ParameterSyntaxUtilities.GetDeclaredTypeSyntax(parameter) is not { } typeSyntax)
                    continue;

                var boundTypeSyntax = ParameterSyntaxUtilities.GetRefKind(parameter).IsByRef &&
                    typeSyntax is ByRefTypeSyntax byRefType
                        ? byRefType.ElementType
                        : typeSyntax;
                var parameterType = methodBinder.BindTypeSyntaxAndReport(boundTypeSyntax);
                _ = methodBinder.EnsureTypeValidForStorageLocation(parameterType, boundTypeSyntax.GetLocation());
            }

            var completeBody = requireCompleteDeclarations ||
                function.Parent is GlobalStatementSyntax global && Compilation.IsTopLevelFunctionMember(global);
            if (function.Body is { } block)
            {
                Traverse(block, SelectDiagnosticBinder(block, methodBinder, completeBody));
            }
            else if (function.ExpressionBody is { } expression)
            {
                var expressionBinder = SelectDiagnosticBinder(expression, methodBinder, completeBody);
                Traverse(expression, expressionBinder);
                ReportStructUnionDefaultExpressionBodyReturn(methodSymbol, expression, expressionBinder);
            }

            return true;
        }

        void BindMacroBody(
            MacroDeclarationSyntax macro,
            MacroBinder macroBinder)
        {
            _ = macroBinder.GetMacroSymbol();

            if (macro.Body is { } body)
            {
                Traverse(body, GetBinderForDiagnostics(body, macroBinder));
                return;
            }

            if (macro.ExpressionBody is { } expressionBody)
                Traverse(expressionBody, GetBinderForDiagnostics(expressionBody, macroBinder));
        }

        void ReportStructUnionDefaultExpressionBodyReturn(
            MethodSymbol method,
            ArrowExpressionClauseSyntax expressionBody,
            Binder expressionBinder)
        {
            if (expressionBody.Expression is not DefaultExpressionSyntax defaultExpression)
                return;

            var returnType = method.IsAsync &&
                AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, method.ReturnType) is { } asyncReturnType
                    ? asyncReturnType
                    : method.ReturnType;

            if (returnType.TryGetUnion() is not { TypeKind: TypeKind.Struct })
                return;

            var unionType = returnType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            expressionBinder.Diagnostics.ReportStructUnionReturnMayBeDefault(unionType, defaultExpression.GetLocation());
        }

        bool TryTraverseTypeMemberDeclaration(SyntaxNode node, Binder currentBinder)
        {
            if (currentBinder is not TypeMemberBinder and not TypeDeclarationBinder)
                return false;

            if (node is MemberDeclarationSyntax originalMember &&
                TryGetMacroReplacementSyntax(originalMember, out var replacementNode) &&
                replacementNode is MemberDeclarationSyntax replacementMember)
            {
                node = replacementMember;
            }

            switch (node)
            {
                case MethodDeclarationSyntax method:
                    BindMemberAttributes(method, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } methodMemberBinder)
                    {
                        var methodBinder = methodMemberBinder.BindMethodDeclaration(method);
                        CacheBinderForNode(method, methodBinder);
                        if (methodBinder.ContainingSymbol is MethodSymbol methodSymbol)
                            RegisterMethodSymbol(method, methodSymbol);
                        BindDeclarationAttributes(method, methodBinder);
                        TraverseMethodLikeBody(method, methodBinder);
                    }

                    return true;

                case OperatorDeclarationSyntax operatorDeclaration:
                    BindMemberAttributes(operatorDeclaration, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } operatorMemberBinder)
                    {
                        var methodBinder = operatorMemberBinder.BindOperatorDeclaration(operatorDeclaration);
                        CacheBinderForNode(operatorDeclaration, methodBinder);
                        TraverseMethodLikeBody(operatorDeclaration, methodBinder);
                    }

                    return true;

                case ConversionOperatorDeclarationSyntax conversion:
                    BindMemberAttributes(conversion, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } conversionMemberBinder)
                    {
                        var methodBinder = conversionMemberBinder.BindConversionOperatorDeclaration(conversion);
                        CacheBinderForNode(conversion, methodBinder);
                        TraverseMethodLikeBody(conversion, methodBinder);
                    }

                    return true;

                case ConstructorDeclarationSyntax constructor:
                    BindMemberAttributes(constructor, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } constructorMemberBinder)
                    {
                        var methodBinder = constructorMemberBinder.BindConstructorDeclaration(constructor);
                        CacheBinderForNode(constructor, methodBinder);
                        TraverseMethodLikeBody(constructor, methodBinder);
                    }

                    return true;

                case ParameterlessConstructorDeclarationSyntax init:
                    BindMemberAttributes(init, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } initMemberBinder)
                    {
                        var methodBinder = initMemberBinder.BindInitDeclaration(init);
                        CacheBinderForNode(init, methodBinder);
                        TraverseParameterlessConstructorBody(init, methodBinder);
                    }

                    return true;

                case InitializerBlockDeclarationSyntax initializer:
                    BindMemberAttributes(initializer, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } initializerMemberBinder)
                    {
                        var methodBinder = initializerMemberBinder.BindInitBlockDeclaration(initializer);
                        CacheBinderForNode(initializer, methodBinder);
                        TraverseInitializerBlockBody(initializer, methodBinder);
                    }

                    return true;

                case FinallyDeclarationSyntax finalizer:
                    BindMemberAttributes(finalizer, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } finalizerMemberBinder)
                    {
                        var methodBinder = finalizerMemberBinder.BindFinallyDeclaration(finalizer);
                        CacheBinderForNode(finalizer, methodBinder);
                        TraverseFinalizerBody(finalizer, methodBinder);
                    }

                    return true;

                case FieldDeclarationSyntax field:
                    BindMemberAttributes(field, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } fieldMemberBinder)
                    {
                        fieldMemberBinder.BindFieldDeclaration(field);
                        CacheBinderForNode(field, fieldMemberBinder);
                    }

                    return true;

                case ConstDeclarationSyntax constant:
                    BindMemberAttributes(constant, currentBinder);
                    if (GetDeclarationMemberBinder(currentBinder) is { } constMemberBinder)
                    {
                        constMemberBinder.BindConstDeclaration(constant);
                        CacheBinderForNode(constant, constMemberBinder);
                    }

                    return true;

                case PropertyDeclarationSyntax property:
                    BindMemberAttributes(property, currentBinder);
                    var propertyBinder = GetDeclarationMemberBinder(currentBinder)
                        ?? GetBinderForDiagnostics(property, currentBinder);
                    if (propertyBinder is TypeMemberBinder propertyMemberBinder)
                    {
                        var accessorBinders = propertyMemberBinder.BindPropertyDeclaration(property);
                        CacheBinderForNode(property, propertyMemberBinder);
                        foreach (var (accessor, accessorBinder) in accessorBinders)
                            CacheBinderForNode(accessor, accessorBinder);
                    }

                    TraversePropertyBody(property, propertyBinder);
                    return true;

                case IndexerDeclarationSyntax indexer:
                    BindMemberAttributes(indexer, currentBinder);
                    var indexerBinder = GetDeclarationMemberBinder(currentBinder)
                        ?? GetBinderForDiagnostics(indexer, currentBinder);
                    if (indexerBinder is TypeMemberBinder indexerMemberBinder)
                    {
                        ValidateRegularParameters(indexer.ParameterList.Parameters, indexerMemberBinder.Diagnostics);
                        var accessorBinders = indexerMemberBinder.BindIndexerDeclaration(indexer);
                        CacheBinderForNode(indexer, indexerMemberBinder);
                        foreach (var (accessor, accessorBinder) in accessorBinders)
                            CacheBinderForNode(accessor, accessorBinder);
                    }

                    TraversePropertyBody(indexer, indexerBinder);
                    return true;

                case EventDeclarationSyntax eventDeclaration:
                    BindMemberAttributes(eventDeclaration, currentBinder);
                    if (eventDeclaration.AccessorList is { } eventAccessors)
                        Traverse(eventAccessors, GetBinderForDiagnostics(eventAccessors, currentBinder));
                    return true;

                default:
                    return false;
            }
        }

        TypeMemberBinder? GetDeclarationMemberBinder(Binder currentBinder)
            => currentBinder switch
            {
                MethodBinder { ParentBinder: TypeMemberBinder parentMemberBinder } => parentMemberBinder,
                TypeMemberBinder typeMemberBinder => typeMemberBinder,
                TypeDeclarationBinder { ContainingSymbol: NamedTypeSymbol containingType } => new TypeMemberBinder(currentBinder, containingType),
                _ => null
            };

        void TraverseMethodLikeBody(BaseMethodDeclarationSyntax method, MethodBinder methodBinder)
        {
            if (method.Body is { } body)
            {
                Traverse(body, GetBinderForDiagnostics(body, methodBinder));
                return;
            }

            if (method.ExpressionBody is { } expressionBody)
                Traverse(expressionBody, GetBinderForDiagnostics(expressionBody, methodBinder));
        }

        void TraverseParameterlessConstructorBody(ParameterlessConstructorDeclarationSyntax init, MethodBinder methodBinder)
        {
            if (init.Body is { } body)
            {
                Traverse(body, GetBinderForDiagnostics(body, methodBinder));
                return;
            }

            if (init.ExpressionBody is { } expressionBody)
                Traverse(expressionBody, GetBinderForDiagnostics(expressionBody, methodBinder));
        }

        void TraverseInitializerBlockBody(InitializerBlockDeclarationSyntax initializer, MethodBinder methodBinder)
            => Traverse(initializer.Body, GetBinderForDiagnostics(initializer.Body, methodBinder));

        void TraverseFinalizerBody(FinallyDeclarationSyntax finalizer, MethodBinder methodBinder)
            => Traverse(finalizer.Body, GetBinderForDiagnostics(finalizer.Body, methodBinder));

        void ValidatePrimaryConstructorParameters(TypeDeclarationSyntax typeDeclaration, Binder currentBinder)
        {
            if (typeDeclaration.ParameterList is not { } parameterList)
                return;

            foreach (var parameter in parameterList.Parameters)
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (parameter.TypeAnnotation is null)
                {
                    currentBinder.Diagnostics.ReportParameterTypeAnnotationRequired(
                        parameter.Identifier.ValueText,
                        parameter.Identifier.GetLocation());
                }
            }
        }

        void ValidateRegularParameters(IEnumerable<ParameterSyntax> parameters, DiagnosticBag diagnostics)
        {
            foreach (var parameter in parameters)
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (ParameterSyntaxUtilities.GetDeclaredTypeSyntax(parameter) is null)
                {
                    diagnostics.ReportParameterTypeAnnotationRequired(
                        parameter.Identifier.ValueText,
                        parameter.Identifier.GetLocation());
                }

                if (parameter.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                {
                    diagnostics.ReportParameterBindingKeywordNotAllowed(
                        parameter.BindingKeyword.Text,
                        parameter.Identifier.ValueText,
                        parameter.BindingKeyword.GetLocation());
                }

                if (parameter.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword &&
                    parameter.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken)
                {
                    diagnostics.ReportVarParamsMarkersAreMutuallyExclusive(
                        parameter.Identifier.ValueText,
                        parameter.GetLocation());
                }
            }
        }

        void TraversePropertyBody(BasePropertyDeclarationSyntax property, Binder currentBinder)
        {
            if (property.AccessorList is { } accessorList)
                Traverse(accessorList, GetBinderForDiagnostics(accessorList, currentBinder));

            var expressionBody = property switch
            {
                PropertyDeclarationSyntax propertyDeclaration => propertyDeclaration.ExpressionBody,
                IndexerDeclarationSyntax indexerDeclaration => indexerDeclaration.ExpressionBody,
                _ => null
            };

            if (expressionBody is not null)
                Traverse(expressionBody, GetBinderForDiagnostics(expressionBody, currentBinder));
        }

        void BindMemberAttributes(MemberDeclarationSyntax member, Binder currentBinder)
        {
            foreach (var attributeList in member.AttributeLists)
            {
                cancellationToken.ThrowIfCancellationRequested();

                var attributeListBinder = GetBinderForDiagnostics(attributeList, currentBinder);
                foreach (var attribute in attributeList.Attributes)
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    Traverse(attribute, GetBinderForDiagnostics(attribute, attributeListBinder));
                }
            }
        }

        void BindDeclarationAttributes(SyntaxNode declaration, Binder currentBinder)
            => BindDeclarationAttributeDiagnostics(declaration, currentBinder, requireCompleteDeclarations, cancellationToken, null);

        Binder GetBinderForDiagnostics(SyntaxNode node, Binder parentBinder)
            => SelectDiagnosticBinder(node, parentBinder, requireCompleteDeclarations);
    }
}
