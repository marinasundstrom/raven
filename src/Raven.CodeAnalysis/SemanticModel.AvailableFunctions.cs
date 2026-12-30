using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryResolveAvailableLocalReferenceFromSyntax(
        IdentifierNameSyntax identifier,
        [NotNullWhen(true)] out LocalSymbol? localSymbol)
    {
        localSymbol = null;

        var name = identifier.Identifier.ValueText;
        if (string.IsNullOrEmpty(name))
            return false;

        var position = identifier.Span.Start;
        foreach (var scope in identifier.Ancestors())
        {
            if (scope is not (BlockSyntax or BlockStatementSyntax or CompilationUnitSyntax))
                continue;

            foreach (var node in DescendantNodesExcludingNestedScopes(scope))
            {
                if (node is not VariableDeclaratorSyntax declarator || declarator.Span.Start >= position ||
                    !string.Equals(declarator.Identifier.ValueText, name, StringComparison.Ordinal))
                {
                    continue;
                }

                if (TryGetAvailableLocalDeclarationSymbol(
                        declarator,
                        out localSymbol,
                        allowErrorType: true,
                        allowInitializerBinding: true,
                        allowBindingFallback: false))
                    return true;
            }
        }

        return false;
    }

    private bool TryResolveAvailableCallableExpression(ExpressionSyntax expression, out Symbol? symbol)
    {
        symbol = null;

        if (expression is IdentifierNameSyntax identifier)
        {
            if (TryLookupVisibleValueSymbol(identifier) is { } visibleSymbol)
            {
                symbol = visibleSymbol;
                return true;
            }

            if (TryLookupAvailableFunctionDeclaration(identifier, identifier.Identifier.ValueText, out var method))
            {
                symbol = method;
                return true;
            }

            if (TryLookupAvailableNamedType(identifier.Identifier.ValueText, 0, out var namedType))
            {
                symbol = namedType;
                return true;
            }
        }
        else if (expression is GenericNameSyntax genericName)
        {
            var typeArguments = ResolveAvailableTypeArguments(genericName.TypeArgumentList);
            if (typeArguments.IsDefault)
                return false;

            if (TryLookupAvailableNamedType(genericName.Identifier.ValueText, typeArguments.Length, out var genericType))
            {
                symbol = genericType.TypeParameters.Length == typeArguments.Length
                    ? genericType.Construct(typeArguments.ToArray()) as NamedTypeSymbol
                    : genericType;
                return symbol is not null;
            }
        }

        return false;
    }

    private bool TryLookupAvailableFunctionDeclaration(
        SyntaxNode contextNode,
        string name,
        out MethodSymbol? method)
    {
        method = TryLookupAvailableFunctionDeclarations(
                contextNode,
                name,
                allowSourceDeclarationBinding: false,
                out var methods)
            ? methods[0]
            : null;
        return method is not null;
    }

    private bool TryLookupAvailableFunctionDeclarations(
        SyntaxNode contextNode,
        string name,
        bool allowSourceDeclarationBinding,
        out ImmutableArray<MethodSymbol> methods)
    {
        methods = ImmutableArray<MethodSymbol>.Empty;
        if (string.IsNullOrEmpty(name))
            return false;

        if (!Compilation.SourceDeclarationsDeclared && allowSourceDeclarationBinding)
            Compilation.EnsureSourceDeclarationsDeclared();

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();
        var seenFunctions = new HashSet<SyntaxNode>();
        var seenMethods = new HashSet<Symbol>(SymbolEqualityComparer.Default);

        void AddMethod(MethodSymbol method, bool allowLexicallyScopedFunction = false)
        {
            if (!allowLexicallyScopedFunction && IsLexicallyScopedFunction(method))
                return;

            if (seenMethods.Add(method))
                builder.Add(method);
        }

        void AddFunction(FunctionStatementSyntax function)
        {
            if (!string.Equals(function.Identifier.ValueText, name, StringComparison.Ordinal) ||
                !seenFunctions.Add(function))
            {
                return;
            }

            if (TryGetNamespaceFunctionSymbol(function, out var method))
                AddMethod(method, allowLexicallyScopedFunction: true);
        }

        void AddGlobalFunctions(SyntaxList<MemberDeclarationSyntax> members)
        {
            foreach (var member in members)
            {
                if (member is GlobalStatementSyntax global && Compilation.IsTopLevelFunctionMember(global) &&
                    global.Statement is FunctionStatementSyntax function)
                    AddFunction(function);
            }
        }

        for (SyntaxNode? current = contextNode; current is not null; current = current.Parent)
        {
            switch (current)
            {
                case BlockStatementSyntax block:
                    foreach (var statement in block.Statements)
                    {
                        if (statement is FunctionStatementSyntax function)
                            AddFunction(function);
                    }
                    break;
                case BlockSyntax block:
                    foreach (var statement in block.Statements)
                    {
                        if (statement is FunctionStatementSyntax function)
                            AddFunction(function);
                    }
                    break;
                case FileScopedNamespaceDeclarationSyntax file:
                    AddGlobalFunctions(file.Members);
                    break;
                case CompilationUnitSyntax unit:
                    AddGlobalFunctions(unit.Members);
                    break;
            }
        }

        var firstBinder = GetBinderForIncrementalSemanticQuery(contextNode);
        if (firstBinder.CurrentNamespace is { } currentNamespace)
        {
            if (!Compilation.SourceDeclarationsDeclared)
            {
                foreach (var function in Compilation.GetNamespaceFunctionDeclarations(currentNamespace, name))
                    AddFunction(function);
            }
            else
            {
                foreach (var member in Compilation.GetNamespaceMembers(
                    currentNamespace, name, Compilation.Options.AllowNamespaceMemberImports))
                {
                    if (member is MethodSymbol method && string.Equals(method.Name, name, StringComparison.Ordinal))
                        AddMethod(method);
                }
            }
        }

        using var suppression = Compilation.SuppressSourceNamespaceLookupDeclarationCompletion();
        for (var binder = firstBinder; binder is not null; binder = binder.ParentBinder)
        {
            if (binder is not ImportBinder imports)
                continue;

            foreach (var symbol in imports.LookupSymbols(name))
            {
                if (symbol is MethodSymbol method && string.Equals(method.Name, name, StringComparison.Ordinal))
                    AddMethod(method);
            }
        }

        methods = builder.ToImmutable();
        return methods.Length > 0;
    }

    private static bool IsLexicallyScopedFunction(MethodSymbol method)
        => method.DeclaringSyntaxReferences.Any(static reference =>
            reference.GetSyntax() is FunctionStatementSyntax function && !IsTopLevelFunctionMember(function));

    private bool TryGetNamespaceFunctionSymbol(
        FunctionStatementSyntax function,
        [NotNullWhen(true)] out MethodSymbol? method)
    {
        method = null;
        var owner = ReferenceEquals(function.SyntaxTree, SyntaxTree)
            ? this
            : Compilation.TryGetSemanticModelForDeclarationBinding(function.SyntaxTree, out var declarationModel)
                ? declarationModel
                : null;

        return owner is not null &&
            (owner.TryGetAvailableNamespaceFunctionSymbol(function, out method) ||
             owner.TryResolveAvailableFunctionStatementSymbol(function, out method));
    }

    private static bool IsTopLevelFunctionMember(FunctionStatementSyntax functionStatement)
        => functionStatement.Parent is GlobalStatementSyntax globalStatement &&
           Compilation.IsTopLevelFunctionMember(globalStatement);
}
