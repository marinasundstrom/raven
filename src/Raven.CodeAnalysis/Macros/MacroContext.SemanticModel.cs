using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal sealed class SemanticModelMacroServices(Compilation compilation, SemanticModel semanticModel)
    : MacroArgumentServices, MacroFragmentServices
{
    public Compilation Compilation { get; } = compilation;
    public SemanticModel SemanticModel { get; } = semanticModel;
    public MacroArgumentServices ArgumentServices => this;

    internal static SemanticModelMacroServices Create(Compilation compilation, SemanticModel semanticModel,
        FreestandingMacroInvocation invocation)
    {
        ArgumentNullException.ThrowIfNull(invocation.Syntax, "invocationSyntax");
        ArgumentNullException.ThrowIfNull(compilation);
        ArgumentNullException.ThrowIfNull(semanticModel);
        return new SemanticModelMacroServices(compilation, semanticModel);
    }

    public MacroArgumentServices ForExpression(ExpressionSyntax expression)
    {
        if (expression.Parent?.Parent is not MacroClauseSyntax || Compilation.IsMethodHeaderCompilation)
            return this;
        var headers = Compilation.GetMethodHeaderCompilation();
        return new SemanticModelMacroServices(headers, headers.GetSemanticModel(SemanticModel.SyntaxTree));
    }

    public (TypeSymbol? Type, ImmutableArray<Diagnostic> Diagnostics) BindArgument(ExpressionSyntax expression)
        => SemanticModel.BindMacroArgument(expression);

    public TypeSymbol GetSpecialType(SpecialType specialType) => SemanticModel.Compilation.GetSpecialType(specialType);
    public TypeSymbol? GetArgumentType(ExpressionSyntax expression) => SemanticModel.GetMacroArgumentType(expression);
    public TypeSymbol? ResolveConstraint(Type runtimeType) => MacroExpressionTypeFacts.ResolveConstraint(SemanticModel.Compilation, runtimeType);
    public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination) => SemanticModel.Compilation.ClassifyConversion(source, destination);

    public TypeSymbol ErrorType => Compilation.ErrorTypeSymbol;
    public TypeSymbol CharacterType => ((SequenceTypeServices)Compilation).CharacterType;
    public NamedTypeSymbol? GetSequenceDefinition(bool asynchronous)
        => ((SequenceTypeServices)Compilation).GetSequenceDefinition(asynchronous);
    public TypeSymbol? GetExpressionType(SyntaxNode invocation, ExpressionSyntax expression)
        => SemanticModel.GetMacroFragmentExpressionType(invocation, expression);
    public TypeInfo GetTypeInfo(SyntaxNode invocation, ExpressionSyntax expression)
        => SemanticModel.GetMacroFragmentTypeInfo(invocation, expression);
    public SymbolInfo GetSymbolInfo(SyntaxNode invocation, ExpressionSyntax expression)
        => SemanticModel.GetMacroFragmentSymbolInfo(invocation, expression);
}
