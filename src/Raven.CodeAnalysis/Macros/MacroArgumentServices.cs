using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

// Compiler-owned semantic operations for an authored macro argument.
internal interface MacroArgumentServices
{
    MacroArgumentServices ForExpression(ExpressionSyntax expression) => this;
    (TypeSymbol? Type, ImmutableArray<Diagnostic> Diagnostics) BindArgument(ExpressionSyntax expression)
        => (GetArgumentType(expression), []);
    TypeSymbol GetSpecialType(SpecialType specialType);
    TypeSymbol? GetArgumentType(ExpressionSyntax expression);
    TypeSymbol? ResolveConstraint(Type runtimeType);
    Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination);
}
