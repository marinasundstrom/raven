using System.Globalization;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public sealed record Int32RangeRefinement(int Minimum, int Maximum);

public partial class Compilation
{
    private const string LowerField = "__RavenInt32RefinementMinimum";
    private const string UpperField = "__RavenInt32RefinementMaximum";

    internal static readonly DiagnosticDescriptor InvalidRefinement = DiagnosticDescriptor.Create(
        "RAVX101", "Unsupported range refinement", "", "",
        "Expected a neoCLR int refinement with inclusive literal bounds containing zero.",
        "compiler", DiagnosticSeverity.Error);

    internal static readonly DiagnosticDescriptor UnprovenRefinement = DiagnosticDescriptor.Create(
        "RAVX102", "Range not established", "", "",
        "Cannot establish that this value is in {0}..={1} for '{2}'.",
        "compiler", DiagnosticSeverity.Error);

    internal static Int32RangeRefinement? ReadRange(PatternSyntax pattern)
    {
        if (pattern is RangePatternSyntax range && range.EqualsToken.Kind == SyntaxKind.EqualsToken &&
            TryReadInteger(range.LowerBound, out var low) && TryReadInteger(range.UpperBound, out var high) && low <= high)
            return new(low, high);
        return null;
    }

    internal static bool TryReadInteger(ExpressionSyntax? expression, out int value)
    {
        value = 0;
        return expression is LiteralExpressionSyntax or PrefixOperatorExpressionSyntax &&
            int.TryParse(expression.ToString(), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out value);
    }

    internal static SyntaxTree? CreateRangeCompanion(SyntaxTree tree, RangeRefinementDeclarationSyntax node, TargetPlatform target)
    {
        if (target != TargetPlatform.NeoCLR || node.AttributeLists.Count != 0 ||
            ReadRange(node.Pattern) is not { Minimum: <= 0, Maximum: >= 0 } bounds)
            return null;

        var scopes = node.Ancestors().OfType<BaseNamespaceDeclarationSyntax>().Reverse().ToArray();
        var module = scopes.Length == 0 ? "" : $"module {string.Join(".", scopes.Select(s => s.Name))}";
        var access = string.Join(" ", node.Modifiers.Select(token => token.Text));
        var name = node.Identifier.Text;
        var source = $$"""
            {{module}}
            import System.*
            {{access}} struct {{name}} {
                const {{LowerField}}: int = {{bounds.Minimum}}
                const {{UpperField}}: int = {{bounds.Maximum}}
                private val stored: int
                private init(input: int) { self.stored = input }
                public static func implicit(input: int) -> {{name}} {
                    if input < {{bounds.Minimum}} || input > {{bounds.Maximum}} {
                        Panic("Invalid range refinement")
                    }
                    return {{name}}(input)
                }
                public static func implicit(input: {{name}}) -> int => input.stored
            }
            """;
        return SyntaxTree.ParseText(source, path: $"{tree.FilePath}.{node.Span.Start}.range.g.rvn");
    }

    // Prototype encoding: bounds travel with the parameter's value type in native field metadata.
    public static Int32RangeRefinement? GetInt32RangeRefinement(TypeSymbol? type)
    {
        if (type is not NamedTypeSymbol { TypeKind: TypeKind.Struct } named) return null;
        static int? Bound(NamedTypeSymbol owner, string name) =>
            owner.GetMembers(name).OfType<FieldSymbol>().FirstOrDefault(f => f.IsConst)?.GetConstantValue() as int?;
        return Bound(named, LowerField) is int low && Bound(named, UpperField) is int high && low <= high
            ? new(low, high) : null;
    }
}
