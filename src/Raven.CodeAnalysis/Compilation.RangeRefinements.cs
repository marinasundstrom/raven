using System.Globalization;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public sealed record Int32RangeRefinement(long Minimum, long Maximum);

public partial class Compilation
{
    private const string LowerField = "__RavenInt32RefinementMinimum";
    private const string UpperField = "__RavenInt32RefinementMaximum";

    internal static readonly DiagnosticDescriptor RefinedFieldReference = DiagnosticDescriptor.Create(
        "RAVX103", "Refined field reference", "", "", "Cannot expose a writable reference to refined field '{0}'.",
        "compiler", DiagnosticSeverity.Error);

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

    internal static bool TryReadInteger(ExpressionSyntax? expression, out long value)
    {
        value = 0;
        return expression is LiteralExpressionSyntax or PrefixOperatorExpressionSyntax &&
            long.TryParse(expression.ToString().TrimEnd('L', 'l'), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out value);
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
        var storage = node.UnderlyingKeyword.Text;
        // The experimental native writer supports Int32 literal fields. Preserve both
        // halves of Int64 proof bounds without changing the validator's storage ABI.
        string BoundFields(string name, long value) => storage == "long"
            ? $"const {name}: int = {unchecked((int)value)}\n    const {name}High: int = {(int)(value >> 32)}"
            : $"const {name}: int = {value}";
        var source = $$"""
            {{module}}
            import System.*
            {{access}} struct {{name}} {
                {{BoundFields(LowerField, bounds.Minimum)}}
                {{BoundFields(UpperField, bounds.Maximum)}}
                private val stored: {{storage}}
                private init(input: {{storage}}) { self.stored = input }
                static func Validate(input: {{storage}}) -> bool => input >= {{bounds.Minimum}} && input <= {{bounds.Maximum}}
                public static func implicit(input: {{storage}}) -> {{name}} {
                    if !Validate(input) {
                        Panic("Invalid range refinement")
                    }
                    return {{name}}(input)
                }
                public static func {{(name.StartsWith("__InlineRange_", StringComparison.Ordinal) ? "implicit" : "explicit")}}(input: {{name}}) -> {{storage}} => input.stored
            }
            """;
        return SyntaxTree.ParseText(source, path: $"{tree.FilePath}.{node.Span.Start}.range.g.rvn");
    }

    // Prototype encoding: bounds travel with the parameter's value type in native field metadata.
    public static Int32RangeRefinement? GetInt32RangeRefinement(TypeSymbol? type)
    {
        if (type is not NamedTypeSymbol { TypeKind: TypeKind.Struct } named) return null;
        static long? Bound(NamedTypeSymbol owner, string name)
        {
            int? Word(string field) => owner.GetMembers(field).OfType<FieldSymbol>()
                .FirstOrDefault(f => f.IsConst)?.GetConstantValue() as int?;
            if (Word(name) is not int lower) return null;
            return Word(name + "High") is int upper ? ((long)upper << 32) | (uint)lower : lower;
        }
        return Bound(named, LowerField) is long low && Bound(named, UpperField) is long high && low <= high
            ? new(low, high) : null;
    }
}
