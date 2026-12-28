using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    // The logical pass uses the existing proof checker. The second pass emits
    // ordinary Int32 signatures and attaches the contract to individual slots.
    public (Compilation Logical, Func<Compilation> Storage) PrepareRangeSignatures()
    {
        var anonymous = new HashSet<(string Module, string Name)>();
        var companions = new List<SyntaxTree>();
        var logical = Rewrite(this, (tree, root, edit) =>
        {
            foreach (var range in root.DescendantNodes().OfType<InlineRangeTypeSyntax>())
            {
                if (range.Underlying.ToString() != "int" ||
                    range.Parent is not (ArrowTypeClauseSyntax or TypeAnnotationClauseSyntax) ||
                    (range.Parent.Parent is not (MethodDeclarationSyntax or ParameterSyntax or PropertyDeclarationSyntax) &&
                     range.Parent.Parent is not VariableDeclaratorSyntax { Parent.Parent: FieldDeclarationSyntax }) ||
                    ReadRange(range.Pattern) is not { Minimum: <= 0, Maximum: >= 0 } bounds)
                    throw new InvalidDataException($"Unsupported experimental range at {range.GetLocation()}");
                var module = string.Join(".", range.Ancestors().OfType<BaseNamespaceDeclarationSyntax>()
                    .Reverse().Select(declaration => declaration.Name));
                var name = $"__InlineInt32Range_{(uint)bounds.Minimum:X8}_{(uint)bounds.Maximum:X8}";
                if (anonymous.Add((module, name)))
                {
                    var prefix = module.Length == 0 ? "" : $"module {module}\n";
                    companions.Add(SyntaxTree.ParseText($"{prefix}public type {name} = int is {bounds.Minimum}..={bounds.Maximum}\n",
                        path: $"{tree.FilePath}.{range.Span.Start}.inline.rvn"));
                }
                edit(range.Span.Start, range.Span.Length, name);
            }
        });
        if (companions.Count != 0) logical = logical.AddSyntaxTrees(companions.ToArray());
        return (logical, () => Rewrite(logical, (tree, root, edit) =>
        {
            var model = logical.GetSemanticModel(tree);
            foreach (var method in root.DescendantNodes().OfType<MethodDeclarationSyntax>())
            {
                if (model.GetDeclaredSymbol(method) is not MethodSymbol symbol) continue;
                if (method.ReturnType is { } result)
                    Slot(result.Type, method.Span.Start, symbol.ReturnType, "return: ");
                for (int i = 0; i < method.ParameterList.Parameters.Count; i++)
                {
                    var parameter = method.ParameterList.Parameters[i];
                    if (parameter.TypeAnnotation is { } annotation)
                        Slot(annotation.Type, parameter.Span.Start, symbol.Parameters[i].Type, "");
                }
            }

            foreach (var property in root.DescendantNodes().OfType<PropertyDeclarationSyntax>())
            {
                if (model.GetDeclaredSymbol(property) is PropertySymbol symbol)
                    Slot(property.Type.Type, property.Span.Start, symbol.Type, "");
            }

            foreach (var field in root.DescendantNodes().OfType<FieldDeclarationSyntax>())
            {
                var declarator = field.Declaration.Declarators.Single();
                if (declarator.TypeAnnotation is { } annotation && model.GetTypeInfo(annotation.Type).Type is { } type)
                    Slot(annotation.Type, field.Span.Start, type, "");
            }

            void Slot(TypeSyntax syntax, int position, TypeSymbol type, string target)
            {
                if (GetInt32RangeRefinement(type) is not { } range) return;
                var inline = anonymous.Any(entry => SymbolEqualityComparer.Default.Equals(type,
                    logical.GetTypeByMetadataName(entry.Module.Length == 0 ? entry.Name : $"{entry.Module}.{entry.Name}")));
                var identity = inline ? "" : $", typeof({syntax})";
                edit(syntax.Span.Start, syntax.Span.Length, "int");
                edit(position, 0, $"[{target}Raven.Experimental.Int32Range({range.Minimum}, {range.Maximum}{identity})] ");
            }
        }, companions));
    }

    public static (Int32RangeRefinement Range, TypeSymbol? Declaration)? GetSignatureRange(
        IEnumerable<AttributeData> attributes)
    {
        foreach (var attribute in attributes)
        {
            if (attribute.AttributeClass.ContainingAssembly.Name != "RangeMetadata" ||
                attribute.AttributeClass.ToFullyQualifiedMetadataName() != "Raven.Experimental.Int32RangeAttribute")
                continue;
            var arguments = attribute.ConstructorArguments;
            if (arguments.Length is 2 or 3 && arguments[0].Value is int minimum &&
                arguments[1].Value is int maximum)
                return (new(minimum, maximum), arguments.Length == 3 ? arguments[2].Value as TypeSymbol : null);
        }
        return null;
    }

    private static Compilation Rewrite(Compilation compilation,
        Action<SyntaxTree, CompilationUnitSyntax, Action<int, int, string>> visit, IReadOnlyCollection<SyntaxTree>? omit = null)
    {
        var trees = compilation._syntaxTrees
            .Where(tree => !NominalCallables.IsCompanion(tree) && omit?.Contains(tree) != true).Select(tree =>
        {
            var edits = new List<(int Start, int Length, string Text)>();
            visit(tree, tree.GetRoot(), (s, l, t) => edits.Add((s, l, t)));
            if (edits.Count == 0) return tree;
            var text = new System.Text.StringBuilder(tree.GetText()!.ToString());
            foreach (var edit in edits.OrderByDescending(edit => edit.Start))
                text.Remove(edit.Start, edit.Length).Insert(edit.Start, edit.Text);
            return SyntaxTree.ParseText(text.ToString(), path: tree.FilePath);
        }).ToArray();
        return new(compilation.AssemblyName, trees, compilation._macroSyntaxTrees, compilation._references,
            compilation._macroReferences, compilation.Options, compilation._generatorDiagnostics, compilation.ScriptCompilationInfo);
    }
}
