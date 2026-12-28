using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal bool ProjectNamedRefinements { get; private set; }

    internal bool IsRefinementStoragePass { get; private set; }

    // The logical pass uses the existing proof checker. The second pass emits
    // ordinary integer signatures and attaches the contract to individual slots.
    public (Compilation Logical, Func<Compilation> Storage) PrepareRangeSignatures()
    {
        var anonymous = new HashSet<(string Module, string Name)>();
        var companions = new List<SyntaxTree>();
        var logical = Rewrite(this, (tree, root, edit) =>
        {
            foreach (var range in root.DescendantNodes().OfType<InlineRangeTypeSyntax>())
            {
                if (range.Underlying.ToString() is not ("int" or "long") ||
                    range.Parent is not (ArrowTypeClauseSyntax or TypeAnnotationClauseSyntax) ||
                    (range.Parent.Parent is not (MethodDeclarationSyntax or ParameterSyntax or PropertyDeclarationSyntax) &&
                     range.Parent.Parent is not VariableDeclaratorSyntax { Parent.Parent: FieldDeclarationSyntax }) ||
                    ReadRange(range.Pattern) is not { Minimum: <= 0, Maximum: >= 0 } bounds)
                    throw new InvalidDataException($"Unsupported experimental range at {range.GetLocation()}");
                var module = string.Join(".", range.Ancestors().OfType<BaseNamespaceDeclarationSyntax>()
                    .Reverse().Select(declaration => declaration.Name));
                var name = $"__InlineRange_{range.Underlying}_{bounds.Minimum:X16}_{bounds.Maximum:X16}";
                if (anonymous.Add((module, name)))
                {
                    var prefix = module.Length == 0 ? "" : $"module {module}\n";
                    companions.Add(SyntaxTree.ParseText($"{prefix}public type {name} = {range.Underlying} is {bounds.Minimum}..={bounds.Maximum}\n",
                        path: $"{tree.FilePath}.{range.Span.Start}.inline.rvn"));
                }
                edit(range.Span.Start, range.Span.Length, name);
            }
        });
        if (companions.Count != 0) logical = logical.AddSyntaxTrees(companions.ToArray());
        logical.ProjectNamedRefinements = true;
        Compilation Storage()
        {
            var result = Rewrite(logical, RewriteSlots);
            result.IsRefinementStoragePass = true;
            return result;
        }
        return (logical, Storage);

        void RewriteSlots(SyntaxTree tree, CompilationUnitSyntax root, Action<int, int, string> edit)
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

            foreach (var local in root.DescendantNodes().OfType<VariableDeclaratorSyntax>())
            {
                if (local.Parent.Parent is FieldDeclarationSyntax || local.TypeAnnotation is not { } annotation ||
                    model.GetTypeInfo(annotation.Type).Type is not { } type || GetInt32RangeRefinement(type) is null)
                    continue;
                edit(annotation.Type.Span.Start, annotation.Type.Span.Length, StorageName(type));
            }

            static string StorageName(TypeSymbol type) =>
                type.GetMembers("Validate").OfType<MethodSymbol>().Single().Parameters[0].Type.SpecialType == SpecialType.System_Int64
                    ? "long" : "int";

            void Slot(TypeSyntax syntax, int position, TypeSymbol type, string target)
            {
                if (GetInt32RangeRefinement(type) is not { } range) return;
                var inline = anonymous.Any(entry => SymbolEqualityComparer.Default.Equals(type,
                    logical.GetTypeByMetadataName(entry.Module.Length == 0 ? entry.Name : $"{entry.Module}.{entry.Name}")));
                edit(syntax.Span.Start, syntax.Span.Length, StorageName(type));
                edit(position, 0, $"[{target}Raven.Experimental.RefinementValidator(typeof({syntax}), {(inline ? "false" : "true")}, \"{range.Minimum}\", \"{range.Maximum}\")] ");
            }
        }
    }

    public static (Int32RangeRefinement Range, TypeSymbol? Declaration)? GetSignatureRange(
        IEnumerable<AttributeData> attributes)
    {
        foreach (var attribute in attributes)
        {
            if (attribute.AttributeClass.ContainingAssembly.Name != "RangeMetadata" ||
                attribute.AttributeClass.ToFullyQualifiedMetadataName() != "Raven.Experimental.RefinementValidatorAttribute")
                continue;
            var arguments = attribute.ConstructorArguments;
            if (arguments.Length == 4 && arguments[0].Value is TypeSymbol declaration &&
                arguments[1].Value is bool named && arguments[2].Value is string lower && arguments[3].Value is string upper &&
                long.TryParse(lower, out var minimum) && long.TryParse(upper, out var maximum))
                return (new(minimum, maximum), named ? declaration : null);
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
