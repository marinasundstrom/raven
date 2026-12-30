using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal static class LocalMacroSyntaxClassifier
{
    private const string DeclarationMarkerName = "LocalMacro";
    private const string DeclarationMarkerAttributeName = "LocalMacroAttribute";
    private const string CompilerPluginMarkerName = "RavenCompilerPlugin";
    private const string CompilerPluginMarkerAttributeName = "RavenCompilerPluginAttribute";
    private static readonly HashSet<string> s_macroInterfaceNames =
    [
        nameof(IMacroDefinition),
        nameof(IMacroExecutor)
    ];

    public static bool IsLocalMacroTree(SyntaxTree syntaxTree)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        return !IsCompilerPluginTree(syntaxTree) && ContainsOnlyLocalMacros(syntaxTree);
    }

    private static bool ContainsOnlyLocalMacros(SyntaxTree syntaxTree)
    {
        var members = syntaxTree.GetRoot().Members;
        return members.Count > 0 &&
            members.All(member =>
                member is MacroDeclarationSyntax ||
                member is TypeDeclarationSyntax declaration &&
                IsLocalMacroDeclaration(declaration));
    }

    public static bool IsCompilerPluginTree(SyntaxTree syntaxTree)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        return syntaxTree.GetRoot().AttributeLists
            .Where(static list => string.Equals(
                list.Target?.Identifier.ValueText,
                "assembly",
                StringComparison.Ordinal))
            .SelectMany(static list => list.Attributes)
            .Any(static attribute => IsMarkerAttribute(
                attribute,
                CompilerPluginMarkerName,
                CompilerPluginMarkerAttributeName));
    }

    // Keep projection identity stable without extending the authored tree's lifetime.
    private sealed class MixedDocument(LocalMacroSyntaxPartition partition)
    {
        public LocalMacroSyntaxPartition Partition { get; } = partition;
    }

    private static readonly ConditionalWeakTable<SyntaxTree, MixedDocument> s_mixedDocuments = new();

    public static LocalMacroSyntaxPartition Partition(SyntaxTree syntaxTree)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        if (s_mixedDocuments.TryGetValue(syntaxTree, out var cached))
            return cached.Partition;

        if (IsCompilerPluginTree(syntaxTree) || ContainsOnlyLocalMacros(syntaxTree))
            return new LocalMacroSyntaxPartition(null, syntaxTree);

        var declarations = GetTopLevelMacroDeclarations(syntaxTree);
        if (declarations.Count == 0)
            return new LocalMacroSyntaxPartition(syntaxTree, null);

        return PartitionMixedDocument(syntaxTree, declarations);
    }

    private static LocalMacroSyntaxPartition PartitionMixedDocument(SyntaxTree tree, IReadOnlyList<MemberDeclarationSyntax> declarations) =>
        s_mixedDocuments.GetValue(tree, source => new MixedDocument(new LocalMacroSyntaxPartition(
            CreateConsumerProjection(source, declarations),
            CreateMacroProjection(source, declarations)))).Partition;

    public static bool IsLocalMacroPosition(SyntaxTree syntaxTree, int position)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        if ((uint)position > (uint)syntaxTree.Length)
            throw new ArgumentOutOfRangeException(nameof(position));

        if (IsCompilerPluginTree(syntaxTree))
        {
            return GetTopLevelMacroDeclarations(syntaxTree)
                .OfType<MacroDeclarationSyntax>()
                .Any(declaration =>
                    position >= declaration.FullSpan.Start &&
                    position < declaration.FullSpan.End);
        }

        return GetTopLevelMacroDeclarations(syntaxTree)
            .Any(declaration =>
                position >= declaration.FullSpan.Start &&
                position < declaration.FullSpan.End);
    }

    private static IEnumerable<TypeDeclarationSyntax> GetTopLevelTypeDeclarations(SyntaxTree syntaxTree)
        => syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<TypeDeclarationSyntax>()
            .Where(static declaration => !declaration.Ancestors().OfType<TypeDeclarationSyntax>().Any());

    private static IReadOnlyList<MemberDeclarationSyntax> GetTopLevelMacroDeclarations(SyntaxTree syntaxTree)
    {
        var declarations = new List<MemberDeclarationSyntax>();
        foreach (var declaration in GetTopLevelTypeDeclarations(syntaxTree)
            .Where(static declaration => declaration.Parent is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax)
            .Where(IsLocalMacroDeclaration))
        {
            declarations.Add(declaration);
        }

        foreach (var declaration in syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MacroDeclarationSyntax>()
            .Where(static declaration =>
                declaration.Parent is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax))
        {
            declarations.Add(declaration);
        }

        if (declarations.Count == 0)
            return declarations;

        var candidates = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MemberDeclarationSyntax>()
            .Where(static declaration => declaration.Parent is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax)
            .OfType<GlobalStatementSyntax>()
            .Where(declaration => !declarations.Contains(declaration))
            .ToArray();
        var selected = declarations.ToHashSet<SyntaxNode>();
        var referencedNames = declarations
            .SelectMany(static declaration => declaration.DescendantTokens())
            .Where(static token => token.Kind == SyntaxKind.IdentifierToken)
            .Select(static token => token.ValueText)
            .ToHashSet(StringComparer.Ordinal);

        var added = true;
        while (added)
        {
            added = false;
            foreach (var candidate in candidates)
            {
                if (selected.Contains(candidate) ||
                    GetDeclarationName(candidate) is not { } name ||
                    !referencedNames.Contains(name))
                {
                    continue;
                }

                declarations.Add(candidate);
                selected.Add(candidate);
                foreach (var identifier in candidate.DescendantTokens()
                    .Where(static token => token.Kind == SyntaxKind.IdentifierToken))
                {
                    referencedNames.Add(identifier.ValueText);
                }
                added = true;
            }
        }

        return declarations;
    }

    private static string? GetDeclarationName(MemberDeclarationSyntax declaration)
        => declaration switch
        {
            GlobalStatementSyntax { Statement: FunctionStatementSyntax function } => function.Identifier.ValueText,
            _ => null
        };

    private static bool HasMarkerAttribute(
        TypeDeclarationSyntax declaration,
        string markerName,
        string markerAttributeName)
        => declaration.AttributeLists
            .SelectMany(static list => list.Attributes)
            .Any(attribute => IsMarkerAttribute(attribute, markerName, markerAttributeName));

    private static bool HasLocalMacroMarker(TypeDeclarationSyntax declaration)
        => HasMarkerAttribute(declaration, DeclarationMarkerName, DeclarationMarkerAttributeName);

    private static bool IsLocalMacroDeclaration(TypeDeclarationSyntax declaration)
        => HasLocalMacroMarker(declaration) ||
            ImplementsMacroInterface(declaration) && HasParameterlessConstructionShape(declaration);

    private static bool HasParameterlessConstructionShape(TypeDeclarationSyntax declaration)
    {
        // Implementing the contract does not make a constructor-injected adapter
        // an activatable provider. Explicit LocalMacro markers still select helpers.
        if (declaration.ParameterList?.Parameters.Count == 0)
            return true;

        var hasInstanceConstructor = declaration.ParameterList is not null;
        foreach (var member in declaration.Members)
        {
            switch (member)
            {
                case ConstructorDeclarationSyntax constructor when
                    !constructor.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword):
                    if (constructor.ParameterList.Parameters.Count == 0)
                        return true;
                    hasInstanceConstructor = true;
                    break;
                case ParameterlessConstructorDeclarationSyntax constructor when
                    !constructor.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword):
                    return true;
            }
        }
        return !hasInstanceConstructor;
    }

    internal static bool IsMethodShapedMacroClass(ClassDeclarationSyntax declaration)
        => ImplementsInterface(declaration, nameof(IMacroDefinition)) &&
            declaration.Members
                .OfType<MethodDeclarationSyntax>()
                .Count(static method => method.Identifier.ValueText == "Expand") == 1;

    private static bool ImplementsMacroInterface(TypeDeclarationSyntax declaration)
    {
        var baseList = declaration switch
        {
            ClassDeclarationSyntax classDeclaration => classDeclaration.BaseList,
            RecordDeclarationSyntax recordDeclaration => recordDeclaration.BaseList,
            StructDeclarationSyntax structDeclaration => structDeclaration.BaseList,
            _ => null
        };
        if (baseList is null)
            return false;

        return baseList.Types.Any(baseType =>
        {
            var identifier = baseType.Type
                .DescendantTokens()
                .LastOrDefault(static token => token.Kind == SyntaxKind.IdentifierToken);
            return s_macroInterfaceNames.Contains(identifier.ValueText);
        });
    }

    private static bool ImplementsInterface(TypeDeclarationSyntax declaration, string interfaceName)
    {
        var baseList = declaration switch
        {
            ClassDeclarationSyntax classDeclaration => classDeclaration.BaseList,
            RecordDeclarationSyntax recordDeclaration => recordDeclaration.BaseList,
            StructDeclarationSyntax structDeclaration => structDeclaration.BaseList,
            _ => null
        };
        return baseList?.Types.Any(baseType =>
        {
            var identifier = baseType.Type
                .DescendantTokens()
                .LastOrDefault(static token => token.Kind == SyntaxKind.IdentifierToken);
            return string.Equals(identifier.ValueText, interfaceName, StringComparison.Ordinal);
        }) == true;
    }

    private static bool IsMarkerAttribute(
        AttributeSyntax attribute,
        string markerName,
        string markerAttributeName)
    {
        if (attribute.IsMacroAttribute())
            return false;

        var identifier = attribute.Name
            .DescendantTokens()
            .LastOrDefault(static token => token.Kind == SyntaxKind.IdentifierToken);
        return string.Equals(identifier.ValueText, markerName, StringComparison.Ordinal) ||
               string.Equals(identifier.ValueText, markerAttributeName, StringComparison.Ordinal);
    }

    internal static SyntaxTree[] RecoverValidTrees(SyntaxTree[] trees, ImmutableArray<Diagnostic> diagnostics)
    {
        var errors = new Dictionary<SyntaxTree, List<TextSpan>>();
        foreach (var diagnostic in diagnostics)
        {
            if (diagnostic.Severity != DiagnosticSeverity.Error)
                continue;

            if (diagnostic.Location.SourceTree is not { } tree)
                return [];

            if (!errors.TryGetValue(tree, out var spans))
            {
                if (!trees.Contains(tree))
                    return [];

                spans = [];
                errors.Add(tree, spans);
            }

            spans.Add(diagnostic.Location.SourceSpan);
        }

        if (errors.Count == 0)
            return [];

        var result = trees.ToArray();
        var hasValidMacro = false;
        for (var i = 0; i < trees.Length; i++)
        {
            var tree = trees[i];
            if (!errors.TryGetValue(tree, out var spans))
            {
                if (!hasValidMacro)
                    hasValidMacro = RecoverableDeclarations(tree).Any();
                continue;
            }

            // Declarations are disjoint and in source order. Consume all errors in each declaration together.
            spans.Sort();
            var next = 0;
            var invalid = new List<MemberDeclarationSyntax>();
            foreach (var declaration in RecoverableDeclarations(tree))
            {
                var span = declaration.FullSpan;
                var first = next;
                while (next < spans.Count && span.Contains(spans[next]))
                    next++;

                if (first == next)
                    hasValidMacro = true;
                else
                    invalid.Add(declaration);
            }

            if (next != spans.Count)
                return [];

            result[i] = CreateConsumerProjection(tree, invalid);
        }

        return hasValidMacro ? result : [];
    }

    private static IEnumerable<MemberDeclarationSyntax> RecoverableDeclarations(SyntaxTree tree)
        => tree.GetRoot().DescendantNodes().OfType<MemberDeclarationSyntax>().Where(static member =>
            (member.Parent is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax) &&
            (member is MacroDeclarationSyntax ||
             member is TypeDeclarationSyntax type && ImplementsMacroInterface(type) &&
             (HasParameterlessConstructionShape(type) || HasLocalMacroMarker(type))));

    private static SyntaxTree CreateConsumerProjection(
        SyntaxTree syntaxTree,
        IReadOnlyList<MemberDeclarationSyntax> declarations)
    {
        var text = syntaxTree.GetText()!.ToString().ToCharArray();
        foreach (var declaration in declarations)
            Mask(text, declaration.FullSpan);

        return ParseProjection(syntaxTree, text);
    }

    private static SyntaxTree CreateMacroProjection(
        SyntaxTree syntaxTree,
        IReadOnlyList<MemberDeclarationSyntax> declarations,
        bool copyRootAttributes = true)
    {
        var source = syntaxTree.GetText()!.ToString();
        var text = source
            .Select(static character => character is '\r' or '\n' ? character : ' ')
            .ToArray();
        var root = syntaxTree.GetRoot();

        foreach (var import in root.Imports)
            Copy(source, text, import.FullSpan);
        foreach (var alias in root.Aliases)
            Copy(source, text, alias.FullSpan);
        if (copyRootAttributes)
        {
            foreach (var attributeList in root.AttributeLists)
                Copy(source, text, attributeList.FullSpan);
        }
        foreach (var declaration in declarations)
        {
            foreach (var namespaceDeclaration in declaration.Ancestors()
                         .OfType<BaseNamespaceDeclarationSyntax>()
                         .Reverse())
            {
                CopyNamespaceEnvelope(source, text, namespaceDeclaration);
            }

            Copy(source, text, declaration.FullSpan);
        }

        return ParseProjection(syntaxTree, text);
    }

    private static void CopyNamespaceEnvelope(
        string source,
        char[] destination,
        BaseNamespaceDeclarationSyntax declaration)
    {
        var firstMemberStart = declaration.Members.Count > 0
            ? declaration.Members[0].FullSpan.Start
            : declaration.FullSpan.End;
        Copy(
            source,
            destination,
            TextSpan.FromBounds(declaration.FullSpan.Start, firstMemberStart));

        if (declaration is NamespaceDeclarationSyntax blockNamespace)
        {
            Copy(
                source,
                destination,
                TextSpan.FromBounds(
                    blockNamespace.CloseBraceToken.FullSpan.Start,
                    blockNamespace.FullSpan.End));
        }
    }

    private static void Mask(char[] text, TextSpan span)
    {
        for (var index = span.Start; index < span.End; index++)
        {
            if (text[index] is not ('\r' or '\n'))
                text[index] = ' ';
        }
    }

    private static void Copy(string source, char[] destination, TextSpan span)
        => source.CopyTo(span.Start, destination, span.Start, span.Length);

    private static SyntaxTree ParseProjection(SyntaxTree sourceTree, char[] text)
        => SyntaxTree.ParseText(
            SourceText.From(new string(text), sourceTree.Encoding),
            sourceTree.Options,
            sourceTree.FilePath);
}

internal readonly record struct LocalMacroSyntaxPartition(
    SyntaxTree? ConsumerTree,
    SyntaxTree? MacroTree);
