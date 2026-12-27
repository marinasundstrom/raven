using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.SymbolStore;
using System.IO;
using System.Linq;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class SequencePointEmission(MethodBodyGenerator host)
{
    private static readonly ConditionalWeakTable<ModuleBuilder, Dictionary<string, ISymbolDocumentWriter>> s_documentsByModule = new();
    private readonly List<SequencePointRange> _points = [];
    private SyntaxTree? _lastTree;
    private ISymbolDocumentWriter? _lastDocument;
    private bool _emittedMethodEntrySequencePoint;
    private static readonly Guid CSharpLanguageId = new("3f5162f8-07c6-11d3-9053-00c04fa302a1");
    private static readonly Guid DocumentTypeId = new("5a869d0b-6611-11d3-bd2a-0000f80849bd");
    private static readonly Guid DocumentVendorId = new("994b45c4-e6e9-11d2-903f-00c04fa302a1");
    private static readonly Guid Sha256AlgorithmId = new("8829d00f-11b8-4213-878b-770e8597ac16");
    private const int HiddenSequencePointLine = 0xFEEFEE;

    private ISymbolDocumentWriter GetOrAddDocument(SyntaxTree syntaxTree)
    {
        if (ReferenceEquals(syntaxTree, _lastTree) && _lastDocument is { } cached)
            return cached;

        var document = GetDocument(syntaxTree);
        _lastTree = syntaxTree;
        _lastDocument = document;
        return document;
    }

    private ISymbolDocumentWriter GetDocument(SyntaxTree syntaxTree)
    {
        var key = GetDocumentKey(syntaxTree);
        var moduleBuilder = host.MethodGenerator.TypeGenerator.CodeGen.ModuleBuilder;
        var documentMap = s_documentsByModule.GetValue(
            moduleBuilder,
            static _ => new Dictionary<string, ISymbolDocumentWriter>(StringComparer.OrdinalIgnoreCase));

        lock (documentMap)
        {
            if (documentMap.TryGetValue(key, out var cachedDocument))
                return cachedDocument;

            var document = moduleBuilder.DefineDocument(syntaxTree.FilePath, CSharpLanguageId, DocumentVendorId, DocumentTypeId);

            var checksum = syntaxTree.GetText().GetChecksum();
            if (!checksum.IsDefaultOrEmpty)
                document.SetCheckSum(Sha256AlgorithmId, checksum.ToArray());

            documentMap[key] = document;
            return document;
        }
    }

    private static string GetDocumentKey(SyntaxTree syntaxTree)
    {
        var filePath = syntaxTree.FilePath;
        if (!string.IsNullOrWhiteSpace(filePath))
            return Path.GetFullPath(filePath);

        // Fallback for synthetic trees without a stable file path.
        return $"<tree:{RuntimeHelpers.GetHashCode(syntaxTree)}>";
    }

    internal void Emit(SyntaxNode syntax)
    {
        if (syntax is BlockStatementSyntax or BlockSyntax)
            return;

        syntax = ResolveMacroSequencePointSyntax(syntax);
        syntax = MethodBodyGenerator.NormalizeSequencePointSyntaxForEmission(syntax);
        if (syntax is BlockStatementSyntax or BlockSyntax)
            return;
        if (ShouldSuppressStateMachineContainerSequencePoint(syntax))
            return;

        if (MacroSyntaxOrigin.TryGetSourceSpan(syntax, host.Compilation, out var origin, out var span))
        {
            EmitVisible(syntax, origin, origin.GetLocation(span));
            return;
        }

        if (MacroSyntaxOrigin.IsHidden(syntax))
        {
            if (MacroSyntaxOrigin.TryGetFirstAuthoredSourceSpan(syntax, host.Compilation, out var source, out var authoredSpan))
                EmitVisible(syntax, source, source.GetLocation(authoredSpan));
            return;
        }

        if (syntax.SyntaxTree is not { } tree)
            return;

        var location = syntax switch
        {
            MatchExpressionSyntax expression => expression.MatchKeyword.GetLocation(),
            PostfixMatchExpressionSyntax postfix => postfix.MatchKeyword.GetLocation(),
            MatchStatementSyntax statement => statement.MatchKeyword.GetLocation(),
            _ => syntax.GetLocation()
        };
        EmitVisible(syntax, tree, location);
    }

    private void EmitVisible(SyntaxNode syntax, SyntaxTree sourceTree, Location location)
    {
        if (location.SourceSpan.Length == 0 || !location.IsInSource)
            return;

        var lineSpan = location.GetLineSpan();
        var point = SequencePointRange.Create(lineSpan, sourceTree);
        var index = point.FindInsertionIndex(_points);
        if (index < 0)
            return;

        var document = GetOrAddDocument(sourceTree);
        var (_, startLine, startColumn, endLine, endColumn) = point;
        if (string.Equals(Environment.GetEnvironmentVariable("RAVEN_SEQ_LOG"), "1", StringComparison.Ordinal))
        {
            var spanLines = lineSpan.EndLinePosition.Line - lineSpan.StartLinePosition.Line;
            if (spanLines >= 8)
            {
                Console.Error.WriteLine(
                    $"[SEQ-WIDE] method={host.MethodSymbol.Name} syntax={syntax.GetType().Name} span={startLine}:{startColumn}-{endLine}:{endColumn} file={sourceTree.FilePath}");
            }
        }

        // Every visible sequence point needs a stable IL offset. In Release,
        // adjacent points can otherwise collapse onto the same offset and
        // produce a portable PDB that symbol rewriters cannot round-trip.
        host.ILGenerator.Emit(OpCodes.Nop);
        try
        {
            host.ILGenerator.MarkSequencePoint(document, startLine, startColumn, endLine, endColumn);
        }
        catch (ArgumentOutOfRangeException ex) when (ex.ParamName == "endColumn")
        {
            throw new InvalidOperationException(
                $"Invalid sequence point for {syntax.GetType().Name} in {sourceTree.FilePath}: {startLine}:{startColumn}-{endLine}:{endColumn} (text length: {sourceTree.GetText().Length})",
                ex);
        }
        _points.Insert(index, point);
    }

    private SyntaxNode ResolveMacroSequencePointSyntax(SyntaxNode syntax)
    {
        if (syntax is not FreestandingMacroExpressionSyntax || syntax.SyntaxTree is null)
            return syntax;

        var semanticModel = host.Compilation.GetSemanticModel(syntax.SyntaxTree);
        return semanticModel.TryGetMacroReplacementSyntax(syntax, out var replacement) &&
            MacroSyntaxOrigin.ContainsAuthoredOrigin(replacement)
            ? replacement
            : syntax;
    }

    private bool ShouldSuppressStateMachineContainerSequencePoint(SyntaxNode syntax)
    {
        if (host.MethodSymbol.ContainingType is not SynthesizedAsyncStateMachineTypeSymbol &&
            host.MethodSymbol.ContainingType is not SynthesizedIteratorTypeSymbol)
        {
            return false;
        }

        if (syntax is not ExpressionStatementSyntax and not InvocationExpressionSyntax)
            return false;

        return syntax.DescendantNodes()
            .OfType<FunctionExpressionSyntax>()
            .Any(lambda => lambda.Body is not null || lambda.ExpressionBody is not null);
    }

    internal void EmitEntry()
    {
        if (_emittedMethodEntrySequencePoint || GetEntryTree() is not { } tree)
            return;

        _emittedMethodEntrySequencePoint = true;
        var document = GetOrAddDocument(tree);
        host.EmitDebugNop();
        host.ILGenerator.MarkSequencePoint(document, HiddenSequencePointLine, 0, HiddenSequencePointLine, 0);
    }

    private SyntaxTree? GetEntryTree()
    {
        // Hidden entries need only the document, never a body position.
        var method = host.MethodSymbol;
        if (method.DeclaringSyntaxReferences.FirstOrDefault() is { } reference)
            return reference.SyntaxTree;

        var comparer = SymbolEqualityComparer.Default;
        return method.ContainingType switch
        {
            SynthesizedAsyncStateMachineTypeSymbol machine when comparer.Equals(method, machine.MoveNextMethod)
                => machine.AsyncMethod.DeclaringSyntaxReferences.FirstOrDefault()?.SyntaxTree,
            SynthesizedIteratorTypeSymbol iterator when comparer.Equals(method, iterator.MoveNextMethod) ||
                comparer.Equals(method, iterator.AsyncMoveNextMethod)
                => iterator.IteratorMethod.DeclaringSyntaxReferences.FirstOrDefault()?.SyntaxTree,
            _ => null
        };
    }
}

internal readonly record struct SequencePointRange(string FilePath, int StartLine, int StartColumn, int EndLine, int EndColumn)
{
    // Accepted ranges are disjoint and sorted by document and position. Touching endpoints are legal.
    internal int FindInsertionIndex(List<SequencePointRange> points)
    {
        var low = 0;
        var high = points.Count;
        while (low < high)
        {
            var mid = low + (high - low) / 2;
            var other = points[mid];
            var path = string.CompareOrdinal(FilePath, other.FilePath);
            if (path < 0 || (path == 0 && Before(EndLine, EndColumn, other.StartLine, other.StartColumn)))
                high = mid;
            else if (path > 0 || Before(other.EndLine, other.EndColumn, StartLine, StartColumn))
                low = mid + 1;
            else
                return -1;
        }
        return low;
    }

    private static bool Before(int endLine, int endColumn, int startLine, int startColumn)
        => endLine < startLine || (endLine == startLine && endColumn <= startColumn);

    internal static SequencePointRange Create(FileLinePositionSpan span, SyntaxTree tree)
    {
        var text = tree.GetText();
        var count = Math.Max(1, text.GetLineCount());
        var startLine = Math.Clamp(span.StartLinePosition.Line + 1, 1, count);
        var endLine = Math.Clamp(span.EndLinePosition.Line + 1, startLine, count);
        var startLength = text.GetLineLength(startLine - 1);
        var endLength = endLine == startLine ? startLength : text.GetLineLength(endLine - 1);
        var startColumn = Math.Clamp(span.StartLinePosition.Character + 1, 1, startLength + 1);
        var endColumn = Math.Clamp(span.EndLinePosition.Character + 1, 1, endLength + 1);
        if (endLine == startLine && endColumn <= startColumn)
        {
            startColumn = Math.Min(startColumn, Math.Max(1, endLength));
            endColumn = startColumn + 1;
        }

        return new(tree.FilePath ?? string.Empty, startLine, startColumn, endLine, endColumn);
    }
}
