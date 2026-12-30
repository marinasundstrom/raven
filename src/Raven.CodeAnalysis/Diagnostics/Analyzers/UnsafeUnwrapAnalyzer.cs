using System.Collections.Immutable;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnsafeUnwrapAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9037";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Unsafe Optional or Result extraction",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Extraction with '{0}' can fail when {1} is {2}. Handle {3} explicitly.",
        category: "ErrorHandling",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override ImmutableArray<DiagnosticDescriptor> SupportedDiagnostics => [Descriptor];

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterOperationAction(AnalyzeInvocation, OperationKind.Invocation);
        context.RegisterSyntaxNodeAction(AnalyzeCarrierUnwrap, SyntaxKind.SuppressNullableWarningExpression);
    }

    private static void AnalyzeCarrierUnwrap(SyntaxNodeAnalysisContext context)
    {
        var expression = (PostfixOperatorExpressionSyntax)context.Node;
        if (context.SemanticModel.GetTypeInfo(expression.Expression).Type is not NamedTypeSymbol receiver || receiver.IsNullable)
            return;

        var kind = GetReceiverKind(receiver);
        if (kind == ReceiverKind.None || context.SemanticModel.GetOperation(expression)?.Kind != OperationKind.BlockExpression)
            return;

        context.ReportDiagnostic(CreateDiagnostic(expression.OperatorToken.GetLocation(), "!", receiver, kind));
    }

    private static void AnalyzeInvocation(OperationAnalysisContext context)
    {
        if (context.Operation is not InvocationOperation invocation)
            return;

        var method = invocation.TargetMethod;
        var name = method.Name;
        if (name is not ("Expect" or "Unwrap" or "UnwrapError" or "UnwrapOrThrow") ||
            GetReceiver(method) is not NamedTypeSymbol receiver)
            return;

        var kind = GetReceiverKind(receiver);
        if (kind == ReceiverKind.None)
            return;

        var location = invocation.Syntax switch
        {
            InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax access } => access.Name.GetLocation(),
            InvocationExpressionSyntax call => call.Expression.GetLocation(),
            var syntax => syntax.GetLocation(),
        };
        context.ReportDiagnostic(CreateDiagnostic(location, name, receiver, kind));
    }

    private static TypeSymbol? GetReceiver(MethodSymbol method)
    {
        if (!method.IsStatic)
            return method.ContainingType;
        if (!method.IsExtensionMethod)
            return null;

        var parameters = method.Parameters;
        return parameters.Length == 0 ? null : parameters[0].Type;
    }

    private static ReceiverKind GetReceiverKind(NamedTypeSymbol receiver)
    {
        var definition = receiver.OriginalDefinition as NamedTypeSymbol ?? receiver;
        var kind = (definition.Name, definition.Arity) switch
        {
            (OptionalFacts.TypeName, 1) => ReceiverKind.Optional,
            ("Result", 2) => ReceiverKind.Result,
            _ => ReceiverKind.None,
        };
        if (kind == ReceiverKind.None || definition.ContainingType is not null ||
            definition.ContainingNamespace?.ToMetadataName() != "System")
            return ReceiverKind.None;

        return kind;
    }

    private static Diagnostic CreateDiagnostic(Location location, string name, NamedTypeSymbol receiver, ReceiverKind kind)
    {
        if (kind == ReceiverKind.Optional)
            return Diagnostic.Create(Descriptor, location, name, kind, OptionalFacts.NoneCaseName, "Some and None");

        var failure = ResultFacts.TryFindFailureCaseType(receiver, out var failureType)
            ? failureType.Name : ResultFacts.FailureCaseName;
        var state = name == "UnwrapError" ? ResultFacts.OkCaseName : failure;
        return Diagnostic.Create(Descriptor, location, name, kind, state, $"{ResultFacts.OkCaseName} and {failure}");
    }

    private enum ReceiverKind
    {
        None,
        Optional,
        Result,
    }
}
