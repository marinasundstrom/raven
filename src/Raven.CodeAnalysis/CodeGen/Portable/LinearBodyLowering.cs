using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// One lowering session per method. Recursive calls share the same frame, locals,
// instruction stream and failure location without allocating callbacks.
internal partial struct LinearBodyLowering
{
    private readonly MethodSymbol source;
    private readonly SemanticModel model;
    private readonly SyntaxNode bodySyntax;
    private readonly Func<BoundInvocationExpression, bool> permitsConsoleWrite;
    private readonly EmissionCapabilities? capabilities;
    private readonly BoundFunctionExpression? functionBody;
    private readonly LinearBodyFrame frame;
    private readonly LinearBodyTypes bodyTypes;
    private readonly LinearBodyMembers memberAccess;
    private readonly LinearBodyBuilder instructions;
    private readonly LinearBodyLocals locals;
    private readonly LinearPatternReceiver patternReceiver;
    private readonly LinearPatternBindings patternBindings;
    private readonly LinearPatternComparisons comparisons;
    private LinearBodyFailure? rejected;

    internal LinearBodyLowering(MethodSymbol source, SemanticModel model, SyntaxNode bodySyntax,
        Func<BoundInvocationExpression, bool> permitsConsoleWrite, EmissionCapabilities? capabilities,
        BoundFunctionExpression? functionBody, bool forceFunctionInstance)
    {
        this.source = source;
        this.model = model;
        this.bodySyntax = bodySyntax;
        this.permitsConsoleWrite = permitsConsoleWrite;
        this.capabilities = capabilities;
        this.functionBody = functionBody;
        frame = new(source, functionBody, forceFunctionInstance);
        bodyTypes = new(model.Compilation, capabilities);
        memberAccess = new(source, bodyTypes);
        instructions = new(capabilities);
        locals = new();
        patternReceiver = new(bodyTypes, locals, instructions);
        patternBindings = new(bodyTypes, locals, instructions);
        comparisons = new(bodyTypes, locals, instructions);
    }

    internal bool TryBuild(BoundBlockStatement? preparedBody, out LinearMethodBody? lowered, out LinearBodyFailure? failure)
    {
        // Arrow clauses expose their bound statement block in the original view, as
        // consumed by the general generator. Reuse compiler lowering for conversions
        // and Unit expression statements instead of synthesizing backend returns. Extension
        // accessor blocks also need lowering with their callable owner (including
        // method-level generic parameters), rather than the container binding scope.
        var declarationConstructor = LinearBodyInitialization.IsDeclarationConstructor(source, bodySyntax);
        var body = preparedBody ?? (functionBody is not null ? LinearBodyFrame.FunctionBlock(functionBody) : declarationConstructor
            ? new BoundBlockStatement([]) : model.Compilation.TryGetSynthesizedMethodBody(source, BoundTreeView.Lowered, out var synthesized) && synthesized is not null
            ? synthesized : bodySyntax is ArrowExpressionClauseSyntax
            ? model.GetBoundNode(bodySyntax, BoundTreeView.Original) is BoundBlockStatement arrowBody
                ? Lowerer.LowerBlock(source, arrowBody) : null
            : source.AssociatedSymbol is PropertySymbol { IsExtensionProperty: true } &&
                model.GetBoundNode(bodySyntax, BoundTreeView.Original) is BoundBlockStatement extensionBody
                ? Lowerer.LowerBlock(source, extensionBody)
            : model.GetBoundNode(bodySyntax, BoundTreeView.Lowered) as BoundBlockStatement);
        BoundBlockStatement? beforeBaseInitialization = null;
        if (body is not null && source.MethodKind == MethodKind.Constructor)
        {
            var initialization = LinearBodyInitialization.Create(source, bodySyntax,
                model.Compilation.GetSpecialType(SpecialType.System_Unit), capabilities?.RequiresBaseBeforeFieldStores == true);
            if (initialization.BeforeBase is { } before)
                beforeBaseInitialization = Lowerer.LowerBlock(source, before);
            if (initialization.AfterBase is { } after)
                body = new BoundBlockStatement([Lowerer.LowerBlock(source, after), body]);
        }
        if (body is not null && (capabilities?.AllowsArrays == true || capabilities?.AllowsRangeEnumeration == true))
            body = Lowerer.LowerPortableLoops(source, body, capabilities!.AllowsArrays, capabilities.AllowsRangeEnumeration);
        if (beforeBaseInitialization is not null && (capabilities?.AllowsArrays == true || capabilities?.AllowsRangeEnumeration == true))
            beforeBaseInitialization = Lowerer.LowerPortableLoops(source, beforeBaseInitialization, capabilities!.AllowsArrays, capabilities.AllowsRangeEnumeration);
        var success = body is not null
            ? (beforeBaseInitialization is null || LowerStatements(beforeBaseInitialization)) && LowerBaseInitializer() && LowerBody(body)
            : Reject("lowered block body unavailable", bodySyntax);
        if (success)
            return instructions.TryBuild(locals, out lowered, out failure);
        lowered = null;
        failure = rejected;
        return false;
    }

    private bool ReturnsValue(MethodSymbol method) => bodyTypes.ReturnsValue(method);

    private bool TryType(TypeSymbol type, bool result, out EmissionType value) => bodyTypes.TryType(type, result, out value);

    private bool TrySignature(MethodSymbol method, [NotNullWhen(true)] out CallableSignature? signature)
        => bodyTypes.TrySignature(method, out signature);

    private bool LowerBaseInitializer()
    {
        if (!LinearConstructorCall.TryResolve(source, capabilities, out var call, out var detail))
            return Reject(detail, bodySyntax);
        if (call.Target is not { } target)
            return true;
        if (call.ZeroesStorage)
        {
            // The implicit value constructor has no callable runtime method.
            var unitType = model.Compilation.GetSpecialType(SpecialType.System_Unit);
            foreach (var assignment in LinearBodyInitialization.ZeroFields(source, unitType))
                if (!LowerStatements(assignment)) return false;
            return true;
        }

        Add(LinearInstructionKind.Receiver, bodySyntax);
        var parameters = target.Parameters;
        for (var i = 0; i < call.Arguments.Length; i++)
            if (!LowerValue(call.Arguments[i], parameters[i].Type)) return false;
        Add(call.IsSelf ? LinearInstructionKind.DirectInstanceCall : LinearInstructionKind.BaseConstructorCall,
            bodySyntax, method: target);
        return true;
    }

    private bool Reject(string detail, SyntaxNode syntax)
    {
        rejected = new(detail, syntax);
        return false;
    }

    private void Add(LinearInstructionKind kind, SyntaxNode syntax, int integer = 0, MethodSymbol? method = null, string? text = null)
        => instructions.Emit(kind, syntax, integer, method, text);

    private SyntaxNode Syntax(BoundNode node) => model.GetSyntax(node) ?? bodySyntax;

    private bool LowerBody(BoundBlockStatement body)
    {
        if (!TrySignature(source, out var signature)) return Reject("only supported value signatures and unconstrained generics (Unit only as result)", bodySyntax);
        if (functionBody is not null) signature = signature with { IsInstance = false };
        if (capabilities is not null && !capabilities.Allows(signature))
            return Reject("target does not support callable signature types", bodySyntax);
        if (!body.LocalsToDispose.IsEmpty) return Reject("scope disposal", Syntax(body));
        if (!LowerStatements(body)) return false;
        if (!ReturnsValue(source) && instructions.LastKind is not (LinearInstructionKind.Return or LinearInstructionKind.CompilerFailure))
            Add(LinearInstructionKind.Return, Syntax(body));
        return true;
    }
}
