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
    private readonly LinearPatterns patterns;
    private readonly LinearArrayLowering arrays;
    private readonly LinearReferences references;
    private readonly LinearReceivers receivers;
    private readonly LinearOperandLowering operands;
    private readonly LinearStatementLowering statementLowering;
    private readonly LinearConditionalValues conditionalValues;
    private readonly LinearTypeTests typeTests;
    private readonly LinearConstruction construction;
    private readonly LinearCalls calls;
    private readonly LinearOperators operators;
    private readonly LinearIndexValues indexValues;
    private readonly LinearPatternAssignments patternAssignments;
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
        patterns = new(bodyTypes, memberAccess, locals, instructions);
        typeTests = new(bodyTypes, instructions);
        construction = new(bodyTypes, memberAccess, instructions);
        calls = new(source, bodyTypes, memberAccess, instructions);
        operators = new(bodyTypes, memberAccess, locals, instructions);
        indexValues = new(source, model.Compilation, capabilities);
        conditionalValues = new(bodyTypes, memberAccess, locals, instructions);
        arrays = new(bodyTypes, memberAccess, locals, instructions, model.Compilation);
        references = new(source, frame, bodyTypes, memberAccess, locals, instructions);
        receivers = new(source, frame, bodyTypes, memberAccess, locals, instructions);
        operands = new(bodyTypes, locals, instructions, model.Compilation);
        patternAssignments = new(source, bodyTypes, memberAccess, patterns.Bindings, instructions);
        statementLowering = new(source, bodyTypes, instructions,
            new LinearLocalDeclarations(source, bodyTypes, locals, instructions),
            new LinearAssignments(source, bodyTypes, memberAccess, locals, instructions), patternAssignments);
    }

    internal bool TryBuild(BoundBlockStatement? preparedBody, out LinearMethodBody? lowered, out LinearBodyFailure? failure)
    {
        var preparation = LinearBodyPreparation.Create(new SemanticModelBodySource(model), source, bodySyntax, preparedBody, functionBody, capabilities);
        var success = preparation.Body is { } body
            ? (preparation.BeforeBase is not { } before || LowerStatements(before)) && LowerBaseInitializer() && LowerBody(body)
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
