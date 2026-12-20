using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearTypeTests(LinearBodyTypes types, LinearBodyBuilder builder)
{
    internal bool SafeCast<T>(ref T emitter, BoundAsExpression cast, LinearPatternReceiver receiver,
        SyntaxNode syntax, bool boundary) where T : LinearOperandEmitter
    {
        if (types.Capabilities?.Allows(LinearInstructionKind.ReferenceConvert) != true ||
            cast.Expression.Type is not { } input || cast.Type is not { } result || !receiver.CanTest(input, result))
        {
            return emitter.RejectOperand("lowered expression " + cast.GetType().Name, syntax);
        }
        // Keep the original value across the test. Null and failed tests yield the nullable default.
        if (!emitter.OperandValue(cast.Expression, null, boundary))
        {
            return false;
        }
        var accepted = builder.DefineLabel();
        var complete = builder.DefineLabel();
        builder.Emit(LinearInstructionKind.Duplicate, syntax);
        builder.Add(new LinearInstruction(LinearInstructionKind.TypeTest, syntax, Type: result.GetNonNullableType()));
        builder.Emit(LinearInstructionKind.BranchTrue, syntax, accepted);
        builder.Emit(LinearInstructionKind.Pop, syntax);
        builder.Add(new LinearInstruction(LinearInstructionKind.DefaultValue, syntax, Type: result));
        builder.Emit(LinearInstructionKind.Branch, syntax, complete);
        builder.Emit(LinearInstructionKind.Label, syntax, accepted);
        builder.Add(new LinearInstruction(LinearInstructionKind.ReferenceConvert, syntax, Type: result));
        builder.Emit(LinearInstructionKind.Label, syntax, complete);
        return true;
    }

    internal bool Pattern<T>(ref T emitter, BoundIsPatternExpression test, LinearPatternReceiver receiver,
        SyntaxNode syntax, bool boundary) where T : LinearBranchEmitter, LinearOperandEmitter
    {
        if (test.Pattern is BoundDeclarationPattern { Designator: BoundDiscardDesignator } declaration &&
            test.Expression.Type is { } input && receiver.CanTest(input, declaration.DeclaredType))
        {
            if (!emitter.BranchValue(test.Expression, boundary))
            {
                return false;
            }
            builder.Add(new LinearInstruction(LinearInstructionKind.TypeTest, syntax, Type: declaration.DeclaredType));
            return true;
        }
        if (types.Capabilities?.AllowsCasePatterns != true)
        {
            return emitter.RejectOperand("lowered expression " + test.GetType().Name, syntax);
        }
        var failed = builder.DefineLabel();
        var complete = builder.DefineLabel();
        if (!emitter.BranchPattern(test, failed, syntax, boundary))
        {
            return false;
        }
        builder.Emit(LinearInstructionKind.Boolean, syntax, 1);
        builder.Emit(LinearInstructionKind.Branch, syntax, complete);
        builder.Emit(LinearInstructionKind.Label, syntax, failed);
        builder.Emit(LinearInstructionKind.Boolean, syntax, 0);
        builder.Emit(LinearInstructionKind.Label, syntax, complete);
        return true;
    }

    internal bool RuntimeType<T>(ref T emitter, BoundTypeOfExpression expression, Compilation compilation,
        SyntaxNode syntax) where T : LinearOperandEmitter
    {
        if (expression.SystemType.SpecialType == SpecialType.System_Int32 ||
            types.Capabilities is not { } target || !target.Allows(LinearInstructionKind.LoadTypeToken) ||
            compilation.ResolveRuntimeTypeOfContract() is not { } binding)
        {
            return emitter.RejectOperand("lowered expression " + expression.GetType().Name, syntax);
        }
        var resolver = binding.Resolver;
        var getter = binding.CurrentGetter;
        var operand = expression.OperandType;
        if (resolver.IsVirtual || resolver.IsOverride || operand is NamedTypeSymbol { IsUnboundGenericType: true } ||
            !types.TryType(operand, false, out var token) || !target.Allows(token) ||
            !types.TrySignature(getter, out var currentSignature) || !target.Allows(currentSignature) ||
            !types.TrySignature(resolver, out var resolverSignature) || !target.Allows(resolverSignature))
        {
            return emitter.RejectOperand("unsupported runtime typeof contract or operand", syntax);
        }
        builder.Emit(LinearInstructionKind.Call, syntax, method: getter);
        builder.Add(new LinearInstruction(LinearInstructionKind.LoadTypeToken, syntax, Type: operand));
        builder.Emit(LinearBodyMembers.InstanceCallKind(resolver), syntax, method: resolver);
        return true;
    }
}
