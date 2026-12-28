using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IncrementServices : MemberAssignmentServices, CompoundOperatorServices
{
    bool DiscardsStatement(ExpressionStatementSyntax statement);
    bool Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda);
    BoundInvocationExpression? Invoke(MethodSymbol method, BoundArgument[] arguments, BoundExpression receiver,
        SyntaxNode syntax, SyntaxNode call);
    LocalSymbol Temporary(string name, TypeSymbol type, SyntaxNode syntax);
    BoundExpression? Unary(SyntaxKind kind, BoundExpression value, ExpressionSyntax syntax);
    TypeSymbol Int32Type { get; }
}

internal readonly struct IncrementBinding(IncrementServices host, DiagnosticBag diagnostics,
    ExpressionSyntax syntax, SyntaxToken token, bool postfix)
{
    internal bool IsDiscarded()
    {
        var operation = syntax.Parent;
        while (operation?.Parent is ParenthesizedExpressionSyntax or CheckedExpressionSyntax)
            operation = operation.Parent;
        if (operation?.Parent is not ExpressionStatementSyntax statement)
            return false;
        if (statement.Parent is BlockSyntax block)
            return block.Statements.Count > 0 && block.Statements[^1] != statement;
        return host.DiscardsStatement(statement);
    }

    internal BoundExpression Prefix(BoundInvocationExpression invocation)
    {
        var statements = new List<BoundStatement>(4);
        var target = Stable(statements, invocation.Receiver!);
        var type = TargetType(target.Type!);
        var value = Capture(statements, "increment", type, host.ConvertResult(target, type, syntax));
        statements.Add(new BoundExpressionStatement(new BoundInvocationExpression(invocation.Method, [], value)));
        if (!type.IsReferenceType)
            statements.Add(new BoundExpressionStatement(Store(target, value)));
        statements.Add(new BoundExpressionStatement(value));
        return new BoundBlockExpression(statements, type);
    }

    private BoundExpression Stable(List<BoundStatement> statements, BoundExpression storage)
    {
        switch (storage)
        {
            case BoundFieldAccess field:
                return new BoundFieldAccess(StableReceiver(statements, field.Receiver), field.Field);
            case BoundMemberAccessExpression { Member: FieldSymbol field } member:
                return new BoundFieldAccess(StableReceiver(statements, member.Receiver), field);
            case BoundArrayAccessExpression array:
                var receiver = Capture(statements, "increment", array.Receiver.Type!, array.Receiver);
                var indices = new List<BoundExpression>(1);
                foreach (var index in array.Indices)
                    indices.Add(Capture(statements, "increment", index.Type!, index));
                return new BoundArrayAccessExpression(receiver, indices, array.ElementType);
            default:
                return storage;
        }
    }

    private BoundExpression? StableReceiver(List<BoundStatement> statements, BoundExpression? receiver) =>
        receiver is null ? null : receiver.Type!.IsValueType ? Stable(statements, receiver)
            : Capture(statements, "increment", receiver.Type, receiver);

    internal BoundExpression Bind(BoundExpression operand)
    {
        switch (operand)
        {
            case BoundLocalAccess { Local.IsMutable: false } or BoundParameterAccess { Parameter.IsMutable: false }:
                diagnostics.ReportThisValueIsNotMutable(syntax.GetLocation());
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
            case BoundLocalAccess or BoundParameterAccess or BoundArrayAccessExpression:
                return Update(operand);
            case BoundDereferenceExpression { Reference: BoundIndexerAccessExpression address } read:
                return ElementAccessBinding.IsReadOnlyReference(address.Indexer) ? Invalid() : Update(address, read.ElementType);
            case BoundIndexerAccessExpression indexer:
                return Property(indexer, indexer.Indexer, indexer.Receiver);
            case BoundMemberAccessExpression { Member: FieldSymbol field } member:
                return Field(new BoundFieldAccess(member.Receiver, field));
            case BoundFieldAccess field:
                return Field(field);
            case BoundMemberAccessExpression { Member: PropertySymbol property } member:
                return Property(member, property, member.Receiver);
            case BoundPropertyAccess property:
                return Property(property, property.Property, null);
            default:
                return Invalid();
        }
    }

    private BoundExpression Invalid()
    {
        diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(token.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
    }

    private BoundExpression Field(BoundFieldAccess access)
    {
        var field = access.Field;
        if (field.IsConst)
        {
            diagnostics.ReportThisValueIsNotMutable(syntax.GetLocation());
            return new BoundErrorExpression(field.Type, null, BoundExpressionReason.NotFound);
        }
        if (!host.CanWrite(field, access.Receiver, syntax))
            return new BoundErrorExpression(field.Type, field, BoundExpressionReason.NotFound);
        return Update(access);
    }

    private BoundExpression Property(BoundExpression access, PropertySymbol property, BoundExpression? receiver)
    {
        var backing = host.FieldOnly(property);
        if (backing is null && !host.HasSetter(property, receiver))
        {
            backing = host.WritableBacking(property, access);
            if (backing is null)
            {
                diagnostics.ReportPropertyOrIndexerCannotBeAssignedIsReadOnly(property.Name, syntax.GetLocation());
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
            }
        }
        if (backing is not null)
            return Field(new BoundFieldAccess(receiver, backing));
        if (!host.CanRead(property, syntax))
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.Inaccessible);
        return Update(access);
    }

    internal static TypeSymbol TargetType(TypeSymbol type) =>
        type is RefTypeSymbol reference ? reference.ElementType : type;

    private BoundExpression Update(BoundExpression storage, TypeSymbol? referenceElement = null)
    {
        var type = referenceElement ?? TargetType(storage.Type ?? host.ErrorType);
        if (type.TypeKind == TypeKind.Error)
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
        if (host.Checked(syntax) && type is NullableTypeSymbol or PointerTypeSymbol)
        {
            diagnostics.ReportCheckedExpressionOperationNotSupported("increment or decrement", syntax.GetLocation());
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
        }

        // A computed reference must supply the same address for the read and the write.
        var statements = new List<BoundStatement>(referenceElement is null ? 4 : 5);
        var input = storage;
        if (referenceElement is not null)
        {
            storage = Capture(statements, "reference", storage.Type!, storage);
            input = new BoundDereferenceExpression(storage, type);
        }
        var initial = host.ConvertResult(input, type, syntax);
        if (initial is BoundErrorExpression)
            return initial;
        var before = Capture(statements, "inc", type, initial);
        var result = host.Unary(token.Kind, before, syntax) ?? Step(before, type);
        if (result is BoundErrorExpression)
            return result;

        var converted = result is BoundBinaryExpression { Operator.MethodSymbol: null } &&
            type.SpecialType is SpecialType.System_SByte or SpecialType.System_Byte or
                SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Char
            ? new BoundConversionExpression(result, type, host.Classify(result.Type!, type), isChecked: host.Checked(syntax))
            : host.ConvertResult(result, type, syntax);
        if (converted is BoundErrorExpression)
            return converted;

        var after = Capture(statements, "incrementResult", type, converted);
        if (storage.Symbol is PropertySymbol or FieldSymbol)
            host.CheckImportedRange(storage.Symbol, type, after, syntax);
        var store = referenceElement is null ? Store(storage, after)
            : host.Factory.CreateByRefAssignmentExpression(storage, type, after);
        statements.Add(new BoundExpressionStatement(store));
        statements.Add(new BoundExpressionStatement(postfix ? before : after));
        return host.Factory.CreateBlockExpression(statements);
    }

    private BoundLocalAccess Capture(List<BoundStatement> statements, string name, TypeSymbol type, BoundExpression value)
    {
        var local = host.Temporary(name, type, syntax);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        return new BoundLocalAccess(local);
    }

    private BoundExpression Step(BoundExpression value, TypeSymbol type)
    {
        var intType = host.Int32Type;
        var one = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, intType);
        var step = type.SpecialType is SpecialType.System_SByte or SpecialType.System_Byte or
            SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_Char
            ? new BoundConversionExpression(one, type, host.Classify(intType, type))
            : host.Prepare(one, type, syntax);
        var binary = token.Kind == SyntaxKind.PlusPlusToken ? SyntaxKind.PlusToken : SyntaxKind.MinusToken;
        return step is BoundErrorExpression ? step : host.Binary(binary, value, step, syntax);
    }

    private BoundExpression Store(BoundExpression storage, BoundExpression value)
    {
        var factory = host.Factory;
        return storage switch
        {
            BoundLocalAccess local when local.Type is RefTypeSymbol reference =>
                factory.CreateByRefAssignmentExpression(local, reference.ElementType, value),
            BoundLocalAccess local => factory.CreateLocalAssignmentExpression(local.Local, local, value),
            BoundParameterAccess parameter when parameter.Parameter.RefKind is RefKind.Ref or RefKind.Out =>
                factory.CreateByRefAssignmentExpression(parameter, parameter.Parameter.GetByRefElementType(), value),
            BoundParameterAccess parameter => factory.CreateParameterAssignmentExpression(parameter.Parameter, parameter, value),
            BoundArrayAccessExpression array => factory.CreateArrayAssignmentExpression(array, value),
            BoundIndexerAccessExpression indexer => factory.CreateIndexerAssignmentExpression(indexer, value),
            BoundFieldAccess field => factory.CreateFieldAssignmentExpression(field.Receiver, field.Field, value),
            BoundMemberAccessExpression { Member: PropertySymbol property } member =>
                factory.CreatePropertyAssignmentExpression(member.Receiver, property, value),
            BoundPropertyAccess property => factory.CreatePropertyAssignmentExpression(null, property.Property, value),
            _ => Invalid()
        };
    }
}
