namespace Raven.CodeAnalysis.CodeGen;

internal sealed class BaseGenerator(MethodBodyGenerator methodBodyGenerator) : Generator
{
    public override MethodBodyGenerator MethodBodyGenerator => methodBodyGenerator;
}
