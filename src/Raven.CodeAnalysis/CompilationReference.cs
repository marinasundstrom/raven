namespace Raven.CodeAnalysis;

public sealed class CompilationReference : MetadataReference
{
    public Compilation Compilation { get; }

    internal CompilationReference(Compilation compilation)
    {
        Compilation = compilation;
    }

    public override bool Equals(object? obj)
    {
        return Equals(obj as MetadataReference);
    }

    public override bool Equals(MetadataReference? other)
    {
        return other is CompilationReference cr &&
               Equals(Compilation, cr.Compilation);
    }

    public override int GetHashCode()
    {
        return Compilation?.GetHashCode() ?? 0;
    }
}
