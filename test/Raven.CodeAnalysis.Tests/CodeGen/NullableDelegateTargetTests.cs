using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableDelegateTargetTests
{
    [Theory]
    [InlineData("Changed")]
    [InlineData("self.Changed")]
    public void DeclaringTypeCanReadFieldLikeEvent(string expression)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Source {
                event Changed: System.Action?
                func Current() -> System.Action? => {{expression}}
            }
            """);
        var compilation = Compilation.Create("EventRead", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var type = assembly.GetType("Source", true)!;
        var source = Activator.CreateInstance(type)!;
        var current = type.GetMethod("Current")!;
        Assert.Null(current.Invoke(source, null));
        Action handler = () => { };
        type.GetEvent("Changed")!.AddEventHandler(source, handler);
        Assert.Same(handler, current.Invoke(source, null));
    }

    [Theory]
    [InlineData("event Changed: System.Action? { add { } remove { } }", "func Read() -> System.Action? => Changed", "")]
    [InlineData("event Changed: System.Action?", "", "class Other { func Read(s: Source) -> System.Action? => s.Changed }")]
    public void InaccessibleEventValuesReportDiagnostics(string declaration, string member, string other)
    {
        var tree = SyntaxTree.ParseText($"class Source {{\n{declaration}\n{member}\n}}\n{other}");
        var compilation = Compilation.Create("InvalidEventRead", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0201");
    }

    [Theory]
    [InlineData("System.EventHandler<System.EventArgs>")]
    [InlineData("System.EventHandler<System.EventArgs>?")]
    public void EventSubscriptionUsesDeclaredDelegateType(string type)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Source {
                var Added: object? = null
                var Removed: object? = null
                event Changed: {{type}} {
                    add { Added = value }
                    remove { Removed = value }
                }
            }

            class Listener {
                func Handle(sender: object?, args: System.EventArgs) { }
                func Attach(source: Source) {
                    source.Changed += Handle
                }
                func Detach(source: Source) {
                    source.Changed -= Handle
                }
            }
            """);
        var compilation = Compilation.Create("EventTarget", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var source = Activator.CreateInstance(assembly.GetType("Source", true)!)!;
        var listener = Activator.CreateInstance(assembly.GetType("Listener", true)!)!;
        var added = source.GetType().GetProperty("Added")!;
        listener.GetType().GetMethod("Attach")!.Invoke(listener, [source]);
        var handler = Assert.IsType<EventHandler<EventArgs>>(added.GetValue(source));
        Assert.Same(listener, handler.Target);
        listener.GetType().GetMethod("Detach")!.Invoke(listener, [source]);
        Assert.Equal(handler, source.GetType().GetProperty("Removed")!.GetValue(source));
    }
}
