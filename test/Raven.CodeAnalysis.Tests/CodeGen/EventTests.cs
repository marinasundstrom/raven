using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class EventTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_ConditionalEvent_EvaluatesReceiverOnceAndSkipsHandlerWhenNull()
    {
        var tree = SyntaxTree.ParseText("""
            class Publisher {
                event Changed: System.Action?
                static var Receivers: int = 0
                static var Handlers: int = 0
                static var Hits: int = 0

                static func Receiver(value: Publisher?) -> Publisher? {
                    Receivers += 1
                    return value
                }

                static func Handler(value: System.Action) -> System.Action {
                    Handlers += 1
                    return value
                }

                static func Run() -> int {
                    let source = Publisher()
                    let callback: System.Action = () => {
                        Hits += 1
                    }
                    Receiver(null)?.Changed += Handler(callback)
                    Receiver(source)?.Changed += Handler(callback)
                    source.Changed?.Invoke()
                    Receiver(null)?.Changed -= Handler(callback)
                    Receiver(source)?.Changed -= Handler(callback)
                    source.Changed?.Invoke()
                    return Receivers * 100 + Handlers * 10 + Hits
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("ConditionalEvent", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(references);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var run = loaded.Assembly.GetType("Publisher", throwOnError: true)!.GetMethod("Run")!.CreateDelegate<Func<int>>();
        Assert.Equal(421, run());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_StaticEvent_RemovesLastMatchingSubscription()
    {
        var tree = SyntaxTree.ParseText("""
            class Publisher {
                static event Changed: System.Action<int>?

                static func Raise(value: int) -> unit {
                    Changed?.Invoke(value)
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("StaticEvent", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(references);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var publisher = loaded.Assembly.GetType("Publisher", throwOnError: true)!;
        var changed = publisher.GetEvent("Changed")!;
        Assert.Equal(typeof(Action<int>), changed.EventHandlerType);
        Assert.Equal(NullabilityState.Nullable, new NullabilityInfoContext().Create(changed).ReadState);
        Assert.True(changed.AddMethod!.IsStatic);
        Assert.True(changed.RemoveMethod!.IsStatic);
        var raise = publisher.GetMethod("Raise")!.CreateDelegate<Action<int>>();
        var calls = new System.Collections.Generic.List<int>();
        Action<int> first = calls.Add;
        Action<int> second = value => calls.Add(-value);

        changed.AddEventHandler(null, first);
        changed.AddEventHandler(null, second);
        changed.AddEventHandler(null, first);
        changed.RemoveEventHandler(null, first);
        raise(7);
        changed.RemoveEventHandler(null, first);
        changed.RemoveEventHandler(null, second);
        raise(8);

        Assert.Equal([7, -7], calls);
    }

    [Fact]
    public void Event_AddRemoveInvoke_WiresHandlers()
    {
        var code = """
class Clicker {
    event Clicked: System.Action;

    func Add(handler: System.Action) -> unit {
        Clicked += handler;
    }

    func Remove(handler: System.Action) -> unit {
        Clicked -= handler;
    }

    func Raise() -> unit {
        Clicked();
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Clicker", throwOnError: true)!;
        var instance = Activator.CreateInstance(type)!;
        var addMethod = type.GetMethod("Add")!;
        var removeMethod = type.GetMethod("Remove")!;
        var raiseMethod = type.GetMethod("Raise")!;

        var hitA = 0;
        var hitB = 0;
        Action handlerA = () => hitA++;
        Action handlerB = () => hitB++;

        addMethod.Invoke(instance, new object[] { handlerA });
        addMethod.Invoke(instance, new object[] { handlerB });
        removeMethod.Invoke(instance, new object[] { handlerA });
        raiseMethod.Invoke(instance, Array.Empty<object>());

        Assert.Equal(0, hitA);
        Assert.Equal(1, hitB);
    }

    [Fact]
    public void ConditionalAccess_EventAdd_WiresHandler()
    {
        var code = """
interface Logger {
    func Log(message: string) -> unit
}

class ConsoleLogger : Logger {
    event Logged: System.Action<string>?

    func Log(message: string) -> unit {
        Logged?.Invoke(message)
    }
}

class Counter {
    static var Hits: int = 0

    static func Increment() -> unit {
        Hits += 1
    }
}

class Program {
    static func Run() -> int {
        Counter.Hits = 0
        let actual = ConsoleLogger()
        let logger: ConsoleLogger? = actual

        logger?.Logged += (msg: string) => {
            Counter.Increment()
        }

        actual.Log("hello")
        return Counter.Hits
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Program", throwOnError: true)!;
        var runMethod = type.GetMethod("Run")!;
        var resultValue = runMethod.Invoke(null, Array.Empty<object>())!;

        Assert.Equal(1, resultValue);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_GenericEvent_RemovingHandlerOnlyAffectsSelectedReceiver()
    {
        var tree = SyntaxTree.ParseText("""
            class Publisher<T> {
                event Changed: System.Action<T>?

                func Raise(value: T) -> unit {
                    Changed?.Invoke(value)
                }
            }

            class Program {
                static func Run(handler: System.Action<int>) -> unit {
                    let first = Publisher<int>()
                    let second = Publisher<int>()
                    first.Changed += handler
                    second.Changed += handler
                    first.Raise(1)
                    first.Changed -= handler
                    first.Raise(2)
                    second.Raise(3)
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("GenericEvent", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(references);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var program = loaded.Assembly.GetType("Program", throwOnError: true)!;
        var run = program.GetMethod("Run")!.CreateDelegate<Action<Action<int>>>();
        var calls = new System.Collections.Generic.List<int>();
        run(calls.Add);
        Assert.Equal([1, 3], calls);
    }

    [Fact]
    public void GenericType_EventAddAndInvoke_WiresHandlers()
    {
        var code = """
import System.*

class Foo<T> {
    event Bar: EventHandler?

    func Raise() -> unit {
        Bar?(self, EventArgs.Empty)
    }
}

class Program {
    static var Hits: int = 0

    static func Inc() -> unit {
        Hits += 1
    }

    static func Run() -> int {
        Hits = 0
        let f = Foo<int>()
        f.Bar += (s, args) => Inc()
        f.Raise()
        return Hits
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Program", throwOnError: true)!;
        var runMethod = type.GetMethod("Run")!;
        var resultValue = runMethod.Invoke(null, Array.Empty<object>())!;

        Assert.Equal(1, resultValue);
    }

    [Fact]
    public void PropertyChangedEventAdd_WithInferredLambdaParameters_EmitsAndRuns()
    {
        var code = """
import System.*
import System.ComponentModel.*

class MyViewModel : ObservableBase {
    private var _title: string = ""

    var Title: string {
        get => _title
        set {
            _title = value
            RaisePropertyChanged(nameof(Title))
        }
    }
}

open class ObservableBase : INotifyPropertyChanged {
    event PropertyChanged: PropertyChangedEventHandler?

    protected func RaisePropertyChanged(propertyName: string) -> unit {
        PropertyChanged?(self, PropertyChangedEventArgs(propertyName))
    }
}

class Program {
    static func Main() -> int {
        let viewModel = MyViewModel()
        viewModel.PropertyChanged += (sender, args) => {
            System.Console.WriteLine(args.PropertyName ?? "")
        }

        viewModel.Title = "Hello from Raven"
        System.Console.WriteLine(viewModel.Title)
        return 0
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var entryPoint = assembly.EntryPoint;
        Assert.NotNull(entryPoint);

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        Console.SetOut(writer);

        try
        {
            entryPoint!.Invoke(null, null);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        Assert.Equal("Title\nHello from Raven", writer.ToString().ReplaceLineEndings("\n").TrimEnd('\n'));
    }

    [Fact]
    public void WithInitializer_EventAdd_WiresHandler()
    {
        var code = """
class Button {
    event Clicked: System.Action;

    func Raise() -> unit {
        Clicked()
    }
}

class Counter {
    static var Hits: int = 0

    static func Inc() -> unit {
        Hits += 1
    }
}

class Program {
    static func Run() -> int {
        Counter.Hits = 0
        let button = Button {
            Clicked += () => Counter.Inc()
        }

        button.Raise()
        return Counter.Hits
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Program", throwOnError: true)!;
        var runMethod = type.GetMethod("Run")!;
        var resultValue = runMethod.Invoke(null, Array.Empty<object>())!;

        Assert.Equal(1, resultValue);
    }

    [Fact]
    public void WithInitializer_CompoundAssignment_OnProperty_EmitsAndRuns()
    {
        var code = """
class Counter {
    var Value: int { get; set; }
}

class Program {
    static func Run() -> int {
        let counter = Counter {
            Value += 2
            Value *= 3
        }

        return counter.Value
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Program", throwOnError: true)!;
        var runMethod = type.GetMethod("Run")!;
        var resultValue = runMethod.Invoke(null, Array.Empty<object>())!;

        Assert.Equal(6, resultValue);
    }
}
