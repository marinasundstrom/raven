using System.Reflection;

namespace Raven.Playground.Services;

public sealed class PlaygroundProgramRunner
{
    private static readonly SemaphoreSlim s_consoleGate = new(1, 1);

    public async Task<PlaygroundExecutionResult> RunAsync(
        byte[] assemblyImage,
        string? asyncEntryPointImplementationName = null)
    {
        await s_consoleGate.WaitAsync();
        try
        {
            var assembly = Assembly.Load(assemblyImage);
            var entryPoint = assembly.EntryPoint
                ?? throw new InvalidOperationException("The emitted Raven assembly does not have an entry point.");
            var runnableEntryPoint = ResolveRunnableEntryPoint(entryPoint, asyncEntryPointImplementationName);

            var originalOut = Console.Out;
            var originalError = Console.Error;
            using var output = new StringWriter();
            using var input = new ConsoleInput(output);
            Console.SetIn(input);
            Console.SetOut(output);
            Console.SetError(output);

            try
            {
                var arguments = runnableEntryPoint.GetParameters().Length switch
                {
                    0 => null,
                    1 => new object?[] { Array.Empty<string>() },
                    _ => throw new InvalidOperationException("The emitted Raven entry point has an unsupported signature."),
                };

                var invocationResult = runnableEntryPoint.Invoke(null, arguments);
                var exitCode = invocationResult switch
                {
                    Task<int> exitCodeTask => await exitCodeTask,
                    Task task => await AwaitTask(task),
                    int value => value,
                    _ => 0,
                };

                return new PlaygroundExecutionResult(exitCode, output.ToString());
            }
            catch (TargetInvocationException exception) when (exception.InnerException is not null)
            {
                throw exception.InnerException;
            }
            finally
            {
                // Browsers have no default Console.In to capture and restore.
                Console.SetIn(TextReader.Null);
                Console.SetOut(originalOut);
                Console.SetError(originalError);
            }
        }
        finally
        {
            s_consoleGate.Release();
        }
    }

    // Console.Read and ReadLine share the same line-buffered stream.
    private sealed class ConsoleInput(StringWriter output) : TextReader
    {
        private string? _line = string.Empty;
        private int _position;

        public override int Peek()
        {
            if (_line is not null && _position == _line.Length)
            {
                var response = Worker.PlaygroundWorkerMethods.ReadInput(output.ToString());
                _line = response is null ? null : response + "\n";
                _position = 0;
                output.Write(_line);
            }

            return _line is null ? -1 : _line[_position];
        }

        public override int Read()
        {
            var next = Peek();
            if (next >= 0)
                _position++;
            return next;
        }
    }

    private static MethodInfo ResolveRunnableEntryPoint(
        MethodInfo entryPoint,
        string? asyncEntryPointImplementationName)
    {
        if (asyncEntryPointImplementationName is null || entryPoint.DeclaringType is null)
            return entryPoint;

        var parameterTypes = entryPoint.GetParameters()
            .Select(static parameter => parameter.ParameterType)
            .ToArray();

        // Browser WebAssembly cannot synchronously block on the Task returned by
        // Raven's synthesized console bridge. The compilation identifies the
        // implementation so user-defined MainAsync helpers are never selected.
        var method = entryPoint.DeclaringType.GetMethod(
            asyncEntryPointImplementationName,
            BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Static,
            binder: null,
            parameterTypes,
            modifiers: null);

        return method is not null && typeof(Task).IsAssignableFrom(method.ReturnType)
            ? method
            : entryPoint;
    }

    private static async Task<int> AwaitTask(Task task)
    {
        await task;
        return 0;
    }
}

public sealed record PlaygroundExecutionResult(int ExitCode, string Output);
