using System.Xml;
using System.Xml.Linq;

if (args.Length is < 2 or > 3)
{
    Console.Error.WriteLine("Usage: CompareResults <CSharp.trx> <Raven.trx> [SelfBuilt.trx]");
    return 2;
}

try
{
    var seed = ReadResults(args[0], "CSharp");
    var port = ReadResults(args[1], "Raven");
    var project = XDocument.Load("test/CompilerParity/Raven/Raven.CompilerParity.Raven.Tests.csproj");
    // Only the Raven project directly links differential tests. Shared tests come from SharedTests.props.
    var differential = project.Descendants("Compile")
        .Select(item => (string?)item.Attribute("Link"))
        .Where(link => link?.EndsWith("Tests.cs", StringComparison.Ordinal) == true)
        .Select(link => $"Raven.CompilerParity.Tests.{Path.GetFileNameWithoutExtension(link)}.")
        .ToHashSet(StringComparer.Ordinal);
    var shared = new Dictionary<string, int>(StringComparer.Ordinal);
    var seen = new HashSet<string>(StringComparer.Ordinal);
    foreach (var (name, count) in port.Cases)
    {
        var prefix = differential.FirstOrDefault(p => name.StartsWith(p, StringComparison.Ordinal));
        if (prefix is null)
            shared.Add(name, count);
        else
            seen.Add(prefix);
    }

    var missing = differential.Except(seen).ToArray();
    if (missing.Length > 0)
        throw new InvalidDataException($"Missing differential tests in {string.Join(", ", missing)}");

    Compare(seed.Cases, shared, args[1]);
    Console.WriteLine($"Matched {shared.Values.Sum()} shared cases and found {port.Cases.Values.Sum() - shared.Values.Sum()} Raven-only cases.");
    if (args.Length == 3)
    {
        var rebuilt = ReadResults(args[2], "Raven");
        if (rebuilt.RunId == port.RunId)
            throw new InvalidDataException("Both Raven reports describe the same run.");

        Compare(port.Cases, rebuilt.Cases, args[2]);
        Console.WriteLine($"Matched {rebuilt.Cases.Values.Sum()} cases across both Raven generations.");
    }

    return 0;
}
catch (Exception error) when (error is IOException or XmlException or InvalidDataException)
{
    Console.Error.WriteLine(error.Message);
    return 1;
}

static (Guid RunId, Dictionary<string, int> Cases) ReadResults(string path, string host)
{
    XNamespace ns = "http://microsoft.com/schemas/VisualStudio/TeamTest/2010";
    var root = XDocument.Load(path).Root;
    if (root?.Name != ns + "TestRun" || !Guid.TryParse((string?)root.Attribute("id"), out var runId))
        throw new InvalidDataException($"Invalid TRX run in {path}");

    var assembly = $"Raven.CompilerParity.{host}.Tests.dll";
    var definitions = root.Element(ns + "TestDefinitions")?.Elements(ns + "UnitTest");
    if (definitions is null || !definitions.Any() || definitions.Any(test =>
        !string.Equals(Path.GetFileName(((string?)test.Attribute("storage"))?.Replace('\\', '/')), assembly, StringComparison.OrdinalIgnoreCase)))
        throw new InvalidDataException($"Expected results from {assembly} in {path}");

    var cases = new Dictionary<string, int>(StringComparer.Ordinal);
    foreach (var result in root.Element(ns + "Results")?.Elements(ns + "UnitTestResult") ?? [])
    {
        var name = (string?)result.Attribute("testName");
        if (string.IsNullOrWhiteSpace(name) || (string?)result.Attribute("outcome") != "Passed")
            throw new InvalidDataException($"Missing name or non-passing test in {path} ({name})");

        cases[name] = cases.GetValueOrDefault(name) + 1;
    }

    var summary = root.Element(ns + "ResultSummary");
    var counters = summary?.Element(ns + "Counters");
    var total = cases.Values.Sum();
    if ((string?)summary?.Attribute("outcome") != "Completed" || total == 0 ||
        !new[] { "total", "executed", "passed" }.All(key =>
            int.TryParse((string?)counters?.Attribute(key), out var value) && value == total))
        throw new InvalidDataException($"Incomplete or unsuccessful run in {path}");

    return (runId, cases);
}

static void Compare(Dictionary<string, int> expected, Dictionary<string, int> actual, string path)
{
    var differences = expected.Keys.Union(actual.Keys, StringComparer.Ordinal)
        .Where(key => expected.GetValueOrDefault(key) != actual.GetValueOrDefault(key))
        .Order(StringComparer.Ordinal)
        .Take(10)
        .Select(key => $"Expected {expected.GetValueOrDefault(key)}, found {actual.GetValueOrDefault(key)} for {key}")
        .ToArray();
    if (differences.Length > 0)
        throw new InvalidDataException($"Mismatched results in {path}\n{string.Join(Environment.NewLine, differences)}");
}
