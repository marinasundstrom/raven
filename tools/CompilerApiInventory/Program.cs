using Mono.Cecil;

if (args.Length < 2)
{
    Console.Error.WriteLine("Usage: CompilerApiInventory <output-directory> <compiler.dll> [component.dll ...]");
    return 2;
}

var output = args[0];
var inputs = args.Skip(1).Select(path => ModuleDefinition.ReadModule(path)).ToArray();
var local = inputs.Select(m => m.Assembly.Name.Name).ToHashSet(StringComparer.Ordinal);
var framework = Directory.EnumerateFiles(Path.GetDirectoryName(typeof(object).Assembly.Location)!, "*.dll")
    .Select(Path.GetFileNameWithoutExtension).ToHashSet(StringComparer.Ordinal);
var references = new Dictionary<Api, HashSet<Caller>>();

// Components can replace an earlier workspace snapshot. Scan only the latest body of each type.
var definitions = new Dictionary<string, TypeDefinition>(StringComparer.Ordinal);
foreach (var module in inputs)
{
    foreach (var type in module.GetTypeReferences())
        Record(type, null);
    foreach (var member in module.GetMemberReferences())
        Record(member, null);
    foreach (var type in module.Types)
        definitions[type.FullName] = type;
}

foreach (var owner in definitions.Values)
    Scan(owner, Area(owner));

Directory.CreateDirectory(output);
using var inventory = File.CreateText(Path.Combine(output, "apis.tsv"));
using var callers = File.CreateText(Path.Combine(output, "callers.tsv"));
inventory.NewLine = callers.NewLine = "\n";
inventory.WriteLine("Library\tAssembly\tType\tMember\tAreas\tCaller count\tExample caller");
callers.WriteLine("Assembly\tType\tMember\tArea\tCaller");
foreach (var (api, uses) in references.OrderBy(pair => pair.Key.Assembly, StringComparer.Ordinal)
    .ThenBy(pair => pair.Key.Type, StringComparer.Ordinal).ThenBy(pair => pair.Key.Member, StringComparer.Ordinal))
{
    var library = framework.Contains(api.Assembly) ? "Framework" : "Package";
    var ordered = uses.OrderBy(x => x.Area, StringComparer.Ordinal).ThenBy(x => x.Method, StringComparer.Ordinal).ToArray();
    var areas = ordered.Length == 0 ? "Metadata" : string.Join(",", ordered.Select(c => c.Area).Distinct());
    var key = $"{api.Assembly}\t{api.Type}\t{api.Member}";
    inventory.WriteLine($"{library}\t{key}\t{areas}\t{ordered.Length}\t{ordered.FirstOrDefault().Example ?? "-"}");
    foreach (var caller in ordered)
        callers.WriteLine($"{key}\t{caller.Area}\t{caller.Method}");
}
return 0;

void Scan(TypeDefinition type, string area)
{
    foreach (var nested in type.NestedTypes)
        Scan(nested, area);
    foreach (var method in type.Methods)
    {
        if (!method.HasBody)
            continue;
        var caller = new Caller(area, method.FullName, $"{type.FullName}::{method.Name}");
        foreach (var instruction in method.Body.Instructions)
        {
            if (instruction.Operand is MemberReference reference)
                Record(reference, caller);
        }
    }
}

void Record(MemberReference reference, Caller? caller)
{
    var type = reference as TypeReference ?? reference.DeclaringType;
    if (type is null || type is ArrayType && reference is not TypeReference)
        return;

    type = type.GetElementType();
    if (type.Scope is not AssemblyNameReference scope || local.Contains(scope.Name))
        return;

    // Closed instantiations share one library contract. Retain overloads, byrefs and generic arity.
    var member = reference switch
    {
        MethodReference method => Signature(method.GetElementMethod()),
        FieldReference field => $"{field.Name} : {field.FieldType.FullName}",
        _ => "(type)"
    };
    var api = new Api(scope.Name, type.FullName, member);
    if (!references.TryGetValue(api, out var uses))
        references[api] = uses = [];
    if (caller is { } use)
        uses.Add(use);
}

static string Signature(MethodReference method)
{
    var arity = method.HasGenericParameters ? "``" + method.GenericParameters.Count : "";
    var parameters = string.Join(", ", method.Parameters.Select(p => p.ParameterType.FullName));
    return $"{(method.HasThis ? "instance" : "static")} {method.Name}{arity}({parameters}) -> {method.ReturnType.FullName}";
}

static string Area(TypeDefinition owner) => owner.Namespace switch
{
    "Raven.CodeAnalysis" when owner.Name is "Document" or "Project" or "Solution" or "Workspace" or
        "AdhocWorkspace" or "DocumentAnalyzerDriver" or "HostServices" => "Workspace",
    "Raven.CodeAnalysis" when owner.Name.EndsWith("Binder", StringComparison.Ordinal) ||
        owner.Name is "SemanticModel" or "Compilation" => "Analysis",
    "Raven.CodeAnalysis.CodeGen" or "Raven.CodeAnalysis.CodeGen.Portable" => "CodeGen",
    "Raven.CodeAnalysis.Metadata" or "Raven.CodeAnalysis.Targets" => "Backend",
    "Raven.CodeAnalysis.Syntax" or "Raven.CodeAnalysis.Syntax.InternalSyntax" or
    "Raven.CodeAnalysis.Syntax.InternalSyntax.Parser" or "Raven.CodeAnalysis.Text" or
    "Raven.CodeAnalysis.Diagnostics" or "Raven.CodeAnalysis.Operations" => "Analysis",
    _ => "Review"
};

readonly record struct Api(string Assembly, string Type, string Member);
readonly record struct Caller(string Area, string Method, string Example);
