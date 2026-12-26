namespace NodesShared;

public class SyntaxNodeModel
{
    public string Name { get; set; } = string.Empty;
    public string Inherits { get; set; } = string.Empty;
    public bool IsAbstract { get; set; }
    public bool HasExplicitKind { get; set; }
    public List<string> AdditionalPermittedTypes { get; set; } = new();
    public List<SlotModel> Slots { get; set; } = new();
}

public class SyntaxHierarchyModel
{
    public string Name { get; set; } = string.Empty;
    public string? ModelBase { get; set; }
    public List<string> AdditionalPermittedTypes { get; set; } = new();
}

public class SlotModel
{
    public string Name { get; set; } = string.Empty;
    public string Type { get; set; } = string.Empty;
    public string? ElementType { get; set; }
    public string? DefaultToken { get; set; }
    public bool IsOptionalToken { get; set; }

    public string FullTypeName
    {
        get
        {
            if (Type == "List" || Type == "SeparatedList")
            {
                return $"{Type}<{ElementType}>";
            }

            return Type;
        }
    }

    public bool IsNullable { get; set; }
    public bool IsInherited { get; set; }
    public bool IsAbstract { get; set; }
}

public class FactoryDefinitionModel
{
    public string Node { get; set; } = string.Empty;
    public List<FactoryOverloadModel> Overloads { get; set; } = new();
}

public class FactoryOverloadModel
{
    public string? Alias { get; set; }
    public string? Summary { get; set; }
    public List<FactoryParameterModel> Parameters { get; set; } = new();
    public List<FactoryDefaultModel> Defaults { get; set; } = new();
}

public class FactoryParameterModel
{
    public string Slot { get; set; } = string.Empty;
}

public class FactoryDefaultModel
{
    public string Slot { get; set; } = string.Empty;
    public string? Token { get; set; }
    public bool EmptyList { get; set; }
    public bool Null { get; set; }
}
