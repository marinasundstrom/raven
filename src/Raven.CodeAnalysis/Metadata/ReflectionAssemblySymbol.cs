using System;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

// CLR importer services; semantic consumers retain the ordinary symbol contracts.
internal interface ReflectionAssemblySymbol : AssemblySymbol
{
    Assembly GetAssemblyInfo();

    void Complete();

    string? AssemblyPath { get; }
}
