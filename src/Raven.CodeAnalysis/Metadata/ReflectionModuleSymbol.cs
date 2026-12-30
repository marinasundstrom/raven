using System;

namespace Raven.CodeAnalysis.Metadata;

// CLR importer services; semantic consumers retain the ordinary symbol contracts.
internal interface ReflectionModuleSymbol : ModuleSymbol
{
    TypeSymbol? GetType(Type type);
}
