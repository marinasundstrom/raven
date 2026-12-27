using System.Text;

using Mono.Cecil;
using Mono.Cecil.Cil;

namespace Raven.CodeAnalysis.CodeGen;

// Cecil buffers stream-backed symbols in memory and derives the CodeView name
// from the assembly. Keep the requested file name without embedding its path.
internal sealed class PdbFileWriterProvider(string name) : ISymbolWriterProvider
{
    private readonly PortablePdbWriterProvider _provider = new();

    public ISymbolWriter GetSymbolWriter(ModuleDefinition module, string fileName)
        => _provider.GetSymbolWriter(module, fileName);

    public ISymbolWriter GetSymbolWriter(ModuleDefinition module, Stream symbolStream)
        => new Writer(_provider.GetSymbolWriter(module, symbolStream), name);

    private sealed class Writer(ISymbolWriter inner, string name) : ISymbolWriter
    {
        public ISymbolReaderProvider GetReaderProvider() => inner.GetReaderProvider();
        public void Write(MethodDebugInformation info) => inner.Write(info);
        public void Write(ICustomDebugInformationProvider provider) => inner.Write(provider);
        public void Write() => inner.Write();
        public void Dispose() => inner.Dispose();

        public ImageDebugHeader GetDebugHeader()
        {
            var header = inner.GetDebugHeader();
            var entries = header.Entries;
            for (var i = 0; i < entries.Length; i++)
            {
                var entry = entries[i];
                var directory = entry.Directory;
                if (directory.Type != ImageDebugType.CodeView)
                    continue;

                // Portable CodeView starts with RSDS, a GUID and the age.
                const int prefix = 4 + 16 + 4;
                var data = new byte[prefix + Encoding.UTF8.GetByteCount(name) + 1];
                Buffer.BlockCopy(entry.Data, 0, data, 0, prefix);
                Encoding.UTF8.GetBytes(name, 0, name.Length, data, prefix);
                directory.SizeOfData = data.Length;
                entries[i] = new ImageDebugHeaderEntry(directory, data);
            }
            return header;
        }
    }
}
