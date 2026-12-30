using System.Diagnostics;
using System.IO.MemoryMappedFiles;
using System.Reflection;
using System.Runtime.Loader;
using System.Text;

sealed class PluginContext(string path) : AssemblyLoadContext
{
    readonly AssemblyDependencyResolver resolver = new(path);
    readonly string directory = Path.GetDirectoryName(path)!;

    protected override Assembly? Load(AssemblyName name)
    {
        // Shared runtime assemblies are resolved by the default context.
        string? dependency = resolver.ResolveAssemblyToPath(name);
        if (dependency is null)
        {
            string candidate = Path.Combine(directory, name.Name + ".dll");
            if (File.Exists(candidate) &&
                AssemblyName.ReferenceMatchesDefinition(name, AssemblyName.GetAssemblyName(candidate)))
                dependency = candidate;
        }
        return dependency is null ? null : LoadFromAssemblyPath(dependency);
    }

    protected override IntPtr LoadUnmanagedDll(string name)
    {
        string? dependency = resolver.ResolveUnmanagedDllToPath(name);
        if (dependency is null)
        {
            string candidate = Path.Combine(directory, Path.GetFileName(name));
            if (File.Exists(candidate)) dependency = candidate;
            else if (File.Exists(candidate + ".dll")) dependency = candidate + ".dll";
        }
        return dependency is null ? IntPtr.Zero : LoadUnmanagedDllFromPath(dependency);
    }
}

sealed class Plugin : IDisposable
{
    readonly object instance;
    readonly Type type;
    readonly MethodInfo?[] functions = new MethodInfo?[20];
    public int Refresh { get; } = 300;

    public Plugin(string path)
    {
        path = Path.GetFullPath(path);
        Assembly assembly = new PluginContext(path).LoadFromAssemblyPath(path);
        type = assembly.GetType(Path.GetFileNameWithoutExtension(path) + ".LCDSmartie", false, true)
            ?? assembly.GetExportedTypes().SingleOrDefault(t => t.Name == "LCDSmartie")
            ?? throw new InvalidOperationException("Plugin does not contain a public LCDSmartie class");
        for (int i = 0; i < functions.Length; i++)
            functions[i] = Method("function" + (i + 1), typeof(string), [typeof(string), typeof(string)]);
        if (functions.All(m => m is null))
            throw new InvalidOperationException("Class contains no compatible Smartie methods");
        instance = Activator.CreateInstance(type)!;
        try
        {
            if (Method("GetMinRefreshInterval", typeof(int), [])?.Invoke(instance, null) is int interval && interval > 0)
                Refresh = interval;
        }
        catch { Dispose(); throw; }
    }

    MethodInfo? Method(string name, Type result, Type[] args)
    {
        MethodInfo? method = type.GetMethod(name, args);
        return method?.ReturnType == result && !method.ContainsGenericParameters ? method : null;
    }

    public string Invoke(uint id, string a, string b)
    {
        if (id < 1 || id > functions.Length || functions[id - 1] is not MethodInfo method)
            return "[Dll: Function not found]";
        return (string?)method.Invoke(instance, [a, b]) ?? "";
    }
    public string Describe(string name) =>
        (string?)Method(name, typeof(string), [])?.Invoke(instance, null) ?? "";
    public string Settings()
    {
        if (Method("SmartieConfigure", typeof(string), [typeof(string)]) is null)
            return "";
        return Describe("SmartieSettings");
    }

    public string Configure(string json)
    {
        MethodInfo method = Method("SmartieConfigure", typeof(string), [typeof(string)])
            ?? throw new InvalidOperationException("Plugin settings are not supported");
        if (Method("SmartieSettings", typeof(string), []) is null)
            throw new InvalidOperationException("Plugin settings are not supported");
        return (string?)method.Invoke(instance, [json]) ?? "";
    }

    public string Functions() => string.Join(",", Enumerable.Range(1, functions.Length)
        .Where(i => functions[i - 1] is not null));
    public void Dispose()
    {
        try { Method("SmartieFini", typeof(void), [])?.Invoke(instance, null); }
        finally { if (instance is IDisposable disposable) disposable.Dispose(); }
    }
}

static class Program
{
    const int Capacity = 65536, Header = 44;
    static string Read(MemoryMappedViewAccessor view, int offset, uint length)
    {
        if (length >= Capacity) throw new InvalidDataException("Invalid plugin parameter length");
        byte[] bytes = new byte[length];
        view.ReadArray(offset, bytes, 0, bytes.Length);
        return Encoding.UTF8.GetString(bytes);
    }

    [STAThread]
    static int Main(string[] args)
    {
        if (args.Length != 2 || !int.TryParse(args[1], out int pid)) return 2;
        using Process parent = Process.GetProcessById(pid);
        var watcher = new Thread(() => {
            parent.WaitForExit();
            Environment.Exit(0);
        }) { IsBackground = true };
        watcher.Start();
        using var map = MemoryMappedFile.OpenExisting(args[0] + ".map", MemoryMappedFileRights.ReadWrite);
        using var view = map.CreateViewAccessor(0, Header + 3 * Capacity);
        using var request = EventWaitHandle.OpenExisting(args[0] + ".request");
        using var response = EventWaitHandle.OpenExisting(args[0] + ".response");
        Plugin? plugin = null;
        while (request.WaitOne())
        {
            uint id = view.ReadUInt32(4), op = view.ReadUInt32(12), status = 0;
            string result = "";
            try
            {
                if (view.ReadUInt32(0) != 2) throw new InvalidDataException("Invalid plugin protocol version");
                string a = Read(view, Header, view.ReadUInt32(24));
                string b = Read(view, Header + Capacity, view.ReadUInt32(28));
                switch (op)
                {
                    case 1 when plugin is null: plugin = new Plugin(a); break;
                    case 5:
                        var closing = plugin; plugin = null; closing?.Dispose(); break;
                    case 6 when plugin is null:
                        result = "Protocol=2\nArchitecture=" + (Environment.Is64BitProcess ? "x64" : "x86") +
                            "\nCLR=" + Environment.Version; break;
                    case 2 when plugin is not null: result = plugin.Invoke(view.ReadUInt32(20), a, b); break;
                    case 3 when plugin is not null: result = plugin.Describe("SmartieInfo"); break;
                    case 4 when plugin is not null: result = plugin.Describe("SmartieDemo"); break;
                    case 7 when plugin is not null: result = plugin.Functions(); break;
                    case 8 when plugin is not null: result = plugin.Describe("SmartieDescribe"); break;
                    case 9 when plugin is not null: result = plugin.Settings(); break;
                    case 10 when plugin is not null: result = plugin.Configure(a); break;
                    default: throw new InvalidOperationException("Invalid plugin operation or plugin not initialized");
                }
            }
            catch (Exception ex)
            {
                result = op == 10 ? "Plugin configuration failed" : ex.GetBaseException().Message;
                if (op is 2 or 3 or 4 or 8 or 9) result = "[Exception: " + result + "]";
                else status = 1;
            }
            byte[] bytes = Encoding.UTF8.GetBytes(result);
            if (bytes.Length >= Capacity)
            {
                status = 1;
                bytes = Encoding.UTF8.GetBytes("Plugin result exceeds protocol capacity");
            }
            view.WriteArray(Header + 2 * Capacity, bytes, 0, bytes.Length);
            view.Write(16, status);
            view.Write(32, (uint)bytes.Length);
            view.Write(36, plugin is null ? 0u : 4u);
            view.Write(40, (uint)(plugin?.Refresh ?? 300));
            view.Write(8, id);
            response.Set();
            if (op == 5 || (op == 1 && plugin is null)) break;
        }
        return 0;
    }
}
