#include "stdafx.h"
#include <string>
#include <cstring>
#include <vcclr.h>

using namespace System;
using namespace System::IO;
using namespace System::Reflection;
using namespace System::Text;
using namespace System::Collections::Generic;

ref struct Plugin {
    Assembly^ assembly;
    Type^ type;
    Object^ instance;
    array<MethodInfo^>^ methods;
    MethodInfo^ info;
    MethodInfo^ demo;
    MethodInfo^ description;
    MethodInfo^ fini;
};

ref class Globals {
public:
    static List<Plugin^>^ plugins = gcnew List<Plugin^>();
};

// Each bridge is used by a dedicated, serial plugin host. The byte string is
// copied by the host before the next call; no unmanaged allocation escapes.
static std::string returned;
static char* Result(String^ text)
{
    if (text == nullptr) text = String::Empty;
    array<Byte>^ bytes = Encoding::UTF8->GetBytes(text);
    if (bytes->Length == 0) returned.clear();
    else {
        pin_ptr<Byte> data = &bytes[0];
        returned.assign(reinterpret_cast<const char*>(static_cast<Byte*>(data)), bytes->Length);
    }
    return const_cast<char*>(returned.c_str());
}

static String^ Decode(const char* text)
{
    if (!text || !*text) return String::Empty;
    return gcnew String(text, 0,
                         static_cast<int>(strlen(text)), Encoding::UTF8);
}

static String^ DescribeError(Exception^ error)
{
    if (error->InnerException != nullptr)
        return "[Exception: " + error->Message + ": " + error->InnerException->Message + "]";
    return "[Exception: " + error->Message + "]";
}

static Plugin^ GetPlugin(int id)
{
    if (id < 1 || id > Globals::plugins->Count || Globals::plugins[id - 1] == nullptr)
        throw gcnew ArgumentException("Invalid managed plugin ID");
    return Globals::plugins[id - 1];
}

static MethodInfo^ Method(Type^ type, String^ name, int count)
{
    array<Type^>^ arguments = gcnew array<Type^>(count);
    for (int i = 0; i < count; ++i) arguments[i] = String::typeid;
    return type->GetMethod(name, arguments);
}

extern "C" {
    __declspec(dllexport) void __stdcall SmartieInit() {}

    __declspec(dllexport) char* __stdcall BridgeHealth()
    {
        try { return Result("CLR=" + Environment::Version->ToString()); }
        catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeInit(const char* filename, int* id, int* interval)
    {
        *id = -1;
        *interval = 0;
        try {
            String^ path = Decode(filename);
            if (!Path::IsPathRooted(path)) path = Path::Combine("plugins", path);
            Plugin^ plugin = gcnew Plugin();
            plugin->assembly = Assembly::LoadFrom(Path::GetFullPath(path));
            String^ className = Path::GetFileNameWithoutExtension(path) + ".LCDSmartie";
            plugin->type = plugin->assembly->GetType(className, false, true);
            if (plugin->type == nullptr) {
                for each (Type^ type in plugin->assembly->GetExportedTypes()) {
                    if (type->Name == "LCDSmartie") {
                        if (plugin->type != nullptr) throw gcnew InvalidOperationException("Multiple LCDSmartie classes");
                        plugin->type = type;
                    }
                }
            }
            if (plugin->type == nullptr) throw gcnew InvalidOperationException("Plugin does not contain " + className);
            plugin->methods = gcnew array<MethodInfo^>(20);
            bool found = false;
            for (int i = 0; i < 20; ++i) {
                MethodInfo^ method = Method(plugin->type, "function" + Convert::ToString(i + 1), 2);
                if (method != nullptr && method->ReturnType == String::typeid) {
                    plugin->methods[i] = method;
                    found = true;
                }
            }
            if (!found) throw gcnew InvalidOperationException("Class contains no compatible Smartie methods");
            plugin->instance = Activator::CreateInstance(plugin->type);
            MethodInfo^ refresh = Method(plugin->type, "GetMinRefreshInterval", 0);
            if (refresh != nullptr) *interval = safe_cast<int>(refresh->Invoke(plugin->instance, nullptr));
            plugin->info = Method(plugin->type, "SmartieInfo", 0);
            plugin->demo = Method(plugin->type, "SmartieDemo", 0);
            plugin->description = Method(plugin->type, "SmartieDescribe", 0);
            if (plugin->description != nullptr && plugin->description->ReturnType != String::typeid)
                plugin->description = nullptr;
            plugin->fini = Method(plugin->type, "SmartieFini", 0);
            Globals::plugins->Add(plugin);
            *id = Globals::plugins->Count;
            return Result("");
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeFunc(int id, int function, const char* first, const char* second)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            if (function < 1 || function > 20 || plugin->methods[function - 1] == nullptr)
                return Result("[Dll: Function not found]");
            array<Object^>^ args = gcnew array<Object^>(2);
            args[0] = Decode(first);
            args[1] = Decode(second);
            return Result(safe_cast<String^>(plugin->methods[function - 1]->Invoke(plugin->instance, args)));
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeInfoFunc(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            return Result(plugin->info == nullptr ? String::Empty :
                safe_cast<String^>(plugin->info->Invoke(plugin->instance, nullptr)));
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeDemoFunc(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            return Result(plugin->demo == nullptr ? String::Empty :
                safe_cast<String^>(plugin->demo->Invoke(plugin->instance, nullptr)));
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeDescribe(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            return Result(plugin->description == nullptr ? String::Empty :
                safe_cast<String^>(plugin->description->Invoke(plugin->instance, nullptr)));
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeSettings(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            MethodInfo^ schema = Method(plugin->type, "SmartieSettings", 0);
            MethodInfo^ configure = Method(plugin->type, "SmartieConfigure", 1);
            if (schema == nullptr || configure == nullptr ||
                schema->ReturnType != String::typeid || configure->ReturnType != String::typeid ||
                schema->ContainsGenericParameters || configure->ContainsGenericParameters)
                return Result("");
            return Result(safe_cast<String^>(schema->Invoke(plugin->instance, nullptr)));
        } catch (Exception^) { return Result("[Exception: Plugin settings discovery failed]"); }
    }

    __declspec(dllexport) char* __stdcall BridgeConfigure(int id, const char* json)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            MethodInfo^ configure = Method(plugin->type, "SmartieConfigure", 1);
            if (configure == nullptr || configure->ReturnType != String::typeid ||
                configure->ContainsGenericParameters)
                return Result("[Exception: Plugin settings are not supported]");
            array<Object^>^ args = gcnew array<Object^>(1);
            args[0] = Decode(json);
            return Result(safe_cast<String^>(configure->Invoke(plugin->instance, args)));
        } catch (Exception^) { return Result("[Exception: Plugin configuration failed]"); }
    }

    __declspec(dllexport) char* __stdcall BridgeFunctions(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            StringBuilder^ list = gcnew StringBuilder();
            for (int i = 0; i < 20; ++i) {
                if (plugin->methods[i] == nullptr) continue;
                if (list->Length) list->Append(",");
                list->Append(i + 1);
            }
            return Result(list->ToString());
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }

    __declspec(dllexport) char* __stdcall BridgeFini(int id)
    {
        try {
            Plugin^ plugin = GetPlugin(id);
            Globals::plugins[id - 1] = nullptr;
            try {
                if (plugin->fini != nullptr) plugin->fini->Invoke(plugin->instance, nullptr);
            } finally {
                IDisposable^ disposable = dynamic_cast<IDisposable^>(plugin->instance);
                if (disposable != nullptr) delete disposable;
            }
            return Result("");
        } catch (Exception^ error) { return Result(DescribeError(error)); }
    }
}
