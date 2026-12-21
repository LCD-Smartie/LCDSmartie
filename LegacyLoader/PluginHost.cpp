#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <cstdint>
#include <cstring>
#include <cwchar>
#include <cstdio>
#include <string>
#include <stdexcept>

// Keep this layout in sync with UPluginHost.pas. All strings are length-prefixed
// byte strings; native plugin parameters retain the historical PChar encoding.
constexpr uint32_t ProtocolVersion = 2;
constexpr size_t Capacity = 65536;
enum Operation : uint32_t { Load = 1, Call = 2, Info = 3, Demo = 4, Close = 5, Health = 6, Functions = 7, Description = 8, Settings = 9, Configure = 10 };
enum Status : uint32_t { Success = 0, Failure = 1 };
#pragma pack(push, 1)
struct SharedRequest {
    uint32_t version, requestId, responseId, operation, status, functionId;
    uint32_t firstLength, secondLength, resultLength, kind, refresh;
    char first[Capacity], second[Capacity], result[Capacity];
};
#pragma pack(pop)
static_assert(sizeof(SharedRequest) == 44 + 3 * Capacity, "protocol layout");

typedef const char* (__stdcall *Function)(const char*, const char*);
typedef const char* (__stdcall *Metadata)();
typedef const char* (__stdcall *ConfigureFunc)(const char*);
typedef void (__stdcall *Lifecycle)();
typedef int (__stdcall *Interval)();
typedef const char* (__stdcall *BridgeInit)(const char*, int*, int*);
typedef const char* (__stdcall *BridgeCall)(int, int, const char*, const char*);
typedef const char* (__stdcall *BridgeMetadata)(int);
typedef const char* (__stdcall *BridgeConfigureFunc)(int, const char*);
typedef const char* (__stdcall *BridgeFini)(int);

static FARPROC FindExport(HMODULE module, const std::string& name, unsigned bytes)
{
    FARPROC result = GetProcAddress(module, name.c_str());
    if (!result) {
        std::string decorated = "_" + name + "@" + std::to_string(bytes);
        result = GetProcAddress(module, decorated.c_str());
    }
    return result;
}

static std::wstring Wide(const std::string& value)
{
    UINT codepage = CP_UTF8;
    int size = MultiByteToWideChar(codepage, MB_ERR_INVALID_CHARS, value.data(),
                                   static_cast<int>(value.size()), nullptr, 0);
    if (!size) {
        codepage = CP_ACP;
        size = MultiByteToWideChar(codepage, 0, value.data(),
                                   static_cast<int>(value.size()), nullptr, 0);
    }
    if (!size) throw std::runtime_error("Invalid plugin filename");
    std::wstring wide(size, L'\0');
    MultiByteToWideChar(codepage, 0, value.data(), static_cast<int>(value.size()),
                        &wide[0], size);
    return wide;
}

static std::string CopyResult(const char* value)
{
    if (!value) return {};
    const size_t size = strnlen_s(value, Capacity);
    if (size == Capacity) throw std::runtime_error("Plugin result exceeds 65535 bytes");
    return std::string(value, size);
}

static HMODULE LoadBridgeModule()
{
    wchar_t hostPath[32768];
    DWORD count = GetModuleFileNameW(nullptr, hostPath, ARRAYSIZE(hostPath));
    if (!count || count >= ARRAYSIZE(hostPath)) throw std::runtime_error("Cannot locate plugin host");
    std::wstring bridgePath(hostPath, count);
    bridgePath.resize(bridgePath.find_last_of(L"\\/") + 1);
    bridgePath += sizeof(void*) == 8 ? L"PluginBridge\\x64\\DNBridge.dll" : L"PluginBridge\\x86\\DNBridge.dll";
    HMODULE bridge = LoadLibraryExW(bridgePath.c_str(), nullptr, LOAD_WITH_ALTERED_SEARCH_PATH);
    if (!bridge) throw std::runtime_error("Cannot load .NET bridge (" + std::to_string(GetLastError()) + ")");
    return bridge;
}

static std::string Utf8(const wchar_t* text, int length)
{
    int size = WideCharToMultiByte(CP_UTF8, 0, text, length, nullptr, 0, nullptr, nullptr);
    if (size <= 0) return {};
    std::string result(size, '\0');
    WideCharToMultiByte(CP_UTF8, 0, text, length, &result[0], size, nullptr, nullptr);
    return result;
}

static std::string ProbeBridge()
{
    HMODULE bridge = LoadBridgeModule();
    // This worker belongs exclusively to the diagnostic. No user plugin is
    // initialized, and the CLR is reclaimed when the worker exits.
    auto health = reinterpret_cast<Metadata>(FindExport(bridge, "BridgeHealth", 0));
    if (!health || !FindExport(bridge, "BridgeInit", 12) ||
        !FindExport(bridge, "BridgeFunc", 16) || !FindExport(bridge, "BridgeInfoFunc", 4) ||
        !FindExport(bridge, "BridgeDemoFunc", 4) || !FindExport(bridge, "BridgeFini", 4) ||
        !FindExport(bridge, "BridgeFunctions", 4))
        throw std::runtime_error("Bridge exports are missing or from an older build");
    std::string result = CopyResult(health());
    if (result.rfind("CLR=", 0) != 0) throw std::runtime_error(result);
    if (result.size() <= 4) throw std::runtime_error("Managed runtime did not report a version");
    const wchar_t* modules[] = {L"DNBridge.dll", L"msvcp140.dll", L"vcruntime140.dll",
        L"vcruntime140_1.dll", L"vcruntime140_threads.dll", L"concrt140.dll",
        L"msvcp140_1.dll", L"msvcp140_2.dll", L"msvcp140_atomic_wait.dll",
        L"msvcp140_codecvt_ids.dll", L"vccorlib140.dll", L"mscoree.dll", L"clr.dll"};
    for (const wchar_t* name : modules) {
        HMODULE module = wcscmp(name, L"DNBridge.dll") == 0 ? bridge : GetModuleHandleW(name);
        wchar_t path[32768];
        DWORD length = module ? GetModuleFileNameW(module, path, ARRAYSIZE(path)) : 0;
        if (length && length < ARRAYSIZE(path))
            result += "\n" + Utf8(name, static_cast<int>(wcslen(name))) + "=" + Utf8(path, length);
    }
    return result;
}

class Plugin {
    HMODULE module = nullptr, bridge = nullptr;
    Function functions[20]{};
    Metadata info = nullptr, demo = nullptr, description = nullptr, settings = nullptr;
    ConfigureFunc configure = nullptr;
    Lifecycle fini = nullptr;
    BridgeCall bridgeCall = nullptr;
    BridgeMetadata bridgeInfo = nullptr, bridgeDemo = nullptr;
    BridgeMetadata bridgeFunctions = nullptr, bridgeDescription = nullptr, bridgeSettings = nullptr;
    BridgeConfigureFunc bridgeConfigure = nullptr;
    BridgeFini bridgeFini = nullptr;
    int bridgeId = -1;
    bool initialized = false;
public:
    uint32_t kind = 0, refresh = 300;
    void Open(const std::string& path)
    {
        std::wstring wide = Wide(path);
        module = LoadLibraryW(wide.c_str());
        DWORD error = module ? ERROR_SUCCESS : GetLastError();
        if (!module && error == ERROR_MOD_NOT_FOUND) {
            module = LoadLibraryExW(wide.c_str(), nullptr, LOAD_WITH_ALTERED_SEARCH_PATH);
            error = module ? ERROR_SUCCESS : GetLastError();
        }
        if (module) {
            bool found = false;
            for (unsigned i = 0; i < 20; ++i) {
                functions[i] = reinterpret_cast<Function>(
                    FindExport(module, "function" + std::to_string(i + 1), 8));
                found |= functions[i] != nullptr;
            }
            if (found) {
                auto init = reinterpret_cast<Lifecycle>(FindExport(module, "SmartieInit", 0));
                fini = reinterpret_cast<Lifecycle>(FindExport(module, "SmartieFini", 0));
                info = reinterpret_cast<Metadata>(FindExport(module, "SmartieInfo", 0));
                demo = reinterpret_cast<Metadata>(FindExport(module, "SmartieDemo", 0));
                description = reinterpret_cast<Metadata>(FindExport(module, "SmartieDescribe", 0));
                settings = reinterpret_cast<Metadata>(FindExport(module, "SmartieSettings", 0));
                configure = reinterpret_cast<ConfigureFunc>(FindExport(module, "SmartieConfigure", 4));
                auto interval = reinterpret_cast<Interval>(FindExport(module, "GetMinRefreshInterval", 0));
                if (init) init();
                initialized = true;
                if (interval) {
                    int value = interval();
                    if (value > 0) refresh = static_cast<uint32_t>(value);
                }
                kind = sizeof(void*) == 8 ? 1 : 2;
                return;
            }
            FreeLibrary(module);
            module = nullptr;
        } else if (error != ERROR_BAD_EXE_FORMAT) {
            throw std::runtime_error("LoadLibrary failed (" + std::to_string(error) +
                                     "). Check plugin and dependent DLLs.");
        }

        // Managed assemblies can look like PE32 DLLs even when AnyCPU. The parent
        // chooses the appropriate worker architecture from the PE/CLR headers.
        bridge = LoadBridgeModule();
        auto init = reinterpret_cast<BridgeInit>(FindExport(bridge, "BridgeInit", 12));
        bridgeCall = reinterpret_cast<BridgeCall>(FindExport(bridge, "BridgeFunc", 16));
        bridgeInfo = reinterpret_cast<BridgeMetadata>(FindExport(bridge, "BridgeInfoFunc", 4));
        bridgeDemo = reinterpret_cast<BridgeMetadata>(FindExport(bridge, "BridgeDemoFunc", 4));
        bridgeFunctions = reinterpret_cast<BridgeMetadata>(FindExport(bridge, "BridgeFunctions", 4));
        bridgeDescription = reinterpret_cast<BridgeMetadata>(FindExport(bridge, "BridgeDescribe", 4));
        bridgeSettings = reinterpret_cast<BridgeMetadata>(FindExport(bridge, "BridgeSettings", 4));
        bridgeConfigure = reinterpret_cast<BridgeConfigureFunc>(FindExport(bridge, "BridgeConfigure", 8));
        bridgeFini = reinterpret_cast<BridgeFini>(FindExport(bridge, "BridgeFini", 4));
        if (!init || !bridgeCall) throw std::runtime_error("Missing .NET bridge exports");
        int interval = 0;
        std::string reply = CopyResult(init(path.c_str(), &bridgeId, &interval));
        if (bridgeId < 1 || !reply.empty()) throw std::runtime_error(reply.empty() ? ".NET plugin initialization failed" : reply);
        if (interval > 0) refresh = static_cast<uint32_t>(interval);
        kind = 3;
    }
    std::string Invoke(uint32_t id, const std::string& a, const std::string& b)
    {
        if (id < 1 || id > 20) throw std::runtime_error("Function number out of range");
        if (bridge) return CopyResult(bridgeCall(bridgeId, id, a.c_str(), b.c_str()));
        if (!functions[id - 1]) throw std::runtime_error("Function not found");
        return CopyResult(functions[id - 1](a.c_str(), b.c_str()));
    }
    std::string Describe(bool examples)
    {
        if (bridge) {
            auto method = examples ? bridgeDemo : bridgeInfo;
            return method ? CopyResult(method(bridgeId)) : "";
        }
        auto method = examples ? demo : info;
        return method ? CopyResult(method()) : "";
    }
    std::string StructuredDescription()
    {
        if (bridge) return bridgeDescription ? CopyResult(bridgeDescription(bridgeId)) : "";
        return description ? CopyResult(description()) : "";
    }
    std::string GetSettings()
    {
        if (bridge) return bridgeSettings && bridgeConfigure ? CopyResult(bridgeSettings(bridgeId)) : "";
        return settings && configure ? CopyResult(settings()) : "";
    }
    std::string ConfigureSettings(const std::string& values)
    {
        if (bridge && bridgeSettings && bridgeConfigure)
            return CopyResult(bridgeConfigure(bridgeId, values.c_str()));
        if (settings && configure) return CopyResult(configure(values.c_str()));
        throw std::runtime_error("Plugin settings are not supported");
    }
    std::string AvailableFunctions()
    {
        if (bridge) {
            if (!bridgeFunctions) throw std::runtime_error("Function discovery requires the updated managed bridge");
            return CopyResult(bridgeFunctions(bridgeId));
        }
        std::string result;
        for (unsigned i = 0; i < 20; ++i) {
            if (!functions[i]) continue;
            if (!result.empty()) result += ",";
            result += std::to_string(i + 1);
        }
        return result;
    }
    void Shutdown()
    {
        // Clear first so the lifecycle callback is never repeated.
        if (bridge && bridgeId > 0) {
            int id = bridgeId;
            bridgeId = -1;
            if (bridgeFini) {
                std::string error = CopyResult(bridgeFini(id));
                if (!error.empty()) throw std::runtime_error(error);
            }
        }
        if (module && initialized) {
            initialized = false;
            if (fini) fini();
        }
        if (module) { FreeLibrary(module); module = nullptr; }
        // The managed runtime is reclaimed when this dedicated worker exits.
    }
};

static DWORD WINAPI WatchParent(void* parent)
{
    WaitForSingleObject(static_cast<HANDLE>(parent), INFINITE);
    // Even a plugin hung in native code must not outlive its owning Smartie.
    TerminateProcess(GetCurrentProcess(), 0);
    return 0;
}

int wmain(int argc, wchar_t** argv)
{
    if (argc != 3) return 2;
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX | SEM_NOOPENFILEERRORBOX);
    const std::wstring prefix(argv[1]);
    HANDLE parent = OpenProcess(SYNCHRONIZE, FALSE, wcstoul(argv[2], nullptr, 10));
    if (!parent) return 3;
    HANDLE watcher = CreateThread(nullptr, 0, WatchParent, parent, 0, nullptr);
    if (!watcher) return 3;
    CloseHandle(watcher);
    HANDLE mapping = OpenFileMappingW(FILE_MAP_ALL_ACCESS, FALSE, (prefix + L".map").c_str());
    HANDLE request = OpenEventW(SYNCHRONIZE, FALSE, (prefix + L".request").c_str());
    HANDLE response = OpenEventW(EVENT_MODIFY_STATE, FALSE, (prefix + L".response").c_str());
    if (!mapping || !request || !response) return 4;
    auto shared = static_cast<SharedRequest*>(MapViewOfFile(mapping, FILE_MAP_ALL_ACCESS, 0, 0, sizeof(SharedRequest)));
    if (!shared) return 4;
    Plugin plugin;
    bool loaded = false;
    if (GetConsoleWindow()) fwprintf(stderr, L"LCD Smartie isolated plugin host (%d-bit)\n", int(sizeof(void*) * 8));
    for (;;) {
        DWORD wait = MsgWaitForMultipleObjects(1, &request, FALSE, INFINITE, QS_ALLINPUT);
        if (wait == WAIT_OBJECT_0 + 1) {
            MSG msg;
            while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) {
                if (msg.message == WM_QUIT) return 0;
                TranslateMessage(&msg);
                DispatchMessageW(&msg);
            }
            continue;
        }
        if (wait != WAIT_OBJECT_0) return 5;
        uint32_t id = shared->requestId, op = shared->operation;
        std::string result;
        shared->status = Success;
        try {
            if (shared->version != ProtocolVersion || shared->firstLength >= Capacity ||
                shared->secondLength >= Capacity) throw std::runtime_error("Invalid plugin protocol request");
            std::string first(shared->first, shared->firstLength);
            std::string second(shared->second, shared->secondLength);
            if (op == Health && !loaded) {
                if (first == "host")
                    result = "Protocol=" + std::to_string(ProtocolVersion) +
                             "\nArchitecture=" + (sizeof(void*) == 8 ? "x64" : "x86");
                else if (first == "bridge") result = ProbeBridge();
                else throw std::runtime_error("Unknown support health check");
            } else if (op == Load && !loaded) {
                if (GetConsoleWindow()) fwprintf(stderr, L"Loading %ls\n", Wide(first).c_str());
                plugin.Open(first);
                loaded = true;
            } else if (op == Close) {
                plugin.Shutdown();
            } else if (!loaded) throw std::runtime_error("Plugin not initialized");
            else if (op == Call) result = plugin.Invoke(shared->functionId, first, second);
            else if (op == Info || op == Demo) result = plugin.Describe(op == Demo);
            else if (op == Functions) result = plugin.AvailableFunctions();
            else if (op == Description) result = plugin.StructuredDescription();
            else if (op == Settings) result = plugin.GetSettings();
            else if (op == Configure) result = plugin.ConfigureSettings(first);
            else throw std::runtime_error("Invalid plugin operation");
        } catch (const std::exception& e) {
            shared->status = Failure;
            result = op == Configure ? "Plugin configuration failed" : e.what();
        } catch (...) {
            shared->status = Failure;
            result = "Unexpected plugin exception";
        }
        if (result.size() >= Capacity) {
            shared->status = Failure;
            result = "Plugin result exceeds protocol capacity";
        }
        if (GetConsoleWindow() && shared->status == Failure && op != Configure) fprintf(stderr, "%s\n", result.c_str());
        shared->resultLength = static_cast<uint32_t>(result.size());
        memcpy(shared->result, result.data(), result.size());
        shared->kind = plugin.kind;
        shared->refresh = plugin.refresh;
        shared->responseId = id;
        SetEvent(response);
        // Failed initialization may leave arbitrary partially initialized state.
        if (op == Close || (op == Load && !loaded)) break;
    }
    UnmapViewOfFile(shared);
    CloseHandle(mapping);
    CloseHandle(request);
    CloseHandle(response);
    return 0;
}
