# LCD Smartie plugin API

## Start here: V1 and V2 at a glance

V1 means the original numbered-function interface. V2 adds optional capabilities to that interface. A V1-only plugin can be very small, and a V2-capable plugin uses the same numbered functions. The API version is independent of the .NET runtime version.

| Function or contract | API | Required? |
| --- | --- | --- |
| At least one of function1 through function20 | V1 | **Required as a group.** Choose any one or more numbers. No particular number is mandatory. |
| Correct exported native symbol and two-string calling convention | V1, native | **Required** for each implemented callable function. |
| Public LCDSmartie class with public parameterless constructor | V1, managed | **Required**; the constructor may be implicit. Initialization code inside it is optional. |
| SmartieInit | V1, native | Optional initialization. |
| SmartieFini | V1 | Optional cleanup. |
| GetMinRefreshInterval | V1 | Optional; default 300 ms. |
| SmartieInfo | V1 | Optional developer/version metadata. |
| SmartieDemo | V1 | Optional embedded examples and help. |
| IDisposable.Dispose / C++/CLI destructor | V1, managed | Optional resource cleanup. |
| External DLL-name.txt help file | V1 | Optional. |
| SmartieDescribe | V2 | **Optional capability**; adds the guided function and parameter editor in build 118+. |
| SmartieSettings and SmartieConfigure | V2 | **Optional pair**; declares and applies per-INI plugin settings in build 124+. |

A native V1-only plugin omits SmartieDescribe and its export. A managed V1-only plugin omits the method. A V1-only plugin also omits SmartieSettings and SmartieConfigure. V2 settings can be adopted independently of SmartieDescribe. See the [settings contract](PLUGIN-V2.md#7-persistent-plugin-settings-build-124).

### Minimal V1-only plugin

Native C (the DLL can be called Minimal.dll):

```c
// V1 REQUIRED: at least one callable function, using the native ABI.
__declspec(dllexport) const char* __stdcall function7(
    const char* a, const char* b)
{
    return "Hello from V1"; // Constant storage remains valid for the host.
}
```

Managed C# (compile as a library called Minimal.dll):

```csharp
namespace Minimal
{
    // V1 REQUIRED: public class and public parameterless constructor.
    public class LCDSmartie
    {
        // V1 REQUIRED: at least one numbered function.
        public string function7(string a, string b)
        {
            return "Hello from V1";
        }
    }
}
```

Both can be called with `$dll(Minimal,7,,)`. The source contains the complete minimum contract. Add optional hooks only as needed. To enable the V2 guided editor, implement [SmartieDescribe](PLUGIN-V2.md) alongside the existing functions.

## Native ABI

Export functions as unmangled C symbols (the x86 stdcall decoration is also supported):

- function1 through function20: two NUL-terminated char pointers; return a NUL-terminated char pointer. Both parameters may be empty. Return storage must remain valid while the host copies the result. Never return pointers to stack variables or require the caller to free the buffer.
- SmartieInit(): void, optional initialization before calls.
- SmartieFini(): void, optional cleanup. The process may be terminated if a call times out or crashes, so resource cleanup must also tolerate termination.
- GetMinRefreshInterval(): signed 32-bit integer, milliseconds. Optional; default 300. Smartie also honors its configured refresh/cache interval.
- SmartieInfo(): char pointer, optional developer and version fields. Use LF-separated lines such as Developer: Name and Version: 1.0.
- SmartieDemo(): char pointer, optional LF-separated help and ready-to-insert examples. On each command line, text before the first dollar sign can explain the example.
- The worker supports up to 65,535 bytes per parameter or result. Native byte strings use the legacy encoding convention; ASCII is portable. Use UTF-8 for managed strings.
- Return a bracketed diagnostic such as [Exception: Expected two numbers] when appropriate. Smartie applies the configured LCD exception handling.
- Returned LCD commands, including $CustomChar and $Chr, can be evaluated by Smartie. Use LCD character slots carefully because plugin-defined chars can override other definitions.

Do not block the calling thread indefinitely. Current isolated hosts use a 10-second load timeout, 5-second call timeout, and bounded retry/restart. Direct compatibility mode exists for legacy native plugins; it has no worker isolation.

## Managed ABI

A public LCDSmartie class with a public parameterless constructor is required. The preferred full type name is <assembly-name>.LCDSmartie; a single public LCDSmartie class in another namespace is also supported.

- Required: one or more public string functionN(string a, string b), N from 1 to 20. Each individual N is optional.
- Optional public int GetMinRefreshInterval().
- Optional public string SmartieInfo() and SmartieDemo().
- Optional public void SmartieFini() and IDisposable.Dispose().
- Initialize resources in the constructor, the established managed lifecycle convention. Keep cleanup safe if both SmartieFini and Dispose are called.
- Metadata and function names/signatures are case-sensitive; use the exact spellings in these samples. Return strings, never unmanaged pointers.
- Dependencies should be copied beside the plugin or into its runtime dependency layout with the generated .deps.json. Only distribute dependencies the plugin actually needs.

Modern .NET libraries targeting net10.0 run in the new isolated .NET 10 worker. Earlier .NETCoreApp targets and .NET Standard 2.1 use the same runtime if their dependencies are compatible. .NET Framework and .NET Standard 2.0 retain the established Framework route. A modern library built for a higher runtime than the host may need a newer worker. Windows-specific shared-framework APIs (such as WPF/WinForms) require additional hosting support; the current worker targets the base .NET runtime.


See each language project for build and deployment instructions.

## Optional structured descriptions

LCD Smartie 5.7.4.198 supports optional SmartieDescribe metadata, including named function aliases. See [Plugin API V2](PLUGIN-V2.md) for the complete contract and examples.
