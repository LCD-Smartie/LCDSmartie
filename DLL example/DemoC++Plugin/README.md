# C++ example

Builds **DemoC++Plugin.dll** for LCD Smartie (5.7.4.198; the legacy ABI is also usable by earlier versions).

## API version and requirements

- **V1 required:** Implement at least one numbered function with the two-string calling contract.
- **V1 optional:** Choose any other numbered functions, lifecycle hooks, refresh interval, developer/version metadata and demo help as needed.
- **V2 optional:** SmartieDescribe publishes structured descriptions. The V1 calling interface continues to execute every numbered function.

For the native contract, export the numbered functions with stdcall. For a V1-only plugin, omit SmartieDescribe and its native export. See the [complete API requirement table](../PLUGIN-API.md). The source has matching inline labels.

## Build

Open DemoC++Plugin.sln in Visual Studio 2022 or newer with Desktop development with C++. Select Release and x64 or Win32, then Build Solution.

Output: build/<platform>/Release/DemoC++Plugin.dll

Copy the compiled DLL and the matching DemoC++Plugin.txt help file into LCD Smartie's plugins directory. For modern .NET builds copy generated dependency files as needed. Select the plugin in Setup and insert a demo command.

## Functions

| Function | Behavior |
| --- | --- |
| 1 | Joins two strings |
| 2 | Adds two numbers using invariant decimal notation |
| 3 | Returns an inline custom LCD heart character |
| 4 | Increments a counter maintained by the plugin |
| 20 | Returns the language/runtime identification |

```text
$dll(DemoC++Plugin,1,Hello,LCD)
$dll(DemoC++Plugin,2,12.5,7.5)
$dll(DemoC++Plugin,3,,)
$dll(DemoC++Plugin,4,,)
$dll(DemoC++Plugin,20,,)
```

The example intentionally implements a sparse set of functions within the supported 1–20 range. Optional metadata, minimum refresh interval and lifecycle hooks are also implemented. See [Plugin API](../PLUGIN-API.md) for all signatures, ownership and compatibility information.



The optional SmartieDescribe export adds V2 function and parameter descriptions. See [Plugin V2 reference](../PLUGIN-V2.md).


## Optional named functions (V2, build 120+)

SmartieDescribe publishes stable aliases such as `echo`, `add` and `runtime`. Older versions can use the numbered V1 calls. In Setup, select a described function and enable **Use name** to insert the named form.

```text
$dll(DemoC++Plugin,echo,Hello,LCD)
$dll(DemoC++Plugin,1,Hello,LCD)
$dll(DemoC++Plugin,add,12.5,7.5)
```

All existing function signatures and numeric commands retain their behavior. The alias is optional, case-insensitive and unique within the plugin. See the [V2 API reference](../PLUGIN-V2.md).


## Optional plugin settings (V2)

In Build 124 and later, select the plugin and click **Settings**. Change Example mode to upper, then click Save. Run:

```text
$dll(DemoC++Plugin,7,,)
$dll(DemoC++Plugin,setting_value,,)
```

The setting is saved in the selected Smartie INI and reapplied after a plugin restart. The two optional exports SmartieSettings and SmartieConfigure are explained directly in the source. The V1 interface and its functions are still supported. See [Plugin V2](../PLUGIN-V2.md) for the settings protocol.
