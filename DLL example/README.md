# LCD Smartie plugin development examples

## Choose your starting point

- [V1 minimum contract and optional features](PLUGIN-API.md) — start here if you are new to plugin development. It contains complete minimal C and C# source examples.
- [V2 structured descriptions and plugin settings](PLUGIN-V2.md) — add these optional capabilities to an existing V1 plugin.
- [Dedicated V2 showcase projects](Plugin%20V2%20examples/README.md) — demonstrate all current parameter types.

The source of every current project labels [V1 REQUIRED], [V1 CALLABLE], [V1 OPTIONAL] and [V2 OPTIONAL]. A plugin needs at least one numbered function. SmartieDescribe is an optional V2 method. SmartieSettings and SmartieConfigure are a separate optional pair that stores settings per INI and restores them on restart. All numbered functions retain the V1 signature.

Each directory is an independent, build-ready project with source code, a README and a Smartie-compatible help text file. The examples share the same small set of demonstration functions.

| Language | Project |
| --- | --- |
| Delphi / Free Pascal | [Delphi demo plugin](Delphi%20demo%20plugin/README.md) |
| Native C++ | [DemoC++Plugin](DemoC++Plugin/README.md) |
| C# (.NET Framework / .NET 10) | [csharpplugin](csharpplugin/README.md) |
| VB.NET (.NET Framework / .NET 10) | [vbdotnetplugin](vbdotnetplugin/README.md) |
| C++/CLI (.NET Framework) | [vcppdotnetplugin](vcppdotnetplugin/README.md) |
| Native C | [C demo plugin](C%20demo%20plugin/README.md) |
| Rust | [Rust demo plugin](Rust%20demo%20plugin/README.md) |

[Current plugin API and compatibility](PLUGIN-API.md)

Earlier source and project versions remain in the repository history.

## Plugin API V2

See [structured function and parameter descriptions](PLUGIN-V2.md) and [the V2 example projects](Plugin%20V2%20examples/README.md).
