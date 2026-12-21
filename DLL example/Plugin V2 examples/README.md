# Plugin V2 examples

- [Managed V2 example](Managed%20V2%20example/README.md) (C#, Framework 4.8 and .NET 10)
- [Native V2 example](Native%20V2%20example/README.md) (C, x86/x64)

Both implement the same functions, including choice, boolean and numeric/text parameters. The source explains how SmartieDescribe works and how to keep old $dll commands compatible.

[Plugin V2 API reference](../PLUGIN-V2.md)

The showcase's numbered functions (including function5 and function6) are V1 callable functions. SmartieDescribe is an optional V2 entry point. Both projects also demonstrate the optional SmartieSettings and SmartieConfigure pair with function7. Function8 demonstrates the optional default_setting link and per-command overrides. The managed showcase demonstrates all seven settings types, including masked credentials and file selection. The source labels each category, explains the required fields for structured descriptions, and shows how to omit V2 support.
