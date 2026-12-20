# SmartieV2Managed

This V2 reference project shows structured discovery and editable parameters for all supported parameter types. It also retains the original numbered functions, metadata and lifecycle contract.

Build: dotnet build SmartieV2Managed.csproj -c Release

Copy the DLL and matching TXT file into plugins, plus any generated .deps.json file for .NET 10. Select the plugin in Setup and choose Change case or Repeat indicator. The command builder pre-fills defaults and offers choices. The functions still accept ordinary $dll commands in previous releases.

See [V2 API reference](../../../Docs/PLUGIN-V2.md). All new exports and functions are explained in the source.

## API version and requirements

- **V1 required:** Implement at least one numbered function with the two-string calling contract.
- **V1 optional:** Choose any other numbered functions, lifecycle hooks, refresh interval, developer/version metadata and demo help as needed.
- **V2 optional:** SmartieDescribe publishes structured descriptions. The V1 calling interface continues to execute every numbered function.

For the managed contract, provide a public LCDSmartie class with a public parameterless constructor. For a V1-only plugin, omit SmartieDescribe. See the [complete API requirement table](../../../Docs/PLUGIN-API.md). The source has matching inline labels.



## Optional named functions (V2, build 120+)

SmartieDescribe publishes stable aliases such as `echo`, `add` and `runtime`. Older versions can use the numbered V1 calls. In Setup, select a described function and enable **Use name** to insert the named form.

```text
$dll(SmartieV2Managed,echo,Hello,LCD)
$dll(SmartieV2Managed,1,Hello,LCD)
$dll(SmartieV2Managed,add,12.5,7.5)
```

All existing function signatures and numeric commands retain their behavior. The alias is optional, case-insensitive and unique within the plugin. See the [V2 API reference](../../../Docs/PLUGIN-V2.md).

The dedicated examples also publish `change_case` and `repeat_indicator`:

```text
$dll(SmartieV2Managed,change_case,LCD Smartie,upper)
$dll(SmartieV2Managed,repeat_indicator,true,3)
```
