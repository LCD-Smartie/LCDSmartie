# SmartieV2Native

This V2 reference project shows structured discovery and editable parameters for all supported parameter types. It also retains the original numbered functions, metadata and lifecycle contract.

Build: Open SmartieV2Native.sln in Visual Studio and build Release x64 or Win32.

Copy the DLL and matching TXT file into plugins, plus any generated .deps.json file for .NET 10. Select the plugin in Setup and choose Change case or Repeat indicator. The command builder pre-fills defaults and offers choices. The functions still accept ordinary $dll commands in previous releases.

See [V2 API reference](../../PLUGIN-V2.md). All new exports and functions are explained in the source.

## API version and requirements

- **V1 required:** Implement at least one numbered function with the two-string calling contract.
- **V1 optional:** Choose any other numbered functions, lifecycle hooks, refresh interval, developer/version metadata and demo help as needed.
- **V2 optional:** SmartieDescribe publishes structured descriptions. The V1 calling interface continues to execute every numbered function.

For the native contract, export the numbered functions with stdcall. For a V1-only plugin, omit SmartieDescribe and its native export. See the [complete API requirement table](../../PLUGIN-API.md). The source has matching inline labels.



## Optional named functions (V2, build 120+)

SmartieDescribe publishes stable aliases such as `echo`, `add` and `runtime`. Older versions can use the numbered V1 calls. In Setup, select a described function and enable **Use name** to insert the named form.

```text
$dll(SmartieV2Native,echo,Hello,LCD)
$dll(SmartieV2Native,1,Hello,LCD)
$dll(SmartieV2Native,add,12.5,7.5)
```

All existing function signatures and numeric commands retain their behavior. The alias is optional, case-insensitive and unique within the plugin. See the [V2 API reference](../../PLUGIN-V2.md).

The dedicated examples also publish `change_case` and `repeat_indicator`:

```text
$dll(SmartieV2Native,change_case,LCD Smartie,upper)
$dll(SmartieV2Native,repeat_indicator,true,3)
```


## Optional plugin settings (V2)

In Build 124 and later, select the plugin and click **Settings**. Change Example mode to upper, then click Save. Run:

```text
$dll(SmartieV2Native,7,,)
$dll(SmartieV2Native,setting_value,,)
```

The setting is saved in the selected Smartie INI and reapplied after a plugin restart. The two optional exports SmartieSettings and SmartieConfigure are explained directly in the source. The V1 interface and its functions are still supported. See [Plugin V2](../../PLUGIN-V2.md) for the settings protocol.


## Linked setting and argument override (build 130+)

Function8 demonstrates the optional default_setting field. Leave the first argument empty to follow the mode saved in Settings; supply normal or upper to override it for one call. The guided editor displays the effective default or override. The function resolves its own default for compatibility with older versions.

Default: $dll(SmartieV2Native,8,,)
Override: $dll(SmartieV2Native,8,upper,)
