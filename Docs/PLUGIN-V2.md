# LCD Smartie Plugin API V2

**Current capabilities: structured function and parameter descriptions (build 118), API filters (build 119), and optional named function calls (build 120).**

## What this feature does

A plugin can tell LCD Smartie what its functions do, what each argument means and which values are appropriate. The Plugins tab displays a function selector, a short description and up to two parameter fields. For example, a weather plugin could describe a city name and a temperature unit. The user can choose the desired unit and insert the generated command directly into a screen or action.

The existing Insert button is used in the normal way. The existing usage examples are still accessible. Plugins with no structured information continue to show their traditional help and behave as before.

The original plugin functions are the execution interface. Structured descriptions are optional information alongside those functions. A plugin that implements the new method can still be distributed to users of older LCD Smartie releases.

## V1 versus V2

SmartieDescribe is the optional V2 entry point introduced in build 118. Build 120 extends its JSON format with optional function aliases. The required V1 contract remains at least one numbered callable function, plus the required native calling convention or managed class/constructor.

Functions 5 and 6 in the V2 showcase are ordinary V1 callable functions with V2 descriptions. Their choice, Boolean and integer values still arrive as two strings. Every plugin can omit SmartieDescribe, while retaining any numbered function or V1 optional hook.

The [V1 contract and minimum examples](PLUGIN-API.md) list each required and optional entry point.

## 1. SmartieDescribe

SmartieDescribe is a new optional metadata function. It takes no parameters and returns a UTF-8 JSON string describing the plugin's numbered functions.

### Native DLL (C, C++, Delphi, Rust)

C/C++ signature:

```cpp
extern "C" __declspec(dllexport)
const char* __stdcall SmartieDescribe(void);
```

For C, omit extern "C". Native x86 stdcall-decorated exports are accepted, as are undecorated exports. The returned NUL-terminated pointer must remain valid while the host copies the result. A constant string, static buffer or thread-local buffer is suitable. The caller does not free this pointer.

Delphi / Free Pascal:

```pascal
function SmartieDescribe: PAnsiChar; stdcall;
```

Include SmartieDescribe in the library exports list.

Rust:

```rust
#[no_mangle]
pub extern "system" fn SmartieDescribe() -> *const std::ffi::c_char
```

Store the string in durable C-compatible storage before returning its pointer.

### Managed DLL (.NET Framework and .NET 10)

Use the existing public LCDSmartie class with the exact public method:

```csharp
public string SmartieDescribe()
{
    return "{\"api\":2,\"functions\":[]}";
}
```

VB.NET uses Public Function SmartieDescribe() As String. C++/CLI uses String^ SmartieDescribe(). The managed host copies the returned string as UTF-8.

The method is called during plugin selection/discovery. It should return quickly, avoid network calls and state changes, and use only data required to describe the functions. The existing worker timeout and crash recovery apply. It can return an empty string when structured descriptions are unavailable.

## 2. JSON format

A complete example showing a function that converts text case:

```json
{
  "api": 2,
  "functions": [
    {
      "id": 5,
      "alias": "change_case",
      "name": "Change case",
      "description": "Convert text to uppercase or lowercase.",
      "parameters": [
        {
          "name": "Text",
          "type": "text",
          "description": "Text or LCD Smartie expression to convert.",
          "default": "LCD Smartie",
          "required": true
        },
        {
          "name": "Case",
          "type": "choice",
          "description": "Choose uppercase or lowercase.",
          "default": "upper",
          "choices": ["upper", "lower"]
        }
      ]
    }
  ]
}
```

The generated command from these defaults is:

```text
$dll(SmartieV2Managed,5,LCD Smartie,upper)
```

### Root and function fields

| Field | Type | Required for V2? | Meaning |
| --- | --- | --- | --- |
| api | Integer | Required | Must be 2 for the current format. |
| functions | Array | Required | Descriptions of implemented functions. At least one valid description enables the editor. |
| id | Integer | Required | Actual numbered function 1 through 20, e.g. 5 for function5. |
| alias | String | Optional (build 120+) | Stable, case-insensitive name for calling the numbered function. |
| name | String | Optional, recommended | Friendly name; falls back to Function N. |
| description | String | Optional, recommended | Explanation displayed below the selected function. |
| parameters | Array | Required per described function | Zero, one or two parameter objects in argument order. An empty array indicates no arguments are needed. |

A partial description can cover only selected functions. Smartie checks the IDs against function discovery and offers a generic two-field entry for any remaining available functions. Duplicate IDs use the first valid description. IDs not implemented by the DLL are ignored.

### Parameter fields

| Field | Type | Required? | Meaning |
| --- | --- | --- | --- |
| name | String | Optional, recommended | Friendly argument label; falls back to Parameter N. |
| type | String | Optional, recommended | text, number, integer, boolean or choice; falls back to text. |
| description | String | Optional, recommended | Explanation in the parameter's tooltip. |
| default | String | Optional | Initial value in the editor; defaults to empty. |
| required | Boolean | Optional | A true value adds an asterisk and reminder for an empty field. |
| unit | String | Optional | Display unit beside the parameter name, such as seconds or MB. |
| choices | Array of strings | Optional; recommended for choice type | Predefined strings for the editable selection list. |

All default and choice values are strings, even for numeric or boolean arguments. The actual plugin ABI continues to pass exactly two strings. An unused parameter is passed as an empty string. A default is an editor convenience; a hand-written command can supply different values or empty strings.

### Parameter types

- text — free text or an expression, for example Hello or $Time(hh:nn).
- number — a decimal value, for example 12.5. The plugin decides its accepted numeric format.
- integer — a whole number, for example 3.
- boolean — the editable list offers true and false.
- choice — the editable list offers the strings the plugin publishes, such as upper and lower.

Numeric and integer types identify expected input in the editor. Boolean and choice types provide selection lists, and the fields remain editable so users can supply LCD Smartie expressions. The plugin must validate the evaluated strings and enforce its own accepted ranges, formats and permitted values. The required flag is a reminder, so a valid empty value or expression can still be deliberately inserted.

For example, the V2 showcase uses an integer parameter called Repetitions with unit "times." The function checks that its value is between 1 and 8.

## 3. Named function calls (build 120)

A plugin developer can give each numbered function a stable, machine-readable name. Users can write a more descriptive command and keep using the same two-string argument convention.

### The optional alias field

Publish an alias in each desired function's SmartieDescribe JSON entry. For example:

```json
{
  "api": 2,
  "functions": [
    {
      "id": 5,
      "alias": "change_case",
      "name": "Change case",
      "parameters": [
        {"name": "Text", "type": "text", "default": "LCD Smartie"},
        {"name": "Case", "type": "choice", "choices": ["upper", "lower"], "default": "upper"}
      ]
    }
  ]
}
```

With a plugin named SmartieV2Managed, these commands call the same numbered function5 and return the same result:

```text
$dll(SmartieV2Managed,change_case,LCD Smartie,upper)
$dll(SmartieV2Managed,5,LCD Smartie,upper)
```

### Developer requirements

| Rule | Explanation |
| --- | --- |
| Optional metadata field | Omit alias entirely for a function that only needs numbered calls. |
| Stable identifier | 1-48 ASCII characters, first character a letter, subsequent characters letters, digits or underscore. |
| Case-insensitive | echo, Echo and ECHO identify the same alias. Lowercase names are recommended. |
| Unique per plugin | Names are scoped to one DLL. Duplicate case-insensitive aliases are disabled for all conflicting entries. Invalid aliases are ignored. |
| Actual numbered function | The published id must match a callable function1 through function20. |
| Display label | The existing name field remains the friendly UI label and may include spaces. The alias is a stable identifier for commands. |
| Existing numeric calls | All integer calls, including the historic function 0 mapping to function10, remain supported. |

An unknown alias produces a normal plugin diagnostic and is handled by the user's exception-display setting. The existing function ID is never guessed from display text.

The alias map is discovered from SmartieDescribe and the actual available functions, then cached for the current plugin worker generation. A plugin restart or failure invalidates the mapping. Metadata should remain stable while the plugin is loaded. A valid alias resolves to its numeric ID before execution and result caching, so numeric and named calls share the same semantics, including refresh intervals and per-screen occurrence tracking.

Screen editing, live preview, action conditions and plugin calls in action commands support aliases. Preview uses cached descriptions and values until Refresh plugins is requested. It will not start a plugin merely to resolve a name in an ordinary preview.

### In Setup

The function selector shows the available alias alongside the normal numbered function and friendly label. **Use name** appears when the selected function has a valid alias. It is unchecked initially to preserve the numbered command insertion workflow. Enable it when you want to insert a named command. The existing Insert button, parameter fields and examples list still apply.

V1 and earlier V2 plugins can omit the alias field. Their numbered commands, descriptions, refresh intervals and help continue working. A named command itself requires build 120 or newer; use its numeric equivalent when exchanging screens with older releases. The same DLL supports both forms because the plugin entry points retain exactly the same ABI.

## 4. Using the Plugins tab

### Finding V1 and V2 plugins (introduced in build 119)

Every detected plugin in the list displays its API classification beside its filename:

- **V1** — the original plugin API; no compatible SmartieDescribe entry point was detected.
- **V2** — a compatible SmartieDescribe export or managed method was detected. V2 plugins retain the V1 numbered-function calling contract.
- **?** — API classification is uncertain, for example when a managed method may be inherited from an external assembly.

Both V1 and V2 checkboxes beside Search are initially enabled. Clear V1 to see V2-capable plugins, or clear V2 to see V1-only plugins. Search applies together with these filters. Unclassified files are visible when both are enabled. Supporting libraries remain governed by the existing Show supporting libraries option.

The list uses passive DLL export and managed metadata inspection, without executing the plugins. Selecting a plugin retrieves its actual structured description. A plugin that declares V2 but provides invalid metadata will still fall back to its classic examples and callable functions. An initially unclassified plugin is identified as V2 when a valid description is retrieved.


1. Select an installed V2 plugin.
2. Select a function by its number and name.
3. Read the short description and hover over the fields for further help.
4. Type values, choose an option or enter a Smartie expression.
5. Check the generated $dll command at the bottom of the pane and click Insert.

The parameter section is shown only when valid V2 information is available. The classic examples list remains underneath and can still be used to insert any existing example. Changing a function or its parameters selects the generated command again.

The existing $dll grammar uses commas outside parentheses as separators. For a literal comma, use $Chr(44). Nested commands such as $dll(other,1,,) are accepted as arguments. The editor indicates unbalanced parentheses or a raw argument separator and avoids producing a broken command.

## 5. Compatibility and error handling

- Native x86/x64, .NET Framework x86/x64 and the .NET 10 workers support SmartieDescribe.
- Legacy function1 through function20, $dll syntax, managed and native lifecycle, refresh interval, SmartieInfo, SmartieDemo and TXT help continue to work.
- Existing plugins need no changes. The new method is entirely optional.
- Invalid JSON, an unknown API version, empty descriptions, or failure of the optional metadata request falls back to the existing plugin presentation.
- An older plugin host that does not understand the optional description request can still run existing functions. Install all companion files from the same build to use the new editor.
- The metadata response is limited to 65,535 UTF-8 bytes and JSON nesting to 32 levels. Function/parameter names, descriptions and defaults have display length limits; up to 32 safe choice entries per parameter are displayed.
- Metadata is advisory. It never changes evaluation, storage in INIs, caching or the actual function signature.

## 6. Examples

- [Independent V2 example projects](../DLL%20example/Plugin%20V2%20examples/README.md) — fully commented native C and managed C# projects featuring every parameter type.
- [All language projects](../DLL%20example/README.md) — Delphi, C, C++, Rust, C#, VB.NET and C++/CLI include SmartieDescribe in their existing projects.
- [Original plugin API](PLUGIN-API.md) — legacy ABI, lifecycle, functions and runtime details.

### Development history

| Build | Added capability |
| --- | --- |
| 118 | Optional SmartieDescribe, V2 JSON function and parameter descriptions, compact Setup command builder, compatibility fallback, updated example projects. |
| 119 | Passive V1/V2 indicators and combined API/search filters in the Plugins tab. |
| 120 | Optional stable named function aliases, named $dll commands for screens/actions, generation-aware alias resolution and the Use name option. |
| 121 | Named action callback diagnostics are reported as command errors in the action log. |

This reference will be extended as new V2 capabilities are implemented. The API version and field definitions allow future additions while preserving numbered function calls.
