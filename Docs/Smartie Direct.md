# External Application Control

LCD Smartie allows other applications on the same PC to supply values and, with explicit permission, enable or disable screens and select themes. Choose Registry or JSON in Setup > Remote Data > External Application Control, enable the desired transport and click Apply. Both are disabled by default, with separate screen and theme permissions saved per INI.

## Using external values
Add `$(direct1)` to a screen line, using any number from 1 to 32. An external application writes the matching value to the registry or JSON file. Values can include LCD Smartie commands, such as `$Time(ss)`, which are evaluated through the usual bounded command parser. Use `$(directact)` as an action variable. `$(directscr)` and `$(directtheme)` expose the incoming commands.

## Registry transport

In Visual Basic:
```vb
SaveSetting("LCDSmartieDirect", "Lines", "1", "Hello from another application")
SaveSetting("LCDSmartieDirect", "Status", "Command", "1")
SaveSetting("LCDSmartieDirect", "Control", "Screen", "+5,-7")
SaveSetting("LCDSmartieDirect", "Control", "Theme", "2")
```

To read feedback from Visual Basic:

```vb
GetSetting("LCDSmartieDirect", "Feedback", "ThemeResult", "")
GetSetting("LCDSmartieDirect", "Feedback", "ScreenResult", "")
GetSetting("LCDSmartieDirect", "Application", "Folder", "")
```

To send a test value from a Windows batch file, copy the example below into Notepad and save it as `SmartieTest.bat`. Run it as your usual Windows user.

```bat
@echo off
reg add "HKCU\Software\VB and VBA Program Settings\LCDSmartieDirect\Lines" /v 1 /t REG_SZ /d "Hello from my app" /f
pause
```

With the supplied PowerShell example:
```powershell
.\SmartieDirect.ps1 -Text "Hello from another application"
.\SmartieDirect.ps1 -Line 2 -Text "Another value"
.\SmartieDirect.ps1 -Screens "+5,-7"
.\SmartieDirect.ps1 -Theme 2
.\SmartieDirect.ps1 -Theme 0
.\SmartieDirect.ps1 -Read
```

## Registry reference

Root: `HKEY_CURRENT_USER\Software\VB and VBA Program Settings\LCDSmartieDirect`.

| Subkey | Value | Meaning |
| --- | --- | --- |
| Lines | 1 through 32 | Text values |
| Status | Command | 0 or 1 action trigger; remains until changed |
| Status | GeneralCommand | Original plugin general command |
| Control | Screen | Enable/disable instructions (see below) |
| Control | Theme | 1–99 to hold a theme, 0 to release |
| Feedback | Enabled, AllowScreens, AllowThemes | Permission status |
| Feedback | Screen, Theme, ExternalTheme | Active screen/theme and external hold (0 if released) |
| Feedback | ScreenResult, ThemeResult | Accepted, rejected or released status |
| Feedback | LastCommand, Result, ValuesRead | Last command, outcome and timestamp when values were received |
| Application | Folder, Executable, Version, PID, Running, JsonInput, JsonFeedback | Discovery information, published even with external control disabled |

LCD Smartie polls the registry every 200 ms. All instances use the shared values, with independent INI permissions. The Application and Feedback keys reflect the instance that last published the respective values. The previous registry-based Direct plugin commands remain supported when external control is enabled. Existing legacy DLL installations may still load their original plugin.

### Screens
`+5` enables screen 5; `-5` disables screen 5; `+2,+4,-7` applies multiple changes; `+10-20` enables screens 10–20. Invalid commands are rejected as a whole. A changed command is applied once; existing values are processed when enabled or at startup. Manual changes take priority. Changes are runtime-only unless Save remotely enabled/disabled screens permanently is selected.

### Themes
A permitted nonzero theme selects a theme with enabled screens and holds it; the indicator shows the theme and screen numbers, for example 3 (ext) | 12. Zero releases the hold and restores the former theme. Manual theme selection or a manual screen selection in a different theme releases the external hold. Registry control clears the held Theme value if it still matches; repeated writes of that same value are ignored until the sender writes an explicit zero or a different theme. The JSON input remains supplied by its writer.

### Diagnostics
Open External control diagnostics to inspect the live registry data and feedback. Clear external values clears the shared input values and releases external theme control. Screen enable/disable changes already made remain in effect.

## JSON transport

Create `SmartieExternal.json` in the same local folder as LCDSmartie.exe. The Application registry key publishes the full paths as `JsonInput` and `JsonFeedback` even when external control is disabled. The JSON tab includes a how-to guide, Copy JSON example, Open folder and diagnostics.

Example (save as UTF-8):

```json
{
  "Lines": {
    "1": "Hello from JSON",
    "2": "$Time(ss)"
  },
  "Status": {
    "Command": 0
  },
  "Control": {
    "Screen": "",
    "Theme": 0
  }
}
```

The section and field names reflect the registry structure. Line keys are strings from "1" to "32". Values may be JSON strings, numbers or booleans. The action trigger is 0 or 1. Screen and theme commands follow the same formats and permissions as Registry, including per-transport permanent screen changes and manual overrides.

**Both transports** can be enabled simultaneously. For the shared screen commands, explicitly present JSON fields take priority over Registry fields, including empty strings. Missing JSON fields fall back to Registry values when Registry is enabled. Existing legacy screen expressions `$Direct(1)` and `$dll(direct,1,,)` also resolve supplied JSON values; `$Direct(1)` retains its original literal-text behavior. Otherwise the value is empty (0 for the action or theme). Registry and JSON screen/theme commands are processed independently. The latest accepted theme command owns the hold; if both change in the same polling cycle, JSON is processed last. A release only releases the hold owned by that transport. Manual theme selection suspends the hold until a changed theme command arrives.

### File handling and feedback

LCD Smartie polls the input file every 200 ms. The file is a complete snapshot, so missing keys are removed from the JSON values. Existing values apply on startup after permissions are enabled. Deleting the input file clears the JSON values and releases its theme hold, without altering Registry values. Malformed, incomplete, locked, inaccessible or oversized input retains the last valid snapshot and reports its status. The file is limited to 1 MiB, individual values to 64 KiB, and JSON nesting to 16 levels.

The installation must be on a writable local folder for applications to write the input and LCD Smartie to write feedback. If access is denied, use the JSON diagnostics to inspect the error. No administrator rights are needed for a folder already writable by the current user. Avoid remote network paths for this transport.

External writers should create a temporary file in the same folder and atomically replace the input file after writing all the data. Readers and writers should allow shared access where possible. LCD Smartie writes `SmartieExternal.feedback.json` atomically and never writes to the input file during ordinary polling. Feedback includes permission flags, active screen/theme, external theme hold, last command and result, input status, values read timestamp, process and configuration information. Feedback is an optional channel, with string-valued fields matching the registry feedback names. When several instances use the same installation, they share the input and feedback files; feedback reflects the last instance to update it.

Example feedback:

```json
{
  "Enabled": "1",
  "Running": "1",
  "Screen": "3",
  "Theme": "2",
  "ExternalTheme": "2",
  "ThemeResult": "Accepted",
  "InputStatus": "Ready - valid JSON"
}
```

The JSON diagnostics show the input and feedback paths, access status, incoming values and command results. Clear external values replaces the JSON input with an empty set of values and zero action/theme. This releases its theme hold. Screen statuses already changed remain in effect. The Registry diagnostics clear only registry input values.
