# LCD Smartie 5.7

<p align="center"><img src="Docs/logo1.png" width="180" alt="LCD Smartie logo"></p>

**Bring your PC's information to life on a character LCD, desktop display or compatible remote display.**

**Current release 5.7.4.202 · 64-bit Windows**

LCD Smartie is a free, open-source Windows application that lets you build your own live information displays. Show system performance, network activity, clocks, weather, audio levels, plugin data and messages from other applications. Combine text, live values, custom characters and progress bars into screens suited to your hardware.

The 5.7 release is a **64-bit Windows (x86-64) application** for modern systems, with a redesigned Setup interface, improved reliability and expanded display and plugin capabilities. Legacy screen commands, configuration files and compatible plugins remain supported, including older plugins through dedicated 32-bit and 64-bit workers. Choose a display driver compatible with the 64-bit application and your hardware.

[**Download LCD Smartie 5.7**](https://github.com/LCD-Smartie/LCDSmartie/releases/latest) · [Getting started](#getting-started) · [Screenshots](Docs/Screenshots.md) · [Documentation](Docs/README.md) · [Community forums](https://lcdsmartie.org/forums)

![Aurora skin preview with LCD information display](release-dir/skins/Aurora/SkinPreview.png)

## What can you do with LCD Smartie?

- Create a PC monitoring display with CPU, memory, disk, network and Windows performance counter data.
- Build multiple screens, organize them into named themes and select how long each screen appears, how text moves and how transitions look.
- Preview your screens in Setup, with live values, scrolling and custom LCD characters.
- Design graphics for character LCDs, including symbols, icons and animated meters, using the built-in character editor and progress bar commands.
- Extend the available information with plugins, and use actions to respond automatically to changing values or supported hardware buttons.
- Run independent instances for several displays, share a rendered display across a local network, or accept data from other applications on the same PC.
- Personalize the main window with skins, including artwork designed for the larger 2x display mode.

![LCD Smartie 5.7 screen editor with a live system monitor preview](Docs/screenshots/screen-editor.png)

## Getting started

1. Download the latest 64-bit release ZIP, extract it to a writable folder and run `LCDSmartie.exe`.
2. Open **Setup → LCD Settings**. Select the driver for your display and set its dimensions and connection parameters. You can also use the included desktop display driver if you have no physical LCD.
3. Open **Screens**. Choose a screen, enable it, and type the text or data you want to show. The side tabs and quick command finder help you insert commands without memorizing their syntax.
4. Check the **Live LCD preview** and adjust scrolling, alignment, transitions and display timing. Click Apply when ready, or OK to save and close Setup.

For an existing installation, close LCD Smartie and back up your INI, skins, drivers and plugins before updating. Keep the companion executable files, `PluginBridge` and `RemoteDisplay` folders together with the application.

## LCD Smartie terminology

| Term | What it means |
| --- | --- |
| **Display / LCD** | The physical character display or desktop/remote display that presents your information. |
| **Driver** | The component connecting LCD Smartie to a particular device or display type. Select it in LCD Settings. |
| **Screen** | One numbered page of information, made up of configurable text lines and optional custom characters. |
| **Theme** | A numbered group of screens that can be selected as a collection. Themes organize the displayed content. |
| **Skin** | The artwork and colors of the application's main window, including buttons and display appearance. |
| **Built-in command** | An expression that produces live data or formats text, such as `$SysCPUUsage`, `$Time(hh:nn:ss)` or `$Bar3(...)`. |
| **Plugin** | An extension that provides additional values or functions. Plugins are called from screen lines or actions with `$dll(...)`. |
| **Custom character (char)** | A small programmable LCD glyph drawn in the character editor. It can represent a symbol or part of a graphic. |
| **Action** | An automatic rule that evaluates a value and runs a command when its condition is met. |
| **INI configuration / instance** | A saved profile containing independent settings and screens. Several running copies can each use a different INI. |

## Built-in commands and screen lines

Screen lines can contain ordinary text mixed with commands. LCD Smartie evaluates the commands and replaces them with their current values. Select categories such as **Sysinfo**, **Net Stats**, **Misc.** or **Perf** on the side of Setup, or search for a command using the quick finder.

For example, try these four lines on a 40-character, four-row display:

```text
CPU $SysCPUUsage% $Fill(10)$Bar3($SysCPUUsage,100,26)
MEM $MemU%% $Fill(10)$Bar3($MemU%,100,26)
Date $Time(dd/mm/yyyy)
Time $Time(hh:nn:ss)
```

`$SysCPUUsage` displays CPU utilization, `$MemU%` displays memory usage, `$Time(...)` formats the clock, `$Fill(10)` aligns the following content and `$Bar3(current,total,length)` draws a progress bar. Ten additional bar styles, `$Bar1` through `$Bar10`, complement the original `$Bar` command. LCD Smartie supports nested expressions, live performance counters, stored values, arithmetic and text formatting.

## Custom characters

Open **Char editor**, then draw or erase pixels in the 5 × 8 grid. Click and drag to create your symbol, or select an existing saved character and adapt it. The editor includes clear, invert, mirror and undo/redo controls.

- **Saved chars** — a reusable library of 32 designs.
- **Global chars** — eight display slots available across all screens.
- **Screen char slots** — eight slots specific to the selected screen. A screen definition takes precedence over the same global slot.

Choose a destination and save the drawing. To put the character on a screen, assign it to a screen slot and use **Save + Insert** or **Insert char**. The first programmable slot is referenced by `$Chr(0)`. Advanced users can also define inline characters. LCD hardware generally supports up to eight programmable characters at once, shared by custom glyphs and compatible bars or plugins.

![Custom character editor and saved, global and screen slots](Docs/screenshots/custom-characters.png)

## Plugins — more information for your displays

Plugins extend the program with extra data and capabilities. Copy compatible plugin files to the `plugins` folder, or explore the included plugins in Setup. Select a plugin to see its available functions and examples. V2 plugins can provide guided function selection, descriptive argument fields, named function calls and saved per-INI settings. Configure preferences such as a weather location once, then insert commands into your screen lines.

For example, `$dll(wttr,1,,temp)` returns a weather temperature using the configured default location, and `$dll(vu,1,,)` returns the Windows playback peak level. An example can be inserted directly and adjusted using the argument fields. Existing numbered `$dll` commands remain supported for V1 and V2 plugins.

| Included V2 plugin | What it provides |
| --- | --- |
| **wttr** | Weather, temperature and local conditions. |
| **VU** | Audio playback peak levels for sound meters. |
| **CodexUsage** | Codex account usage limits and session statistics. |
| **AntigravityUsage** | Antigravity usage information. |

The Weather and VU plugins use .NET Framework 4.8. The CodexUsage and AntigravityUsage plugins require the matching .NET 10 Runtime and their configured services or accounts. The plugin manager also helps diagnose support files and plugin health.

![Plugin manager with V2 function descriptions, argument controls and examples](Docs/screenshots/plugins.png)

## Advanced features

### Actions and automation

Actions let you connect a live value to a behavior. In **Setup → Actions**, add an action, enter a variable or plugin command, choose a comparison and target value, and select what should happen when the condition is met. For example, `$SysCPUUsage > 80` can run `GotoScreen(2)` to show a CPU warning screen. Select Auto, Number or Text comparison according to the returned value. Rules are evaluated from top to bottom and can be reordered. Live values, condition status and the filterable action log help you test and diagnose rules. By default applied actions pause while Setup is open, with an option to run them during testing.

![Action editor with example conditions and commands](Docs/screenshots/actions.png)

### Remote Data and external applications

In **Remote Data**, choose how LCD Smartie exchanges information:

- **External Application Control** — other applications on the same PC can write values through the Windows Registry or a local JSON file. Use `$(direct1)` through `$(direct32)` in screen lines or actions. Optional permissions allow an application to enable or disable screens and select themes. [External application control guide](Docs/Smartie%20Direct.md)
- **Remote Display Sharing** — one LCD Smartie instance shares its rendered display and another instance receives it. Discovery and a secure connection code simplify pairing. Text, glyph definitions and backlight state are mirrored, with automatic reconnection and optional local fallback. [Display sharing guide](Docs/Remote%20Display%20Sharing.md)

![Remote Data controls for local external applications and display sharing](Docs/screenshots/remote-data.png)

### Multiple displays and reliable configurations

Use separate shortcuts to the same executable with different `-config` arguments, for example `LCDSmartie.exe -config "Office.ini"` and `LCDSmartie.exe -config "Workshop.ini" -hide`. Each instance keeps its own configuration. The Startup/Shutdown tab includes guidance for other startup arguments. For network monitoring, stable adapter and IP address numbers keep your commands targeting the intended interface. The Tools tab provides configuration backups, recovery, diagnostics and skin integrity checks.

## Skins and appearance

Choose a skin in **Program Settings → Appearance**, and enable **Double window size** under Window and title for the larger main display. The release includes eight skins, including Aurora and PositiveLine with their own native 2x artwork. Existing skin files can be used, with automatic scaling and fallback support. See [skin artwork and compatibility](Docs/2x%20Skin%20Artwork.md) to create or adapt your own skin.

![PositiveLine skin preview](release-dir/skins/PositiveLine/SkinPreview.png)

## What's new in 5.7

- 64-bit Windows release with modernized plugin hosting and legacy compatibility.
- Refined, resizable Setup interface, customizable screens and themes, live LCD preview and command search.
- Display core supports up to 32 rows × 100 characters, subject to driver and device limits.
- Pixel-based custom character editor, 32 saved designs and ten additional bar styles.
- Live action conditions, rule ordering and filtered event logs.
- Stable network adapter/IP mapping and friendly performance counter selection, aliases and conversions.
- V2 plugin descriptions, named calls and per-configuration settings.
- Local Registry/JSON integration and secure remote display mirroring.
- Safer INI loading, recovery, backups, diagnostics and display reconnection.
- Larger window mode, new skins and improved multi-monitor placement.

[Version history](Docs/VersionChanges.md) · [Full change details](Docs/Development%20Changes.md)

## Documentation and support

- [Documentation index](Docs/README.md) and [Setup screenshots](Docs/Screenshots.md)
- [Startup arguments and multiple instances](Docs/Startup%20and%20Multiple%20Instances.md)
- [Network adapter and IP address management](Docs/Network%20Adapter%20Mapping.md)
- [External application control](Docs/Smartie%20Direct.md) and [remote display sharing](Docs/Remote%20Display%20Sharing.md)
- [Plugin developer guide V1](Docs/PLUGIN-API.md) and [V2](Docs/PLUGIN-V2.md), with [example projects](https://github.com/LCD-Smartie/LCDSmartie/tree/master/DLL%20example)
- [Build instructions](https://github.com/LCD-Smartie/LCDSmartie/blob/master/Docs/BUILDING.txt)

Report bugs through [GitHub Issues](https://github.com/LCD-Smartie/LCDSmartie/issues). Include your Windows version, LCD Smartie version, display driver and reproduction steps. Use Setup → Tools to copy a diagnostic report, reviewing it for private information before sharing. Join the [LCD Smartie community forums](https://lcdsmartie.org/forums) for help, suggestions and discussion.

Originally created by **BasieP**, LCD Smartie continues through the work of its core developers, contributors and community. The 5.7 development work is led by **Nikos Georgousis (Limbo)**, building on the work of previous developers and supporters. The application is distributed under the [GNU General Public License](LICENSE), with bundled components retaining their applicable licenses.
