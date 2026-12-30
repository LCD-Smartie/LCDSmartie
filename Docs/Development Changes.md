# LCD Smartie 5.7.4.202

The stable 5.7 release is version 5.7.4.202. It consolidates RC1 (5.7.4.198), RC2 (5.7.4.199) and RC3 (5.7.4.201), with current documentation, screen examples and the official versioned build. The following sections describe the accumulated changes since 5.6.

## RC3 — visual refinements and startup fix

- Native Setup and secondary dialog controls use consistent section headings, typography and restrained accent colors. Existing LCD fonts and skin artwork are preserved.
- The active screen line and its number are highlighted together. The LCD preview has a softer surround and clearer refresh and insertion controls.
- Plugin function, argument, example and command sections have clearer visual hierarchy. The action editor uses a shared palette for live values, triggered, cleared, error and inactive states, retaining native selection highlighting.
- Remote Data, Tools and the action log share status colors and LED indicators. Network, performance, plugin, filter, proxy, character-editing and other secondary dialogs use consistent section styling.
- The styling helper was corrected after an invalid class cast in development build 200. Build 201 accesses published font properties on the actual native control class and safely skips unsupported properties. Release-style runtime class-cast checks were enabled during the subsequent startup, Setup-tab and secondary-dialog regression tests.
- The complete 64-bit RC3 inspection package retains the RC2 drivers, eight skins and four functional V2 plugins. Demo screens display 5.7.4.201.

## RC2 — interface refinements

- The Remote Data Registry and JSON how-to and diagnostic buttons align with the bottom row of display sharing controls.
- Startup/Shutdown includes an explanation of the administrator relaunch option and a full-width multi-instance guide with shortcut examples and command-line arguments. See [startup and multiple instances](Startup%20and%20Multiple%20Instances.md).
- The shared Insert button now displays a right arrow.
- Aurora has refreshed normal-size and 2x logo artwork and a revised icon.
- Network Adapter Manager distinguishes saved Smartie assignments from detected Windows interfaces, groups the assignment controls by purpose and explains filters, stable numbers and saving. IP Address Manager explains address slots, fixed IP and DHCP modes, and preferred IP commands. See [network adapter mapping](Network%20Adapter%20Mapping.md).
- Both the minimum 1240 × 650 and larger 1500 × 800 Setup layouts were checked for text fit, bottom alignment and control bounds. Both network manager dialogs were checked without saving test mappings. The published RC1 distribution supplied eight skins and four functional V2 plugins, retained in RC2.

## Configuration and reliability

- Quoted `-config` paths are supported alongside existing startup arguments. A genuinely new INI can be created without manual file copying. Missing or damaged established configurations offer recovery from available backups for that configuration. Damaged files are preserved.
- Configuration writes use a temporary file in the same directory and atomic replacement. Backups are scoped to the active INI, and failed or invalid configurations must be kept out of the known-good backup flow. Tools provides backup management, automatic backup settings, size information and diagnostic reports.
- Setup stages screen, character, account and other configuration changes until Apply or OK. Cancel discards pending edits. Explicit Save operations in independent managers retain their own behavior. Contrast and brightness can preview live, with canceled changes restored. Skin selection takes effect on Apply.
- Failed configuration saves restore the previous applied settings. Invalid timing, transition, enumerated and saved glyph values are bounded. Older transition keys remain supported.
- Provider failures recover without permanently ending their worker. Nested command and plugin result evaluation is bounded. LCD exception display can show, replace or hide diagnostic messages.

## Screens, display and actions

- Up to 99 screens and themes, optional names, combined search and theme filters, quick screen buttons and a searchable command finder. Screen and theme numbers continue to work in existing commands and INIs.
- Custom dimensions support 1–32 rows and 1–100 characters per row in the core. Physical display driver and device limits still apply. The editor and live LCD preview adapt to the selected dimensions. Older skins can repeat available row artwork to support larger displays.
- Live preview displays evaluated data and supports plugin refresh, zoom, scrolling, continuation and alignment. The main LCD emulator can display the same character pixel patterns.
- Mouse drawing and drag-and-drop custom character assignment, 32 saved designs, eight global character slots and eight screen override slots. Use the advanced definitions editor for explicit definitions.
- Glyph priority from lowest to highest is global, screen, explicit inline or built-in bar, then plugin-defined. All share the hardware's eight programmable characters. Styles that require different patterns on one screen can compete for slots.
- `$Bar1` through `$Bar10` provide additional built-in bar styles. Example `$Bar4(45,100,20)` displays 45 of 100 across 20 character cells. Styles 1–5 have guided examples in Misc. Styles 6–10 are available by command. The original `$Bar` remains supported.
- Actions show evaluated values and condition state, support automatic numeric or explicit text comparisons, and can be reordered. The live action log has filtering. Actions are normally paused while Setup is open, with an explicit option to run applied rules during editing.

## Hardware and system data

- Driver parameters are remembered per display driver and applying settings can reconnect a driver after a lost connection. Shutdown options can clear the display or turn off its backlight before disconnecting.
- Network adapter and IP address management assign persistent numbers per INI and support preferred addresses and DHCP-following slots. Old numbered commands remain usable. Use the managers to review assignments before changing screen commands.
- Performance counters provide selection and live testing, unique optional aliases such as `$Perf(GPU)`, unit conversion and rounding.
- Setup includes more accessible screen and driver controls, a Tools tab, skin integrity scanning, and window placement that accounts for available monitors. Main window scaling supports existing skin artwork.

## Plugins

The V1 numbered function ABI and `$dll` commands remain supported. Native and managed plugins run in isolated workers by default, with caching, diagnostics and bounded calls. Existing .NET Framework plugins and compatible modern .NET 10 plugins have separate hosting paths. The optional V2 API adds structured function/parameter metadata, named calls and per-INI settings. Plugins using the optional settings pair receive saved values when restarted. See the [API references and examples](README.md#developers).

## Local and remote integrations

- [External Application Control](Smartie%20Direct.md) exposes 32 values via `$(direct1)`–`$(direct32)`, action trigger, remote screen enable/disable and theme hold/release using Registry or JSON. It supports the existing Direct registry convention. User permission controls are independent per transport, and manual theme selection retains priority.
- [Remote Display Sharing](Remote%20Display%20Sharing.md) mirrors rendered text, programmable characters, backlight and source screen/theme over a paired encrypted connection. Discovery, connection status, traffic indicators, code renewal and local fallback are available. Legacy `$Sender` commands remain supported.

## Migration and validation

Keep a copy of the old installation and INI. Use the matching executable and all companion hosts, bridges and remote helper files. Preserve plugins, display drivers, skins and user configuration. Run the new build against a copy of a real configuration first. If moving to a new account or PC, saved encrypted plugin credentials and display pairing may need re-entry.

Development regression checks passed for configuration Apply/Cancel and reload, malformed configuration fields, quoted international paths, old transition keys, RSS reload, provider exception recovery, all ten bar styles over 1,010 stereo frames, two-instance mirroring, pairing renewal, reconnect and legacy `$Sender`. Physical-device endurance, Windows startup registration, and failed-write rollback need dedicated verification before release. Plugin and driver compatibility across third-party hardware remains an ongoing test effort.
