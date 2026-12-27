# LCD Smartie

![LCD Smartie logo](Docs/logo1.png)

LCD Smartie is an open-source Windows application for monitoring a PC, building configurable screens and driving character LCDs, virtual displays and compatible hardware. It is developed in Object Pascal with Lazarus and Free Pascal.

The `limbo-dev` branch contains ongoing development for **5.7.4.201 (5.7 RC3)**. The four-part version is now used throughout the application. RC1 (5.7.4.198) has been published for community testing. RC2 (5.7.4.199) is available for community testing, and RC3 is being prepared for review. Stable releases will be announced on [GitHub Releases](https://github.com/LCD-Smartie/LCDSmartie/releases).

## What's new since the 5.6 series

- Safer INI loading, per-configuration recovery, protected backups, and transactional Setup changes.
- Up to 32 rows and 100 characters per row, a dynamic screen editor, live LCD previews and scalable skins.
- Screen and theme names, combined screen filters, quick command search and an improved action editor and log.
- Draw custom characters with the mouse, store 32 reusable designs and assign global or screen-specific characters. Ten built-in progress bar styles are available.
- Permanent network adapter and IP address numbers, DHCP-following address slots, and friendlier performance counters with aliases, conversions and rounding.
- Isolated native and managed plugin execution, .NET Framework and .NET 10 support, and optional V2 plugin metadata and per-INI settings.
- Local external application control using Registry or JSON, plus encrypted display mirroring with discovery and pairing.
- Driver reconnection, diagnostic reports, skin validation and backup management in Setup.

## RC3 visual refinements

- Consistent native-control typography, headings, selection colors and status indicators across Setup and secondary dialogs.
- Refined screen editor highlighting, LCD preview surround, plugin command builder and action status colors.
- Consistent button symbols and spacing, with clearer styling for network managers, diagnostics and the action log.
- Corrected a checked class-cast failure in the interim development build 200 styling routine. Build 201 was tested with runtime class-cast checks enabled.

## RC2 interface refinements

- Remote Data guide and diagnostic buttons are aligned across both transports and the display sharing panel.
- Startup/Shutdown explains administrator privileges and how to create separate launch shortcuts for multiple instances.
- The Insert control uses a right-arrow symbol. Network Adapter Manager and IP Address Manager include clearer panel guidance, command examples and selection hints.

## Documentation

- [Start here: documentation index](Docs/README.md)
- [Development changes and compatibility](Docs/Development%20Changes.md)
- [Build instructions](Docs/BUILDING.txt)
- [Startup arguments and multiple instances](Docs/Startup%20and%20Multiple%20Instances.md)
- [Network adapter and IP address mappings](Docs/Network%20Adapter%20Mapping.md)
- [Plugin API V1](Docs/PLUGIN-API.md) and [Plugin API V2](Docs/PLUGIN-V2.md)
- [Plugin projects and examples](DLL%20example/README.md)
- [External application control](Docs/Smartie%20Direct.md) and [remote display sharing](Docs/Remote%20Display%20Sharing.md)
- [Skin artwork and scaling](Docs/2x%20Skin%20Artwork.md)
- [Version history](Docs/VersionChanges.md)

## Contributing and reporting problems

Report issues with the displayed version, Windows version, architecture, display driver, relevant screen command and reproduction steps. Setup > Tools can copy diagnostic information. Check reports for private configuration or network information before sharing them.

Contributions and feedback are welcome on [GitHub Issues](https://github.com/LCD-Smartie/LCDSmartie/issues) and the [LCD Smartie forums](https://lcdsmartie.org/forums).

LCD Smartie was originally created by BasieP and continues through the work of its developers, contributors and community. It is distributed under the [GNU General Public License](LICENSE). Bundled components retain their applicable notices.
