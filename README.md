# LCD Smartie

![LCD Smartie logo](Docs/logo1.png)

LCD Smartie is an open-source Windows application for character LCDs, PC monitoring, configurable displays and hardware integrations. It is developed in Object Pascal using Lazarus and Free Pascal.

This is the public development branch **limbo-dev**, based on the official LCD Smartie repository and the work of its previous maintainers and contributors. Development builds are intended for community testing and feedback. Official stable releases are published separately on [GitHub Releases](https://github.com/LCD-Smartie/LCDSmartie/releases).

## Development highlights

- Safer INI loading, backup recovery and multi-instance configuration.
- Resizable Setup, a custom character pixel editor and per-screen and global character slots.
- Dynamic screen editing and LCD preview, support for up to 32 rows, and scalable skins.
- Permanent network adapter and IP address mappings, performance counter management, and improved display driver settings.
- Action execution diagnostics, filtering and live condition evaluation.
- Isolated native and managed plugin hosts, support for .NET Framework and .NET 10, and optional V2 plugin function and parameter descriptions and named calls.

## Documentation

Start with the [documentation index](Docs/README.md).

- [Building LCD Smartie](Docs/BUILDING.txt)
- [Plugin API V1 and optional features](Docs/PLUGIN-API.md)
- [Plugin API V2 reference](Docs/PLUGIN-V2.md)
- [Independent plugin example projects](DLL%20example/README.md)
- [2x skin artwork](Docs/2x%20Skin%20Artwork.md)
- [Previous release history](Docs/VersionChanges.md)

## Development and contributions

Contributions, testing and bug reports are welcome through [GitHub Issues](https://github.com/LCD-Smartie/LCDSmartie/issues) and the [LCD Smartie community forums](https://lcdsmartie.org/forums).

Build artifacts, private configuration, cache files and local testing output belong in the local development or release folders. The development branch contains the source and build instructions required to reproduce the project.

LCD Smartie is distributed under the [GNU General Public License](LICENSE); bundled components retain their applicable notices.
