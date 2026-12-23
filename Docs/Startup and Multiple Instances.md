# Startup arguments and multiple instances

LCD Smartie can run several displays from one portable installation. Each instance can use a separate INI, containing its own screens, themes, driver parameters, plugin settings, and other preferences.

## Windows shortcuts

1. Create a shortcut to `LCDSmartie.exe` and open its Properties.
2. In **Target**, append `-config` followed by a different INI filename for each instance.
3. Set **Start in** to the installation directory. Start each shortcut and configure its own display.

Example shortcuts for an installation in `C:\LCD Smartie`:

```text
"C:\LCD Smartie\LCDSmartie.exe" -config "Office.ini"
"C:\LCD Smartie\LCDSmartie.exe" -config "Workshop.ini" -hide
```

A relative INI path is resolved from the executable directory. An absolute path is also supported. Quote paths and filenames containing spaces. If an explicitly named INI is new, Smartie creates its default configuration. Missing or damaged established configurations can offer backup recovery. With no `-config` argument, Smartie uses `config.ini`.

| Argument | Behavior |
| --- | --- |
| `-config "file.ini"` | Select or create the configuration for this instance. |
| `-hide` | Start with the main window hidden in the system tray. |
| `-totalhide` | Older argument with the same startup hide behavior. |
| `-admin` | Request administrator privileges for this launch when needed. Windows may show a UAC prompt. |

## Startup/Shutdown settings

**Start with Windows** determines whether the current configuration starts automatically, including whether it starts hidden. Task Scheduler is available as an alternative startup mechanism. **Always start hidden** applies to normal launches. **Relaunch as administrator** requests elevation on the next launch of that INI. Enable it when a display driver or system-data feature requires elevated access. The existing command-line arguments are preserved during relaunch.

Separate instances can have different display drivers and connection parameters. Choose a separate compatible hardware connection for each display. When enabling network listeners in more than one instance, configure different listen ports if they would otherwise conflict.
