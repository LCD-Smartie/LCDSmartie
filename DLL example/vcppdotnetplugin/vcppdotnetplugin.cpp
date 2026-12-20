// ======================================================================
// LCD SMARTIE PLUGIN EXAMPLE - API CONTRACT MAP
// ======================================================================
// [V1 REQUIRED] CONTRACT - the original plugin interface.
// Implement at least ONE callable function numbered function1..function20.
// Each individual number is your choice; function1 itself is not compulsory.
// All callable functions take two strings and return a string.
// [V1 OPTIONAL] Lifecycle, refresh interval, developer info and usage help.
// [V2 OPTIONAL] SmartieDescribe adds structured function/parameter metadata.
// V2 extends V1. Every numbered function in this file is callable via V1,
// including the functions that demonstrate V2 choice/boolean parameters.
//
// V1-only plugin:
// Use the public LCDSmartie class with a public parameterless constructor.
// Omit the SmartieDescribe method; keep the numbered methods you need.
// Any of the V1 optional hooks may be omitted independently.
// V1 + V2 plugin: keep the V1 contract and add SmartieDescribe if desired.
// API V2 is a plugin capability, independent of the .NET runtime version.
// ======================================================================
//
using namespace System;
using namespace System::Globalization;

namespace vcppdotnetplugin {
    // [V1 REQUIRED] Public LCDSmartie class; its public default constructor follows.
    public ref class LCDSmartie sealed : IDisposable {
        int calls;
    public:
        // [V1 REQUIRED] Public parameterless constructor. Initialization work is optional.
        LCDSmartie() : calls(0) {}
        //
        // ================================================================
        // V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
        // Each numbered example is independently optional; pick the IDs you need.
        // ================================================================
        // [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.
        String^ function1(String^ a, String^ b) { return a + " " + b; }
        // [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
        String^ function2(String^ a, String^ b) {
            double x, y;
            if (!Double::TryParse(a, NumberStyles::Float, CultureInfo::InvariantCulture, x) ||
                !Double::TryParse(b, NumberStyles::Float, CultureInfo::InvariantCulture, y))
                return "[Exception: Expected two numbers]";
            return (x + y).ToString(CultureInfo::InvariantCulture);
        }
        // [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
        String^ function3(String^, String^) { return "$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)"; }
        // [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
        String^ function4(String^, String^) {
            return (++calls).ToString(CultureInfo::InvariantCulture);
        }
        // [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.
        String^ function20(String^, String^) { return Environment::Version->ToString(); }
        //
        // V1 OPTIONAL REFRESH CONTROL
        // [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
        int GetMinRefreshInterval() { return 500; }
        //
        // ================================================================
        // V1 OPTIONAL METADATA AND HELP
        // ================================================================
        // [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
        String^ SmartieInfo() { return "Developer: LCD Smartie examples\nVersion: 1.0"; }
        // [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
        String^ SmartieDemo() {
            return "$dll(vcppdotnetplugin,1,Hello,LCD)\n"
                   "$dll(vcppdotnetplugin,2,12.5,7.5)\n"
                   "$dll(vcppdotnetplugin,3,,)\n"
                   "$dll(vcppdotnetplugin,4,,)\n"
                   "$dll(vcppdotnetplugin,20,,)";
        }
        //
        // V1 OPTIONAL MANAGED CLEANUP
        // [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
        void SmartieFini() { calls = 0; }
        // [V1 OPTIONAL] Destructor implements IDisposable cleanup.
        ~LCDSmartie() { /* Dispose owned resources here. */ }

        // ================================================================
        // V2 OPTIONAL CAPABILITY - STRUCTURED FUNCTION DESCRIPTIONS
        // ================================================================
        // [V2 OPTIONAL] SmartieDescribe - omit this whole method for V1-only.
        // Older Smartie versions ignore this method/export. No V2 field or
        // callback is required to load or call a plugin with the V1 contract.
        //
        // Required to use this optional V2 capability:
        //   Root: api (integer 2), functions (array of descriptions).
        //   Function: id (actual implemented number 1..20), parameters (array
        //   with zero, one or two objects in argument order). [] means no inputs.
        // V2 OPTIONAL (build 120+): function alias is a stable callable name.
        // It must begin with an ASCII letter, then use letters, digits or underscore
        // (1-48 characters). Names are case-insensitive and unique within this DLL.
        // Example: $dll(vcppdotnetplugin,echo,Hello,LCD)
        // Traditional form: $dll(vcppdotnetplugin,1,Hello,LCD)
        // Keep aliases stable across releases. Duplicate or invalid aliases are ignored;
        // numbered functions remain available. Omit alias to use only numeric calls.
        // Recommended optional fields: function name and description; parameter
        //   name, type, description and default. Defaults are strings.
        // Optional parameter fields: required (Boolean UI reminder), unit
        //   (display label), choices (array of string values for choice controls).
        // Type values: text, number, integer, boolean, choice; default type text.
        // Partial metadata is allowed; undisclosed functions still work via V1.
        // The word required in parameter metadata is a UI hint, not ABI enforcement.
        // Validate actual argument strings inside the numbered function, including
        // ranges and choices. Both old screens and expressions can bypass the UI.
        // Return metadata quickly and without side effects.
        // The managed host encodes the returned string as UTF-8. Return a string.
        String^ SmartieDescribe() {
            return "{\"api\":2,\"functions\":["
                   "{\"id\":1,\"alias\":\"echo\",\"name\":\"Echo\",\"description\":\"Join two strings with a space.\",\"parameters\":[{\"name\":\"First text\",\"type\":\"text\",\"description\":\"Text before the space.\",\"default\":\"Hello\",\"required\":true},{\"name\":\"Second text\",\"type\":\"text\",\"description\":\"Text after the space.\",\"default\":\"LCD\"}]},"
                   "{\"id\":2,\"alias\":\"add\",\"name\":\"Add numbers\",\"description\":\"Add two decimal numbers using a dot as decimal separator.\",\"parameters\":[{\"name\":\"First number\",\"type\":\"number\",\"description\":\"First operand.\",\"default\":\"12.5\",\"required\":true},{\"name\":\"Second number\",\"type\":\"number\",\"description\":\"Second operand.\",\"default\":\"7.5\",\"required\":true}]},"
                   "{\"id\":3,\"alias\":\"heart\",\"name\":\"Heart character\",\"description\":\"Return an inline LCD custom-character definition and display it.\",\"parameters\":[]},"
                   "{\"id\":4,\"alias\":\"counter\",\"name\":\"Counter\",\"description\":\"Return the number of times this function has been called since initialization.\",\"parameters\":[]},"
                   "{\"id\":20,\"alias\":\"runtime\",\"name\":\"Runtime\",\"description\":\"Return the language or managed runtime version.\",\"parameters\":[]}"
                   "]}";
        }
    };
}
