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
using System;
using System.Globalization;

namespace SmartieV2Managed
{
    // [V1 REQUIRED] Public LCDSmartie class and public parameterless constructor.
    // C# supplies the default constructor here. Add initialization there if needed.
    public sealed class LCDSmartie : IDisposable
    {
        private int calls;
        //
        // ================================================================
        // V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
        // Each numbered example is independently optional; pick the IDs you need.
        // ================================================================
        // [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.
        public string function1(string a, string b) { return a + " " + b; }
        // [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
        public string function2(string a, string b)
        {
            double x, y;
            if (!double.TryParse(a, NumberStyles.Float, CultureInfo.InvariantCulture, out x) ||
                !double.TryParse(b, NumberStyles.Float, CultureInfo.InvariantCulture, out y))
                return "[Exception: Expected two numbers]";
            return (x + y).ToString(CultureInfo.InvariantCulture);
        }
        // [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
        public string function3(string a, string b) { return "$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)"; }
        // [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
        public string function4(string a, string b) { return (++calls).ToString(CultureInfo.InvariantCulture); }
        // [V1 CALLABLE] Function 5 demonstrates choice metadata; it is still an ordinary V1 function. Always validate the received value
        // because older clients and hand-written expressions can supply any string.
        public string function5(string text, string mode)
        {
            if (mode == "upper") return text.ToUpperInvariant();
            if (mode == "lower") return text.ToLowerInvariant();
            return "[Exception: Choose upper or lower]";
        }

        // [V1 CALLABLE] Function 6 demonstrates boolean/integer descriptions through an ordinary V1 function. The ABI still
        // supplies strings; convert them and enforce the supported range here.
        public string function6(string enabled, string repetitions)
        {
            bool active;
            int count;
            if (!bool.TryParse(enabled, out active) ||
                !int.TryParse(repetitions, NumberStyles.Integer, CultureInfo.InvariantCulture, out count) ||
                count < 1 || count > 8)
                return "[Exception: Expected true/false and repetitions 1-8]";
            return string.Join(" ", System.Linq.Enumerable.Repeat(active ? "ON" : "OFF", count));
        }
        // [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.

        public string function20(string a, string b) { return Environment.Version.ToString(); }
        //
        // V1 OPTIONAL REFRESH CONTROL
        // [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
        public int GetMinRefreshInterval() { return 500; }
        //
        // ================================================================
        // V1 OPTIONAL METADATA AND HELP
        // ================================================================
        // [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
        public string SmartieInfo() { return "Developer: LCD Smartie examples\nVersion: 1.0"; }
        // [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
        public string SmartieDemo()
        {
            return "Echo: $dll(SmartieV2Managed,1,Hello,LCD)\nAdd: $dll(SmartieV2Managed,2,12.5,7.5)\nHeart: $dll(SmartieV2Managed,3,,)\nCounter: $dll(SmartieV2Managed,4,,)\nCase: $dll(SmartieV2Managed,5,LCD Smartie,upper)\nIndicator: $dll(SmartieV2Managed,6,true,2)\nRuntime: $dll(SmartieV2Managed,20,,)";
        }
        //
        // V1 OPTIONAL MANAGED CLEANUP
        // [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
        public void SmartieFini() { calls = 0; }
        // [V1 OPTIONAL] IDisposable cleanup; safe after SmartieFini.
        public void Dispose() { /* Release owned resources; safe after SmartieFini. */ }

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
        // Example: $dll(SmartieV2Managed,echo,Hello,LCD)
        // Traditional form: $dll(SmartieV2Managed,1,Hello,LCD)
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
        public string SmartieDescribe() {
            return "{\"api\":2,\"functions\":[" +
                   "{\"id\":1,\"alias\":\"echo\",\"name\":\"Echo\",\"description\":\"Join two strings with a space.\",\"parameters\":[{\"name\":\"First text\",\"type\":\"text\",\"description\":\"Text before the space.\",\"default\":\"Hello\",\"required\":true},{\"name\":\"Second text\",\"type\":\"text\",\"description\":\"Text after the space.\",\"default\":\"LCD\"}]}," +
                   "{\"id\":2,\"alias\":\"add\",\"name\":\"Add numbers\",\"description\":\"Add two decimal numbers using a dot as decimal separator.\",\"parameters\":[{\"name\":\"First number\",\"type\":\"number\",\"description\":\"First operand.\",\"default\":\"12.5\",\"required\":true},{\"name\":\"Second number\",\"type\":\"number\",\"description\":\"Second operand.\",\"default\":\"7.5\",\"required\":true}]}," +
                   "{\"id\":3,\"alias\":\"heart\",\"name\":\"Heart character\",\"description\":\"Return an inline LCD custom-character definition and display it.\",\"parameters\":[]}," +
                   "{\"id\":4,\"alias\":\"counter\",\"name\":\"Counter\",\"description\":\"Return the number of times this function has been called since initialization.\",\"parameters\":[]}," +
                   "{\"id\":20,\"alias\":\"runtime\",\"name\":\"Runtime\",\"description\":\"Return the language or managed runtime version.\",\"parameters\":[]}," +
                   "{\"id\":5,\"alias\":\"change_case\",\"name\":\"Change case\",\"description\":\"Convert text to uppercase or lowercase.\",\"parameters\":[{\"name\":\"Text\",\"type\":\"text\",\"description\":\"Text or Smartie expression to convert.\",\"default\":\"LCD Smartie\",\"required\":true},{\"name\":\"Case\",\"type\":\"choice\",\"description\":\"Choose uppercase or lowercase.\",\"default\":\"upper\",\"choices\":[\"upper\",\"lower\"]}]}," +
                   "{\"id\":6,\"alias\":\"repeat_indicator\",\"name\":\"Repeat indicator\",\"description\":\"Display an ON or OFF indicator a set number of times.\",\"parameters\":[{\"name\":\"Enabled\",\"type\":\"boolean\",\"description\":\"True displays ON; false displays OFF.\",\"default\":\"true\"},{\"name\":\"Repetitions\",\"type\":\"integer\",\"description\":\"Number of indicators, from 1 to 8.\",\"default\":\"2\",\"required\":true,\"unit\":\"times\"}]}" +
                   "]}";
        }
    }
}
