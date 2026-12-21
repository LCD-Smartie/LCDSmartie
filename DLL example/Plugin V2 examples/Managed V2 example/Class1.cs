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
using System.Collections.Generic;
using System.IO;
using System.Text;
using System.Runtime.Serialization.Json;

namespace SmartieV2Managed
{
    // [V1 REQUIRED] Public LCDSmartie class and public parameterless constructor.
    // C# supplies the default constructor here. Add initialization there if needed.
    public sealed class LCDSmartie : IDisposable
    {
        private int calls;
        private string configuredMode = "normal";
        private string prefix = "LCD", apiKey = "", file = "";
        private int copies = 2;
        private double factor = 1.5;
        private bool enabled = true;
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
            return "Echo: $dll(SmartieV2Managed,1,Hello,LCD)\nAdd: $dll(SmartieV2Managed,2,12.5,7.5)\nHeart: $dll(SmartieV2Managed,3,,)\nCounter: $dll(SmartieV2Managed,4,,)\nCase: $dll(SmartieV2Managed,5,LCD Smartie,upper)\nIndicator: $dll(SmartieV2Managed,6,true,2)\nSettings value: $dll(SmartieV2Managed,7,,)\nDefault mode: $dll(SmartieV2Managed,8,,)\nOverride mode: $dll(SmartieV2Managed,8,upper,)\nRuntime: $dll(SmartieV2Managed,20,,)";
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
                   "{\"id\":7,\"alias\":\"setting_value\",\"name\":\"Settings value\",\"description\":\"Display the currently applied plugin settings without revealing passwords.\",\"parameters\":[]},{\"id\":20,\"alias\":\"runtime\",\"name\":\"Runtime\",\"description\":\"Return the language or managed runtime version.\",\"parameters\":[]}," +
                   "{\"id\":8,\"alias\":\"effective_mode\",\"name\":\"Effective mode\",\"description\":\"Leave mode empty to follow Settings, or choose an override for this call.\",\"parameters\":[{\"name\":\"Mode\",\"type\":\"choice\",\"default\":\"\",\"default_setting\":\"mode\",\"choices\":[\"normal\",\"upper\"]}]}," +
                   "{\"id\":5,\"alias\":\"change_case\",\"name\":\"Change case\",\"description\":\"Convert text to uppercase or lowercase.\",\"parameters\":[{\"name\":\"Text\",\"type\":\"text\",\"description\":\"Text or Smartie expression to convert.\",\"default\":\"LCD Smartie\",\"required\":true},{\"name\":\"Case\",\"type\":\"choice\",\"description\":\"Choose uppercase or lowercase.\",\"default\":\"upper\",\"choices\":[\"upper\",\"lower\"]}]}," +
                   "{\"id\":6,\"alias\":\"repeat_indicator\",\"name\":\"Repeat indicator\",\"description\":\"Display an ON or OFF indicator a set number of times.\",\"parameters\":[{\"name\":\"Enabled\",\"type\":\"boolean\",\"description\":\"True displays ON; false displays OFF.\",\"default\":\"true\"},{\"name\":\"Repetitions\",\"type\":\"integer\",\"description\":\"Number of indicators, from 1 to 8.\",\"default\":\"2\",\"required\":true,\"unit\":\"times\"}]}" +
                   "]}";
        }

        // ================================================================
        // V2 OPTIONAL CAPABILITY - USER CONFIGURATION SETTINGS
        // ================================================================
        // [V2 OPTIONAL] SETTINGS WINDOW REFERENCE
        //
        //   Example mode *                  <- name + required
        //   [ normal                    v ] <- type=choice + choices + default
        //   Choose the output mode.         <- description
        //
        //   Prefix                          <- name
        //   [ LCD                         ] <- type=text, default
        //
        //   [x] Indicator                   <- type=boolean, default=true
        //   [ ********                    ] <- type=password (masked)
        //   [ file path          ][Browse] <- type=file
        //
        // SmartieSettings declares controls; LCD Smartie generates the window.
        // JSON field example (inside the root {"api":2,"settings":[...]}):
        // {"key":"mode","name":"Example mode","type":"choice",
        //  "default":"normal","choices":["normal","upper"],"required":true}
        // The key stays stable when a label changes. Configure reads values["mode"].
        // Use "default_setting":"mode" in SmartieDescribe to show the saved
        // default in an optional argument. function8 resolves the actual value.
        // text/integer/number = text entry; choice = list; boolean = checkbox;
        // password = masked entry; file = entry plus Browse.
        // No window or INI handling code is required in the plugin itself.
        // SmartieSettings returns the schema; SmartieConfigure applies the values.
        // Implement BOTH methods/exports to enable the Settings button. Neither is required
        // for a V1 plugin or a V2 plugin using only descriptions and aliases.
        // JSON schema: api=2, settings array; each field has a unique key, name, type,
        // description, default (string), optional choices (string array) and required flag.
        // Smartie supplies a JSON object mapping keys to strings, after initialization
        // and again following a settings change or worker reload. Return an empty string
        // on success or a short diagnostic on rejection. Validate all values before
        // changing state. Never return credentials in diagnostics or callable results.
        // Settings belong to the active Smartie INI. They are restored by Smartie itself.
        // This managed example parses every declared field and demonstrates all editor types.
        // Use $dll(SmartieV2Managed,7,,) or $dll(SmartieV2Managed,setting_value,,) to check the applied settings.
        // The numbered function is still an optional ordinary V1 function.
        // ================================================================
        // [V1 CALLABLE] Function 7 displays non-sensitive settings. The password
        // remains private; only the presence of a credential is reported.
        public string function7(string a, string b)
        {
            return configuredMode + " | " + prefix + " | " + copies.ToString(CultureInfo.InvariantCulture)
                + " | " + factor.ToString(CultureInfo.InvariantCulture)
                + (enabled ? " | enabled" : " | disabled")
                + (apiKey.Length > 0 ? " | credential set" : " | credential empty")
                + (file.Length > 0 ? " | file selected" : " | no file");
        }
        // [V1 CALLABLE] Function 8 implements the default/override behavior.
        // [V2 OPTIONAL] default_setting in its description links its optional
        // first parameter to the saved setting key "mode". Smartie displays
        // the effective default but passes an empty string on a blank argument.
        // The plugin, including on old Smartie builds, resolves an empty value
        // to its configured mode. An explicit valid value only affects this call.
        public string function8(string a, string b)
        {
            if (string.IsNullOrWhiteSpace(a)) return configuredMode;
            if (a == "normal" || a == "upper") return a;
            return "[Exception: Choose normal or upper]";
        }
        public string SmartieSettings()
        {
            // Each JSON object creates one field. Field order is the display order.
            return "{\"api\":2,\"settings\":[" +
                "{\"key\":\"mode\",\"name\":\"Example mode\",\"type\":\"choice\",\"description\":\"Choose the mode returned by function7.\",\"default\":\"normal\",\"choices\":[\"normal\",\"upper\"],\"required\":true}," +
                "{\"key\":\"prefix\",\"name\":\"Prefix\",\"type\":\"text\",\"description\":\"Text displayed by function7.\",\"default\":\"LCD\"}," +
                "{\"key\":\"copies\",\"name\":\"Copies\",\"type\":\"integer\",\"description\":\"Choose 1 to 8 copies.\",\"default\":\"2\",\"required\":true}," +
                "{\"key\":\"factor\",\"name\":\"Factor\",\"type\":\"number\",\"description\":\"A decimal example value.\",\"default\":\"1.5\",\"required\":true}," +
                "{\"key\":\"enabled\",\"name\":\"Indicator\",\"type\":\"boolean\",\"description\":\"Include the status indicator.\",\"default\":\"true\"}," +
                "{\"key\":\"api_key\",\"name\":\"Example password\",\"type\":\"password\",\"description\":\"Optional sample credential. It is never returned by a function.\",\"default\":\"\"}," +
                "{\"key\":\"file\",\"name\":\"Example file\",\"type\":\"file\",\"description\":\"Optional file path; the demo only reports whether it is selected.\",\"default\":\"\"}" +
                "]}";
        }
        public string SmartieConfigure(string json)
        {
            try
            {
                var serializer = new DataContractJsonSerializer(typeof(Dictionary<string, string>),
                    new DataContractJsonSerializerSettings { UseSimpleDictionaryFormat = true });
                Dictionary<string, string> values;
                using (var stream = new MemoryStream(Encoding.UTF8.GetBytes(json)))
                    values = (Dictionary<string, string>)serializer.ReadObject(stream);
                string mode;
                if (values == null || !values.TryGetValue("mode", out mode) ||
                    (mode != "normal" && mode != "upper"))
                    return "Choose normal or upper.";
                int nextCopies;
                double nextFactor;
                bool nextEnabled;
                if (!values.ContainsKey("prefix") || !values.ContainsKey("api_key") ||
                    !values.ContainsKey("file") || !values.ContainsKey("copies") ||
                    !values.ContainsKey("factor") || !values.ContainsKey("enabled") ||
                    !int.TryParse(values["copies"], NumberStyles.Integer, CultureInfo.InvariantCulture, out nextCopies) ||
                    nextCopies < 1 || nextCopies > 8 ||
                    !double.TryParse(values["factor"], NumberStyles.Float, CultureInfo.InvariantCulture, out nextFactor) ||
                    double.IsNaN(nextFactor) || double.IsInfinity(nextFactor) ||
                    !bool.TryParse(values["enabled"], out nextEnabled))
                    return "Check the numeric, indicator and text settings.";
                // Commit after every value has been validated.
                prefix = values["prefix"];
                copies = nextCopies;
                factor = nextFactor;
                enabled = nextEnabled;
                apiKey = values["api_key"];
                file = values["file"];
                configuredMode = mode;
                return "";
            }
            catch { return "Invalid plugin settings."; }
        }
    }
}
