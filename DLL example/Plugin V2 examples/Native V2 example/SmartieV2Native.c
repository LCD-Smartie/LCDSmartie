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
// Export one or more numbered functions with the exact native ABI.
// Omit SmartieDescribe and its export; keep the numbered exports you need.
// Any of the V1 optional hooks may be omitted independently.
// V1 + V2 plugin: keep the V1 contract and add SmartieDescribe if desired.
// API V2 is a plugin capability, independent of the .NET runtime version.
// ======================================================================
//
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <ctype.h>
#define API __declspec(dllexport)
#define EXAMPLE_NAME "SmartieV2Native"
#define LANGUAGE "C"
#define CALL __stdcall
#define SIZE 65536
static char reply[SIZE];
static unsigned calls;
static char configured_mode[16] = "normal";
// V1 OPTIONAL HOOKS
// The exported native functions use stdcall. Return a NUL-terminated
// byte string held in durable storage and never free host-owned inputs.
// The reply storage in this example is reused only after the host copies it.
// [V1 OPTIONAL] SmartieInit - called once after the native plugin loads.
API void CALL SmartieInit(void) { calls = 0; strcpy_s(configured_mode, sizeof(configured_mode), "normal"); }
// [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
API void CALL SmartieFini(void) { reply[0] = 0; }
// [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
API int CALL GetMinRefreshInterval(void) { return 500; }
//
// ================================================================
// V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
// Each numbered example is independently optional; pick the IDs you need.
// ================================================================
// [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.
API const char* CALL function1(const char* a, const char* b) {
    if (snprintf(reply, SIZE, "%s %s", a, b) >= SIZE) return "[Exception: Result too long]";
    return reply;
}
// [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
API const char* CALL function2(const char* a, const char* b) {
    char *endA, *endB;
    double x = strtod(a, &endA), y = strtod(b, &endB);
    if (endA == a || endB == b || *endA || *endB) return "[Exception: Expected two numbers]";
    snprintf(reply, SIZE, "%.12g", x + y);
    return reply;
}
// [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
API const char* CALL function3(const char* a, const char* b) {
    return "$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)";
}
// [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
API const char* CALL function4(const char* a, const char* b) {
    snprintf(reply, SIZE, "%u", ++calls);
    return reply;
}
// [V1 CALLABLE] Function 5 demonstrates choice metadata; it is still an ordinary V1 function. Validate the string since all
// existing $dll commands still pass plain byte strings.
API const char* CALL function5(const char* text, const char* mode) {
    int upper = strcmp(mode, "upper") == 0;
    if (!upper && strcmp(mode, "lower") != 0) return "[Exception: Choose upper or lower]";
    size_t i, n = strlen(text);
    if (n >= SIZE) return "[Exception: Result too long]";
    for (i = 0; i < n; ++i)
        reply[i] = (char)(upper ? toupper((unsigned char)text[i]) : tolower((unsigned char)text[i]));
    reply[n] = 0;
    return reply;
}

// [V1 CALLABLE] Function 6 is an ordinary V1 function with a boolean/integer description. Convert and enforce the
// valid range in code. The UI metadata is guidance and does not change the ABI.
API const char* CALL function6(const char* enabled, const char* repetitions) {
    int active = strcmp(enabled, "true") == 0;
    char* end;
    long count = strtol(repetitions, &end, 10);
    if ((!active && strcmp(enabled, "false") != 0) ||
        end == repetitions || *end || count < 1 || count > 8)
        return "[Exception: Expected true/false and repetitions 1-8]";
    reply[0] = 0;
    for (long i = 0; i < count; ++i) {
        if (i) strcat_s(reply, SIZE, " ");
        strcat_s(reply, SIZE, active ? "ON" : "OFF");
    }
    return reply;
}
// [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.
API const char* CALL function20(const char* a, const char* b) { return LANGUAGE " native"; }
//
// ================================================================
// V1 OPTIONAL METADATA AND HELP
// ================================================================
// [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
API const char* CALL SmartieInfo(void) { return "Developer: LCD Smartie examples\nVersion: 1.0"; }
// [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
API const char* CALL SmartieDemo(void) {
    return "$dll(" EXAMPLE_NAME ",1,Hello,LCD)\n$dll(" EXAMPLE_NAME ",2,12.5,7.5)\n$dll(" EXAMPLE_NAME ",3,,)\n$dll(" EXAMPLE_NAME ",4,,)\n$dll(" EXAMPLE_NAME ",5,LCD Smartie,upper)\n$dll(" EXAMPLE_NAME ",6,true,2)\n$dll(" EXAMPLE_NAME ",7,,)\nDefault mode: $dll(" EXAMPLE_NAME ",8,,)\nOverride mode: $dll(" EXAMPLE_NAME ",8,upper,)\n$dll(" EXAMPLE_NAME ",20,,)";
}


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
// Example: $dll(SmartieV2Native,echo,Hello,LCD)
// Traditional form: $dll(SmartieV2Native,1,Hello,LCD)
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
// Return UTF-8 JSON in NUL-terminated storage that remains valid until copied.
API const char* CALL SmartieDescribe(void) {
    return "{\"api\":2,\"functions\":["
           "{\"id\":1,\"alias\":\"echo\",\"name\":\"Echo\",\"description\":\"Join two strings with a space.\",\"parameters\":[{\"name\":\"First text\",\"type\":\"text\",\"description\":\"Text before the space.\",\"default\":\"Hello\",\"required\":true},{\"name\":\"Second text\",\"type\":\"text\",\"description\":\"Text after the space.\",\"default\":\"LCD\"}]},"
           "{\"id\":2,\"alias\":\"add\",\"name\":\"Add numbers\",\"description\":\"Add two decimal numbers using a dot as decimal separator.\",\"parameters\":[{\"name\":\"First number\",\"type\":\"number\",\"description\":\"First operand.\",\"default\":\"12.5\",\"required\":true},{\"name\":\"Second number\",\"type\":\"number\",\"description\":\"Second operand.\",\"default\":\"7.5\",\"required\":true}]},"
           "{\"id\":3,\"alias\":\"heart\",\"name\":\"Heart character\",\"description\":\"Return an inline LCD custom-character definition and display it.\",\"parameters\":[]},"
           "{\"id\":4,\"alias\":\"counter\",\"name\":\"Counter\",\"description\":\"Return the number of times this function has been called since initialization.\",\"parameters\":[]},"
           "{\"id\":7,\"alias\":\"setting_value\",\"name\":\"Settings value\",\"description\":\"Display the currently applied plugin settings without revealing passwords.\",\"parameters\":[]},{\"id\":20,\"alias\":\"runtime\",\"name\":\"Runtime\",\"description\":\"Return the language or managed runtime version.\",\"parameters\":[]},"
           "{\"id\":8,\"alias\":\"effective_mode\",\"name\":\"Effective mode\",\"description\":\"Leave mode empty to follow Settings, or choose an override for this call.\",\"parameters\":[{\"name\":\"Mode\",\"type\":\"choice\",\"default\":\"\",\"default_setting\":\"mode\",\"choices\":[\"normal\",\"upper\"]}]},"
           "{\"id\":5,\"alias\":\"change_case\",\"name\":\"Change case\",\"description\":\"Convert text to uppercase or lowercase.\",\"parameters\":[{\"name\":\"Text\",\"type\":\"text\",\"description\":\"Text or Smartie expression to convert.\",\"default\":\"LCD Smartie\",\"required\":true},{\"name\":\"Case\",\"type\":\"choice\",\"description\":\"Choose uppercase or lowercase.\",\"default\":\"upper\",\"choices\":[\"upper\",\"lower\"]}]},"
           "{\"id\":6,\"alias\":\"repeat_indicator\",\"name\":\"Repeat indicator\",\"description\":\"Display an ON or OFF indicator a set number of times.\",\"parameters\":[{\"name\":\"Enabled\",\"type\":\"boolean\",\"description\":\"True displays ON; false displays OFF.\",\"default\":\"true\"},{\"name\":\"Repetitions\",\"type\":\"integer\",\"description\":\"Number of indicators, from 1 to 8.\",\"default\":\"2\",\"required\":true,\"unit\":\"times\"}]}"
           "]}";
}

// ================================================================
// V2 OPTIONAL CAPABILITY - USER CONFIGURATION SETTINGS
// ================================================================
// [V2 OPTIONAL] SmartieSettings returns a schema; SmartieConfigure applies values.
//
// SETTINGS WINDOW REFERENCE (created by LCD Smartie, not by this DLL)
//
//   Example mode *                  <- name + required
//   [ normal                    v ] <- type=choice + choices + default
//   Choose the output mode.         <- description
//
// JSON field example (inside {"api":2,"settings":[...]}):
// {"key":"mode","name":"Example mode","type":"choice",
//  "default":"normal","choices":["normal","upper"],"required":true}
//
// "mode" is the stable key delivered to SmartieConfigure as a JSON string.
// In SmartieDescribe, "default_setting":"mode" links an optional argument.
// function8 uses the saved mode for a blank argument, or an explicit override.
// text/integer/number = edit box, choice = list, boolean = checkbox,
// password = masked edit, file = edit plus Browse. No native UI code is needed.
// Implement BOTH methods/exports to enable the Settings button. Neither is required
// for a V1 plugin or a V2 plugin using only descriptions and aliases.
// JSON schema: api=2, settings array; each field has a unique key, name, type,
// description, default (string), optional choices (string array) and required flag.
// Smartie supplies a JSON object mapping keys to strings, after initialization
// and again following a settings change or worker reload. Return an empty string
// on success or a short diagnostic on rejection. Validate all values before
// changing state. Never return credentials in diagnostics or callable results.
// Settings belong to the active Smartie INI. They are restored by Smartie itself.
// This small example uses one closed choice, normal or upper.
// Use $dll(SmartieV2Native,7,,) or $dll(SmartieV2Native,setting_value,,) to check the applied settings.
// The numbered function is still an optional ordinary V1 function.
// ================================================================
// [V1 CALLABLE] Function 7 reads the active setting.
API const char* CALL function7(const char* a, const char* b) { return configured_mode; }
// [V1 CALLABLE] Resolve an optional mode override for this call.
// [V2 OPTIONAL] default_setting links this argument to the saved setting key.
// The host still passes an empty string for a blank argument; the plugin
// resolves it to configured_mode. The override never changes saved settings.
API const char* CALL function8(const char* a, const char* b) {
    if (!a || strspn(a, " \t\r\n") == strlen(a)) return configured_mode;
    if (strcmp(a, "normal") == 0) return "normal";
    if (strcmp(a, "upper") == 0) return "upper";
    return "[Exception: Choose normal or upper]";
}
API const char* CALL SmartieSettings(void) {
    return "{\"api\":2,\"settings\":[{\"key\":\"mode\",\"name\":\"Example mode\",\"type\":\"choice\",\"description\":\"Choose the mode returned by function7.\",\"default\":\"normal\",\"choices\":[\"normal\",\"upper\"],\"required\":true}]}";
}
API const char* CALL SmartieConfigure(const char* json) {
    // This closed-enumeration example accepts the two possible JSON objects.
    // Ignore whitespace outside strings; preserve and compare the actual string
    // values. For arbitrary user-entered fields, use a general JSON parser.
    char compact[128];
    size_t i = 0, n = 0;
    int quoted = 0;
    if (!json) return "Invalid settings.";
    while (json[i]) {
        unsigned char ch = (unsigned char)json[i++];
        if (!quoted && (ch == ' ' || ch == '\t' || ch == '\r' || ch == '\n')) continue;
        if (ch == '"') quoted = !quoted;
        if (n + 1 >= sizeof(compact)) return "Invalid settings.";
        compact[n++] = (char)ch;
    }
    compact[n] = 0;
    if (strcmp(compact, "{\"mode\":\"normal\"}") == 0) strcpy_s(configured_mode, sizeof(configured_mode), "normal");
    else if (strcmp(compact, "{\"mode\":\"upper\"}") == 0) strcpy_s(configured_mode, sizeof(configured_mode), "upper");
    else return "Choose normal or upper.";
    return "";
}
