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
#define API extern "C" __declspec(dllexport)
#define EXAMPLE_NAME "DemoC++Plugin"
#define LANGUAGE "C++"
#define CALL __stdcall
#define SIZE 65536
static char reply[SIZE];
static unsigned calls;
// V1 OPTIONAL HOOKS
// The exported native functions use stdcall. Return a NUL-terminated
// byte string held in durable storage and never free host-owned inputs.
// The reply storage in this example is reused only after the host copies it.
// [V1 OPTIONAL] SmartieInit - called once after the native plugin loads.
API void CALL SmartieInit(void) { calls = 0; }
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
    return "$dll(" EXAMPLE_NAME ",1,Hello,LCD)\n$dll(" EXAMPLE_NAME ",2,12.5,7.5)\n$dll(" EXAMPLE_NAME ",3,,)\n$dll(" EXAMPLE_NAME ",4,,)\n$dll(" EXAMPLE_NAME ",20,,)";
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
// Example: $dll(DemoC++Plugin,echo,Hello,LCD)
// Traditional form: $dll(DemoC++Plugin,1,Hello,LCD)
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
           "{\"id\":20,\"alias\":\"runtime\",\"name\":\"Runtime\",\"description\":\"Return the language or managed runtime version.\",\"parameters\":[]}"
           "]}";
}
