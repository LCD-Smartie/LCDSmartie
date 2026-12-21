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
use std::cell::RefCell;
use std::ffi::{c_char, CStr, CString};
use std::sync::atomic::{AtomicU32, AtomicBool, Ordering};

thread_local! { static REPLY: RefCell<CString> = RefCell::new(CString::default()); }
static CALLS: AtomicU32 = AtomicU32::new(0);
static UPPER: AtomicBool = AtomicBool::new(false);
fn answer(s: String) -> *const c_char {
    REPLY.with(|r| {
        *r.borrow_mut() = CString::new(s).unwrap_or_default();
        r.borrow().as_ptr()
    })
}
unsafe fn text(p: *const c_char) -> String {
    if p.is_null() { String::new() } else { CStr::from_ptr(p).to_string_lossy().into_owned() }
}
// V1 OPTIONAL HOOKS
// The exported native functions use stdcall. Return a NUL-terminated
// byte string held in durable storage and never free host-owned inputs.
// The reply storage in this example is reused only after the host copies it.
// [V1 OPTIONAL] SmartieInit - called once after the native plugin loads.
#[no_mangle] pub extern "system" fn SmartieInit() { CALLS.store(0, Ordering::Relaxed); UPPER.store(false, Ordering::Relaxed); }
// [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
#[no_mangle] pub extern "system" fn SmartieFini() { REPLY.with(|r| *r.borrow_mut() = CString::default()); }
// [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
#[no_mangle] pub extern "system" fn GetMinRefreshInterval() -> i32 { 500 }
//
// ================================================================
// V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
// Each numbered example is independently optional; pick the IDs you need.
// ================================================================
// [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.
#[no_mangle] pub unsafe extern "system" fn function1(a: *const c_char, b: *const c_char) -> *const c_char {
    answer(format!("{} {}", text(a), text(b)))
}
// [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
#[no_mangle] pub unsafe extern "system" fn function2(a: *const c_char, b: *const c_char) -> *const c_char {
    match (text(a).parse::<f64>(), text(b).parse::<f64>()) {
        (Ok(x), Ok(y)) => answer((x + y).to_string()),
        _ => answer("[Exception: Expected two numbers]".into()),
    }
}
// [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
#[no_mangle] pub extern "system" fn function3(_: *const c_char, _: *const c_char) -> *const c_char {
    answer("$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)".into())
}
// [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
#[no_mangle] pub extern "system" fn function4(_: *const c_char, _: *const c_char) -> *const c_char {
    answer((CALLS.fetch_add(1, Ordering::Relaxed).wrapping_add(1)).to_string())
}
// [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.
#[no_mangle] pub extern "system" fn function20(_: *const c_char, _: *const c_char) -> *const c_char {
    answer("Rust native".into())
}
//
// ================================================================
// V1 OPTIONAL METADATA AND HELP
// ================================================================
// [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
#[no_mangle] pub extern "system" fn SmartieInfo() -> *const c_char {
    answer("Developer: LCD Smartie examples\nVersion: 1.0".into())
}
// [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
#[no_mangle] pub extern "system" fn SmartieDemo() -> *const c_char {
    answer("$dll(RustExample,1,Hello,LCD)\n$dll(RustExample,2,12.5,7.5)\n$dll(RustExample,3,,)\n$dll(RustExample,4,,)\n$dll(RustExample,7,,)\n$dll(RustExample,20,,)".into())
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
// Example: $dll(RustExample,echo,Hello,LCD)
// Traditional form: $dll(RustExample,1,Hello,LCD)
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
#[no_mangle] pub extern "system" fn SmartieDescribe() -> *const c_char {
    answer(r#"{"api":2,"functions":[
{"id":1,"alias":"echo","name":"Echo","description":"Join two strings with a space.","parameters":[{"name":"First text","type":"text","description":"Text before the space.","default":"Hello","required":true},{"name":"Second text","type":"text","description":"Text after the space.","default":"LCD"}]},
{"id":2,"alias":"add","name":"Add numbers","description":"Add two decimal numbers using a dot as decimal separator.","parameters":[{"name":"First number","type":"number","description":"First operand.","default":"12.5","required":true},{"name":"Second number","type":"number","description":"Second operand.","default":"7.5","required":true}]},
{"id":3,"alias":"heart","name":"Heart character","description":"Return an inline LCD custom-character definition and display it.","parameters":[]},
{"id":4,"alias":"counter","name":"Counter","description":"Return the number of times this function has been called since initialization.","parameters":[]},
{"id":7,"alias":"setting_value","name":"Settings value","description":"Display the currently applied plugin settings without revealing passwords.","parameters":[]},
{"id":20,"alias":"runtime","name":"Runtime","description":"Return the language or managed runtime version.","parameters":[]}
]}"#.into())
}

// ================================================================
// V2 OPTIONAL CAPABILITY - USER CONFIGURATION SETTINGS
// ================================================================
// [V2 OPTIONAL] SmartieSettings returns a schema; SmartieConfigure applies values.
// SETTINGS WINDOW REFERENCE (LCD Smartie generates the controls)
//
//   Example mode *                <- name + required
//   [ normal                  v ] <- type=choice, choices, default
//   Choose the output mode.       <- description
//
// The invisible stable key "mode" is returned to SmartieConfigure:
//   {"mode":"normal"}
// Use text/integer/number for edit boxes, choice for a list,
// boolean for a checkbox, password for masked entry and file for Browse.
// An optional parameter may publish default_setting:"mode" in SmartieDescribe
// if a blank argument uses the configured mode. The plugin resolves the
// empty argument and validates explicit overrides. See the V2 showcase function8.
// Settings are generated, saved and restored by the host; the DLL owns its values.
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
// Use $dll(RustExample,7,,) or $dll(RustExample,setting_value,,) to check the applied settings.
// The numbered function is still an optional ordinary V1 function.
// ================================================================
// [V1 CALLABLE] Function 7 reads the active setting.
#[no_mangle] pub extern "system" fn function7(_: *const c_char, _: *const c_char) -> *const c_char {
    answer(if UPPER.load(Ordering::Relaxed) { "upper" } else { "normal" }.into())
}
#[no_mangle] pub extern "system" fn SmartieSettings() -> *const c_char {
    answer(r#"{"api":2,"settings":[{"key":"mode","name":"Example mode","type":"choice","description":"Choose the mode returned by function7.","default":"normal","choices":["normal","upper"],"required":true}]}"#.into())
}
#[no_mangle] pub unsafe extern "system" fn SmartieConfigure(json: *const c_char) -> *const c_char {
    // Closed enumeration example. Preserve quoted values while ignoring JSON
    // whitespace around tokens. Use a JSON parser for more complex schemas.
    let input = text(json);
    if input.len() > 128 { return answer("Invalid settings.".into()); }
    let mut quoted = false;
    let mut compact = String::new();
    for ch in input.chars() {
        if !quoted && matches!(ch, ' ' | '\t' | '\r' | '\n') { continue; }
        if ch == '"' { quoted = !quoted; }
        compact.push(ch);
    }
    match compact.as_str() {
        r#"{"mode":"normal"}"# => UPPER.store(false, Ordering::Relaxed),
        r#"{"mode":"upper"}"# => UPPER.store(true, Ordering::Relaxed),
        _ => return answer("Choose normal or upper.".into()),
    }
    answer(String::new())
}
