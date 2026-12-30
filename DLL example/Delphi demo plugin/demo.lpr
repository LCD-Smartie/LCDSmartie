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
library demo;
{$IFDEF FPC}{$mode delphi}{$ENDIF}
uses SysUtils;
var
  Reply: AnsiString;
  Calls: Integer;
  ConfiguredMode: AnsiString;

function Answer(const S: AnsiString): PAnsiChar;
begin
  Reply := S;
  Result := PAnsiChar(Reply);
end;
// V1 OPTIONAL HOOKS
// The exported native functions use stdcall. Return a NUL-terminated
// byte string held in durable storage and never free host-owned inputs.
// The reply storage in this example is reused only after the host copies it.
// [V1 OPTIONAL] SmartieInit - called once after the native plugin loads.
procedure SmartieInit; stdcall;
begin Calls := 0; ConfiguredMode := 'normal'; end;
// [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
procedure SmartieFini; stdcall;
begin Reply := ''; end;
// [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
function GetMinRefreshInterval: Integer; stdcall;
begin Result := 500; end;
//
// ================================================================
// V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
// Each numbered example is independently optional; pick the IDs you need.
// ================================================================
// [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.
function function1(A, B: PAnsiChar): PAnsiChar; stdcall;
begin Result := Answer(AnsiString(A) + ' ' + AnsiString(B)); end;
// [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
function function2(A, B: PAnsiChar): PAnsiChar; stdcall;
var X, Y: Double; F: TFormatSettings;
begin
  F := DefaultFormatSettings; F.DecimalSeparator := '.';
  if TryStrToFloat(A, X, F) and TryStrToFloat(B, Y, F) then
    Result := Answer(FloatToStr(X + Y, F))
  else Result := Answer('[Exception: Expected two numbers]');
end;
// [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
function function3(A, B: PAnsiChar): PAnsiChar; stdcall;
begin Result := Answer('$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)'); end;
// [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
function function4(A, B: PAnsiChar): PAnsiChar; stdcall;
begin Inc(Calls); Result := Answer(IntToStr(Calls)); end;
// [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.
function function20(A, B: PAnsiChar): PAnsiChar; stdcall;
begin Result := Answer('Pascal native'); end;
//
// ================================================================
// V1 OPTIONAL METADATA AND HELP
// ================================================================
// [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
function SmartieInfo: PAnsiChar; stdcall;
begin Result := Answer('Developer: LCD Smartie examples'#10'Version: 1.0'); end;
// [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
function SmartieDemo: PAnsiChar; stdcall;
begin Result := Answer('$dll(demo,1,Hello,LCD)'#10'$dll(demo,2,12.5,7.5)'#10'$dll(demo,3,,)'#10'$dll(demo,4,,)'#10'$dll(demo,7,,)'#10'$dll(demo,20,,)'); end;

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
// Example: $dll(demo,echo,Hello,LCD)
// Traditional form: $dll(demo,1,Hello,LCD)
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
// For V1-only, also remove SmartieDescribe from the exports list below.
function SmartieDescribe: PAnsiChar; stdcall;
begin
  Result := Answer(
    '{"api":2,"functions":[' +
    '{"id":1,"alias":"echo","name":"Echo","description":"Join two strings with a space.","parameters":[{"name":"First text","type":"text","description":"Text before the space.","default":"Hello","required":true},{"name":"Second text","type":"text","description":"Text after the space.","default":"LCD"}]},' +
    '{"id":2,"alias":"add","name":"Add numbers","description":"Add two decimal numbers using a dot as decimal separator.","parameters":[{"name":"First number","type":"number","description":"First operand.","default":"12.5","required":true},{"name":"Second number","type":"number","description":"Second operand.","default":"7.5","required":true}]},' +
    '{"id":3,"alias":"heart","name":"Heart character","description":"Return an inline LCD custom-character definition and display it.","parameters":[]},' +
    '{"id":4,"alias":"counter","name":"Counter","description":"Return the number of times this function has been called since initialization.","parameters":[]},' +
    '{"id":7,"alias":"setting_value","name":"Settings value","description":"Display the currently applied plugin settings without revealing passwords.","parameters":[]},{"id":20,"alias":"runtime","name":"Runtime","description":"Return the language or managed runtime version.","parameters":[]}' +
    ']}');
end;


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
// Use $dll(demo,7,,) or $dll(demo,setting_value,,) to check the applied settings.
// The numbered function is still an optional ordinary V1 function.
// ================================================================
// [V1 CALLABLE] Function 7 reads the active setting.
function function7(A, B: PAnsiChar): PAnsiChar; stdcall;
begin Result := Answer(ConfiguredMode); end;

function SmartieSettings: PAnsiChar; stdcall;
begin Result := Answer('{"api":2,"settings":[{"key":"mode","name":"Example mode","type":"choice","description":"Choose the mode returned by function7.","default":"normal","choices":["normal","upper"],"required":true}]}'); end;

function SmartieConfigure(Json: PAnsiChar): PAnsiChar; stdcall;
var S, Compact: AnsiString; I: Integer; Quoted: Boolean;
begin
  // Closed-choice demonstration: compare the two valid JSON objects, ignoring
  // whitespace outside quoted strings. Use a general JSON parser for free text.
  S := AnsiString(Json);
  if Length(S) > 128 then begin Result := Answer('Invalid settings.'); Exit; end;
  Compact := ''; Quoted := False;
  for I := 1 to Length(S) do
  begin
    if not Quoted and (S[I] in [' ', #9, #10, #13]) then Continue;
    if S[I] = '"' then Quoted := not Quoted;
    Compact := Compact + S[I];
  end;
  if Compact = '{"mode":"normal"}' then ConfiguredMode := 'normal'
  else if Compact = '{"mode":"upper"}' then ConfiguredMode := 'upper'
  else begin Result := Answer('Choose normal or upper.'); Exit; end;
  Result := Answer('');
end;

exports
  SmartieSettings, SmartieConfigure, // [V2 OPTIONAL] Export both or omit both.
  function7, // [V1 CALLABLE] Optional settings demonstration.
  SmartieDescribe, // [V2 OPTIONAL] Remove this entry for a V1-only DLL.
  SmartieInit, SmartieFini, GetMinRefreshInterval, SmartieInfo, SmartieDemo, // [V1 OPTIONAL]
  function1, function2, function3, function4, function20; // [V1 CALLABLE] At least one.
begin
end.
