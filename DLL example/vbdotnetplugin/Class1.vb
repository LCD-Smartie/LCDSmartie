' ======================================================================
' LCD SMARTIE PLUGIN EXAMPLE - API CONTRACT MAP
' ======================================================================
' [V1 REQUIRED] CONTRACT - the original plugin interface.
' Implement at least ONE callable function numbered function1..function20.
' Each individual number is your choice; function1 itself is not compulsory.
' All callable functions take two strings and return a string.
' [V1 OPTIONAL] Lifecycle, refresh interval, developer info and usage help.
' [V2 OPTIONAL] SmartieDescribe adds structured function/parameter metadata.
' V2 extends V1. Every numbered function in this file is callable via V1,
' including the functions that demonstrate V2 choice/boolean parameters.
'
' V1-only plugin:
' Use the public LCDSmartie class with a public parameterless constructor.
' Omit the SmartieDescribe method; keep the numbered methods you need.
' Any of the V1 optional hooks may be omitted independently.
' V1 + V2 plugin: keep the V1 contract and add SmartieDescribe if desired.
' API V2 is a plugin capability, independent of the .NET runtime version.
' ======================================================================
'
Imports System
Imports System.Globalization
Imports System.Collections.Generic
Imports System.IO
Imports System.Text
Imports System.Runtime.Serialization.Json

Namespace vbdotnetplugin
    ' [V1 REQUIRED] Public LCDSmartie class and public parameterless constructor.
    ' VB supplies the default constructor here. Add initialization there if needed.
    Public NotInheritable Class LCDSmartie
        Implements IDisposable
        Private calls As Integer
        Private configuredMode As String = "normal"
        '
        ' ================================================================
        ' V1 CALLABLE FUNCTIONS - IMPLEMENT AT LEAST ONE
        ' Each numbered example is independently optional; pick the IDs you need.
        ' ================================================================
        ' [V1 CALLABLE] Function 1: strings are passed by the host; return the joined text.

        Public Function function1(a As String, b As String) As String
            Return a & " " & b
        End Function
        ' [V1 CALLABLE] Function 2: validate invariant decimal inputs and return the sum or a diagnostic.
        Public Function function2(a As String, b As String) As String
            Dim x, y As Double
            If Not Double.TryParse(a, NumberStyles.Float, CultureInfo.InvariantCulture, x) OrElse
               Not Double.TryParse(b, NumberStyles.Float, CultureInfo.InvariantCulture, y) Then
                Return "[Exception: Expected two numbers]"
            End If
            Return (x + y).ToString(CultureInfo.InvariantCulture)
        End Function
        ' [V1 CALLABLE] Function 3: return a custom-character command for Smartie to interpret.
        Public Function function3(a As String, b As String) As String
            Return "$CustomChar(1,0,10,31,31,14,4,0,0)$Chr(0)"
        End Function
        ' [V1 CALLABLE] Function 4: demonstrate state retained between calls until plugin shutdown.
        Public Function function4(a As String, b As String) As String
            calls += 1
            Return calls.ToString(CultureInfo.InvariantCulture)
        End Function
        ' [V1 CALLABLE] Function 20: demonstrate sparse function numbering and runtime identification.
        Public Function function20(a As String, b As String) As String
            Return Environment.Version.ToString()
        End Function
        '
        ' V1 OPTIONAL REFRESH CONTROL
        ' [V1 OPTIONAL] GetMinRefreshInterval - milliseconds; default 300 if omitted.
        Public Function GetMinRefreshInterval() As Integer
            Return 500
        End Function
        '
        ' ================================================================
        ' V1 OPTIONAL METADATA AND HELP
        ' ================================================================
        ' [V1 OPTIONAL] SmartieInfo - developer/version information, one field per line.
        Public Function SmartieInfo() As String
            Return "Developer: LCD Smartie examples" & vbLf & "Version: 1.0"
        End Function
        ' [V1 OPTIONAL] SmartieDemo - help and ready-to-insert $dll commands.
        Public Function SmartieDemo() As String
            Return String.Join(vbLf, New String() {
                "$dll(vbdotnetplugin,1,Hello,LCD)", "$dll(vbdotnetplugin,2,12.5,7.5)",
                "$dll(vbdotnetplugin,3,,)", "$dll(vbdotnetplugin,4,,)", "$dll(vbdotnetplugin,7,,)", "$dll(vbdotnetplugin,20,,)"})
        End Function
        '
        ' V1 OPTIONAL MANAGED CLEANUP
        ' [V1 OPTIONAL] SmartieFini - release resources owned by the plugin.
        Public Sub SmartieFini()
            calls = 0
        End Sub
        ' [V1 OPTIONAL] IDisposable cleanup; safe after SmartieFini.
        Public Sub Dispose() Implements IDisposable.Dispose
            ' Release owned resources here.
        End Sub

        ' ================================================================
        ' V2 OPTIONAL CAPABILITY - STRUCTURED FUNCTION DESCRIPTIONS
        ' ================================================================
        ' [V2 OPTIONAL] SmartieDescribe - omit this whole method for V1-only.
        ' Older Smartie versions ignore this method/export. No V2 field or
        ' callback is required to load or call a plugin with the V1 contract.
        '
        ' Required to use this optional V2 capability:
        '   Root: api (integer 2), functions (array of descriptions).
        '   Function: id (actual implemented number 1..20), parameters (array
        '   with zero, one or two objects in argument order). [] means no inputs.
        ' V2 OPTIONAL (build 120+): function alias is a stable callable name.
        ' It must begin with an ASCII letter, then use letters, digits or underscore
        ' (1-48 characters). Names are case-insensitive and unique within this DLL.
        ' Example: $dll(vbdotnetplugin,echo,Hello,LCD)
        ' Traditional form: $dll(vbdotnetplugin,1,Hello,LCD)
        ' Keep aliases stable across releases. Duplicate or invalid aliases are ignored;
        ' numbered functions remain available. Omit alias to use only numeric calls.
        ' Recommended optional fields: function name and description; parameter
        '   name, type, description and default. Defaults are strings.
        ' Optional parameter fields: required (Boolean UI reminder), unit
        '   (display label), choices (array of string values for choice controls).
        ' Type values: text, number, integer, boolean, choice; default type text.
        ' Partial metadata is allowed; undisclosed functions still work via V1.
        ' The word required in parameter metadata is a UI hint, not ABI enforcement.
        ' Validate actual argument strings inside the numbered function, including
        ' ranges and choices. Both old screens and expressions can bypass the UI.
        ' Return metadata quickly and without side effects.
        ' The managed host encodes the returned string as UTF-8. Return a string.
        Public Function SmartieDescribe() As String
            Return "{""api"":2,""functions"":[" & _
                   "{""id"":1,""alias"":""echo"",""name"":""Echo"",""description"":""Join two strings with a space."",""parameters"":[{""name"":""First text"",""type"":""text"",""description"":""Text before the space."",""default"":""Hello"",""required"":true},{""name"":""Second text"",""type"":""text"",""description"":""Text after the space."",""default"":""LCD""}]}," & _
                   "{""id"":2,""alias"":""add"",""name"":""Add numbers"",""description"":""Add two decimal numbers using a dot as decimal separator."",""parameters"":[{""name"":""First number"",""type"":""number"",""description"":""First operand."",""default"":""12.5"",""required"":true},{""name"":""Second number"",""type"":""number"",""description"":""Second operand."",""default"":""7.5"",""required"":true}]}," & _
                   "{""id"":3,""alias"":""heart"",""name"":""Heart character"",""description"":""Return an inline LCD custom-character definition and display it."",""parameters"":[]}," & _
                   "{""id"":4,""alias"":""counter"",""name"":""Counter"",""description"":""Return the number of times this function has been called since initialization."",""parameters"":[]}," & _
                   "{""id"":7,""alias"":""setting_value"",""name"":""Settings value"",""description"":""Display the currently applied plugin settings without revealing passwords."",""parameters"":[]},{""id"":20,""alias"":""runtime"",""name"":""Runtime"",""description"":""Return the language or managed runtime version."",""parameters"":[]}" & _
                   "]}"
        End Function

        ' ================================================================
        ' V2 OPTIONAL CAPABILITY - USER CONFIGURATION SETTINGS
        ' ================================================================
        ' [V2 OPTIONAL] SmartieSettings returns a schema; SmartieConfigure applies values.
        ' SETTINGS WINDOW REFERENCE (LCD Smartie generates the controls)
        '
        '   Example mode *                <- name + required
        '   [ normal                  v ] <- type=choice, choices, default
        '   Choose the output mode.       <- description
        '
        ' The invisible stable key "mode" is returned to SmartieConfigure:
        '   {"mode":"normal"}
        ' Use text/integer/number for edit boxes, choice for a list,
        ' boolean for a checkbox, password for masked entry and file for Browse.
        ' An optional parameter may publish default_setting:"mode" in SmartieDescribe
        ' if a blank argument uses the configured mode. The plugin resolves the
        ' empty argument and validates explicit overrides. See the V2 showcase function8.
        ' Settings are generated, saved and restored by the host; the DLL owns its values.
        ' Implement BOTH methods/exports to enable the Settings button. Neither is required
        ' for a V1 plugin or a V2 plugin using only descriptions and aliases.
        ' JSON schema: api=2, settings array; each field has a unique key, name, type,
        ' description, default (string), optional choices (string array) and required flag.
        ' Smartie supplies a JSON object mapping keys to strings, after initialization
        ' and again following a settings change or worker reload. Return an empty string
        ' on success or a short diagnostic on rejection. Validate all values before
        ' changing state. Never return credentials in diagnostics or callable results.
        ' Settings belong to the active Smartie INI. They are restored by Smartie itself.
        ' This small example uses one closed choice, normal or upper.
        ' Use $dll(vbdotnetplugin,7,,) or $dll(vbdotnetplugin,setting_value,,) to check the applied settings.
        ' The numbered function is still an optional ordinary V1 function.
        ' ================================================================
        ' [V1 CALLABLE] Function 7 reads the active settings.
        Public Function function7(a As String, b As String) As String
            Return configuredMode
        End Function
        Public Function SmartieSettings() As String
            Return "{""api"":2,""settings"":[{""key"":""mode"",""name"":""Example mode"",""type"":""choice"",""description"":""Choose the mode returned by function7."",""default"":""normal"",""choices"":[""normal"",""upper""],""required"":true}]}"
        End Function
        Public Function SmartieConfigure(json As String) As String
            Try
                Dim serializer As New DataContractJsonSerializer(GetType(Dictionary(Of String, String)),
                    New DataContractJsonSerializerSettings With {.UseSimpleDictionaryFormat = True})
                Dim values As Dictionary(Of String, String)
                Using stream As New MemoryStream(Encoding.UTF8.GetBytes(json))
                    values = DirectCast(serializer.ReadObject(stream), Dictionary(Of String, String))
                End Using
                Dim mode As String = Nothing
                If values Is Nothing OrElse Not values.TryGetValue("mode", mode) OrElse
                    (mode <> "normal" AndAlso mode <> "upper") Then Return "Choose normal or upper."
                configuredMode = mode
                Return ""
            Catch
                Return "Invalid plugin settings."
            End Try
        End Function
    End Class
End Namespace
