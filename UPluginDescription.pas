unit UPluginDescription;

{$mode Delphi}

interface

uses Classes, SysUtils;

type
  TPluginParameterDescription = record
    Name, Kind, Description, DefaultValue, UnitName, DefaultSettingKey: String;
    Required: Boolean;
    Choices: array of String;
  end;

  TPluginFunctionDescription = record
    Id: Integer;
    Name, Description, Alias: String;
    Parameters: array of TPluginParameterDescription;
  end;

  TPluginFunctionDescriptions = array of TPluginFunctionDescription;

function ParsePluginDescription(const Text: String; Available: TStrings;
  out Functions: TPluginFunctionDescriptions): Boolean;
function IsPluginArgumentSafe(const Value: String): Boolean;
function BoundedJSON(const Text: String): Boolean;
function IsPluginFunctionAlias(const Value: String): Boolean;
function FindPluginFunctionAlias(const Functions: TPluginFunctionDescriptions;
  const Alias: String; out FunctionId: Integer): Boolean;

implementation

uses fpjson, jsonparser, LazUTF8;

function IsPluginFunctionAlias(const Value: String): Boolean;
var I: Integer;
begin
  Result := False;
  if (Length(Value) < 1) or (Length(Value) > 48) then Exit;
  if not (Value[1] in ['A'..'Z', 'a'..'z']) then Exit;
  for I := 2 to Length(Value) do
    if not (Value[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) then Exit;
  Result := True;
end;

function FindPluginFunctionAlias(const Functions: TPluginFunctionDescriptions;
  const Alias: String; out FunctionId: Integer): Boolean;
var I: Integer;
begin
  Result := False;
  FunctionId := 0;
  if not IsPluginFunctionAlias(Alias) then Exit;
  for I := 0 to High(Functions) do
    if SameText(Functions[I].Alias, Alias) then
    begin
      FunctionId := Functions[I].Id;
      Exit(True);
    end;
end;

function JSONText(Obj: TJSONObject; const Key: String; MaxLength: Integer): String;
var Item: TJSONData;
begin
  Result := '';
  Item := Obj.Find(Key, jtString);
  if Assigned(Item) then Result := UTF8Copy(Item.AsString, 1, MaxLength);
end;

// Reject excessive nesting before the JSON parser handles third-party text.
// Escaped quotation marks and brackets inside JSON strings are ignored.
function BoundedJSON(const Text: String): Boolean;
var I, Depth: Integer; Quoted, Escaped: Boolean;
begin
  Result := False;
  if (Length(Text) = 0) or (Length(Text) >= 65536) then Exit;
  Depth := 0;
  Quoted := False;
  Escaped := False;
  for I := 1 to Length(Text) do
    if Quoted then
    begin
      if Escaped then Escaped := False
      else if Text[I] = '\' then Escaped := True
      else if Text[I] = '"' then Quoted := False;
    end
    else
      case Text[I] of
        '"': Quoted := True;
        '{', '[': begin Inc(Depth); if Depth > 32 then Exit; end;
        '}', ']': begin Dec(Depth); if Depth < 0 then Exit; end;
      end;
  Result := (Depth = 0) and not Quoted;
end;

function ReadParameter(Obj: TJSONObject; Index: Integer): TPluginParameterDescription;
var Choices, Item: TJSONData; I, N: Integer; Value: String;
begin
  Result := Default(TPluginParameterDescription);
  Result.Name := JSONText(Obj, 'name', 80);
  if Result.Name = '' then Result.Name := 'Parameter ' + IntToStr(Index + 1);
  Result.Kind := LowerCase(JSONText(Obj, 'type', 20));
  if (Result.Kind <> 'number') and (Result.Kind <> 'integer') and
     (Result.Kind <> 'boolean') and (Result.Kind <> 'choice') then Result.Kind := 'text';
  Result.Description := JSONText(Obj, 'description', 1000);
  Result.DefaultValue := JSONText(Obj, 'default', 4096);
  Result.UnitName := JSONText(Obj, 'unit', 40);
  Item := Obj.Find('required', jtBoolean);
  Result.Required := Assigned(Item) and Item.AsBoolean;
  Value := JSONText(Obj, 'default_setting', 49);
  if not Result.Required and IsPluginFunctionAlias(Value) then
    Result.DefaultSettingKey := LowerCase(Value);
  Choices := Obj.Find('choices', jtArray);
  if Assigned(Choices) then
    for I := 0 to Choices.Count - 1 do
    begin
      if Length(Result.Choices) >= 32 then Break;
      Item := Choices.Items[I];
      if Item.JSONType <> jtString then Continue;
      Value := UTF8Copy(Item.AsString, 1, 200);
      if not IsPluginArgumentSafe(Value) then Continue;
      N := Length(Result.Choices);
      SetLength(Result.Choices, N + 1);
      Result.Choices[N] := Value;
    end;
  if Result.Kind = 'boolean' then
  begin
    SetLength(Result.Choices, 2);
    Result.Choices[0] := 'true';
    Result.Choices[1] := 'false';
  end;
end;

function ParsePluginDescription(const Text: String; Available: TStrings;
  out Functions: TPluginFunctionDescriptions): Boolean;
var Root, Items, Item, IdValue, Params, Param: TJSONData;
    Obj: TJSONObject; I, J, N, Id: Integer; Seen: array[1..20] of Boolean;
    DuplicateAlias: array of Boolean; AliasValue: TJSONData;
    Info: TPluginFunctionDescription;
begin
  Functions := nil;
  Result := False;
  if not Assigned(Available) or not BoundedJSON(Text) then Exit;
  Root := nil;
  try
    try
      Root := GetJSON(Text, True);
      if Root.JSONType <> jtObject then Exit;
      Obj := TJSONObject(Root);
      IdValue := Obj.Find('api', jtNumber);
      if not Assigned(IdValue) or (IdValue.AsJSON <> '2') then Exit;
      Items := Obj.Find('functions', jtArray);
      if not Assigned(Items) then Exit;
      FillChar(Seen, SizeOf(Seen), 0);
      for I := 0 to Items.Count - 1 do
      begin
        Item := Items.Items[I];
        if Item.JSONType <> jtObject then Continue;
        Obj := TJSONObject(Item);
        IdValue := Obj.Find('id', jtNumber);
        if not Assigned(IdValue) or not TryStrToInt(IdValue.AsJSON, Id) then Continue;
        if (Id < 1) or (Id > 20) then Continue;
        if Seen[Id] or (Available.IndexOf(IntToStr(Id)) < 0) then Continue;
        Params := Obj.Find('parameters', jtArray);
        if not Assigned(Params) or (Params.Count > 2) then Continue;
        Info := Default(TPluginFunctionDescription);
        Info.Id := Id;
        Info.Name := JSONText(Obj, 'name', 100);
        if Info.Name = '' then Info.Name := 'Function ' + IntToStr(Id);
        Info.Description := JSONText(Obj, 'description', 1000);
        AliasValue := Obj.Find('alias', jtString);
        if Assigned(AliasValue) and IsPluginFunctionAlias(AliasValue.AsString) then
          Info.Alias := LowerCase(AliasValue.AsString);
        SetLength(Info.Parameters, Params.Count);
        for J := 0 to Params.Count - 1 do
        begin
          Param := Params.Items[J];
          if Param.JSONType <> jtObject then Break;
          Info.Parameters[J] := ReadParameter(TJSONObject(Param), J);
        end;
        if (Length(Info.Parameters) > 0) and (Info.Parameters[High(Info.Parameters)].Name = '') then Continue;
        N := Length(Functions);
        SetLength(Functions, N + 1);
        Functions[N] := Info;
        Seen[Id] := True;
      end;
      // Ambiguous names must never execute the wrong numbered function.
      // Disable all conflicting names, leaving their numbered calls available.
      SetLength(DuplicateAlias, Length(Functions));
      for I := 0 to High(Functions) do
        if Functions[I].Alias <> '' then
          for J := I + 1 to High(Functions) do
            if SameText(Functions[I].Alias, Functions[J].Alias) then
            begin DuplicateAlias[I] := True; DuplicateAlias[J] := True; end;
      for I := 0 to High(Functions) do
        if DuplicateAlias[I] then Functions[I].Alias := '';
      Result := Length(Functions) > 0;
      // A partial description should still expose every callable function.
      // Pure legacy plugins continue to use their existing examples list.
      if Result then
        for I := 1 to 20 do
          if not Seen[I] and (Available.IndexOf(IntToStr(I)) >= 0) then
          begin
            Info := Default(TPluginFunctionDescription);
            Info.Id := I;
            Info.Name := 'Function ' + IntToStr(I);
            Info.Description := 'The plugin provides no description for this function.';
            SetLength(Info.Parameters, 2);
            for J := 0 to 1 do
            begin
              Info.Parameters[J].Name := 'Parameter ' + IntToStr(J + 1);
              Info.Parameters[J].Kind := 'text';
            end;
            N := Length(Functions);
            SetLength(Functions, N + 1);
            Functions[N] := Info;
          end;
    except
      Functions := nil;
      Result := False;
    end;
  finally Root.Free; end;
end;

// Existing $dll syntax uses commas outside parentheses as argument separators.
// Nested Smartie expressions remain legal; do not generate broken commands.
function IsPluginArgumentSafe(const Value: String): Boolean;
var I, Depth: Integer;
begin
  Depth := 0;
  for I := 1 to Length(Value) do
    case Value[I] of
      '(': Inc(Depth);
      ')': begin Dec(Depth); if Depth < 0 then Exit(False); end;
      ',': if Depth = 0 then Exit(False);
      #0, #10, #13: Exit(False);
    end;
  Result := Depth = 0;
end;

end.
