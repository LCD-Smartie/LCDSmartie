unit UActionRules;

{$mode delphi}

interface

uses SysUtils, UConfig;

type
  TActionEvaluation = record
    Signature, Value, ModeUsed, Error: String;
    Evaluated, Matched: Boolean;
    LastFired: TDateTime;
  end;
  TActionEvaluations = array[1..MaxActions] of TActionEvaluation;

function ActionMode(const Value: String): String;
function ActionOperator(const Code: String): String;
function ActionOperatorCode(const Symbol: String): String;
function ActionSignature(const Variable, Code, Target, Command, Mode: String): String;
procedure CompareActionValues(const Actual, Target, Code, Mode: String;
  var Evaluation: TActionEvaluation);
function ActionHasRelease(const Command: String): Boolean;

implementation

uses Math;

type
  TActionNumber = record
    IsInteger, Negative: Boolean;
    Magnitude: QWord;
    FloatValue: Extended;
  end;

function ActionMode(const Value: String): String;
begin
  if SameText(Value, 'Number') then Result := 'Number'
  else if SameText(Value, 'Text') then Result := 'Text'
  else Result := 'Auto';
end;

const ActionOperators: array[0..5] of String = ('>', '<', '=', '<=', '>=', '<>');

function ActionOperator(const Code: String): String;
var Index: Integer;
begin
  if TryStrToInt(Code, Index) and (Index >= Low(ActionOperators)) and
    (Index <= High(ActionOperators)) then Result := ActionOperators[Index]
  else Result := '';
end;

function ActionOperatorCode(const Symbol: String): String;
var Index: Integer;
begin
  for Index := Low(ActionOperators) to High(ActionOperators) do
    if ActionOperators[Index] = Symbol then Exit(IntToStr(Index));
  Result := '';
end;

function ActionSignature(const Variable, Code, Target, Command, Mode: String): String;
begin
  Result := Variable + #30 + Code + #30 + Target + #30 + Command + #30 + ActionMode(Mode);
end;

function TryActionNumber(const Value: String; out Number: TActionNumber): Boolean;
var
  Text: String;
  SignedValue: Int64;
  Settings: TFormatSettings;
begin
  Number := Default(TActionNumber);
  Text := Trim(Value);
  if Text = '' then Exit(False);
  if TryStrToInt64(Text, SignedValue) then
  begin
    Number.IsInteger := True;
    Number.Negative := SignedValue < 0;
    if Number.Negative then Number.Magnitude := QWord(-(SignedValue + 1)) + 1
    else Number.Magnitude := QWord(SignedValue);
    Number.FloatValue := SignedValue;
    Exit(True);
  end;
  if (Text[1] <> '-') and TryStrToQWord(Text, Number.Magnitude) then
  begin
    Number.IsInteger := True;
    Number.FloatValue := Number.Magnitude;
    Exit(True);
  end;
  Settings := DefaultFormatSettings;
  Settings.ThousandSeparator := #0;
  Result := TryStrToFloat(Text, Number.FloatValue, Settings);
  if not Result then
  begin
    // Plugins commonly return a dot decimal even on comma-decimal systems (and vice versa).
    if Settings.DecimalSeparator = '.' then Settings.DecimalSeparator := ','
    else Settings.DecimalSeparator := '.';
    Result := TryStrToFloat(Text, Number.FloatValue, Settings);
  end;
  Result := Result and not IsNan(Number.FloatValue) and not IsInfinite(Number.FloatValue);
end;

function CompareNumbers(const A, B: TActionNumber): Integer;
begin
  if A.IsInteger and B.IsInteger then
  begin
    if A.Negative <> B.Negative then
    begin
      if A.Negative then Exit(-1) else Exit(1);
    end;
    if A.Magnitude < B.Magnitude then Result := -1
    else if A.Magnitude > B.Magnitude then Result := 1
    else Result := 0;
    if A.Negative then Result := -Result;
  end
  else if A.FloatValue < B.FloatValue then Result := -1
  else if A.FloatValue > B.FloatValue then Result := 1
  else Result := 0;
end;

procedure CompareActionValues(const Actual, Target, Code, Mode: String;
  var Evaluation: TActionEvaluation);
var
  A, B: TActionNumber;
  Requested: String;
  ActualNumeric, TargetNumeric, BothNumbers: Boolean;
  Comparison, OperatorIndex: Integer;
begin
  Evaluation.Evaluated := True;
  Evaluation.Value := Actual;
  Evaluation.Matched := False;
  Evaluation.Error := '';
  Requested := ActionMode(Mode);
  ActualNumeric := False;
  TargetNumeric := False;
  if Requested <> 'Text' then
  begin
    ActualNumeric := TryActionNumber(Actual, A);
    TargetNumeric := TryActionNumber(Target, B);
  end;
  BothNumbers := ActualNumeric and TargetNumeric;
  if (Requested = 'Auto') and (ActualNumeric <> TargetNumeric) then
  begin
    Evaluation.ModeUsed := 'Mixed';
    Evaluation.Error := 'Number and text cannot be compared in Auto mode. Choose Text for a deliberate text comparison.';
    Exit;
  end;
  if (Requested = 'Number') and not BothNumbers then
  begin
    Evaluation.ModeUsed := 'Number';
    Evaluation.Error := 'Both operands must be valid numbers.';
    Exit;
  end;
  if (Requested <> 'Text') and BothNumbers then
  begin
    Evaluation.ModeUsed := 'Number';
    Comparison := CompareNumbers(A, B);
  end
  else
  begin
    Evaluation.ModeUsed := 'Text';
    // Preserve the case-sensitive lexical comparison used by existing rules.
    Comparison := CompareStr(Actual, Target);
  end;
  if not TryStrToInt(Code, OperatorIndex) then OperatorIndex := -1;
  case OperatorIndex of
    0: Evaluation.Matched := Comparison > 0;
    1: Evaluation.Matched := Comparison < 0;
    2: Evaluation.Matched := Comparison = 0;
    3: Evaluation.Matched := Comparison <= 0;
    4: Evaluation.Matched := Comparison >= 0;
    5: Evaluation.Matched := Comparison <> 0;
  else Evaluation.Error := 'Unknown comparison operator.';
  end;
end;

function ActionHasRelease(const Command: String): Boolean;
begin
  // These existing commands also update their output on a falling condition edge.
  Result := (Pos('GPO(', Command) <> 0) or (Pos('DisableScreen(', Command) <> 0);
end;

end.
