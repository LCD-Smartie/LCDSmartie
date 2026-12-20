library AndroidServer;

{$MODE Delphi}

{.$R *.res}

uses
  IniFiles,Windows,SysUtils,SyncObjs,Math,Classes, IdContext, IdBaseComponent, IdComponent, IdCustomTCPServer,
  IdTCPServer, IdGlobal;

(*

 revhist

1.0 initial driver

*)

const
  DLLProjectName = 'Android Display DLL';
  Version = 'v1.1';
  MaxConnections = 10;
  MaxWidth = 100;
  MaxHeight = 32;

type
   TAndroidServer = class(Tobject)
  Public
    procedure InitDisplay(SizeX: byte; SizeY: byte);
    procedure IdTCPServer1Connect(AContext: TIdContext);
    procedure IdTCPServer1Execute(AContext: TIdContext);
    procedure IdTCPServer1Disconnect(AContext: TIdContext);
    procedure IdTCPServer1Exception(AContext: TIdContext; Ex: Exception);
  end;

type
  TCustomArray = array[0..7] of byte;
  TCustomChars = array[1..8] of TCustomArray;

type
  TConnectionContext = record
   Context: TIdContext;
  end;


var
  AndroidServer : TAndroidServer;
  IdTCPServer1: TIdTCPServer;
  ConnectionContexts: Array[1..MaxConnections] of TConnectionContext;
  CustomChars: TCustomChars;
  SzX,SzY: byte;
  CurrentX: byte;
  CurrentY: byte;
  InitError: String;
  FrameBuffer : array[1..MaxWidth*MaxHeight] of byte;
/////////////////////////////////////////////////////////////////////////////
/////////////////////////////////////////////////////////////////////////////

procedure TAndroidServer.IdTCPServer1Connect(AContext: TIdContext);
var
  loop, i, j: integer;
begin
  try
    AContext.Connection.IOHandler.DefStringEncoding := IndyTextEncoding_ASCII;
    AContext.Connection.IOHandler.DefAnsiEncoding := IndyTextEncoding_ASCII;
    for loop := 1 to MaxConnections do
    begin
      if not assigned(ConnectionContexts[loop].Context) then
      begin
        ConnectionContexts[loop].Context := AContext;

        // send the size
        ConnectionContexts[loop].Context.Connection.IOHandler.Write(Chr($FE)+'A'+Chr(szY)+Chr(SzX));

        // send the custom char list
        for i := 1 to 8 do
        begin
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(Chr($FE)+'N'+Chr(i));
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,0]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,1]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,2]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,3]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,4]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,5]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,6]);
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(CustomChars[i,7]);
        end;

        // send the current frame buffer
        for i := 1 to szY do
        begin
          ConnectionContexts[loop].Context.Connection.IOHandler.Write(Chr($FE)+'G'+Chr(1)+Chr(i));
          for j := (i - 1) * SzX + 1 to i * SzX do
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(FrameBuffer[j]);
        end;
        Break;
      end;
    end;
  except
  end;
end;

procedure TAndroidServer.IdTCPServer1Execute(AContext: TIdContext);
begin
  sleep(1); // we need this procedure for indy sockets to work even though it does nothing
end;

procedure TAndroidServer.IdTCPServer1Disconnect(AContext: TIdContext);
var
  loop: integer;
begin
  try
    for loop := 1 to MaxConnections do
      if assigned(ConnectionContexts[loop].Context) then
        if ConnectionContexts[loop].Context.Equals(AContext) then
          ConnectionContexts[loop].Context := nil;
  except
  end;
end;

procedure TAndroidServer.IdTCPServer1Exception(AContext: TIdContext; Ex: Exception);
begin

end;

procedure TAndroidServer.InitDisplay(SizeX: byte; SizeY: byte);
begin
  if (SizeX = 0) or (SizeX > MaxWidth) or (SizeY = 0) or (SizeY > MaxHeight) then
    raise Exception.Create('Invalid LCD size');
  SzX := SizeX;
  SzY := SizeY;
  CurrentX := 1;
  CurrentY := 1;
  FillChar(FrameBuffer, SizeOf(FrameBuffer), Ord(' '));
  IdTCPServer1 := TIdTCPServer.Create;
  IdTCPServer1.DefaultPort := 6000;
  IdTCPServer1.OnConnect := IdTCPServer1Connect;
  IdTCPServer1.OnExecute := IdTCPServer1Execute;
  IdTCPServer1.OnDisconnect := IdTCPServer1Disconnect;
  IdTCPServer1.OnException := IdTCPServer1Exception;
  with IdTCPServer1.Bindings.Add do
  begin
    IP := '0.0.0.0';
    Port := 6000;
  end;
  IdTCPServer1.Active := True;
end;

procedure DISPLAYDLL_Write(Str: PChar); stdcall;
var
  Loop, Count: Integer;
  S: String;
  ContextList: TList;
  Context: TIdContext;
begin
  S := Str;
  if (S = '') or not Assigned(IdTCPServer1) then Exit;
  if (CurrentY >= 1) and (CurrentY <= SzY) and
     (CurrentX >= 1) and (CurrentX <= SzX) then
  begin
    Count := Min(Length(S), SzX - CurrentX + 1);
    Move(S[1], FrameBuffer[CurrentX + (CurrentY - 1) * SzX], Count);
    Inc(CurrentX, Count);
  end;
  ContextList := IdTCPServer1.Contexts.LockList;
  try
    for Loop := 1 to MaxConnections do
    begin
      Context := ConnectionContexts[Loop].Context;
      if Assigned(Context) and (ContextList.IndexOf(Context) >= 0) then
      try
        Context.Connection.IOHandler.Write(S);
      except
        // Another connected display can still receive this row.
      end;
    end;
  finally
    IdTCPServer1.Contexts.UnlockList;
  end;
end;

procedure DISPLAYDLL_SetPosition(X, Y: byte); stdcall;
var
  loop: integer;
begin
  CurrentX := X;
  CurrentY := Y;
  try
    for loop := 1 to MaxConnections do
      if assigned(ConnectionContexts[loop].Context) then
        if ConnectionContexts[loop].Context.Connection.Connected then
          begin
           ConnectionContexts[loop].Context.Connection.IOHandler.Write(Chr($FE)+'G'+Chr(x)+Chr(y));
          end;
  except
  end;
end;

procedure DISPLAYDLL_CustomChar(index : byte; Data : TCustomArray); stdcall;
var
  loop: integer;
// define custom character
begin
  // save the custom chars for display re-inits
  CustomChars[index] := Data;
  try
    for loop := 1 to MaxConnections do
      if assigned(ConnectionContexts[loop].Context) then
        if ConnectionContexts[loop].Context.Connection.Connected then
          begin
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Chr($FE)+'N'+Chr(index));
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[0]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[1]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[2]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[3]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[4]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[5]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[6]);
            ConnectionContexts[loop].Context.Connection.IOHandler.Write(Data[7]);
        end;
  except
  end;
end;

function DISPLAYDLL_ReadKey : word; stdcall;
// return 00xx upon success, FF00 on fail
var
  loop: integer;
begin
  Result := $FF00;
  try
    for loop := 1 to MaxConnections do
    if assigned(ConnectionContexts[loop].Context) then
    begin
      if ConnectionContexts[loop].Context.Connection.IOHandler.InputBuffer.Size > 0 then
      begin
       Result := ConnectionContexts[loop].Context.Connection.IOHandler.ReadByte;

      end;
    end;
  except
  end;
end;

function DISPLAYDLL_Init(SizeX, SizeY: byte; StartupParameters: PChar; OK: pboolean): PChar; stdcall;
begin
  OK^ := False;
  try
    AndroidServer := TAndroidServer.Create;
    AndroidServer.InitDisplay(SizeX, SizeY);
    OK^ := True;
    Result := PChar(DLLProjectName + ' ' + Version + #0);
  except
    on E: Exception do
    begin
      InitError := E.Message;
      FreeAndNil(IdTCPServer1);
      FreeAndNil(AndroidServer);
      Result := PChar(InitError);
    end;
  end;
end;

procedure DISPLAYDLL_Flush; stdcall;
var
  Loop: Integer;
  ContextList: TList;
  Context: TIdContext;
begin
  if not Assigned(IdTCPServer1) then Exit;
  ContextList := IdTCPServer1.Contexts.LockList;
  try
    for Loop := 1 to MaxConnections do
    begin
      Context := ConnectionContexts[Loop].Context;
      if Assigned(Context) and (ContextList.IndexOf(Context) >= 0) then
      try
        if Context.Connection.IOHandler.WriteBufferingActive then
          Context.Connection.IOHandler.WriteBufferFlush;
      except
        // A disconnected client must not prevent flushing other clients.
      end;
    end;
  finally
    IdTCPServer1.Contexts.UnlockList;
  end;
end;

procedure DISPLAYDLL_Done; stdcall;
begin
  if Assigned(IdTCPServer1) then
  begin
    try
      DISPLAYDLL_Flush;
      IdTCPServer1.Active := False;
    finally
      FreeAndNil(IdTCPServer1);
    end;
  end;
  FreeAndNil(AndroidServer);
end;

function DISPLAYDLL_DefaultParameters : pchar; stdcall;
begin
  DISPLAYDLL_DefaultParameters := pchar('0.0.0.0' + #0);
end;

function DISPLAYDLL_Usage : pchar; stdcall;
begin
  Result := pchar('Usage: listen ip address(TBD)' + #0);
end;

function DISPLAYDLL_DriverName : pchar; stdcall;
begin
  Result := PChar(DLLProjectName + ' ' + Version + #0);
end;

// don't forget to export the funtions, else nothing works :)
exports
  DISPLAYDLL_Write,
  DISPLAYDLL_SetPosition,
  DISPLAYDLL_CustomChar,
  DISPLAYDLL_ReadKey,
  DISPLAYDLL_DefaultParameters,
  DISPLAYDLL_Usage,
  DISPLAYDLL_DriverName,
  DISPLAYDLL_Flush,
  DISPLAYDLL_Done,
  DISPLAYDLL_Init;
begin
end.

