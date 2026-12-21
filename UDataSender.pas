unit UDataSender;

{$MODE Delphi}

interface

uses
  SysUtils, DataThread, IdGlobal, classes,
  IdBaseComponent, IdComponent, IdTCPConnection, IdTCPClient, IdSSLOpenSSL, UMain,
  IdExceptionCore, UConfig;

const
  SenderKeyPrefix = '$Sender';

type
  TSenderInfo = record
  ClientActive: boolean;
  ClientSSL: boolean;
  ClientIP: string;
  ClientPort: string;
  LastClientIP: string;
  LastClientPort: string;
  Password: string;
end;

TSenderDataThread = class(TDataThread)
  private
    SenderInfo, ConnectedInfo: TSenderInfo;
    ClientActive: Boolean;
    IdTCPClient1: TIdTCPClient;
    cSSL: TIdSSLIOHandlerSocketOpenSSL;
    RLine: TScreenText;
    SkipRefresh: integer;
    procedure SetReadError(const MessageText: String);
  protected
    function AllowRefresh : boolean; override;
    procedure  DoUpdate; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure  ResolveVariables(var Line : string); override;
  end;


implementation

uses
  UUtils;

constructor TSenderDataThread.Create;
begin
    SenderInfo.ClientIP := '0';
  inherited Create(10);
end;

destructor TSenderDataThread.Destroy;
begin
  ClientActive := False;
  FreeAndNil(IdTCPClient1);
  inherited;
end;

function TSenderDataThread.AllowRefresh : boolean;
begin
  Result := true;
end;

procedure TSenderDataThread.SetReadError(const MessageText: String);
var
  Row: Integer;
  ErrorValue: String;
begin
  ErrorValue := CacheScreenException('[Sender: ' + MessageText + ']');
  fDataLock.Enter;
  try
    for Row := Low(RLine) to High(RLine) do
      RLine[Row] := ErrorValue;
  finally
    fDataLock.Leave;
  end;
end;

function SameSender(const A, B: TSenderInfo): Boolean;
begin
  Result := (A.ClientIP = B.ClientIP) and (A.ClientPort = B.ClientPort) and
    (A.Password = B.Password) and (A.ClientSSL = B.ClientSSL);
end;

procedure TSenderDataThread.DoUpdate;
var
  Loop, LineLen, LineNum: Integer;
  S: String;
  BufferArray, Header: TIdBytes;
  HeaderRead: Boolean;
  Requested: TSenderInfo;
begin
  // Only the worker owns the socket. The main thread publishes a complete
  // request under the lock, so a password or SSL change also reconnects.
  fDataLock.Enter;
  try Requested := SenderInfo;
  finally fDataLock.Leave; end;
  if not SameSender(ConnectedInfo, Requested) then
  begin
    FreeAndNil(IdTCPClient1);
    ClientActive := False;
    ConnectedInfo := Requested;
    SkipRefresh := 0;
    fDataLock.Enter;
    try RLine := Default(TScreenText);
    finally fDataLock.Leave; end;
  end;
  if Terminated or (Requested.ClientIP = '') or (Requested.ClientIP = '0') then Exit;
  if SkipRefresh > 0 then
  begin
    Dec(SkipRefresh);
    Exit;
  end;
  if not ClientActive then
  begin
    FreeAndNil(IdTCPClient1);
    try
      IdTCPClient1 := TIdTCPClient.Create(nil);
      IdTCPClient1.ConnectTimeout := 2000;
      IdTCPClient1.ReadTimeout := 1000;
      if Requested.ClientSSL then
      begin
        cSSL := TIdSSLIOHandlerSocketOpenSSL.Create(IdTCPClient1);
        cSSL.SSLOptions.SSLVersions := [sslvTLSv1_2];
        cSSL.PassThrough := False;
        IdTCPClient1.IOHandler := cSSL;
      end;
      IdTCPClient1.Host := Requested.ClientIP;
      IdTCPClient1.Port := StrToInt(Requested.ClientPort);
      IdTCPClient1.Connect;
      IdTCPClient1.IOHandler.DefStringEncoding := IndyTextEncoding_ASCII;
      IdTCPClient1.IOHandler.DefAnsiEncoding := IndyTextEncoding_ASCII;
      IdTCPClient1.IOHandler.WriteLn(Requested.Password);
      ClientActive := True;
    except
      on E: Exception do
      begin
        SetReadError(E.Message);
        FreeAndNil(IdTCPClient1);
        ClientActive := False;
        SkipRefresh := 100;
        Exit;
      end;
    end;
  end;

  for Loop := 1 to MaxLines do
  begin
    if Terminated then Exit;
    HeaderRead := False;
    try
      if (Loop > 1) and IdTCPClient1.IOHandler.InputBufferIsEmpty then Break;
      SetLength(Header, 0);
      IdTCPClient1.IOHandler.ReadBytes(Header, 2, False);
      HeaderRead := True;
      LineNum := Header[0];
      LineLen := Header[1];
      SetLength(BufferArray, 0);
      IdTCPClient1.IOHandler.ReadBytes(BufferArray, LineLen, False);
      if (LineNum < Low(RLine)) or (LineNum > High(RLine)) then Continue;
      SetLength(S, LineLen);
      if LineLen > 0 then Move(BufferArray[0], S[1], LineLen);
      fDataLock.Enter;
      try
        if SameSender(Requested, SenderInfo) then RLine[LineNum] := S;
      finally fDataLock.Leave; end;
    except
      on E: EIdReadTimeOut do
      begin
        // An idle connected sender may legitimately leave the same display
        // on screen. Only a timeout after consuming a header loses framing.
        if HeaderRead then
        begin
          SetReadError(E.Message);
          ClientActive := False;
          FreeAndNil(IdTCPClient1);
        end;
        Exit;
      end;
      on E: Exception do
      begin
        SetReadError(E.Message);
        ClientActive := False;
        FreeAndNil(IdTCPClient1);
        SkipRefresh := 100;
        Exit;
      end;
    end;
  end;
end;

procedure TSenderDataThread.ResolveVariables(var Line : string);
var
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  Row, Port, SSL: Integer;
  Requested: TSenderInfo;
begin
  if Pos(SenderKeyPrefix, Line) = 0 then Exit;
  while DecodeArgs(Line, '$Sender', maxArgs, args, prefix, postfix, numArgs) do
  begin
    try
      RequiredParameters(numArgs, 5, 5);
      Requested.ClientIP := LCDSmartieDisplayForm.Data.change(args[1]);
      Requested.ClientPort := LCDSmartieDisplayForm.Data.change(args[2]);
      Requested.Password := LCDSmartieDisplayForm.Data.change(args[3]);
      if not TryStrToInt(Requested.ClientPort, Port) or (Port < 1) or (Port > 65535) then
        raise ERangeError.Create('Remote port out of range');
      if not TryStrToInt(LCDSmartieDisplayForm.Data.change(args[4]), SSL) or not (SSL in [0,1]) then
        raise EConvertError.Create('SSL must be 0 or 1');
      Requested.ClientSSL := SSL = 1;
      Row := StrToInt(LCDSmartieDisplayForm.Data.change(args[5]));
      if (Row < Low(RLine)) or (Row > High(RLine)) then
        raise ERangeError.Create('Remote line index out of range');
      fDataLock.Enter;
      try
        if not SameSender(SenderInfo, Requested) then
        begin
          SenderInfo := Requested;
          RLine := Default(TScreenText);
        end;
        // The sender transmits rendered characters, so dollars are literal.
        Line := prefix + EscapeScreenLiterals(RenderCachedScreenValue(RLine[Row])) + postfix;
      finally
        fDataLock.Leave;
      end;
    except
      on E: Exception do
        Line := prefix + PrintException('[Sender: ' + E.Message + ']') + postfix;
    end;
  end;
end;

end.
