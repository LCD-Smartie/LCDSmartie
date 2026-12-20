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
    SenderInfo : TSenderInfo;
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
  SenderInfo.ClientActive := False;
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

procedure TSenderDataThread.DoUpdate;
var
  Loop: integer;
  s: string;
   // technically we dont support lines greater than 100 but
   // I should make this fit MaxLineLen if there is one
  BufferArray, Header: TIdBytes;
  HeaderRead: Boolean;
  linelen, linenum: integer;
begin
  // make a delay that depends on the refresh interval rather than sleeping in the update thread
  if (SkipRefresh > 0) then
  begin
    dec(SkipRefresh);
    exit;
  end;
  if not (SenderInfo.ClientIP = '0') then
  begin
    if not SenderInfo.ClientActive then
    begin
      FreeAndNil(IdTCPClient1);
      IdTCPClient1 := TIdTCPClient.Create(nil);
      if SenderInfo.ClientSSL then
      begin
        cSSL := TIdSSLIOHandlerSocketOpenSSL.Create( IdTCPClient1 );
        cSSL.SSLOptions.SSLVersions := [sslvTLSv1_2];
        cSSL.PassThrough := false;
        IdTCPClient1.IOHandler := cSSL;
      end;
      if not (SenderInfo.ClientIP = '') and
        not (SenderInfo.ClientPort = '') then
      begin
        try
          IdTCPClient1.Host := SenderInfo.ClientIP;
          IdTCPClient1.Port := StrToInt(SenderInfo.ClientPort);
          SenderInfo.ClientActive := true;
          IdTCPClient1.Connect;
          IdTCPClient1.ReadTimeout := 1000;
          IdTCPClient1.IOHandler.DefStringEncoding := IndyTextEncoding_ASCII;
          IdTCPClient1.IOHandler.DefAnsiEncoding := IndyTextEncoding_ASCII;
          IdTCPClient1.IOHandler.WriteLn(SenderInfo.Password+#13#10);
          fDataLock.Enter;
          try
            RLine := Default(TScreenText);
          finally
            fDataLock.Leave;
          end;
        except
          on E : Exception do
          begin
            SetReadError(E.Message);
            FreeAndNil(IdTCPClient1);
            SenderInfo.ClientActive := false;
            SkipRefresh := 100;  // don't hammer the server. SkipRefresh x refresh interval
            exit;
          end;
        end;
      end;
      SenderInfo.LastClientIP := SenderInfo.ClientIP;
      SenderInfo.LastClientPort := SenderInfo.ClientPort;
    end;

    if not (SenderInfo.LastClientIP = SenderInfo.ClientIP) or
      not (SenderInfo.LastClientPort = SenderInfo.ClientPort) then
    begin
      IdTCPClient1.Disconnect(true);
      FreeAndNil(IdTCPClient1);
      SenderInfo.ClientActive := false; // address change force re-connect
    end;

    if SenderInfo.ClientActive then
    begin
      // The protocol sends individual row packets, without a frame row count.
      // Consume available packets regardless of the sending display's height.
      for Loop := 1 to MaxLines do
      begin
        HeaderRead := False;
        try
          if (Loop > 1) and IdTCPClient1.IOHandler.InputBufferIsEmpty then Break;
          SetLength(Header, 0);
          IdTCPClient1.IOHandler.ReadBytes(Header, 2, False);
          HeaderRead := True;
          linenum := Header[0];
          linelen := Header[1];
          SetLength(BufferArray, 0);
          IdTCPClient1.IOHandler.ReadBytes(BufferArray, linelen, False);
          if (linenum < Low(RLine)) or (linenum > High(RLine)) then Continue;
          SetLength(s, linelen);
          if linelen > 0 then Move(BufferArray[0], s[1], linelen);
          fDataLock.Enter;
          try
            RLine[linenum] := s;
          finally
            fDataLock.Leave;
          end;
        except
          on E: EIdReadTimeOut do
          begin
            // A timeout after consuming a header would otherwise desynchronise the stream.
            if HeaderRead then
            begin
              SetReadError(E.Message);
              SenderInfo.ClientActive := False;
              FreeAndNil(IdTCPClient1);
            end;
            Exit;
          end;
          on E: Exception do
          begin
            SetReadError(E.Message);
            SenderInfo.ClientActive := False;
            FreeAndNil(IdTCPClient1);
            Exit;
          end;
        end;
      end;
    end;

  end;
end;

procedure TSenderDataThread.ResolveVariables(var Line : string);
var
  args: Array [1..maxArgs] of String;
  prefix, postfix: String;
  numArgs: Cardinal;
  Row: Integer;
begin
  if Pos(SenderKeyPrefix, Line) = 0 then Exit;
  while DecodeArgs(Line, '$Sender', maxArgs, args, prefix, postfix, numArgs) do
  begin
    try
      RequiredParameters(numArgs, 5, 5);
      SenderInfo.ClientIP := LCDSmartieDisplayForm.Data.change(args[1]);
      SenderInfo.ClientPort := LCDSmartieDisplayForm.Data.change(args[2]);
      SenderInfo.Password := LCDSmartieDisplayForm.Data.change(args[3]);
      SenderInfo.ClientSSL := Boolean(StrToInt(LCDSmartieDisplayForm.Data.change(args[4])));
      Row := StrToInt(LCDSmartieDisplayForm.Data.change(args[5]));
      if (Row < Low(RLine)) or (Row > High(RLine)) then
        raise ERangeError.Create('Remote line index out of range');
      fDataLock.Enter;
      try
        Line := prefix + RenderCachedScreenValue(RLine[Row]) + postfix;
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
