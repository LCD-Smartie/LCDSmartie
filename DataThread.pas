unit DataThread;

interface

uses
  Classes, SyncObjs;

type
  TDataThread = class(TThread)
  private
    fRefresh : boolean;
    fInterval : longint;
    fActive : boolean;
  protected
    fDataLock : TCriticalSection;  // Protects mail, data + main thread
    function AllowRefresh : boolean; virtual;
    procedure  DoUpdate; virtual;
    procedure SetActive(Value : boolean); virtual;
    function UsesCOMObjects : boolean; virtual;
  public
    constructor Create(AInterval : longint);
    destructor Destroy; override;
    procedure  Execute; override;
    procedure  Refresh;
    procedure  ForceRefresh;
    procedure  ResolveVariables(var Line : string); virtual;
    property Active : boolean read fActive write SetActive;
  end;

implementation

uses
  ActiveX, Windows, SysUtils;

constructor TDataThread.Create(AInterval : longint);
begin
  fInterval := AInterval;
  fDataLock := SyncObjs.TCriticalSection.Create;
  FreeOnTerminate := false;
  inherited Create(true);  // create in suspended mode;
end;

destructor TDataThread.Destroy;
begin
  inherited;
  fDataLock.Free;
end;

function TDataThread.UsesCOMObjects : boolean;
begin
  result := false;
end;

function TDataThread.AllowRefresh : boolean;
begin
  Result := false;
end;

procedure TDataThread.SetActive(Value : boolean);
begin
  fActive := Value;
end;

procedure TDataThread.Refresh;
begin
  if AllowRefresh then
    fRefresh := true;
end;

procedure TDataThread.ForceRefresh;
begin
  fRefresh := true;
end;

procedure TDataThread.Execute;
var
  WaitLoop: LongInt;
  COMInitialized: Boolean;
  LastError: String;
begin
  COMInitialized := False;
  LastError := '';
  if UsesCOMObjects then COMInitialized := Succeeded(CoInitialize(nil));
  try
    while not Terminated do
    begin
      try
        DoUpdate;
        LastError := '';
      except
        on E: Exception do
        begin
          if Terminated then Break;
          // An unexpected provider failure must not permanently stop updates.
          if LastError <> E.Message then
          begin
            LastError := E.Message;
            OutputDebugString(PChar(ClassName + ': ' + E.Message));
          end;
          for WaitLoop := 1 to 25 do
          begin
            if Terminated then Break;
            Sleep(10);
          end;
        end;
      end;
      fRefresh := False;
      for WaitLoop := 1 to (fInterval div 10)-20 do
      begin
        if Terminated or fRefresh then Break;
        Sleep(10);
      end;
      if not Terminated then Sleep(10);
    end;
  finally
    if COMInitialized then CoUninitialize;
  end;
end;

procedure TDataThread.DoUpdate;
begin
end;

procedure TDataThread.ResolveVariables(var Line : string);
begin
  // stub, override this virtual method
end;

end.
