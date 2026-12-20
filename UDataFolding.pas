unit UDataFolding;

{$MODE Delphi}

interface

uses
  SysUtils,URLThread;

type
  TFoldingDataThread = class(TURLThread)
  private
     foldLastWU, foldActClientsWeek, foldActClientsFiftyMin,
     foldTeamName, foldTeamScore, foldTeamWU, foldTeamLastWU,
     foldScore, foldRank, foldWU, foldUser: String;
    procedure DoFoldingHTTPUpdate;
  protected
    procedure  DoUpdate; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure  ResolveVariables(var Line : string); override;
  end;

implementation

uses
  UConfig, UUtils, UJSON;

constructor TFoldingDataThread.Create;
begin
  inherited Create(60000);
end;

destructor TFoldingDataThread.Destroy;
begin
  inherited;
end;

procedure TFoldingDataThread.ResolveVariables(var Line : string);
begin
  if (pos('$FOLD', line) <> 0) then
  begin
    fDataLock.Enter();
    try
      line := StringReplace(line, '$FOLDlastwu', RenderCachedScreenValue(foldLastWU), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDact50min', RenderCachedScreenValue(foldActClientsFiftyMin), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDactweek', RenderCachedScreenValue(foldActClientsWeek), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDteamname', RenderCachedScreenValue(foldTeamName), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDteamscore', RenderCachedScreenValue(foldTeamScore), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDteamwu', RenderCachedScreenValue(foldTeamWU), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDteamlastwu', RenderCachedScreenValue(foldTeamLastWU), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDscore', RenderCachedScreenValue(foldScore), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDrank', RenderCachedScreenValue(foldRank), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDwu', RenderCachedScreenValue(foldWU), [rfReplaceAll]);
      line := StringReplace(line, '$FOLDUser', RenderCachedScreenValue(foldUser), [rfReplaceAll]);
    finally
      fDataLock.Leave();
    end;
  end;
end;

procedure TFoldingDataThread.DoFoldingHTTPUpdate;
var
  sFilename: String;
  JsonStats: myJSONItem;
  JsonString: string;
  JsonTeam: myJSONItem;
  iRank: integer;
  i: integer;
  exceptionString: string;
begin
  try
    JsonStats := myJSONItem.Create;
    JsonTeam := myJSONItem.Create;

    if TryStrToInt(config.foldUserid, i) then
    begin
        sFilename := getUrl('https://api2.foldingathome.org/uid/'+config.foldUserid, 30)
    end
    else
      Raise Exception.Create('User ID must be a number');

    JsonStats.LoadFromFile(sFilename);

    fDataLock.Enter();
    foldUser := JsonStats.Value[0].getstr; // name
    foldScore := JsonStats.Value[2].getstr; // Score
    foldWU := JsonStats.Value[3].getstr; // work units

    iRank :=4;
    if JsonStats.Has['rank'] then     // if rank exists
    begin
      foldRank := JsonStats.Value[iRank].getstr;
      iRank := iRank + 1; // for wu that could be 4 or 5 depending on rank being available
    end
    else
      foldRank := 'No rank';

    foldActClientsFiftyMin := JsonStats.Value[iRank].getstr; // Clients 50 min
    foldActClientsWeek := JsonStats.Value[iRank+1].getstr; // Clients week
    foldLastWU := JsonStats.Value[iRank+2].getstr; // last wu

    /// Team Stuff
    JsonString := JsonStats.Value[iRank+4].getJSON;
    delete(JsonString, 1, 1);
    JsonString := Copy(JsonString,1,length(JsonString)-1);
    JsonTeam.Code := JsonString;
    foldTeamName := JsonTeam.Value[1].getstr;
    foldTeamScore := JsonTeam.Value[2].getstr;
    foldTeamWU := JsonTeam.Value[3].getstr;
    foldTeamLastWU := JsonTeam.Value[4].getstr;
    fDataLock.Leave();
    freeandnil(JsonTeam);
    freeandnil(JsonStats);

  except
    on EExiting do raise;
    on E: Exception do
    begin
      fDataLock.Enter();
      exceptionString := CacheScreenException('[fold: ' + E.Message + ']');
      try
        foldLastWU := exceptionString;
        foldActClientsWeek := exceptionString;
        foldActClientsFiftyMin := exceptionString;
        foldTeamName := exceptionString;
        foldTeamScore := exceptionString;
        foldTeamWU := exceptionString;
        foldTeamLastWU := exceptionString;
        foldScore := exceptionString;
        foldRank := exceptionString;
        foldWU := exceptionString;
      finally
        fDataLock.Leave();
      end;
    end;
  end;
end;

procedure TFoldingDataThread.DoUpdate;
var
  MyDoUpdate : boolean;
  ScreenCount,LineCount : integer;
  screenline : string;
begin
  MyDoUpdate := false;
  for ScreenCount := 1 to MaxScreens do
  begin
    for LineCount := 1 to config.height do
    begin
      screenline := config.screen[ScreenCount].line[LineCount].text;
      if (pos('$FOLD', screenline) <> 0) then MyDoUpdate := true;
    end;
  end;
  if config.foldEnabled then
    if MyDoUpdate then
      DoFoldingHTTPUpdate;
end;

end.
