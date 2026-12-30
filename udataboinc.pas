unit UDataBoinc;

{$MODE Delphi}

interface

uses
  SysUtils, UConfig, URLThread;

const
  MaxHosts = 20;

type
  THostStats = record
    id: string;
    create_time: string;
    rpc_seqno: string;
    rpc_time: string;
    host_cpid: string;
    total_credit: string;
    expavg_credit: string;
    expavg_time: string;
    domain_name: string;
    p_ncpus: string;
    p_vendor: string;
    p_model: string;
    p_fpops: string;
    p_iops: string;
    os_name: string;
    os_version: string;
    m_nbytes: string;
    d_free: string;
    d_total: string;
    venue: string;
  end;

type
  TBoincStats = record
    ErrorText: string;
    BaseURL: string;
    authenticator: string;
    id: string;
    cpid: string;
    create_time: string;
    name: string;
    country: string;
    total_credit: string;
    expavg_credit: string;
    expavg_time: string;
    teamid: string;
    url: string;
    hoststats: array [1..MaxHosts] of THostStats;
  end;

Const
  EmptyBoincStats: TBoincStats =
    (ErrorText: 'BOINC: this server entry not configured');
  DisabledBoincStats: TBoincStats =
    (ErrorText: 'BOINC: boinc is disabled');

type
  TBOINCDataThread = class(TURLThread)
  private
    BoincStats: array [1..maxBoincAccounts] of TBoincStats;
    procedure DoBOINCHTTPUpdate(Server: String; ServerIndex: integer);
  protected
    procedure DoUpdate; override;
    function UsesCOMObjects : boolean; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure  ResolveVariables(var Line : string); override;
  end;

implementation

uses
  laz2_XMLRead, laz2_DOM, UUtils, md5;

constructor TBOINCDataThread.Create;
begin
  inherited Create(60*60000);
end;

destructor TBOINCDataThread.Destroy;
begin
  inherited;
end;

function TBOINCDataThread.UsesCOMObjects : boolean;
begin
  result := true;
end;

procedure TBOINCDataThread.ResolveVariables(var Line : string);
var
  i, j: integer;

  function ReadStat(const Value: String): String;
  begin
    if BoincStats[i].ErrorText <> '' then
      Result := PrintException(BoincStats[i].ErrorText)
    else
      Result := Value;
  end;

begin
  if (pos('$BOINC', line) <> 0) then
  begin
    fDataLock.Enter();
    try
      for i := 1 to maxBoincAccounts do
      begin
        line := StringReplace(line, '$BOINCid('+inttostr(i)+')', ReadStat(BoincStats[i].id), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCcpid('+inttostr(i)+')', ReadStat(BoincStats[i].cpid), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCcreate_time('+inttostr(i)+')', ReadStat(BoincStats[i].create_time), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCname('+inttostr(i)+')', ReadStat(BoincStats[i].name), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCcountry('+inttostr(i)+')', ReadStat(BoincStats[i].country), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCtotal_credit('+inttostr(i)+')', ReadStat(BoincStats[i].total_credit), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCexpavg_credit('+inttostr(i)+')', ReadStat(BoincStats[i].expavg_credit), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCexpavg_time('+inttostr(i)+')', ReadStat(BoincStats[i].expavg_time), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCteamid('+inttostr(i)+')', ReadStat(BoincStats[i].teamid), [rfReplaceAll]);
        line := StringReplace(line, '$BOINCurl('+inttostr(i)+')', ReadStat(BoincStats[i].url), [rfReplaceAll]);

        if (pos('$BOINCHost', line) <> 0) then
        begin
          for j := 1 to MaxHosts do
          begin
            line := StringReplace(line, '$BOINCHostid('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].id), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostcreate_time('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].create_time), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostrpc_seqno('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].rpc_seqno), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostrpc_time('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].rpc_time), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHosthost_cpid('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].host_cpid), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHosttotal_credit('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].total_credit), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostexpavg_credit('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].expavg_credit), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostexpavg_time('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].expavg_time), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostdomain_name('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].domain_name), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostp_ncpus('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].p_ncpus), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostp_vendor('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].p_vendor), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostp_model('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].p_model), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostp_fpops('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].p_fpops), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostp_iops('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].p_iops), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostos_name('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].os_name), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostos_version('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].os_version), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostm_nbytes('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].m_nbytes), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostd_free('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].d_free), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostd_total('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].d_total), [rfReplaceAll]);
            line := StringReplace(line, '$BOINCHostvenue('+inttostr(i)+','+inttostr(j)+')', ReadStat(BoincStats[i].hoststats[j].venue), [rfReplaceAll]);
          end;
        end;
      end;
    finally
      fDataLock.Leave();
    end;
  end;
end;

procedure TBOINCDataThread.DoBOINCHTTPUpdate(Server: String; serverindex: integer);
var
  XMLDoc: TXMLDocument;
  HostNode: TDOMNode;
  BoincFilename, reqURL, PasswordHash: String;
  NewStats: TBoincStats;
  i: Integer;

  function ReadNode(Parent: TDOMNode; const Name: String): String;
  var
    Node: TDOMNode;
  begin
    Node := Parent.FindNode(Name);
    if not Assigned(Node) then
      raise Exception.Create('Missing XML field ' + Name);
    Result := stripHtml(Node.TextContent);
  end;

  procedure FetchXML(const URL: String);
  begin
    FreeAndNil(XMLDoc);
    BoincFilename := GetURL(URL, 60000 * 60);
    if Terminated then raise EExiting.Create('');
    if not FileExists(BoincFilename) then
      raise Exception.Create('No BOINC response file');
    ReadXMLFile(XMLDoc, BoincFilename);
    if not Assigned(XMLDoc.DocumentElement) then
      raise Exception.Create('Empty BOINC response');
  end;

begin
  XMLDoc := nil;
  NewStats := Default(TBoincStats);
  try
    try
      FetchXML(Server + 'get_project_config.php');
      NewStats.BaseURL := ReadNode(XMLDoc.DocumentElement, 'web_rpc_url_base');

      PasswordHash := MD5Print(MD5String(config.boincAccount[ServerIndex].password +
        config.boincAccount[ServerIndex].user));
      reqURL := NewStats.BaseURL + 'lookup_account.php?email_addr=' +
        config.boincAccount[ServerIndex].user + '&passwd_hash=' + PasswordHash +
        '&get_opaque_auth=1';
      FetchXML(reqURL);
      NewStats.authenticator := ReadNode(XMLDoc.DocumentElement, 'authenticator');

      FetchXML(NewStats.BaseURL + 'show_user.php?auth=' +
        NewStats.authenticator + '&format=xml');
      NewStats.id := ReadNode(XMLDoc.DocumentElement, 'id');
      NewStats.cpid := ReadNode(XMLDoc.DocumentElement, 'cpid');
      NewStats.create_time := ReadNode(XMLDoc.DocumentElement, 'create_time');
      NewStats.name := ReadNode(XMLDoc.DocumentElement, 'name');
      NewStats.country := ReadNode(XMLDoc.DocumentElement, 'country');
      NewStats.total_credit := ReadNode(XMLDoc.DocumentElement, 'total_credit');
      NewStats.expavg_credit := ReadNode(XMLDoc.DocumentElement, 'expavg_credit');
      NewStats.expavg_time := ReadNode(XMLDoc.DocumentElement, 'expavg_time');
      NewStats.teamid := ReadNode(XMLDoc.DocumentElement, 'teamid');
      NewStats.url := ReadNode(XMLDoc.DocumentElement, 'url');

      HostNode := XMLDoc.DocumentElement.FindNode('host');
      i := 0;
      while Assigned(HostNode) and (i < MaxHosts) do
      begin
        if Assigned(HostNode.FindNode('id')) then
        begin
          Inc(i);
          NewStats.hoststats[i].id := ReadNode(HostNode, 'id');
          NewStats.hoststats[i].create_time := ReadNode(HostNode, 'create_time');
          NewStats.hoststats[i].rpc_seqno := ReadNode(HostNode, 'rpc_seqno');
          NewStats.hoststats[i].rpc_time := ReadNode(HostNode, 'rpc_time');
          NewStats.hoststats[i].host_cpid := ReadNode(HostNode, 'host_cpid');
          NewStats.hoststats[i].total_credit := ReadNode(HostNode, 'total_credit');
          NewStats.hoststats[i].expavg_credit := ReadNode(HostNode, 'expavg_credit');
          NewStats.hoststats[i].expavg_time := ReadNode(HostNode, 'expavg_time');
          NewStats.hoststats[i].domain_name := ReadNode(HostNode, 'domain_name');
          NewStats.hoststats[i].p_ncpus := ReadNode(HostNode, 'p_ncpus');
          NewStats.hoststats[i].p_vendor := ReadNode(HostNode, 'p_vendor');
          NewStats.hoststats[i].p_model := ReadNode(HostNode, 'p_model');
          NewStats.hoststats[i].p_fpops := ReadNode(HostNode, 'p_fpops');
          NewStats.hoststats[i].p_iops := ReadNode(HostNode, 'p_iops');
          NewStats.hoststats[i].os_name := ReadNode(HostNode, 'os_name');
          NewStats.hoststats[i].os_version := ReadNode(HostNode, 'os_version');
          NewStats.hoststats[i].m_nbytes := ReadNode(HostNode, 'm_nbytes');
          NewStats.hoststats[i].d_free := ReadNode(HostNode, 'd_free');
          NewStats.hoststats[i].d_total := ReadNode(HostNode, 'd_total');
          NewStats.hoststats[i].venue := ReadNode(HostNode, 'venue');
        end;
        HostNode := HostNode.NextSibling;
      end;
    except
      on EExiting do raise;
      on E: Exception do
        NewStats.ErrorText := '[BOINC: ' + E.Message + ']';
    end;

    fDataLock.Enter;
    try
      BoincStats[ServerIndex] := NewStats;
    finally
      fDataLock.Leave;
    end;
  finally
    XMLDoc.Free;
  end;
end;

procedure TBOINCDataThread.DoUpdate;
var
  ServerIndex: integer;
begin
  if config.boincEnabled then
      for ServerIndex := 1 to maxBoincAccounts do
        if (config.boincAccount[ServerIndex].server <> '') and (config.boincAccount[ServerIndex].user <> '') and (config.boincAccount[ServerIndex].password <> '') then
          DoBOINCHTTPUpdate(config.boincAccount[ServerIndex].server, ServerIndex)
        else
        begin
          fDataLock.Enter;
          try
            BoincStats[ServerIndex] := EmptyBoincStats;
          finally
            fDataLock.Leave;
          end;
        end
  else
    for ServerIndex := 1 to maxBoincAccounts do
    begin
      fDataLock.Enter;
      try
        BoincStats[ServerIndex] := DisabledBoincStats;
      finally
        fDataLock.Leave;
      end;
    end;
end;

end.
