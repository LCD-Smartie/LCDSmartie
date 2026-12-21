unit UDataRSS;

{$MODE Delphi}

interface

uses
  SysUtils,URLThread, UMain;

const
  MaxRSSItems = 40;

type
  TRSS = record
    url: String;
    title: array [0..MaxRSSItems] of string;  // 0 is all titles
    desc: array [0..MaxRSSItems] of string;   // 0 is all descs
    items: cardinal;
    ErrorText: string;
    whole: string;                            // all titles and descs
    maxfreq: cardinal;                        // hours - 0 means no restriction
  end;

  TRSSDataThread = class(TURLThread)
  private
    RSS: array of TRSS;    // Guarded by RSSCs, data + main thread
    RSSEntries: cardinal;  // Guarded by RSSCs, data + main thread
    procedure DoRSSHTTPUpdate;
    function GetRSS(Url: String; var titles, descs: Array of String;
                    maxitems: Cardinal; maxfreq: Cardinal = 0): Cardinal;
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
  laz2_XMLRead, laz2_DOM, UConfig, UUtils;

constructor TRSSDataThread.Create;
begin
  inherited Create(60000); // check every minute
end;

destructor TRSSDataThread.Destroy;
begin
  inherited;
end;

function TRSSDataThread.UsesCOMObjects : boolean;
begin
  result := true;
end;

procedure TRSSDataThread.ResolveVariables(var Line : string);
var
  args: Array [1..maxArgs] of String;
  prefix, postfix, FeedType, FeedUrl: String;
  numArgs, RSSFeedIndex: Cardinal;
  ItemIndex: Integer;
begin
  // $Rss(URL, TYPE [, NUM [, FREQ]])
  while DecodeArgs(Line, '$Rss', MaxArgs, args, prefix, postfix, numArgs) do
  begin
    try
      RequiredParameters(numArgs, 2, 4);
      FeedType := LCDSmartieDisplayForm.Data.change(args[2]);
      if FeedType = '' then raise Exception.Create('Missing feed type');
      FeedUrl := LCDSmartieDisplayForm.Data.change(args[1]);
      ItemIndex := 0;
      if numArgs >= 3 then ItemIndex := StrToInt(LCDSmartieDisplayForm.Data.change(args[3]));
      RSSFeedIndex := 0;
      // All nested expressions have finished before acquiring the RSS lock.
      fDataLock.Enter;
      try
        while (RSSFeedIndex < RSSEntries) and (RSS[RSSFeedIndex].url <> FeedUrl) do
          Inc(RSSFeedIndex);
        if RSSFeedIndex >= RSSEntries then
          Line := prefix + PrintException('[Rss: Waiting for data]') + postfix
        else if RSS[RSSFeedIndex].ErrorText <> '' then
          Line := prefix + PrintException(RSS[RSSFeedIndex].ErrorText) + postfix
        else if (RSS[RSSFeedIndex].items = 0) or (ItemIndex < 0) or
                (Cardinal(ItemIndex) > RSS[RSSFeedIndex].items) then
          Line := prefix + PrintException('[Rss: No Data]') + postfix
        else
          case FeedType[1] of
            't': Line := prefix + RSS[RSSFeedIndex].title[ItemIndex] + postfix;
            'd': Line := prefix + RSS[RSSFeedIndex].desc[ItemIndex] + postfix;
            'b': if ItemIndex > 0 then
                   Line := prefix + RSS[RSSFeedIndex].title[ItemIndex] + ':' + RSS[RSSFeedIndex].desc[ItemIndex] + postfix
                 else Line := prefix + RSS[RSSFeedIndex].whole + postfix;
            else Line := prefix + PrintException('[Error: Rss: bad arg #2]') + postfix;
          end;
      finally
        fDataLock.Leave;
      end;
    except
      on E: Exception do Line := prefix + PrintException('[Rss: ' + CleanString(E.Message) + ']') + postfix;
    end;
  end;
end;


function TRSSDataThread.GetRSS(Url: String; var titles, descs: Array of String;
  maxitems: Cardinal; maxfreq: Cardinal = 0): Cardinal;
var
  XMLDoc: TXMLDocument;
  ANode, channel, propertynode: TDOMNode;
  items: Cardinal;
  RSSFilename: String;

begin
  items := 0;

  //
  // Fetch the RSS data
  //
  if (maxfreq = 0) then maxfreq := 1;
  RSSFileName := getUrl(Url, maxfreq);
  if (Terminated) then raise EExiting.Create('');

  // This needed a complete rewrite from the delphi version
  if FileExists(RSSFilename) then
  begin
    ReadXMLFile(XMLDoc, RSSFilename);
    if (XMLDoc.documentElement.hasChildNodes) then
    begin
      channel := nil;
      propertynode := XMLDoc.DocumentElement.FindNode('item'); //Slashdot Style. items are top level
      if (propertynode = nil) then
        channel := XMLDoc.DocumentElement.FindNode('channel'); // BBC news style. Items are below channel
      if channel <> nil then
        propertynode := channel.FindNode('item');
      if propertynode <> nil then
      repeat
        Inc(items);
        ANode := propertynode.FindNode('title');
        if ANode <> nil then
          titles[items] := stripHtml(ANode.TextContent) ;
        ANode := propertynode.FindNode('description');
        if ANode <> nil then
          descs[items] := stripHtml(ANode.TextContent) ;
        propertynode := propertynode.NextSibling
      until (propertynode = nil) or (items >= maxItems);
    end;   // phew, now that's done I need to call free on all this shit
    XMLDoc.Free;
//    channel.Free;
//    propertynode.Free;
//    anode.Free;
  end;
  Result := items;
end;

procedure TRSSDataThread.DoRSSHTTPUpdate;
var
  counter, counter2: Integer;
  sAllTitles, sAllDescs, sWhole: String;
  items: Cardinal;
  titles: Array[0..MaxRSSItems] of String;
  descs: Array[0..MaxRSSItems] of String;
  exceptionString: string;
begin
  for counter := 0 to RSSEntries-1 do
  begin
    if (RSS[counter].url <> '') then
    begin
      if (Terminated) then raise EExiting.Create('');

      try
        items := GetRSS(RSS[counter].url, titles,
          descs, MaxRSSItems, RSS[counter].maxfreq);

        fDataLock.Enter();
        try
          RSS[counter].ErrorText := '';
          RSS[counter].items := items;

          sAllTitles := '';
          sAllDescs := '';
          sWhole := '';
          for counter2 := 1 to items do
          begin
            RSS[counter].title[counter2] := titles[counter2];
            RSS[counter].desc[counter2] := descs[counter2];

            sAllTitles := sAllTitles + titles[counter2] + ' | ';
            sAllDescs := sAllDescs + descs[counter2] + ' | ';
            sWhole := sWhole + titles[counter2] + ':' +
              descs[counter2] + ' | ';

            if (Terminated) then raise EExiting.Create('');
          end;
          RSS[counter].whole := sWhole;
          RSS[counter].title[0] := sAllTitles;
          RSS[counter].desc[0] := sAllDescs;
        finally
          fDataLock.Leave();
        end;
      except
        on EExiting do raise;
        on E: Exception do
        begin
          fDataLock.Enter();
          exceptionString := '[Rss: ' + E.Message + ']';
          try
            RSS[counter].ErrorText := exceptionString;
            RSS[counter].items := 0;
            RSS[counter].title[0] := exceptionString;
            RSS[counter].desc[0] := exceptionString;
            RSS[counter].whole := exceptionString;
          finally
            fDataLock.Leave();
          end;
        end;
      end;
    end;
  end;
end;

procedure TRSSDataThread.DoUpdate;
var
  ScreenCount,LineCount : integer;
  screenline, FeedUrl : string;
  MyRSSCount: Integer;
  args: Array [1..maxArgs] of String;
  prefix: String;
  postfix: String;
  numargs: Cardinal;
  iFound: Integer;
  RSSLoop : integer;
  iMaxFreq: Integer;
begin
  // TODO: this should only be done when the config changes...
  MyRSSCount := 0;

  for ScreenCount := 1 to MaxScreens do
  begin
    for LineCount := 1 to config.height do
    begin
      screenline := config.screen[ScreenCount].line[LineCount].text;
      while decodeArgs(screenline, '$Rss', maxArgs, args, prefix, postfix,
        numargs) do
      begin
        if numargs < 2 then
        begin
          screenline := prefix + postfix;
          Continue;
        end;
        FeedUrl := LCDSmartieDisplayForm.Data.change(args[1]);
        // check if we have already seen this url:
        iFound := -1;
        for RSSLoop := 0 to MyRSSCount-1 do
          if (RSS[RSSLoop].url = FeedUrl) then iFound := RSSLoop;

        iMaxFreq := 0;
        if (numargs >= 4) then
        begin
          try
            iMaxFreq := StrToInt(LCDSmartieDisplayForm.Data.change(args[4])) * 60;
          except
          end;
        end;

        if (iFound = -1) then
        begin
          fDataLock.Enter();

          try
            // not found - add details:
            if (MyRSSCount + 1 >= Length(RSS)) then
              SetLength(RSS, MyRSSCount + 10);

            if (RSS[MyRSSCount].url <> FeedUrl) then
            begin
              RSS[MyRSSCount].url := FeedUrl;
              RSS[MyRSSCount].ErrorText := '';
              RSS[MyRSSCount].whole := '';
              RSS[MyRSSCount].items := 0;
            end;

            RSS[MyRSSCount].maxfreq := 0;
            if (numargs >= 4) then
            begin
                RSS[MyRSSCount].maxfreq := iMaxFreq
            end;
          finally
            fDataLock.Leave();
          end;

          Inc(MyRSSCount);
        end
        else
        begin
          // seen this one before - raise the maxfreq if this one is higher.
          if (numargs >= 4)
            and (RSS[iFound].maxfreq < Cardinal(iMaxFreq)) then
          begin
            try
              fDataLock.Enter();
              try
                RSS[iFound].maxfreq := iMaxFreq;
              finally
                fDataLock.Leave();
              end;
            except
            end;
          end;
        end;

        // remove this RSS, and continue to parse the rest
        screenline := prefix + postfix;
      end;
    end;
  end;

  fDataLock.Enter();
  try
    RSSEntries := MyRSSCount;
  finally
    fDataLock.Leave();
  end;
  if (MyRSSCount > 0) then
    DoRSSHTTPUpdate;
end;

end.
