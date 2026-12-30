unit USkinDiagnostics;

{$mode Delphi}

interface

uses Classes, SysUtils;

type TCancelCheck = function: Boolean of object;

function ScanSkinIntegrity(const Root, ActiveSkin: String; MaxRows: Integer;
  CancelCheck: TCancelCheck = nil): String;

implementation

uses Windows, FPImage, FPReadBMP, Math;

const
  FrameAssets: array[0..11] of String = ('logo', 'bar_left', 'bar_middle', 'bar_right',
    'big_arrow_left_up', 'big_arrow_left_down', 'big_arrow_right_up', 'big_arrow_right_down',
    'setup_up', 'setup_down', 'hide_up', 'hide_down');
  ArrowAssets: array[0..3] of String = ('small_arrow_left_up', 'small_arrow_left_down',
    'small_arrow_right_up', 'small_arrow_right_down');

function BitmapValid(const Path: String; out Width, Height: Integer; out ErrorText: String): Boolean;
var Stream: TFileStream; Image: TFPMemoryImage; Reader: TFPReaderBMP;
    Signature, W16, H16: Word; HeaderSize: DWORD; W, H: LongInt;
begin
  Result := False;
  Width := 0;
  Height := 0;
  ErrorText := '';
  try
    Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
    try
      if (Stream.Size < 26) or (Stream.Size > 64 * 1024 * 1024) then
        raise Exception.Create('Invalid or excessively large BMP file');
      Stream.ReadBuffer(Signature, SizeOf(Signature));
      if Signature <> $4D42 then raise Exception.Create('Invalid BMP signature');
      Stream.Position := 14;
      Stream.ReadBuffer(HeaderSize, SizeOf(HeaderSize));
      if HeaderSize = 12 then
      begin
        Stream.ReadBuffer(W16, SizeOf(W16));
        Stream.ReadBuffer(H16, SizeOf(H16));
        W := W16; H := H16;
      end
      else if HeaderSize >= 40 then
      begin
        Stream.ReadBuffer(W, SizeOf(W));
        Stream.ReadBuffer(H, SizeOf(H));
      end
      else raise Exception.Create('Unsupported BMP header');
      if (W <= 0) or (W > 8192) or (H = 0) or (H < -8192) or (H > 8192) or
         (Int64(W) * Abs(Int64(H)) > 32 * 1024 * 1024) then
        raise Exception.Create('Invalid or excessively large dimensions');
      Image := TFPMemoryImage.Create(0, 0);
      Reader := TFPReaderBMP.Create;
      try
        Stream.Position := 0;
        Image.LoadFromStream(Stream, Reader);
        Width := Image.Width;
        Height := Image.Height;
        Result := (Width > 0) and (Height > 0);
        if not Result then ErrorText := 'Empty bitmap';
      finally
        Reader.Free;
        Image.Free;
      end;
    finally Stream.Free; end;
  except on E: Exception do ErrorText := E.Message; end;
end;

function PaletteValid(const Path: String; out ErrorText: String): Boolean;
var Lines: TStringList; I, Value: Integer; Stream: TFileStream;
begin
  Result := False;
  ErrorText := '';
  try
    Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
    try
      if Stream.Size > 1024 * 1024 then raise Exception.Create('Palette file too large');
      Lines := TStringList.Create;
      try
        Lines.LoadFromStream(Stream);
        if Lines.Count < 6 then raise Exception.Create('Expected six colour values');
        for I := 0 to 5 do
          if (Length(Lines[I]) < 6) or not TryStrToInt('$00' + Copy(Lines[I], 1, 6), Value) then
            raise Exception.Create('Invalid hexadecimal colour on line ' + IntToStr(I + 1));
        Result := True;
      finally Lines.Free; end;
    finally Stream.Free; end;
  except on E: Exception do ErrorText := E.Message; end;
end;

function ScanSkinIntegrity(const Root, ActiveSkin: String; MaxRows: Integer;
  CancelCheck: TCancelCheck): String;
var Folders, Report, Details, ValidImages, Dimensions: TStringList;
    Search: TSearchRec; Dir, Name, Base, ErrorText, PalettePath, IconPath: String;
    I, J, K, W, H, BaseWidth, BaseHeight, IssueCount, SkinIssues, TotalIssues,
    IconCount, NormalCount, ScaledCount, Pattern, Repeated, Fallbacks: Integer;
    Icon: HICON;
  function Cancelled: Boolean;
  begin Result := Assigned(CancelCheck) and CancelCheck(); end;
  procedure Issue(const Text: String);
  begin Inc(SkinIssues); Details.Add('  ! ' + Text); end;
  function Valid(const FileName: String): Boolean;
  begin Result := ValidImages.IndexOf(FileName) >= 0; end;
  procedure CheckIcon(const Path: String);
  begin
    Icon := LoadImageW(0, PWideChar(UTF8Decode(Path)), IMAGE_ICON, 0, 0, LR_LOADFROMFILE or LR_DEFAULTSIZE);
    if Icon = 0 then Issue(ExtractFileName(Path) + ': could not load icon')
    else begin DestroyIcon(Icon); Inc(IconCount); end;
  end;
begin
  Folders := TStringList.Create;
  Report := TStringList.Create;
  Details := TStringList.Create;
  ValidImages := TStringList.Create;
  Dimensions := TStringList.Create;
  try
    ValidImages.CaseSensitive := False;
    Dimensions.CaseSensitive := False;
    TotalIssues := 0;
    IssueCount := 0;
    if FindFirst(IncludeTrailingPathDelimiter(Root) + '*', faDirectory, Search) = 0 then
    try
      repeat
        if ((Search.Attr and faDirectory) <> 0) and (Search.Name <> '.') and (Search.Name <> '..') then
          Folders.Add(Search.Name);
      until Cancelled or (FindNext(Search) <> 0);
    finally SysUtils.FindClose(Search); end;
    Folders.Sort;
    Report.Add('Skin integrity report');
    Report.Add('Folder: ' + Root);
    Report.Add('Active skin: ' + ActiveSkin);
    Report.Add('Checked: ' + FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
    Report.Add('Legacy row patterns may repeat up to ' + IntToStr(MaxRows) + ' rows. Missing native 2x artwork uses normal artwork.');
    for I := 0 to Folders.Count - 1 do
    begin
      if Cancelled then Break;
      Dir := IncludeTrailingPathDelimiter(IncludeTrailingPathDelimiter(Root) + Folders[I]);
      Details.Clear; ValidImages.Clear; Dimensions.Clear;
      SkinIssues := 0; NormalCount := 0; ScaledCount := 0; IconCount := 0;
      if FindFirst(Dir + '*.bmp', faAnyFile, Search) = 0 then
      try
        repeat
          if Cancelled then Break;
          if (Search.Attr and faDirectory) = 0 then
          begin
            Name := Search.Name;
            if BitmapValid(Dir + Name, W, H, ErrorText) then
            begin
              ValidImages.Add(Name);
              Dimensions.Values[Name] := IntToStr(W) + 'x' + IntToStr(H);
              if Pos('@2x.bmp', LowerCase(Name)) > 0 then Inc(ScaledCount) else Inc(NormalCount);
            end
            else Issue(Name + ': ' + ErrorText);
          end;
        until FindNext(Search) <> 0;
      finally SysUtils.FindClose(Search); end;
      if Cancelled then Break;
      for J := 0 to High(FrameAssets) do
        if not Valid(FrameAssets[J] + '.bmp') then
          Issue(FrameAssets[J] + '.bmp missing or invalid; normal-size frame uses embedded artwork');
      // Each native 2x image is optional. Unexpected sizes are reported because the
      // display can still stretch them, but the artwork may be distorted.
      for J := 0 to ValidImages.Count - 1 do
      begin
        Name := ValidImages[J];
        if Pos('@2x.bmp', LowerCase(Name)) = 0 then Continue;
        Base := Copy(Name, 1, Length(Name) - Length('@2x.bmp')) + '.bmp';
        if not Valid(Base) then Continue;
        if BitmapValid(Dir + Base, BaseWidth, BaseHeight, ErrorText) and
           (Dimensions.Values[Name] <> IntToStr(BaseWidth * 2) + 'x' + IntToStr(BaseHeight * 2)) then
          Issue(Name + ': dimensions ' + Dimensions.Values[Name] + '; expected ' +
            IntToStr(BaseWidth * 2) + 'x' + IntToStr(BaseHeight * 2));
      end;
      for J := 0 to High(ArrowAssets) do
      begin
        Pattern := 0; Repeated := 0; Fallbacks := 0;
        // Match the loader: contiguous existing rows 1..8 define the repeat pattern.
        while (Pattern < 8) and FileExists(Dir + ArrowAssets[J] + IntToStr(Pattern + 1) + '.bmp') do Inc(Pattern);
        for K := 1 to MaxRows do
          if not Valid(ArrowAssets[J] + IntToStr(K) + '.bmp') then
          begin
            if (Pattern > 0) and Valid(ArrowAssets[J] + IntToStr((K - 1) mod Max(1, Pattern) + 1) + '.bmp') then Inc(Repeated)
            else Inc(Fallbacks);
          end;
        if Fallbacks > 0 then Issue(ArrowAssets[J] + ': ' + IntToStr(Fallbacks) + ' row(s) require embedded artwork');
        if Repeated > 0 then Details.Add('  ' + ArrowAssets[J] + ': repeats pattern for ' + IntToStr(Repeated) + ' row(s)');
      end;
      PalettePath := Dir + 'colors.cfg';
      if not PaletteValid(PalettePath, ErrorText) then Issue('colors.cfg: ' + ErrorText + '; default colours used');
      IconPath := Dir + 'smartie.ico';
      if not FileExists(IconPath) then Issue('smartie.ico missing; default application icon used');
      if FindFirst(Dir + '*.ico', faAnyFile, Search) = 0 then
      try
        repeat
          if Cancelled then Break;
          if (Search.Attr and faDirectory) = 0 then CheckIcon(Dir + Search.Name);
        until FindNext(Search) <> 0;
      finally SysUtils.FindClose(Search); end;
      if SkinIssues > 0 then Inc(IssueCount);
      Inc(TotalIssues, SkinIssues);
      Name := Folders[I];
      if SameText(Name, ActiveSkin) then Name := Name + ' (active)';
      Report.Add('');
      if SkinIssues = 0 then Report.Add(Name + ' | OK')
      else Report.Add(Name + ' | ' + IntToStr(SkinIssues) + ' issue(s)');
      Report.Add(Format('  %d normal BMPs, %d native 2x BMPs, %d valid icons', [NormalCount, ScaledCount, IconCount]));
      Report.AddStrings(Details);
    end;
    if Folders.Count = 0 then Report.Add('No skin folders found.');
    Report.Insert(4, Format('%d skin folders | %d with issues | %d issues', [Folders.Count, IssueCount, TotalIssues]));
    Result := Report.Text;
  finally
    Dimensions.Free; ValidImages.Free; Details.Free; Report.Free; Folders.Free;
  end;
end;

end.
