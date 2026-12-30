unit UPluginCatalog;

{$mode Delphi}

interface

uses UPluginDescription;

type
  TPluginFileKind = (pfFunctional, pfSupport, pfUnknown);
  TPluginProtocol = (ppUnknown, ppV1, ppV2);
  TPluginFileInfo = record
    Kind: TPluginFileKind;
    Protocol: TPluginProtocol;
  end;
  TPluginCatalogEntry = class
    Info: TPluginFileInfo;
    Functions: TPluginFunctionDescriptions;
    Examples: array of String;
    QuickExamplesLoaded: Boolean;
  end;

function InspectPluginFile(const Path: String): TPluginFileInfo;
function ClassifyPluginFile(const Path: String): TPluginFileKind;
function IsModernManagedPlugin(const Path: String): Boolean;

implementation

uses Classes, SysUtils, Windows, LazUTF8, Math;

type
  TPESection = record
    VirtualAddress, RawSize, RawAddress: DWORD;
  end;
  TPESections = array of TPESection;
  TMetadataRows = array[0..63] of DWORD;

  TPluginFileReader = class
  private
    FHandle: THandle;
    FStream: THandleStream;
    FSections: TPESections;
    FHeaderSize, FExportRVA, FExportSize, FClrRVA, FClrSize: DWORD;
    FModern, FInspectRuntime: Boolean;
    FProtocol: TPluginProtocol;
    procedure ReadAt(Offset: QWord; var Value; Count: Cardinal);
    function ByteAt(Offset: QWord): Byte;
    function WordAt(Offset: QWord): Word;
    function DWordAt(Offset: QWord): DWORD;
    function QWordAt(Offset: QWord): QWord;
    function ReadIndex(Offset: QWord; Size: Integer): DWORD;
    function ReadName(Offset, Limit: QWord): String;
    function RVAOffset(RVA, Count: DWORD): QWord;
    procedure ReadPE;
    function HasNativeFunctions: Boolean;
    function HasManagedClass: Boolean;
  public
    constructor Create(const Path: String);
    destructor Destroy; override;
    function Classify: TPluginFileKind;
  end;

constructor TPluginFileReader.Create(const Path: String);
begin
  inherited Create;
  FHandle := CreateFileW(PWideChar(UTF8Decode(Path)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING,
    FILE_ATTRIBUTE_NORMAL, 0);
  if FHandle = INVALID_HANDLE_VALUE then RaiseLastOSError;
  FStream := THandleStream.Create(FHandle);
end;

destructor TPluginFileReader.Destroy;
begin
  FStream.Free;
  if (FHandle <> 0) and (FHandle <> INVALID_HANDLE_VALUE) then CloseHandle(FHandle);
  inherited Destroy;
end;

procedure TPluginFileReader.ReadAt(Offset: QWord; var Value; Count: Cardinal);
begin
  if (Offset > QWord(FStream.Size)) or (QWord(Count) > QWord(FStream.Size) - Offset) then
    raise Exception.Create('Invalid PE/CLR metadata offset');
  FStream.Position := Int64(Offset);
  FStream.ReadBuffer(Value, Count);
end;

function TPluginFileReader.ByteAt(Offset: QWord): Byte;
begin ReadAt(Offset, Result, SizeOf(Result)); end;

function TPluginFileReader.WordAt(Offset: QWord): Word;
begin ReadAt(Offset, Result, SizeOf(Result)); end;

function TPluginFileReader.DWordAt(Offset: QWord): DWORD;
begin ReadAt(Offset, Result, SizeOf(Result)); end;

function TPluginFileReader.QWordAt(Offset: QWord): QWord;
begin ReadAt(Offset, Result, SizeOf(Result)); end;

function TPluginFileReader.ReadIndex(Offset: QWord; Size: Integer): DWORD;
begin
  if Size = 2 then Result := WordAt(Offset)
  else Result := DWordAt(Offset);
end;

function TPluginFileReader.ReadName(Offset, Limit: QWord): String;
var B: Byte;
begin
  Result := '';
  while (Offset < Limit) and (Length(Result) < 256) do
  begin
    B := ByteAt(Offset);
    if B = 0 then Exit;
    Result := Result + AnsiChar(B);
    Inc(Offset);
  end;
  // Names exceeding this bound cannot match any of the short plugin symbols.
  Result := '';
end;

function TPluginFileReader.RVAOffset(RVA, Count: DWORD): QWord;
var I: Integer; Delta: QWord;
begin
  if (RVA < FHeaderSize) and (QWord(RVA) + Count <= FHeaderSize) and
    (QWord(RVA) + Count <= QWord(FStream.Size)) then Exit(RVA);
  for I := 0 to High(FSections) do
    if RVA >= FSections[I].VirtualAddress then
    begin
      Delta := QWord(RVA) - FSections[I].VirtualAddress;
      if (Delta + Count <= FSections[I].RawSize) and
        (QWord(FSections[I].RawAddress) + Delta + Count <= QWord(FStream.Size)) then
        Exit(QWord(FSections[I].RawAddress) + Delta);
    end;
  raise Exception.Create('Invalid PE data directory');
end;

procedure TPluginFileReader.ReadPE;
var PE, Opt, Sections, Dir, DirCount, Posn: QWord; I, Count: Integer;
    OptSize, Magic: Word;
begin
  if WordAt(0) <> $5A4D then raise Exception.Create('Not a PE file');
  PE := DWordAt($3C);
  if DWordAt(PE) <> $4550 then raise Exception.Create('Invalid PE signature');
  Count := WordAt(PE + 6);
  OptSize := WordAt(PE + 20);
  if (Count < 1) or (Count > 96) or (WordAt(PE + 22) and $2000 = 0) then
    raise Exception.Create('Invalid DLL header');
  Opt := PE + 24;
  Magic := WordAt(Opt);
  case Magic of
    $10B: Dir := 96;
    $20B: Dir := 112;
  else raise Exception.Create('Unsupported PE format');
  end;
  if OptSize < Dir then raise Exception.Create('Truncated optional header');
  FHeaderSize := DWordAt(Opt + 60);
  DirCount := DWordAt(Opt + Dir - 4);
  if (DirCount > 0) and (OptSize >= Dir + 8) then
  begin
    FExportRVA := DWordAt(Opt + Dir);
    FExportSize := DWordAt(Opt + Dir + 4);
  end;
  if (DirCount > 14) and (OptSize >= Dir + 15 * 8) then
  begin
    FClrRVA := DWordAt(Opt + Dir + 14 * 8);
    FClrSize := DWordAt(Opt + Dir + 14 * 8 + 4);
  end;
  Sections := Opt + OptSize;
  if Sections + QWord(Count) * 40 > QWord(FStream.Size) then
    raise Exception.Create('Truncated section table');
  SetLength(FSections, Count);
  for I := 0 to Count - 1 do
  begin
    Posn := Sections + QWord(I) * 40;
    FSections[I].VirtualAddress := DWordAt(Posn + 12);
    FSections[I].RawSize := DWordAt(Posn + 16);
    FSections[I].RawAddress := DWordAt(Posn + 20);
    if (FSections[I].RawSize > 0) and
      (QWord(FSections[I].RawAddress) + FSections[I].RawSize > QWord(FStream.Size)) then
      raise Exception.Create('Truncated section');
  end;
end;

function TPluginFileReader.HasNativeFunctions: Boolean;
var ExportOffset, NamesOffset, NameOffset: QWord; Count, I, NameRVA: DWORD;
    Name, Base: String; J: Integer; HasDescriptor, HasSettings, HasConfigure: Boolean;
begin
  Result := False;
  HasDescriptor := False; HasSettings := False; HasConfigure := False;
  if FExportRVA = 0 then Exit;
  if FExportSize < 40 then raise Exception.Create('Truncated export directory');
  ExportOffset := RVAOffset(FExportRVA, 40);
  Count := DWordAt(ExportOffset + 24);
  if Count = 0 then Exit;
  if Count > 1000000 then raise Exception.Create('Unexpected export name count');
  NamesOffset := RVAOffset(DWordAt(ExportOffset + 32), Count * 4);
  for I := 0 to Count - 1 do
  begin
    NameRVA := DWordAt(NamesOffset + QWord(I) * 4);
    NameOffset := RVAOffset(NameRVA, 1);
    Name := ReadName(NameOffset, Min(QWord(FStream.Size), NameOffset + 256));
    if (Name = 'SmartieDescribe') or (Name = '_SmartieDescribe@0') then
    begin
      HasDescriptor := True;
      if Result then Break;
      Continue;
    end;
    if (Name = 'SmartieSettings') or (Name = '_SmartieSettings@0') then
    begin
      HasSettings := True;
      if Result and HasConfigure then Break;
      Continue;
    end;
    if (Name = 'SmartieConfigure') or (Name = '_SmartieConfigure@4') then
    begin
      HasConfigure := True;
      if Result and HasSettings then Break;
      Continue;
    end;
    if (Pos('function', Name) <> 1) and (Pos('_function', Name) <> 1) then Continue;
    // Match the exact symbol spellings used by PluginHost and direct mode.
    for J := 1 to 20 do
    begin
      Base := 'function' + IntToStr(J);
      if (Name = Base) or (Name = '_' + Base + '@8') then
      begin Result := True; Break; end;
    end;
    if Result and (HasDescriptor or (HasSettings and HasConfigure) or FInspectRuntime) then Break;
  end;
  if Result then
    if HasDescriptor or (HasSettings and HasConfigure) then FProtocol := ppV2 else FProtocol := ppV1;
end;

function SimpleIndexSize(Count: DWORD): Integer;
begin if Count < 65536 then Result := 2 else Result := 4; end;

function CodedIndexSize(MaxRows: DWORD; TagBits: Integer): Integer;
begin if MaxRows < (DWORD(1) shl (16 - TagBits)) then Result := 2 else Result := 4; end;

function TPluginFileReader.HasManagedClass: Boolean;
var CLR, Metadata, MetaEnd, Cursor, Header, Strings, StringsEnd, Tables,
    TablesEnd, Valid, DataStart, TypeSize, TypeStart, Row, NameIndex,
    BlobStart, BlobEnd, TypeRefStart, MethodPtrStart, MethodStart, MethodSize: QWord;
    MetadataRVA, MetadataSize, StreamOffset, StreamSize, VersionLength, Flags: DWORD;
    StreamCount: Word; HeapSizes: Byte; Rows: TMetadataRows;
    I, StringSize, GuidSize, BlobSize, ScopeSize, ExtendsSize, FieldsSize, MethodsSize,
    ParamSize: Integer;
    StreamName, TypeName: String;
    Blob: RawByteString;

  function HeapName(Index: DWORD): String;
  begin
    if Index >= StringsEnd - Strings then raise Exception.Create('Invalid CLR name index');
    Result := ReadName(Strings + Index, StringsEnd);
  end;

  function IsDescriptionSignature(Index: DWORD; ParameterCount: Byte): Boolean;
  var Offset, Count: QWord; First: Byte;
  begin
    Result := False;
    if (BlobStart = 0) or (Index >= BlobEnd - BlobStart) then Exit;
    Offset := BlobStart + Index;
    First := ByteAt(Offset);
    Inc(Offset);
    // ECMA-335 compressed unsigned blob length.
    if First and $80 = 0 then Count := First
    else if First and $C0 = $80 then
    begin
      if Offset >= BlobEnd then Exit;
      Count := (QWord(First and $3F) shl 8) or ByteAt(Offset);
      Inc(Offset);
    end
    else if First and $E0 = $C0 then
    begin
      if Offset + 3 > BlobEnd then Exit;
      Count := (QWord(First and $1F) shl 24) or (QWord(ByteAt(Offset)) shl 16) or
        (QWord(ByteAt(Offset + 1)) shl 8) or ByteAt(Offset + 2);
      Inc(Offset, 3);
    end
    else Exit;
    if (Count < 3 + ParameterCount) or (Offset + Count > BlobEnd) then Exit;
    // Default non-generic calling convention, String result; configure takes one String.
    Result := (ByteAt(Offset) and $1F = 0) and (ByteAt(Offset + 1) = ParameterCount) and
      (ByteAt(Offset + 2) = $0E);
    if Result and (ParameterCount = 1) then Result := ByteAt(Offset + 3) = $0E;
  end;

  function InspectManagedProtocol(TypeRow: QWord): TPluginProtocol;
  var TypeOffset, FirstMethod, LastMethod, MethodRow, MethodIndex, MethodOffset,
      Parent, ParentRow, RefOffset, MethodListOffset: QWord;
      Depth: Integer; MethodFlags: Word; MethodName: String; HasSettings, HasConfigure: Boolean;
  begin
    Result := ppUnknown;
    HasSettings := False; HasConfigure := False;
    if (BlobStart = 0) or (MethodStart > TablesEnd) then Exit;
    MethodListOffset := 4 + 2 * StringSize + ExtendsSize + FieldsSize;
    for Depth := 1 to 64 do
    begin
      if TypeRow >= Rows[2] then Exit;
      TypeOffset := TypeStart + TypeRow * TypeSize;
      FirstMethod := ReadIndex(TypeOffset + MethodListOffset, MethodsSize);
      if TypeRow + 1 < Rows[2] then
        LastMethod := ReadIndex(TypeOffset + TypeSize + MethodListOffset, MethodsSize)
      else if Rows[5] > 0 then LastMethod := QWord(Rows[5]) + 1
      else LastMethod := QWord(Rows[6]) + 1;
      if Rows[5] > 0 then ParentRow := Rows[5] else ParentRow := Rows[6];
      if (FirstMethod = 0) or (LastMethod < FirstMethod) or (LastMethod > ParentRow + 1) then Exit;
      MethodRow := FirstMethod;
      while MethodRow < LastMethod do
      begin
        MethodIndex := MethodRow;
        if Rows[5] > 0 then
          MethodIndex := ReadIndex(MethodPtrStart + (MethodRow - 1) * SimpleIndexSize(Rows[6]),
            SimpleIndexSize(Rows[6]));
        if (MethodIndex = 0) or (MethodIndex > Rows[6]) then Exit;
        MethodOffset := MethodStart + (MethodIndex - 1) * MethodSize;
        MethodFlags := WordAt(MethodOffset + 6);
        if MethodFlags and 7 = 6 then
        begin
          MethodName := HeapName(ReadIndex(MethodOffset + 8, StringSize));
          if (MethodName = 'SmartieDescribe') and
            IsDescriptionSignature(ReadIndex(MethodOffset + 8 + StringSize, BlobSize), 0) then Exit(ppV2);
          if (MethodName = 'SmartieSettings') and
            IsDescriptionSignature(ReadIndex(MethodOffset + 8 + StringSize, BlobSize), 0) then HasSettings := True;
          if (MethodName = 'SmartieConfigure') and
            IsDescriptionSignature(ReadIndex(MethodOffset + 8 + StringSize, BlobSize), 1) then HasConfigure := True;
          if HasSettings and HasConfigure then Exit(ppV2);
        end;
        Inc(MethodRow);
      end;
      // Inspect a local base type too. An external base may provide an inherited
      // descriptor, so leave it unclassified until the live plugin is selected.
      Parent := ReadIndex(TypeOffset + 4 + 2 * StringSize, ExtendsSize);
      if Parent = 0 then Exit(ppV1);
      ParentRow := Parent shr 2;
      if ParentRow = 0 then Exit;
      case Parent and 3 of
        0: TypeRow := ParentRow - 1;
        1:
          begin
            if ParentRow > Rows[1] then Exit;
            RefOffset := TypeRefStart + (ParentRow - 1) * (ScopeSize + 2 * StringSize);
            if (HeapName(ReadIndex(RefOffset + ScopeSize, StringSize)) = 'Object') and
              (HeapName(ReadIndex(RefOffset + ScopeSize + StringSize, StringSize)) = 'System') then
              Exit(ppV1);
            Exit;
          end;
      else Exit;
      end;
    end;
  end;
begin
  Result := False;
  if FClrRVA = 0 then Exit;
  if FClrSize < 72 then raise Exception.Create('Truncated CLR header');
  CLR := RVAOffset(FClrRVA, 72);
  MetadataRVA := DWordAt(CLR + 8);
  MetadataSize := DWordAt(CLR + 12);
  if MetadataSize < 20 then raise Exception.Create('Missing CLR metadata');
  Metadata := RVAOffset(MetadataRVA, MetadataSize);
  MetaEnd := Metadata + MetadataSize;
  if DWordAt(Metadata) <> $424A5342 then raise Exception.Create('Unknown CLR metadata format');
  VersionLength := DWordAt(Metadata + 12);
  Cursor := Metadata + 16 + ((QWord(VersionLength) + 3) and not QWord(3));
  if Cursor + 4 > MetaEnd then raise Exception.Create('Truncated CLR metadata root');
  StreamCount := WordAt(Cursor + 2);
  Inc(Cursor, 4);
  Strings := 0; StringsEnd := 0; Tables := 0; TablesEnd := 0; BlobStart := 0; BlobEnd := 0;
  if StreamCount > 64 then raise Exception.Create('Unexpected CLR stream count');
  for I := 1 to StreamCount do
  begin
    if Cursor + 9 > MetaEnd then raise Exception.Create('Truncated CLR stream header');
    StreamOffset := DWordAt(Cursor);
    StreamSize := DWordAt(Cursor + 4);
    if QWord(StreamOffset) + StreamSize > MetadataSize then raise Exception.Create('Invalid CLR stream bounds');
    Header := Cursor + 8;
    StreamName := ReadName(Header, Min(MetaEnd, Header + 32));
    if StreamName = '' then raise Exception.Create('Invalid CLR stream name');
    Cursor := Header + ((QWord(Length(StreamName)) + 1 + 3) and not QWord(3));
    if StreamName = '#Strings' then
    begin Strings := Metadata + StreamOffset; StringsEnd := Strings + StreamSize; end
    else if StreamName = '#Blob' then
    begin
      // TargetFrameworkAttribute's serialized framework name lives in the CLR blob heap.
      // Require the custom attribute prolog and string-length prefix.
      BlobStart := Metadata + StreamOffset; BlobEnd := BlobStart + StreamSize;
      if FInspectRuntime and (StreamSize > 0) and (StreamSize <= 64 * 1024 * 1024) then
      begin
        SetLength(Blob, StreamSize);
        ReadAt(Metadata + StreamOffset, Blob[1], StreamSize);
        FModern := (Pos(#1#0#24'.NETCoreApp,Version=v', Blob) > 0) or
          (Pos(#1#0#25'.NETCoreApp,Version=v', Blob) > 0) or
          (Pos(#1#0#26'.NETCoreApp,Version=v', Blob) > 0) or
          (Pos(#1#0#25'.NETStandard,Version=v2.1', Blob) > 0);
      end;
    end
    else if (StreamName = '#~') or (StreamName = '#-') then
    begin Tables := Metadata + StreamOffset; TablesEnd := Tables + StreamSize; end;
  end;
  if (Strings = 0) or (Tables = 0) or (Tables + 24 > TablesEnd) then
    raise Exception.Create('Missing CLR tables or string heap');
  HeapSizes := ByteAt(Tables + 6);
  if HeapSizes and 1 <> 0 then StringSize := 4 else StringSize := 2;
  if HeapSizes and 2 <> 0 then GuidSize := 4 else GuidSize := 2;
  if HeapSizes and 4 <> 0 then BlobSize := 4 else BlobSize := 2;
  Valid := QWordAt(Tables + 8);
  DataStart := Tables + 24;
  FillChar(Rows, SizeOf(Rows), 0);
  for I := 0 to High(Rows) do
    if Valid and (QWord(1) shl I) <> 0 then
    begin
      if DataStart + 4 > TablesEnd then raise Exception.Create('Truncated CLR row counts');
      Rows[I] := DWordAt(DataStart);
      Inc(DataStart, 4);
    end;
  // Table stream with extra data is uncommon; retain the DLL as unclassified
  // rather than accidentally hiding a plugin with unusual metadata.
  if HeapSizes and $40 <> 0 then raise Exception.Create('Extended CLR metadata');
  ScopeSize := CodedIndexSize(Max(Max(Rows[0], Rows[1]), Max(Rows[26], Rows[35])), 2);
  TypeRefStart := DataStart + QWord(Rows[0]) * (2 + StringSize + 3 * GuidSize);
  TypeStart := TypeRefStart + QWord(Rows[1]) * (ScopeSize + 2 * StringSize);
  ExtendsSize := CodedIndexSize(Max(Max(Rows[1], Rows[2]), Rows[27]), 2);
  if Rows[3] > 0 then FieldsSize := SimpleIndexSize(Rows[3]) else FieldsSize := SimpleIndexSize(Rows[4]);
  if Rows[5] > 0 then MethodsSize := SimpleIndexSize(Rows[5]) else MethodsSize := SimpleIndexSize(Rows[6]);
  TypeSize := 4 + 2 * StringSize + ExtendsSize + FieldsSize + MethodsSize;
  if TypeStart + QWord(Rows[2]) * TypeSize > TablesEnd then
    raise Exception.Create('Truncated CLR type definitions');
  // FieldPtr, Field and MethodPtr precede MethodDef in the metadata table stream.
  MethodPtrStart := TypeStart + QWord(Rows[2]) * TypeSize +
    QWord(Rows[3]) * SimpleIndexSize(Rows[4]) + QWord(Rows[4]) * (2 + StringSize + BlobSize);
  MethodStart := MethodPtrStart + QWord(Rows[5]) * SimpleIndexSize(Rows[6]);
  if Rows[7] > 0 then ParamSize := SimpleIndexSize(Rows[7])
  else ParamSize := SimpleIndexSize(Rows[8]);
  MethodSize := 8 + StringSize + BlobSize + ParamSize;
  if not FInspectRuntime and (MethodStart + QWord(Rows[6]) * MethodSize > TablesEnd) then
    raise Exception.Create('Truncated CLR method definitions');
  if Rows[2] > 0 then
    for Row := 0 to Rows[2] - 1 do
    begin
      Flags := DWordAt(TypeStart + Row * TypeSize);
      NameIndex := ReadIndex(TypeStart + Row * TypeSize + 4, StringSize);
      if NameIndex >= StringsEnd - Strings then raise Exception.Create('Invalid CLR type name');
      TypeName := ReadName(Strings + NameIndex, StringsEnd);
      // DNBridge accepts the conventional <assembly>.LCDSmartie type, or a
      // unique exported LCDSmartie class. Inherited methods are possible.
      if SameText(TypeName, 'LCDSmartie') and (Flags and $A0 = 0) then
      begin
        if not FInspectRuntime then FProtocol := InspectManagedProtocol(Row);
        Exit(True);
      end;
    end;
  if Rows[39] > 0 then
    raise Exception.Create('CLR exported/forwarded types require inspection');
end;

function TPluginFileReader.Classify: TPluginFileKind;
begin
  ReadPE;
  if HasNativeFunctions then Exit(pfFunctional);
  if HasManagedClass then Exit(pfFunctional);
  Result := pfSupport;
end;

function InspectPluginFile(const Path: String): TPluginFileInfo;
var Reader: TPluginFileReader;
begin
  // Only definite support libraries are hidden. Damaged, unreadable or
  // unusual files remain available for the user to investigate.
  Result.Kind := pfUnknown;
  Result.Protocol := ppUnknown;
  Reader := nil;
  try
    try
      Reader := TPluginFileReader.Create(Path);
      Result.Kind := Reader.Classify;
      Result.Protocol := Reader.FProtocol;
    except
      on E: Exception do
      begin Result.Kind := pfUnknown; Result.Protocol := ppUnknown; end;
    end;
  finally Reader.Free; end;
end;

function ClassifyPluginFile(const Path: String): TPluginFileKind;
begin
  Result := InspectPluginFile(Path).Kind;
end;

function IsModernManagedPlugin(const Path: String): Boolean;
var Reader: TPluginFileReader;
begin
  Result := False;
  Reader := nil;
  try
    try
      Reader := TPluginFileReader.Create(Path);
      Reader.FInspectRuntime := True;
      Reader.ReadPE;
      if Reader.HasNativeFunctions then Exit;
      Reader.HasManagedClass;
      Result := Reader.FModern;
    except
      // Preserve the legacy loader's own diagnostics for unreadable files.
    end;
  finally Reader.Free; end;
end;

end.
