unit UIconUtils;
// http://stackoverflow.com/questions/1703186/can-48x48-or-64x64-icons-be-obtained-from-the-vista-shell


interface

uses Graphics, ShellApi, Commctrl, LCLType;

type
  TEditActionIcon = (eaiPencil, eaiEraser, eaiContinue);

procedure DrawEditActionIcon(Bitmap: Graphics.TBitmap; Icon: TEditActionIcon; Size: Integer);


const
  SHIL_LARGE     = $00;  //The image size is normally 32x32 pixels. However, if the Use large icons option is selected from the Effects section of the Appearance tab in Display Properties, the image is 48x48 pixels.
  SHIL_SMALL     = $01;  //These images are the Shell standard small icon size of 16x16, but the size can be customized by the user.
  SHIL_EXTRALARGE= $02;  //These images are the Shell standard extra-large icon size. This is typically 48x48, but the size can be customized by the user.
  SHIL_SYSSMALL  = $03;  //These images are the size specified by GetSystemMetrics called with SM_CXSMICON and GetSystemMetrics called with SM_CYSMICON.
  SHIL_JUMBO     = $04;  //Windows Vista and later. The image is normally 256x256 pixels.
  IID_IImageList: TGUID= '{46EB5926-582E-4017-9FDF-E8998DAA0950}';

function GetImageListSH(SHIL_FLAG:Cardinal): HIMAGELIST;
procedure GetIconFromFile( aFile: string; var aIcon: TIcon;SHIL_FLAG: Cardinal );



implementation
uses Windows, SysUtils, Types, Math;



procedure DrawEditActionIcon(Bitmap: Graphics.TBitmap; Icon: TEditActionIcon; Size: Integer);
const
  PencilOutline: array[0..7] of TPoint = (
    (X: 3; Y: 17), (X: 4; Y: 12), (X: 13; Y: 3), (X: 15; Y: 2),
    (X: 18; Y: 5), (X: 18; Y: 7), (X: 8; Y: 17), (X: 3; Y: 17));
  PencilBand: array[0..1] of TPoint = ((X: 12; Y: 4), (X: 17; Y: 9));
  PencilTip: array[0..1] of TPoint = ((X: 4; Y: 12), (X: 8; Y: 16));
  EraserOutline: array[0..8] of TPoint = (
    (X: 2; Y: 13), (X: 2; Y: 11), (X: 11; Y: 2), (X: 13; Y: 2),
    (X: 18; Y: 7), (X: 18; Y: 9), (X: 10; Y: 17), (X: 6; Y: 17),
    (X: 2; Y: 13));
  EraserBand: array[0..1] of TPoint = ((X: 6; Y: 7), (X: 13; Y: 14));
  EraserBaseline: array[0..1] of TPoint = ((X: 9; Y: 17), (X: 18; Y: 17));

  procedure Stroke(const Path: array of TPoint);
  var
    Points: array of TPoint;
    I: Integer;
  begin
    SetLength(Points, Length(Path));
    for I := Low(Path) to High(Path) do
    begin
      Points[I].X := MulDiv(Path[I].X, Size, 20);
      Points[I].Y := MulDiv(Path[I].Y, Size, 20);
    end;
    Bitmap.Canvas.Polyline(Points);
  end;

  procedure Line(X1, Y1, X2, Y2: Integer);
  begin
    Bitmap.Canvas.Line(MulDiv(X1, Size, 20), MulDiv(Y1, Size, 20),
      MulDiv(X2, Size, 20), MulDiv(Y2, Size, 20));
  end;


begin
  Bitmap.SetSize(Size, Size);
  Bitmap.TransparentColor := clFuchsia;
  Bitmap.TransparentMode := tmFixed;
  Bitmap.Canvas.Brush.Color := clFuchsia;
  Bitmap.Canvas.FillRect(Types.Rect(0, 0, Size, Size));
  Bitmap.Canvas.Pen.Color := clWindowText;
  Bitmap.Canvas.Pen.Width := Max(1, MulDiv(Size, 1, 13));
  case Icon of
    eaiPencil:
      begin
        Stroke(PencilOutline);
        Stroke(PencilBand);
        Stroke(PencilTip);
      end;
    eaiEraser:
      begin
        Stroke(EraserOutline);
        Stroke(EraserBand);
        Stroke(EraserBaseline);
      end;
    eaiContinue:
      begin
        Line(3, 5, 16, 5);
        Line(16, 5, 16, 13);
        Line(16, 13, 4, 13);
        Line(4, 13, 8, 9);
        Line(4, 13, 8, 17);
      end;
  end;
  Bitmap.Transparent := True;
end;

function GetImageListSH(SHIL_FLAG:Cardinal): HIMAGELIST;
type
  _SHGetImageList = function (iImageList: integer; const riid: TGUID; var ppv: Pointer): hResult; stdcall;
var
  Handle        : THandle;
  SHGetImageList: _SHGetImageList;
begin
  Result:= 0;
  Handle:= LoadLibrary('Shell32.dll');
  if Handle<> S_OK then
  try
    SHGetImageList:= GetProcAddress(Handle, PChar(727));
    if Assigned(SHGetImageList) and (Win32Platform = VER_PLATFORM_WIN32_NT) then
      SHGetImageList(SHIL_FLAG, IID_IImageList, Pointer(Result));
  finally
    FreeLibrary(Handle);
  end;
end;


procedure GetIconFromFile( aFile: string; var aIcon: TIcon;SHIL_FLAG: Cardinal );
var
  aImgList: HIMAGELIST;
  SFI: TSHFileInfo;
  aIndex: integer;
begin // Get the index of the imagelist
  SHGetFileInfo( PChar( aFile ), FILE_ATTRIBUTE_NORMAL, SFI, SizeOf( TSHFileInfo ),
    SHGFI_ICON or SHGFI_LARGEICON or SHGFI_SHELLICONSIZE or SHGFI_SYSICONINDEX or SHGFI_TYPENAME or SHGFI_DISPLAYNAME );
  if not Assigned( aIcon ) then
    aIcon := TIcon.Create;
  // get the imagelist
  aImgList := GetImageListSH( SHIL_FLAG );
  // get index
  //aIndex := Pred( ImageList_GetImageCount( aImgList ) );
  aIndex := SFI.iIcon;
  // extract the icon handle
  aIcon.Handle := ImageList_GetIcon( aImgList, aIndex, ILD_NORMAL );
end;
end.
 
