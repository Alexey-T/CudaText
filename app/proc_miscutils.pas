(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit proc_miscutils;

{$mode objfpc}{$H+}
{$ModeSwitch advancedrecords}
{$ScopedEnums on}

interface

uses
  {$ifdef windows}
  Windows, Messages, Registry, Win32Proc,
  {$endif}
  Classes, SysUtils, Controls, StdCtrls, ComCtrls, Graphics, Types,
  ImgList, Dialogs, Forms, Menus, ExtCtrls, Math,
  LclIntf, LclType, LazFileUtils, StrUtils,
  Clipbrd,
  Markdown.Control,
  BGRABitmap,
  appjsonconfig,
  ATSynEdit,
  ATSynEdit_Globals,
  ATSynEdit_Adapter_EControl,
  ATSynEdit_Finder,
  ATStringProc,
  ATStringProc_Separator,
  ATStringProc_HtmlColor,
  ATListbox,
  ATPanelSimple,
  ATButtons,
  ATGroups,
  ATGauge,
  ATFlatToolbar,
  ATBinHex,
  ATImageBox,
  ec_SyntAnal,
  ec_syntax_format,
  proc_globdata,
  proc_py_const,
  proc_colors;

function AppFormPosGetAsString(Form: TForm; AOnlySize: boolean): string;
procedure AppFormPosSetFromString(Form: TForm; const S: string; AOnlySize: boolean; const ADesktopRect: TRect);
procedure AppRectSetFromString(var R: TRect; const S: string; AOnlySize: boolean; const ADesktopRect: TRect);

procedure AppFormFixPosToDesktop(F: TForm);
procedure AppRectFixToDesktop(var F: TRect; const DesktopR: TRect);

procedure AppListbox_CopyOneLine(L: TATListbox);
procedure AppListbox_CopyAllLines(L: TATListbox);
procedure AppListbox_Clear(L: TATListbox);

procedure AppFormLock(Ctl: TForm);
procedure AppFormUnlock(Ctl: TForm);
//procedure ControlAutosizeOnlyByWidth(C: TWinControl);

procedure AppFormHistorySave(F: TForm; const AConfigPath: string; AWithPos: boolean);
procedure AppFormHistoryLoad(F: TForm; const AConfigPath: string; AWithPos: boolean; const ADesktopRect: TRect);

procedure AppFormPutToVisibleArea(F: TForm);
procedure AppFormFocus(F: TForm; AllowShow: boolean);

function Canvas_TextMultilineExtent(C: TCanvas; const AText: string): TPoint;
function Canvas_NumberToFontStyles(Num: integer): TFontStyles;
procedure Canvas_PaintImageInRect(C: TCanvas; APic: TGraphic; const ARect: TRect);

function AppLoadPictureFromFile(const AFilename: string): TGraphic;
function AppClipboardSavePictureToFile(const fn: string): boolean;
function AppClipboardFormatsAsString: string;

procedure AppScalePanelControls(APanel: TWinControl);
procedure AppScaleSplitter(C: TSplitter);
procedure AppInitProgressForm(out AForm: TForm; out AProgress: TATGauge;
  out AButtonCancel: TATButton; const AText: string);
function AppCountCommandlineFilenames(const Ar: array of string): integer;

procedure LexerEnumSublexers(An: TecSyntAnalyzer; List: TStringList);
procedure LexerEnumStyles(An: TecSyntAnalyzer; List: TStringList);
function LexerFilenameToComponentName(const fn: string): string;

type
  TAppTreeGoto = (
    Next,
    Prev,
    Parent,
    NextBro,
    PrevBro
    );

procedure AppTreeviewJump(ATree: TTreeView; AMode: TAppTreeGoto);
procedure AppTreeviewFoldLevel(ATree: TTreeView; ALevel: integer);
procedure AppTreeviewCopy(Src, Dst: TTreeView);

procedure ApplyThemeToTreeview(C: TTreeview; AThemedColors, AChangeShowRoot: boolean);
procedure ApplyThemeToToolbar(C: TATFlatToolbar);
procedure ApplyThemeToImageBox(AImageBox: TATImageBox);
procedure ApplyThemeToMarkdown(C: TMarkdownControl);

function UpdateImagelistWithIconFromFile(AList: TCustomImagelist;
  const AFilename, ACallerAPI: string; AllowScaling: boolean=false): integer;

function AppNicePluginCaption(const S: string): string;
function AppStrToBool(const S: string): boolean; inline;
function AppBoolToStr(V: boolean): string;
function AppStringToAlignment(const S: string): TAlignment;
function AppAlignmentToString(const V: TAlignment): string;
function AppGetLeveledPath(const AFileName: string; ALevel: integer): string;
function AppPointsDiffByDelta(const P1, P2: TPoint; Delta: integer): boolean;

function AppViewerGotoFromString(V: TATBinHex; const SInput: string): boolean;
procedure AppApplyThemeToViewer(V: TATBinHex);

function ExtractFileName_Fixed(const FileName: string): string;
function ExtractFileDir_Fixed(const FileName: string): string;

procedure Canvas_PaintCheckers(C: TCanvas;
  ASizeX, ASizeY: integer;
  ACellSize: integer;
  AColor1, AColor2: TColor);

procedure AppMenuCopy(ASrc, ADest: TMenu);
function AppMenuGetIndexToInsert(AMenu: TMenuItem; ACaption: string): integer;
procedure AppMenuShowAtEditorCorner(AMenu: TPopupMenu; Ed: TATSynEdit);

type
  TAppPointArray = array of TPoint;

function ConvertShiftStateToString(const Shift: TShiftState): string;
function ConvertKeyboardStateToShiftState: TShiftState; //like VCL

function ConvertFileDateToNiceString(const AFilename: string): string;
function ConvertFilenameToMenuCaption(const fn: string): string;

function ConvertFinderOptionsToString(F: TATEditorFinder): string;
procedure ConvertFinderOptionsFromString(F: TATEditorFinder; const S: string);

function ConvertStringToIntArray(const AText: string): TATIntArray;
function ConvertIntArrayToString(const A: TATIntArray): string;
function ConvertStringToPointArray(const AText: string): TAppPointArray;
function ConvertTwoPointsToDiffPoint(APrevPnt, ANewPnt: TPoint): TPoint;

function ConvertMultiSelectStyleToString(St: TMultiSelectStyle): string;
function ConvertStringToMultiSelectStyle(const S: string): TMultiSelectStyle;
function ConvertCssColorToTColor(const S: string): TColor;

type
  { TAppPanelEx }

  TAppPanelEx = class(TPanel)
  public
    ColorFrame: TColor;
    PaddingX: integer;
    PaddingY: integer;
    constructor Create(TheOwner: TComponent); override;
    procedure Paint; override;
  end;

type
  { TAppSplitter }

  TAppSplitter = class(TSplitter)
  public
    CustomColored: boolean;
    procedure Paint; override;
  end;

var
  AppHtmlTags: TStringList = nil;

procedure AppInitHtmlTags;

procedure AppStringsDeduplicate(L: TStringList; CaseSens: boolean);
function AppStringsTrailingText(L: TStringList; AItemCount: integer): string;

{$ifdef windows}
function IsWin32DarkModeViaRegistry: Boolean;
{$endif}

function AppIsColorDark(C: TColor): boolean;
function AppContrastColor(AColor: TColor): TColor;

type
  TAppGroupsPoints = array[TATGroupsNums] of TPoint;

procedure AppGroups_GetSizes(Gr: TATGroups; out APanelSize: TPoint; out APageSize: TAppGroupsPoints);
procedure AppGroups_SetSizes(Gr: TATGroups; const APanelSize: TPoint; const APageSize: TAppGroupsPoints);

function EditorLinkIsEmail(S: string): boolean;
procedure EditorOpenLink(const S: string);


implementation

uses
  LowerCanvas_FillRect;

procedure LexerEnumSublexers(An: TecSyntAnalyzer; List: TStringList);
var
  i: Integer;
  AnLink: TecSyntAnalyzer;
begin
  List.Clear;
  for i:= 0 to An.SubAnalyzers.Count-1 do
  begin
    AnLink:= An.SubAnalyzers[i].SyntAnalyzer;
    if AnLink<>nil then
      List.Add(AnLink.LexerName)
    else
      List.Add('');
  end;
end;

procedure LexerEnumStyles(An: TecSyntAnalyzer; List: TStringList);
var
  i: Integer;
begin
  List.Clear;
  for i:= 0 to An.Formats.Count-1 do
    List.Add(An.Formats[i].DisplayName);
end;

procedure AppTreeviewJump(ATree: TTreeView; AMode: TAppTreeGoto);
var
  tn, tn2: TTreeNode;
begin
  with ATree do
    if Selected<>nil then
    begin
      case AMode of
        TAppTreeGoto.Next:
          tn:= Selected.GetNext;
        TAppTreeGoto.Prev:
          tn:= Selected.GetPrev;
        TAppTreeGoto.Parent:
          tn:= Selected.Parent;
        TAppTreeGoto.NextBro:
          begin
            tn:= Selected.GetNextSibling;
            tn2:= Selected;
            if tn=nil then
              repeat
                tn2:= tn2.Parent;
                if tn2=nil then Break;
                tn:= tn2.GetNextSibling;
                if tn<>nil then Break;
              until false;
          end;
        TAppTreeGoto.PrevBro:
          begin
            tn:= Selected.GetPrevSibling;
            if tn=nil then
              tn:= Selected.Parent;
          end;
        else tn:= nil;
      end;
      if tn<>nil then
      begin
        Selected:= tn;
        ATree.OnDblClick(nil);
      end;
    end;
end;


function ConvertTwoPointsToDiffPoint(APrevPnt, ANewPnt: TPoint): TPoint;
begin
  if APrevPnt.Y=ANewPnt.Y then
  begin
    Result.Y:= 0;
    Result.X:= ANewPnt.X-APrevPnt.X;
  end
  else
  begin
    Result.Y:= ANewPnt.Y-APrevPnt.Y;
    Result.X:= ANewPnt.X;
  end;
end;

function ConvertKeyboardStateToShiftState: TShiftState;
begin
  Result:= [];
  if GetKeyState(VK_SHIFT) < 0 then Include(Result, ssShift);
  if GetKeyState(VK_CONTROL) < 0 then Include(Result, ssCtrl);
  if GetKeyState(VK_MENU) < 0 then Include(Result, ssAlt);
  if GetKeyState(VK_LWIN) < 0 then Include(Result, ssMeta);
  if GetKeyState(VK_LBUTTON) < 0 then Include(Result, ssLeft);
  if GetKeyState(VK_RBUTTON) < 0 then Include(Result, ssRight);
  if GetKeyState(VK_MBUTTON) < 0 then Include(Result, ssMiddle);
  if GetKeyState(VK_XBUTTON1) < 0 then Include(Result, ssExtra1);
  if GetKeyState(VK_XBUTTON2) < 0 then Include(Result, ssExtra2);
end;

function ConvertShiftStateToString(const Shift: TShiftState): string;
var
  Buf: string[10];
begin
  Buf:= '';
  if ssShift in Shift then Buf+= 's';
  if ssCtrl in Shift then Buf+= 'c';
  if ssAlt in Shift then Buf+= 'a';
  if ssMeta in Shift then Buf+= 'm';
  if ssLeft in Shift then Buf+= 'L';
  if ssRight in Shift then Buf+= 'R';
  if ssMiddle in Shift then Buf+= 'M';
  if ssExtra1 in Shift then Buf+= '4';
  if ssExtra2 in Shift then Buf+= '5';
  Result:= Buf;
end;


function UpdateImagelistWithIconFromFile(AList: TCustomImagelist;
  const AFilename, ACallerAPI: string; AllowScaling: boolean=false): integer;
var
  bgra: TBGRABitmap;
  bmp: TCustomBitmap;
  ext: string;
begin
  Result:= -1;
  if AFilename='' then exit;
  if not FileExists(AFilename) then
  begin
    MsgLogConsole('ERROR: Missing icon filename in '+ACallerAPI+': '+AFilename);
    exit;
  end;

  ext:= ExtractFileExt(AFilename);

  try
    if ext='.png' then
    begin
      bgra:= TBGRABitmap.Create;
      try
        bgra.LoadFromFile(AFilename);
        if AllowScaling then
          if (bgra.Width<>AList.Width) then
            BGRAReplace(bgra, bgra.Resample(AList.Width, AList.Height));
        AList.Add(bgra.Bitmap, nil);
      finally
        FreeAndNil(bgra);
      end;
    end
    else
    if ext='.bmp' then
    begin
      bmp:= TBitmap.Create;
      try
        bmp.LoadFromFile(AFilename);
        bmp.Transparent:= true;
        AList.Add(bmp, nil);
      finally
        FreeAndNil(bmp);
      end;
    end
    else
    begin
      MsgLogConsole('ERROR: Unknown icon file type in '+ACallerAPI+': '+AFilename);
      exit;
    end;

    Result:= AList.Count-1;
  except
    MsgLogConsole('ERROR: Error loading icon from file: '+AFilename);
  end;
end;

function Canvas_NumberToFontStyles(Num: integer): TFontStyles;
begin
  Result:= [];
  if (Num and FONT_B)<>0 then Include(Result, fsBold);
  if (Num and FONT_I)<>0 then Include(Result, fsItalic);
  if (Num and FONT_U)<>0 then Include(Result, fsUnderline);
  if (Num and FONT_S)<>0 then Include(Result, fsStrikeOut);
end;

function ConvertStringToPointArray(const AText: string): TAppPointArray;
var
  Sep: TATStringSeparator;
  P: TPoint;
begin
  Result:= nil;
  Sep.Init(AText);
  repeat
    if not Sep.GetItemInt(P.X, MaxInt) then Break;
    if (P.X=MaxInt) then Exit(nil);
    if not Sep.GetItemInt(P.Y, MaxInt) then Break;
    if (P.Y=MaxInt) then Exit(nil);
    SetLength(Result, Length(Result)+1);
    Result[Length(Result)-1]:= P;
  until false;
end;


function AppLoadPictureFromFile(const AFilename: string): TGraphic;
var
  ext: string;
  ImageEx: TBGRABitmap;
  Bmp: TBitmap;
begin
  Result:= nil;
  if not FileExists(AFilename) then exit;
  ext:= LowerCase(ExtractFileExt(AFilename));

  if ext='.png' then
    Result:= TPortableNetworkGraphic.Create
  else
  if ext='.gif' then
    Result:= TGIFImage.Create
  else
  if ext='.bmp' then
    Result:= TBitmap.Create
  else
  if (ext='.jpg') or (ext='.jpeg') or (ext='.jfif') then
    Result:= TJPEGImage.Create
  else
  if ext='.webp' then
  try
    ImageEx:= nil; //important, init it for the case of exception in TBGRABitmap.Create()
    ImageEx:= TBGRABitmap.Create(AFilename);
    if not Assigned(ImageEx) then exit;
    Bmp:= TBitmap.Create;
    Bmp.PixelFormat:= pf24bit;
    Bmp.Transparent:= true;
    Bmp.SetSize(ImageEx.Width, ImageEx.Height);
    ImageEx.Draw(Bmp.Canvas, 0, 0, True);
    Result:= Bmp;
    exit;
  finally
    if Assigned(ImageEx) then
      FreeAndNil(ImageEx);
  end
  else
    exit;

  try
    Result.LoadFromFile(AFilename);
    Result.Transparent:= true;
  except
    FreeAndNil(Result);
  end;
end;


function AppClipboardSavePictureToFile(const fn: string): boolean;
begin
  if Clipboard.HasPictureFormat then
  begin
    if FileExists(fn) then
      DeleteFileUTF8(fn);
    with TPicture.Create do
    try
      Assign(Clipboard);
      SaveToFile(fn);
    finally
      Free;
    end;
    Result:= FileExists(fn);
  end
  else
    Result:= false;
end;


procedure Canvas_PaintImageInRect(C: TCanvas; APic: TGraphic; const ARect: TRect);
var
  Bitmap: TBitmap;
begin
  Bitmap:= TBitmap.Create;
  try
    Bitmap.PixelFormat:= pf24bit;
    Bitmap.SetSize(APic.Width, APic.Height);
    Bitmap.Canvas.Brush.Color:= clWhite;
    Bitmap.Canvas.FillRect(0, 0, Bitmap.Width, Bitmap.Height);
    Bitmap.Canvas.Draw(0, 0, APic);
    C.AntialiasingMode:= amOn;
    C.StretchDraw(ARect, Bitmap);
  finally
    FreeAndNil(Bitmap);
  end;
end;


function ConvertDateTimeToNiceString(const ADate: TDateTime): string;
var
  DTime: TDateTime;
  NHour, NMinute, NSec, NMilSec: word;
begin
  //fix result: make millisec=0, make seconds even int
  DecodeTime(ADate, NHour, NMinute, NSec, NMilSec);
  NMilSec:= 0;
  //NSec:= NSec div 2 * 2;
  DTime:= EncodeTime(NHour, NMinute, NSec, NMilSec);
  Result:= FormatDateTime('yyyy-mm-dd_hh-nn-ss', ComposeDateTime(ADate, DTime));
end;

function ConvertFileDateToNiceString(const AFilename: string): string;
var
  NValue: Longint;
  D: TDateTime;
begin
  NValue:= FileAgeUTF8(AFilename);
  if NValue<0 then exit('');
  D:= FileDateToDateTime(NValue);
  Result:= ConvertDateTimeToNiceString(D);
end;


procedure ApplyThemeToTreeview(C: TTreeview; AThemedColors, AChangeShowRoot: boolean);
var
  Op: TTreeViewOptions;
begin
  if AThemedColors then
  begin
    C.Font.Name:= UiOps.VarFontName;
    C.Font.Size:= ATEditorScaleFont(UiOps.VarFontSize);
    C.Font.Color:= GetAppColor(TAppThemeColor.TreeFont);
    C.BackgroundColor:= GetAppColor(TAppThemeColor.TreeBg);
    C.SelectionFontColor:= GetAppColor(TAppThemeColor.TreeSelFont);
    C.SelectionFontColorUsed:= true;
    if C.Focused then
      C.SelectionColor:= GetAppColor(TAppThemeColor.TreeSelBg)
    else
      C.SelectionColor:= GetAppColor(TAppThemeColor.TreeSelBg2);
    C.TreeLinePenStyle:= psSolid;
    C.ExpandSignColor:= GetAppColor(TAppThemeColor.TreeSign);
  end;

  C.BorderStyle:= bsNone;
  C.ExpandSignType:= tvestArrowFill;

  Op:= [
    tvoAutoItemHeight,
    tvoKeepCollapsedNodes,
    tvoShowButtons,
    tvoRowSelect,
    tvoRightClickSelect,
    tvoReadOnly,
    tvoNoDoubleClickExpand
    ];

  // preserve the multi-selection a plugin enabled via
  // tree_proc(TREE_SET_MULSELECT): this full Options:= reassignment
  // must not silently turn it off - TREE_THEME re-runs this function
  // AFTER a plugin's init code (tvoAllowMultiselect is the same flag
  // the MultiSelect property sets)
  if tvoAllowMultiselect in C.Options then
    Include(Op, tvoAllowMultiselect);

  if AChangeShowRoot or C.ShowRoot then
    Include(Op, tvoShowRoot)
  else
    Exclude(Op, tvoShowRoot);

  {
  if UiOps.TreeShowLines then
    Include(Op, tvoShowLines)
  else
    Exclude(Op, tvoShowLines);
  }

  if UiOps.TreeShowTooltips then
    Include(Op, tvoToolTips)
  else
    Exclude(Op, tvoToolTips);

  C.Options:= Op;

  if UiOps.ScrollbarsNew then
    C.ScrollBars:= ssNone
  else
    C.ScrollBars:= ssVertical;

  C.Invalidate;
end;

procedure ApplyThemeToToolbar(C: TATFlatToolbar);
begin
  C.Color:= GetAppColor(TAppThemeColor.TabBg);
  C.Invalidate;
end;

procedure ApplyThemeToMarkdown(C: TMarkdownControl);
begin
  C.BaseFontSize:= UiOps.VarFontSize;
  C.FontName:= UiOps.VarFontName;
  C.MonoFontName:= EditorOps.OpFontName;
  C.FontColor:= AppTheme.Colors[TAppThemeColor.EdTextFont].color;
  C.Color:= AppTheme.Colors[TAppThemeColor.EdTextBg].color;
  C.FontCodeColor:= C.FontColor;
  C.BGCodeColor:= AppTheme.Styles[TAppThemeStyle.IncludeBG1].BgColor;
  C.FontQuoteColor:= AppTheme.Styles[TAppThemeStyle.Id2].Font.Color;
  C.SelectionColor:= AppTheme.Colors[TAppThemeColor.EdSelBg].color;
  C.HyperLinkColor:= AppTheme.Colors[TAppThemeColor.EdLinks].color;

  //GitHub markdown style, hardcoded (values of the "GitHub spacing"
  //checkbox in the lazmarkdown demo; no API to turn it off): approximations
  //for a 1.5 em line height, in the units each property defines
  C.ParagraphSpacing:= 16;
  C.HeadingSpacing:= 33;
  C.ListItemSpacing:= 17;
  C.CodeBlockPadding:= 67;
  C.TableCellPaddingX:= 54;
  C.TableCellPaddingY:= 25;
end;


function AppClipboardFormatsAsString: string;
var
  Buf: string[6];
begin
  Buf:= '';
  if Clipboard.HasFormat(CF_Text) then
    Buf+= 't';
  if Clipboard.HasFormat(CF_HTML) then
    Buf+= 'h';
  if Clipboard.HasPictureFormat then
    Buf+= 'p';

  if Clipboard.HasFormat(ATEditorOptions.ClipboardColumnFormat) then
    Buf+= 'c';
  if Clipboard.HasFormat(ATEditorOptions.ClipboardExFormat) then
    Buf+= 'x';

  Result:= Buf;
end;

procedure AppScalePanelControls(APanel: TWinControl);
var
  Ctl: TControl;
  i: integer;
begin
  for i:= 0 to APanel.ControlCount-1 do
  begin
    Ctl:= APanel.Controls[i];

    if (Ctl is TATButton) or (Ctl is TATPanelSimple) then
    begin
      Ctl.Width:= ATEditorScale(Ctl.Width);
      Ctl.Height:= ATEditorScale(Ctl.Height);
    end;

    if Ctl is TATPanelSimple then
      AppScalePanelControls(Ctl as TATPanelSimple)
  end;
end;

function AppStrToBool(const S: string): boolean; inline;
begin
  Result:= S='1';
end;

function AppBoolToStr(V: boolean): string;
const
  Items: array[boolean] of string = ('0', '1');
begin
  Result:= Items[V];
end;

procedure AppTreeviewFoldLevel(ATree: TTreeView; ALevel: integer);
var
  Node: TTreeNode;
  i: integer;
begin
  ATree.Items.BeginUpdate;
  ATree.FullExpand;
  try
    for i:= 0 to ATree.Items.Count-1 do
    begin
      Node:= ATree.Items[i];
      if Node.Level>=ALevel-1 then
        Node.Collapse(true);
    end;
  finally
    ATree.Items.EndUpdate;
  end;
end;


function ExtractFileName_Fixed(const FileName: string): string;
var
  EndSep: Set of Char;
  I: integer;
begin
  I := Length(FileName);
  EndSep:= AllowDirectorySeparators; //dont include ":", needed for NTFS streams
  while (I > 0) and not CharInSet(FileName[I],EndSep) do
    Dec(I);
  Result := Copy(FileName, I + 1, MaxInt);
end;

function ExtractFileDir_Fixed(const FileName: string): string;
var
  EndSep: Set of Char;
  I: integer;
begin
  I := Length(FileName);
  EndSep:= AllowDirectorySeparators; //dont include ":", for ntfs streams
  while (I > 0) and not CharInSet(FileName[I],EndSep) do
    Dec(I);
  if (I > 1) and CharInSet(FileName[I],AllowDirectorySeparators) and
     not CharInSet(FileName[I - 1],EndSep) then
    Dec(I);
  Result := Copy(FileName, 1, I);
end;


procedure AppTreeviewCopy(Src, Dst: TTreeView);
var
  SrcItem, DstItem: TTreeNode;
  R, R2: TATRangeInCodeTree;
  i: integer;
begin
  Dst.BeginUpdate;
  try
    Dst.Items.Assign(Src.Items);

    {
    //causes exception 'Control "" has no parent window" when called from TfmMain.DoOnTabFocus
    if Assigned(Src.Selected) then
      Dst.Selected:= Dst.Items[Src.Selected.AbsoluteIndex];
      }

    for i:= 0 to Src.Items.Count-1 do
    begin
      SrcItem:= Src.Items[i];
      DstItem:= Dst.Items[i];

      DstItem.Expanded:= SrcItem.Expanded;

      //copying of Item.Data, must create new range
      if SrcItem.Data<>nil then
        if TObject(SrcItem.Data) is TATRangeInCodeTree then
        begin
          R:= TATRangeInCodeTree(SrcItem.Data);
          R2:= TATRangeInCodeTree.Create;
          R2.Assign(R);
          DstItem.Data:= R2;
        end;
    end;
  finally
    Dst.EndUpdate;
  end;
end;


function AppViewerGotoFromString(V: TATBinHex; const SInput: string): boolean;
var
  Num: Int64;
begin
  Result:= false;
  if SEndsWith(SInput, '%') then
  begin
    Num:= StrToIntDef(Copy(SInput, 1, Length(SInput)-1), -1);
    Result:= Num>=0;
    if Result then
      V.PosPercent:= Num;
  end
  else
  begin
    if SBeginsWith(SInput, 'x') then
      Num:= StrToInt64Def('$'+Copy(SInput, 2), -1)
    else
    if SBeginsWith(SInput, 'd') then
      Num:= StrToInt64Def(Copy(SInput, 2), -1)
    else
      Num:= StrToInt64Def(SInput, -1);
    Result:= Num>=0;
    if Result then
      V.PosAt(Num);
  end;
end;

procedure AppApplyThemeToViewer(V: TATBinHex);
var
  St: TecSyntaxFormat;
begin
  V.Font.Name:= EditorOps.OpFontName;
  V.Font.Size:= EditorOps.OpFontSize;
  V.Font.Quality:= EditorOps.OpFontQuality;
  V.Font.Color:= GetAppColor(TAppThemeColor.EdTextFont);
  V.FontGutter.Name:= EditorOps.OpFontName;
  V.FontGutter.Size:= EditorOps.OpFontSize;
  V.FontGutter.Quality:= EditorOps.OpFontQuality;
  V.FontGutter.Color:= GetAppColor(TAppThemeColor.EdGutterFont);
  V.Color:= GetAppColor(TAppThemeColor.EdTextBg);
  V.TextColorGutter:= GetAppColor(TAppThemeColor.EdGutterBg);
  V.TextColorURL:= GetAppColor(TAppThemeColor.EdLinks);
  V.TextColorHi:= GetAppColor(TAppThemeColor.EdStateAdded);
  V.TextColorMarker:= GetAppColor(TAppThemeColor.EdMarkers);

  St:= GetAppStyle(TAppThemeStyle.SectionBG1);
  V.TextColorHexBack:= St.BgColor;

  St:= GetAppStyle(TAppThemeStyle.Id);
  V.TextColorHex:= St.Font.Color;

  St:= GetAppStyle(TAppThemeStyle.Id1);
  V.TextColorHex2:= St.Font.Color;

  St:= GetAppStyle(TAppThemeStyle.Comment);
  V.TextColorLines:= St.Font.Color;
end;


procedure ApplyThemeToImageBox(AImageBox: TATImageBox);
begin
  if Assigned(AImageBox) then
  begin
    AImageBox.Color:= GetAppColor(TAppThemeColor.EdTextBg);
  end;
end;

function AppStringToAlignment(const S: string): TAlignment;
begin
  case S of
    'L': Result:= taLeftJustify;
    'R': Result:= taRightJustify
     else Result:= taCenter;
  end;
end;

function AppAlignmentToString(const V: TAlignment): string;
const
  Ar: array[TAlignment] of string = ('L', 'R', 'C');
begin
  Result:= Ar[V];
end;

procedure Canvas_PaintCheckers(C: TCanvas;
  ASizeX, ASizeY: integer;
  ACellSize: integer;
  AColor1, AColor2: TColor);
var
  i, j: integer;
begin
  CanvasFillRect(C, Rect(0, 0, ASizeX, ASizeY), AColor1);

  for i:= 0 to ASizeX div ACellSize + 1 do
    for j:= 0 to ASizeY div ACellSize + 1 do
      if odd(i) xor odd(j) then
      begin
        CanvasFillRect(C,
          Rect(
            i*ACellSize,
            j*ACellSize,
            (i+1)*ACellSize,
            (j+1)*ACellSize),
          AColor2);
      end;
end;

procedure MenuItem_Copy(ASrc, ADest: TMenuItem);
var
  mi: TMenuItem;
  i: integer;
begin
  ADest.Clear;
  ADest.Action:= ASrc.Action;
  ADest.AutoCheck:= ASrc.AutoCheck;
  ADest.Caption:= ASrc.Caption;
  ADest.Checked:= ASrc.Checked;
  ADest.Default:= ASrc.Default;
  ADest.Enabled:= ASrc.Enabled;
  ADest.Bitmap:= ASrc.Bitmap;
  ADest.GroupIndex:= ASrc.GroupIndex;
  ADest.GlyphShowMode:= ASrc.GlyphShowMode;
  ADest.HelpContext:= ASrc.HelpContext;
  ADest.Hint:= ASrc.Hint;
  ADest.ImageIndex:= ASrc.ImageIndex;
  ADest.RadioItem:= ASrc.RadioItem;
  ADest.RightJustify:= ASrc.RightJustify;
  ADest.ShortCut:= ASrc.ShortCut;
  ADest.ShortCutKey2:= ASrc.ShortCutKey2;
  ADest.ShowAlwaysCheckable:= ASrc.ShowAlwaysCheckable;
  ADest.SubMenuImages:= ASrc.SubMenuImages;
  //ADest.SubMenuImagesWidth:= ASrc.SubMenuImagesWidth; //needs Laz 1.9+
  ADest.Visible:= ASrc.Visible;
  ADest.OnClick:= ASrc.OnClick;
  ADest.OnDrawItem:= ASrc.OnDrawItem;
  ADest.OnMeasureItem:= ASrc.OnMeasureItem;
  ADest.Tag:= ASrc.Tag;

  for i:= 0 to ASrc.Count-1 do
  begin
    mi:= TMenuItem.Create(ASrc.Owner);
    MenuItem_Copy(ASrc.Items[i], mi);
    ADest.Add(mi);
  end;
end;

procedure AppMenuCopy(ASrc, ADest: TMenu);
begin
  MenuItem_Copy(ASrc.Items, ADest.Items);
end;

function AppMenuGetIndexToInsert(AMenu: TMenuItem; ACaption: string): integer;
var
  i: integer;
begin
  Result:= -1;
  ACaption:= StringReplace(ACaption, '&', '', [rfReplaceAll]);
  ACaption:= LowerCase(ACaption);

  for i:= 0 to AMenu.Count-1 do
    if LowerCase(AMenu.Items[i].Caption)>ACaption then
      exit(i);
end;


function LexerFilenameToComponentName(const fn: string): string;
var
  i: integer;
begin
  Result:= ChangeFileExt(ExtractFileName(fn), '');
  for i:= 1 to Length(Result) do
    if Pos(Result[i], ' ~!@#$%^&*()[]-+=;:.,')>0 then
      Result[i]:= '_';
end;


procedure AppFormFocus(F: TForm; AllowShow: boolean);
begin
  if Assigned(F) and F.Enabled then
  begin
    if not F.Visible then
      if AllowShow then
        F.Show
      else
        exit;
    F.SetFocus;

    {
    todo: make focusing of editor inside floating group
    }
  end;
end;

procedure AppFormHistoryLoad(F: TForm; const AConfigPath: string; AWithPos: boolean; const ADesktopRect: TRect);
var
  c: TAppJsonConfig;
  S: string;
begin
  c:= TAppJsonConfig.Create(nil);
  try
    try
      c.Filename:= AppFile_History;
    except
      exit;
    end;

    S:= c.GetValue(AConfigPath, '');
    if S<>'' then
      AppFormPosSetFromString(F, S, not AWithPos, ADesktopRect);
  finally
    c.Free;
  end;
end;

procedure AppFormHistorySave(F: TForm; const AConfigPath: string; AWithPos: boolean);
var
  c: TAppJsonConfig;
begin
  c:= TAppJsonConfig.Create(nil);
  try
    try
      c.Filename:= AppFile_History;
    except
      exit;
    end;

    c.SetValue(AConfigPath, AppFormPosGetAsString(F, not AWithPos));
  finally
    c.Free;
  end;
end;


procedure AppMenuShowAtEditorCorner(AMenu: TPopupMenu; Ed: TATSynEdit);
var
  P: TPoint;
begin
  P:= Ed.ClientToScreen(Point(0, 0));
  AMenu.Popup(P.X, P.Y);
end;

function ConvertStringToIntArray(const AText: string): TATIntArray;
var
  Sep: TATStringSeparator;
  N: integer;
begin
  SetLength(Result{%H-}, 0);
  Sep.Init(AText);
  repeat
    if not Sep.GetItemInt(N, 0) then Break;
    SetLength(Result, Length(Result)+1);
    Result[Length(Result)-1]:= N;
  until false;
end;

function ConvertIntArrayToString(const A: TATIntArray): string;
var
  i: integer;
begin
  Result:= '';
  for i:= 0 to Length(A)-1 do
    Result+= IntToStr(A[i])+',';
  SetLength(Result, Length(Result)-1);
end;


function ConvertFinderOptionsToString(F: TATEditorFinder): string;
var
  Buf: string[15];
begin
  Buf:= '';
  if F.OptBack then
    Buf+= 'b';
  if F.OptCase then
    Buf+= 'c';
  if F.OptRegex then
    Buf+= 'r';
  if F.OptWords then
    Buf+= 'w';
  if F.OptFromCaret then
    Buf+= 'f';
  if F.OptInSelection then
    Buf+= 's';
  if F.OptConfirmReplace then
    Buf+= 'o';
  if F.OptWrapped then
    Buf+= 'a';
  if F.OptWrappedConfirm then
    Buf+= 'A';
  if F.OptPreserveCase then
    Buf+= 'P';
  if F.OptTokens<>TATFinderTokensAllowed.All then
  begin
    Buf+= 'T';
    Buf+= IntToStr(Ord(F.OptTokens));
  end;

  Result:= Buf;
end;

procedure ConvertFinderOptionsFromString(F: TATEditorFinder; const S: string);
var
  N: integer;
begin
  F.OptBack:= Pos('b', S)>0;
  F.OptCase:= Pos('c', S)>0;
  F.OptRegex:= Pos('r', S)>0;
  F.OptWords:= Pos('w', S)>0;
  F.OptFromCaret:= Pos('f', S)>0;
  F.OptInSelection:= Pos('s', S)>0;
  F.OptConfirmReplace:= Pos('o', S)>0;
  F.OptWrapped:= Pos('a', S)>0;
  F.OptWrappedConfirm:= Pos('A', S)>0;
  F.OptPreserveCase:= Pos('P', S)>0;
  F.OptTokens:= TATFinderTokensAllowed.All;

  N:= Pos('T', S);
  if (N>0) and (N<Length(S)) then
  begin
    N:= StrToIntDef(S[N+1], 0);
    F.OptTokens:= TATFinderTokensAllowed(N);
  end;
end;

function ConvertFilenameToMenuCaption(const fn: string): string;
begin
  Result:= ExtractFileName(fn)+' ('+ExtractFileDir(fn)+')';
end;

procedure AppScaleSplitter(C: TSplitter);
var
  NSize: integer;
begin
  NSize:= ATEditorScale(4);
  if C.Align in [alLeft, alRight] then
    C.Width:= NSize
  else
    C.Height:= NSize;
end;

function AppNicePluginCaption(const S: string): string;
begin
  Result:= S;
  Result:= StringReplace(Result, '\', ': ', [rfReplaceAll]);
  Result:= StringReplace(Result, '&', '', [rfReplaceAll]);
end;

function AppFormPosGetAsString(Form: TForm; AOnlySize: boolean): string;
var
  X, Y, W, H: integer;
begin
  if AOnlySize then
  begin
    X:= 0;
    Y:= 0;
  end
  else
  begin
    X:= Form.Left;
    Y:= Form.Top;
  end;
  W:= Form.Width;
  H:= Form.Height;

  Result:= Format('%d,%d,%d,%d', [X, Y, W, H]);
end;

procedure AppRectSetFromString(var R: TRect; const S: string; AOnlySize: boolean; const ADesktopRect: TRect);
var
  Sep: TATStringSeparator;
  X, Y, W, H: integer;
begin
  if S='' then exit;
  Sep.Init(S);
  Sep.GetItemInt(X, R.Left);
  Sep.GetItemInt(Y, R.Top);
  Sep.GetItemInt(W, R.Width);
  Sep.GetItemInt(H, R.Height);

  //prevert LCL exceptions when numbers are too big, CudaText issue #3626
  X:= Min(X, ADesktopRect.Right-50);
  Y:= Min(Y, ADesktopRect.Bottom-50);
  W:= Min(W, ADesktopRect.Width);
  H:= Min(H, ADesktopRect.Height);

  if not AOnlySize then
  begin
    R.Left:= X;
    R.Top:= Y;
  end;

  R.Right:= R.Left+W;
  R.Bottom:= R.Top+H;
end;


procedure AppFormPosSetFromString(Form: TForm; const S: string; AOnlySize: boolean; const ADesktopRect: TRect);
var
  R: TRect;
begin
  R:= Form.BoundsRect;
  AppRectSetFromString(R, S, AOnlySize, ADesktopRect);
  if Form.BoundsRect<>R then
    Form.BoundsRect:= R;
end;

procedure AppFormLock(Ctl: TForm);
begin
  Ctl.DisableAutoSizing;

  {$ifdef windows}
  Ctl.Perform(WM_SetRedraw, 0, 0);
  {$endif}
end;

procedure AppFormUnlock(Ctl: TForm);
begin
  Ctl.EnableAutoSizing;

  {$ifdef windows}
  Ctl.Perform(WM_SetRedraw, 1, 0);
  SetWindowPos(Ctl.Handle, 0, 0, 0, 0, 0,
    SWP_FRAMECHANGED or SWP_NOCOPYBITS or SWP_NOMOVE or SWP_NOZORDER or SWP_NOSIZE);
  {$endif}
end;

{
procedure ControlAutosizeOnlyByWidth(C: TWinControl);
var
  N, i: integer;
begin
  N:= 0;
  for i:= 0 to C.ControlCount-1 do
    if C.Controls[i].Visible then
      Inc(N, C.Controls[i].Width);
  C.Width:= N;
end;
}

function Canvas_TextMultilineExtent(C: TCanvas; const AText: string): TPoint;
var
  Sep: TATStringSeparator;
  SItem: string;
  Ext: Types.TSize;
begin
  Result.X:= 0;
  Result.Y:= 0;
  Sep.Init(AText, #10);
  while Sep.GetItemStr(SItem) do
  begin
    Ext:= C.TextExtent(SItem);
    Inc(Result.Y, Ext.cy);
    Result.X:= Max(Result.X, Ext.cx);
  end;
end;

{ TAppSplitter }

procedure TAppSplitter.Paint;
begin
  if CustomColored then
  begin
    CanvasFillRect(Canvas,
      Rect(0, 0, Width, Height),
      Self.Color);
  end
  else
    inherited Paint;
end;

{ TAppPanelEx }

constructor TAppPanelEx.Create(TheOwner: TComponent);
begin
  inherited;
  BevelInner:= bvNone;
  BevelOuter:= bvNone;
  BorderStyle:= bsNone;
  Color:= clYellow;
  ColorFrame:= clRed;
  PaddingX:= 1;
  PaddingY:= 1;
end;

procedure TAppPanelEx.Paint;
var
  C: TCanvas;
  R: TRect;
  Sep: TATStringSeparator;
  SItem: string;
  H, NX, NY: integer;
begin
  R:= ClientRect;
  C:= Canvas;
  C.Brush.Color:= Color;
  C.Pen.Color:= ColorFrame;
  C.Rectangle(R);
  C.Font.Assign(Self.Font);
  InflateRect(R, -1, -1);

  NX:= PaddingX;
  NY:= PaddingY;
  H:= C.TextHeight('Wj');

  Sep.Init(Caption, #10);
  while Sep.GetItemStr(SItem) do
  begin
    C.TextOut(NX, NY, SItem);
    Inc(NY, H);
  end;
end;

function AppGetLeveledPath(const AFileName: string; ALevel: integer): string;
var
  N, i: integer;
begin
  Result:= '';
  if AFileName='' then exit;
  N:= Length(AFileName)+1;
  for i:= 0 to ALevel do
  begin
    N:= RPosEx(DirectorySeparator, AFileName, N-1);
    if N<=0 then
      Break;
  end;
  Result:= Copy(AFileName, N+1, MaxInt);
end;

procedure AppListbox_CopyOneLine(L: TATListbox);
begin
  if L.IsIndexValid(L.ItemIndex) then
    SClipboardCopy(L.Items[L.ItemIndex]);
end;

procedure AppListbox_CopyAllLines(L: TATListbox);
begin
  SClipboardCopy(L.Items.Text);
end;

procedure AppListbox_Clear(L: TATListbox);
begin
  L.Items.Clear;
  L.ItemIndex:= -1;
  L.ItemTop:= 0;
  L.Invalidate;
end;


function ConvertMultiSelectStyleToString(St: TMultiSelectStyle): string;
var
  Buf: string[5];
begin
  Buf:= '';
  if msControlSelect in St then
    Buf+= 'c';
  if msShiftSelect in St then
    Buf+= 's';
  if msVisibleOnly in St then
    Buf+= 'v';
  if msSiblingOnly in St then
    Buf+= 'i';

  Result:= Buf;
end;

function ConvertStringToMultiSelectStyle(const S: string): TMultiSelectStyle;
begin
  Result:= [];
  if Pos('c', S)>0 then Include(Result, msControlSelect);
  if Pos('s', S)>0 then Include(Result, msShiftSelect);
  if Pos('v', S)>0 then Include(Result, msVisibleOnly);
  if Pos('i', S)>0 then Include(Result, msSiblingOnly);
end;

procedure AppInitHtmlTags;
begin
  if Assigned(AppHtmlTags) then exit;
  AppHtmlTags:= TStringList.Create;
  AppHtmlTags.UseLocale:= false;
  AppHtmlTags.Sorted:= true;
  AppHtmlTags.Add('a');
  AppHtmlTags.Add('abbr');
  AppHtmlTags.Add('acronym');
  AppHtmlTags.Add('address');
  AppHtmlTags.Add('applet');
  AppHtmlTags.Add('article');
  AppHtmlTags.Add('aside');
  AppHtmlTags.Add('audio');
  AppHtmlTags.Add('b');
  AppHtmlTags.Add('basefont');
  AppHtmlTags.Add('bdi');
  AppHtmlTags.Add('bdo');
  AppHtmlTags.Add('big');
  AppHtmlTags.Add('blockquote');
  AppHtmlTags.Add('body');
  AppHtmlTags.Add('button');
  AppHtmlTags.Add('canvas');
  AppHtmlTags.Add('caption');
  AppHtmlTags.Add('center');
  AppHtmlTags.Add('cite');
  AppHtmlTags.Add('code');
  AppHtmlTags.Add('colgroup');
  AppHtmlTags.Add('data');
  AppHtmlTags.Add('datalist');
  AppHtmlTags.Add('dd');
  AppHtmlTags.Add('del');
  AppHtmlTags.Add('details');
  AppHtmlTags.Add('dfn');
  AppHtmlTags.Add('dialog');
  AppHtmlTags.Add('dir');
  AppHtmlTags.Add('div');
  AppHtmlTags.Add('dl');
  AppHtmlTags.Add('dt');
  AppHtmlTags.Add('em');
  AppHtmlTags.Add('fieldset');
  AppHtmlTags.Add('figcaption');
  AppHtmlTags.Add('figure');
  AppHtmlTags.Add('font');
  AppHtmlTags.Add('footer');
  AppHtmlTags.Add('form');
  AppHtmlTags.Add('frame');
  AppHtmlTags.Add('frameset');
  AppHtmlTags.Add('h1 to h6');
  AppHtmlTags.Add('head');
  AppHtmlTags.Add('header');
  AppHtmlTags.Add('html');
  AppHtmlTags.Add('i');
  AppHtmlTags.Add('iframe');
  AppHtmlTags.Add('ins');
  AppHtmlTags.Add('kbd');
  AppHtmlTags.Add('label');
  AppHtmlTags.Add('legend');
  AppHtmlTags.Add('li');
  AppHtmlTags.Add('main');
  AppHtmlTags.Add('map');
  AppHtmlTags.Add('mark');
  AppHtmlTags.Add('meter');
  AppHtmlTags.Add('nav');
  AppHtmlTags.Add('noframes');
  AppHtmlTags.Add('noscript');
  AppHtmlTags.Add('object');
  AppHtmlTags.Add('ol');
  AppHtmlTags.Add('optgroup');
  AppHtmlTags.Add('option');
  AppHtmlTags.Add('output');
  AppHtmlTags.Add('p');
  AppHtmlTags.Add('picture');
  AppHtmlTags.Add('pre');
  AppHtmlTags.Add('progress');
  AppHtmlTags.Add('q');
  AppHtmlTags.Add('rp');
  AppHtmlTags.Add('rt');
  AppHtmlTags.Add('ruby');
  AppHtmlTags.Add('s');
  AppHtmlTags.Add('samp');
  AppHtmlTags.Add('script');
  AppHtmlTags.Add('section');
  AppHtmlTags.Add('select');
  AppHtmlTags.Add('small');
  AppHtmlTags.Add('span');
  AppHtmlTags.Add('strike');
  AppHtmlTags.Add('strong');
  AppHtmlTags.Add('style');
  AppHtmlTags.Add('sub');
  AppHtmlTags.Add('summary');
  AppHtmlTags.Add('sup');
  AppHtmlTags.Add('svg');
  AppHtmlTags.Add('table');
  AppHtmlTags.Add('tbody');
  AppHtmlTags.Add('td');
  AppHtmlTags.Add('template');
  AppHtmlTags.Add('textarea');
  AppHtmlTags.Add('tfoot');
  AppHtmlTags.Add('th');
  AppHtmlTags.Add('thead');
  AppHtmlTags.Add('time');
  AppHtmlTags.Add('title');
  AppHtmlTags.Add('tr');
  AppHtmlTags.Add('tt');
  AppHtmlTags.Add('u');
  AppHtmlTags.Add('ul');
  AppHtmlTags.Add('var');
  AppHtmlTags.Add('video');
end;


procedure AppInitProgressForm(out AForm: TForm; out AProgress: TATGauge;
  out AButtonCancel: TATButton; const AText: string);
const
  cIndent = 6;
  cBtnHeight = 20;
  cBtnWidth = 80;
var
  Pane, Pane2: TPanel;
begin
  AForm:= TForm.CreateNew(nil, 0);
  AForm.Width:= 600;
  AForm.Height:= 60;
  AForm.Caption:= 'CudaText';
  AForm.FormStyle:= fsStayOnTop;
  AForm.Position:= poScreenCenter;
  AForm.BorderStyle:= bsDialog;
  AForm.Color:= GetAppColor(TAppThemeColor.TabBg);

  Pane:= TPanel.Create(AForm);
  Pane.Align:= alClient;
  Pane.Parent:= AForm;
  Pane.BevelInner:= bvNone;
  Pane.BevelOuter:= bvNone;
  Pane.Font.Name:= UiOps.VarFontName;
  Pane.Font.Size:= UiOps.VarFontSize;
  Pane.Font.Color:= GetAppColor(TAppThemeColor.TabFont);
  Pane.Caption:= AText;

  Pane2:= TPanel.Create(AForm);
  Pane2.Align:= alBottom;
  Pane2.Height:= cBtnHeight+cIndent*2;
  Pane2.Parent:= AForm;
  Pane2.BevelInner:= bvNone;
  Pane2.BevelOuter:= bvNone;
  Pane2.Caption:= '';

  AProgress:= TATGauge.Create(AForm);
  AProgress.Align:= alClient;
  AProgress.Parent:= Pane2;
  AProgress.Kind:= gkHorizontalBar;
  AProgress.ShowText:= false;
  AProgress.BorderSpacing.Bottom:= cIndent;
  AProgress.BorderSpacing.Left:= cIndent;
  AProgress.BorderSpacing.Right:= cIndent;
  AProgress.Progress:= 0;

  AButtonCancel:= TATButton.Create(AForm);
  AButtonCancel.Align:= alRight;
  AButtonCancel.Parent:= Pane2;
  AButtonCancel.Width:= cBtnWidth;
  AButtonCancel.BorderSpacing.Bottom:= cIndent;
  AButtonCancel.BorderSpacing.Left:= cIndent;
  AButtonCancel.BorderSpacing.Right:= cIndent;
end;


procedure AppStringsDeduplicate(L: TStringList; CaseSens: boolean);
var
  i, j: integer;
  equal: boolean;
begin
  for i:= L.Count-1 downto 1{>0} do
    for j:= i-1 downto 0 do
    begin
      if CaseSens then
        equal:= L[i]=L[j]
      else
        equal:= CompareText(L[i], L[j])=0;
      if equal then
      begin
        L.Delete(i);
        Break;
      end;
    end;
end;


procedure AppFormPutToVisibleArea(F: TForm);
var
  R: TRect;
begin
  R:= Screen.DesktopRect;

  if F.Width>R.Width then
    F.Width:= R.Width-2;
  if F.Height>R.Height then
    F.Height:= R.Height-2;

  F.Left:= Max(R.Left, Min(R.Right-F.Width, F.Left));
  F.Top:= Max(R.Top, Min(R.Bottom-F.Height, F.Top));
end;

function AppStringsTrailingText(L: TStringList; AItemCount: integer): string;
var
  i: integer;
begin
  Result:= '';
  for i:= Max(0, L.Count-AItemCount) to L.Count-1 do
  begin
    Result+= L[i];
    if i<L.Count-1 then
      Result+= #10;
  end;
end;

function ConvertCssColorToTColor(const S: string): TColor;
var
  i: SizeInt;
  NLen: integer;
begin
  Result:= clNone;
  if Length(S)<4 then exit;

  i:= 1;
  case S[i] of
    '#':
      begin
        //find #rgb, #rrggbb
        if IsCharHexDigit(S[i+1]) then
        begin
          Result:= TATHtmlColorParserA.ParseTokenRGB(@S[i+1], NLen, clNone);
          Inc(NLen);
        end;
      end;
    'r':
      begin
        //find rgb(...), rgba(...)
        if (S[i+1]='g') and
          (S[i+2]='b') and
          ((i=1) or not IsCharWord(S[i-1], ATEditorOptions.DefaultNonWordChars)) //word boundary
        then
        begin
          Result:= TATHtmlColorParserA.ParseFunctionRGB(S, i, NLen);
          //bFoundBrackets:= true;
        end;
      end;
    'h':
      begin
        //find hsl(...), hsla(...)
        if (S[i+1]='s') and
          (S[i+2]='l') and
          ((i=1) or not IsCharWord(S[i-1], ATEditorOptions.DefaultNonWordChars)) //word boundary
        then
        begin
          Result:= TATHtmlColorParserA.ParseFunctionHSL(S, i, NLen);
          //bFoundBrackets:= true;
        end;
      end;
  end;
end;


{ TAppCodetreeSavedFold }

(*
procedure TAppCodetreeSavedFold.Save(Ed: TATSynEdit; ATree: TTreeView);
var
  Node: TTreeNode;
begin
  Cap:= '';
  Cap2:= '';
  if Ed.Carets.Count>0 then
  begin
    Node:= CodetreeFindItemForPosition(ATree, Ed.Carets[0].PosX, Ed.Carets[0].PosY);
    if Assigned(Node) then
    begin
      Cap:= Node.Text;
      if Assigned(Node.Parent) then
        Cap2:= Node.Parent.Text;
    end;
  end;
end;

procedure TAppCodetreeSavedFold.Restore(Ed: TATSynEdit; ATree: TTreeView);
var
  Node: TTreeNode;
begin
  if (Cap<>'') or (Cap2<>'') then
    if (Ed.Carets.Count>0) then
    begin
      Node:= CodetreeFindItemForPosition(ATree, Ed.Carets[0].PosX, Ed.Carets[0].PosY);
      if Assigned(Node) then
        if (Cap=Node.Text) or (Cap2=Node.Text) then
          Node.Expand(false);
    end;
end;
*)

function AppCountCommandlineFilenames(const Ar: array of string): integer;
var
  i: integer;
begin
  Result:= 0;
  for i:= 0 to High(Ar) do
    if not SBeginsWith(Ar[i], '-') then
      Inc(Result);
end;

function AppPointsDiffByDelta(const P1, P2: TPoint; Delta: integer): boolean;
begin
  Result:=
    (Abs(P1.X-P2.X)>=Delta) or
    (Abs(P1.Y-P2.Y)>=Delta);
end;


{$ifdef windows}
function IsWin32DarkModeViaRegistry: Boolean;
var
  Reg: TRegistry;
begin
  if WindowsVersion<wv10 then exit(False);

  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKey('\Software\Microsoft\Windows\CurrentVersion\Themes\Personalize', False) then
    begin
      Result := (Reg.ReadInteger('AppsUseLightTheme') = 0);
      Reg.CloseKey;
    end
    else
      Result := False;
  finally
    Reg.Free;
  end;
end;
{$endif}


procedure AppFormFixPosToDesktop(F: TForm);
var
  DesktopR: TRect;
  W, H: integer;
begin
  DesktopR:= Screen.DesktopRect;
  W:= F.Width;
  H:= F.Height;
  F.Left:= Max(DesktopR.Left, Min(F.Left, DesktopR.Right-W));
  F.Top:= Max(DesktopR.Top, Min(F.Top, DesktopR.Bottom-H));
end;

procedure AppRectFixToDesktop(var F: TRect; const DesktopR: TRect);
var
  W, H: integer;
begin
  W:= F.Width;
  H:= F.Height;

  F.Left:= Max(DesktopR.Left, Min(F.Left, DesktopR.Right-W));
  F.Top:= Max(DesktopR.Top, Min(F.Top, DesktopR.Bottom-H));

  F.Right:= F.Left+W;
  F.Bottom:= F.Top+H;
end;


function AppIsColorDark(C: TColor): boolean;
const
  cMargin = $60;
var
  r, g, b: byte;
begin
  RedGreenBlue(C, r, g, b);
  Result:= (r<=cMargin) and (g<=cMargin) and (b<=cMargin);
end;

function AppContrastColor(AColor: TColor): TColor;
var
  red, green, blue: integer;
  bLight: boolean;
begin
  red:= AColor and $FF;
  green:= AColor shr 8 and $FF;
  blue:= AColor shr 16 and $FF;
  // Use different scaling with red, green, and blue to account
  // for perceived intensity. Addresses issue #3624
  // See https://www.w3.org/TR/AERT/#color-contrast
  // Color brightness can determined by the following formula:
  // ((Red value X 299) + (Green value X 587) + (Blue value X 114)) / 1000
  // ((299+587+114) * 128) = 128000
  // ((299+587+114) * $80) = $1f400
  bLight:= red*299 + green*587 + blue*114 > $1f400;
  if bLight then
    Result:= $101010
  else
    Result:= $F0F0F0;
end;


const
  AppGroupsSizeMultiplier = 10000;
  //100 is too small, gives problem (rounding to 100) when saving 'minimized' 2nd group with window width>2500

procedure AppGroups_GetSizes(Gr: TATGroups; out APanelSize: TPoint; out APageSize: TAppGroupsPoints);
//
  function _FixOdd(N: integer): integer; inline;
  //this is to fix shifting of splitter pos, if position is saved to config / restored later
  begin
    if Odd(N) then
      Result:= N+1
    else
      Result:= N;
  end;
//
var
  i: integer;
begin
  if (Gr.Width<2) or (Gr.Height<2) then
  begin
    APanelSize.x:= AppGroupsSizeMultiplier;
    APanelSize.y:= AppGroupsSizeMultiplier;
    for i in TATGroupsNums do
    begin
      APageSize[i].x:= AppGroupsSizeMultiplier;
      APageSize[i].y:= AppGroupsSizeMultiplier;
    end;
    exit
  end;

  APanelSize.x:= _FixOdd(Gr.Panel1.Width * AppGroupsSizeMultiplier div Gr.Width);
  APanelSize.y:= _FixOdd(Gr.Panel1.Height * AppGroupsSizeMultiplier div Gr.Height);
  for i in TATGroupsNums do
  begin
    APageSize[i].x:= _FixOdd(Gr.Pages[i].Width * AppGroupsSizeMultiplier div Gr.Width);
    APageSize[i].y:= _FixOdd(Gr.Pages[i].Height * AppGroupsSizeMultiplier div Gr.Height);
  end;
end;

procedure AppGroups_SetSizes(Gr: TATGroups; const APanelSize: TPoint; const APageSize: TAppGroupsPoints);
const
  cMaxSize = 8000; //to avoid SigFPE on Linux sometimes, when setting Height~~100K
var
  i: integer;
begin
  Gr.Panel1.Width := Min(cMaxSize, APanelSize.x * Gr.Width div AppGroupsSizeMultiplier);
  Gr.Panel1.Height:= Min(cMaxSize, APanelSize.y * Gr.Height div AppGroupsSizeMultiplier);
  for i in TATGroupsNums do
  begin
    Gr.Pages[i].Width:= Min(cMaxSize, APageSize[i].x * Gr.Width div AppGroupsSizeMultiplier);
    Gr.Pages[i].Height:= Min(cMaxSize, APageSize[i].y * Gr.Height div AppGroupsSizeMultiplier);
  end;
end;


function EditorLinkIsEmail(S: string): boolean;
const
  MailPrefix = 'mailto:';
var
  N, K: integer;
begin
  Result:= false;
  if SBeginsWith(S, MailPrefix) then
    Delete(S, 1, Length(MailPrefix));

  if S='' then exit;
  if not IsCharWordA(S[1]) then exit;
  if not IsCharWordA(S[Length(S)]) then exit;
  N:= Pos('://', S);
  if N>0 then exit;

  N:= Pos('@', S);
  if (N<=1) or (N>=Length(S)-1) then exit;
  if not IsCharWordA(S[N-1]) then exit;
  if not IsCharWordA(S[N+1]) then exit;

  K:= Pos('.', S, N);
  if (K<=N+1) or (K>=Length(S)-1) then exit;
  if not IsCharWordA(S[K-1]) then exit;
  if not IsCharWordA(S[K+1]) then exit;
  Result:= true;
end;

procedure EditorOpenLink(const S: string);
const
  MailPrefix = 'mailto:';
begin
  if EditorLinkIsEmail(S) then
  begin
    if SBeginsWith(S, MailPrefix) then
      OpenURL(S)
    else
      OpenURL(MailPrefix+S);
  end
  else
  if SBeginsWith(S, 'www.') then
    OpenURL('http://'+S)
  else
  if SBeginsWith(S, 'ftp.') then
    OpenURL('ftp://'+S)
  else
    OpenURL(S);
end;


finalization

  if Assigned(AppHtmlTags) then
    FreeAndNil(AppHtmlTags);

end.

