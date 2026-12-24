(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit form_addon_report;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FileUtil, Forms, Controls, Graphics, Dialogs, ButtonPanel,
  ExtCtrls, StdCtrls,
  ATStringProc_Separator,
  proc_globdata,
  proc_msg;

type
  { TfmAddonReport }

  TfmAddonReport = class(TForm)
    ButtonPanel1: TButtonPanel;
    ListBox1: TListBox;
    PanelInfo: TPanel;
    procedure FormCreate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
  private
    procedure Localize;
    procedure UpdateScrollWidth;
  public
    OriginalStringList: TStringList;
  end;

procedure DoDialogAddonInstalledReport(const SItems: string; AShowNeedRestart: boolean);

implementation

uses
  Math,
  IniFiles,
  LCLType,
  Clipbrd;

var
  MsgCopiedToClipboard: string = 'Copied log line(s) to clipboard';

{$R *.lfm}

procedure DoDialogAddonInstalledReport(const SItems: string; AShowNeedRestart: boolean);
var
  F: TfmAddonReport;
  Sep: TATStringSeparator;
  S: string;
begin
  F:= TfmAddonReport.Create(nil);
  try
    Sep.Init(SItems, #10);
    repeat
      if not Sep.GetItemStr(S) then Break;
      F.ListBox1.Items.Add(S);
    until false;

    F.PanelInfo.Visible:= AShowNeedRestart;
    F.ShowModal;
  finally
    FreeAndNil(F);
  end;
end;

{ TfmAddonReport }

procedure TfmAddonReport.Localize;
const
  section = 'd_about';
var
  ini: TIniFile;
  fn: string;
begin
  fn:= AppFile_Language;
  if not FileExists(fn) then exit;
  ini:= TIniFile.Create(fn);
  try
    Caption:= ini.ReadString(section, 'log_cap', Caption);
    with PanelInfo do Caption:= ini.ReadString(section, 'log_rest', Caption);
    ButtonPanel1.OKButton.Caption:= msgButtonOk;
    MsgCopiedToClipboard:= ini.ReadString(section, 'log_copd', MsgCopiedToClipboard);
  finally
    FreeAndNil(ini);
  end;
end;

procedure TfmAddonReport.FormShow(Sender: TObject);
begin
  UpdateFormOnTop(Self);
  UpdateScrollWidth;
  ButtonPanel1.OKButton.SetFocus;
end;

procedure TfmAddonReport.FormCreate(Sender: TObject);
begin
  Localize;
end;

procedure TfmAddonReport.UpdateScrollWidth;
var
  N, i: integer;
begin
  N:= 50;
  for i:= 0 to ListBox1.Items.Count-1 do
    N:= Max(N, ListBox1.Canvas.TextWidth(ListBox1.Items[i]));
  ListBox1.ScrollWidth:= N + 2{padding};
end;

procedure TfmAddonReport.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  N: integer;
begin
  if (Key=VK_ESCAPE) and (Shift=[]) then
  begin
    ModalResult:= mrOk;
    Key:= 0;
    exit;
  end;

  if (Key=Ord('C')) and (Shift=[ssCtrl]) then
  begin
    Clipboard.AsText:= ListBox1.Items.Text;
    MsgBox(MsgCopiedToClipboard, MB_OK or MB_ICONINFORMATION);
    Key:= 0;
    exit;
  end;

  if (Key=VK_DELETE) and (Shift=[]) then
    if Assigned(OriginalStringList) then
    begin
      N:= ListBox1.ItemIndex;
      if (N>=0) and (N<ListBox1.Items.Count) and (N<OriginalStringList.Count) then
      begin
        OriginalStringList.Delete(N);
        ListBox1.Items.Delete(N);
        if (N>0) and (N>=ListBox1.Items.Count) then
          Dec(N);
        if (N>=0) and (N<ListBox1.Items.Count) then
          ListBox1.ItemIndex:= N;
      end;
      Key:= 0;
      exit;
    end;

  if (Key=VK_UP) and (Shift=[]) then
  begin
    if ListBox1.ItemIndex>0 then
      ListBox1.ItemIndex:= ListBox1.ItemIndex-1;
    Key:= 0;
    exit;
  end;

  if (Key=VK_DOWN) and (Shift=[]) then
  begin
    if (ListBox1.ItemIndex>=0) and (ListBox1.ItemIndex<ListBox1.Items.Count-1) then
      ListBox1.ItemIndex:= ListBox1.ItemIndex+1;
    Key:= 0;
    exit;
  end;
end;

end.

