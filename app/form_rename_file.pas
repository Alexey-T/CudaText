(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit form_rename_file;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ButtonPanel, StdCtrls,
  StrUtils, IniFiles,
  proc_globdata,
  proc_customdialog,
  proc_msg;

type
  TAppRenameCheckAllowed = function(const AFileName: string): boolean of object;

type
  { TfmRenameFile }

  TfmRenameFile = class(TForm)
    ButtonPanel1: TButtonPanel;
    EditExt: TEdit;
    EditName: TEdit;
    LabelPrompt: TLabel;
    procedure EditNameChange(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormShow(Sender: TObject);
  private
    OldPath: string;
    procedure Localize;
  public
    OldFileName: string;
    OnCheckAllowed: TAppRenameCheckAllowed;
    function NewFileName: string;
  end;

function DoDialogRenameFile(const AOldFileName: string; out ANewFileName: string;
  ACheckAllowedName: TAppRenameCheckAllowed): boolean;

implementation

uses
  LCLType;

{$R *.lfm}

function DoDialogRenameFile(const AOldFileName: string; out ANewFileName: string;
  ACheckAllowedName: TAppRenameCheckAllowed): boolean;
var
  Dlg: TfmRenameFile;
begin
  Result:= false;
  ANewFileName:= '';

  Dlg:= TfmRenameFile.Create(nil);
  try
    Dlg.OldFileName:= AOldFileName;
    Dlg.OnCheckAllowed:= ACheckAllowedName;
    if Dlg.ShowModal=mrOk then
    begin
      ANewFileName:= Dlg.NewFileName;
      Result:= true;
    end;
  finally
    FreeAndNil(Dlg);
  end;
end;

{ TfmRenameFile }

procedure TfmRenameFile.FormShow(Sender: TObject);
begin
  DoForm_ScaleAuto(Self, true);
  UpdateFormOnTop(Self);

  Localize;

  EditName.Text:= ChangeFileExt(ExtractFileName(OldFileName), '');
  EditExt.Text:= Copy(ExtractFileExt(OldFileName), 2, MaxInt);

  OldPath:= ExtractFilePath(OldFileName);

  if Assigned(EditName.OnChange) then
    EditName.OnChange(nil);
end;

procedure TfmRenameFile.Localize;
var
  ini: TIniFile;
  fn: string;
begin
  fn:= AppFile_Language;
  if not FileExists(fn) then exit;
  ini:= TIniFile.Create(fn);
  try
    Caption:= StringReplace(msgFileRename, '...', '', []);
    LabelPrompt.Caption:= ini.ReadString('d_about', 'ren_to', Caption);
    with ButtonPanel1.OKButton do Caption:= msgButtonOk;
    with ButtonPanel1.CancelButton do Caption:= msgButtonCancel;
  finally
    FreeAndNil(ini);
  end;
end;


function TfmRenameFile.NewFileName: string;
begin
  Result:=
    OldPath+
    EditName.Text+
    IfThen(EditExt.Text<>'', '.'+EditExt.Text);
end;

procedure TfmRenameFile.EditNameChange(Sender: TObject);
begin
  ButtonPanel1.OKButton.Enabled:=
    (EditName.Text<>'') and
    (PosSet(['/', '\', '*', ':'], EditName.Text+'.'+EditExt.Text)=0) and
    not SameFileName(NewFileName, OldFileName) and
    not FileExists(NewFileName) and
    OnCheckAllowed(NewFileName);
end;

procedure TfmRenameFile.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if ModalResult=mrOk then
  begin
    if not RenameFile(OldFileName, NewFileName) then
    begin
      MsgBox(msgCannotRenameFileTo+#10+NewFileName, MB_OK or MB_ICONERROR);
      CanClose:= false;
    end;
  end;
end;

end.

