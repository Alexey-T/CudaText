(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit proc_install_zip;

{$mode objfpc}{$H+}
{$ScopedEnums on}

interface

type
  TAppAddonType = (
    Unknown,
    Plugin,
    Lexer,
    LexerLite,
    Data,
    Package
    );

const
  cAppAddonTypeString: array[TAppAddonType] of string = (
    '',
    'cudatext-plugin',
    'lexer',
    'lexer-lite',
    'cudatext-data',
    'cudatext-package'
    );

function AppAddonKindFromString(const AId: string): TAppAddonType;

procedure DoInstallAddonFromZip(
  const AFilenameZip: string;
  out AStrReport: string;
  out AIsInstalled: boolean;
  out AAddonType: TAppAddonType;
  out ADirTarget: string;
  out ANeedRestart: boolean;
  const ASilent: boolean);

function CheckValue_ReqAPI(const S: string): boolean;
function CheckValue_OS(S: string): boolean;

implementation

uses
  SysUtils,
  LCLIntf, LCLProc, LCLType,
  InterfaceBase,
  Classes,
  Controls,
  StrUtils,
  IniFiles,
  FileUtil,
  Zipper,
  ATStringProc,
  ATStringProc_Separator,
  ATSynEdit_Keymap,
  ec_SyntAnal,
  proc_version,
  proc_str,
  proc_files,
  proc_globdata,
  proc_lexer_styles;

var
  msgStatusIncorrectInstallInfInZip: string = 'Incorrect install.inf in zip';
  msgStatusUnsupportedAddonType: string = 'Unsupported add-on type:';
  msgStatusPackageContains: string = 'This package contains:';
  msgStatusPackageName: string = 'name:';
  msgStatusPackageType: string = 'type:';
  msgStatusPackageDesc: string = 'description:';
  msgStatusPackageCommand: string = 'command:';
  msgStatusPackageEvents: string = 'events:';
  msgStatusPackageLexer: string = 'lexer:';
  msgStatusPackageLexerSettings: string = 'lexer settings:';
  msgStatusPackageAutoCompletion: string = 'static auto-completion:';
  msgStatusPackageData: string = 'data:';
  msgStatusPackageFormatter: string = 'formatter:';
  msgStatusPackageLinter: string = 'linter:';
  msgStatusPackageTreeHelper: string = 'tree-helper:';
  msgStatusPackagePackage: string = 'package:';
  msgStatusPackageMissedLexerMap: string = 'lexer misses themes support (.cuda-lexmap file)';
  msgStatusPluginHotkeyBusy: string = 'Note: hotkey [%s] is busy, skipped it';
  msgCannotFindInstallInfInZip: string = 'Cannot find install.inf in zip file';
  msgCannotFindSublexerInLibrary: string = 'Cannot find linked sublexer:';
  msgCannotFindLexerFile: string = 'Cannot find lexer:';
  msgCannotHandleZip: string = 'Cannot handle zip file:';
  msgCannotCreateDir: string = 'Cannot create folder:';
  msgCannotInstallOnOS: string = 'Cannot install add-on "%s", it requires another OS (%s)';
  msgCannotInstallReqPlugin: string = 'Cannot install "%s", it requires missing plugin(s): %s';
  msgCannotInstallReqLexer: string = 'Cannot install "%s", it requires missing lexer(s): %s';
  msgCannotInstallAddonApi: string = 'Cannot install add-on "%s", it needs newer application version (API %s)';
  msgConfirmHotkeyList: string = 'hotkeys (%d): %s';
  msgConfirmInstallIt: string = 'Do you want to install it?';
  msgConfirmOkNoHotkeys: string = 'OK without hotkeys';
  msgButtonOk: string = 'OK';
  msgButtonCancel: string = 'Cancel';


procedure DoLocString(var AStr: string; ini: TIniFile; const ASection, AKey: string);
begin
  AStr:= ini.ReadString(ASection, AKey, AStr);
end;

var
  _LastLocalizeFilename: string = '';

procedure LocalizeZipInstallerMessages;
var
  fn: string;
  ini: TIniFile;
begin
  fn:= AppFile_Language;
  if fn=_LastLocalizeFilename then exit;
  _LastLocalizeFilename:= fn;
  if not FileExists(fn) then exit;

  ini:= TIniFile.Create(fn);
  try
    DoLocString(msgStatusIncorrectInstallInfInZip, ini, 'si', 'IncorrectInstallInfInZip');
    DoLocString(msgStatusUnsupportedAddonType    , ini, 'si', 'UnsupportedAddonType');
    DoLocString(msgStatusPackageContains         , ini, 'si', 'PackageContains');
    DoLocString(msgStatusPackageName             , ini, 'si', 'PackageName');
    DoLocString(msgStatusPackageType             , ini, 'si', 'PackageType');
    DoLocString(msgStatusPackageDesc             , ini, 'si', 'PackageDesc');
    DoLocString(msgStatusPackageCommand          , ini, 'si', 'PackageCommand');
    DoLocString(msgStatusPackageEvents           , ini, 'si', 'PackageEvents');
    //DoLocString(msgStatusPackageLexer            , ini, 'si', 'PackageLexer');
    //DoLocString(msgStatusPackageLexerSettings    , ini, 'si', 'PackageLexerSett');
    //DoLocString(msgStatusPackageAutoCompletion   , ini, 'si', 'PackageAutocompl');
    //DoLocString(msgStatusPackageData             , ini, 'si', 'PackageData');
    //DoLocString(msgStatusPackageFormatter        , ini, 'si', 'PackageFmt');
    //DoLocString(msgStatusPackageLinter           , ini, 'si', 'PackageLint');
    //DoLocString(msgStatusPackageTreeHelper       , ini, 'si', 'PackageTrHlp');
    //DoLocString(msgStatusPackagePackage          , ini, 'si', 'PackagePkg');
    DoLocString(msgStatusPackageMissedLexerMap   , ini, 'si', 'PackageMissLexmap');
    DoLocString(msgStatusPluginHotkeyBusy        , ini, 'si', 'PluginHotkeyBusy');
    DoLocString(msgCannotFindInstallInfInZip     , ini, 'se', 'FindInstallInfInZip');
    DoLocString(msgCannotFindSublexerInLibrary   , ini, 'se', 'FindSublexerInLibrary');
    DoLocString(msgCannotFindLexerFile           , ini, 'se', 'FindLexerFile');
    DoLocString(msgCannotHandleZip               , ini, 'se', 'HandleZip');
    DoLocString(msgCannotCreateDir               , ini, 'se', 'CreateDir');
    DoLocString(msgCannotInstallOnOS             , ini, 'se', 'InstallOnOS');
    DoLocString(msgCannotInstallReqPlugin        , ini, 'se', 'InstallReqPlg');
    DoLocString(msgCannotInstallReqLexer         , ini, 'se', 'InstallReqLex');
    DoLocString(msgCannotInstallAddonApi         , ini, 'se', 'AddonApi');
    DoLocString(msgConfirmHotkeyList             , ini, 'sc', 'HotkeyList');
    DoLocString(msgConfirmInstallIt              , ini, 'sc', 'InstallIt');
    DoLocString(msgConfirmOkNoHotkeys            , ini, 'sc', 'OkWithoutKeys');
    DoLocString(msgButtonOk,     ini, 'ui', 'b_ok');
    DoLocString(msgButtonCancel, ini, 'ui', 'b_can');
  finally
    FreeAndNil(ini);
  end;
end;

function CheckValue_ReqPlugin(const AText: string): boolean;
var
  Sep: TATStringSeparator;
  SItem: string;
begin
  Result:= true;

  Sep.Init(AText);
  repeat
    if not Sep.GetItemStr(SItem) then Break;
    if not DirectoryExists(AppDir_Py+DirectorySeparator+SItem) then
      exit(false);
  until false;
end;


function CheckValue_ReqLexer(const AText: string): boolean;
var
  Sep: TATStringSeparator;
  SItem: string;
begin
  Result:= true;
  Sep.Init(AText);
  repeat
    if not Sep.GetItemStr(SItem) then Break;
    if AppManager.FindLexerByName(SItem)=nil then
      exit(false);
  until false;
end;


function CheckValue_ReqAPI(const S: string): boolean;
//text must have the format '1.0.300'
begin
  if S='' then
    Result:= true
  else
  if Length(S)<>7 then
    Result:= false
  else
  if (S[1]<>'1') or
    (S[2]<>'.') or
    (S[3]<>'0') or
    (S[4]<>'.') or
    not (S[5] in ['0'..'9']) or
    not (S[6] in ['0'..'9']) or
    not (S[7] in ['0'..'9']) then
    Result:= false
  else
  begin
    Result:= S<=cAppApiVersion;
  end;
end;


function CheckValue_OS(S: string): boolean;
var
  CpuString: string;
begin
  Result:= false;
  if S='' then exit(true);
  S:= ','+LowerCase(S)+',';

  CpuString:= LowerCase({$I %FPCTARGETCPU%});

  {$ifdef windows}
  if Pos(',win,', S)>0 then exit(true);
  if Pos(',win-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef linux}
  if Pos(',linux,', S)>0 then exit(true);
  if Pos(',linux-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef darwin}
  if Pos(',macos,', S)>0 then exit(true);
  if Pos(',macos-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef freebsd}
  if Pos(',freebsd,', S)>0 then exit(true);
  if Pos(',freebsd-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef openbsd}
  if Pos(',openbsd,', S)>0 then exit(true);
  if Pos(',openbsd-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef netbsd}
  if Pos(',netbsd,', S)>0 then exit(true);
  if Pos(',netbsd-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef dragonfly}
  if Pos(',dragonfly,', S)>0 then exit(true);
  if Pos(',dragonfly-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef solaris}
  if Pos(',solaris,', S)>0 then exit(true);
  if Pos(',solaris-'+CpuString+',', S)>0 then exit(true);
  {$endif}

  {$ifdef haiku}
  if Pos(',haiku,', S)>0 then exit(true);
  if Pos(',haiku-'+CpuString+',', S)>0 then exit(true);
  {$endif}
end;


function DoInstallData(
  const AFilenameInf: string;
  out AReport: string;
  out ADirTarget: string): boolean;
var
  ini: TIniFile;
  SSubDir, SDirFrom: string;
begin
  AReport:= '';
  ADirTarget:= '';

  ini:= TIniFile.Create(AFilenameInf);
  try
    SSubDir:= ini.ReadString('info', 'subdir', '');
  finally
    FreeAndNil(ini);
  end;

  DeleteFile(AFilenameInf);
  SDirFrom:= ExtractFileDir(AFilenameInf);
  ADirTarget:= AppDir_Data;
  if SSubDir<>'' then
    ADirTarget+= DirectorySeparator+SSubDir;
  Result:= AppCopyDir(SDirFrom, ADirTarget);

  if Result then
    AReport:= msgStatusPackageData+' '+ADirTarget;
end;

function DoInstallPackage(
  const AFilenameInf: string;
  out AReport: string;
  out ADirTarget: string): boolean;
var
  SDirFrom, S: string;
  List: TStringList;
  i: integer;
begin
  AReport:= '';
  DeleteFile(AFilenameInf);
  SDirFrom:= ExtractFileDir(AFilenameInf);
  ADirTarget:= ExtractFileDir(AppDir_Data);

  List:= TStringList.Create;
  try
    //report "data" folders
    FindAllDirectories(List, SDirFrom+DirectorySeparator+'data', false);
    for i:= 0 to List.Count-1 do
    begin
      S:= ExtractFileName(List[i]);
      AReport+= 'folder: data/'+S+#10;
    end;

    //delete plugins, if already installed in CudaText/py
    FindAllDirectories(List, SDirFrom+DirectorySeparator+'py', false);
    for i:= 0 to List.Count-1 do
    begin
      S:= ExtractFileName(List[i]);
      AReport+= 'folder: py/'+S+#10;
      S:= AppDir_Py+DirectorySeparator+S;
      if DirectoryExists(S) then
        DeleteDirectory(S, false);
    end;
  finally
    FreeAndNil(List);
  end;

  Result:= AppCopyDir(SDirFrom, ADirTarget);

  if Result then
    AReport+= msgStatusPackagePackage+' '+ADirTarget;
end;

function DoInstallLexerLite(
  const AFilenameInf: string;
  out AReport: string): boolean;
var
  ini: TIniFile;
  sections: TStringList;
  section, STitle, SLexer,
  DirFrom, DirSettings: string;
  fn_lexer, fn_json: string;
begin
  Result:= false;
  AReport:= '';
  DirFrom:= ExtractFileDir(AFilenameInf);
  DirSettings:= AppDir_SettingsDefault;

  ini:= TIniFile.Create(AFilenameInf);
  sections:= TStringList.Create;
  try
    STitle:= ini.ReadString('info', 'title', '');
    if STitle='' then exit;

    ini.ReadSections(sections);
    for section in sections do
    begin
      if not SMatchesBeginWithTrailingDigits(section, 'lexer') then Continue;

      SLexer:= ini.ReadString(section, 'file', '');
      if SLexer='' then Break;

      fn_lexer:= DirFrom+DirectorySeparator+SLexer+'.cuda-litelexer';
      fn_json:= DirFrom+DirectorySeparator+'lexer '+SLexer+'.json';

      if FileExists(fn_lexer) then
      begin
        Result:= CopyFile(fn_lexer, AppDir_LexersLite+DirectorySeparator+ExtractFileName(fn_lexer));
        if not Result then exit;
        AReport:= AReport+msgStatusPackageLexer+' '+SLexer+#10;
      end
      else
      begin
        MsgBox(msgCannotFindLexerFile+' '+fn_lexer, MB_OK or MB_ICONERROR);
        exit
      end;

      if FileExists(fn_json) then
      begin
        CopyFile(fn_json, DirSettings+DirectorySeparator+ExtractFileName(fn_json));
        AReport:= AReport+msgStatusPackageLexerSettings+' '+SLexer+#10;
      end;
    end;
  finally
    FreeAndNil(sections);
    FreeAndNil(ini);
  end;
end;

procedure DoInstallPlugin_GetHotkeys(ini: TIniFile; out AHotkeys: string; out AHotkeysCount: integer);
var
  sections: TStringList;
  sec, s_hotkey: string;
begin
  AHotkeys:= '';
  AHotkeysCount:= 0;

  sections:= TStringList.Create;
  try
    ini.ReadSections(sections);

    for sec in sections do
    begin
      if not SMatchesBeginWithTrailingDigits(sec, 'item') then Continue;
      s_hotkey:= ini.ReadString(sec, 'hotkey', '');
      if s_hotkey<>'' then
      begin
        Inc(AHotkeysCount);
        if AHotkeys<>'' then
          AHotkeys+= ', ';
        AHotkeys+= s_hotkey;
      end;
    end;
  finally
    FreeAndNil(sections);
  end;
end;

function DoInstallPlugin(
  const AFilenameInf: string;
  out AReport: string;
  out ADirTarget: string;
  out ANeedRestart: boolean;
  const AllowHotkeys: boolean): boolean;
var
  ini: TIniFile;
  sections: TStringList;
  ini_section, s_section,
  s_caption, s_module, s_method, s_events,
  s_lexers, s_hotkey, s_lexer_item, s_caption_nice: string;
  Sep: TATStringSeparator;
  Keymap: TATKeymap;
begin
  Result:= false;
  AReport:= '';
  ADirTarget:= '';

  ini:= TIniFile.Create(AFilenameInf);
  sections:= TStringList.Create;

  try
    s_module:= ini.ReadString('info', 'subdir', '');
    if s_module='' then exit;

    if SBeginsWith(s_module, 'cuda_fmt_') then
    begin
      s_caption:= ini.ReadString('info', 'title', '?');
      if not DirectoryExists(AppDir_Py+DirectorySeparator+'cuda_fmt') then
      begin
        MsgBox(Format('Add-on "%s" requires CudaFormatter (in folder "py/cuda_fmt"), which is not installed', [s_caption]), MB_OK or MB_ICONERROR);
        exit;
      end;
    end;

    if SBeginsWith(s_module, 'cuda_lint_') then
    begin
      s_caption:= ini.ReadString('info', 'title', '?');
      if not DirectoryExists(AppDir_Py+DirectorySeparator+'cuda_lint') then
      begin
        MsgBox(Format('Add-on "%s" requires CudaLint (in folder "py/cuda_lint"), which is not installed', [s_caption]), MB_OK or MB_ICONERROR);
        exit;
      end;
      AReport+= msgStatusPackageLinter+' '+s_caption+#10;
    end;

    ini.ReadSections(sections);

    ADirTarget:= AppDir_Py+DirectorySeparator+s_module;

    if not DirectoryExists(ADirTarget) then
      CreateDir(ADirTarget);
    if not DirectoryExists(ADirTarget) then
    begin
      MsgLogConsole('ERROR: Cannot create folder on plugin installing: '+ADirTarget);
      exit;
    end;

    if not AppCopyDir(ExtractFileDir(AFilenameInf), ADirTarget) then
    begin
      MsgLogConsole('ERROR: Cannot copy folder on plugin installing: '+ADirTarget);
      exit;
    end;

    for ini_section in sections do
    begin
      if SMatchesBeginWithTrailingDigits(ini_section, 'fmt') then
      begin
        s_caption:= ini.ReadString(ini_section, 'caption', '?');
        AReport+= msgStatusPackageFormatter+' '+s_caption+#10;
      end
      else
      if SMatchesBeginWithTrailingDigits(ini_section, 'treehelper') then
      begin
        s_caption:= ini.ReadString(ini_section, 'lexers', '?');
        AReport+= msgStatusPackageTreeHelper+' '+s_caption+#10;
      end
      else
      if SMatchesBeginWithTrailingDigits(ini_section, 'item') then
      begin
        s_section:= ini.ReadString(ini_section, 'section', '');
        s_caption:= ini.ReadString(ini_section, 'caption', '');
        s_method:= ini.ReadString(ini_section, 'method', '');
        s_events:= ini.ReadString(ini_section, 'events', '');
        s_lexers:= ini.ReadString(ini_section, 'lexers', '');
        if AllowHotkeys then
          s_hotkey:= ini.ReadString(ini_section, 'hotkey', '')
        else
          s_hotkey:= '';

        if s_section='commands' then
        begin
          if s_caption='' then Continue;
          if s_method='' then Continue;
          if SEndsWith(s_caption, '\-') then Continue;

          s_caption_nice:= s_caption;
          s_caption_nice:= StringReplace(s_caption_nice, '&', '', [rfReplaceAll]);
          s_caption_nice:= StringReplace(s_caption_nice, '\', ': ', [rfReplaceAll]);

          AReport+= msgStatusPackageCommand+' '+s_caption_nice + IfThen(s_hotkey<>'', '  ['+s_hotkey+']') + #10;

          if s_hotkey<>'' then
          begin
            if s_lexers='' then
            begin
              //save to keys.json
              Keymap:= AppKeymapMain;
              if Keymap.GetCommandFromHotkeyString(s_hotkey, '|')>=0 then
                AReport:= Format(msgStatusPluginHotkeyBusy, [s_hotkey])+#10+AReport
              else
                TKeymapHelper.SaveKey_ForPlugin(false, 'plugin: '+s_caption_nice, s_module, s_method, '', s_hotkey)
            end
            else
            begin
              //save to "keys nn.json" for all items in s_lexers
              Sep.Init(s_lexers);
              while Sep.GetItemStr(s_lexer_item) do
              begin
                Keymap:= TKeymapHelper.GetForLexer(s_lexer_item);
                if Keymap.GetCommandFromHotkeyString(s_hotkey, '|')>=0 then
                  AReport:= Format(msgStatusPluginHotkeyBusy, [s_hotkey])+#10+AReport
                else
                  TKeymapHelper.SaveKey_ForPlugin(false, 'plugin: '+s_caption_nice, s_module, s_method, s_lexer_item, s_hotkey);
              end;
            end;
          end;
        end;

        if s_section='events' then
        begin
          if s_events='' then Continue;
          ANeedRestart:= true;
          AReport+= msgStatusPackageEvents+' '+s_events+#10;
        end;
      end; //if SMatchesBeginWithTrailingDigits(ini_section, 'item')
    end;
  finally
    FreeAndNil(sections);
    FreeAndNil(ini);
  end;

  Result:= true;
end;

function DoInstallLexer(
  const AFilenameInf: string;
  out AReport: string): boolean;
var
  i_sub: integer;
  ini_section,
  s_lexer, fn_lexer, fn_acp, fn_lexmap, fn_lexmap_final, fn_json: string;
  an, an_sub: TecSyntAnalyzer;
  ini_file: TIniFile;
  sections: TStringList;
  DirLexers, DirSettings, DirAcp: string;
begin
  Result:= false;
  AReport:= '';
  DirLexers:= AppDir_Lexers;
  DirSettings:= AppDir_SettingsDefault;
  DirAcp:= AppDir_DataAutocomplete;

  ini_file:= TIniFile.Create(AFilenameInf);
  sections:= TStringList.Create;

  try
    ini_file.ReadSections(sections);
    for ini_section in sections do
    begin
      if not SMatchesBeginWithTrailingDigits(ini_section, 'lexer') then Continue;

      s_lexer:= ini_file.ReadString(ini_section, 'file', '');
      if s_lexer='' then Break;

      //copy lexer file
      fn_lexer:= ExtractFileDir(AFilenameInf)+DirectorySeparator+s_lexer+'.lcf';
      fn_lexmap:= ExtractFileDir(AFilenameInf)+DirectorySeparator+s_lexer+'.cuda-lexmap';
      fn_json:= ExtractFileDir(AFilenameInf)+DirectorySeparator+'lexer '+s_lexer+'.json';
      fn_acp:= ExtractFileDir(AFilenameInf)+DirectorySeparator+s_lexer+'.acp';

      if FileExists(fn_lexer) then
      begin
        Result:= CopyFile(fn_lexer, DirLexers+DirectorySeparator+ExtractFileName(fn_lexer));
        if not Result then exit;
        AReport:= AReport+msgStatusPackageLexer+' '+s_lexer+#10;
      end
      else
      begin
        MsgBox(msgCannotFindLexerFile+' '+fn_lexer, MB_OK or MB_ICONERROR);
        exit
      end;

      if FileExists(fn_lexmap) then
      begin
        fn_lexmap_final:= DirLexers+DirectorySeparator+ExtractFileName(fn_lexmap);
        CopyFile(fn_lexmap, fn_lexmap_final);
      end
      else
        AReport:= AReport+msgStatusPackageMissedLexerMap+#10;

      if FileExists(fn_json) then
      begin
        CopyFile(fn_json, DirSettings+DirectorySeparator+ExtractFileName(fn_json));
        AReport:= AReport+msgStatusPackageLexerSettings+' '+s_lexer+#10;
      end;

      if FileExists(fn_acp) then
      begin
        if DirAcp<>'' then
          CopyFile(fn_acp, DirAcp+DirectorySeparator+ExtractFileName(fn_acp));
        AReport:= AReport+msgStatusPackageAutoCompletion+' '+s_lexer+#10;
      end;

      //install from file
      an:= AppManager.FindLexerByName(s_lexer);
      if an=nil then
        an:= AppManager.AddLexer;
      an.LoadFromFile(fn_lexer);

      //also "restore lexer styles"
      if not UiOps.LexerThemes then
      begin
        Lexer_LoadStylesFromFile_JsonLexerOps(an, AppFile_LexerOps(an.LexerName), false);
      end;

      //set sublexer links
      for i_sub:= 0 to an.SubAnalyzers.Count-1 do
      begin
        s_lexer:= ini_file.ReadString(ini_section, 'link'+Inttostr(i_sub+1), '');
        if s_lexer='' then Continue;

        {
        //write [ref] section in cuda-lexmap
        ini_lexmap:= TIniFile.Create(fn_lexmap_final);
        try
          ini_lexmap.WriteString('ref', IntToStr(i_sub), s_lexer);
        finally
          FreeAndNil(ini_lexmap);
        end;
        }

        an_sub:= AppManager.FindLexerByName(s_lexer);
        if an_sub<>nil then
        begin
          an.SubAnalyzers.Items[i_sub].SyntAnalyzer:= an_sub;
          //MsgBox('Linked lexer "'+an.LexerName+'" to "'+s_lexer+'"', MB_OK or MB_ICONINFORMATION);
        end
        else
        begin
          AReport:= AReport+(msgCannotFindSublexerInLibrary+' '+s_lexer)+#10;
          Continue;
        end;
      end;
    end;
  finally
    FreeAndNil(sections);
    FreeAndNil(ini_file);
  end;
end;

function GetTempDirCounted: string;
var
  n: integer;
begin
  for n:= 0 to 100 do
  begin
    Result:= GetTempDir+DirectorySeparator+'cudatext_'+Format('%3.3d', [n]);
    if not DirectoryExists(Result) then break;
  end;
end;

function GetZipDirForInstallInf(unzip: TUnZipper): string;
var
  dir: string;
  i: integer;
begin
  Result:= '';
  //find .inf in root
  for i:= 0 to unzip.Entries.Count-1 do
    if unzip.Entries[i].ArchiveFileName = 'install.inf' then exit;

  //get name of 1st subdir
  with unzip.Entries[0] do
    if (Attributes and faDirectory)<>0 then
    begin
      dir:= ArchiveFileName;
      //find .inf in this subdir
      for i:= 0 to unzip.Entries.Count-1 do
        if unzip.Entries[i].ArchiveFileName = dir+'install.inf' then exit(dir);
    end;
end;

function AppAddonKindFromString(const AId: string): TAppAddonType;
var
  kind: TAppAddonType;
begin
  Result:= TAppAddonType.Unknown;
  for kind:= Succ(Low(TAppAddonType)) to High(TAppAddonType) do
    if cAppAddonTypeString[kind]=AId then
      exit(kind);
end;

procedure DoInstallAddonFromZip(
  const AFilenameZip: string;
  out AStrReport: string;
  out AIsInstalled: boolean;
  out AAddonType: TAppAddonType;
  out ADirTarget: string;
  out ANeedRestart: boolean;
  const ASilent: boolean);
var
  unzip: TUnZipper;
  list: TStringlist;
  ini: TIniFile;
  dir_temp, dir_zipped, fn_inf: string;
  s_title, s_type, s_subdir, s_desc, s_api, s_os: string;
  s_allhotkeys: string;
  s_msgbox: string;
  NumHotkeys: integer;
  bAllowHotkeys: boolean;
  Buttons: TDialogButtons;
begin
  AStrReport:= '';
  AIsInstalled:= false;
  AAddonType:= TAppAddonType.Unknown;
  ADirTarget:= '';
  ANeedRestart:= false;

  LocalizeZipInstallerMessages;

  dir_temp:= GetTempDirCounted;
  if not DirectoryExists(dir_temp) then
    CreateDir(dir_temp);
  if not DirectoryExists(dir_temp) then
  begin
    if not ASilent then
      MsgBox(msgCannotCreateDir+#10+dir_temp, MB_OK or MB_ICONERROR);
    exit
  end;

  try
    unzip:= TUnZipper.Create;
    try
      unzip.FileName:= AFilenameZip;
      unzip.OutputPath:= dir_temp;
      try
        unzip.Examine;
        if unzip.Entries.Count=0 then
          raise Exception.Create('Zip is empty');
      except
        if not ASilent then
          MsgBox(
            msgCannotHandleZip+#10+AFilenameZip,
            MB_OK or MB_ICONERROR);
        exit;
      end;

      dir_zipped:= GetZipDirForInstallInf(unzip);
      fn_inf:= dir_temp+DirectorySeparator+dir_zipped+'install.inf';
      if FileExists(fn_inf) then
        DeleteFile(fn_inf);

      list:= TStringList.create;
      try
        list.Add(dir_zipped+'install.inf');
        unzip.UnZipFiles(list);
      finally
        FreeAndNil(list);
      end;

      if not FileExists(fn_inf) then
      begin
        if not ASilent then
          MsgBox(
            msgCannotFindInstallInfInZip+#10+AFilenameZip,
            MB_OK or MB_ICONERROR);
        exit
      end;

      unzip.Files.Clear;
      unzip.UnZipAllFiles;
    finally
      FreeAndNil(unzip);
    end;

    ini:= TIniFile.Create(fn_inf);
    try
      s_title:= ini.ReadString('info', 'title', '');
      s_desc:= ini.ReadString('info', 'desc', '');
      s_type:= ini.ReadString('info', 'type', '');
      s_subdir:= ini.ReadString('info', 'subdir', '');
      s_api:= ini.ReadString('info', 'api', '');
      s_os:= ini.ReadString('info', 'os', '');

      s_allhotkeys:= '';
      NumHotkeys:= 0;
      if not ASilent then
        DoInstallPlugin_GetHotkeys(ini, s_allhotkeys, NumHotkeys);
    finally
      FreeAndNil(ini);
    end;

    if not CheckValue_OS(s_os) then
    begin
      if not ASilent then
        MsgBox(
          Format(msgCannotInstallOnOS, [s_title, s_os])+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit
    end;

    (*
    if not CheckValue_ReqPlugin(s_req) then
    begin
      if not ASilent then
        MsgBox(
          Format(msgCannotInstallReqPlugin, [s_title, s_req])+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit
    end;

    if not CheckValue_ReqLexer(s_req_lexer) then
    begin
      if not ASilent then
        MsgBox(
          Format(msgCannotInstallReqLexer, [s_title, s_req_lexer])+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit
    end;
    *)

    if (s_api<>'') and not CheckValue_ReqAPI(s_api) then
    begin
      if not ASilent then
        MsgBox(
          Format(msgCannotInstallAddonApi, [s_title, s_api])+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit;
    end;

    if (s_title='') or (s_type='') then
    begin
      if not ASilent then
        MsgBox(
          msgStatusIncorrectInstallInfInZip+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit
    end;

    AAddonType:= AppAddonKindFromString(s_type);
    if AAddonType=TAppAddonType.Unknown then
    begin
      if not ASilent then
        MsgBox(
          msgStatusUnsupportedAddonType+' '+s_type+#10+AFilenameZip,
          MB_OK or MB_ICONERROR);
      exit
    end;

    bAllowHotkeys:= false;
    if not ASilent then
    begin
      s_msgbox:=
        msgStatusPackageContains+#10#10+
        msgStatusPackageName+' '+s_title+#10+
        IfThen(s_desc<>'', msgStatusPackageDesc+' '+s_desc+#10)+
        msgStatusPackageType+' '+s_type+ IfThen(AAddonType=TAppAddonType.Data, ' / '+s_subdir)+
        IfThen(NumHotkeys>0, #10+Format(msgConfirmHotkeyList, [NumHotkeys, s_allhotkeys]))+
        #10#10+msgConfirmInstallIt;

      Buttons:= TDialogButtons.Create(TDialogButton);
      try
        with Buttons.Add do
        begin
          Caption:= msgButtonOk;
          ModalResult:= mrOk;
        end;
        if NumHotkeys>0 then
          with Buttons.Add do
          begin
            Caption:= msgConfirmOkNoHotkeys;
            ModalResult:= mrNo;
          end;
        with Buttons.Add do
        begin
          Caption:= msgButtonCancel;
          ModalResult:= mrCancel;
        end;
        Buttons.DefaultButton:= Buttons.Items[0];

        case AskUser('CudaText', s_msgbox, idDialogConfirm, Buttons, 0) of
          mrOk:
            bAllowHotkeys:= true;
          mrNo:
            bAllowHotkeys:= false;
          mrCancel:
            exit;
        end;
      finally
        FreeAndNil(Buttons);
      end;
    end;

    AStrReport:= '';
    AIsInstalled:= true;

    case AAddonType of
      TAppAddonType.Lexer:
        begin
          AIsInstalled:= DoInstallLexer(fn_inf, AStrReport);
          ADirTarget:= AppDir_Lexers;
        end;
      TAppAddonType.LexerLite:
        begin
          AIsInstalled:= DoInstallLexerLite(fn_inf, AStrReport);
          ADirTarget:= AppDir_LexersLite;
        end;
      TAppAddonType.Plugin:
        begin
          AIsInstalled:= DoInstallPlugin(fn_inf, AStrReport, ADirTarget, ANeedRestart, bAllowHotkeys)
        end;
      TAppAddonType.Data:
        begin
          AIsInstalled:= DoInstallData(fn_inf, AStrReport, ADirTarget)
        end;
      TAppAddonType.Package:
        begin
          AIsInstalled:= DoInstallPackage(fn_inf, AStrReport, ADirTarget);
        end;
    end;

  finally
    //cleanup
    DeleteDirectory(dir_temp, false);
  end;
end;


end.

