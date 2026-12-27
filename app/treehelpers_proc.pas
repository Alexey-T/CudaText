(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit TreeHelpers_Proc;

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils,
  ATSynEdit,
  TreeHelpers_Base;

function TreeHelperInPascal(Ed: TATSynEdit; const ALexer: string;
  AData: TATTreeHelperRecords): boolean;

function IsLexerWithPascalTreeHelper(const ALexer: string): boolean; inline;

implementation

uses
  TreeHelper_Markdown,
  TreeHelper_MediaWiki,
  TreeHelper_Ini,
  TreeHelper_reST,
  TreeHelper_Textile,
  TreeHelper_WikidPad;

function IsLexerWithPascalTreeHelper(const ALexer: string): boolean;
begin
  Result:= TreeHelperInPascal(nil, ALexer, nil);
end;


function TreeHelperInPascal(Ed: TATSynEdit; const ALexer: string;
  AData: TATTreeHelperRecords): boolean;
{
call with Ed=nil and Data=nil allows to check:
is lexer supported by Pascal tree-helpers
}
begin
  Result:= false;
  if Assigned(AData) then
    AData.Clear;

  case ALexer of
    'Ini files ^',
    'Rainmeter':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperIni.GetHeaders(Ed, AData);
      end;
    'Markdown':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperMarkdown.GetHeaders(Ed, AData);
      end;
    'MediaWiki':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperMediawiki.GetHeaders(Ed, AData);
      end;
    'reStructuredText':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperRest.GetHeaders(Ed, AData);
      end;
    'WikidPad',
    'WikidPad ^':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperWikidpad.GetHeaders(Ed, AData);
      end;
    'Textile':
      begin
        Result:= true;
        if Assigned(Ed) then
          TTreeHelperTextile.GetHeaders(Ed, AData);
      end;
  end;
end;


end.

