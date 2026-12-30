{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2025 by Michael Van Canneyt

    Markdown inline text handler.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{
  Some ideas for the inline text parsing were gleaned from the parser at
  https://github.com/grahamegrieve/delphi-markdown
}

unit Markdown.InlineText;

{$mode ObjFPC}{$H+}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, System.Contnrs,
{$ELSE}
  Classes, SysUtils, Contnrs,
{$ENDIF}
  Markdown.Scanner,
  Markdown.Elements,
  Markdown.Utils;

Type
  // Replacement for the emoji shortcode aName. aMarkup is True when aReplacement is markup, emitted without escaping.
  TEmojiResolver = function(const aName : TMarkdownString; out aReplacement : TMarkdownString; out aMarkup : Boolean) : Boolean;

  TMarkdownDelimiterMode = (dmOpen,dmClose);
  TMarkdownDelimiterModes = Set of TMarkdownDelimiterMode;

  { TMarkdownDelimiter }

  TMarkdownDelimiter = class
  private
    FModes: TMarkdownDelimiterModes;
    FDelimiter: TMarkdownString;
    FActive: boolean;
    FNode: TMarkdownTextNode;
    FSourcePos: Integer;
  public
    constructor Create(aNode: TMarkdownTextNode; const aDelimiter: TMarkdownString; aModes: TMarkdownDelimiterModes);
    // Scanner position just after the delimiter
    property SourcePos : Integer read FSourcePos write FSourcePos;
    procedure RemoveLast(aCount : integer);
    function CanClose(aDelim: TMarkdownDelimiter) : boolean;
    function Opens : Boolean;
    function Closes : Boolean;
    function OpensCloses : Boolean;
    property Node : TMarkdownTextNode read FNode;
    property Delimiter : TMarkdownString read FDelimiter write FDelimiter;
    property Active : Boolean read FActive write FActive;
    property Modes : TMarkdownDelimiterModes read FModes write FModes;
    function IsEmph : Boolean;
  end;
  TMarkdownDelimiterList = class (specialize TGFPObjectList<TMarkdownDelimiter>);

  { TInlineTextProcessor }

  TInlineTextProcessor = class
  Private
    FComments: Boolean;
    FDirectives: Boolean;
    FFootnotes: Boolean;
    FWikiLinks: Boolean;
    FLinkReferences: TMarkdownDocument;
    FGFMExtensions : Boolean;
    FScanner : TMarkdownTextScanner;
    FNodes: TMarkdownTextNodeList;
    FWhiteSpaceMode: TWhitespaceMode;
    FEntities : TFPStringHashTable;
    FStack : TMarkdownDelimiterList;
  protected
    // Reading
    function ReadInlineBracketedLink(aBuilder: TMarkdownStringBuilder): Boolean;
    function ReadInlineNormalLink(aBuilder: TMarkdownStringBuilder): Boolean;
    function ReadLinkTitle(aBuilder: TMarkdownStringBuilder): Boolean;
    // Read (destination "title") at the scanner position
    function ReadInlineDestination(aBuilder: TMarkdownStringBuilder; out aURL, aTitle: TMarkdownString): Boolean;
    // Read the [label] or [] after a link text, or use aLinkText as shortcut label, and look it up
    function ReadReferenceLink(const aLinkText: TMarkdownString; out aURL, aTitle: TMarkdownString): Boolean;
    // Turn the delimiter node into a link or image
    procedure ApplyLink(aDelim: TMarkdownDelimiter; const aURL, aTitle: TMarkdownString);
    function PeekEmailAddress(out len: integer): boolean; virtual;
    procedure AddTextTillNext(const aTerminal: TMarkdownString); virtual;
    // Remove the delimiter from the stack, restoring the unused part of its run as literal text
    procedure DiscardDelimiter(aIndex: Integer); virtual;
    // Handle various constructs
    procedure HandleEmphasis(aTerminator: TMarkdownDelimiter); virtual;
    function  HandleInlineLink(aDelim: TMarkdownDelimiter): boolean; virtual;
    procedure HandleBackTick; virtual;
    procedure HandleDelimiter(aAllowMulti: boolean); virtual;
    procedure HandleEntity; virtual;
    function  HandleEntityInner: TMarkdownString; virtual;
    procedure HandleTilde; virtual;
    procedure HandleTextEscape; virtual;
    // Handle the text at the scanner position. A run of letters, digits and non-ASCII bytes is handled in one call.
    procedure HandleTextCore; virtual;
    procedure HandleAutoLink; virtual;
    // <!-- ... --> at the scanner position. Returns False when there is no closing -->.
    function HandleComment: Boolean; virtual;
    // [^label] at the scanner position. Returns False when it is not a footnote reference.
    function HandleFootnoteRef: Boolean; virtual;
    // :name[label]{attributes} at the scanner position. Returns False when it is not an inline directive.
    function HandleDirective: Boolean; virtual;
    // :name: at the scanner position. Returns False when EmojiResolver has no replacement for name.
    function HandleEmoji: Boolean; virtual;
    // [[target#fragment|label]] at the scanner position. Returns False when it is not a wiki link.
    function HandleWikiLink: Boolean; virtual;
    // Process aText, which starts at aPos, into the children of aNode.
    procedure ProcessNested(aNode: TMarkdownTextNode; const aText: TMarkdownString; aPos: TPosition); virtual;
    procedure HandleCloseDelimiter(); virtual;
    procedure HandleGFMExtensions; virtual;
    // True when a GFM autolink may start at aPos: a www. link after the start, whitespace, '*', '_', '~' or '(';
    // a protocol link after anything but an ASCII letter.
    function GFMAutolinkMayStart(aPos : Integer; aWWW : Boolean) : Boolean;
    // Length of the run of letters, digits and non-ASCII bytes at the scanner position, up to a GFM autolink or email start.
    function PlainRunLength : Integer;
    procedure HandleGFMLinkEmail(aLength: integer); virtual;
    procedure HandleGFMLinkURL(aStartChars : integer; const aProtocol : TMarkdownString = ''); virtual;
    // True when an active [ or ![ delimiter is open, so the text may be link text
    function HasOpenBracket : Boolean;
  public
    class var
      // Resolves :name: emoji shortcodes. Nil until an add-on such as Markdown.Emoji installs one; shortcodes stay text while it is Nil.
      EmojiResolver : TEmojiResolver;
      // Characters allowed in an emoji shortcode name.
      EmojiNameChars : TSysCharSet;
    constructor Create(aLexer : TMarkdownTextScanner; aNodes: TMarkdownTextNodeList; aEntities : TFPStringHashTable; awsMode : TWhitespaceMode);
    destructor Destroy; override;
    function Process(aCloseLast : boolean = false): TMarkdownTextNodeList;
    procedure DumpNodes;
    property Scanner : TMarkdownTextScanner read FScanner;
    property Nodes : TMarkdownTextNodeList Read FNodes;
    property WhitespaceMode : TWhitespaceMode read FWhiteSpaceMode;
    Property GFMExtensions : Boolean Read FGFMExtensions Write FGFMExtensions;
    // Recognize inline HTML comments
    Property Comments : Boolean Read FComments Write FComments;
    // Recognize [^label] footnote references
    Property Footnotes : Boolean Read FFootnotes Write FFootnotes;
    // Recognize :name[label]{attributes} inline directives
    Property Directives : Boolean Read FDirectives Write FDirectives;
    // Recognize [[target#fragment|label]] wiki links
    Property WikiLinks : Boolean Read FWikiLinks Write FWikiLinks;
    // Document with the link reference definitions. Nil disables reference links.
    Property LinkReferences : TMarkdownDocument Read FLinkReferences Write FLinkReferences;
  end;
  TInlineTextProcessorClass = class of TInlineTextProcessor;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.StrUtils, System.Math;
{$ELSE}
uses StrUtils, Math;
{$ENDIF}

const
  dmOpenClose = [dmOpen,dmClose];

{ TMarkdownDelimiter }

constructor TMarkdownDelimiter.Create(aNode: TMarkdownTextNode; const aDelimiter : TMarkdownString; aModes: TMarkdownDelimiterModes);
begin
  inherited create;
  FNode:=aNode;
  FModes:=aModes;
  FDelimiter:=aDelimiter;
  FActive:=true;
end;

procedure TInlineTextProcessor.DumpNodes;

var
  I : Integer;

begin
  Writeln('Current Nodes (',FNodes.Count,'):');
  for I:=0 to FNodes.Count-1 do
    With FNodes[i] do
      Writeln('Node ',I,'[',Kind,']: ',NodeText);
  Writeln;
end;


procedure TMarkdownDelimiter.RemoveLast(aCount: integer);
begin
  SetLength(FDelimiter,Length(FDelimiter)-aCount);
end;

function TMarkdownDelimiter.CanClose(aDelim: TMarkdownDelimiter): boolean;
begin
  Result:=(Delimiter[1]=aDelim.Delimiter[1]) and aDelim.Opens;
end;

function TMarkdownDelimiter.Closes: Boolean;
begin
  Result:=dmClose in FModes;
end;

function TMarkdownDelimiter.OpensCloses: Boolean;
begin
  Result:=(FModes=dmOpenClose);
end;

function TMarkdownDelimiter.IsEmph: Boolean;

begin
  Result:=(Delimiter<>'[') and (Delimiter<>'![');
end;


function TMarkdownDelimiter.Opens: Boolean;

begin
  Result:=dmOpen in FModes;
end;

{ TInlineTextProcessor }

constructor TInlineTextProcessor.Create(aLexer: TMarkdownTextScanner; aNodes: TMarkdownTextNodeList; aEntities: TFPStringHashTable; awsMode: TWhitespaceMode);

begin
  FScanner:=aLexer;
  FNodes:=aNodes;
  FWhiteSpaceMode:=awsMode;
  FEntities:=aEntities;
  FStack:=TMarkdownDelimiterList.Create;
end;

destructor TInlineTextProcessor.Destroy;
begin
  FreeAndNil(FStack);
  inherited destroy;
end;

procedure TInlineTextProcessor.HandleTextEscape;

var
  C : TMarkdownChar;

begin
  Scanner.Bookmark;
  Scanner.NextChar();
  C:=Scanner.Peek;
  if MustEscape(C) then
    Nodes.addText(Scanner.location,Scanner.NextChar())
  else if C=#10 then
    Nodes.addTextNode(Scanner.location,nkLineBreak,'')
  else
    begin
    Scanner.GotoBookmark;
    Nodes.addText(Scanner.location,Scanner.NextChar());
    end;
end;


procedure TInlineTextProcessor.HandleAutoLink;

var
  lText : TMarkdownString;
  lNode : TMarkdownTextNode;
  lAdd : boolean;
  lNodeKind : TTextNodeKind;
  lURL : TMarkdownString;

begin
  Scanner.BookMark;
  Scanner.NextChar();
  lText:=Scanner.PeekUntil(['>']);
  lAdd:=false;
  if (WhiteSpaceMode<>wsLeave) then
    begin
    lAdd:=isAbsoluteURI(lText);
    if lAdd then
      begin
      lNodeKind:=nkURI;
      lURL:=urlEscape(lText);
      end
    else
      begin
      lAdd:=IsEmailLike(lText);
      if lAdd then
        begin
        lNodeKind:=nkEmail;
        lURL:='mailto:'+urlEscape(lText);
        end
      end;
    if lAdd then
      begin
      lNode:=Nodes.addTextNode(Scanner.location,lNodeKind,lText);
      lNode.attrs.Add('href',lURL);
      Scanner.NextChars(Length(lText));
      Scanner.NextChar();
      end;
    end;
  if lAdd then
    Exit;
  Scanner.GotoBookmark;
  Nodes.addText(Scanner.location,'<');
  Scanner.NextChar();
end;

procedure TInlineTextProcessor.HandleEntity;
begin
  if WhiteSpaceMode<>wsLeave then
    Nodes.addText(Scanner.location,HandleEntityInner())
  else
    begin
    Nodes.addText(Scanner.location,'&');
    Scanner.NextChar();
    end
end;

function TInlineTextProcessor.HandleEntityInner: TMarkdownString;

var
  lEntity : TMarkdownString;
  I,lLen : integer;

begin
  Scanner.NextChar();
  lEntity:=Scanner.PeekUntil([';']);
  lLen:=Length(lEntity);
  Result:=FEntities.Items[lEntity];
  if Result<>'' then
    begin
    Scanner.NextChars(lLen+1);
    Exit;
    end;
  Result:='&';
  // If not a unicode char, just return the &
  if (lLen<1) or (lLen>9) or (lEntity[1]<>'#') then
    exit;
  // Unicode char.
  System.Delete(lEntity,1,1);
  if TryMarkdownToInt(lEntity,I) then
    begin
    Scanner.NextChars(lLen+1);
    Result:=CodePointToUTF8(I);
    end;
end;

procedure TInlineTextProcessor.HandleBackTick;
var
  lBackTick : TMarkdownString;
  lLen : integer;

begin
  lBackTick:=Scanner.PeekRun(false);
  lLen:=length(lBackTick);
  if not Scanner.FindMatchingOccurrence(lBackTick) then
    begin
    Nodes.addText(Scanner.location,Scanner.NextChars(lLen));
    Exit;
    end;
  Nodes.addTextNode(Scanner.location,nkCode,'',false);
  AddTextTillNext(lBackTick);
end;

procedure TInlineTextProcessor.HandleTilde;
var
  lTilde : TMarkdownString;
  lLen : Integer;
  ldelete : boolean;
  lNode : TMarkdownTextNode;

begin
  lTilde:=Scanner.PeekRun(false);
  lLen:=Length(lTilde);
  lDelete:=FGFMExtensions and (lLen=2) and Scanner.FindMatchingOccurrence(lTilde,#10);
  if not lDelete then
    begin
    Nodes.addText(Scanner.location,Scanner.NextChars(lLen));
    Exit;
    end;
  lNode:=Nodes.addTextNode(Scanner.location,nkText,'',False);
  lNode.AddStyle(nsDelete);
  AddTextTillNext(lTilde);
end;

procedure TInlineTextProcessor.AddTextTillNext(const aTerminal : TMarkdownString);
var
  lWhitespace,lFirstWhitespace : boolean;
  C : TMarkdownChar;
  lLen : integer;
begin
  lLen:=Length(aTerminal);
  Scanner.NextChars(lLen);
  lWhitespace:=false;
  lFirstWhitespace:=true;
  while not Scanner.PeekRunEquals(True,aTerminal) do
    begin
    C:=Scanner.Peek;
    if isWhitespaceChar(C) then
      begin
      lWhitespace:=true;
      Scanner.NextChar;
      end
    else
      begin
      if lWhitespace and not lFirstWhitespace then
        Nodes.addText(Scanner.location,' ');
      lFirstWhitespace:=false;
      lWhitespace:=false;
      Nodes.addText(Scanner.location,Scanner.NextChar);
      end;
    end;
  Scanner.NextChars(lLen);
  Nodes.lastNode.Active:=False;
end;

procedure TInlineTextProcessor.HandleDelimiter(aAllowMulti : boolean);

  function IsWhitespace(aChar : TMarkdownChar) : boolean;
  // Handle end of line in addition to normal whitespace
  const
    EOL = [#0,#10];
  begin
    Result:=CharInSet(aChar,EOL) or Markdown.Utils.IsWhiteSpace(aChar);
  end;

  function isPunctuation(aChar : TMarkdownChar) : boolean;
  // Handle special chars in addition to Unicode punctuation
  const
    SpecialPunctuation = ['!','"','#','$','%','&','''','(',')','*','+',',','-','.','/',':',';','<','=','>','?','@','[','\',']','^','_','`','{','|','}','~'];
  begin
    Result:=CharInSet(aChar,SpecialPunctuation) or isUnicodePunctuation(aChar);
  end;

  function isLeftFlanking(aPrevious,aNext : TMarkdownChar) : boolean;

  begin
   // (1) not followed by Unicode whitespace.
    Result:=not isWhiteSpace(aNext);
    if not Result then
      Exit;
    // (2a) not followed by a punctuation character.
    // or
    // (2b) preceded by Unicode whitespace or a punctuation character.
    Result:=(not isPunctuation(aNext)) // 2a
             or isWhiteSpace(aPrevious)   // 2b
             or isPunctuation(aPrevious); // 2b
  end;

  function isRightFlanking(aPrevious,aNext : TMarkdownChar) : boolean;

  begin
    // (1) not preceded by Unicode whitespace.
    Result:=Not isWhiteSpace(aPrevious);
    if not Result then
      exit;
    // (2a) not preceded by a Unicode punctuation character.
    // or
    // (2b) preceded by a Unicode punctuation character and followed by Unicode whitespace or a Unicode punctuation character.
    Result:=(not isPunctuation(aPrevious)) // 2a
            or isWhiteSpace(aNext) or isPunctuation(aNext); // 2b. No need to check unicode punctuation, it's true at this point
  end;

var
  cPrevious,cNext : TMarkdownChar;
  lDelim : TMarkdownString;
  lLeft,lRight : boolean;
  lPos : TPosition;
  lModes : TMarkdownDelimiterModes;
  lNode : TMarkdownTextNode;

begin
  if aAllowMulti then
    lDelim:=Scanner.PeekRun(false)
  else
    lDelim:=Scanner.PeekLen(1+Ord(Scanner.Peek='!'));
  cPrevious:=Scanner.PeekPrevious;
  lPos:=Scanner.location;
  // have pos, skip delimiter
  Scanner.NextChars(Length(lDelim));
  cNext:=Scanner.Peek;
  lLeft:=isLeftFlanking(cPrevious,cNext);
  lRight:=isRightFLanking(cPrevious,cNext);
  if lLeft then
    begin
    if lRight then
      lModes:=[dmOpen,dmClose]
    else
      lModes:=[dmOpen]
    end
  else if lRight then
    lModes:=[dmClose]
  else
    lModes:=[];
  lNode:=Nodes.addTextNode(lPos,nkText,'',False);
  FStack.Add(TMarkdownDelimiter.Create(lNode,lDelim,lModes));
  FStack[FStack.Count-1].SourcePos:=Scanner.CursorPos;
end;

function TInlineTextProcessor.ReadInlineBracketedLink(aBuilder : TMarkdownStringBuilder) : Boolean;

begin
  Result:=False;
  Scanner.NextChar;
  while not Scanner.EOF and (Scanner.Peek <> '>') do
    begin
    if (Scanner.Peek='\') and MustEscape(Scanner.PeekNext) then
      begin
      Scanner.NextChar;
      if Not Scanner.EOF then
        aBuilder.Append(Scanner.NextChar);
      end
    else if isWhitespaceChar(Scanner.Peek) then
      begin
      if FGFMExtensions and (Scanner.Peek=' ') then
        begin
        aBuilder.Append('%20');
        Scanner.NextChar;
        end
      else
        Exit;
      end
    else if Scanner.Peek='&' then
      aBuilder.Append(HandleEntityInner)
    else
      aBuilder.Append(Scanner.NextChar);
    end;
  Result:=Not Scanner.EOF;
end;

function TInlineTextProcessor.ReadInlineNormalLink(aBuilder : TMarkdownStringBuilder) : Boolean;

var
  lLevel : Integer;
  C : TMarkdownChar;

  function EndOfLink : boolean;
  var
    lNext : TMarkdownChar;
  begin
    lNext:=Scanner.Peek;
    Result:=((lLevel=0) and (lNext=')')) or isWhitespace(lNext);
  end;

begin
  Result:=False;
  lLevel:=0;
  while not Scanner.EOF and not EndOfLink  do
    begin
    C:=Scanner.Peek;
    if (C='\') and MustEscape(Scanner.PeekNext) then
      begin
      Scanner.NextChar;
      if Not Scanner.EOF then
        aBuilder.Append(Scanner.NextChar);
      end
    else if isWhitespaceChar(C) then
      Exit
    else if (C='&') then
      aBuilder.Append(HandleEntityInner())
    else
      begin
      if C='(' then
        inc(lLevel)
      else if (C=')') then
        dec(lLevel);
      aBuilder.Append(Scanner.NextChar);
      end;
    end;
  Result:=Not Scanner.EOF;
end;

function TInlineTextProcessor.ReadLinkTitle(aBuilder : TMarkdownStringBuilder) : Boolean;

Var
  C,EOT : TMarkdownChar;

begin
  Result:=False;
  Scanner.skipWhitespace;
  EOT:=Scanner.NextChar;
  if not CharInSet(EOT,['"','''','(']) then
    Exit;
  if (EOT='(') then
    EOT:=')';
  while not Scanner.EOF and (Scanner.Peek<>EOT) do
    begin
    C:=Scanner.Peek;
    Case C of
    '\':
       begin
       Scanner.NextChar;
       if Scanner.EOF then
         Exit;
       aBuilder.Append(Scanner.NextChar);
       end;
    '&':
       aBuilder.Append(HandleEntityInner());
    #10:
       aBuilder.Append(' ');
    '"':
      aBuilder.Append(Scanner.NextChar);
    else
      aBuilder.Append(Scanner.NextChar);
    end;
    end;
  Result:=Not Scanner.EOF;
end;


procedure TInlineTextProcessor.DiscardDelimiter(aIndex: Integer);

var
  lDelim : TMarkdownDelimiter;

begin
  lDelim:=FStack[aIndex];
  lDelim.Node.PrependText(lDelim.Delimiter);
  FStack.Delete(aIndex);
end;


function TInlineTextProcessor.HandleInlineLink(aDelim : TMarkdownDelimiter): boolean;
{
  There are 4 cases we want to handle:
  - inline link/image  [text](link title)
  - reference link/image [text][ref]
  - compact reference link/image [label][]
  - shortcut reference link/image [label]
}

var
  lURL : TMarkdownString;
  lTitle : TMarkdownString;
  lLinkText : TMarkdownString;
  lBuilder : TMarkdownStringBuilder;

begin
  Result:=false;
  lBuilder:=TMarkdownStringBuilder.Create;
  Scanner.BookMark;
  try
    lLinkText:=Scanner.TextRange(aDelim.SourcePos,Scanner.CursorPos);
    Scanner.NextChar;
    if Scanner.Peek='(' then
      Result:=ReadInlineDestination(lBuilder,lURL,lTitle);
    if not Result and Assigned(FLinkReferences) then
      begin
      Scanner.GotoBookmark;
      Scanner.NextChar;
      Result:=ReadReferenceLink(lLinkText,lURL,lTitle);
      end;
    if Result then
      ApplyLink(aDelim,lURL,lTitle);
  finally
    if not Result then
      Scanner.GotoBookmark;
    lBuilder.free;
  end;
end;


function TInlineTextProcessor.ReadInlineDestination(aBuilder: TMarkdownStringBuilder; out aURL, aTitle: TMarkdownString): Boolean;

begin
  Result:=False;
  aURL:='';
  aTitle:='';
  Scanner.NextChar; // (
  Scanner.skipWhitespace;
  if Scanner.Peek='<' then
    begin
    if not ReadInlineBracketedlink(aBuilder) then
      Exit;
    Scanner.NextChar;
    end
  else if not ReadInlineNormalLink(aBuilder) then
    Exit;
  aURL:=URLEscape(BuilderToMarkdown(aBuilder));
  if Scanner.Peek <> ')' then
    begin
    aBuilder.clear;
    if not ReadLinkTitle(aBuilder) then
      Exit;
    Scanner.NextChar;
    aTitle:=BuilderToMarkdown(aBuilder);
    end;
  Scanner.skipWhiteSpace;
  if Scanner.Peek <> ')' then
    Exit;
  Scanner.NextChar;
  Result:=True;
end;


function TInlineTextProcessor.ReadReferenceLink(const aLinkText: TMarkdownString; out aURL, aTitle: TMarkdownString): Boolean;

var
  lRef : TMarkdownLinkReference;
  lLabel : TMarkdownString;

begin
  Result:=False;
  aURL:='';
  aTitle:='';
  lRef:=Nil;
  if Scanner.Peek='[' then
    begin
    lLabel:=Scanner.PeekUntil([']']);
    if (lLabel<>'') and (Pos('[',lLabel,2)=0) then
      begin
      Delete(lLabel,1,1);
      if Trim(lLabel)='' then
        lRef:=FLinkReferences.FindLinkRef(aLinkText)
      else
        lRef:=FLinkReferences.FindLinkRef(lLabel);
      if Assigned(lRef) then
        Scanner.NextChars(Length(lLabel)+2);
      end;
    end;
  if lRef=Nil then
    lRef:=FLinkReferences.FindLinkRef(aLinkText);
  if lRef=Nil then
    Exit;
  aURL:=lRef.URL;
  aTitle:=lRef.Title;
  Result:=True;
end;


procedure TInlineTextProcessor.ApplyLink(aDelim: TMarkdownDelimiter; const aURL, aTitle: TMarkdownString);

var
  lDelim : TMarkdownDelimiter;
  lChild : TMarkdownTextNode;

begin
  HandleEmphasis(aDelim);
  if aDelim.delimiter = '![' then
    begin
    aDelim.Node.Kind:=nkimg;
    aDelim.Node.active:=false;
    aDelim.Node.attrs.Add('src',aURL);
    aDelim.Node.attrs.Add('alt',Nodes.TextFrom(aDelim.Node));
    Nodes.RemoveAfter(aDelim.Node);
    end
  else
    begin
    aDelim.Node.Kind:=nkUri;
    aDelim.Node.attrs.Add('href',aURL);
    aDelim.Node.active:=false;
    Nodes.MoveToChildren(aDelim.Node);
    // Autolinks in the link text become plain text: links do not nest.
    if aDelim.Node.HasChildren then
      for lChild in aDelim.Node.Children do
        if lChild.Kind in [nkURI,nkEmail] then
          lChild.Kind:=nkText;
    for lDelim in FStack do
      if lDelim = aDelim then
        break
      else if lDelim.delimiter='[' then
        lDelim.active:=false;
    end;
  if aTitle<>'' then
    aDelim.node.attrs.Add('title',aTitle);
  FStack.remove(aDelim);
end;


function TInlineTextProcessor.HandleComment: Boolean;

var
  lEnd : Integer;
  lText,lName,lArgument,lValue : TMarkdownString;
  lNode : TMarkdownTextNode;

begin
  lEnd:=Scanner.FindText('-->',2);
  Result:=lEnd>0;
  if not Result then
    Exit;
  lText:=Scanner.TextRange(Scanner.CursorPos+4,lEnd);
  lNode:=Nodes.AddTextNode(Scanner.Location,nkComment,lText);
  if ParseMarker(lText,lName,lArgument,lValue) then
    begin
    lNode.Attrs.Add('marker',lName);
    lNode.Attrs.Add('argument',lArgument);
    lNode.Attrs.Add('value',lValue);
    end;
  Scanner.NextChars(lEnd+3-Scanner.CursorPos);
end;


function TInlineTextProcessor.HandleFootnoteRef: Boolean;

var
  lText : TMarkdownString;
  C : TMarkdownChar;
  lNode : TMarkdownTextNode;

begin
  Result:=False;
  lText:=Scanner.PeekUntil([']',#10]);
  if (Length(lText)<3) or (Scanner.FindText(lText+']')<>Scanner.CursorPos) then
    Exit;
  Delete(lText,1,2);
  for C in lText do
    if IsWhitespaceChar(C) or (C in ['[','^']) then
      Exit;
  lNode:=Nodes.AddTextNode(Scanner.Location,nkFootnoteRef,lText);
  lNode.Attrs.Add('label',lText);
  Scanner.NextChars(Length(lText)+3);
  Result:=True;
end;


function TInlineTextProcessor.HandleDirective: Boolean;

var
  lPos,lCursor : Integer;
  lName,lLabel,lAttrs,lID : TMarkdownString;
  lHasLabel : Boolean;
  lClasses : TMarkdownStringArray;
  lPairs : TStringList;
  lNode : TMarkdownTextNode;
  lLocation : TPosition;
  I : Integer;

begin
  Result:=False;
  lCursor:=Scanner.CursorPos;
  // A colon after a colon does not start a directive, unless that colon is escaped.
  if (Scanner.PeekPrevious=':') and not ((lCursor>2) and (Scanner.Text[lCursor-2]='\')) then
    Exit;
  lPos:=lCursor+1;
  if not ParseDirective(Scanner.Text,lPos,lName,lLabel,lAttrs,lHasLabel) then
    Exit;
  lLocation:=Scanner.Location;
  lNode:=Nodes.AddTextNode(lLocation,nkDirective,'');
  lNode.Name:=lName;
  if lAttrs<>'' then
    begin
    lPairs:=TStringList.Create;
    try
      ParseAttributeSpec(lAttrs,lID,lClasses,lPairs,True);
      if lID<>'' then
        lNode.Attrs['id']:=lID;
      if Length(lClasses)>0 then
        lNode.Attrs['class']:=TMarkdownString.Join(' ',lClasses);
      for I:=0 to lPairs.Count-1 do
        lNode.Attrs[StringToMarkdown(lPairs.Names[I])]:=StringToMarkdown(lPairs.ValueFromIndex[I]);
    finally
      lPairs.Free;
    end;
    end;
  if lHasLabel then
    ProcessNested(lNode,lLabel,lLocation)
  else if lAttrs='' then
    lNode.SetNodeText(':'+lName);
  Scanner.NextChars(lPos-lCursor);
  Result:=True;
end;


function TInlineTextProcessor.HandleEmoji: Boolean;

var
  lName,lReplacement : TMarkdownString;
  lPosition : TPosition;
  lMarkup : Boolean;

begin
  Result:=False;
  if not Assigned(EmojiResolver) then
    Exit;
  lPosition:=Scanner.Location;
  Scanner.BookMark;
  Scanner.NextChar;
  lName:=Scanner.PeekWhile(EmojiNameChars);
  if (lName<>'') and Scanner.Has(lName+':')
     and EmojiResolver(lName,lReplacement,lMarkup) and (lReplacement<>'') then
    begin
    Scanner.NextChars(Length(lName)+1);
    if lMarkup then
      Nodes.AddTextNode(lPosition,nkRaw,lReplacement)
    else
      Nodes.AddText(lPosition,lReplacement);
    Exit(True);
    end;
  Scanner.GotoBookMark;
end;


function TInlineTextProcessor.HandleWikiLink: Boolean;

var
  lEnd,P : Integer;
  lText,lTarget,lFragment,lLabel : TMarkdownString;
  lNode : TMarkdownTextNode;
  lLocation : TPosition;

begin
  Result:=False;
  lEnd:=Scanner.FindText(']]',2);
  if lEnd=0 then
    Exit;
  lText:=Scanner.TextRange(Scanner.CursorPos+2,lEnd);
  if (Pos(#10,lText)>0) or (Pos('[',lText)>0) or (Pos(']',lText)>0) then
    Exit;
  lLabel:='';
  P:=Pos('|',lText);
  if P>0 then
    begin
    lLabel:=Trim(Copy(lText,P+1,Length(lText)-P));
    SetLength(lText,P-1);
    end;
  lText:=Trim(lText);
  lTarget:=lText;
  lFragment:='';
  P:=Pos('#',lTarget);
  if P>0 then
    begin
    lFragment:=Trim(Copy(lTarget,P+1,Length(lTarget)-P));
    lTarget:=TrimRight(Copy(lTarget,1,P-1));
    end;
  if (lTarget='') and (lFragment='') then
    Exit;
  lLocation:=Scanner.Location;
  lNode:=Nodes.AddTextNode(lLocation,nkWikiLink,'');
  lNode.Attrs['target']:=lTarget;
  if lFragment<>'' then
    lNode.Attrs['fragment']:=lFragment;
  if lLabel<>'' then
    ProcessNested(lNode,lLabel,lLocation)
  else
    lNode.SetNodeText(lText);
  Scanner.NextChars(lEnd+2-Scanner.CursorPos);
  Result:=True;
end;


procedure TInlineTextProcessor.ProcessNested(aNode: TMarkdownTextNode; const aText: TMarkdownString; aPos: TPosition);

var
  lScanner : TMarkdownTextScanner;
  lProcessor : TInlineTextProcessor;

begin
  lScanner:=TMarkdownTextScanner.Create(aText,aPos.line);
  try
    lProcessor:=TInlineTextProcessorClass(ClassType).Create(lScanner,aNode.Children,FEntities,FWhiteSpaceMode);
    try
      lProcessor.GFMExtensions:=GFMExtensions;
      lProcessor.Comments:=Comments;
      lProcessor.Footnotes:=Footnotes;
      lProcessor.Directives:=Directives;
      lProcessor.WikiLinks:=WikiLinks;
      lProcessor.LinkReferences:=LinkReferences;
      lProcessor.Process(True);
    finally
      lProcessor.Free;
    end;
  finally
    lScanner.Free;
  end;
end;


procedure TInlineTextProcessor.HandleEmphasis(aTerminator : TMarkdownDelimiter);

const
  NodeStyles : Array[Boolean] of TNodeStyle = (nsEmph,nsStrong);

var
  lCount,lClose,lOpen,lBottom,lCurrBottom,lRemoveLen,lDelete :  integer;
  lStrong : boolean;
  lBottoms : Array[Boolean] of Integer; // False: strong or more, True: emph
  lOpens,lCloses : TMarkdownDelimiter;

  function IsMatch(aDelim1,aDelim2 : TMarkdownDelimiter) : boolean;

  begin
    Result:=aDelim2.CanClose(aDelim1);
    if Result and (aDelim1.OpensCloses or aDelim2.OpensCloses) then
      Result:=(Length(aDelim1.Delimiter)+Length(aDelim2.Delimiter)) mod 3 <> 0;
  end;

  Function FindClosingDelimiter(aStart : integer) : Integer;
  var
    lIdx : Integer;
  begin
    lIdx:=aStart;
    while (lIdx<lCount) and FStack[lIdx].isEmph and not FStack[lIdx].Closes do
      inc(lIdx);
    Result:=lIdx;
  end;

  Function FindOpeningDelimiter(aClose : integer) : Integer;
  var
    lIdx: integer;
  begin
    lIdx:=aClose-1;
    while (lIdx>=lCurrBottom) and not isMatch(FStack[lIdx],FStack[aClose]) do
      dec(lIdx);
    Result:=lIdx;
  end;

begin
  lBottom:=0;
  if Assigned(aTerminator) then
    lBottom:=FStack.IndexOf(aTerminator)+1;
  lBottoms[False]:=lBottom;
  lBottoms[True]:=lBottom;
  lCount:=FStack.count;
  lClose:=FindClosingDelimiter(lBottom);
  while lClose<lCount do
    begin
    lCloses:=FStack[lClose];
    // Determine bottom for this match
    lCurrBottom:=Max(lBottoms[lCloses.delimiter='*'],lBottom);
    lOpen:=FindOpeningDelimiter(lClose);
    if (lOpen>=0) and lCloses.CanClose(FStack[lOpen]) then
      begin
      // we have a match
      lOpens:=FStack[lOpen];
      lStrong:=(Length(lCloses.Delimiter)>1) and (Length(lOpens.Delimiter)>1);
      // apply the correct style
      Nodes.ApplyStyleBetween(lOpens.Node,lCloses.node,NodeStyles[lStrong]);
      // Remove the * or **
      lRemoveLen:=1+Ord(lStrong);
      lOpens.RemoveLast(lRemoveLen);
      lCloses.RemoveLast(lRemoveLen);
      // Remove delimiters in between opening and closing delimiter
      lDelete:=lClose;
      While lDelete>lOpen+1 do
        begin
        DiscardDelimiter(lDelete);
        Dec(lDelete);
        Dec(lClose);
        end;
      // if we have removed the last *, remove opening.
      if lOpens.Delimiter='' then
        begin
        FStack.Delete(lOpen);
        Dec(lClose);
        end;
      // if we have removed the last *, remove closing node.
      // If the attached node is empty, remove that too.
      if lCloses.Delimiter='' then
        begin
        if lCloses.node.isEmpty then
          Nodes.Remove(lCloses.node);
        FStack.Remove(lCloses);
        end;
      end
    else
      begin
      lBottoms[FStack[lClose].delimiter='*']:=lOpen+1;
      if FStack[lClose].Modes=dmOpenClose then
        inc(lClose)
      else
        DiscardDelimiter(lClose);
      end;
    lCount:=FStack.Count;
    lClose:=FindClosingDelimiter(lClose);
    end;
  for LOpen:=FStack.Count-1 downto lBottom do
    DiscardDelimiter(lOpen);
end;


procedure TInlineTextProcessor.HandleCloseDelimiter();

var
  I : integer;
  lDelim : TMarkdownDelimiter;

begin
  lDelim:=nil;
  I:=FStack.Count-1;
  while (I>=0) and (lDelim=Nil) do
    begin
    lDelim:=FStack[I];
    if IndexText(lDelim.delimiter,['[','!['])=-1 then
      lDelim:=nil;
    Dec(I);
    end;
  if Not Assigned(lDelim) then
    Nodes.addText(Scanner.location,Scanner.NextChar)
  else if Not (lDelim.active and HandleInlineLink(lDelim)) then
    begin
    DiscardDelimiter(FStack.IndexOf(lDelim));
    Nodes.addText(Scanner.location,Scanner.NextChar);
    end;
end;


procedure TInlineTextProcessor.HandleTextCore;

var
  lCount : Integer;

begin
  // code blocks leave whitespace intact
  if WhiteSpaceMode=wsLeave then
    begin
    Nodes.addText(Scanner.location,Scanner.NextChar);
    Exit;
    end;
  case Scanner.Peek of
    '\' : HandleTextEscape();
    '<' : if not (Comments and Scanner.Has('<!--') and HandleComment) then
            HandleAutoLink();
    '>','"' : Nodes.addText(Scanner.location,Scanner.NextChar);
    '&' : HandleEntity;
    '`' : HandleBackTick;
    '~' : HandleTilde;
    '*' : HandleDelimiter(true);
    '_' : if isWhitespaceChar(Scanner.PeekPrevious)
             or MustEscape(Scanner.PeekPrevious)
             or (Scanner.PeekPrevious=#0)
             or isWhitespaceChar(Scanner.PeekEndRun)
             or MustEscape(Scanner.PeekEndRun)
             or (Scanner.PeekEndRun=#0) then
            HandleDelimiter(true)
          else
            Nodes.addText(Scanner.Location,Scanner.NextEquals());
    '[' : if not (WikiLinks and (Scanner.PeekNext='[') and HandleWikiLink)
             and not (Footnotes and (Scanner.PeekNext='^') and HandleFootnoteRef) then
            HandleDelimiter(false);
    '!' : if Scanner.PeekNext='[' then
            HandleDelimiter(false)
          else
            Nodes.addText(Scanner.location,Scanner.NextChar);
    ']' : HandleCloseDelimiter();
    ':' : if not HandleEmoji
             and not (Directives and HandleDirective) then
            Nodes.addText(Scanner.location,Scanner.NextChar);
  else
    begin
    lCount:=PlainRunLength;
    if lCount>1 then
      Nodes.addText(Scanner.location,Scanner.NextChars(lCount))
    else if GFMExtensions then
      HandleGFMExtensions
    else
      Nodes.addText(Scanner.location,Scanner.NextChar);
    end;
  end;
  //  DumpNodes;
end;


function TInlineTextProcessor.PlainRunLength : Integer;

const
  cBatch = ['A'..'Z','a'..'z','0'..'9',#128..#255];
  cEMailChars = ['a'..'z','A'..'Z','0'..'9','+','-','_','@','.'];

var
  lText : TMarkdownString;
  lStart,lPos,lLen,lScan : Integer;
  c : TMarkdownChar;

  function At(const aPrefix : TMarkdownString) : Boolean;
  begin
    Result:=(lPos+Length(aPrefix)-1<=lLen) and (CompareByte(lText[lPos],aPrefix[1],Length(aPrefix))=0);
  end;

begin
  lText:=Scanner.Text;
  lLen:=Length(lText);
  lStart:=Scanner.CursorPos;
  lPos:=lStart;
  // lScan: end of the email-character run already known to contain no @
  lScan:=lPos;
  while lPos<=lLen do
    begin
    c:=lText[lPos];
    if not (c in cBatch) then
      Break;
    if GFMExtensions then
      begin
      if (lPos>=lScan) and (c in cEmailChars) then
        begin
        lScan:=lPos;
        while (lScan<=lLen) and (lText[lScan] in cEmailChars) and (lText[lScan]<>'@') do
          Inc(lScan);
        if (lScan<=lLen) and (lText[lScan]='@') then
          Break;
        end;
      if ((c='w') and At('www.') and GFMAutolinkMayStart(lPos,True))
         or ((c in ['h','f']) and (At('http://') or At('https://') or At('ftp://')) and GFMAutolinkMayStart(lPos,False)) then
        Break;
      end;
    Inc(lPos);
    end;
  Result:=lPos-lStart;
end;


function TInlineTextProcessor.GFMAutolinkMayStart(aPos : Integer; aWWW : Boolean) : Boolean;

var
  c : TMarkdownChar;

begin
  if aPos<=1 then
    Exit(True);
  c:=Scanner.Text[aPos-1];
  if aWWW then
    Result:=c in [' ',#9,#10,#13,'*','_','~','(']
  else
    Result:=not (c in ['A'..'Z','a'..'z']);
end;


procedure TInlineTextProcessor.HandleGFMExtensions;

var
  lLen,lPos : integer;

begin
  lPos:=Scanner.CursorPos;
  if Scanner.has('www.') and GFMAutolinkMayStart(lPos,True) then
    HandleGFMLinkURL(4,'http://')
  else if Scanner.has('http://') and GFMAutolinkMayStart(lPos,False) then
    HandleGFMLinkURL(7)
  else if Scanner.has('https://') and GFMAutolinkMayStart(lPos,False) then
    HandleGFMLinkURL(8)
  else if Scanner.has('ftp://') and GFMAutolinkMayStart(lPos,False) then
    HandleGFMLinkURL(6)
  else if PeekEmailAddress(lLen) then
    HandleGFMLinkEmail(lLen)
  else
    Nodes.addText(Scanner.location,Scanner.NextChar);
end;


function TInlineTextProcessor.PeekEmailAddress(out len : integer) : boolean;

const
  cEMailChars = ['a'..'z','A'..'Z','0'..'9','+','-','_','@','.'];

var
  lLen : integer;
  cLast : TMarkdownChar;
  S : TMarkdownString;

begin
  Result:=False;
  lLen:=Scanner.CursorPos;
  while (lLen<=Length(Scanner.Text)) and (Scanner.Text[lLen] in cEmailChars) and (Scanner.Text[lLen]<>'@') do
    Inc(lLen);
  if (lLen>Length(Scanner.Text)) or (Scanner.Text[lLen]<>'@') then
    Exit;
  S:=Scanner.PeekWhile(cEmailChars);
  lLen:=Length(S);
  if lLen=0 then exit;
  cLast:=s[lLen];
  // Strip off _ or -
  if CharInSet(cLast,['_','-']) then
    Exit;
  if cLast='.' then
    SetLength(S,lLen-1);
  Result:=IsEmailLike(S);
  if Result then
    Len:=Length(s);
end;


function TInlineTextProcessor.Process(aCloseLast: boolean): TMarkdownTextNodeList;

var
  c : TMarkdownChar;
  lWhiteSpace : TMarkdownString;
  lHadNonWhitespace : boolean;

begin
  Result:=Nil;
  lWhiteSpace:='';
  lHadNonWhitespace:=false;
  while not Scanner.EOF do
    begin
    C:=Scanner.Peek;
    if (WhiteSpaceMode<>wsLeave) and isWhitespace(C) and ((C<>#10) or (WhiteSpaceMode=wsStrip)) then
      begin
      C:=Scanner.NextChar;
      if lHadNonWhitespace then
        lWhitespace:=lWhitespace+c;
      end
    else
      begin
      if (WhiteSpaceMode<>wsLeave) then
        begin
        lHadNonWhitespace:=C<>#10;
        if lHadNonWhitespace then
          begin
          if lWhiteSpace<>'' then
            begin
            if WhiteSpaceMode=wsStrip then
              Nodes.addText(Scanner.location,' ')
            else
              Nodes.addText(Scanner.location,lWhitespace);
            lWhiteSpace:='';
            end;
          end
        else
          begin
          if lWhitespace.EndsWith('  ') then
            Nodes.addTextNode(Scanner.location,nkLineBreak,'');
          lWhitespace:='';
          end;
        end;
      HandleTextCore();
      end;
    end;
  HandleEmphasis(nil);
  if aCloseLast and (Nodes.Count>0) then
    Nodes.lastNode.Active:=False;
end;


procedure TInlineTextProcessor.HandleGFMLinkEmail(aLength : integer);

var
  lEmail : TMarkdownString;
  lNode : TMarkdownTextNode;

begin
  lEmail:=Scanner.NextChars(aLength);
  lNode:=Nodes.addTextNode(Scanner.location,nkEmail,lEmail);
  lNode.attrs.Add('href','mailto:'+urlEscape(lEmail));
end;

function TInlineTextProcessor.HasOpenBracket : Boolean;

var
  lDelim : TMarkdownDelimiter;

begin
  Result:=False;
  for lDelim in FStack do
    if lDelim.Active and ((lDelim.Delimiter='[') or (lDelim.Delimiter='![')) then
      Exit(True);
end;


procedure TInlineTextProcessor.HandleGFMLinkURL(aStartChars : integer; const aProtocol : TMarkdownString='');

Const
  URLChars = ['a'..'z','A'..'Z','0'..'9','_','-','.'];
  URLDelims = [' ',#10,'<'];

var
  lRewind,lInBracket : boolean;
  lRemove,lTrim : Integer;
  lLink,lUrl,lText : TMarkdownString;
  lNode : TMarkdownTextNode;

begin
  Scanner.BookMark;
  lRewind:=True;
  lInBracket:=HasOpenBracket;
  try
    lLink:=Scanner.NextChars(aStartChars);
    while CharInSet(Scanner.Peek,UrlChars) do
      lLink:=lLink+Scanner.NextChar;
    if not lLink.Contains('.') then
      Exit;
    lRewind:=False;
    while not (Scanner.EOF or CharInSet(Scanner.Peek,URLDelims) or (lInBracket and (Scanner.Peek=']'))) do
      lLink:=lLink+Scanner.NextChar;
    lRemove:=0;
    repeat
      lUrl:=Copy(lLink,1,Length(lLink)-lRemove);
      case lUrl[lUrl.Length] of
        '?','!','.',',',':','*','_','~':
          lTrim:=1;
        ')':
          lTrim:=Ord(lUrl.CountChar('(')<lUrl.CountChar(')'));
        ';':
          lTrim:=CheckForTrailingEntity(lUrl);
      else
        lTrim:=0;
      end;
      Inc(lRemove,lTrim);
    until (lTrim=0) or (lRemove>=Length(lLink)-aStartChars);
    if lRemove=0 then
      begin
      lNode:=Nodes.addTextNode(Scanner.location,nkURI,lLink);
      lNode.attrs.Add('href',aProtocol+urlEscape(lLink));
      end
    else
      begin
      lUrl:=Copy(lLink,1,Length(lLink)-lRemove);
      lNode:=Nodes.addTextNode(Scanner.location,nkURI,lUrl);
      lNode.attrs.Add('href',aProtocol+urlEscape(lUrl));
      lText:=Copy(lLink,Length(lLink)-lRemove+1,lRemove);
      Nodes.addTextNode(Scanner.location,nkText,lText);
      end;
  finally
    if lRewind then
      begin
      Scanner.GotoBookmark;
      Nodes.addText(Scanner.location,Scanner.NextChar);
      end;
  end;
end;

initialization
  TInlineTextProcessor.EmojiNameChars:=['a'..'z','A'..'Z','0'..'9','_','+','-'];
end.

