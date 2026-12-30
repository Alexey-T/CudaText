{
    CudaText addon 'md_view' control: syntax highlighting of fenced code blocks.

    Registered for the base TMarkdownCanvasRenderer class, so every
    TMarkdownControl instance created by dialog API uses it.
    When enabled, fenced code blocks are tokenized with the app's EControl
    lexers and painted with per-token colors, like in the editor.

    App-side only: the vendored markdown component files in comp/ stay
    unmodified, pristine copies of Lazarus components/markdown
    (lazmarkdown), except two small local patches needed for acceptable
    load/resize speed (kept minimal, candidates to propose upstream):
      - comp/markdown.canvasrender.pp: text-height cache per font style
        (height does not depend on the text), and an optional clip band
        parameter of DrawLayout so long documents don't paint offscreen rows;
      - comp/markdown.control.pas: skip the redundant full relayout when
        ClientWidth changed only because the vertical scrollbar appeared,
        and pass the visible band to DrawLayout.
    Design follows badrelmers/CudaText branch 'laz_markd'
    (app/proc_markdown_hilite.pas), adapted to the upstream component.
    Upstream lazmarkdown has since added a generic hook for code
    highlighting (comp/markdown.codehighlight.pas: TMarkdownCodeHighlighter,
    TMarkdownRenderer.CodeHighlight/HighlightCodeBlock), but the canvas
    renderer does not consume it yet; migrating this EControl-based
    highlighter onto that hook is the natural follow-up. Until then the
    block-renderer subclass below stays the integration point.
      - block renderer subclass registered via RegisterRenderer()
      - the component's own WrapCodeBlocks/LayoutCharWrapped machinery
        takes care of wrapping fenced code lines since Lazarus fixed the
        "code block wider than the window" bug; only per-TOKEN colors
        need this subclass:
      - per-run colors by setting Item.Color after FlushTextRun created
        the run (the renderer leaves Item.Color=clNone, DrawLayoutItem
        then falls back to the lexer-color of the run's Context)
      - tokenization cached per (info, code) pair: layout is recalculated on
        every resize/repaint, we don't re-run the lexer each time
      - analyzer parsing via ParseInThread(), freed on a background thread:
        its destructor joins the parser thread (polls termination every
        ~100 msec) - too slow for a paint cycle on the UI thread
}
unit proc_mdview_control;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics, Math,
  // markdown component (vendored, pristine Lazarus lazmarkdown, read-only)
  Markdown.Control,
  Markdown.Elements,
  Markdown.Render,
  Markdown.CanvasRender,
  // EControl lexer engine of CudaText
  ec_SyntAnal,
  ec_LexerList,
  ec_Syntax_Format,
  ec_gramma,
  ec_lists,
  ATStringProc_TextBuffer;

type
  { TCudaMarkdownCodeBlockRenderer }

  { grants access to protected FlushTextRun / CreateLayoutItem /
  LayoutCharWrapped / MeasureTextWidth / Layout of the vendored renderer,
  to paint fenced code with per-token lexer colors }
  TMarkdownCanvasRendererAccess = class(TMarkdownCanvasRenderer);

  TCudaMarkdownCodeBlockRenderer = class(TCanvasMarkdownCodeBlockRenderer)
  protected
    procedure DoRender(aBlock: TMarkdownBlock); override;
  public
    class function BlockClass: TMarkdownBlockClass; override;
  end;

// Enable/disable syntax highlighting of fenced code blocks for all
// 'md_view' controls. Applied on the next text/layout change.
var
  MdViewCodeSyntaxEnabled: boolean = true;

type
  TCudaMdSegment = record
    Text: utf8string;
    Color: TColor;
    Styles: TFontStyles;
    // byte range of the token in the source code (1-based, 0 = gap segment
    // filled by the caller with the default code color)
    Pos, Len: integer;
  end;
  TCudaMdSegmentList = array of TCudaMdSegment;
  TCudaMdLineSegments = array of TCudaMdSegmentList;

// Tokenize code (info = lexer name/alias), with caching:
// returns per-line colored segments; empty result = no highlighting.
function MdView_HighlightCodeBlock(const aInfo: utf8string;
  const aCode: utf8string): TCudaMdLineSegments;

// Debug capture of runs painted by the highlighted code renderer,
// for verification tests: what was actually sent to the canvas engine.
type
  TCudaMdPaintedRun = record
    Line: integer;
    Text: utf8string;
    X: integer;      // layout LineX before the run was painted
    Y: integer;      // layout LineY of the run (row top)
    Color: TColor;
  end;

function MdView_DebugPaintedRunCount: integer;
function MdView_DebugPaintedRun(AIndex: integer): TCudaMdPaintedRun;

type
  TCudaMdChunk = record
    Text: utf8string;
    Color: TColor;
    Styles: TFontStyles;
    WrapAfter: boolean; // paint this chunk, then advance to a new row
  end;
  TCudaMdChunkArray = array of TCudaMdChunk;

function MdView_ChunkSegments(const aSegs: TCudaMdSegmentList;
  aRenderer: TMarkdownCanvasRenderer; aCanvas: TCanvas): TCudaMdChunkArray;

implementation

uses
  syncobjs,
  StrUtils,
  proc_globdata,
  form_lexer_stylemap;

const
  // Number of tokenized code blocks kept in the cache. Layout is
  // recalculated on every resize / scrollbar change / repaint, the lexer
  // must not run again for those.
  MdHighlightCacheMax = 64;

type
  TMdHighlightCacheEntry = record
    Info: utf8string;
    Code: utf8string;
    Ok: boolean;
    Segments: TCudaMdLineSegments;
  end;

var
  GSection: TCriticalSection = nil;

  // ring cache of tokenized code blocks: keyed by (info, code), filled in
  // MdView_HighlightCodeBlock, consulted on every code block render
  GHighlightCache: array[0..MdHighlightCacheMax-1] of TMdHighlightCacheEntry;
  GHighlightCacheCount: integer = 0;
  GHighlightCacheNext: integer = 0;

  GLastPaintedRuns: array of TCudaMdPaintedRun;

procedure MdView_DebugCaptureRun(ALine: integer; const AText: utf8string;
  ARenderer: TMarkdownCanvasRenderer);
var
  N: integer;
begin
  N:= Length(GLastPaintedRuns);
  SetLength(GLastPaintedRuns, N+1);
  GLastPaintedRuns[N].Line:= ALine;
  GLastPaintedRuns[N].X:= TMarkdownCanvasRendererAccess(ARenderer).Layout.LineX;
  GLastPaintedRuns[N].Y:= TMarkdownCanvasRendererAccess(ARenderer).Layout.LineY;
  GLastPaintedRuns[N].Color:= ARenderer.FontCodeColor;
  GLastPaintedRuns[N].Text:= AText;
end;

function MdView_DebugPaintedRunCount: integer;
begin
  Result:= Length(GLastPaintedRuns);
end;

function MdView_DebugPaintedRun(AIndex: integer): TCudaMdPaintedRun;
begin
  if (AIndex>=0) and (AIndex<Length(GLastPaintedRuns)) then
    Result:= GLastPaintedRuns[AIndex]
  else
    FillChar(Result, SizeOf(Result), 0);
end;

{ Helpers: entity-resolved text of a code line, line counting/splitting }

function ResolveEntitiesText(aBlock: TMarkdownTextBlock): utf8string;
var
  j: integer;
begin
  // plain text of the line, like the component's own code path uses;
  // Nodes can be unassigned (e.g. text parsed without inline processing):
  // fall back to the raw Text then - for code lines they are the same
  Result:= '';
  if not assigned(aBlock.Nodes) then
    exit(aBlock.Text);
  for j:= 0 to aBlock.Nodes.Count-1 do
    Result:= Result + aBlock.Nodes[j].NodeText;
end;

function CountLines(const S: utf8string): integer;
var
  i: integer;
begin
  Result:= 1;
  for i:= 1 to Length(S) do
    if S[i]=#10 then
      Inc(Result);
end;

function LineN(const S: utf8string; N: integer): utf8string;
var
  Start, i, Cnt: integer;
begin
  Start:= 1;
  Cnt:= 0;
  for i:= 1 to Length(S)+1 do
    if (i>Length(S)) or (S[i]=#10) then
    begin
      if Cnt=N then
        exit(Copy(S, Start, i-Start));
      Inc(Cnt);
      Start:= i+1;
    end;
  Result:= '';
end;

{ Width-aware chunking of code lines: the highlighted renderer must wrap
  a source line that is wider than the layout width: FlushTextRun lays a
  run out but never checks MaxWidth itself (the component's own plain
  fenced-code path wraps via LayoutCharWrapped/WrapCodeBlocks; that path
  is a single color for the whole line, so the per-token colors here need
  the same wrapping done per SEGMENT, keeping each token its lexer color
  across the wrap).
  The returned chunk list is ONE ROW's worth of pieces: when a chunk
  would not fit the remaining row width, the current row is closed and
  the caller must NewLine before painting the rest (chunks are returned
  in order; each chunk fits the FULL row width, UTF-8 sequences are
  never split, color/style stay attached to their characters). }

function MdView_NextUTF8LenAt(const S: utf8string; P: integer): integer;
begin
  if P>Length(S) then
    exit(0);
  if Byte(S[P])<$80 then
    Result:= 1
  else if (Byte(S[P]) and $e0)=$c0 then
    Result:= 2
  else if (Byte(S[P]) and $f0)=$e0 then
    Result:= 3
  else
    Result:= 4;
  if P+Result>Length(S)+1 then
    Result:= 1; // truncated sequence: take it byte-wise
end;

{ Width cache for the code-line chunker. The chunker needs the width of
  EVERY character of the code (to wrap lines at the right pixel); a canvas
  measure call per character is what made highlighted code blocks expensive
  to lay out. Character widths don't change between calls for the same
  font/size/style: cache them. Values are filled by the very same
  MeasureTextWidth call the per-character loop used to make, so the wrap
  decisions are identical, only the number of canvas calls drops.
  UI-thread only (runs inside layout/paint). }

type
  TMdWideCharWidth = record
    StyleIdx: integer;   // 0..15, index of the TFontStyles set
    Ch: utf8string;       // one UTF-8 codepoint
    W: integer;
  end;

var
  // font/size the cache was filled for; empty = never filled
  GChunkWFont: utf8string = '';
  // widths of 1-byte codepoints: GChunkW[style, charcode]; -1 = not measured
  GChunkW: array[0..15, 0..127] of integer;
  // widths of multi-byte codepoints (rare in code): linear list
  GChunkWWide: array of TMdWideCharWidth;

function MdView_StyleIdx(const S: TFontStyles): integer; inline;
begin
  Result:= 0;
  if fsBold in S then Inc(Result, 1);
  if fsItalic in S then Inc(Result, 2);
  if fsStrikeOut in S then Inc(Result, 4);
  if fsUnderline in S then Inc(Result, 8);
end;

function MdView_IdxToStyle(aIdx: integer): TFontStyles; inline;
begin
  Result:= [];
  if aIdx and 1 <> 0 then Include(Result, fsBold);
  if aIdx and 2 <> 0 then Include(Result, fsItalic);
  if aIdx and 4 <> 0 then Include(Result, fsStrikeOut);
  if aIdx and 8 <> 0 then Include(Result, fsUnderline);
end;

procedure MdView_ChunkWCacheReset(const aFontKey: utf8string);
var
  st, ch: integer;
begin
  for st:= 0 to 15 do
    for ch:= 0 to 127 do
      GChunkW[st, ch]:= -1;
  SetLength(GChunkWWide, 0);
  GChunkWFont:= aFontKey;
end;

function MdView_CharWidth(aRenderer: TMarkdownCanvasRenderer; aCanvas: TCanvas;
  aStyleIdx: integer; const aChar: utf8string): integer;
var
  Vis: TMarkdownCanvasRendererAccess absolute aRenderer;
  FontKey: utf8string;
  B: Byte;
  i: integer;
begin
  FontKey:= aRenderer.MonoFontName+'#'+IntToStr(aRenderer.BaseFontSize);
  if GChunkWFont<>FontKey then
    MdView_ChunkWCacheReset(FontKey);
  B:= Byte(aChar[1]);
  if Length(aChar)=1 then
    begin
    Result:= GChunkW[aStyleIdx, B];
    if Result<0 then
      begin
      Result:= Vis.MeasureTextWidth(aCanvas, aChar,
        aRenderer.BaseFontSize, MdView_IdxToStyle(aStyleIdx), [fcMono, fcFencedCode]);
      GChunkW[aStyleIdx, B]:= Result;
      end;
    exit;
    end;
  for i:= 0 to High(GChunkWWide) do
    if (GChunkWWide[i].StyleIdx=aStyleIdx) and (GChunkWWide[i].Ch=aChar) then
      exit(GChunkWWide[i].W);
  Result:= Vis.MeasureTextWidth(aCanvas, aChar,
    aRenderer.BaseFontSize, MdView_IdxToStyle(aStyleIdx), [fcMono, fcFencedCode]);
  if Length(GChunkWWide)>=128 then
    SetLength(GChunkWWide, 0);
  i:= Length(GChunkWWide);
  SetLength(GChunkWWide, i+1);
  GChunkWWide[i].StyleIdx:= aStyleIdx;
  GChunkWWide[i].Ch:= aChar;
  GChunkWWide[i].W:= Result;
end;

function MdView_ChunkSegments(const aSegs: TCudaMdSegmentList;
  aRenderer: TMarkdownCanvasRenderer; aCanvas: TCanvas): TCudaMdChunkArray;
var
  Vis: TMarkdownCanvasRendererAccess absolute aRenderer;
  Chunk: utf8string;
  ChunkColor: TColor;
  ChunkStyles: TFontStyles;
  ChunkW, W, Room: integer;
  SegStyleIdx: integer;
  i, P, L, N: integer;
begin
  Result:= nil;
  Chunk:= '';
  ChunkColor:= clNone;
  ChunkStyles:= [];
  ChunkW:= 0;
  Room:= Vis.Layout.MaxWidth - (Vis.Layout.CurrentIndent + Vis.Layout.LineX);
  for i:= 0 to Length(aSegs)-1 do
  begin
    // the style is constant inside one segment: resolve the cache index once
    SegStyleIdx:= MdView_StyleIdx(aSegs[i].Styles);
    P:= 1;
    while P<=Length(aSegs[i].Text) do
    begin
      L:= MdView_NextUTF8LenAt(aSegs[i].Text, P);
      if L<=0 then
        L:= 1;
      W:= MdView_CharWidth(aRenderer, aCanvas, SegStyleIdx,
        Copy(aSegs[i].Text, P, L));
      if (W>Room) and (Chunk<>'') then
      begin
        // this character does not fit the row anymore: close the row.
        // The caller paints the chunk, calls NewLine, then continues
        // with this character on the next row.
        N:= Length(Result);
        SetLength(Result, N+1);
        Result[N].Text:= Chunk;
        Result[N].Color:= ChunkColor;
        Result[N].Styles:= ChunkStyles;
        Result[N].WrapAfter:= True;
        Chunk:= '';
        ChunkW:= 0;
        // a fresh row starts at LineX=0 after the caller's NewLine
        Room:= Vis.Layout.MaxWidth - Vis.Layout.CurrentIndent;
      end
      else if (W>Room) and (Chunk='') then
      begin
        // degenerate: one character wider than a whole empty row (a
        // pathological font, never in practice); paint it anyway
        Room:= W;
      end;
      if (Chunk<>'') and ((ChunkColor<>aSegs[i].Color) or (ChunkStyles<>aSegs[i].Styles)) then
      begin
        // style change: close the chunk (same row, no wrap)
        N:= Length(Result);
        SetLength(Result, N+1);
        Result[N].Text:= Chunk;
        Result[N].Color:= ChunkColor;
        Result[N].Styles:= ChunkStyles;
        Result[N].WrapAfter:= False;
        Chunk:= '';
        ChunkW:= 0;
      end;
      ChunkColor:= aSegs[i].Color;
      ChunkStyles:= aSegs[i].Styles;
      Chunk:= Chunk + Copy(aSegs[i].Text, P, L);
      ChunkW:= ChunkW + W;
      Dec(Room, W);
      Inc(P, L);
    end;
  end;
  if Chunk<>'' then
  begin
    N:= Length(Result);
    SetLength(Result, N+1);
    Result[N].Text:= Chunk;
    Result[N].Color:= ChunkColor;
    Result[N].Styles:= ChunkStyles;
    Result[N].WrapAfter:= False;
  end;
end;

type
  { TMDClientFreer }

  TMDClientFreer = class(TThread)
  //Frees a retired TecClientSyntAnalyzer (and its text buffer) off the UI
  //thread: the analyzer's destructor joins its parser thread, which polls
  //the termination flag every ~100 msec - too slow to run in a paint cycle
  public
    Client: TecClientSyntAnalyzer;
    Buf: TATStringBuffer;
    procedure Execute; override;
  end;

procedure TMDClientFreer.Execute;
var
  C: TecClientSyntAnalyzer;
  B: TATStringBuffer;
begin
  C:= Client;
  B:= Buf;
  Client:= nil;
  Buf:= nil;
  GSection.Enter;
  try
    C.Free;
    B.Free;
  finally
    GSection.Leave;
  end;
end;

{ Find lexer: alias first, then name, then extension;
  applies the syntax theme like editor tabs do. }

function MdView_FindLexer(const aInfo: utf8string): TecSyntAnalyzer;
{
var
  anNotCorrect: TecSyntAnalyzer;
}
begin
  Result:= nil;
  if aInfo='' then exit;
  if AppManager=nil then exit;
  if AppManager.LexerCount=0 then exit;

  // 1) aliases from data/lexlib/aliases.ini, e.g. 'py' -> Python
  Result:= AppManager.FindLexerByAlias(LowerCase(aInfo));
  if Result<>nil then exit;

  {
  // 2) lexer name, e.g. 'Python', 'C++'
  Result:= AppManager.FindLexerByName(aInfo);
  if Result<>nil then exit;

  // 3) extension, e.g. 'py' as in 'file.py'
  if Pos('/', aInfo)=0 then
    Result:= AppManager.FindLexerByFilename('x.'+aInfo, nil);

  if Result<>nil then
    if Assigned(EControlOptions.OnLexerApplyTheme) then
      EControlOptions.OnLexerApplyTheme(Result, anNotCorrect);
  }
end;

function MdView_Utf8CharLen(B: byte): integer; inline;
begin
  if B<$80 then
    Result:= 1
  else if (B and $E0)=$C0 then
    Result:= 2
  else if (B and $F0)=$E0 then
    Result:= 3
  else
    Result:= 4;
end;

procedure MdView_FreeClientAsync(Client: TecClientSyntAnalyzer; Buf: TATStringBuffer);
var
  Freer: TMDClientFreer;
begin
  if (Client=nil) and (Buf=nil) then exit;
  try
    //create suspended: Execute must not read the fields before they are set
    Freer:= TMDClientFreer.Create(true);
    Freer.FreeOnTerminate:= true;
    Freer.Client:= Client;
    Freer.Buf:= Buf;
    Freer.Start;
  except
    //could not spawn the freer thread: free here, blocking
    FreeAndNil(Freer);
    Client.Free;
    Buf.Free;
  end;
end;

{ Split aCode (UTF-8, #10-separated) into per-line colored segments.
  Called with GSection already entered. }

procedure MdView_FillGaps(const aCode: utf8string;
  const aLineStarts: array of integer; var aSegments: TCudaMdLineSegments);
// Sort each line's segments by Pos and insert gap segments for the bytes
// not covered by any token (leading indentation, whitespace between
// tokens). Gap segments carry clNone color: the renderer paints those with
// the default code color. After this, concat(segments of a line) = the
// line text byte-for-byte, so leading spaces survive the highlighted render.
var
  i, j, k, N, GapStart, GapLen, LineEnd: integer;
  Seg, GapSeg: TCudaMdSegment;
  Segs, Res: TCudaMdSegmentList;
begin
  for i:= 0 to High(aSegments) do
  begin
    Segs:= aSegments[i];

    if Length(Segs)=0 then
    begin
      // line without any styled token: whole line is a gap, if non-empty
      if i<High(aLineStarts) then
        LineEnd:= aLineStarts[i+1]-1 // offset of the line's #10
      else
        LineEnd:= Length(aCode);
      if LineEnd>aLineStarts[i] then
      begin
        GapSeg.Text:= Copy(aCode, aLineStarts[i]+1, LineEnd-aLineStarts[i]);
        GapSeg.Color:= clNone;
        GapSeg.Styles:= [];
        GapSeg.Pos:= aLineStarts[i]+1;
        GapSeg.Len:= LineEnd-aLineStarts[i];
        SetLength(Segs, 1);
        Segs[0]:= GapSeg;
      end;
      aSegments[i]:= Segs;
      continue;
    end;

    // insertion sort by Pos (a line has few tokens)
    for j:= 1 to High(Segs) do
    begin
      Seg:= Segs[j];
      k:= j-1;
      while (k>=0) and (Segs[k].Pos>Seg.Pos) do
      begin
        Segs[k+1]:= Segs[k];
        Dec(k);
      end;
      Segs[k+1]:= Seg;
    end;

    // build the gap-filled result for this line; GapStart is the 0-based
    // offset of the first byte not yet covered
    Res:= nil;
    GapStart:= aLineStarts[i];
    for j:= 0 to High(Segs) do
    begin
      if Segs[j].Pos-1>GapStart then
      begin
        GapLen:= (Segs[j].Pos-1)-GapStart;
        GapSeg.Text:= Copy(aCode, GapStart+1, GapLen);
        GapSeg.Color:= clNone;
        GapSeg.Styles:= [];
        GapSeg.Pos:= GapStart+1;
        GapSeg.Len:= GapLen;
        N:= Length(Res);
        SetLength(Res, N+1);
        Res[N]:= GapSeg;
      end;
      N:= Length(Res);
      SetLength(Res, N+1);
      Res[N]:= Segs[j];
      GapStart:= (Segs[j].Pos-1)+Segs[j].Len;
    end;
    // trailing gap up to the line end (the #10 itself is not painted)
    if i<High(aLineStarts) then
      LineEnd:= aLineStarts[i+1]-1
    else
      LineEnd:= Length(aCode);
    if LineEnd>GapStart then
    begin
      GapSeg.Text:= Copy(aCode, GapStart+1, LineEnd-GapStart);
      GapSeg.Color:= clNone;
      GapSeg.Styles:= [];
      GapSeg.Pos:= GapStart+1;
      GapSeg.Len:= LineEnd-GapStart;
      N:= Length(Res);
      SetLength(Res, N+1);
      Res[N]:= GapSeg;
    end;
    aSegments[i]:= Res;
  end;
end;

procedure MdView_TokenizeToSegments(An: TecSyntAnalyzer; const aCode: utf8string;
  var aSegments: TCudaMdLineSegments);
var
  Buf: TATStringBuffer;
  Client: TecClientSyntAnalyzer;
  Tokens: TecTokenList;
  Token: PecSyntToken;
  St: TecSyntaxFormat;
  StrU16: UnicodeString;
  MapU16ToU8: array of integer;
  LineStarts: array of integer;
  i, N, i8, i16, CharLen, ByteLen: integer;
  NPosU8, NEndU8, NLenU8, NLine, NLineCount: integer;
  Seg: TCudaMdSegment;
begin
  SetLength(aSegments, 0);

  StrU16:= UnicodeString(aCode);
  if StrU16='' then exit;
  ByteLen:= length(aCode);

  // map UTF-16 unit index (0-based) -> UTF-8 byte offset (0-based)
  SetLength(MapU16ToU8, length(StrU16)+1);
  for i:= 0 to High(MapU16ToU8) do
    MapU16ToU8[i]:= ByteLen;
  MapU16ToU8[0]:= 0;

  i8:= 1;
  i16:= 0;
  while i8<=ByteLen do
  begin
    CharLen:= MdView_Utf8CharLen(byte(aCode[i8]));
    Inc(i8, CharLen);
    if CharLen=4 then
      Inc(i16, 2)
    else
      Inc(i16, 1);
    if i16<=High(MapU16ToU8) then
      MapU16ToU8[i16]:= i8-1;
    if (CharLen=4) and (i16-1>0) and (i16-1<=High(MapU16ToU8)) then
      // middle of a surrogate pair: map to the end of the char
      MapU16ToU8[i16-1]:= i8-1;
  end;

  // line starts (UTF-8 byte offsets, 0-based) for bucketing tokens per line
  SetLength(LineStarts, 1);
  LineStarts[0]:= 0;
  NLineCount:= 1;
  for i8:= 1 to ByteLen do
    if aCode[i8]=#10 then
    begin
      SetLength(LineStarts, NLineCount+1);
      LineStarts[NLineCount]:= i8; // offset of char AFTER the #10
      Inc(NLineCount);
    end;

  Buf:= TATStringBuffer.Create;
  Buf.SetupSlow(StrU16);
  Client:= nil;

  try
    try
      Client:= TecClientSyntAnalyzer.Create(An, Buf);
    except
      Client:= nil;
    end;

    if Client<>nil then
    try
      // synchronous full parse, fills PublicData.Tokens
      Client.ParseInThread;

      Tokens:= Client.PublicData.Tokens;
      if Tokens<>nil then
        for i:= 0 to Tokens.Count-1 do
        begin
          if not Tokens.IsIndexValid(i) then Continue;
          Token:= Tokens._GetItemPtr(i);
          if Token=nil then Continue;

          St:= Token^.Style;
          if St=nil then Continue;
          if not (St.FormatType in [ftCustomFont, ftFontAttr, ftColor]) then Continue;
          if St.Font=nil then Continue;
          if St.Font.Color=clNone then Continue;

          if (Token^.Range.PointStart.Y<0) then Continue;
          if (Token^.Range.PointEnd.Y<0) then Continue;
          if (Token^.Range.PointEnd.Y<Token^.Range.PointStart.Y) or
            ((Token^.Range.PointEnd.Y=Token^.Range.PointStart.Y) and
             (Token^.Range.PointEnd.X<=Token^.Range.PointStart.X)) then Continue;

          NPosU8:= MapU16ToU8[Client.Buffer.CaretToStr(Token^.Range.PointStart)];
          NEndU8:= MapU16ToU8[Client.Buffer.CaretToStr(Token^.Range.PointEnd)];
          NLenU8:= NEndU8-NPosU8;
          if NLenU8<=0 then Continue;
          Inc(NPosU8); //1-based
          if NEndU8>ByteLen then Continue;
          // a token must stay inside one source line: a token spanning
          // a #10 would paint a newline inside one text run
          if PosEx(#10, aCode, NPosU8)>0 then
            if NPosU8+NLenU8-1>=PosEx(#10, aCode, NPosU8) then Continue;

          // find the line this token starts on
          NLine:= 0;
          while (NLine<NLineCount-1) and (LineStarts[NLine+1]<=NPosU8-1) do
            Inc(NLine);

          if Length(aSegments)<NLine+1 then
            SetLength(aSegments, NLine+1);

          // clip the token to its line end (defensive: even single-line
          // tokens are cut at the #10 so no run can ever carry it)
          if NLine<NLineCount-1 then
            if NPosU8+NLenU8-1>LineStarts[NLine+1] then
              NLenU8:= LineStarts[NLine+1]-(NPosU8-1)-1;
          if NLenU8<=0 then Continue;

          Seg.Text:= Copy(aCode, NPosU8, NLenU8);
          Seg.Color:= St.Font.Color;
          Seg.Styles:= [];
          if St.FormatType in [ftCustomFont, ftFontAttr] then
            Seg.Styles:= St.Font.Style;
          Seg.Pos:= NPosU8;
          Seg.Len:= NLenU8;

          N:= Length(aSegments[NLine]);
          SetLength(aSegments[NLine], N+1);
          aSegments[NLine][N]:= Seg;
        end;

      // lexers do not emit styled tokens for unstyled runs (leading
      // indentation, gaps between tokens): fill those gaps so the
      // segments cover each line byte-for-byte, painted with the
      // default code color by the renderer
      MdView_FillGaps(aCode, LineStarts, aSegments);
    finally
      //free the analyzer in background: its destructor joins the parser
      //thread (polls every ~100 msec), too slow for the UI thread;
      //the buffer goes with it, the client's destructor marks it invalid
      MdView_FreeClientAsync(Client, Buf);
    end;
  except
    //any failure in lexing must not break rendering: plain code lines remain
    SetLength(aSegments, 0);
  end;
end;

function MdView_HighlightCodeBlock(const aInfo: utf8string;
  const aCode: utf8string): TCudaMdLineSegments;
var
  An: TecSyntAnalyzer;
  Segments: TCudaMdLineSegments;
  i: integer;
begin
  if GSection=nil then
    GSection:= TCriticalSection.Create;

  GSection.Enter;
  try
    for i:= 0 to GHighlightCacheCount-1 do
      if GHighlightCache[i].Ok
        and (GHighlightCache[i].Info=aInfo)
        and (GHighlightCache[i].Code=aCode) then
        exit(GHighlightCache[i].Segments); // hits the copy-out in the caller

    SetLength(Segments, 0);
    An:= MdView_FindLexer(aInfo);
    if An<>nil then
      MdView_TokenizeToSegments(An, aCode, Segments);
    //cache also the negative result, to not search for the lexer again
    if GHighlightCacheCount<MdHighlightCacheMax then
      Inc(GHighlightCacheCount);
    GHighlightCache[GHighlightCacheNext].Info:= aInfo;
    GHighlightCache[GHighlightCacheNext].Code:= aCode;
    GHighlightCache[GHighlightCacheNext].Ok:= true;
    GHighlightCache[GHighlightCacheNext].Segments:= Segments;
    GHighlightCacheNext:= (GHighlightCacheNext+1) mod MdHighlightCacheMax;
    Result:= Segments;
  finally
    GSection.Leave;
  end;
end;

{ TCudaMarkdownCodeBlockRenderer }

procedure TCudaMarkdownCodeBlockRenderer.DoRender(aBlock: TMarkdownBlock);
var
  lCode: TMarkdownCodeBlock absolute aBlock;
  lCodeU8: utf8string;
  lLineOfCode: utf8string;
  lSegments: TCudaMdLineSegments;
  lChunks: array of TCudaMdChunk;
  lItem: TLayoutItem;
  lBack: TLayoutItem;
  lLayout: TLayoutData;
  lPad: Integer;
  i, j: integer;
begin
  if not assigned(aBlock) then exit;

  // plain rendering when disabled, or no language tag: upstream's own
  // code-block path (padding band + WrapCodeBlocks/LayoutCharWrapped)
  if (not MdViewCodeSyntaxEnabled) or (lCode.Lang='') then
  begin
    inherited DoRender(aBlock);
    exit;
  end;

  // gather the code text, like TMarkdownCanvasRenderer.RenderTextNode
  // would: children are TMarkdownTextBlock, text resolved the same way
  lCodeU8:= '';
  for i:= 0 to lCode.ChildCount-1 do
    if lCode.Children[i] is TMarkdownTextBlock then
      lCodeU8:= lCodeU8 + ResolveEntitiesText(TMarkdownTextBlock(lCode.Children[i])) + #10;
  // last line is empty after the trailing #10: drop it
  if (lCodeU8<>'') and (lCodeU8[Length(lCodeU8)]=#10) then
    SetLength(lCodeU8, Length(lCodeU8)-1);

  lSegments:= MdView_HighlightCodeBlock(lCode.Lang, lCodeU8);

  // paint lines: background band per first row of the source line, runs
  // via FlushTextRun with per-token lexer colors. A source line wider
  // than the layout is WRAPPED at character boundaries (the chunk list
  // tells where to NewLine), keeping each lexer token its color across
  // the wrap; gap segments (clNone) keep the default code color.
  // Segments never contain #10: a token must not paint a newline inside
  // one FlushTextRun run. The component itself now wraps plain (not
  // highlighted) fenced code the same way, via WrapCodeBlocks.
  SetLength(GLastPaintedRuns, 0);

  // GitHub padding band, exactly like upstream TCanvasMarkdownCodeBlockRenderer
  // .DoRender: a likBackground item spanning MaxWidth, lPad above and below,
  // Indent(lPad) plus the matching reduction of MaxWidth (our chunker and
  // LayoutCharWrapped measure against MaxWidth, so the band's right edge
  // and the code's wrap limit both honor the padding). Skip when lPad=0:
  // upstream does the same (plain rendering, no band).
  lPad:= TMarkdownCanvasRendererAccess(CanvasRenderer).EmPercent(
    CanvasRenderer.CodeBlockPadding);
  lBack:= Nil;
  ParagraphBreak;
  if lPad>0 then
  begin
    lBack:= CreateLayoutItem(likBackground, 0, GetCurrentY);
    lBack.Width:= LayoutData.MaxWidth;
    SetCurrentY(GetCurrentY+lPad);
    Indent(lPad);
    // MaxWidth is a field of FLayout: LayoutData hands out a copy, so the
    // reduced value must be written back via SwapLayout (protected on the
    // canvas renderer, reached through the Access class)
    lLayout:= LayoutData;
    Dec(lLayout.MaxWidth, lPad);
    TMarkdownCanvasRendererAccess(CanvasRenderer).SwapLayout(lLayout);
  end;

  for i:= 0 to CountLines(lCodeU8)-1 do
  begin
    lLineOfCode:= LineN(lCodeU8, i);
    if (Length(lSegments)<=i) or (Length(lSegments[i])=0) then
    begin
      // line beyond the tokenized range, or line without tokens: default
      // code color, still byte-faithful, WRAPPED by the component's own
      // LayoutCharWrapped so long lines stay visible
      lItem:= CreateLayoutItem(
        likBackground,
        TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineX,
        TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineY);
      lItem.Width:= TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.MaxWidth - lItem.X;
      if lLineOfCode<>'' then
      begin
        MdView_DebugCaptureRun(i, lLineOfCode, CanvasRenderer);
        TMarkdownCanvasRendererAccess(CanvasRenderer).LayoutCharWrapped(Canvas,
          lLineOfCode, CanvasRenderer.BaseFontSize, [], '', [fcMono, fcFencedCode], False);
      end;
      NewLine;
      lItem.Height:= TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineY - lItem.Y;
      continue;
    end;

    // background rect for the FIRST row of this line: covers every
    // wrapped row, because Height is finalized after all rows below
    lItem:= CreateLayoutItem(
      likBackground,
      TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineX,
      TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineY);
    lItem.Width:= TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.MaxWidth - lItem.X;

    // paint the line's segments as width-aware chunks: a WrapAfter
    // chunk closes the current row; the rest continues on the next row
    lChunks:= MdView_ChunkSegments(lSegments[i], CanvasRenderer, Canvas);
    for j:= 0 to Length(lChunks)-1 do
    begin
      MdView_DebugCaptureRun(i, lChunks[j].Text, CanvasRenderer);
      TMarkdownCanvasRendererAccess(CanvasRenderer).FlushTextRun(Canvas,
        lChunks[j].Text,
        CanvasRenderer.BaseFontSize, lChunks[j].Styles, '',
        [fcMono, fcFencedCode], False);
      if lChunks[j].Color=clNone then
        TMarkdownCanvasRendererAccess(CanvasRenderer).LayoutItems[
          TMarkdownCanvasRendererAccess(CanvasRenderer).LayoutItems.Count-1].Color:= clNone
      else
        TMarkdownCanvasRendererAccess(CanvasRenderer).LayoutItems[
          TMarkdownCanvasRendererAccess(CanvasRenderer).LayoutItems.Count-1].Color:= lChunks[j].Color;
      if lChunks[j].WrapAfter then
        NewLine;
    end;

    NewLine;
    lItem.Height:= TMarkdownCanvasRendererAccess(CanvasRenderer).Layout.LineY - lItem.Y;
  end;

  if lBack<>Nil then
  begin
    // restore the full-width MaxWidth and the indent, then close the band
    // (upstream order: Inc(MaxWidth), Undent, SetCurrentY+lPad, band height)
    lLayout:= LayoutData;
    Inc(lLayout.MaxWidth, lPad);
    TMarkdownCanvasRendererAccess(CanvasRenderer).SwapLayout(lLayout);
    Undent(lPad);
    SetCurrentY(GetCurrentY+lPad);
    lBack.Height:= GetCurrentY-lBack.Y;
  end;

  ParagraphBreak;
end;

class function TCudaMarkdownCodeBlockRenderer.BlockClass: TMarkdownBlockClass;
begin
  Result:= TMarkdownCodeBlock;
end;


initialization
  // register for the canvas renderer class used by TMarkdownControl:
  // it resolves block renderers through TMarkdownCanvasRenderer
  TCudaMarkdownCodeBlockRenderer.RegisterRenderer(TMarkdownCanvasRenderer);

end.
