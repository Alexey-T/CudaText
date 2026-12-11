(*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at http://mozilla.org/MPL/2.0/.

Copyright (c) Alexey Torgashin
*)
unit proc_dirwatch;
{
Watching of file-changes in folders and single files, issue #6328.

Windows: ReadDirectoryChangesW API, one directory handle per watched
(folder, recursive, notify-filter) combination, all handles bound to one
I/O completion port serviced by a single thread. If the API cannot be used
for some folder (some network shares reject the call, network drive got
disconnected, notify buffer overflowed), watchers with poll fallback
continue by time-stamp polling; watchers without it are dropped (they get
a single DIRWEVENT_ERROR event). Other OSes: polling only.

Option "ui_notif_mode" (user.json) gives the DEFAULT watch mode for
plugins which don't choose one in dirwatch_proc():
  'auto'   - native API + poll fallback (default)
  'native' - native API only, no poll fallback
  'poll'   - no native API at all, time-stamp polling only
The option can be changed at runtime (DirWatchSetMode): watches started
with DIRWMODE_DEFAULT are migrated to the new mode on the fly.

Two kinds of watchers:
- app itself (editor frames): registers filenames via DirWatchSyncAppFiles();
  poll interval for them is DirWatchSetPollInterval(), the app passes
  ui_notif_time*1000 there (live, so option change applies without restart)
- Python plugins: dirwatch_proc() API -> DirWatchAddFolder/DirWatchRemoveByTag;
  each watch has its own params: recursive, notify-filter mask, watch mode
  (DIRWMODE_*), poll interval, single-filename filter

Folder records are keyed by (path, recursive, notify-filter, watch kind):
two watchers of the same folder with different filters, or with different
modes (poll vs native), create two records (on Windows two directory
handles, elsewhere two scans per interval). This is deliberate: the
record's detection runs with exactly the filter and kind its watchers
asked for, so delivery needs no per-request re-check and a degraded
record never serves native-only watchers. Merging records (key by path,
AND/OR per-request filters, per-request kinds) would save the rare
duplicate handle but complicate delivery; not worth it for a first
merge - revisit only if real plugins hit it.

Events are ALWAYS delivered to callbacks in the main thread (Synchronize),
never from the watcher thread itself, and never with locks held. Detection
itself (native API wait and poll scans) always runs in the watcher thread.
}

{$mode objfpc}{$H+}
{$ModeSwitch advancedrecords}

interface

uses
  Classes,
  SysUtils,
  StrUtils,
  syncobjs,
  fgl,
  LazFileUtils;

type
  { TDirWatchInfo }

  TDirWatchInfo = record
    Path: string;        //folder path, with trailing path delimiter
    Filename: string;    //filename without Path; for recursive watches it
                         //contains the relative subpath, e.g. 'sub\file.txt'
    Action: integer;     //DIRWEVENT_*
    Native: boolean;     //event came from native API, not from polling
    IsDir: boolean;      //event is about a folder; best-effort value:
                         //polling knows it for sure, native API doesn't
                         //report it, so it's guessed from file attributes
  end;

  TDirWatchAppEvent = procedure(const AInfo: TDirWatchInfo) of object;
  TDirWatchPluginEvent = procedure(const ACallback, AUserTag: string;
    const AInfo: TDirWatchInfo) of object;

{ Global mode: 'auto'/'native'/'poll'. The app sets it when loading
  options and on every option reload; it can be called at any time:
  watches which were started with DIRWMODE_DEFAULT are migrated to the
  new kind on the fly, watches with an explicit mode are not touched. }
procedure DirWatchSetMode(const AValue: string);

{ Poll interval in msec for app-watched files and app folders in poll
  fallback mode. The app passes ui_notif_time*1000 here, on every
  TAppNotifThread pass, so option changes apply without restart.
  Plugin watches with AIntervalMs=0 use this value too. }
procedure DirWatchSetPollInterval(AMs: integer);

{ True when the native API is possible and allowed (Windows, mode<>'poll'). }
function DirWatchActiveForApp: boolean;

{ State of the watcher, one of DIRWSTATE_*. }
function DirWatchState: integer;

{ Debug info for dirwatch_proc(DIRWATCH_GET_LIST): fills AList with one
  line per watched folder object, then one line per app-watched file.
  Line format is 'key=value;...' with keys:
    kind    'folder' or 'file'
    mode    how the folder is watched: 'native', 'poll', 'dead' (native API
            rejected it and no watcher allows fallback)
    watches kinds of the plugin watches, comma-sep, deduped ('default',
            'native+fallback', 'native', 'poll'); 'none' when no plugin
            watch uses the folder (app files only)
    tags    UserTag of each plugin watch, comma-sep, one entry per watch
            in request order (empty tags are skipped, so the list can be
            shorter than 'n'); chars ';', '=', ',' inside a tag are
            replaced with spaces (they would break the line format and
            the list separator)
    n       number of plugin watches on the folder (folder only)
    appfiles number of app-watched files in the folder (folder only)
    rec     1 when recursive (folder only)
    filter  notify-filter mask, decimal (folder only)
    files   names of the single-file subjects watched on the folder
            object: the filename filters of the plugin watches plus the
            names of the app-watched files, comma-sep, deduped. The key
            is MISSING when some plugin watch has no filename filter,
            i.e. when the whole folder content is watched - so a record
            with 'files' watches ONLY the named files, and a record
            without it watches everything. Chars ';', '=', ',' inside a
            name are replaced with spaces, so exotic names are shown
            mangled (folder only)
    watched 1 when the watcher covers the file (file only)
    path    folder path (with trailing delimiter) for kind='folder',
            full filename for kind='file'; always the LAST field, so paths
            with ';' inside don't break the parsing
  Note: app-watched files are only registered with the watcher when
  DirWatchActiveForApp is true; on non-Windows or with option
  ui_notif_mode='poll' they are polled by the app's notification thread
  instead, so they don't appear in this list (the Python-level helper
  adds them there). }
procedure DirWatchGetList(AList: TStrings);

{ Set callbacks (they run in the main thread). Assign both before watching
  starts. }
procedure DirWatchSetAppCallback(ACallback: TDirWatchAppEvent);
procedure DirWatchSetPluginCallback(ACallback: TDirWatchPluginEvent);

{ Replaces the whole set of app-watched filenames with the given list.
  Called by TAppNotifThread once per pass. Does nothing (except clearing
  the set) when DirWatchActiveForApp is false; AFiles=nil is allowed and
  unregisters everything. }
procedure DirWatchSyncAppFiles(AFiles: TStrings);

{ True when the filename is currently watched by this unit (native mode or
  poll fallback). TAppNotifThread uses it to skip files which are already
  covered by the watcher. }
function DirWatchIsFileWatched(const AFileName: string): boolean;

{ Plugin API: watch folder APath (or a single file, when APath names an
  existing file). ACallback is the full callback string 'module=..;func=..;info=..'
  like timer_proc uses; AUserTag is passed back to the callback.
    ARecursive: watch subfolders too (native API: watch subtree; polling:
    scan recursively). Events then carry relative subpaths in Filename.
    AWatchMode: one of DIRWMODE_DEFAULT / DIRWMODE_NATIVE_FALLBACK /
    DIRWMODE_NATIVE / DIRWMODE_POLL. DEFAULT resolves to the app option
    ui_notif_mode. NATIVE_FALLBACK: native API, degrade to polling when the
    folder rejects it. NATIVE: native only, the watch is dropped (callback
    gets one DIRWEVENT_ERROR event) when the folder rejects it; on
    non-Windows OSes DIRWATCH_START itself returns False. POLL: polling only.
    AIntervalMs: poll interval for the poll fallback, in msec; 0 means
    "use the app interval" (ui_notif_time). Only values>=50 are used.
    ANotifyFilter: DIRWFILTER_* mask; values<=0 mean DEFAULT mask.
  If ACallback already watches something, it is moved to the new params.
  Returns True on success (path exists, limits not hit). }
function DirWatchAddFolder(const APath, ACallback, AUserTag: string;
  ARecursive: boolean;
  AWatchMode: integer;
  AIntervalMs: integer;
  ANotifyFilter: integer): boolean;

{ Plugin API: stop watching by callback string. Returns True if found. }
function DirWatchRemoveByTag(const ACallback: string): boolean;

{ Stop everything, free the thread. Call on app exit. }
procedure DirWatchAppStop;


implementation

uses
  {$ifdef windows}
  Windows,
  {$endif}
  proc_files;


const
  //values must match Python constants DIRWATCH_* in cudatext.py;
  //DIRWATCH_START/STOP/GET_STATE live in proc_py_const.pas (used by
  //formmain_py_api.inc); the rest is private to this unit
  DIRWMODE_DEFAULT         = 0;
    //watch kind is taken from the app option ui_notif_mode
  DIRWMODE_NATIVE_FALLBACK = 1;
    //ReadDirectoryChangesW; degrade to polling when the folder rejects it
  DIRWMODE_NATIVE          = 2;
    //ReadDirectoryChangesW only; error out when the folder rejects it
  DIRWMODE_POLL            = 3;
    //time-stamp polling only

  DIRWSTATE_OFF           = 0;
    //watcher thread not created
  DIRWSTATE_POLL_ONLY     = 1;
    //watching by polling only (non-Windows, or option "ui_notif_mode"="poll")
  DIRWSTATE_NATIVE        = 2;
    //native API handles all currently watched folders
  DIRWSTATE_NATIVE_FALLBACK = 3;
    //native API handles some folders, others run poll fallback

  //event kinds, passed to plugin callbacks
  DIRWEVENT_ADDED    = 0;
  DIRWEVENT_REMOVED  = 1;
  DIRWEVENT_MODIFIED = 2;
  DIRWEVENT_RENAMED  = 3;
    //Windows rename generates 2 records: REMOVED(old name) then RENAMED(new
    //name); polling cannot detect renames at all, it reports them as
    //REMOVED(old)+ADDED(new)
  DIRWEVENT_ERROR    = 4;
    //watch was dropped: native API failed and poll fallback is disabled
    //for this watcher; Filename is ''; this is the last event for the watch

  //notify filter bits for plugin watches; values match Windows API
  //constants FILE_NOTIFY_CHANGE_*, so they can be OR-ed into a mask.
  //Polling fallback can only detect: FILE_NAME, DIR_NAME, SIZE, LAST_WRITE
  //(others need the native API, they are silently ignored by polling)
  DIRWFILTER_FILE_NAME   = $0001; //create/delete/rename of files
  DIRWFILTER_DIR_NAME    = $0002; //create/delete/rename of folders
  DIRWFILTER_ATTRIBUTES  = $0004; //attributes changed (read-only etc)
  DIRWFILTER_SIZE        = $0008;
  DIRWFILTER_LAST_WRITE  = $0010; //saved content
  DIRWFILTER_LAST_ACCESS = $0020; //very noisy, not recommended
  DIRWFILTER_CREATION    = $0040;
  DIRWFILTER_SECURITY    = $0100;
  DIRWFILTER_DEFAULT = DIRWFILTER_FILE_NAME or DIRWFILTER_DIR_NAME or
    DIRWFILTER_ATTRIBUTES or DIRWFILTER_SIZE or
    DIRWFILTER_LAST_WRITE or DIRWFILTER_CREATION;

  cMaxAppFiles = 512;
  cMaxFolders = 1024;
  cMaxRequests = 1024;
  cMaxFilterLength = 1024; //max chars of a filename filter, sanity limit
  cWakeIntervalMs = 250;    //thread wake-up: poll due-check + folder arming
  cMinPollIntervalMs = 50;  //don't allow faster polling
  cCompletionTimeoutMs = 250;
  cDirBuffer = 64*1024;
  cMaxScanDepth = 32;       //recursive poll scan: max subfolder depth
  cZombieTimeoutMs = 5000;  //safety net: free a retired folder even when
                            //its final completion packet never came
  cAppNotifyFilter = DIRWFILTER_FILE_NAME or DIRWFILTER_LAST_WRITE or
    DIRWFILTER_SIZE or DIRWFILTER_CREATION;

{$ifdef windows}
const
  cFileListDirectory = $0001;
  cFileFlagBackupSemantics = $02000000;
  cFileFlagOverlapped = $40000000;
  cFileActionAdded = $00000001;
  cFileActionRemoved = $00000002;
  cFileActionModified = $00000003;
  cFileActionRenamedOld = $00000004;
  cFileActionRenamedNew = $00000005;

type
  //FILE_NOTIFY_INFORMATION, declared locally, FPC's Windows unit
  //does not always expose it
  TWinFileNotifyInfo = record
    NextEntryOffset: DWORD;
    Action: DWORD;
    FileNameLength: DWORD; //in bytes
    FileName: array[0..0] of WideChar;
  end;
  PWinFileNotifyInfo = ^TWinFileNotifyInfo;

//Win API imports are declared locally (with name prefix) to not depend on
//the exact declarations in FPC's Windows unit, which differ between
//FPC versions (e.g. ReadDirectoryChangesW.lpBytesReturned: var vs pointer)
function DirWatchReadChanges(
  hDirectory: THandle;
  lpBuffer: Pointer;
  nBufferLength: DWORD;
  bWatchSubtree: BOOL;
  dwNotifyFilter: DWORD;
  lpBytesReturned: PDWORD;
  lpOverlapped: POverlapped;
  lpCompletionRoutine: Pointer): BOOL; stdcall; external 'kernel32' name 'ReadDirectoryChangesW';

function DirWatchCreateIoPort(
  FileHandle: THandle;
  ExistingCompletionPort: THandle;
  CompletionKey: ULONG_PTR;
  NumberOfConcurrentThreads: DWORD): THandle; stdcall; external 'kernel32' name 'CreateIoCompletionPort';

function DirWatchGetQueuedStatus(
  CompletionPort: THandle;
  var lpNumberOfBytesTransferred: DWORD;
  var lpCompletionKey: ULONG_PTR;
  var lpOverlapped: POverlapped;
  dwMilliseconds: DWORD): BOOL; stdcall; external 'kernel32' name 'GetQueuedCompletionStatus';

function DirWatchCancelIo(hFile: THandle): BOOL; stdcall; external 'kernel32' name 'CancelIo';
function DirWatchCancelIoEx(hFile: THandle; lpOverlapped: POverlapped): BOOL; stdcall; external 'kernel32' name 'CancelIoEx';
{$endif}

type
  //how a folder OBJECT detects changes (several watches can share it);
  //per-watch wishes are TDirWatchRequest.WatchKind
  TFolderWatchMode = (
    fmNative, //ReadDirectoryChangesW is active
    fmPoll,   //time-stamp polling
    fmDead    //native failed and no watcher wants (native-)fallback: dropped
    );

  //per-watch mode. wkDefault is only a marker stored in
  //TDirWatchRequest.WatchKind ("watch was started with DIRWMODE_DEFAULT,
  //follows the app option"); folder objects always hold a resolved kind
  TDirWatchKind = (
    wkDefault,         //marker: follows ui_notif_mode (requests only)
    wkNativeFallback, //native API, degrade to polling when it fails
    wkNative,         //native API only, ERROR event when it fails
    wkPoll            //polling only, native API never tried
    );

  { TDirWatchedFileItem: one app-watched file (editor frames) }

  TDirWatchedFileItem = class
    FileName: string;  //full filename
    NameOnly: string;  //filename without path
    Props: TAppFileProps; //props at last poll pass (poll fallback)
    WasInited: boolean;   //props were captured, first compare done
    Used: boolean;     //for DirWatchSyncAppFiles
  end;

  { TSnapItem }

  TSnapItem = record
    Name: string;      //original-case relative filename
    Size: Int64;
    Age: TDateTime;
    IsDir: boolean;
  end;
  TSnapMap = specialize TFPGMap<string, TSnapItem>;

  { TDirWatchRequest: one plugin watch }

  TDirWatchRequest = class
    Callback: string;      //'module=..;func=..;info=..'
    UserTag: string;
    FilenameFilter: string; //'' = all files
    Recursive: boolean;
    NotifyFilter: integer;  //DIRWFILTER_* mask
    WatchKind: TDirWatchKind; //how this watch wants to detect changes
    IntervalMs: integer;    //0 = use GAppPollIntervalMs
  end;

  { TDirWatchFolder: one watched (path, recursive, filter) combination.
    Several requests and app files can share one folder. }

  TDirWatchFolder = class
    Handle: Int64;         //id for events
    Key: string;           //path + recursive + filter, for lookup
    Path: string;          //folder path with trailing path delimiter
    Recursive: boolean;
    NotifyFilter: integer;
    Kind: TDirWatchKind;   //all watches on this folder object have this kind
    Mode: TFolderWatchMode;
    Arming: boolean;       //thread-side: folder needs initial arming
    {$ifdef windows}
    Zombie: boolean;       //retired from GFolders but not freed yet: thread
                           //may still get a completion packet with its
                           //pointer; freed by the thread after that
    RetiredTick: Int64;    //when it was moved to GZombies, for the
                           //safety-net timeout
    EverNative: boolean;   //was armed natively at least once: freeing must
                           //go through the zombie list, the port may hold
                           //a completion packet with this pointer as key
    {$endif}
    AppFiles: TFPList;     //of TDirWatchedFileItem
    Requests: TFPList;     //of TDirWatchRequest
    Snapshot: TSnapMap;    //for poll of plugin watches
    SnapshotInited: boolean;
    SnapshotFilesOnly: boolean; //last snapshot shape: named files only
                           //(file-only record) or full folder listing -
                           //a shape change must re-capture, not diff
    NextPollTick: Int64;
    {$ifdef windows}
    DirHandle: THandle;    //INVALID_HANDLE_VALUE when not native
    Overlapped: TOverlapped;
    Buffer: array[0..cDirBuffer-1] of byte;
    {$endif}
    constructor Create;
    destructor Destroy; override;
  end;

  { TDirWatchEventObj }

  TDirWatchEventObj = class
    FolderHandle: Int64;
    Info: TDirWatchInfo;
    //for "direct" events, which don't need folder lookup at delivery time
    //(e.g. DIRWEVENT_ERROR: the folder can be freed by then)
    DirectCallback: string;
    DirectUserTag: string;
  end;

  { TDirWatchPluginCall }

  TDirWatchPluginCall = class
    Callback: string;
    UserTag: string;
    Info: TDirWatchInfo;
  end;

  { TDirWatchThread }

  TDirWatchThread = class(TThread)
  private
    FEvents: TFPList; //of TDirWatchEventObj, pending delivery
    procedure DeliverEvents;
    procedure DoPollPass(ANow: Int64);
    procedure ScanFolderSnapshot(AFolder: TDirWatchFolder; ASnap: TSnapMap);
    procedure ScanFilesSnapshot(AFolder: TDirWatchFolder; ASnap: TSnapMap);
    {$ifdef windows}
    procedure ArmFolder(AFolder: TDirWatchFolder);
    procedure HandleNativeResult(AFolder: TDirWatchFolder; ABytes: DWORD);
    {$endif}
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;
  end;

var
  GThread: TDirWatchThread = nil;
  //qualified: Windows unit also declares TCriticalSection (a record for the
  //API CRITICAL_SECTION struct), which shadows the syncobjs class here
  GLock: syncobjs.TCriticalSection = nil;
  GFiles: TFPList = nil;    //of TDirWatchedFileItem
  GFolders: TFPList = nil;  //of TDirWatchFolder
  {$ifdef windows}
  //folders retired from GFolders whose last completion packet may still
  //sit in the port; freed by the watcher thread (only it may free a folder
  //which was ever armed natively, its pointer is the completion key)
  GZombies: TFPList = nil;  //of TDirWatchFolder
  {$endif}
  GNextHandle: Int64 = 1;
  GMode: string = 'auto';
  GAppPollIntervalMs: integer = 2000;
  GStopping: boolean = false;
  GAppCallback: TDirWatchAppEvent = nil;
  GPluginCallback: TDirWatchPluginEvent = nil;
  GStopEvent: TEvent = nil;
  GThreadDone: TEvent = nil;
  GPollOnly: boolean = false;
  GDefaultKind: TDirWatchKind = wkNativeFallback; //resolved ui_notif_mode

{$ifdef windows}
var
  GPort: THandle = 0;
  GPortOk: boolean = false;
{$endif}

{ Helpers }

function RemoveStreamSuffix(const AFileName: string): string;
//copy of AppRemoveWindowsStreamSuffix (not exported by proc_files)
{$ifdef windows}
var
  PosSlash, PosColon: integer;
{$endif}
begin
  Result:= AFileName;
  {$ifdef windows}
  PosSlash:= RPos('\', Result);
  if PosSlash=0 then exit;
  PosColon:= Pos(':', Result, PosSlash);
  if PosColon>0 then
    SetLength(Result, PosColon-1);
  {$endif}
end;

function NormalizeFolderPath(APath: string): string;
//returns folder path with trailing path delimiter.
//correct for all input forms:
//  'c:\dir'  -> 'c:\dir\'
//  'c:\dir\' -> 'c:\dir\'
//  'c:\'     -> 'c:\'
var
  ch: char;
begin
  APath:= RemoveStreamSuffix(APath);
  if APath='' then exit('');
  if not DirectoryExistsUTF8(APath) then exit('');
  //drive roots ('c:\') already end with delimiter, others get one appended
  ch:= APath[Length(APath)];
  if (ch<>'\') and (ch<>'/') then
    APath+= DirectorySeparator;
  Result:= APath;
end;

function FileNameInside(const AFullFileName: string): string;
begin
  Result:= ExtractFileName(RemoveStreamSuffix(AFullFileName));
end;

function FolderKeyOf(const APath: string; ARecursive: boolean;
  AFilter: integer; AKind: TDirWatchKind): string;
begin
  //kind is part of the key: watches with different kinds don't share the
  //folder object (a poll watcher must not receive native events and vice
  //versa; separate poll folders poll separately)
  Result:= APath + #1 + IntToStr(Ord(ARecursive)) + #1 +
    IntToStr(AFilter) + #1 + IntToStr(Ord(AKind));
end;

function FindFolderByKey(const AKey: string): TDirWatchFolder;
var
  i: integer;
begin
  for i:= 0 to GFolders.Count-1 do
  begin
    Result:= TDirWatchFolder(GFolders[i]);
    if Result.Key=AKey then exit;
  end;
  Result:= nil;
end;

function SnapFind(AMap: TSnapMap; const AName: string): integer;
//Index of AName in AMap, -1 when absent. Keys are original-case names,
//so first try the exact key (fast binary search). On Windows filenames
//are case-insensitive and a file can be renamed to another case between
//poll passes ("Foo.txt" -> "foo.txt"): without a case-insensitive retry
//that rename would look like remove+add. The retry is only needed on
//Windows; on case-sensitive filesystems SameFileName is a plain '=' and
//the loop body never runs, so Linux/macOS keep exact-case semantics.
{$ifdef windows}
var
  i: integer;
{$endif}
begin
  Result:= AMap.IndexOf(AName);
  {$ifdef windows}
  if Result<0 then
    for i:= 0 to AMap.Count-1 do
      if SameFileName(AMap.Keys[i], AName) then
        exit(i);
  {$endif}
end;

function HasWildcardChar(const S: string): boolean;
//true when S contains a char which FindFirst() treats as a wildcard
//('*' and '?' on Windows, '*', '?', '[' and the fnmatch escape '\'
//on Unix). A filename filter with such a char cannot be queried with a
//single FindFirst(path+name) - the pattern would match other names too
//or not match at all - so the poll pass must fall back to listing the
//whole folder for such records. On Windows these chars are illegal in
//filenames, so the check only ever fires on Unix exotic names.
var
  i: integer;
begin
  for i:= 1 to Length(S) do
    if S[i] in ['*', '?', '[', '\'] then
      exit(true);
  Result:= false;
end;

function FindFolderByHandle(AHandle: Int64): TDirWatchFolder;
var
  i: integer;
begin
  for i:= 0 to GFolders.Count-1 do
  begin
    Result:= TDirWatchFolder(GFolders[i]);
    if Result.Handle=AHandle then exit;
  end;
  Result:= nil;
end;

function FindFileItem(const AFileName: string): TDirWatchedFileItem;
var
  i: integer;
begin
  for i:= 0 to GFiles.Count-1 do
  begin
    Result:= TDirWatchedFileItem(GFiles[i]);
    if SameFileName(Result.FileName, AFileName) then exit;
  end
  ;
  Result:= nil;
end;

procedure AddEventLocked(AEvents: TFPList; AFolder: TDirWatchFolder;
  const AName: string; AAction: integer; ANative: boolean; AIsDir: boolean);
var
  Obj: TDirWatchEventObj;
begin
  Obj:= TDirWatchEventObj.Create;
  Obj.FolderHandle:= AFolder.Handle;
  Obj.Info.Path:= AFolder.Path;
  Obj.Info.Filename:= AName;
  Obj.Info.Action:= AAction;
  Obj.Info.Native:= ANative;
  Obj.Info.IsDir:= AIsDir;
  AEvents.Add(Obj);
end;

procedure AddDirectEventLocked(AEvents: TFPList;
  const ACallback, AUserTag, APath: string; AAction: integer);
var
  Obj: TDirWatchEventObj;
begin
  Obj:= TDirWatchEventObj.Create;
  Obj.FolderHandle:= 0;
  Obj.DirectCallback:= ACallback;
  Obj.DirectUserTag:= AUserTag;
  Obj.Info.Path:= APath;
  Obj.Info.Filename:= '';
  Obj.Info.Action:= AAction;
  Obj.Info.Native:= false;
  Obj.Info.IsDir:= false;
  AEvents.Add(Obj);
end;

function FileIsDirBestEffort(const AFullName: string): boolean;
begin
  try
    Result:= (FileGetAttr(AFullName) and faDirectory)<>0;
  except
    Result:= false;
  end;
end;

function RequestEffectiveInterval(ARequest: TDirWatchRequest): integer;
begin
  if ARequest.IntervalMs>0 then
    Result:= ARequest.IntervalMs
  else
    Result:= GAppPollIntervalMs;
  if Result<cMinPollIntervalMs then
    Result:= cMinPollIntervalMs;
end;

procedure ScheduleFolderPoll(AFolder: TDirWatchFolder; ANow: Int64);
//compute folder poll interval: min of all requests' intervals and the app
//interval (when app files are watched here); caller holds GLock
var
  i: integer;
  NInterval, NReq: integer;
begin
  NInterval:= MaxInt;
  if AFolder.AppFiles.Count>0 then
    NInterval:= GAppPollIntervalMs;

  for i:= 0 to AFolder.Requests.Count-1 do
  begin
    NReq:= RequestEffectiveInterval(TDirWatchRequest(AFolder.Requests[i]));
    if NReq<NInterval then
      NInterval:= NReq;
  end;

  if NInterval=MaxInt then
    NInterval:= GAppPollIntervalMs;
  if NInterval<cMinPollIntervalMs then
    NInterval:= cMinPollIntervalMs;

  AFolder.NextPollTick:= ANow + NInterval;
end;

{$ifdef windows}
procedure RetireFolderNative(AFolder: TDirWatchFolder); forward;
{$endif}

procedure RemoveFolderIfUnused(AFolder: TDirWatchFolder);
begin
  if AFolder=nil then exit;
  if AFolder.AppFiles.Count>0 then exit;
  if AFolder.Requests.Count>0 then exit;
  {$ifdef windows}
  if AFolder.Zombie then exit; //already retired
  if AFolder.EverNative then
  begin
    //folder was armed natively (even if the handle is closed by now):
    //the port may still hold a completion packet with this pointer as
    //key. Don't free it here (main thread!): retire it, the watcher
    //thread frees it when the packet is consumed
    RetireFolderNative(AFolder);
    exit;
  end;
  {$endif}
  GFolders.Remove(AFolder);
  AFolder.Free;
end;

{$ifdef windows}
procedure RetireFolderNative(AFolder: TDirWatchFolder);
//detaches a folder from watching without freeing it: cancels the pending
//read (CancelIoEx completes it with a fixed packet), closes the handle.
//The object stays alive in GZombies, because the thread may still get its
//last completion packet (the pointer is the completion key); the thread
//frees it after consuming that packet. Caller holds GLock.
begin
  if AFolder.DirHandle<>INVALID_HANDLE_VALUE then
  begin
    DirWatchCancelIoEx(AFolder.DirHandle, nil);
    CloseHandle(AFolder.DirHandle);
    AFolder.DirHandle:= INVALID_HANDLE_VALUE;
  end;
  AFolder.Arming:= false;
  AFolder.Zombie:= true;
  AFolder.RetiredTick:= GetTickCount64();
  GFolders.Remove(AFolder);
  GZombies.Add(AFolder);
end;

procedure DetachFolderNative(AFolder: TDirWatchFolder);
//closes the native handle of the folder (if any), stops arming.
//Caller holds GLock.
begin
  if AFolder.DirHandle<>INVALID_HANDLE_VALUE then
  begin
    DirWatchCancelIoEx(AFolder.DirHandle, nil);
    CloseHandle(AFolder.DirHandle);
    AFolder.DirHandle:= INVALID_HANDLE_VALUE;
  end;
  AFolder.Arming:= false;
end;

procedure DropWatchers(AFolder: TDirWatchFolder; AEvents: TFPList;
  AOnlyKind: TDirWatchKind);
//drops plugin watchers (all of them, or only those of AOnlyKind) with a
//DIRWEVENT_ERROR event per watcher. Caller holds GLock.
var
  i: integer;
  Request: TDirWatchRequest;
begin
  for i:= AFolder.Requests.Count-1 downto 0 do
  begin
    Request:= TDirWatchRequest(AFolder.Requests[i]);
    if (AOnlyKind<>wkNative) or (Request.WatchKind=wkNative) then
    begin
      if AEvents<>nil then
        AddDirectEventLocked(AEvents, Request.Callback, Request.UserTag,
          AFolder.Path, DIRWEVENT_ERROR);
      AFolder.Requests.Delete(i);
      Request.Free;
    end;
  end;
end;

procedure DegradeFolder(AFolder: TDirWatchFolder; AEvents: TFPList);
//native API failed for the folder: degrade it to polling when at least
//one watcher (or an app file) allows the fallback, else drop it.
//Caller holds GLock. Runs in the watcher thread (ArmFolder/HandleNativeResult)
//or in the main thread (TryFolderNative before the folder was armed):
//when the folder had a native handle, it must NOT be freed here directly,
//the thread may still get its completion packet (pointer key) - the
//object is retired to GZombies when the last watcher is gone.
var
  bAnyFallback: boolean;
begin
  DetachFolderNative(AFolder);

  //app files always use poll fallback here: global mode 'native' is
  //handled by TAppNotifThread (it polls files not covered by this unit).
  //By the folder keying, all plugin watches on this object share its Kind:
  //wkNativeFallback folders (and app-file folders, which are
  //wkNativeFallback-keyed) degrade to polling, wkNative folders are dead.
  bAnyFallback:= (AFolder.Kind=wkNativeFallback);

  if bAnyFallback then
  begin
    //no wkNative watchers can be here: nothing to drop, keep polling
    AFolder.Mode:= TFolderWatchMode.fmPoll;
    AFolder.SnapshotInited:= false; //first poll pass captures silently
  end
  else
  begin
    //no watcher allows the fallback: drop all with ERROR events
    DropWatchers(AFolder, AEvents, wkNative); //drops all: none is wkNative
    AFolder.Mode:= TFolderWatchMode.fmDead;
  end;
end;
{$endif}

{ TDirWatchFolder }

constructor TDirWatchFolder.Create;
begin
  inherited Create;
  Handle:= 0;
  Key:= '';
  Path:= '';
  Recursive:= false;
  NotifyFilter:= DIRWFILTER_DEFAULT;
  Mode:= TFolderWatchMode.fmPoll;
  Arming:= false;
  {$ifdef windows}
  Zombie:= false;
  RetiredTick:= 0;
  EverNative:= false;
  {$endif}
  AppFiles:= TFPList.Create;
  Requests:= TFPList.Create;
  Snapshot:= TSnapMap.Create;
  SnapshotInited:= false;
  NextPollTick:= 0;
  {$ifdef windows}
  DirHandle:= INVALID_HANDLE_VALUE;
  {$endif}
end;

destructor TDirWatchFolder.Destroy;
var
  i: integer;
begin
  {$ifdef windows}
  if DirHandle<>INVALID_HANDLE_VALUE then
  begin
    //thread is already stopped here (or folder was never armed), so
    //CancelIoEx from another thread is safe (CancelIo would not be:
    //it only cancels I/O issued by the *calling* thread)
    DirWatchCancelIoEx(DirHandle, nil);
    CloseHandle(DirHandle);
    DirHandle:= INVALID_HANDLE_VALUE;
  end;
  {$endif}
  for i:= 0 to Requests.Count-1 do
    TObject(Requests[i]).Free;
  FreeAndNil(Requests);
  FreeAndNil(Snapshot);
  FreeAndNil(AppFiles);
  inherited Destroy;
end;

{ TDirWatchThread }

constructor TDirWatchThread.Create;
begin
  inherited Create(false);
  FreeOnTerminate:= false;
  FEvents:= TFPList.Create;
end;

destructor TDirWatchThread.Destroy;
var
  i: integer;
begin
  if FEvents<>nil then
  begin
    for i:= 0 to FEvents.Count-1 do
      TObject(FEvents[i]).Free;
    FreeAndNil(FEvents);
  end;
  inherited Destroy;
end;

{$ifdef windows}
procedure TDirWatchThread.ArmFolder(AFolder: TDirWatchFolder);
var
  NRes: BOOL;
begin
  if AFolder.Mode<>TFolderWatchMode.fmNative then exit;
  if AFolder.DirHandle=INVALID_HANDLE_VALUE then exit;

  FillChar(AFolder.Overlapped, SizeOf(AFolder.Overlapped), 0);
  NRes:= DirWatchReadChanges(
    AFolder.DirHandle,
    @AFolder.Buffer[0],
    SizeOf(AFolder.Buffer),
    AFolder.Recursive,
    DWORD(AFolder.NotifyFilter),
    nil{bytes returned by completion port},
    @AFolder.Overlapped,
    nil{no completion callback: port is used});
  if not NRes then
  begin
    //cannot arm (e.g. dir handle invalidated, network share went offline):
    //degrade this folder (fires ERROR events for no-fallback watchers)
    DegradeFolder(AFolder, FEvents);
  end;
end;

procedure TDirWatchThread.HandleNativeResult(AFolder: TDirWatchFolder; ABytes: DWORD);
var
  P: PWinFileNotifyInfo;
  W: UnicodeString;
  SName: string;
  NAction: integer;
  NOffset: DWORD;
  bIsDir: boolean;
begin
  W:= ''; //init managed local: it reaches SetLength before assignment
  if ABytes=0 then
  begin
    //ERROR_NOTIFY_ENUM_DIR: buffer overflowed, events were lost.
    //degrade folder (fires ERROR events for no-fallback watchers)
    DegradeFolder(AFolder, FEvents);
    exit;
  end;

  P:= @AFolder.Buffer[0];
  repeat
    SetLength(W, P^.FileNameLength div 2);
    if Length(W)>0 then
      Move(P^.FileName[0], PWideChar(W)^, P^.FileNameLength);
    SName:= UTF8Encode(W);

    case P^.Action of
      cFileActionAdded:
        NAction:= DIRWEVENT_ADDED;
      cFileActionRemoved:
        NAction:= DIRWEVENT_REMOVED;
      cFileActionModified:
        NAction:= DIRWEVENT_MODIFIED;
      cFileActionRenamedOld:
        NAction:= DIRWEVENT_REMOVED;
      cFileActionRenamedNew:
        NAction:= DIRWEVENT_RENAMED;
      else
        NAction:= -1;
    end;
    if NAction>=0 then
    begin
      //ReadDirectoryChangesW does not say if the name is a folder:
      //best-effort guess from current attributes
      bIsDir:= FileIsDirBestEffort(AFolder.Path+SName);
      AddEventLocked(FEvents, AFolder, SName, NAction, true, bIsDir);
    end;

    NOffset:= P^.NextEntryOffset;
    if NOffset=0 then break;
    P:= PWinFileNotifyInfo(PByte(P)+NOffset);
  until false;

  ArmFolder(AFolder);
end;
{$endif}

procedure TDirWatchThread.ScanFolderSnapshot(AFolder: TDirWatchFolder; ASnap: TSnapMap);
//fills ASnap with the folder listing (relative names -> props).
//Non-recursive watches list only the direct content; recursive watches
//list the whole subtree. Caller holds GLock; runs in watcher thread.

  procedure ScanLevel(const ARel: string; ADepth: integer);
  var
    Rec: TSearchRec;
    Item: TSnapItem;
    RelName: string;
  begin
    if ADepth>cMaxScanDepth then exit;
    if FindFirst(AFolder.Path+ARel+AllFilesMask, faAnyFile, Rec)=0 then
    try
      repeat
        if (Rec.Name='.') or (Rec.Name='..') then Continue;
        RelName:= ARel+Rec.Name;
        Item.Name:= RelName;
        Item.Size:= Rec.Size;
        Item.Age:= Rec.TimeStamp;
        Item.IsDir:= (Rec.Attr and faDirectory)<>0;
        //key keeps the original case: case-only renames must be visible
        //in the diff, and on case-sensitive filesystems two names which
        //differ only by case are two different files (a lowercased key
        //would collide them)
        ASnap.Add(RelName, Item);
        if Item.IsDir and AFolder.Recursive then
          ScanLevel(RelName+DirectorySeparator, ADepth+1);
      until FindNext(Rec)<>0;
    finally
      SysUtils.FindClose(Rec); //qualified: Windows unit also has FindClose(handle)
    end;
  end;

begin
  ScanLevel('', 0);
end;

procedure TDirWatchThread.ScanFilesSnapshot(AFolder: TDirWatchFolder; ASnap: TSnapMap);
//fills ASnap for a "file-only" folder record (every plugin watch on it
//has a filename filter, i.e. the record's GET_LIST line carries the
//'files' key): queries each watched filename with a single
//FindFirst(Folder+Name), no folder listing - the cost is one query per
//watched file instead of the whole folder content. Same STRATEGY as
//the app's own polling of its opened files (ui_notif_mode='poll': one
//targeted query per watched file, never a folder listing) but NOT the
//same Windows API, and the two differ in metadata freshness: the app
//stats each file with CreateFileW+GetFileInformationByHandle
//(TAppFileProps.Init in proc_files.pas - deliberately, to get
//size/mtime even for a file being updated and not yet closed, like
//Notepad++), while this snapshot reads the DIRECTORY ENTRY (FindFirst),
//where size/mtime of such a file can lag until the writer closes or
//flushes it; on non-Windows the app's poll uses FindFirst too, so
//there both are literally the same query. For the diff this only
//delays MODIFIED of a file which is being written right now (the entry
//catches up on the writer's close); existence - ADDED/REMOVED - is
//never affected, the directory entry is there the moment the name is.
//FindFirst returns the on-disk spelling of the name, so the case-only
//rename detection of the snapshot diff works exactly like with the
//folder listing. Absent files are simply not added: the diff reports
//REMOVED for them. Caller holds GLock; runs in watcher thread.
var
  j, k: integer;
  Rec: TSearchRec;
  Item: TSnapItem;
  SName: string;
  bDup: boolean;
begin
  for j:= 0 to AFolder.Requests.Count-1 do
  begin
    SName:= TDirWatchRequest(AFolder.Requests[j]).FilenameFilter;
    if SName='' then Continue; //paranoia: the caller checked all filters
    //several watches can name the same file (case-insensitively on
    //Windows): query it once
    bDup:= false;
    for k:= 0 to ASnap.Count-1 do
      if SameFileName(ASnap.Keys[k], SName) then
      begin
        bDup:= true;
        break;
      end;
    if bDup then Continue;

    if FindFirst(AFolder.Path+SName, faAnyFile, Rec)=0 then
    try
      Item.Name:= Rec.Name; //on-disk spelling: case-renames stay visible
      Item.Size:= Rec.Size;
      Item.Age:= Rec.TimeStamp;
      Item.IsDir:= (Rec.Attr and faDirectory)<>0;
      ASnap.Add(Rec.Name, Item);
    finally
      SysUtils.FindClose(Rec); //qualified: Windows unit also has FindClose(handle)
    end;
  end;
end;

procedure TDirWatchThread.DoPollPass(ANow: Int64);
//poll pass for all folders in fmPoll mode; caller holds GLock.
//Each folder is polled only when its next-due tick has come, so per-watch
//intervals are respected.
var
  i, j: integer;
  Folder: TDirWatchFolder;
  FileItem: TDirWatchedFileItem;
  Props: TAppFileProps;
  NAction: integer;
  SnapNew: TSnapMap;
  Item: TSnapItem;
  Key: string;
  NIdx: integer;
  bNameEvents, bModEvents: boolean;
  bFilesOnly: boolean;
begin
  for i:= 0 to GFolders.Count-1 do
  begin
    Folder:= TDirWatchFolder(GFolders[i]);
    if Folder.Mode<>TFolderWatchMode.fmPoll then Continue;
    if Folder.NextPollTick>ANow then Continue;
    ScheduleFolderPoll(Folder, ANow);

    //app-watched files: compare props of each single file
    //(no folder listing needed)
    for j:= 0 to Folder.AppFiles.Count-1 do
    begin
      FileItem:= TDirWatchedFileItem(Folder.AppFiles[j]);
      Props.Init(FileItem.FileName);
      if not FileItem.WasInited then
      begin
        //first poll pass for this file: only capture props, so the
        //current state is not reported as an event
        FileItem.WasInited:= true;
        FileItem.Props:= Props;
        Continue;
      end;
      if FileItem.Props=Props then Continue;

      if Props.Exists and not FileItem.Props.Exists then
        NAction:= DIRWEVENT_ADDED
      else
      if not Props.Exists and FileItem.Props.Exists then
        NAction:= DIRWEVENT_REMOVED
      else
        NAction:= DIRWEVENT_MODIFIED;
      FileItem.Props:= Props;
      AddEventLocked(FEvents, Folder, FileItem.NameOnly, NAction, false, false);
    end;

    //plugin watches: diff the whole folder snapshot.
    //Polling can only detect name and size/mtime changes, so events are
    //generated only for filter bits it can honor.
    if Folder.Requests.Count=0 then Continue;
    bNameEvents:= (Folder.NotifyFilter and
      (DIRWFILTER_FILE_NAME or DIRWFILTER_DIR_NAME))<>0;
    bModEvents:= (Folder.NotifyFilter and
      (DIRWFILTER_SIZE or DIRWFILTER_LAST_WRITE))<>0;
    if not (bNameEvents or bModEvents) then Continue;

    //file-only records (every plugin watch has a filename filter - the
    //same condition GET_LIST uses to add the 'files' key): scan only the
    //watched names, one FindFirst per file, no folder listing. A name
    //with a wildcard char cannot be queried this way (FindFirst would
    //treat it as a mask): full listing for such records
    bFilesOnly:= true;
    for j:= 0 to Folder.Requests.Count-1 do
    begin
      Key:= TDirWatchRequest(Folder.Requests[j]).FilenameFilter;
      if (Key='') or HasWildcardChar(Key) then
      begin
        bFilesOnly:= false;
        break;
      end;
    end;

    SnapNew:= TSnapMap.Create;
    try
      if bFilesOnly then
        ScanFilesSnapshot(Folder, SnapNew)
      else
        ScanFolderSnapshot(Folder, SnapNew);

      if (not Folder.SnapshotInited) or
         (Folder.SnapshotFilesOnly<>bFilesOnly) then
      begin
        //first poll pass, or the snapshot shape changed (file-only <->
        //whole folder, e.g. a filterless watch joined a file-only
        //record): diffing different-shape snapshots would report a
        //storm of ADDED/REMOVED events for the untouched files -
        //re-capture silently instead
        Folder.Snapshot.Clear;
        for j:= 0 to SnapNew.Count-1 do
          Folder.Snapshot.Add(SnapNew.Keys[j], SnapNew.Data[j]);
        Folder.SnapshotInited:= true;
        Folder.SnapshotFilesOnly:= bFilesOnly;
      end
      else
      begin
        //report new files/folders
        if bNameEvents then
          for j:= 0 to SnapNew.Count-1 do
          begin
            Item:= SnapNew.Data[j];
            if SnapFind(Folder.Snapshot, SnapNew.Keys[j])<0 then
              AddEventLocked(FEvents, Folder, Item.Name,
                DIRWEVENT_ADDED, false, Item.IsDir);
          end;
        //report changed files (polling cannot detect changed folders)
        if bModEvents then
          for j:= 0 to SnapNew.Count-1 do
          begin
            Key:= SnapNew.Keys[j];
            Item:= SnapNew.Data[j];
            NIdx:= SnapFind(Folder.Snapshot, Key);
            if NIdx>=0 then
              if (Folder.Snapshot.Data[NIdx].Size<>Item.Size) or
                 (Folder.Snapshot.Data[NIdx].Age<>Item.Age) then
                AddEventLocked(FEvents, Folder, Item.Name,
                  DIRWEVENT_MODIFIED, false, Item.IsDir);
          end;
        {$ifdef windows}
        //report case-only renames (case-insensitive filesystem): the file
        //still exists under another spelling of the same name, so the
        //added/removed diffs see nothing; report it like the native API
        //does. A content save after the case rename would take the
        //MODIFIED branch above; the new spelling is picked up by the
        //snapshot swap below either way, so the correction is never lost.
        if bNameEvents then
          for j:= 0 to SnapNew.Count-1 do
          begin
            Item:= SnapNew.Data[j];
            NIdx:= SnapFind(Folder.Snapshot, SnapNew.Keys[j]);
            if (NIdx>=0) and (Folder.Snapshot.Data[NIdx].Name<>Item.Name) then
              AddEventLocked(FEvents, Folder, Item.Name,
                DIRWEVENT_RENAMED, false, Item.IsDir);
          end;
        {$endif}
        //report deleted files/folders
        if bNameEvents then
          for j:= 0 to Folder.Snapshot.Count-1 do
            if SnapFind(SnapNew, Folder.Snapshot.Keys[j])<0 then
              AddEventLocked(FEvents, Folder, Folder.Snapshot.Data[j].Name,
                DIRWEVENT_REMOVED, false, Folder.Snapshot.Data[j].IsDir);

        Folder.Snapshot.Clear;
        for j:= 0 to SnapNew.Count-1 do
          Folder.Snapshot.Add(SnapNew.Keys[j], SnapNew.Data[j]);
      end;
    finally
      FreeAndNil(SnapNew);
    end;
  end;
end;

procedure TDirWatchThread.DeliverEvents;
var
  i, j: integer;
  Obj: TDirWatchEventObj;
  Folder: TDirWatchFolder;
  FileItem: TDirWatchedFileItem;
  Request: TDirWatchRequest;
  AppInfos: TFPList;    //of TDirWatchEventObj (copies)
  PluginCalls: TFPList; //of TDirWatchPluginCall
  Call: TDirWatchPluginCall;
  bMatch: boolean;
begin
  //runs in the MAIN thread (Synchronize); callbacks run with no locks held
  AppInfos:= TFPList.Create;
  PluginCalls:= nil;
  try
    GLock.Enter;
    try
      for i:= 0 to FEvents.Count-1 do
      begin
        Obj:= TDirWatchEventObj(FEvents[i]);

        //direct events (e.g. ERROR of dropped watchers): no folder lookup
        if Obj.DirectCallback<>'' then
        begin
          if PluginCalls=nil then
            PluginCalls:= TFPList.Create;
          Call:= TDirWatchPluginCall.Create;
          Call.Callback:= Obj.DirectCallback;
          Call.UserTag:= Obj.DirectUserTag;
          Call.Info:= Obj.Info;
          PluginCalls.Add(Call);
          Continue;
        end;

        Folder:= FindFolderByHandle(Obj.FolderHandle);
        if Folder=nil then Continue;

        //app files: only events matching a watched filename
        for j:= 0 to Folder.AppFiles.Count-1 do
        begin
          FileItem:= TDirWatchedFileItem(Folder.AppFiles[j]);
          if SameFileName(FileItem.NameOnly, Obj.Info.Filename) then
          begin
            AppInfos.Add(TDirWatchEventObj.Create);
            TDirWatchEventObj(AppInfos[AppInfos.Count-1]).Info:= Obj.Info;
            Break;
          end;
        end;

        //plugin watches: one call per matching request.
        //NOTE: events are routed to requests WITHOUT re-checking
        //Request.NotifyFilter. That is correct ONLY because the folder
        //record key includes the notify filter (FolderKeyOf): a request
        //can only sit on a record whose detection ran with exactly its
        //own filter, so nothing filtered-out can arrive here. If the
        //keying ever changes (e.g. one record per path with filters
        //AND-ed), re-checking the filter here becomes MANDATORY
        for j:= 0 to Folder.Requests.Count-1 do
        begin
          Request:= TDirWatchRequest(Folder.Requests[j]);
          if Request.FilenameFilter='' then
            bMatch:= true
          else
            bMatch:= SameFileName(Request.FilenameFilter, Obj.Info.Filename);
          if not bMatch then Continue;

          if PluginCalls=nil then
            PluginCalls:= TFPList.Create;
          Call:= TDirWatchPluginCall.Create;
          Call.Callback:= Request.Callback;
          Call.UserTag:= Request.UserTag;
          Call.Info:= Obj.Info;
          PluginCalls.Add(Call);
        end;
      end;

      for i:= 0 to FEvents.Count-1 do
        TObject(FEvents[i]).Free;
      FEvents.Clear;
    finally
      GLock.Leave;
    end;

    //deliver, lock released
    if Assigned(GAppCallback) then
      for i:= 0 to AppInfos.Count-1 do
        GAppCallback(TDirWatchEventObj(AppInfos[i]).Info);

    if PluginCalls<>nil then
    begin
      if Assigned(GPluginCallback) then
        for i:= 0 to PluginCalls.Count-1 do
        begin
          Call:= TDirWatchPluginCall(PluginCalls[i]);
          GPluginCallback(Call.Callback, Call.UserTag, Call.Info);
        end;
      for i:= 0 to PluginCalls.Count-1 do
        TObject(PluginCalls[i]).Free;
      FreeAndNil(PluginCalls);
    end;
  finally
    for i:= 0 to AppInfos.Count-1 do
      TObject(AppInfos[i]).Free;
    AppInfos.Free;
  end;
end;

procedure TDirWatchThread.Execute;
{$ifdef windows}
var
  NBytes: DWORD;
  PKey: ULONG_PTR;
  POver: POverlapped;
  Folder: TDirWatchFolder;
  i: integer;
{$endif}
var
  NTick: Int64;
  bHasEvents: boolean;
  {$ifdef windows}
  bOkVal: boolean;
  {$endif}
begin
  {$ifdef windows}
  //GetQueuedCompletionStatus takes them by var: init to silence the
  //'does not seem to be initialized' hints
  NBytes:= 0;
  PKey:= 0;
  POver:= nil;
  {$endif}
  while not Terminated do
  begin
    if GStopEvent.WaitFor(0)=wrSignaled then break;

    bHasEvents:= false;
    {$ifdef windows}
    bOkVal:= false;
    {$endif}

    {$ifdef windows}
    if GPort<>0 then
      bOkVal:= DirWatchGetQueuedStatus(GPort, NBytes, PKey, POver, cCompletionTimeoutMs)
    else
    {$endif}
      GStopEvent.WaitFor(cWakeIntervalMs);

    if Terminated then break;

    NTick:= GetTickCount64();

    GLock.Enter;
    try
      {$ifdef windows}
      //arm folders which were added since the last pass
      for i:= 0 to GFolders.Count-1 do
      begin
        Folder:= TDirWatchFolder(GFolders[i]);
        if Folder.Arming then
        begin
          Folder.Arming:= false;
          ArmFolder(Folder);
        end;
      end;

      if bOkVal then
      begin
        Folder:= TDirWatchFolder(PKey);
        //the pointer is the completion key: it is valid, because folder
        //objects which were watched natively are freed ONLY here (thread
        //side), never by the main thread; a retired object sits in
        //GZombies with Zombie=true until this loop frees it
        if Folder.Zombie then
        begin
          //late completion packet for a retired folder: drop it, free
          //the object (its watchers are gone, nobody to deliver to)
          GZombies.Remove(Folder);
          Folder.Free;
        end
        else
        if FindFolderByHandle(Folder.Handle)<>nil then
          HandleNativeResult(Folder, NBytes);
      end;

      //free retired folders whose last completion packet was consumed
      //(or which never had one pending). CancelIoEx above already made
      //the kernel complete any pending read with a fixed packet, so by
      //now every retired folder has had exactly one final packet; the
      //ones consumed above are already freed, the rest is freed here
      for i:= GZombies.Count-1 downto 0 do
      begin
        Folder:= TDirWatchFolder(GZombies[i]);
        if NTick-Folder.RetiredTick>=cZombieTimeoutMs then
        begin
          //safety net: packet was lost (should not happen); don't leak
          GZombies.Delete(i);
          Folder.Free;
        end;
      end;
      {$endif}

      DoPollPass(NTick);
      bHasEvents:= FEvents.Count>0;
    finally
      GLock.Leave;
    end;

    if bHasEvents then
      Synchronize(@DeliverEvents);
  end;

  if GThreadDone<>nil then
    GThreadDone.SetEvent;
end;

{ Public API }

procedure MigrateDefaultWatches(ANewKind: TDirWatchKind); forward;

procedure DirWatchSetMode(const AValue: string);
//AValue is the app option ui_notif_mode: 'auto'/'native'/'poll'.
//It is only the DEFAULT for watches which pass DIRWMODE_DEFAULT; a
//plugin can always override it per watch, whatever the option says.
//Can be called at any time: watches which depend on the option are
//migrated to the new kind, the rest keep their explicit mode.
{$ifdef windows}
var
  NOldKind: TDirWatchKind;
{$endif}
begin
  {$ifdef windows}
  if GMode=AValue then exit;
  NOldKind:= GDefaultKind;
  {$endif}
  GMode:= AValue;
  {$ifdef windows}
  GPollOnly:= (GMode='poll');
  if GMode='native' then
    GDefaultKind:= wkNative
  else if GMode='poll' then
    GDefaultKind:= wkPoll
  else
    GDefaultKind:= wkNativeFallback; //'auto' and wrong values

  if (NOldKind<>GDefaultKind) and (GThread<>nil) then
  begin
    GLock.Enter;
    try
      if not GStopping then
        MigrateDefaultWatches(GDefaultKind);
    finally
      GLock.Leave;
    end;
  end;
  {$else}
  GPollOnly:= true;
  GDefaultKind:= wkPoll; //no native API on this OS
  {$endif}
end;

procedure DirWatchSetPollInterval(AMs: integer);
begin
  if AMs<cMinPollIntervalMs then
    AMs:= cMinPollIntervalMs;
  GAppPollIntervalMs:= AMs;
end;

function DirWatchActiveForApp: boolean;
begin
  {$ifdef windows}
  Result:= not GPollOnly;
  {$else}
  Result:= false;
  {$endif}
end;

function DirWatchState: integer;
var
  i: integer;
  bNative, bPoll: boolean;
begin
  if not DirWatchActiveForApp then
  begin
    if (GThread<>nil) and (GFolders.Count>0) then
      Result:= DIRWSTATE_POLL_ONLY
    else
      Result:= DIRWSTATE_OFF;
    exit;
  end;

  GLock.Enter;
  try
    if GThread=nil then
      exit(DIRWSTATE_OFF);
    if GFolders.Count=0 then
      //live thread with nothing watched yet: not a polling engine,
      //don't report POLL_ONLY (it would look like mode "poll")
      exit(DIRWSTATE_OFF);

    bNative:= false;
    bPoll:= false;
    for i:= 0 to GFolders.Count-1 do
      case TDirWatchFolder(GFolders[i]).Mode of
        TFolderWatchMode.fmNative:
          bNative:= true;
        TFolderWatchMode.fmPoll:
          bPoll:= true;
        else;
      end;

    if bNative and bPoll then
      exit(DIRWSTATE_NATIVE_FALLBACK);
    if bNative then
      exit(DIRWSTATE_NATIVE);
    exit(DIRWSTATE_POLL_ONLY);
  finally
    GLock.Leave;
  end;
end;

procedure DirWatchGetList(AList: TStrings);
var
  i: integer;
  S, SLine: string;
  Folder: TDirWatchFolder;
  FileItem: TDirWatchedFileItem;

  function ModeToStr(M: TFolderWatchMode): string;
  begin
    case M of
      TFolderWatchMode.fmNative: Result:= 'native';
      TFolderWatchMode.fmPoll: Result:= 'poll';
      else Result:= 'dead';
    end;
  end;

  function KindToStr(K: TDirWatchKind): string;
  begin
    case K of
      wkDefault: Result:= 'default';
      wkNativeFallback: Result:= 'native+fallback';
      wkNative: Result:= 'native';
      else Result:= 'poll';
    end;
  end;

  function FolderKindsToStr(AFolder: TDirWatchFolder): string;
  //kinds of the plugin watches on this folder object, comma-sep, deduped;
  //'none' when no plugin watch uses it (app files only) - 'mode' and
  //'appfiles' already tell how such folders are watched
  var
    j: integer;
    S: string;
  begin
    Result:= '';
    for j:= 0 to AFolder.Requests.Count-1 do
    begin
      S:= KindToStr(TDirWatchRequest(AFolder.Requests[j]).WatchKind);
      //dedupe by whole token: a bare Pos() would find 'native' inside
      //'native+fallback' (not reachable today, the folder kind is part
      //of the record key, but the exact check costs nothing)
      if (Result='') or (Pos(','+S+',', ','+Result+',')=0) then
      begin
        if Result<>'' then
          Result:= Result+',';
        Result:= Result+S;
      end;
    end;
    if Result='' then
      Result:= 'none';
  end;

  function FolderTagsToStr(AFolder: TDirWatchFolder): string;
  //UserTag values of the plugin watches on this folder object, comma-sep,
  //one entry per watch in request order (empty tags are skipped, so the
  //list can be shorter than 'n' - 'watches' is deduped and cannot be
  //aligned with it); ';' and '=' are replaced (they would break the
  //key=value;line format), ',' separates tags so it is replaced too
  var
    j, k: integer;
    S: string;
  begin
    Result:= '';
    for j:= 0 to AFolder.Requests.Count-1 do
    begin
      S:= TDirWatchRequest(AFolder.Requests[j]).UserTag;
      if S='' then Continue;
      for k:= Length(S) downto 1 do
        if S[k] in [';', '=', ','] then
          S[k]:= ' ';
      if Result<>'' then
        Result:= Result+',';
      Result:= Result+S;
    end;
  end;

  function FolderFilesToStr(AFolder: TDirWatchFolder): string;
  //names of the single-file subjects watched on this folder object: the
  //filename filters of the plugin watches plus the app-watched filenames.
  //Returns '' when some plugin watch has NO filename filter - the whole
  //folder content is watched then, and the caller omits the 'files' key,
  //so the key's presence alone answers "whole folder or only some files"
  var
    j: integer;
    SToken: string;

    procedure AddToken(const AName: string);
    var
      //for-loop counters must be local to the routine owning the loop:
      //an outer-routine variable is an 'Illegal counter variable' error
      k: integer;
    begin
      if AName='' then exit;
      //';', '=' and ',' would break the 'key=value;' line and the list
      //separator - replaced with spaces (the name is mangled then, but
      //'files' is debug info; the kind='file' lines carry app-file names
      //exactly)
      SToken:= AName;
      for k:= Length(SToken) downto 1 do
        if SToken[k] in [';', '=', ','] then
          SToken[k]:= ' ';
      //dedupe by whole token: a bare Pos() would find 'a.txt' inside
      //'a.txt.bak'
      if (Result='') or (Pos(','+SToken+',', ','+Result+',')=0) then
      begin
        if Result<>'' then
          Result:= Result+',';
        Result:= Result+SToken;
      end;
    end;

  begin
    Result:= '';
    for j:= 0 to AFolder.Requests.Count-1 do
      if TDirWatchRequest(AFolder.Requests[j]).FilenameFilter='' then
        exit(''); //whole-content watch: no file list
    for j:= 0 to AFolder.Requests.Count-1 do
      AddToken(TDirWatchRequest(AFolder.Requests[j]).FilenameFilter);
    for j:= 0 to AFolder.AppFiles.Count-1 do
      AddToken(TDirWatchedFileItem(AFolder.AppFiles[j]).NameOnly);
  end;

begin
  if AList=nil then exit;
  AList.Clear;

  GLock.Enter;
  try
    for i:= 0 to GFolders.Count-1 do
    begin
      Folder:= TDirWatchFolder(GFolders[i]);
      S:= FolderFilesToStr(Folder);
      SLine:= 'kind=folder'+
        ';mode='+ModeToStr(Folder.Mode)+
        ';watches='+FolderKindsToStr(Folder)+
        ';tags='+FolderTagsToStr(Folder)+
        ';n='+IntToStr(Folder.Requests.Count)+
        ';appfiles='+IntToStr(Folder.AppFiles.Count)+
        ';rec='+IntToStr(Ord(Folder.Recursive))+
        ';filter='+IntToStr(Folder.NotifyFilter);
      //whole-content folders carry no 'files' key: its presence means
      //"only these names are watched"
      if S<>'' then
        SLine+= ';files='+S;
      SLine+= ';path='+Folder.Path; //must be last: paths can contain ';'
      AList.Add(SLine);
    end;

    for i:= 0 to GFiles.Count-1 do
    begin
      FileItem:= TDirWatchedFileItem(GFiles[i]);
      AList.Add(
        'kind=file'+
        ';watched='+IntToStr(Ord(DirWatchIsFileWatched(FileItem.FileName)))+
        ';path='+FileItem.FileName //must be last: paths can contain ';'
        );
    end;
  finally
    GLock.Leave;
  end;
end;

procedure DirWatchSetAppCallback(ACallback: TDirWatchAppEvent);
begin
  GAppCallback:= ACallback;
end;

procedure DirWatchSetPluginCallback(ACallback: TDirWatchPluginEvent);
begin
  GPluginCallback:= ACallback;
end;

procedure StartThreadIfNeeded;
begin
  if GStopping then exit;
  if GThread<>nil then exit;
  {$ifdef windows}
  //port is always created: a plugin watch with DIRWMODE_NATIVE /
  //DIRWMODE_NATIVE_FALLBACK must be able to use the native API even when
  //the app option ui_notif_mode is 'poll' (the option only gives the
  //default for DIRWMODE_DEFAULT watches)
  if GPort=0 then
    GPort:= DirWatchCreateIoPort(INVALID_HANDLE_VALUE, 0, 0, 1);
  GPortOk:= (GPort<>0);
  {$endif}
  GThread:= TDirWatchThread.Create;
end;

{$ifdef windows}
procedure TryFolderNative(AFolder: TDirWatchFolder);
var
  h: THandle;
begin
  if not GPortOk then
  begin
    //no completion port (creation failed): native API cannot be used.
    //Per-kind handling: wkNative folders die (their watchers, if any
    //yet, get ERROR), wkNativeFallback folders poll
    DegradeFolder(AFolder, nil);
    exit;
  end;

  h:= CreateFileW(
    PWideChar(UTF8Decode(AFolder.Path)),
    cFileListDirectory,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
    nil,
    OPEN_EXISTING,
    cFileFlagBackupSemantics or cFileFlagOverlapped,
    0);
  if h=INVALID_HANDLE_VALUE then
  begin
    //some network shares (SMB1 servers, some NAS) reject the notify API;
    //disconnected network drives also fail here.
    //Same handling as a native failure later: native-only watches
    //get the ERROR event and are dropped, fallback watches degrade to polling
    DegradeFolder(AFolder, nil);
    exit;
  end;

  if DirWatchCreateIoPort(h, GPort, ULONG_PTR(AFolder), 0)<>GPort then
  begin
    CloseHandle(h);
    DegradeFolder(AFolder, nil);
    exit;
  end;

  AFolder.DirHandle:= h;
  AFolder.Mode:= TFolderWatchMode.fmNative;
  AFolder.EverNative:= true;
  AFolder.Arming:= true; //thread arms it on next pass
end;
{$else}
procedure TryFolderNative(AFolder: TDirWatchFolder);
begin
  //non-Windows: never native
  AFolder.Mode:= TFolderWatchMode.fmPoll;
end;
{$endif}

function EnsureFolder(const APath: string; ARecursive: boolean;
  AFilter: integer; AKind: TDirWatchKind): TDirWatchFolder;
var
  SKey: string;
begin
  SKey:= FolderKeyOf(APath, ARecursive, AFilter, AKind);
  Result:= FindFolderByKey(SKey);
  if Result<>nil then exit;
  if GFolders.Count>=cMaxFolders then exit(nil);

  Result:= TDirWatchFolder.Create;
  Result.Handle:= GNextHandle;
  Inc(GNextHandle);
  Result.Key:= SKey;
  Result.Path:= APath;
  Result.Recursive:= ARecursive;
  Result.NotifyFilter:= AFilter;
  Result.Kind:= AKind;
  Result.NextPollTick:= 0; //poll now (snapshot capture), then by interval
  GFolders.Add(Result);

  StartThreadIfNeeded;
  {$ifdef windows}
  if AKind<>wkPoll then
    TryFolderNative(Result);
  {$else}
  //non-Windows: never native; caller already rejected non-poll kinds
  Result.Mode:= TFolderWatchMode.fmPoll;
  {$endif}
end;

procedure MigrateDefaultWatches(ANewKind: TDirWatchKind);
//called by DirWatchSetMode when the resolved default kind changed:
//moves every watch which depends on the option (watches started with
//DIRWMODE_DEFAULT) from folder objects of the old kind to folder objects
//of ANewKind. Folder objects are keyed by kind (FolderKeyOf), so emptied
//old objects are retired/freed, new ones are created. Watches with an
//explicit mode (NATIVE_FALLBACK/NATIVE/POLL) are not touched - the
//option only gives the default. A request remembers it was started as
//DEFAULT in WatchKind=wkDefault, so the check is exact for all mode
//transitions. App-watched files are NOT touched: they always live on
//wkNativeFallback folders (fixed kind, poll fallback by design) and are
//re-registered by the periodic DirWatchSyncAppFiles pass, which also
//unregisters them in 'poll' mode (DirWatchActiveForApp=false).
//Caller holds GLock.
var
  i, j: integer;
  Folder, NewFolder: TDirWatchFolder;
  Request: TDirWatchRequest;
begin
  for i:= GFolders.Count-1 downto 0 do
  begin
    Folder:= TDirWatchFolder(GFolders[i]);
    if Folder.Kind=ANewKind then Continue; //already the new kind

    for j:= Folder.Requests.Count-1 downto 0 do
    begin
      Request:= TDirWatchRequest(Folder.Requests[j]);
      if Request.WatchKind<>wkDefault then Continue; //explicit mode
      //move the request to a folder object of the new kind
      NewFolder:= EnsureFolder(Folder.Path, Folder.Recursive,
        Folder.NotifyFilter, ANewKind);
      if NewFolder=nil then
      begin
        //folder limit hit: drop the watch with an ERROR event
        AddDirectEventLocked(GThread.FEvents, Request.Callback,
          Request.UserTag, Folder.Path, DIRWEVENT_ERROR);
        Folder.Requests.Delete(j);
        Request.Free;
        Continue;
      end;
      Folder.Requests.Delete(j);
      NewFolder.Requests.Add(Request);
      NewFolder.NextPollTick:= 0; //poll now (snapshot capture)
    end;

    //folder with app files or explicit watches stays alive
    RemoveFolderIfUnused(Folder);
  end;
  //note: moved requests keep their filters/interval; a moved folder's
  //first poll pass captures the snapshot silently (SnapshotInited=false),
  //so the migration itself fires no events
end;

procedure DirWatchSyncAppFiles(AFiles: TStrings);
var
  i, j: integer;
  Folder: TDirWatchFolder;
  FileItem: TDirWatchedFileItem;
  SFileName, SFolder: string;
begin
  GLock.Enter;
  try
    if GStopping then exit;

    for i:= 0 to GFiles.Count-1 do
      TDirWatchedFileItem(GFiles[i]).Used:= false;

    //register files only when native watching is active for the app;
    //otherwise the old TAppNotifThread polling covers everything
    //(AFiles=nil is allowed too: it just unregisters everything)
    if DirWatchActiveForApp and (AFiles<>nil) then
      for i:= 0 to AFiles.Count-1 do
      begin
        SFileName:= RemoveStreamSuffix(AFiles[i]);
        if SFileName='' then Continue;

        FileItem:= FindFileItem(SFileName);
        if FileItem=nil then
        begin
          if GFiles.Count>=cMaxAppFiles then Continue;
          SFolder:= NormalizeFolderPath(ExtractFilePath(RemoveStreamSuffix(SFileName)));
          Folder:= EnsureFolder(SFolder, false, cAppNotifyFilter, wkNativeFallback);
          if Folder=nil then Continue;
          if Folder.Mode=TFolderWatchMode.fmDead then Continue;

          FileItem:= TDirWatchedFileItem.Create;
          FileItem.FileName:= SFileName;
          FileItem.NameOnly:= FileNameInside(SFileName);
          FileItem.Props.Init(SFileName);
          GFiles.Add(FileItem);
          Folder.AppFiles.Add(FileItem);
        end;
        FileItem.Used:= true;
      end;

    //remove files which are gone from the list
    for i:= GFiles.Count-1 downto 0 do
    begin
      FileItem:= TDirWatchedFileItem(GFiles[i]);
      if FileItem.Used then Continue;
      for j:= 0 to GFolders.Count-1 do
      begin
        Folder:= TDirWatchFolder(GFolders[j]);
        if Folder.AppFiles.IndexOf(FileItem)>=0 then
          Folder.AppFiles.Remove(FileItem);
      end;
      GFiles.Delete(i);
      FileItem.Free;
    end;

    for i:= GFolders.Count-1 downto 0 do
      RemoveFolderIfUnused(TDirWatchFolder(GFolders[i]));
  finally
    GLock.Leave;
  end;
end;

function DirWatchIsFileWatched(const AFileName: string): boolean;
var
  FileItem: TDirWatchedFileItem;
  Folder: TDirWatchFolder;
  i: integer;
begin
  Result:= false;
  if GThread=nil then exit;

  GLock.Enter;
  try
    FileItem:= FindFileItem(RemoveStreamSuffix(AFileName));
    if FileItem=nil then exit;
    for i:= 0 to GFolders.Count-1 do
    begin
      Folder:= TDirWatchFolder(GFolders[i]);
      if Folder.AppFiles.IndexOf(FileItem)>=0 then
        exit(Folder.Mode<>TFolderWatchMode.fmDead);
    end;
  finally
    GLock.Leave;
  end;
end;

function KindFromMode(AMode: integer): TDirWatchKind;
//resolves the DIRWMODE_* param to a watch kind; DIRWMODE_DEFAULT is
//reported as the wkDefault marker (the request follows the app option
//ui_notif_mode; callers resolve it for folder objects via ResolveKind)
begin
  case AMode of
    DIRWMODE_NATIVE_FALLBACK:
      Result:= wkNativeFallback;
    DIRWMODE_NATIVE:
      Result:= wkNative;
    DIRWMODE_POLL:
      Result:= wkPoll;
    else
      Result:= wkDefault;
  end;
end;

function ResolveKind(AKind: TDirWatchKind): TDirWatchKind;
//resolves the wkDefault marker to the current default kind
begin
  if AKind=wkDefault then
    Result:= GDefaultKind
  else
    Result:= AKind;
end;

function DirWatchAddFolder(const APath, ACallback, AUserTag: string;
  ARecursive: boolean;
  AWatchMode: integer;
  AIntervalMs: integer;
  ANotifyFilter: integer): boolean;
var
  Folder: TDirWatchFolder;
  SPath, SCallback, SFileFilter: string;
  i, N: integer;
  Request: TDirWatchRequest;
  Kind: TDirWatchKind;
  bOk: boolean;
begin
  bOk:= false;
  SCallback:= ACallback;
  if SCallback='' then exit(false);
  if APath='' then exit(false);

  Kind:= KindFromMode(AWatchMode); //may be the wkDefault marker
  {$ifndef windows}
  //native API does not exist on this OS: NATIVE / NATIVE_FALLBACK
  //cannot be honored. DEFAULT falls back to poll here (GDefaultKind is
  //wkPoll on non-Windows). NATIVE is a hard error (the caller asked for
  //something impossible); NATIVE_FALLBACK degrades to poll.
  Kind:= ResolveKind(Kind);
  if Kind=wkNative then exit(false);
  if Kind=wkNativeFallback then Kind:= wkPoll;
  {$endif}

  GLock.Enter;
  try
    if GStopping then exit(false);

    //resolve the marker under the lock (GDefaultKind may change by
    //DirWatchSetMode from the main thread); request keeps the marker so
    //later mode changes migrate it, folder object gets the resolved kind
    if Kind=wkDefault then
    begin
      {$ifndef windows}
      Kind:= wkPoll; //GDefaultKind is always wkPoll here
      {$else}
      Kind:= GDefaultKind;
      {$endif}
    end;

    //callback already watches something? move it to the new params
    for i:= GFolders.Count-1 downto 0 do
    begin
      Folder:= TDirWatchFolder(GFolders[i]);
      for N:= Folder.Requests.Count-1 downto 0 do
        if TDirWatchRequest(Folder.Requests[N]).Callback=SCallback then
        begin
          TObject(Folder.Requests[N]).Free;
          Folder.Requests.Delete(N);
        end;
      RemoveFolderIfUnused(Folder);
    end;

    //path can name a folder, or a single file (then we watch its parent
    //folder and filter events by that filename)
    SFileFilter:= '';
    if FileExistsUTF8(APath) then
    begin
      SFileFilter:= FileNameInside(APath);
      SPath:= NormalizeFolderPath(ExtractFilePath(RemoveStreamSuffix(APath)));
    end
    else
      SPath:= NormalizeFolderPath(APath);
    //NormalizeFolderPath returns '' when it's not an existing folder
    if SPath='' then exit(false);
    if GFolders.Count>=cMaxFolders then exit(false);

    if ANotifyFilter<=0 then
      ANotifyFilter:= DIRWFILTER_DEFAULT;
    if AIntervalMs>0 then
      if AIntervalMs<cMinPollIntervalMs then
        AIntervalMs:= cMinPollIntervalMs;
    if Length(SFileFilter)>cMaxFilterLength then
      exit(false);

    Folder:= EnsureFolder(SPath, ARecursive, ANotifyFilter, Kind);
    if Folder=nil then exit(false);
    if Folder.Mode=TFolderWatchMode.fmDead then exit(false);
    if Folder.Requests.Count>=cMaxRequests then exit(false);

    Request:= TDirWatchRequest.Create;
    Request.Callback:= SCallback;
    Request.UserTag:= AUserTag;
    Request.FilenameFilter:= SFileFilter;
    Request.Recursive:= ARecursive;
    Request.NotifyFilter:= ANotifyFilter;
    //request stores the ORIGINAL wish (wkDefault marker when the plugin
    //passed DIRWMODE_DEFAULT): mode changes must migrate this watch
    if KindFromMode(AWatchMode)=wkDefault then
      Request.WatchKind:= wkDefault
    else
      Request.WatchKind:= Kind;
    Request.IntervalMs:= AIntervalMs;
    Folder.Requests.Add(Request);
    Folder.NextPollTick:= 0; //poll now (snapshot capture), then by interval
    bOk:= true;
  finally
    GLock.Leave;
  end;
  Result:= bOk;
end;

function DirWatchRemoveByTag(const ACallback: string): boolean;
var
  Folder: TDirWatchFolder;
  i, N: integer;
begin
  Result:= false;
  if ACallback='' then exit;

  GLock.Enter;
  try
    for i:= GFolders.Count-1 downto 0 do
    begin
      Folder:= TDirWatchFolder(GFolders[i]);
      for N:= Folder.Requests.Count-1 downto 0 do
        if TDirWatchRequest(Folder.Requests[N]).Callback=ACallback then
        begin
          TObject(Folder.Requests[N]).Free;
          Folder.Requests.Delete(N);
          Result:= true;
        end;
      RemoveFolderIfUnused(Folder);
    end;
  finally
    GLock.Leave;
  end;
end;

procedure DirWatchAppStop;
var
  i: integer;
begin
  GStopping:= true;
  if GStopEvent<>nil then
    GStopEvent.SetEvent;

  {$ifdef windows}
  //cancel all pending reads first, so the thread's final GetQueuedStatus
  //passes drain the completion packets (they carry folder pointers as
  //keys; freeing a folder with an unconsumed packet would let the kernel
  //write into freed memory)
  if GPort<>0 then
  begin
    GLock.Enter;
    try
      for i:= 0 to GFolders.Count-1 do
        if TDirWatchFolder(GFolders[i]).DirHandle<>INVALID_HANDLE_VALUE then
        begin
          DirWatchCancelIoEx(TDirWatchFolder(GFolders[i]).DirHandle, nil);
          CloseHandle(TDirWatchFolder(GFolders[i]).DirHandle);
          TDirWatchFolder(GFolders[i]).DirHandle:= INVALID_HANDLE_VALUE;
        end;
    finally
      GLock.Leave;
    end;
  end;
  {$endif}

  if GThread<>nil then
  begin
    GThread.Terminate;
    //wait up to 2s; on timeout don't free anything (app is exiting),
    //leaking is safer than freeing while the thread still runs
    if (GThreadDone<>nil) and (GThreadDone.WaitFor(2000)=wrSignaled) then
    begin
      GLock.Enter;
      try
        for i:= 0 to GFiles.Count-1 do
          TObject(GFiles[i]).Free;
        GFiles.Clear;
        for i:= 0 to GFolders.Count-1 do
          TObject(GFolders[i]).Free;
        GFolders.Clear;
        {$ifdef windows}
        for i:= 0 to GZombies.Count-1 do
          TObject(GZombies[i]).Free;
        GZombies.Clear;
        {$endif}
      finally
        GLock.Leave;
      end;
      FreeAndNil(GThread);
    end;
  end;

  {$ifdef windows}
  if GPort<>0 then
  begin
    CloseHandle(GPort);
    GPort:= 0;
  end;
  {$endif}
end;

initialization
  GLock:= syncobjs.TCriticalSection.Create;
  GFiles:= TFPList.Create;
  GFolders:= TFPList.Create;
  {$ifdef windows}
  GZombies:= TFPList.Create;
  {$endif}
  GStopEvent:= TEvent.Create(nil, true, false, '');
  GThreadDone:= TEvent.Create(nil, true, false, '');
  {$ifndef windows}
  GPollOnly:= true;
  {$endif}

finalization
  try
    DirWatchAppStop;
  except
  end;
  FreeAndNil(GStopEvent);
  FreeAndNil(GThreadDone);
  FreeAndNil(GFiles);
  FreeAndNil(GFolders);
  {$ifdef windows}
  FreeAndNil(GZombies);
  {$endif}
  FreeAndNil(GLock);

end.
