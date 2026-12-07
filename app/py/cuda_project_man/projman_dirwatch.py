"""Folder watching for the project tree (issue #6328), powered by
CudaText's dirwatch API (proc_dirwatch.pas, the dir_watch4 mode API).

ONE engine, ZERO watcher code here. The plugin arms one NON-RECURSIVE
watch per folder level the tree actually SHOWS, and the dirwatch API
does ALL the detecting - per watch, through the `mode` param of
DIRWATCH_START (the engine keys its folder records by
(path, recursive, filter, kind), so two watches of one folder with
different modes never share a record):

- native (ReadDirectoryChangesW, Windows only): one directory handle
  per record bound to one I/O completion port - changes arrive the
  moment they happen, the idle cost is a kernel wakeup per real
  change;
- native with poll fallback: the same handle, and a folder which
  rejects the native API (some network shares, a notify-buffer
  overflow, a share gone offline) DEGRADES to the engine's own
  background time-stamp polling - one folder listing per watched
  folder per interval, snapshots diffed in Pascal, only real changes
  delivered as events - and heals itself when the folder accepts
  native again;
- poll: the native API is never tried, the watch runs by that same
  background polling from the start.

The engine's watcher THREAD does every poll (never the UI thread),
so the plugin runs NO timer and NO fallback shim of its own: the
'poll' watcher mode below is an ENGINE mode too. Project Manager is
a builtin of the same CudaText builds that carry the dirwatch API,
so the imports below are unconditional.

THE 'watcher_mode' OPTION (a dropdown in the options dialog) says
WHICH mode the watches are STARTed with - five values:

- 'default' - DIRWMODE_DEFAULT: the ENGINE resolves the app's own
  option "ui_notif_mode" (user.json: 'auto' arms native with poll
  fallback, 'native' arms native-only, 'poll' arms polling; on
  non-Windows it always resolves to polling, exactly how the app
  itself watches its opened documents there). The engine reads
  that option ONCE, at the app's startup (DirWatchSetMode runs at
  FormShow) - a mid-session edit of user.json re-resolves nothing,
  the app's own watching included, until the next app start. So
  the plugin does NOT read the option at all (an earlier revision
  re-read it per reconcile and mislabeled the records after a
  live edit): the arming passes DIRWMODE_DEFAULT, and the kind the
  engine gave the watch is READ BACK from the engine's own
  GET_LIST answer after every arming (kind_str_of explains why
  only the engine can answer).
- 'native' - DIRWMODE_NATIVE, native or nothing: on non-Windows
  START itself returns False (the API contract), so NOTHING is
  watched - the mode never silently polls behind your back; a
  Windows folder which rejects ReadDirectoryChangesW fails the
  START (its folder record is 'dead') or dies later with one
  DIRWEVENT_ERROR event. Such a folder keeps the interaction
  triggers and is retried by every reconcile (the share may come
  back).
- 'native_fallback' - DIRWMODE_NATIVE_FALLBACK, the self-healing
  choice: a folder which cannot run native degrades to the engine's
  own poll and heals itself. On non-Windows the engine degrades the
  whole mode to polling.
- 'poll' - DIRWMODE_POLL: polling only, the native API is never
  tried - the engine's watcher thread time-stamp-polls every watch
  at the 'watcher_interval' option's cadence and delivers real
  changes as events, exactly like the degraded fallback face does.
- 'disabled' - no watcher at all; the lazy interaction triggers
  (the 'autorefresh' option) are the whole story.

WHAT is watched - exactly the folder levels ON SCREEN: a folder node
which is UNFOLDED, and every ancestor of it unfolded too, has its
children rows visible, so its path goes into the watch set. A folded
folder shows no rows - the expand re-reads the level the moment the
user opens it, a watch would be pure cost. The set is walked BREADTH
FIRST (roots before their children) and capped at WATCH_MAX_FOLDERS
(the engine keeps a global budget of 1024 watched folder records
shared with the app's own watching of opened documents - the plugin's
cap of 512 leaves the app and other plugins their half); what does
not fit keeps the interaction triggers. Path-less rows (the project
anchor, the Favorites section header) are skipped WITHOUT descending
into them - the Favorites section's rows are never watched, their
own unfolds refresh them. The same path can still sit TWICE among
the walked rows (issue #6681: the same folder tracked as a root and
nested inside another) - the walk dedupes by path, ONE watch covers
the level, and the apply updates the real node (the favorites copies
of the project level are refreshed by their unfolds).

Empty-but-unfolded folders ARE watched: the first file landing in an
expanded-but-empty folder is exactly the change a tree wants to
catch, and the node's folder-ness is read from its icon (ICON_DIR),
which costs no disk syscall at all.

WHY non-recursive watches and not one recursive watch per root: the
engine's recursive watch is the right tool for a consumer which must
react to ANY change under a root; a tree panel needs only what the
user SEES. The per-folder scope makes the ENGINE itself the filter -
events of folded levels never leave Pascal, a git-checkout burst
costs the Python side only the handful of events of the visible
levels (a recursive root watch would push every event of the whole
tree through the callback, batched in main-thread Synchronize runs),
a 64 KB notify-buffer overflow kills ONE folder's watch instead of
the whole tree's, and where the engine polls, it scans exactly the
expanded set instead of rescanning the whole subtree per interval
(the engine polls a recursive watch by walking the entire tree).

WHEN the watch set is recomputed - reconcile() runs at every tree
shape change: the full refresh (action_refresh), a node expand or
collapse (tree_on_unfold / tree_on_fold - bursts collapse into ONE
reconcile through a one-shot debounce timer), the options apply, and
as the head of every app-focus round. Reconcile is a pure diff:
watches whose folder left the visible set are STOPPED (DIRWATCH_STOP
by the same callback object - the engine keys a watch by its callback
string, and the cudatext.py wrapper keys that by str(callable), so
ONE cached closure per folder is created once and stopped by the very
same object), new folders are STARTed, and a watch whose notify
filter, poll interval or watch mode went stale (the sort mode
changed - see notify_filter; the 'watcher_interval' option was
edited; the watcher MODE switched) is re-STARTed with the SAME
closure: the API moves an already-watching callback to the new
params, the old folder record dies with its last request, and
the new (path, recursive, filter, kind) key arms the new one
(the app's "ui_notif_mode" is NOT a staleness input: the engine
resolves DIRWMODE_DEFAULT once at the app's start, so a re-START
on an option edit would resolve to the very same startup value -
pure churn). A
folder which vanished between the walk and the START, a full engine
budget, or a native-only START on a folder whose record is dead
(it rejected the native API) simply fails the START - the folder
keeps the interaction triggers and is retried on the next reconcile.
"Native or nothing" needs no plugin-side gate anymore: the API
itself rejects the impossible STARTs (non-Windows, a dead record),
and a native-KINDED folder record can never run by polling - the
engine kills it with DIRWEVENT_ERROR instead.

HOW the watches are armed - DIRWATCH_START with recursive=False, the
mode of the OPTION (engine_mode: 'default' passes DIRWMODE_DEFAULT
and lets the engine resolve the app's ui_notif_mode, the three
explicit modes pass their DIRWMODE_* constant), the
'watcher_interval' option as the interval and the narrow
notify_filter mask. The interval matters only to the POLL faces
(DIRWMODE_POLL watches, non-Windows watches, degraded fallback
records - native ones ignore it): 60000 ms by default - one folder
listing per watched folder per minute, in the engine's background
thread; 0 means "the app's interval" (ui_notif_time, the knob which
governs how fast CudaText notices external changes of opened tabs),
and the engine itself raises 1..49 to 50 - convenient, but expensive
where polling is the only face (every interval, one directory
listing per watched folder), so small values are for small trees on
non-Windows systems only.

WHILE THE APP IS INACTIVE the poll faces are SUSPENDED
(suspend_poll_watches on on_app_deactivate): a backgrounded app has
nobody looking at the tree, and a poll is a COST (a directory walk
per folder per interval) which would run whether or not anything
changed. The watches served by ReadDirectoryChangesW stay ARMED -
the kernel queues their events and the idle cost is a wakeup per
real change, near zero on a quiet disk - and their events, like the
poll events of the gap, are dropped by the app-active guard.
Nothing is lost: the tree does not need the EVENTS, it needs to be
CORRECT. Two things make the return correct in EVERY mode. First,
the reconcile at the head of the app-focus round re-arms the
suspended watches - with a FRESH SILENT SNAPSHOT in the engine, so
the changes of the gap produce no events at all (the snapshot is
taken after them). Second, the focus round's CONTENT half
re-reads the visible levels from disk (the truth) - and because a
suspend means exactly "the engine can no longer report this gap",
Command._autorefresh_on_focus runs that round UNTHROTTLED once
after every suspend which stopped something (the normal 2 s
focus throttle exists for alt-tab spam, not for a gap nobody
watched). Which of OUR watches run by polling is answered per
record by DIRWATCH_GET_LIST (never by GET_STATE - that one
summarizes the whole engine, other plugins' and the app's records
included): the records matched by _own_records with mode 'poll'
(or 'dead', defensively) are stopped.

WHAT the events do - Command._dirwatch_event on the Command side
filters them and queues the folder with watcher=True: the per-folder
TTL is BYPASSED (the disk really changed after the last scan,
whenever that ran - the TTL exists to dedupe TRIGGERS, not to swallow
real changes; a 500-file build still costs at most one scan plus one
follow-up: the queue coalesces), but the circuit breaker is RESPECTED
(a folder whose scans crawl keeps its backoff window). A hidden PANEL
does not drop events, unlike the inactive app: the engine already did
the disk read, the event carries a real change, and applying it to
the hidden tree is CHEAPER than dropping it - a drop would have to be
healed by a full visible-levels rescan when the panel is shown again,
the apply already IS that refresh, folder by folder. While a DRAG, a
FILTER session or the applier's own refill owns the tree, the event
is DEFERRED, not dropped (Command._dirwatch_deferred): rows must not
move under a gesture, but the change is real, and the set is pumped -
queued with watcher=True - the moment the tree is stable again (the
reconcile at every shape change, the end of the drag, the end of
every applied scan). MODIFIED events - pure content saves - cannot
move a row except under the mtime/size sorts and are dropped
elsewhere (MOD_SORTS); the engine's poll cannot detect renames at all
(they arrive as REMOVED+ADDED) and its native face reports a rename
as REMOVED+RENAMED - the plugin does not care, every event it keeps
means just "rescan that level", and the diff apply sorts the
semantics out.

THE NATIVE SKIP of the interaction triggers - a folder whose watch
runs ReadDirectoryChangesW RIGHT NOW (FolderWatcher.is_native, the
answer of the last reconcile) does not need the lazy click/key-nav
re-scans: every disk change of the level already arrived as an
instant event, the re-scan would read a folder the events keep
correct. The skip is per folder and two-sided: a folder whose watch
is missing, poll-faced or breaker-locked KEEPS its triggers (poll is
slow by design - the interval can be raised BECAUSE the triggers
cover the attention; the click is the escape hatch which bypasses a
sick folder's breaker). The focus round is never skipped - it is the
healing net of the events dropped while the app was inactive or a
gesture owned the tree.

DIRWEVENT_ERROR arrives exactly when the engine DROPS a native-only
watcher (WatchKind wkNative - the 'native' mode, or 'default' with
the app's ui_notif_mode='native'): never for the fallback or poll
kinds (they degrade to polling instead), but a NORMAL event in the
'native' mode - a folder which degraded after arming (a
notify-buffer overflow, a share gone offline) is dropped by the
engine and its watch is forgotten here (the STOP also releases the
cudatext.py wrapper's callback pin), so the folder falls back to the
interaction triggers and the next reconcile retries it fresh (the
share may accept ReadDirectoryChangesW again).
"""

import os

from cudatext import (dirwatch_proc,
                      DIRWATCH_START, DIRWATCH_STOP,
                      DIRWATCH_GET_LIST,
                      DIRWMODE_DEFAULT,
                      DIRWMODE_NATIVE_FALLBACK,
                      DIRWMODE_NATIVE,
                      DIRWMODE_POLL,
                      DIRWEVENT_ADDED,
                      DIRWEVENT_REMOVED,
                      DIRWEVENT_MODIFIED,
                      DIRWEVENT_RENAMED,
                      DIRWEVENT_ERROR,
                      DIRWFILTER_FILE_NAME,
                      DIRWFILTER_DIR_NAME,
                      DIRWFILTER_LAST_WRITE,
                      TIMER_START_ONE, TIMER_STOP,
                      TREE_ITEM_ENUM_EX, TREE_ITEM_GET_PROPS,
                      tree_proc, timer_proc)

from .utils import log_error

#: the plugin's own cap on watched folders. The engine keeps ONE
#: global budget of 1024 watched folder records (cMaxFolders in
#: proc_dirwatch.pas) for the whole app, shared with the app's own
#: watching of opened documents' folders and with other plugins.
#: 512 leaves the rest their half and covers any realistic project
#: tree; what does not fit is not lost, it just keeps the
#: interaction triggers.
WATCH_MAX_FOLDERS = 512

#: the one-shot debounce of the reconcile after fold/unfold bursts:
#: a refresh restoring 50 saved unfold levels fires on_unfold (and
#: on_fold) per node - one reconcile 300 ms after the LAST of them
#: walks the settled tree once instead of fifty times mid-restore.
DIRWATCH_RECONCILE_MS = 300

#: the default 'watcher_interval' option value, milliseconds - the
#: interval of the engine's POLL faces only (DIRWMODE_POLL watches,
#: non-Windows watches, degraded fallback records; native watches
#: ignore it). One minute: a background listing per watched folder
#: per minute is noise, and the tree still follows an active work
#: session instantly through the interaction triggers and native
#: events. The user may lower it, or set 0 for the app's own
#: "ui_notif_time" cadence (see poll_interval).
WATCHER_INTERVAL_DEFAULT_MS = 60000

#: the sort modes under which a pure content save (a MODIFIED event)
#: can move a row: a save changes size and mtime, never the creation
#: time and never the name - so the mtime and size sorts, both
#: directions, are the only ones which must hear about it. The
#: notify filter adds the LAST_WRITE bit exactly there, and the
#: event gate in Command._dirwatch_event (the defense in depth for
#: engines which report MODIFIED regardless of the mask) drops it
#: everywhere else.
MOD_SORTS = ('mtime', 'mtime-', 'size', 'size-')

#: the 'watcher_mode' option values, in the options dialog's dropdown
#: order (see the module docstring for what each one means).
WATCHER_MODES = ('default', 'native', 'native_fallback', 'poll',
                 'disabled')
#: the mode a missing/garbage 'watcher_mode' falls back to
WATCHER_MODE_DEFAULT = 'default'


def notify_filter(cmd):
    """The DIRWFILTER_* mask the watches of THIS tree are armed
    with: name changes (file and folder adds/removes/renames)
    always - they are what moves rows in every sort - plus the
    LAST_WRITE bit under the MOD_SORTS, the sorts a content save can
    reorder. The mask is re-computed at every reconcile, so a sort
    mode change re-arms the affected watches with the new one; the
    engine then never reports an event this tree cannot use. Every
    bit of the mask is poll-detectable too (FILE_NAME, DIR_NAME,
    SIZE, LAST_WRITE), so the poll face of a watch reports the same
    events its native face would."""
    flt = DIRWFILTER_FILE_NAME | DIRWFILTER_DIR_NAME
    if cmd.options.get('sort_order', 'ext') in MOD_SORTS:
        flt |= DIRWFILTER_LAST_WRITE
    return flt


def poll_interval(cmd):
    """The 'watcher_interval' option in MILLISECONDS - the interval
    the watches pass to DIRWATCH_START. Only the POLL faces of a
    watch use it (DIRWMODE_POLL watches, non-Windows systems, and
    Windows folders which degraded from the native API): one
    directory listing per watched folder per interval in the
    engine's background thread, which is why the default is a whole
    minute and why small values are a bad idea on big trees. 0 is
    special: it tells the engine to run at its app interval - the
    "ui_notif_time" option, the same knob which governs how fast
    CudaText notices external changes of opened tabs (small: a few
    seconds). Anything below 0 is clamped to that 0; the engine
    itself raises 1..49 to 50."""
    try:
        ms = int(cmd.options.get('watcher_interval',
                                 WATCHER_INTERVAL_DEFAULT_MS))
    except (TypeError, ValueError):
        return WATCHER_INTERVAL_DEFAULT_MS
    return max(0, ms)


def watch_key(path):
    """Canonical dict key of a folder path: the trailing separator
    dropped ('D:\\' and 'D:' are the same folder - the tree keeps
    pathlib's rendering, the engine's GET_LIST and the dialogs
    return their own), and the case normalized the way the OS
    compares paths (normcase lowercases and unifies the separators
    on Windows, is the identity on Linux/macOS)."""
    s = os.fspath(path) if hasattr(path, '__fspath__') else str(path)
    return os.path.normcase(s.rstrip('\\/') or s)


def mode_of(cmd):
    """The normalized 'watcher_mode' option value: one of
    WATCHER_MODES. A missing key, a hand-edited typo, or a value
    written by a newer build falls back to WATCHER_MODE_DEFAULT -
    never an exception."""
    v = str(cmd.options.get('watcher_mode', WATCHER_MODE_DEFAULT)
            or WATCHER_MODE_DEFAULT)
    return v if v in WATCHER_MODES else WATCHER_MODE_DEFAULT


def engine_mode(cmd):
    """The DIRWMODE_* constant the watches of THIS tree are STARTed
    with: 'default' passes DIRWMODE_DEFAULT and lets the ENGINE
    resolve the app's own "ui_notif_mode" option at START time (so
    the watches follow a changed app option live, on the next
    re-START); the three explicit modes pass their constant
    directly. 'disabled' never asks (Command gates on available)."""
    m = mode_of(cmd)
    if m == 'native':
        return DIRWMODE_NATIVE
    if m == 'native_fallback':
        return DIRWMODE_NATIVE_FALLBACK
    if m == 'poll':
        return DIRWMODE_POLL
    return DIRWMODE_DEFAULT


def kind_str_of(dirmode):
    """The engine-side KIND label of a watch STARTed with `dirmode`,
    in GET_LIST's 'watches' spelling: 'native' (wkNative),
    'native+fallback' (wkNativeFallback) or 'poll' (wkPoll) - or
    None when the plugin cannot know it. The three explicit modes
    know their kind a priori (the engine maps the constant
    directly, and on non-Windows it degrades everything but NATIVE
    - whose START fails outright - to poll). DIRWMODE_DEFAULT is
    the exception: the ENGINE resolves it from the app's
    "ui_notif_mode" option, which it read ONCE at the app's startup
    (DirWatchSetMode runs at FormShow - a mid-session edit of
    user.json re-resolves nothing until the next app start, the
    app's own watching included), so a plugin-side read of the
    option file would describe a DIFFERENT resolution than the one
    actually serving the watch. The plugin therefore starts the
    watch without a label and READS the kind back from the engine
    itself: FolderWatcher._refresh_from_engine matches the watch's
    record in the DIRWATCH_GET_LIST answer (path + non-recursive +
    notify filter) and adopts the record's 'watches' label - the
    engine keys its records by (path, recursive, filter, kind), and
    every request sitting on one record shares that record's kind,
    so a matching record's label IS the watch's kind. The label
    feeds exactly two consumers: _own_records (matching OUR records
    in a GET_LIST answer - only the record whose kind is OURS
    describes OUR watch) and mode_suffix (the ', native' / ',
    polled' status tail)."""
    if os.name != 'nt':
        # non-Windows: the engine degrades NATIVE_FALLBACK and
        # DEFAULT to poll; NATIVE never arms (START returns False)
        return 'poll'
    if dirmode == DIRWMODE_NATIVE:
        return 'native'
    if dirmode == DIRWMODE_NATIVE_FALLBACK:
        return 'native+fallback'
    if dirmode == DIRWMODE_POLL:
        return 'poll'
    # DIRWMODE_DEFAULT: only the engine knows - None until its
    # GET_LIST answer teaches us (_refresh_from_engine)
    return None


def available(cmd):
    """True when the folder watcher may run for this Command: the
    'watcher_mode' option is anything but 'disabled'. That is the
    WHOLE gate - the watcher is an independent trigger of the scan
    pipeline, not a child of the 'autorefresh' option (the lazy
    interaction triggers): either one works alone, and the focus
    round which heals the watcher's dropped events runs whenever
    either is on."""
    return mode_of(cmd) != 'disabled'


def desired_folders(cmd, limit=WATCH_MAX_FOLDERS):
    """The folder paths worth watching, in BREADTH-FIRST order
    (roots before their children - under the cap the shallower, more
    central levels win): every UNFOLDED folder node of the current
    tree, deduplicated by path (the same folder tracked twice - as a
    root and nested inside another - must not spend a second watch).
    The Favorites section is never walked at all: its header is a
    path-less row, and the walk does not descend into skipped rows -
    a favorite's rows are refreshed by their own unfolds. A node with
    sub_items but folded shows no rows (its expand re-reads the
    level) - skipped; a folder node WITHOUT sub_items (an
    expanded-but-empty folder) is KEPT when its icon says
    ICON_DIR - the first file landing in such a folder is exactly
    the change the watcher exists for."""
    res = []
    seen = set()
    if not cmd.tree:
        return res
    try:
        top = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, 0) or []
        if not top:
            return res
        # the tree's single anchor node (the project caption) is
        # items[0]; its children are the Favorites section header
        # and the root nodes
        level = [top[0]['id']]
    except Exception:
        # intentional silence: an unreadable tree state must not
        # break the callers - an empty set just means "no watches"
        return res
    icon_dir = getattr(cmd, 'ICON_DIR', None)
    while level and len(res) < limit:
        next_level = []
        for h in level:
            try:
                items = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, h) or []
            except Exception:
                items = []
            for it in items:
                d = it.get('data', '')
                if not d or d == '.':
                    # path-less rows: the project anchor, the
                    # Favorites section header
                    continue
                if not it.get('sub_items'):
                    # no children rows: a file node, or an
                    # expanded-but-empty folder (kept by its icon)
                    if icon_dir is None or it.get('img', -1) != icon_dir:
                        continue
                try:
                    prop = tree_proc(cmd.tree, TREE_ITEM_GET_PROPS,
                                     it['id'])
                except Exception:
                    prop = None
                if not prop or prop.get('folded', True):
                    # a folded folder shows no rows - and neither do
                    # its descendants while it stays folded
                    continue
                p = str(d)
                k = watch_key(p)
                if k not in seen:
                    seen.add(k)
                    res.append(p)
                    if len(res) >= limit:
                        break
                next_level.append(it['id'])
        level = next_level
    return res


class FolderWatcher:
    """The watch set of ONE Command: {watch_key: (path, callback,
    filter, interval, dirmode, kind)} plus the reconcile diff. The
    callbacks are per-folder closures cached for as long as the watch
    lives - the engine keys a watch by its callback string and the
    cudatext.py wrapper keys that by str(callable), so the very same
    object must START and STOP the watch (a fresh closure for the same
    folder would be a NEW key and leak the old watch until the app
    exits); a changed notify filter, interval or watch mode
    re-STARTs the SAME closure (the API moves an already-watching
    callback to the new params, and the engine keys its folder
    records by (path, recursive, filter, kind), so the old record
    dies with the old watch). The tuple's `kind` is NOT a
    staleness input - it is the label of the record the ENGINE
    actually armed: known a priori for the three explicit modes,
    LEARNED from the engine's own GET_LIST answer for
    DIRWMODE_DEFAULT (kind_str_of; None until learned)."""

    def __init__(self, cmd):
        self.cmd = cmd
        #: {watch_key(path): (path, callback, filter, interval,
        #: dirmode, kind)} - kind is the LEARNED engine label (None
        #: for a fresh DIRWMODE_DEFAULT watch, see kind_str_of)
        self._watches = {}
        #: the watch keys whose engine records run ReadDirectoryChangesW
        #: RIGHT NOW - the reconcile's answer to "which folders need no
        #: interaction triggers" (Command._autorefresh_native_covered).
        #: Refreshed at every reconcile from DIRWATCH_GET_LIST: the
        #: records matched by _own_records with mode 'native'.
        self._native_keys = set()

    def watched_keys(self):
        return set(self._watches)

    def is_watching(self, path):
        return watch_key(path) in self._watches

    def is_native(self, path):
        """True when `path` is watched AND its engine record runs
        ReadDirectoryChangesW right now - every disk change of that
        level arrives as an instant event, the lazy interaction
        triggers of the folder are pure duplication (see the module
        docstring, THE NATIVE SKIP). The answer is the LAST
        reconcile's cache and can go stale the moment a folder
        degrades to poll (a notify-buffer overflow flips the record
        between reconciles): the next reconcile refreshes it, the
        engine's poll still delivers that folder's events at the
        interval, and the focus round re-reads the level anyway - the
        worst case is one skipped click of a folder which is still
        event-covered."""
        return watch_key(path) in self._native_keys

    def watched_count(self):
        return len(self._watches)

    def _make_callback(self, path):
        """One stable closure for ONE folder: dispatches every event
        of that folder to Command._dirwatch_event with the folder
        path captured at START time (the engine's event carries its
        own normalized path form - the captured one is the tree's
        form, the form every other trigger uses). The signature is
        the dirwatch API contract (tag, path, filename, action,
        native, is_dir); is_dir is not forwarded - every kept event
        means just 'rescan that level', the diff apply reads the
        truth from disk, so the row kinds need no pre-classifying."""
        cmd = self.cmd

        def _on_dirwatch_event(tag, dw_path, filename, action,
                               native, is_dir):
            return cmd._dirwatch_event(path, filename, action, native)

        return _on_dirwatch_event

    def _stop(self, key):
        path, cb = self._watches.pop(key)[:2]
        self._native_keys.discard(key)
        try:
            dirwatch_proc(DIRWATCH_STOP, cb)
        except Exception as ex:
            # intentional silence, one console line: a watch which
            # the engine already dropped (app teardown) must not
            # break the reconcile; the callback's _live pin was
            # released by the wrapper either way
            log_error('Project Manager: cannot stop the folder '
                      'watch of "{}": {}'.format(path, ex))

    def stop_all(self):
        for key in list(self._watches):
            self._stop(key)
        self._native_keys = set()

    def forget(self, path):
        """Drop ONE watch from the bookkeeping and STOP its callback.
        The answer to DIRWEVENT_ERROR - an event the engine sends only
        when it DROPS a native-only watcher (WatchKind wkNative: the
        'native' mode, or 'default' with the app's ui_notif_mode
        'native'), i.e. a normal occurrence there (a folder degraded
        after arming) and an impossible one for the fallback and poll
        kinds: the bookkeeping must not keep a dead watch (reconcile
        skips keys it believes armed, the folder would silently lose
        its watcher), and the cudatext.py wrapper releases the
        callback pin only when it sees the STOP. The engine returns
        False for a watch it already dropped - that is not an error,
        the pin is released either way."""
        key = watch_key(path)
        if key in self._watches:
            self._stop(key)

    def mode_suffix(self):
        """The ', native' / ', polled' tail of the one-time status
        announcement: tells the user which face of the engine serves
        the watches. Answered from the LAST reconcile's own records
        (no engine call): ', native' when at least one of our watches
        runs ReadDirectoryChangesW (the _native_keys cache), ',
        polled' when every armed watch is served by the engine's
        background polling. Never raises."""
        if self._native_keys:
            return ', native'
        if self._watches:
            return ', polled'
        return ''

    def _own_records(self, lst):
        """{watch key: record dict} - the engine records which carry
        OUR watches, from ONE DIRWATCH_GET_LIST answer. The engine
        keys its folder records by (path, recursive, filter, kind)
        and every request sitting on one record shares that
        record's kind, so a record is matched by the path, the
        non-recursive flag and the notify filter of the watch, and
        then CONFIRMED by the watch's kind label (the tuple's
        `kind`): known a priori for the three explicit modes,
        LEARNED from the engine itself for DIRWMODE_DEFAULT
        (kind_str_of explains why the option file must not be
        asked). Another watcher of the same folder with a different
        mask or a different mode (e.g. the app's own opened-file
        watching with its cAppNotifyFilter mask, or another
        plugin's DIRWMODE_POLL watch of the same path) is a
        DIFFERENT record and must not decide OUR watch's fate. A
        watch whose kind is still None (a fresh 'default' watch,
        not yet answered by the engine) accepts the record only
        when it is the ONLY one matching its path+mask - two
        records there are two WATCHERS, and without engine-side
        request tags the plugin cannot tell which is its own (the
        safe direction: the watch is then neither suspended nor
        native-skipped, the interaction triggers keep covering its
        folders)."""
        # index the folder records by (watch key, filter) first
        by_key = {}
        for it in lst or []:
            if not isinstance(it, dict) or it.get('kind') != 'folder':
                continue
            if it.get('rec'):
                continue
            try:
                flt = int(it.get('filter', 0) or 0)
            except (TypeError, ValueError):
                continue
            by_key.setdefault(
                (watch_key(it.get('path', '')), flt), []).append(it)
        res = {}
        for key, v in self._watches.items():
            cands = by_key.get((key, v[2])) or []
            if v[5] is not None:
                for it in cands:
                    kinds = [s.strip() for s in
                             str(it.get('watches', '') or '').split(',')]
                    if v[5] in kinds:
                        res[key] = it
                        break
            elif len(cands) == 1:
                # a fresh 'default' watch: the only record on its
                # path+mask carries it, and the record's label IS
                # its kind
                res[key] = cands[0]
        return res

    def suspend_poll_watches(self):
        """App deactivation (Command._dirwatch_suspend_poll): stop
        every watch of THIS tree which the engine serves BY POLLING,
        keep the native ones armed. A poll is a cost which runs
        whether or not anything changed (a directory listing per
        folder per interval in the engine's watcher thread), and a
        backgrounded app has nobody looking at the tree - the
        app-focus round re-reads the visible levels on return and
        the reconcile at its head re-arms these watches, so nothing
        is lost (see the module docstring). Native watches stay:
        their idle cost is a kernel-queued wakeup per REAL change,
        near zero on a quiet disk. Returns the number of watches
        stopped - 0 also means "nothing to suspend", which the
        caller uses to decide whether an unwatched gap opened at
        all (Command._autorefresh_on_focus then runs its content
        round UNTHROTTLED once on the return).

        Which of our watches poll is answered per record by
        DIRWATCH_GET_LIST (never by GET_STATE - that state
        summarizes the WHOLE engine, other plugins' and the app's
        records included, and says nothing about which record is
        ours): the records matched by _own_records with mode
        'poll' (or 'dead' - a record no watcher may use, defensive)
        are stopped. GET_LIST's callback param is ignored by the
        engine, '' keeps it a non-callable (no wrapper pin games)."""
        if not self._watches:
            return 0
        try:
            lst = dirwatch_proc(DIRWATCH_GET_LIST, '') or []
        except Exception as ex:
            log_error('Project Manager: cannot read the watcher '
                      'list on deactivation: {}'.format(ex))
            return 0
        stopped = 0
        for key, it in self._own_records(lst).items():
            if str(it.get('mode', '')) not in ('poll', 'dead'):
                continue
            self._stop(key)
            stopped += 1
        return stopped

    def reconcile(self):
        """Match the watch set to the CURRENT visible tree: stop the
        watches whose folder left the visible set, start one per new
        visible folder, re-start the ones whose notify filter,
        interval or watch mode went stale - a mode switch
        (default/native/native_fallback/poll) re-arms every watch
        with the new engine mode, exactly like a sort flip re-arms
        with the new filter. (The app's "ui_notif_mode" is
        deliberately NOT a staleness input: the engine resolves
        DIRWMODE_DEFAULT once, at the app's start, so a re-START
        would resolve to the very same startup value.) Returns
        (armed, wanted): the number of watches the engine accepted,
        and the number of folders the tree wanted watched - the
        caller's one-time announcements are decided from the pair.

        A START which fails - the folder vanished, the engine's
        folder budget full, a native-only START on non-Windows (the
        API contract) or on a folder whose record is dead (it
        rejected the native API) - is simply not armed; the folder
        keeps the interaction triggers and is retried on the next
        reconcile. "Native or nothing" needs no post-check anymore:
        the engine itself never serves a native-kinded record by
        polling - it kills the watch with DIRWEVENT_ERROR (handled
        by forget) or rejects the START outright.

        This is also the RESUME half of the deactivation suspend:
        a watch stopped by suspend_poll_watches is simply absent
        from the bookkeeping, so the diff STARTs it again - with a
        fresh silent snapshot in the engine, exactly the semantics
        the suspend relies on (the app-focus content round which
        runs after it is what makes the tree correct)."""
        flt = notify_filter(self.cmd)
        interval = poll_interval(self.cmd)
        dirmode = engine_mode(self.cmd)
        kind = kind_str_of(dirmode)
        want = {}
        for p in desired_folders(self.cmd):
            want[watch_key(p)] = p
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, p in want.items():
            v = cur.get(key)
            if v is not None and v[2] == flt and v[3] == interval \
                    and v[4] == dirmode:
                continue
            if kind is None and v is not None and v[4] == dirmode \
                    and v[5] is not None:
                # a filter/interval re-START of the SAME mode: the
                # learned kind stays valid (the engine resolves the
                # same DEFAULT the same way)
                kind = v[5]
            cb = v[1] if v is not None else self._make_callback(p)
            try:
                # recursive=False: only the level on screen; the
                # engine itself filters folded levels away. mode:
                # the OPTION's answer (engine_mode) - DEFAULT lets
                # the engine resolve the app's ui_notif_mode (the
                # answer it fixed at the app's start), the
                # explicit modes are passed through. interval: the
                # poll faces' cadence, see poll_interval.
                ok = bool(dirwatch_proc(
                    DIRWATCH_START, cb, p, '',
                    recursive=False, mode=dirmode,
                    interval=interval, filter=flt))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb, flt, interval, dirmode, kind)
            elif v is not None:
                # a re-START which fails has already MOVED (dropped)
                # the old watch in the engine - forget it, the next
                # reconcile retries the folder fresh
                del cur[key]
                self._native_keys.discard(key)
            # a failed START is not cached: the next reconcile
            # retries the folder (a cheap call, no disk I/O)
        self._refresh_from_engine()
        return len(cur), len(want)

    def _refresh_from_engine(self):
        """Recompute the engine-side answers of the reconcile from
        ONE DIRWATCH_GET_LIST call:

        - _native_keys (the native-skip cache of the interaction
          triggers): the matched records with mode 'native' run
          ReadDirectoryChangesW right now;
        - the LEARNED kind of every 'default' watch (tuple slot 5,
          None until now): the matched record's 'watches' label -
          the only truthful answer, because the engine resolved
          DIRWMODE_DEFAULT from the app option it read at ITS
          startup (kind_str_of).

        Never raises; the caches simply stay empty when the engine
        cannot be asked (the interaction triggers then keep running
        everywhere - the safe direction)."""
        self._native_keys = set()
        if not self._watches:
            # nothing to classify - and no probe either
            return
        try:
            # the callback param is ignored for GET_LIST, '' keeps
            # it a non-callable (no wrapper pin games)
            lst = dirwatch_proc(DIRWATCH_GET_LIST, '') or []
        except Exception:
            return
        for key, it in self._own_records(lst).items():
            v = self._watches.get(key)
            if v is not None and v[5] is None:
                # learn the kind of a 'default' watch from the
                # engine's own record: every request on one record
                # shares the record's kind, so the label IS ours
                label = str(it.get('watches', '') or '').strip()
                if label in ('native', 'native+fallback', 'poll'):
                    self._watches[key] = v[:5] + (label,)
            if str(it.get('mode', '')) == 'native':
                self._native_keys.add(key)
