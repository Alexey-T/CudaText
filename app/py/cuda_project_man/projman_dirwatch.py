"""Folder watching for the project tree (issue #6328), powered by
CudaText's dirwatch API (proc_dirwatch.pas).

ONE engine, two faces. The plugin arms one NON-RECURSIVE watch per
folder level the tree actually SHOWS, and lets the engine decide how
to detect: Windows serves the watch from ReadDirectoryChangesW (one
directory handle per watched (folder, recursive, filter) record bound
to one I/O completion port - changes arrive the moment they happen),
every other OS - and any Windows folder which rejects the native API -
serves the SAME watch by background time-stamp polling in the engine's
watcher thread (one folder listing per watched folder per interval,
snapshots diffed in Pascal, events delivered to the main thread). The
plugin has NO watcher code of its own: Project Manager is a builtin of
the same CudaText builds that carry the dirwatch API, so the engine's
poll IS the plugin's poll - there is no fallback and no compatibility
shim, the imports below are unconditional.

THE 'watcher_mode' OPTION (a dropdown in the options dialog) says
HOW the watches are armed - five modes:

- 'default' - follow the app's own option "file_watch" (user.json,
  read through cudax_lib.get_opt, see app_file_watch): 'auto' (the
  app's default) and 'poll' arm with the poll fallback, 'native'
  arms native-only.
- 'native' - native only, fallback=False: a folder which rejects
  ReadDirectoryChangesW (some network shares) or degrades later
  (a notify-buffer overflow) is DROPPED by the engine - the START on
  an already-polling record is rejected, a later degrade sends
  DIRWEVENT_ERROR - and the folder keeps the interaction triggers
  (retried by every reconcile: the share may come back). NATIVE OR
  NOTHING also answers the platform question (see native_possible):
  where NO folder can run the native API - non-Windows, or the app's
  own file_watch='poll' which forces the engine's global poll-only
  state - the plugin arms NOTHING AT ALL instead of letting the
  engine poll: the current engine ACCEPTS a no-fallback START in
  that state (it only rejects one on a record which degraded while
  native watching was active), so the promise is the plugin's to
  keep.
- 'native_fallback' - native with the engine's poll as the fallback
  face: a folder which cannot run native degrades to the engine's
  own poll and heals itself. The self-healing choice, and what
  'default' gives with the app's file_watch='auto'.
- 'poll' - polling only. The engine API has NO per-watch "force
  poll" switch: its 'fallback' flag only says what happens when the
  native API FAILS for a folder (degrade to poll, or drop), a
  healthy folder always arms native, and the engine's poll-only
  state is GLOBAL (set by the app at startup from file_watch). So
  this mode arms NO engine watches at all: the plugin runs its OWN
  repeating timer (Command._dirwatch_poll_tick) which re-scans the
  visible unfolded folders through the shared time-sliced pipeline.
  One knob, one cost: the 'watcher_interval' option IS the timer's
  cadence here, and the 'autorefresh' interaction triggers cover
  the freshness between ticks - which is why a HIGH interval is
  fine in this mode (cheap background, fresh on attention).
- 'disabled' - no watcher at all; the lazy interaction triggers (the
  'autorefresh' option) are the whole story.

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
visible set instead of rescanning the whole subtree per interval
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
filter, poll interval or fallback flag went stale (the sort mode
changed - see notify_filter; the 'watcher_interval' option was
edited; the watcher MODE switched) is re-STARTed with the SAME
closure: the API moves an already-watching callback to the new
params, and the engine keys its folder records by
(path, recursive, filter), so the old watch dies with the old record.
A folder which vanished between the walk and the START, a full
engine budget, or a no-fallback START on an already-polling record
simply fails the START - the folder keeps the
interaction triggers and is retried on the next reconcile. In the
native-only modes a post-check watches the engine's answer: watches
which ended up served BY POLLING (the engine's completion port
failed to create - its global poll-only state turns on AFTER the
arming, so native_possible cannot know it in advance) are dropped -
"native or nothing" is kept even there.

HOW the watches are armed - DIRWATCH_START with recursive=False,
the 'watcher_interval' option as the interval, the narrow
notify_filter mask, and the fallback flag of the MODE (see
watch_fallback): 'native_fallback'/'default' arm with fallback=True -
a folder which cannot run native (some network shares reject
ReadDirectoryChangesW; a notify-buffer overflows in a burst; a share
drops offline) DEGRADES to the engine's own poll instead of dying -
the tree keeps following the disk, the engine re-snapshots quietly,
and when the folder comes back it heals itself (a share reconnect's
files arrive as one ADDED burst); 'native' arms with fallback=False -
the engine drops such a watch instead (a rejected START, or a
DIRWEVENT_ERROR on a later degrade). The interval matters only to
poll faces (native watches ignore it): 60000 ms by default - one
folder listing per watched folder per minute, off the UI thread;
0 means "the app's ui_notif_time", the knob which governs how fast
CudaText notices external changes of opened tabs - convenient, but
expensive where polling is the only face (every ui_notif_time tick,
one directory listing per watched folder), so small values are for
small trees on non-Windows systems only.

WHILE THE APP IS INACTIVE the poll face is SUSPENDED
(suspend_poll_watches on on_app_deactivate): a backgrounded app has
nobody looking at the tree, and a poll is a COST (a directory walk
per folder per interval) which would run whether or not anything
changed. The watches served by ReadDirectoryChangesW stay ARMED -
the kernel queues their events and the idle cost is a wakeup per
real change, near zero on a quiet disk - and their events, like the
poll events of the gap, are dropped by the app-active guard. Nothing
is lost: the tree does not need the EVENTS, it needs to be CORRECT,
and the app-focus round which follows on_app_activate re-reads the
visible levels from disk (the truth), then the reconcile at its head
re-arms the suspended watches with a fresh silent snapshot. Which
watches to suspend is answered per folder by the engine: GET_STATE
POLL_ONLY means every watch polls (non-Windows, or the app option
file_watch='poll') - suspend all; NATIVE_FALLBACK means a mixed set
- DIRWATCH_GET_LIST names the folders whose records run by poll, and
only those watches are stopped; NATIVE means nothing to do.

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

DIRWEVENT_ERROR arrives exactly when the engine DROPS a no-fallback
watcher: never in the 'default'/'native_fallback' modes (their watches
arm with fallback=True and degrade to polling instead), but a NORMAL
event in the 'native' mode - a folder which degraded after arming (a
notify-buffer overflow, a share gone offline) is dropped by the engine
and its watch is forgotten here (the STOP also releases the
cudatext.py wrapper's callback pin), so the folder falls back to the
interaction triggers and the next reconcile retries it fresh (the
share may accept ReadDirectoryChangesW again).
"""

import os

from cudatext import (dirwatch_proc,
                      DIRWATCH_START, DIRWATCH_STOP,
                      DIRWATCH_GET_STATE, DIRWATCH_GET_LIST,
                      DIRWEVENT_ADDED,
                      DIRWEVENT_REMOVED,
                      DIRWEVENT_MODIFIED,
                      DIRWEVENT_RENAMED,
                      DIRWEVENT_ERROR,
                      DIRWSTATE_OFF,
                      DIRWSTATE_POLL_ONLY,
                      DIRWSTATE_NATIVE,
                      DIRWSTATE_NATIVE_FALLBACK,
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
#: interval of the engine's POLL face only (native watches ignore
#: it). One minute: a background listing per watched folder per
#: minute is noise, and the tree still follows an active work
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
    the watches pass to DIRWATCH_START. Only the POLL face of a
    watch uses it (non-Windows systems, and Windows folders which
    degraded from the native API): one directory listing per watched
    folder per interval, which is why the default is a whole minute
    and why small values are a bad idea on big trees. 0 is special:
    it tells the engine to run at the app's "ui_notif_time" - the
    same knob which governs how fast CudaText notices external
    changes of opened tabs (small: ~seconds). Anything below 0 is
    clamped to that 0; the engine itself raises 1..49 to 50."""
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


def app_file_watch():
    """The app's own option "file_watch" (user.json): 'auto' (the
    default) / 'native' / 'poll' - the GLOBAL mode the engine runs
    in, set by the app at startup (DirWatchSetMode; on non-Windows
    the engine is poll-only whatever the option says). The 'default'
    watcher mode follows it, so the plugin's watches behave like the
    app's own watching of opened documents. Read through
    cudax_lib.get_opt - the tolerant parser - with
    CONFIG_LEV_USER_ONLY, mirroring how the core reads the option
    (user.json only); any failure answers 'auto'."""
    try:
        from cudax_lib import get_opt, CONFIG_LEV_USER_ONLY
        v = str(get_opt('file_watch', 'auto', CONFIG_LEV_USER_ONLY)
                or 'auto')
    except Exception:
        # intentional silence: a missing/old cudax_lib or a damaged
        # settings dir must not break the reconcile - 'auto' is the
        # app's own default
        return 'auto'
    return v if v in ('auto', 'native', 'poll') else 'auto'


def available(cmd):
    """True when the folder watcher may run for this Command: the
    'watcher_mode' option is anything but 'disabled'. That is the
    WHOLE gate - the watcher is an independent trigger of the scan
    pipeline, not a child of the 'autorefresh' option (the lazy
    interaction triggers): either one works alone, and the focus
    round which heals the watcher's dropped events runs whenever
    either is on."""
    return mode_of(cmd) != 'disabled'


def uses_plugin_poll(cmd):
    """True in the 'poll' mode: NO engine watches are armed and the
    plugin's own repeating timer (Command._dirwatch_poll_tick)
    re-scans the visible folders. The engine API has no per-watch
    "force poll" switch - its poll-only flag is global and set by the
    app from "file_watch" - so a plugin-level poll mode cannot be
    served by the engine; a forced poll runs on the plugin's side,
    through the same time-sliced pipeline every other trigger uses."""
    return mode_of(cmd) == 'poll'


def watch_fallback(cmd):
    """The 'fallback' param the engine watches are STARTed with -
    what happens to a folder which cannot run ReadDirectoryChangesW:
    'native_fallback' -> True (degrade to the engine's own poll, the
    self-healing choice); 'native' -> False (the engine rejects the
    START on an already-polling record and sends DIRWEVENT_ERROR on a
    later degrade - the folder is not watched, it keeps the
    interaction triggers); 'default' -> what the app's "file_watch"
    asks ('native' -> False, 'auto' and 'poll' -> True). Unused in
    the 'poll' mode (no engine watches) and in 'disabled'."""
    m = mode_of(cmd)
    if m == 'native':
        return False
    if m == WATCHER_MODE_DEFAULT and app_file_watch() == 'native':
        return False
    return True


def native_only(cmd):
    """True when the current mode arms watches NATIVE-ONLY (the
    engine's fallback flag is refused): the 'native' mode, or
    'default' with the app's own "file_watch"='native' - exactly the
    arming watch_fallback() answers False for. The modes whose
    promise is "native or nothing" and which the native_possible
    gate below applies to."""
    return watch_fallback(cmd) is False


def native_possible():
    """True when the engine can serve a NATIVE watch AT ALL: Windows
    (the only OS whose engine arms ReadDirectoryChangesW) and the
    app not in its GLOBAL poll-only state (its own option
    "file_watch"='poll', applied by the app at startup). Everywhere
    else every engine watch runs by the engine's background polling
    - and the current engine ACCEPTS a no-fallback START there (it
    only rejects one on a record which degraded while native
    watching was active, see DirWatchAddFolder's
    DirWatchActiveForApp check), so "native or nothing" cannot be
    left to the engine: a native-only mode arms NOTHING where this
    answers False. The engine's io-port creation failure lands in
    the same poll-only state but AFTER the arming - not knowable
    here; the reconcile's POLL_ONLY post-check drops those watches."""
    return os.name == 'nt' and app_file_watch() != 'poll'


def plugin_poll_interval(cmd):
    """The cadence of the 'poll' mode's own timer, milliseconds: the
    'watcher_interval' option, where 0 means the app's
    "ui_notif_time" (seconds - the same knob the engine's own poll
    default follows) and anything below 50 is raised to 50, the
    engine's own minimum (cMinPollIntervalMs). This is the one mode
    where the option is a REAL UI-thread cost knob - every interval
    one time-sliced re-scan round of the visible folders - which is
    why a HIGH value is the sane choice: the 'autorefresh'
    interaction triggers keep the tree fresh on attention between
    the ticks."""
    ms = poll_interval(cmd)
    if ms == 0:
        try:
            from cudax_lib import get_opt
            ms = int(float(get_opt('ui_notif_time', 2)) * 1000)
        except Exception:
            # intentional silence: mirror the app default (~2 s)
            ms = 2000
    return max(50, ms)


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
    filter, interval, fallback)} plus the reconcile diff. The
    callbacks are per-folder closures cached for as long as the watch
    lives - the engine keys a watch by its callback string and the
    cudatext.py wrapper keys that by str(callable), so the very same
    object must START and STOP the watch (a fresh closure for the same
    folder would be a NEW key and leak the old watch until the app
    exits); a changed notify filter, interval or fallback flag
    re-STARTs the SAME closure (the API moves an already-watching
    callback to the new params)."""

    def __init__(self, cmd):
        self.cmd = cmd
        #: {watch_key(path): (path, callback, filter, interval,
        #: fallback)}
        self._watches = {}
        #: the watch keys whose engine records run ReadDirectoryChangesW
        #: RIGHT NOW - the reconcile's answer to "which folders need no
        #: interaction triggers" (Command._autorefresh_native_covered).
        #: Refreshed at every reconcile: GET_STATE NATIVE means every
        #: record is native (all keys); NATIVE_FALLBACK asks
        #: DIRWATCH_GET_LIST which records poll; anything else polls.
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
        path, cb, _flt, _interval, _fallback = self._watches.pop(key)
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
        when it DROPS a no-fallback watcher, i.e. a normal occurrence
        in the 'native' mode (a folder degraded after arming) and an
        impossible one with fallback=True watches: the bookkeeping
        must not keep a dead watch (reconcile skips keys it believes
        armed, the folder would silently lose its watcher), and the
        cudatext.py wrapper releases the callback pin only when it
        sees the STOP. The engine returns False for a watch it
        already dropped - that is not an error, the pin is released
        either way."""
        key = watch_key(path)
        if key in self._watches:
            self._stop(key)

    def _engine_state(self):
        """DIRWATCH_GET_STATE, or None when the engine cannot be
        asked. Probed with a NON-callable callback on purpose: the
        cudatext.py wrapper pins callables at START and un-pins them
        when a START returns falsy - passing the closure here would
        corrupt its pin bookkeeping (GET_STATE returns the state
        int, 0=OFF is a legitimate answer - and since the dir_watch4
        engine, a LIVE watcher thread with zero watched folders also
        answers OFF, not POLL_ONLY: an empty engine no longer looks
        like a "forced poll mode"). Informational only - the watcher
        runs the SAME watches whatever the state: POLL_ONLY is the
        normal condition on non-Windows (the engine's poll is the
        watcher there), not a reason to disarm."""
        try:
            return dirwatch_proc(DIRWATCH_GET_STATE, '')
        except Exception:
            # an engine hiccup: never let the probe break anything -
            # None means 'unknown'
            return None

    def mode_suffix(self):
        """The ', native' / ', polled' tail of the one-time status
        announcement: tells the user which face of the engine serves
        the watches (NATIVE / NATIVE_FALLBACK - at least one folder
        runs ReadDirectoryChangesW; POLL_ONLY - the app option
        file_watch='poll' or a non-Windows OS). Never raises."""
        st = self._engine_state()
        if st == DIRWSTATE_POLL_ONLY:
            return ', polled'
        if st in (DIRWSTATE_NATIVE, DIRWSTATE_NATIVE_FALLBACK):
            return ', native'
        return ''

    @staticmethod
    def _records_by_mode(lst):
        """{mode: {(watch_key(path), filter)}} of a DIRWATCH_GET_LIST
        answer - only the NON-RECURSIVE folder records (all our
        watches are non-recursive). The engine keys its folder
        records by (path, recursive, notify-filter), so ANOTHER
        watcher of the same folder with a different filter - e.g. the
        app's own opened-file watching with its own mask - is a
        DIFFERENT record: matching by path alone would mistake that
        record's mode for our watch's, so the filter is matched
        too (and the recursive flag, for a recursive record of the
        same path)."""
        res = {}
        for it in lst or []:
            if not isinstance(it, dict) or it.get('kind') != 'folder':
                continue
            if it.get('rec'):
                continue
            try:
                flt = int(it.get('filter', 0) or 0)
            except (TypeError, ValueError):
                flt = 0
            res.setdefault(str(it.get('mode', '')), set()).add(
                (watch_key(it.get('path', '')), flt))
        return res

    def suspend_poll_watches(self):
        """App deactivation (Command._dirwatch_suspend_poll): stop
        every watch of THIS tree which the engine serves BY POLLING,
        keep the native ones armed. A poll is a cost which runs
        whether or not anything changed (a directory listing per
        folder per interval), and a backgrounded app has nobody
        looking at the tree - the app-focus round re-reads the
        visible levels on return and the reconcile at its head
        re-arms these watches, so nothing is lost (see the module
        docstring). Native watches stay: their idle cost is a
        kernel-queued wakeup per REAL change, near zero on a quiet
        disk. Returns the number of watches stopped.

        Which watches poll is the engine's answer, per record:
        GET_STATE POLL_ONLY - every record polls (non-Windows, or
        the app option file_watch='poll'), stop them all;
        NATIVE_FALLBACK - a mixed set, DIRWATCH_GET_LIST names the
        records which run by poll ('mode'='poll', or 'dead' - a
        record no watcher may poll, defensive), stop only those
        (matched by (path, filter) - another watcher's record of
        the same folder must not decide OUR watch's fate); NATIVE -
        nothing to do; OFF / None - nothing is watching anyway."""
        if not self._watches:
            return 0
        st = self._engine_state()
        if st in (DIRWSTATE_OFF, DIRWSTATE_NATIVE, None):
            return 0
        if st == DIRWSTATE_POLL_ONLY:
            n = len(self._watches)
            self.stop_all()
            return n
        # NATIVE_FALLBACK: a mixed set - ask the engine which folder
        # records run by polling; the callback param is ignored for
        # GET_LIST, '' keeps it a non-callable (no pin games)
        try:
            lst = dirwatch_proc(DIRWATCH_GET_LIST, '') or []
        except Exception as ex:
            log_error('Project Manager: cannot read the watcher '
                      'list on deactivation: {}'.format(ex))
            return 0
        by_mode = self._records_by_mode(lst)
        polled = by_mode.get('poll', set()) | by_mode.get('dead', set())
        if not polled:
            return 0
        stopped = 0
        for key in [k for k, v in self._watches.items()
                    if (k, v[2]) in polled]:
            self._stop(key)
            stopped += 1
        return stopped

    def reconcile(self):
        """Match the watch set to the CURRENT visible tree: stop the
        watches whose folder left the visible set, start one per new
        visible folder, re-start the ones whose notify filter,
        interval or fallback flag went stale - a mode switch
        (default/native/native_fallback) re-arms every watch with the
        new fallback, exactly like a sort flip re-arms with the new
        filter (a START which fails - the folder vanished, the
        engine's folder budget full, a no-fallback START on a folder
        whose record already polls - is simply not armed; the folder
        keeps the interaction triggers and is retried on the next
        reconcile). Returns the number of armed watches.

        This is also the RESUME half of the deactivation suspend:
        a watch stopped by suspend_poll_watches is simply absent
        from the bookkeeping, so the diff STARTs it again - with a
        fresh silent snapshot in the engine, exactly the semantics
        the suspend relies on (the app-focus content round which
        runs after it is what makes the tree correct).

        The tail is the native-only POST-CHECK: in a fallback=False
        arming, watches which the engine ended up serving BY POLLING
        are dropped (stop_all). POLL_ONLY with our watches armed
        means the engine's global poll-only state turned on behind
        our back - its completion port failed to create (a state
        native_possible cannot know in advance; the app's own
        file_watch='poll' is caught by that gate already, and
        non-Windows never gets here) - or a degrade whose ERROR
        event is still in flight (dropping the watch now is the same
        end state the ERROR handler produces, just earlier). Either
        way "native or nothing" is kept: the folders fall back to
        the interaction triggers."""
        flt = notify_filter(self.cmd)
        interval = poll_interval(self.cmd)
        fallback = watch_fallback(self.cmd)
        want = {}
        for p in desired_folders(self.cmd):
            want[watch_key(p)] = p
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, p in want.items():
            if key in cur and cur[key][2] == flt \
                    and cur[key][3] == interval \
                    and cur[key][4] == fallback:
                continue
            cb = cur[key][1] if key in cur else self._make_callback(p)
            try:
                # recursive=False: only the level on screen; the
                # engine itself filters folded levels away. fallback:
                # the MODE's answer (watch_fallback) - True degrades
                # a folder which cannot run native to the engine's
                # poll, False lets the engine drop it (native mode).
                # interval: the poll face's cadence, see
                # poll_interval.
                ok = bool(dirwatch_proc(
                    DIRWATCH_START, cb, p, '',
                    recursive=False, fallback=fallback,
                    interval=interval, filter=flt))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb, flt, interval, fallback)
            elif key in cur:
                # a re-START which fails has already MOVED (dropped)
                # the old watch in the engine - forget it, the next
                # reconcile retries the folder fresh
                del cur[key]
                self._native_keys.discard(key)
            # a failed START is not cached: the next reconcile
            # retries the folder (a cheap call, no disk I/O)
        st = self._refresh_native_keys()
        if fallback is False and st == DIRWSTATE_POLL_ONLY and cur:
            # the native-only post-check (see the docstring): every
            # record the engine holds runs by poll - not what a
            # fallback=False arming promises, drop them all
            self.stop_all()
            return 0
        return len(cur)

    def _refresh_native_keys(self):
        """Recompute _native_keys (the native-skip cache of the
        interaction triggers) from the engine's own answer:
        GET_STATE NATIVE - no poll record exists anywhere, every
        armed watch runs ReadDirectoryChangesW; NATIVE_FALLBACK - a
        mixed set, DIRWATCH_GET_LIST names the records which run
        native, and only those of OUR watches count (matched by
        (path, filter) - another watcher's record of the same folder
        with a different filter is a different record and must not
        make our watch look native); POLL_ONLY / OFF / a probe
        failure - nothing is native. Returns the engine state (or
        None), so the reconcile's native-only post-check reuses the
        same probe. Never raises; the cache simply stays empty when
        the engine cannot be asked (the interaction triggers then
        keep running everywhere - the safe direction)."""
        if not self._watches:
            # nothing to classify - and no probe either (the caller's
            # post-check has nothing to act on with no watches)
            self._native_keys = set()
            return None
        st = self._engine_state()
        if st == DIRWSTATE_NATIVE:
            self._native_keys = set(self._watches)
            return st
        if st != DIRWSTATE_NATIVE_FALLBACK:
            self._native_keys = set()
            return st
        # the callback param is ignored for GET_LIST, '' keeps it a
        # non-callable (no pin games - see _engine_state)
        try:
            lst = dirwatch_proc(DIRWATCH_GET_LIST, '') or []
        except Exception:
            self._native_keys = set()
            return st
        native = self._records_by_mode(lst).get('native', set())
        self._native_keys = {k for k, v in self._watches.items()
                             if (k, v[2]) in native}
        return st
