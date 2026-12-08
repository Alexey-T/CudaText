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
  delivered as events. The native API is retried whenever the watch
  is re-STARTed (the folder folded and unfolded again, an option
  edit, or a live ui_notif_mode migration for DEFAULT watches) -
  the engine deliberately does NOT probe a sick share on a timer;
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
  itself watches its opened documents there). The option applies
  LIVE: the app re-applies it on every config reload and options
  Apply, and the engine then MIGRATES every DEFAULT watch to the
  new mode on the fly (MigrateDefaultWatches in proc_dirwatch.pas)
  - no restart, and no plugin action either: the watches are
  STARTed with DIRWMODE_DEFAULT and keep following the option
  forever. The plugin does NOT read the option file at all (an
  earlier revision did, and mislabeled the records after a live
  edit): every watch is STARTed with its own unique TAG, and the
  engine's GET_LIST answer echoes it in the record's 'tags' field -
  the record carrying our tag is OUR record, exactly, whatever the
  option resolved to at START time and whatever live migration
  moved the request since (the tag travels with the request), and
  the FACE which currently serves it (native / poll) is read per
  record from the same answer.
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
  own poll, and the native API is retried whenever the watch is
  re-STARTed (see the modes above) - never on a timer. On
  non-Windows the engine degrades the whole mode to polling.
- 'poll' - DIRWMODE_POLL: polling only, the native API is never
  tried - the engine's watcher thread time-stamp-polls every watch
  at the 'watcher_interval' option's cadence and delivers real
  changes as events, exactly like the degraded fallback face does.
- 'disabled' - no watcher at all; the lazy interaction triggers
  (the 'autorefresh' option) are the whole story.

WHAT is watched - every node the tree SHOWS, each with the cheapest
watch that covers it:

- an UNFOLDED folder node (with the whole ancestor chain unfolded
  too) has its children rows visible, so its path goes into the
  watch set as a FOLDER watch - the engine's non-recursive level
  watch reports every add/remove/rename of the level. A folded
  folder shows no rows - the expand re-reads the level the moment
  the user opens it, a watch would be pure cost.
- a FILE node needs no watch of its own while its parent LEVEL is
  watched: the parent's level watch already reports the file's
  add/remove/rename (the file's rows live in the parent's level).
  A file whose parent is NOT a watched level - a FILE ROOT
  ("Add file...", level 1) or a favorite file (the Favorites
  section header is path-less, the favorites' parents are not
  tree nodes) - gets its OWN single-file watch: DIRWATCH_START's
  path may name a file, the engine then watches the file's PARENT
  folder and delivers only the events of that one filename. Its
  events are about the FILE ITSELF, not about a level to rescan
  (see Command._dirwatch_event).
- the Favorites section is walked like the project level: an
  unfolded favorite folder gets its level watch (its rows are on
  screen exactly like a root's), a favorite file gets its
  single-file watch, a folded favorite folder gets nothing. The
  section header itself is path-less and never watched.

The set is walked BREADTH FIRST - the project section first (roots
before their children), then the Favorites section with the leftover
budget - and capped at WATCH_MAX_FOLDERS (the engine keeps a global
budget of 1024 watched folder records shared with the app's own
watching of opened documents - the plugin's cap of 512 leaves the
app and other plugins their half); what does not fit keeps the
interaction triggers. The same path can still sit TWICE among the
walked rows (issue #6681: the same folder tracked as a root, nested
inside another, or as a favorite next to the tracked node) - the
walk dedupes by path, ONE watch covers the level, and the apply
updates the real node. A DEAD node (its path is gone on disk) is
never watched and not retried by the walk: the focus round's
existence pass owns its revival, and the engine's START requires
an existing path anyway.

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
migrates the DEFAULT watches itself when that option changes at
runtime, a plugin-side re-START would be pure churn). A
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
every applied scan). The end of a drag has three signals, because
the Windows drag-out is an OLE round-trip which sends no mouse-up to
the tree: the drop event (a drop onto the panel, our own node or
files from the OS file manager), tree_mouse_up (the mouse-tracked
inner drag&drop of the other OS-es), and the hover timer's "no mouse
button pressed anymore" check (a drop outside the app, a cancelled
drag) - all end in Command._end_drag_gesture, which forgets the drag
state and pumps. A pump point which still sees a gesture only ARMS A
ONE-SHOT RETRY (Command._dirwatch_pump_soon) - the accumulated
folders are never lost because a pump point fired too early. That
same retry serves the grace of a drag-out whose drop event is still
in flight: Command._drag_out_settle clears the stale subject and the
pump then applies the events, which is how a drop into ANOTHER
application still gets them applied - no drop event reaches the
panel then. The settle runs at every blocked-state question, so a
stopped retry timer (form_drop_files, a full refresh, 'disabled')
never leaves the subject blocking the tree. MODIFIED events - pure content saves - cannot
move a row except under the mtime/size sorts and are dropped
elsewhere (MOD_SORTS); the engine's poll cannot detect renames at all
(they arrive as REMOVED+ADDED) and its native face reports a rename
as REMOVED+RENAMED - the plugin does not care, every event it keeps
means just "rescan that level", and the diff apply sorts the
semantics out. The single-FILE watches are the exception: their
events are about the file's OWN existence, not a level - REMOVED
marks the node(s) with the red '!' icon (a root node is never
auto-removed), ADDED (and the case-only RENAMED of the poll face)
un-marks a dead-marked node, MODIFIED is dropped (a content save
cannot move a file root's row). A rename to a DIFFERENT name
arrives as REMOVED only (the engine's filename filter stops
matching the new name), which is exactly right: the watched file
is gone, a file under the new name is a different subject.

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

DIRWEVENT_ERROR arrives exactly when the engine DROPS a watch: a
native-only watcher which degraded after arming (WatchKind wkNative
- the 'native' mode, or 'default' with the app's ui_notif_mode
'native'; a notify-buffer overflow, a share gone offline), or a
watch dropped by a LIVE MODE MIGRATION which hit the engine's
folder budget (a DEFAULT watch of ANY kind can get it there) -
never otherwise for the fallback and poll kinds (they degrade to
polling instead). It is a NORMAL event in the 'native' mode: the
watch is forgotten here (the STOP also releases the cudatext.py
wrapper's callback pin), so the folder falls back to the
interaction triggers and the next reconcile retries it fresh (the
share may accept ReadDirectoryChangesW again, and a retried
migration normally fits - the dropped record was retired).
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

#: the plugin's own cap on watches (folder levels + single
#: files). The engine keeps ONE global budget of 1024 watched
#: folder records (cMaxFolders in proc_dirwatch.pas) for the whole
#: app, shared with the app's own watching of opened documents'
#: folders and with other plugins. 512 leaves the rest their half
#: and covers any realistic project tree; what does not fit is not
#: lost, it just keeps the interaction triggers.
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
    """The paths worth watching, in BREADTH-FIRST order (the project
    section first - roots before their children, so under the cap
    the shallower, more central levels win - then the Favorites
    section with the leftover budget), as (path, is_file) pairs:

    - every UNFOLDED folder node of the current tree - a level
      watch (is_file=False), deduplicated by path (the same folder
      tracked twice - as a root, nested inside another, or as a
      favorite next to the tracked node - must not spend a second
      watch);
    - every FILE node whose parent level is NOT watched (a file
      root "Add file...", a favorite file - the Favorites header
      is path-less, so no level watch sits above them) - a
      single-file watch (is_file=True): the engine watches the
      file's PARENT folder and delivers only that filename's
      events. A file under a watched folder level needs no watch
      of its own: the level watch already reports its
      add/remove/rename.

    A node with sub_items but folded shows no rows (its expand
    re-reads the level) - skipped, and not descended into. A folder
    node WITHOUT sub_items (an expanded-but-empty folder) is KEPT
    when its icon says ICON_DIR - the first file landing in such a
    folder is exactly the change the watcher exists for. A node
    without sub_items and without the folder icon is a file (kept
    as above) or a DEAD node (its path is gone on disk - never
    watched and not retried: the focus round's existence pass owns
    the revival, and the engine's START requires an existing path
    anyway)."""
    res = []
    seen = set()

    def want(p, is_file):
        if len(res) >= limit:
            return False
        k = watch_key(p)
        if k in seen:
            return False
        seen.add(k)
        res.append((str(p), is_file))
        return True

    def bfs(start, covered):
        """Walk the given handles breadth-first; `covered` says
        whether the children of these handles sit under a WATCHED
        folder level (a file there needs no single-file watch of
        its own). Returns the path-less SECTION handles found (the
        Favorites header): their children are nodes like any other
        and are walked by the caller with the leftover budget."""
        sections = []
        level = [(h, covered) for h in start]
        while level and len(res) < limit:
            nxt = []
            for h, cov in level:
                try:
                    items = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, h) or []
                except Exception:
                    items = []
                for it in items:
                    d = it.get('data', '')
                    if d == '.':
                        # a path-less marker row: never a watch subject
                        continue
                    if not d:
                        # the project anchor never gets here (the walk
                        # starts below it); a path-less row WITH
                        # children is a SECTION header (Favorites) -
                        # remembered for the second pass, not watched
                        if it.get('sub_items') and it['id'] not in sections:
                            sections.append(it['id'])
                        continue
                    if not it.get('sub_items') \
                            and (icon_dir is None
                                 or it.get('img', -1) != icon_dir):
                        # no children rows, not a folder icon: a FILE
                        # node (single-file watch only when no watched
                        # level covers it) or a DEAD node (never)
                        if not cov and os.path.isfile(d):
                            want(d, True)
                        continue
                    try:
                        prop = tree_proc(cmd.tree, TREE_ITEM_GET_PROPS,
                                         it['id'])
                    except Exception:
                        prop = None
                    if not prop or prop.get('folded', True):
                        # a folded folder shows no rows - and neither
                        # do its descendants while it stays folded
                        continue
                    # an unfolded folder (with rows, or empty - its
                    # icon said ICON_DIR): ONE watch covers the level,
                    # every child of it is covered
                    want(d, False)
                    nxt.append((it['id'], True))
            level = nxt
        return sections

    if not cmd.tree:
        return res
    icon_dir = getattr(cmd, 'ICON_DIR', None)

    def node_unfolded(h):
        """True when the tree node h is unfolded - a FOLDED container
        (the project anchor, the Favorites section header) shows no
        rows of its subtree, exactly like a folded folder does: the
        same visibility rule focus_round_folders applies (the walk
        there checks the section's folded state before walking into
        it). GET_PROPS of a dead handle answers nothing - treat it
        as folded (the safe direction: no watch)."""
        try:
            prop = tree_proc(cmd.tree, TREE_ITEM_GET_PROPS, h)
        except Exception:
            return False
        return bool(prop) and not prop.get('folded', True)

    try:
        top = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, 0) or []
        if not top:
            return res
        # the tree's single anchor node (the project caption) is
        # items[0]; a FOLDED anchor hides the whole tree - no watch
        # at all (its unfold schedules the reconcile which re-arms).
        # Its children are the Favorites section header and the root
        # nodes - UNCOVERED (no watched level sits above a root: a
        # file root gets its own single-file watch)
        if not node_unfolded(top[0]['id']):
            return res
        sections = bfs([top[0]['id']], False)
        # the Favorites section (whatever path-less section headers
        # the walk found), with the leftover budget - its children
        # are uncovered exactly like roots. A FOLDED section shows
        # no rows: nothing inside it is watched (its unfold
        # schedules the reconcile)
        if sections and len(res) < limit:
            sections = [h for h in sections if node_unfolded(h)]
            if sections:
                bfs(sections, False)
    except Exception:
        # intentional silence: an unreadable tree state must not
        # break the callers - an empty set just means "no watches"
        return []
    return res


class FolderWatcher:
    """The watch set of ONE Command: {watch_key: (path, callback,
    filter, interval, dirmode, is_file, tag)} plus the reconcile
    diff. The callbacks are per-watch closures cached for as long as
    the watch lives - the engine keys a watch by its callback string
    and the cudatext.py wrapper keys that by str(callable), so the
    very same object must START and STOP the watch (a fresh closure
    for the same path would be a NEW key and leak the old watch
    until the app exits); a changed notify filter, interval or watch
    mode re-STARTs the SAME closure (the API moves an
    already-watching callback to the new params, and the engine
    keys its folder records by (path, recursive, filter, kind), so
    the old record dies with the old watch). The tuple's `tag` is
    the watch's unique engine tag ('projman:<id>:<n>', see
    _next_tag), passed at every START and echoed by GET_LIST in the
    record's 'tags' field - the EXACT key _own_records matches a
    watch by (another watcher of the same folder - the app's
    opened-file watching, another plugin, even another watch of
    OURS - is another request with another tag, and no record ever
    holds the same tag twice); `is_file` routes the event
    semantics (a level rescan vs the file's own existence flip)."""

    def __init__(self, cmd):
        self.cmd = cmd
        #: {watch_key(path): (path, callback, filter, interval,
        #: dirmode, is_file, tag)} - see the class docstring
        self._watches = {}
        #: the watch keys whose engine records run ReadDirectoryChangesW
        #: RIGHT NOW - the reconcile's answer to "which folders need no
        #: interaction triggers" (Command._autorefresh_native_covered).
        #: Refreshed at every reconcile from DIRWATCH_GET_LIST: the
        #: records matched by _own_records with mode 'native'.
        self._native_keys = set()
        #: prefix of the engine tags of this watcher's watches. The hex
        #: id makes it unique per instance: an instance with armed
        #: watches stays alive (the cudatext.py wrapper's callback pins
        #: hold it), so even a plugin RELOAD, which leaks the old
        #: watches, cannot collide the new instance's tags with the
        #: old ones. The per-watch counter (_next_tag) then makes every
        #: watch's tag unique within the instance.
        self._tag_prefix = 'projman:{:x}:'.format(id(self))
        self._tag_seq = 0

    def _next_tag(self):
        """A fresh unique engine tag for ONE new watch (see
        _tag_prefix). Only ':', hex digits and the counter are used:
        the engine's GET_LIST replaces ';', '=' and ',' inside tags
        with spaces, so a tag must avoid them to stay exactly
        matchable, and it stays short enough to be echoed once per
        record line."""
        self._tag_seq += 1
        return self._tag_prefix + str(self._tag_seq)

    def watched_keys(self):
        return set(self._watches)

    def is_watching(self, path):
        return watch_key(path) in self._watches

    def is_file_watch(self, path):
        """True when `path` is watched as a SINGLE FILE (a file root,
        a favorite file): the engine watches the file's PARENT folder
        and delivers only that filename's events, and the events are
        about the file's own existence - Command._dirwatch_event
        routes them to the icon flip, not to a level rescan."""
        v = self._watches.get(watch_key(path))
        return bool(v and v[5])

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
        """One stable closure for ONE watch subject (a folder level
        or a single file): dispatches every event to
        Command._dirwatch_event with the subject's path captured at
        START time (the engine's event carries its own normalized
        path form - the captured one is the tree's form, the form
        every other trigger uses). The signature is the dirwatch API
        contract (tag, path, filename, action, native, is_dir);
        is_dir is not forwarded - a level event means just 'rescan
        that level' (the diff apply reads the truth from disk) and a
        single-file event means 'the file itself changed' (the
        handler stats the file)."""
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
        The answer to DIRWEVENT_ERROR - an event the engine sends
        exactly when it DROPS a watch (a native-only watcher which
        degraded after arming - WatchKind wkNative, the 'native'
        mode or 'default' with the app's ui_notif_mode 'native'; or
        a watch dropped by a live mode migration which hit the
        engine's folder budget): the bookkeeping must not keep a
        dead watch (reconcile skips keys it believes armed, the
        subject would silently lose its watcher), and the
        cudatext.py wrapper releases the callback pin only when it
        sees the STOP. The engine returns False for a watch it
        already dropped - that is not an error, the pin is released
        either way."""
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
        OUR watches, from ONE DIRWATCH_GET_LIST answer. A watch is
        matched by its TAG: every watch of ours is STARTed with a
        unique tag, the engine echoes the tags of a folder record's
        plugin watches in its 'tags' field (comma-sep, one per
        watch), and the request carries its tag through everything -
        a re-START on changed params, a live ui_notif_mode migration
        which moves it to another record. So the record whose tags
        contain our tag is exactly OUR watch's record, whatever
        else sits on the same path: another watcher of the same
        folder with the same mask and mode (the app's opened-file
        watching, another plugin) SHARES the record but contributes
        its own tag, a watcher with another mask, mode or recursion
        is another record entirely - neither can be mistaken for
        ours, and no label learning is needed. A watch whose tag no
        record carries (the engine dropped it since our last
        reconcile, or the answer came from an engine without tag
        support) is simply not matched - the safe direction: no
        suspend, no native skip."""
        # index the folder records by tag first (tags are unique per
        # watch, so at most one record can hold a given tag)
        by_tag = {}
        for it in lst or []:
            if not isinstance(it, dict) or it.get('kind') != 'folder':
                continue
            for t in str(it.get('tags', '') or '').split(','):
                t = t.strip()
                if t and t not in by_tag:
                    by_tag[t] = it
        return {key: by_tag[v[6]]
                for key, v in self._watches.items()
                if v[6] in by_tag}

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
        deliberately NOT a staleness input: the engine MIGRATES the
        DEFAULT watches itself when that option changes at runtime -
        a plugin-side re-START would be pure churn.) Returns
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
        want = {}
        for p, is_file in desired_folders(self.cmd):
            want[watch_key(p)] = (p, is_file)
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, (p, is_file) in want.items():
            v = cur.get(key)
            if v is not None and v[2] == flt and v[3] == interval \
                    and v[4] == dirmode:
                continue
            cb = v[1] if v is not None else self._make_callback(p)
            # the watch's engine tag: a re-START of a live watch KEEPS
            # its tag (the engine frees the old request and creates a
            # new one carrying the tag we pass), a new watch gets a
            # fresh unique one - _own_records matches by it exactly
            tag = v[6] if v is not None else self._next_tag()
            try:
                # recursive=False: only the level on screen (a
                # single-file watch: the engine watches the file's
                # parent folder and delivers only that filename's
                # events). mode: the OPTION's answer (engine_mode) -
                # DEFAULT lets the engine resolve the app's
                # ui_notif_mode and MIGRATE the watch when that
                # option changes at runtime, the explicit modes are
                # passed through. interval: the poll faces' cadence,
                # see poll_interval.
                ok = bool(dirwatch_proc(
                    DIRWATCH_START, cb, p, tag,
                    recursive=False, mode=dirmode,
                    interval=interval, filter=flt))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb, flt, interval, dirmode, is_file, tag)
            elif v is not None:
                # a re-START which fails has already MOVED (dropped)
                # the old watch in the engine - forget it, the next
                # reconcile retries the subject fresh
                del cur[key]
                self._native_keys.discard(key)
            # a failed START is not cached: the next reconcile
            # retries the subject (a cheap call, no disk I/O)
        self._refresh_from_engine()
        return len(cur), len(want)

    def _refresh_from_engine(self):
        """Recompute the reconcile's engine-side answers from ONE
        DIRWATCH_GET_LIST call: _native_keys (the native-skip cache
        of the interaction triggers) - the records matched by
        _own_records (by our watches' own tags) with mode 'native'
        run ReadDirectoryChangesW right now; the record's `mode`
        field is the face which serves the watch at this moment.

        Never raises; the cache simply stays empty when the engine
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
            if str(it.get('mode', '')) == 'native':
                self._native_keys.add(key)
