"""Folder watching for the project tree (issue #6328), powered by
CudaText's dirwatch API (proc_dirwatch.pas of the dir_watch branch).

ONE engine, two faces. The plugin arms one NON-RECURSIVE watch per
folder level the tree actually SHOWS, and lets the engine decide how
to detect: Windows serves the watch from ReadDirectoryChangesW (one
directory handle per watched (folder, recursive, filter) record bound
to one I/O completion port - changes arrive the moment they happen),
every other OS - and any Windows folder which rejects the native API -
serves the SAME watch by background time-stamp polling in the engine's
watcher thread (one folder listing per watched folder per interval,
snapshots diffed in Pascal, events delivered to the main thread). The
plugin therefore needs NO watcher code of its own anymore: its old
main-thread timer poll is retired to a fallback for CudaText builds
without the API (see _polling_apply_options), and on new builds the
tree follows the disk everywhere - natively on Windows, at the app's
"ui_notif_time" cadence elsewhere.

WHAT is watched - exactly the folder levels ON SCREEN: a folder node
which is UNFOLDED, and every ancestor of it unfolded too, has its
children rows visible, so its path goes into the watch set. A folded
folder shows no rows - the expand re-reads the level the moment the
user opens it, a watch would be pure cost. The set is walked BREADTH
FIRST (roots before their children) and capped at WATCH_MAX_FOLDERS
(the engine keeps a global budget of 1024 watched folder records
shared with the app's own watching of opened documents - the plugin's
cap of 512 leaves the app and other plugins their half); what does
not fit keeps the interaction triggers and the legacy timer poll.
The same path can sit in the tree TWICE (a Favorites copy next to the
real node, issue #6681) - the walk dedupes by path, one watch covers
both rows (the apply finds the real node).

Empty-but-unfolded folders ARE watched (unlike the old plugin poll,
which skipped nodes without sub_items): the first file landing in an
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
the whole tree's, and on non-Windows the engine's poll scans exactly
the visible set instead of rescanning the whole subtree per interval
(the engine polls a recursive watch by walking the entire tree).

WHEN the watch set is recomputed - reconcile() runs at every tree
shape change: the full refresh (action_refresh), a node expand or
collapse (tree_on_unfold / tree_on_fold - bursts collapse into ONE
reconcile through a one-shot debounce timer), the options apply, and
as a safety net at the head of every app-focus round. Reconcile is a
pure diff: watches whose folder left the visible set are STOPPED
(DIRWATCH_STOP by the same callback object - the engine keys a watch
by its callback string, and the cudatext.py wrapper keys that by
str(callable), so ONE cached closure per folder is created once and
stopped by the very same object), new folders are STARTed, and a
watch whose notify filter went stale (the sort mode changed - see
notify_filter) is re-STARTed with the SAME closure: the API moves an
already-watching callback to the new params, and the engine keys its
folder records by (path, recursive, filter), so the old watch dies
with the old record. A folder which vanished between the walk and
the START, or a full engine budget, simply fails the START - the
folder keeps the interaction triggers and is retried on the next
reconcile.

HOW the watches are armed - DIRWATCH_START with recursive=False,
fallback=True, interval=0 and the narrow notify_filter mask.
fallback=True is deliberate: a folder which cannot run native (some
network shares reject ReadDirectoryChangesW; a recursive-less
watch's 64 KB buffer overflows in a burst; a share drops offline)
DEGRADES to the engine's own poll instead of dying - the tree keeps
following the disk, the engine re-snapshots quietly, and when the
folder comes back it heals itself (a share reconnect's files arrive
as one ADDED burst). The plugin's own poll used to cover exactly
these folders at exactly this cost, only in the MAIN thread; the
fallback watch does it off-thread. interval=0 lets the engine's poll
run at the app's "ui_notif_time" - the same knob which governs how
fast CudaText notices external changes of opened tabs, so the tree
and the tabs follow the disk at one cadence the user already knows.

WHAT the events do - Command._dirwatch_event on the Command side
filters them (nothing runs while a drag/filter owns the tree or
while the app is inactive - a background app's slices would steal
CPU from whatever the user works in, and the app-focus round re-syncs
the visible levels on return; the PANEL-VISIBILITY guard of the old
poll is intentionally NOT applied here: the engine already did the
disk read, the event carries a real change, and applying it to a
hidden tree is the cheapest way to have the tree fresh when the
panel is shown) and queue the folder with watcher=True: the
per-folder TTL is BYPASSED (the disk really changed after the last
scan, whenever that ran - the TTL exists to dedupe TRIGGERS, not to
swallow real changes; a 500-file build still costs at most one scan
plus one follow-up: the queue coalesces), but the circuit breaker is
RESPECTED (a folder whose scans crawl keeps its backoff window).
MODIFIED events - pure content saves - cannot move a row except
under the mtime/size sorts and are dropped elsewhere (MOD_SORTS);
the engine's poll cannot detect renames at all (they arrive as
REMOVED+ADDED) and its native face reports a rename as
REMOVED+RENAMED - the plugin does not care, every event it keeps
means just "rescan that level", and the diff apply sorts the
semantics out.

DIRWEVENT_ERROR cannot arrive for a fallback=True watch (the engine
sends it only when it DROPS a no-fallback watcher); the handler
keeps a defensive forget() branch anyway, so a future API change or
an accidental fallback=False experiment degrades to "the watch is
dropped and retried by the next reconcile" instead of a dead
bookkeeping entry.
"""

import os

# The CudaText dirwatch API (the dir_watch branch: constants named
# DIRWEVENT_* / DIRWSTATE_* / DIRWFILTER_*). Stock builds without the
# branch have neither the function nor the constants: the watcher
# then silently stays off and the legacy timer poll is the fallback -
# the import failure is a normal, expected state, not an error.
try:
    from cudatext import (dirwatch_proc,
                          DIRWATCH_START, DIRWATCH_STOP,
                          DIRWATCH_GET_STATE,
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
                          DIRWFILTER_LAST_WRITE)
    API_PRESENT = True
except ImportError:
    API_PRESENT = False
    # the constants keep their engine values (proc_dirwatch.pas /
    # cudatext.py of the dir_watch branch), so the rest of the
    # plugin can reference them unconditionally
    DIRWATCH_START = 0
    DIRWATCH_STOP = 1
    DIRWATCH_GET_STATE = 2
    DIRWEVENT_ADDED = 0
    DIRWEVENT_REMOVED = 1
    DIRWEVENT_MODIFIED = 2
    DIRWEVENT_RENAMED = 3
    DIRWEVENT_ERROR = 4
    DIRWSTATE_OFF = 0
    DIRWSTATE_POLL_ONLY = 1
    DIRWSTATE_NATIVE = 2
    DIRWSTATE_NATIVE_FALLBACK = 3
    DIRWFILTER_FILE_NAME = 0x0001
    DIRWFILTER_DIR_NAME = 0x0002
    DIRWFILTER_LAST_WRITE = 0x0010

from cudatext import (TIMER_START_ONE, TIMER_STOP,
                      TREE_ITEM_ENUM_EX, TREE_ITEM_GET_PROPS,
                      tree_proc, timer_proc)

from .utils import log_error

#: the plugin's own cap on watched folders. The engine keeps ONE
#: global budget of 1024 watched folder records (cMaxFolders in
#: proc_dirwatch.pas) for the whole app, shared with the app's own
#: watching of opened documents' folders and with other plugins.
#: 512 leaves the rest their half and covers any realistic project
#: tree; what does not fit is not lost, it just keeps the
#: interaction triggers and the legacy timer poll.
WATCH_MAX_FOLDERS = 512

#: the one-shot debounce of the reconcile after fold/unfold bursts:
#: a refresh restoring 50 saved unfold levels fires on_unfold (and
#: on_fold) per node - one reconcile 300 ms after the LAST of them
#: walks the settled tree once instead of fifty times mid-restore.
DIRWATCH_RECONCILE_MS = 300

#: the sort modes under which a pure content save (a MODIFIED event)
#: can move a row: a save changes size and mtime, never the creation
#: time and never the name - so the mtime and size sorts, both
#: directions, are the only ones which must hear about it. The
#: notify filter adds the LAST_WRITE bit exactly there, and the
#: event gate in Command._dirwatch_event (the defense in depth for
#: engines which report MODIFIED regardless of the mask) drops it
#: everywhere else.
MOD_SORTS = ('mtime', 'mtime-', 'size', 'size-')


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


def _api_dirwatch_proc(*args, **kwargs):
    """dirwatch_proc, or None when the API is not there (the watcher
    code never calls it otherwise - this exists so the smoke tests
    can stub the whole surface in one place)."""
    if not API_PRESENT:
        return None
    return dirwatch_proc(*args, **kwargs)


def watch_key(path):
    """Canonical dict key of a folder path: the trailing separator
    dropped ('D:\\' and 'D:' are the same folder - the tree keeps
    pathlib's rendering, the dialogs return their own), and the case
    normalized the way the OS compares paths (normcase lowercases
    and unifies the separators on Windows, is the identity on
    Linux/macOS)."""
    s = os.fspath(path) if hasattr(path, '__fspath__') else str(path)
    return os.path.normcase(s.rstrip('\\/') or s)


def available(cmd):
    """True when the engine watcher may run for this Command: the
    CudaText build has the dirwatch API, and both the master
    auto-refresh switch and the watcher option are on. There is NO
    OS gate anymore: on Windows the watches run natively, on the
    other OSes the engine's own background poll serves them (the
    old main-thread timer poll of the plugin stays only for builds
    without the API - see __init__._polling_apply_options)."""
    return (API_PRESENT
            and cmd.options.get('autorefresh', True)
            and cmd.options.get('watcher', True))


def desired_folders(cmd, limit=WATCH_MAX_FOLDERS):
    """The folder paths worth watching, in BREADTH-FIRST order
    (roots before their children - under the cap the shallower, more
    central levels win): every UNFOLDED folder node of the current
    tree, deduplicated by path (the Favorites copies of issue #6681
    must not spend a second watch on the same folder). A node with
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
    filter)} plus the reconcile diff. The callbacks are per-folder
    closures cached for as long as the watch lives - the engine keys
    a watch by its callback string and the cudatext.py wrapper keys
    that by str(callable), so the very same object must START and
    STOP the watch (a fresh closure for the same folder would be a
    NEW key and leak the old watch until the app exits); a changed
    notify filter re-STARTs the SAME closure (the API moves an
    already-watching callback to the new params)."""

    def __init__(self, cmd):
        self.cmd = cmd
        #: {watch_key(path): (path, callback, notify filter)}
        self._watches = {}

    def watched_keys(self):
        return set(self._watches)

    def is_watching(self, path):
        return watch_key(path) in self._watches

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
        path, cb, _flt = self._watches.pop(key)
        try:
            _api_dirwatch_proc(DIRWATCH_STOP, cb)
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

    def forget(self, path):
        """Drop ONE watch from the bookkeeping and STOP its callback.
        The defensive answer to DIRWEVENT_ERROR (an event the engine
        sends only to no-fallback watchers - this plugin arms with
        fallback=True and should never see it): the bookkeeping must
        not keep a dead watch (reconcile skips keys it believes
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
        int, 0=OFF is a legitimate answer). Informational only - the
        watcher runs the SAME watches whatever the state: POLL_ONLY
        is the normal condition on non-Windows (the engine's poll is
        the watcher there), not a reason to disarm."""
        try:
            return _api_dirwatch_proc(DIRWATCH_GET_STATE, '')
        except Exception:
            # a build without GET_STATE, an engine hiccup: never let
            # the probe break the reconcile - None means 'unknown'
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

    def reconcile(self):
        """Match the watch set to the CURRENT visible tree: stop the
        watches whose folder left the visible set, start one per new
        visible folder, re-start the ones whose notify filter went
        stale (a START which fails - the folder vanished, the
        engine's folder budget full - is simply not armed; the
        folder keeps the interaction triggers and is retried on the
        next reconcile). Returns the number of armed watches.

        There is deliberately NO global-state gate anymore: the old
        watcher refused to feed a POLL_ONLY engine (background
        polling was this plugin's job, in the main thread); today
        the engine's own poll is exactly the watcher's non-Windows
        face, so the watches are armed whatever DIRWSTATE_* reports
        and the state is read only for the announcement."""
        flt = notify_filter(self.cmd)
        want = {}
        for p in desired_folders(self.cmd):
            want[watch_key(p)] = p
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, p in want.items():
            if key in cur and cur[key][2] == flt:
                continue
            cb = cur[key][1] if key in cur else self._make_callback(p)
            try:
                # recursive=False: only the level on screen; the
                # engine itself filters folded levels away. fallback=
                # True: a folder which cannot run native degrades to
                # the engine's poll instead of dying (self-healing
                # network shares, overflow-proof bursts). interval=0:
                # the poll face runs at the app's ui_notif_time.
                ok = bool(_api_dirwatch_proc(
                    DIRWATCH_START, cb, p, '',
                    recursive=False, fallback=True,
                    interval=0, filter=flt))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb, flt)
            elif key in cur:
                # a re-START which fails has already MOVED (dropped)
                # the old watch in the engine - forget it, the next
                # reconcile retries the folder fresh
                del cur[key]
            # a failed START is not cached: the next reconcile
            # retries the folder (a cheap call, no disk I/O)
        return len(cur)
