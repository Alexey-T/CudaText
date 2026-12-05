"""Native folder watching for the project tree (issue #6328).

The "third trigger" beside the interaction-driven lazy refreshes and
the optional timer poll: CudaText's dirwatch API (dirwatch_proc, the
core's proc_dirwatch.pas - ReadDirectoryChangesW on Windows, one
directory handle per watched folder bound to one I/O completion port)
reports REAL disk changes of the watched folders the moment they
happen, in the MAIN thread (the core queues the events and delivers
them via Synchronize - safe to call the whole CudaText API from the
callback), and the plugin answers each event with the SAME machinery
every other trigger uses: the coalescing queue (requests are never
dropped), the per-folder TTL/breaker valves, the main-thread
time-sliced FolderScanner, the in-place diff apply.

WHAT is watched - exactly the folder levels ON SCREEN: a folder node
which is UNFOLDED, and every ancestor of it unfolded too, has its
children rows visible, so its path goes into the watch set. A folded
folder shows no rows - the expand re-reads the level the moment the
user opens it, a watch would be pure cost. The set is walked BREADTH
FIRST (roots before their children) and capped at
WATCH_MAX_FOLDERS: the core keeps ONE watcher service for the whole
app with a hard global budget of 64 watched folders (cMaxFolders,
shared with the app's own opened-file watching) - the plugin stays
well under it, and what does not fit keeps the poll + the
interaction triggers. The same path can sit in the tree TWICE (a
Favorites copy next to the real node, issue #6681) - the walk dedupes
by path, one watch covers both rows (the apply finds the real node).

Empty-but-unfolded folders ARE watched (unlike the poll round, which
skips nodes without sub_items): the first file landing in an
expanded-but-empty folder is exactly the change a tree wants to
catch, and the node's folder-ness is read from its icon (ICON_DIR),
which costs no disk syscall at all.

WHEN the watch set is recomputed - reconcile() runs at every tree
shape change: the full refresh (action_refresh), a node expand or
collapse (tree_on_unfold / tree_on_fold - bursts collapse into ONE
reconcile through a one-shot debounce timer), the options apply, and
as a safety net at the head of every timer-poll round. Reconcile is
a pure diff: watches whose folder left the visible set are STOPPED
(DIRWATCH_STOP by the same callback object - the engine keys a watch
by its callback string, and the cudatext.py wrapper keys that by
str(callable), so ONE cached closure per folder is created once and
stopped by the very same object), new folders are STARTED
(DIRWATCH_START; a folder which vanished between the walk and the
START, or a full engine budget, simply fails the START - the folder
keeps the poll/interactions and is retried on the next reconcile).

WHY Windows-only - the core compiles the watcher service on every
OS, but off Windows it degrades to a whole-FOLDER SNAPSHOT POLL
every second (name/size/mtime of the FILES only - directory changes
are not even seen by it, DoPollPass skips faDirectory). That is a
background thread hammering one scandir per watched folder per
second, for a subset of what the plugin's own interaction-driven
model catches for free - against the zero-background-cost design of
this plugin. So `available()` gates on os.name=='nt' plus the API
being importable (stock CudaText builds without the dirwatch branch
raise ImportError here - the watcher silently stays off and the
timer poll is the fallback, exactly like on the other OSes). When
the core grows native inotify/FSEvents support, dropping the OS gate
here is the one-line change that turns the watcher on everywhere.

WHAT the events do - _dirwatch_event on the Command side filters
them (nothing runs while a drag/filter owns the tree, while the app
is inactive or the panel hidden - the same audience rules as the
timer poll; MODIFIED events cannot move a name/extension-sorted row
and are dropped unless the tree is sorted by mtime) and queue the
folder with watcher=True: the per-folder TTL is BYPASSED (the disk
really changed after the last scan, whenever that ran - the TTL
exists to dedupe TRIGGERS, not to swallow real changes; a 500-file
build still costs at most one scan plus one follow-up: the queue
coalesces), but the circuit breaker is RESPECTED (a folder whose
scans crawl keeps its backoff window - watcher events must not turn
a sick network share into an endless hiccup).

Renames arrive as TWO events (REMOVED of the old name, RENAMED of
the new one - the core maps ReadDirectoryChangesW's
FILE_ACTION_RENAMED_OLD_NAME to REMOVED), an atomic save as
ADDED+REMOVED+RENAMED; the plugin does not care - every event it
keeps means just "rescan that level", and the diff apply sorts the
semantics out.
"""

import os
import time

# The CudaText dirwatch API. Stock builds (without the dirwatch
# branch) have neither the function nor the constants: the watcher
# then silently stays off and the timer poll is the fallback - the
# import failure is a normal, expected state, not an error.
try:
    from cudatext import (dirwatch_proc,
                          DIRWATCH_START, DIRWATCH_STOP,
                          DIRWATCH_GET_STATE,
                          DIRWATCH_EVENT_ADDED,
                          DIRWATCH_EVENT_REMOVED,
                          DIRWATCH_EVENT_MODIFIED,
                          DIRWATCH_EVENT_RENAMED,
                          DIRWATCH_STATE_OFF,
                          DIRWATCH_STATE_POLL_ONLY,
                          DIRWATCH_STATE_NATIVE,
                          DIRWATCH_STATE_NATIVE_FALLBACK)
    API_PRESENT = True
except ImportError:
    API_PRESENT = False
    # the constants keep their engine values (proc_py_const.pas), so
    # the rest of the plugin can reference them unconditionally
    DIRWATCH_START = 0
    DIRWATCH_STOP = 1
    DIRWATCH_GET_STATE = 3
    DIRWATCH_EVENT_ADDED = 0
    DIRWATCH_EVENT_REMOVED = 1
    DIRWATCH_EVENT_MODIFIED = 2
    DIRWATCH_EVENT_RENAMED = 3
    DIRWATCH_STATE_OFF = 0
    DIRWATCH_STATE_POLL_ONLY = 1
    DIRWATCH_STATE_NATIVE = 2
    DIRWATCH_STATE_NATIVE_FALLBACK = 3

from cudatext import (TIMER_START_ONE, TIMER_STOP,
                      TREE_ITEM_ENUM_EX, TREE_ITEM_GET_PROPS,
                      tree_proc, timer_proc)

from .utils import log_error

#: the plugin's own cap on watched folders. The core's watcher
#: service keeps ONE global budget of 64 watched folders for the
#: whole app (cMaxFolders in proc_dirwatch.pas), shared with the
#: app's own opened-file watching - every opened document's folder
#: occupies a slot too. 32 leaves the app its share and covers any
#: realistic project tree level; what does not fit is not lost, it
#: just keeps the timer poll and the interaction triggers.
WATCH_MAX_FOLDERS = 32

#: the one-shot debounce of the reconcile after fold/unfold bursts:
#: a refresh restoring 50 saved unfold levels fires on_unfold (and
#: on_fold) per node - one reconcile 300 ms after the LAST of them
#: walks the settled tree once instead of fifty times mid-restore.
DIRWATCH_RECONCILE_MS = 300


def _api_dirwatch_proc(*args):
    """dirwatch_proc, or None when the API is not there (the watcher
    code never calls it otherwise - this exists so the smoke tests
    can stub the whole surface in one place)."""
    if not API_PRESENT:
        return None
    return dirwatch_proc(*args)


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
    """True when the native watcher may run for this Command: the
    CudaText build has the dirwatch API, the OS is Windows (see the
    module docstring for why the other OSes keep the timer poll),
    and both the master auto-refresh switch and the watcher option
    are on."""
    return (API_PRESENT
            and os.name == 'nt'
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
    ICON_DIR - the poll round skips those, the watcher is exactly
    for the first file landing in them."""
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
    """The watch set of ONE Command: {watch_key: (path, callback)}
    plus the reconcile diff. The callbacks are per-folder closures
    cached for as long as the watch lives - the engine keys a watch
    by its callback string and the cudatext.py wrapper keys that by
    str(callable), so the very same object must START and STOP the
    watch (a fresh closure for the same folder would be a NEW key
    and leak the old watch until the app exits)."""

    def __init__(self, cmd):
        self.cmd = cmd
        #: {watch_key(path): (path, callback)}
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
        form, the form every other trigger uses)."""
        cmd = self.cmd

        def _on_dirwatch_event(tag, dw_path, filename, action, native):
            return cmd._dirwatch_event(path, filename, action, native)

        return _on_dirwatch_event

    def _stop(self, key):
        path, cb = self._watches.pop(key)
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

    def reconcile(self):
        """Match the watch set to the CURRENT visible tree: stop the
        watches whose folder left the visible set, start one per new
        visible folder (a START which fails - the folder vanished, a
        dead mode, the engine's 64-folder budget full - is simply
        not armed; the folder keeps the poll/interaction triggers
        and is retried on the next reconcile). Returns the number of
        armed watches."""
        want = {}
        for p in desired_folders(self.cmd):
            want[watch_key(p)] = p
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, p in want.items():
            if key in cur:
                continue
            cb = self._make_callback(p)
            try:
                ok = bool(_api_dirwatch_proc(DIRWATCH_START, cb, p, ''))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb)
            # a failed START is not cached: the next reconcile
            # retries the folder (a cheap call, no disk I/O)
        return len(cur)
