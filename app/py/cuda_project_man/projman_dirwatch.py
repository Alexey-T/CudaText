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

WHAT is watched - exactly the folder levels ON SCREEN: a folder node
which is UNFOLDED, and every ancestor of it unfolded too, has its
children rows visible, so its path goes into the watch set. A folded
folder shows no rows - the expand re-reads the level the moment the
user opens it, a watch would be pure cost. The set is walked BREADTH
FIRST (roots before their children) and capped at WATCH_MAX_FOLDERS
(the engine keeps a global budget of 1024 watched folder records
shared with the app's own watching of opened documents - the plugin's
cap of 512 leaves the app and other plugins their half); what does
not fit keeps the interaction triggers. The same path can sit in the
tree TWICE (a Favorites copy next to the real node, issue #6681) -
the walk dedupes by path, one watch covers both rows (the apply finds
the real node).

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
filter went stale (the sort mode changed - see notify_filter) is
re-STARTed with the SAME closure: the API moves an already-watching
callback to the new params, and the engine keys its folder records by
(path, recursive, filter), so the old watch dies with the old record.
A folder which vanished between the walk and the START, or a full
engine budget, simply fails the START - the folder keeps the
interaction triggers and is retried on the next reconcile.

HOW the watches are armed - DIRWATCH_START with recursive=False,
fallback=True, the 'watcher_interval' option as the interval and the
narrow notify_filter mask. fallback=True is deliberate: a folder
which cannot run native (some network shares reject
ReadDirectoryChangesW; a notify-buffer overflows in a burst; a share
drops offline) DEGRADES to the engine's own poll instead of dying -
the tree keeps following the disk, the engine re-snapshots quietly,
and when the folder comes back it heals itself (a share reconnect's
files arrive as one ADDED burst). The interval matters only to that
poll face (native watches ignore it): 60000 ms by default - one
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
filters them (nothing runs while a drag/filter owns the tree, and
nothing runs while the app is inactive - the app-focus round re-syncs
the visible levels on return) and queues the folder with watcher=
True: the per-folder TTL is BYPASSED (the disk really changed after
the last scan, whenever that ran - the TTL exists to dedupe TRIGGERS,
not to swallow real changes; a 500-file build still costs at most
one scan plus one follow-up: the queue coalesces), but the circuit
breaker is RESPECTED (a folder whose scans crawl keeps its backoff
window). A hidden PANEL does not drop events, unlike the inactive
app: the engine already did the disk read, the event carries a real
change, and applying it to the hidden tree is CHEAPER than dropping
it - a drop would have to be healed by a full visible-levels rescan
when the panel is shown again, the apply already IS that refresh,
folder by folder. MODIFIED events - pure content saves - cannot move
a row except under the mtime/size sorts and are dropped elsewhere
(MOD_SORTS); the engine's poll cannot detect renames at all (they
arrive as REMOVED+ADDED) and its native face reports a rename as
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


def available(cmd):
    """True when the engine watcher may run for this Command: the
    'watcher' option is on. That is the WHOLE gate - the watcher is
    an independent trigger of the scan pipeline, not a child of the
    'autorefresh' option (the lazy interaction triggers): either one
    works alone, and the focus round which heals the watcher's
    dropped events runs whenever either is on."""
    return bool(cmd.options.get('watcher', True))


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
        path, cb, _flt, _interval = self._watches.pop(key)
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

        Which watches poll is the engine's answer, per folder:
        GET_STATE POLL_ONLY - every watch polls (non-Windows, or the
        app option file_watch='poll'), stop them all; NATIVE_FALLBACK
        - a mixed set, DIRWATCH_GET_LIST names the folder records
        which run by poll ('mode'='poll', or 'dead' - a record no
        watcher may poll, defensive), stop only those; NATIVE -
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
        polled = set()
        for it in lst:
            if not isinstance(it, dict) or it.get('kind') != 'folder':
                continue
            if str(it.get('mode', '')) in ('poll', 'dead'):
                polled.add(watch_key(it.get('path', '')))
        if not polled:
            return 0
        stopped = 0
        for key in [k for k in self._watches if k in polled]:
            self._stop(key)
            stopped += 1
        return stopped

    def reconcile(self):
        """Match the watch set to the CURRENT visible tree: stop the
        watches whose folder left the visible set, start one per new
        visible folder, re-start the ones whose notify filter or
        interval went stale (a START which fails - the folder
        vanished, the engine's folder budget full - is simply not
        armed; the folder keeps the interaction triggers and is
        retried on the next reconcile). Returns the number of armed
        watches.

        This is also the RESUME half of the deactivation suspend:
        a watch stopped by suspend_poll_watches is simply absent
        from the bookkeeping, so the diff STARTs it again - with a
        fresh silent snapshot in the engine, exactly the semantics
        the suspend relies on (the app-focus content round which
        runs after it is what makes the tree correct)."""
        flt = notify_filter(self.cmd)
        interval = poll_interval(self.cmd)
        want = {}
        for p in desired_folders(self.cmd):
            want[watch_key(p)] = p
        cur = self._watches
        for key in [k for k in cur if k not in want]:
            self._stop(key)
        for key, p in want.items():
            if key in cur and cur[key][2] == flt \
                    and cur[key][3] == interval:
                continue
            cb = cur[key][1] if key in cur else self._make_callback(p)
            try:
                # recursive=False: only the level on screen; the
                # engine itself filters folded levels away. fallback=
                # True: a folder which cannot run native degrades to
                # the engine's poll instead of dying (self-healing
                # network shares, overflow-proof bursts). interval:
                # the poll face's cadence, see poll_interval.
                ok = bool(dirwatch_proc(
                    DIRWATCH_START, cb, p, '',
                    recursive=False, fallback=True,
                    interval=interval, filter=flt))
            except Exception as ex:
                log_error('Project Manager: cannot watch "{}": {}'
                          .format(p, ex))
                ok = False
            if ok:
                cur[key] = (p, cb, flt, interval)
            elif key in cur:
                # a re-START which fails has already MOVED (dropped)
                # the old watch in the engine - forget it, the next
                # reconcile retries the folder fresh
                del cur[key]
            # a failed START is not cached: the next reconcile
            # retries the folder (a cheap call, no disk I/O)
        return len(cur)
