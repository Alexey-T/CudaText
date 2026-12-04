"""Lazy auto-refresh of the project tree (issues #6721/#6328):

Folders are re-scanned at the MOMENTS the user interacts with the tree,
never in the background: no watcher threads, no polling timers, no
per-plugin monitors (what the #6721 discussion converged on). The
principle is the old "lazy consistency" idea - refresh what the user
is looking at, when they look at it - taken all the way: the lazy
refreshes are the ONLY mechanism here, not a fallback beside a
watcher (CudaText's core watcher is a separate story, #6328).
One re-scan is ONE os.scandir of ONE folder plus an in-memory list
compare - #6328's point: a readdir+compare is cheap; a native watcher
only matters for changes which happen while nobody touches the tree,
and that case stays for the core's watcher (issue #6328).

TRIGGERS (each one guarded - see _autorefresh_blocked):

- CLICK on any folder node: the agreed #6721 behavior ("option 2"):
  the folder under the click is re-scanned, and so is the PARENT of a
  clicked FILE node (its rows live in the parent's level).
- EXPAND (tree_on_unfold): the level refill already re-reads the
  folder - nothing more to do there, but the TTL cache is refreshed so
  a click right after an expand does not re-scan the same folder.
- KEY NAVIGATION: a one-shot debounce timer (AUTOREFRESH_KEY_DEBOUNCE_MS)
  after the LAST Up/Down/Home/End/PageUp/PageDown. Arrowing through 40
  nodes queues ONE rescan, of the folder the selection finally rests
  on - and only when it rests on a folder (a FILE selection queues
  that file's PARENT folder). The selection must really have MOVED
  since the previous request (a key event which kept the same node is
  not a navigation).
- FOCUS RETURN (on_app_activate - the app-activation event): the
  user came back from the file manager/terminal/browser, the tree is
  stalest now. Two halves, at most once per
  AUTOREFRESH_FOCUS_MIN_SEC seconds (the repeated app-focus spam of
  the user alt-tabbing is then free):
  * the EXISTENCE pass over every root node (focus_roots_existence):
    one os.path.exists per root, no scandir - the red dead-icon goes
    on for a gone path, off for a path which came back;
  * the CONTENT round over the VISIBLE and UNFOLDED levels only
    (focus_round_folders, a walk over the FILLED levels only - never
    deeper), at most AUTOREFRESH_FOCUS_MAX_DIRS of them. A FOLDED
    level is never content-scanned: it shows no rows, the expand
    re-reads it the moment the user opens it.

WHAT is re-scanned: only the folder itself - never its parents, never
its siblings, never anything recursive; expanded SUB-folders are not
touched (they get their own rescan when the user lands on them).

HOW the tree is updated - "diff, don't rebuild": every re-scanned
folder keeps a cached SNAPSHOT of its children rows. The fresh scandir
runs through scan_dir_entries(), the SAME function the unfiltered
expand and the filter worker use, so the rows can never disagree with
an expand. When nothing differs, the tree is not touched at all - no
repaint, no selection churn, the scroll/selection never jump. When
rows really changed, only the changed spans are deleted/inserted in
place under TREE_LOCK; the folder's own unfold state is kept, and the
selected node is re-selected by its PATH (handles are not stable
across deletes) when it still exists.

WHO scans: ONE background _RescanWorker thread at a time (the
_FilterWorker pattern: it NEVER calls the CudaText API, only the disk;
the UI thread polls it with a repeating timer and applies the result).
A slow network folder cannot freeze the panel and cannot stack
workers.

"if a scan is running, don't run another scan" - kept for the WORKER
(one at a time; several would stack and eat the panel) but NEVER for
the REQUESTS: dropping requests is what makes a folder miss updates.
The queue is coalescing instead: while a worker runs, requests pile
into a de-duplicated PENDING set and run when the worker ends, in
request order. Two more valves kill the useless repeats:

- per-folder TTL (AUTOREFRESH_DIR_TTL_MS): a folder scanned inside the
  window is skipped outright - not even queued. This is the answer to
  "user does app focus again and again": within the TTL the focus
  trigger is a free no-op, and outside it the folder really was not
  looked at for that long, so one scandir is justified;
- only ONE pending copy per folder (a set, not a list).

The whole feature sits behind the 'autorefresh' option (default ON,
checkbox in the Project Manager options dialog).

The UI-thread state lives on the Command object (self._ar_* attrs,
declared as class attributes like the other state) so a pickled
command from an old session keeps working; this module holds only the
pure helpers and the worker class.
"""

import os
import time
import threading

from cudatext import (TIMER_START, TIMER_STOP,
                      TREE_ITEM_ADD, TREE_ITEM_DELETE, TREE_ITEM_ENUM_EX,
                      TREE_ITEM_GET_PROPS, TREE_LOCK, TREE_UNLOCK,
                      tree_proc)

from .utils import log_error

#: one-shot debounce of the keyboard navigation: ms after the LAST
#: Up/Down/Home/End/PageUp/PageDown before the folder under the
#: (resting) selection is queued
AUTOREFRESH_KEY_DEBOUNCE_MS = 350
#: a folder re-scanned inside this window is skipped outright (not
#: even queued): nothing the user has not already seen can be in it
AUTOREFRESH_DIR_TTL_MS = 2000
#: the focus trigger re-scans at most this many unfolded visible folders
AUTOREFRESH_FOCUS_MAX_DIRS = 50
#: ...and at most once per this many seconds, however often focus returns
AUTOREFRESH_FOCUS_MIN_SEC = 2.0
#: the repeating timer polling the running re-scan worker (the
#: _filter_progress_tick pattern)
AUTOREFRESH_POLL_MS = 120

#: the optional lightweight POLLING mode (the 'polling' option, on
#: a plain repeating timer): every 'polling_seconds' (60 by default,
#: never below 5) it runs EXACTLY the two cheap halves of the focus
#: round - the existence pass over every root node (one
#: os.path.exists per root) and a one-level scandir of the root
#: folders of the UNFOLDED nodes (see polling_round_folders). It
#: is lightweight by construction: no watchers, no background
#: threads, no recursive walks - a few stats of what the tree
#: already shows, every minute. Disabled ('polling': False) the
#: zero-cost interaction-driven model stays exactly as it is.
POLLING_DEFAULT_SEC = 60
POLLING_MIN_SEC = 5

#: how long a running re-scan may take before the tick abandons it as
#: STUCK (a wedged network mount never answers; a local scandir is
#: milliseconds): the worker is dropped, the queue is pumped, the
#: feature cannot die on one bad folder
AUTOREFRESH_STUCK_MS = 20000

#: keys which MOVE the tree selection and can therefore land on a
#: folder (letters belong to the type-ahead, they never move it);
#: VK codes: Up 38, Down 40, PageUp 33, PageDown 34, Home 36, End 35
NAVIG_KEYS = frozenset((33, 34, 35, 36, 38, 40))


class _RescanWorker(threading.Thread):
    """One background re-scan of ONE folder (the _FilterWorker pattern:
    touches ONLY the disk, never the CudaText API - the UI thread polls
    .done with a timer and then applies .rows itself). Daemon; it only
    ever scandirs one directory, so a wedged network mount hangs this
    worker, never the panel."""

    def __init__(self, path, opts):
        threading.Thread.__init__(self)
        self.daemon = True
        self.path = path
        self.opts = dict(opts or {})
        self.cancel = False
        self.done = False
        #: (name, path, is_dir)[] of the folder, or None when it could
        #: not be read (the applying side marks the node ICON_BAD then)
        self.rows = None

    def run(self):
        # .done MUST become True on EVERY exit path: the UI-side timer
        # polls `done` to apply and pump the queue - a worker which
        # dies without done (an import error below, an early return)
        # stalls the timer forever and every later trigger piles into
        # _ar_pending, never to run: the whole feature looks dead
        # while nothing crashed. try/finally is the whole fix.
        try:
            from . import scan_dir_entries
            rows = []
            try:
                entries = scan_dir_entries(self.path, self.opts)
                if entries is None:
                    # the folder cannot be read (missing, permissions,
                    # a dropped network drive): NOT an empty folder -
                    # keep None so the applying side marks the node
                    # with the red error icon instead of emptying the
                    # level
                    self.rows = None
                    return
                for e in entries:
                    try:
                        rows.append((e.name, e.path, e.is_dir()))
                    # intentional silence: the entry vanished between
                    # the scandir and the stat - not in the level
                    except OSError:
                        pass
                self.rows = rows
            except Exception as ex:
                log_error('Project Manager: auto-refresh scan failed '
                          'for "{}": {}'.format(self.path, ex))
                self.rows = None
        finally:
            self.done = True


def scan_rows(path, opts):
    """(name, path, is_dir)[] children of one folder with the plugin's
    ignore rules and ordering applied - the SAME rows the unfiltered
    expand shows (scan_dir_entries is the single source of the rules:
    the tree can never disagree with an expand). Synchronous - used by
    the fallback path on slow-but-local folders and by tests; the
    worker uses the same scan via its run()."""
    w = _RescanWorker(path, opts)
    w.run()
    return w.rows


def rows_equal(a, b):
    """True when two snapshots are the same rows in the same order: an
    in-memory string-list compare, the cheap thing #6328 asks for (no
    re-walk, no stat pass, no rebuild)."""
    if a is None or b is None:
        return a is b
    if len(a) != len(b):
        return False
    for (n1, p1, d1), (n2, p2, d2) in zip(a, b):
        if n1 != n2 or p1 != p2 or d1 != d2:
            return False
    return True


def rows_diff(old, new):
    """Which rows really changed between two ordered snapshots:
    (indices_of_old_to_delete, rows_to_insert). `ins` entries are
    (position_in_new, row) - the position the row takes in the FINAL
    list, so an apply = delete the dead indices (back-to-front), then
    insert the new rows at their final positions (ascending).

    Rows are unique by path (one folder lists a child once), so the
    diff is a plain set compare over the paths with the position taken
    from `new` - no merge walk needed, and the apply is a stable
    two-pass. A duplicate path in a list (cannot happen in one scandir)
    is tolerated: the first occurrence wins the set membership."""
    old_keys = [r[1] for r in old]
    new_keys = [r[1] for r in new]
    keep = set(old_keys) & set(new_keys)
    dels = [i for i, k in enumerate(old_keys) if k not in keep]
    ins = [(j, row) for j, (row, k) in enumerate(zip(new, new_keys))
           if k not in keep]
    return dels, ins


def focus_round_folders(cmd):
    """Folder paths the FOCUS trigger re-scans when the user comes
    back to CudaText - the CONTENT scans only:

    the folders whose tree nodes are FILLED-IN and UNFOLDED, in tree
    order, at most AUTOREFRESH_FOCUS_MAX_DIRS entries. This is
    exactly what the user can see of the tree: what is visible is
    worth one scandir, what is folded away is not (the expand
    re-reads it anyway the moment the user opens it).

    Deliberately NOT here: any root node's own folder just for being
    a root. A COLLAPSED root shows nothing of its content - scanning
    it would be pure waste (the expand scans it later on demand);
    an UNFOLDED root is already covered by the walk above. What the
    focus round DOES do for root nodes is the CHEAP existence pass
    (focus_roots_existence): one os.path.exists per root, no scandir,
    flipping the red dead-icon on/off - see there."""
    res = []
    if not cmd.tree:
        return res
    limit = AUTOREFRESH_FOCUS_MAX_DIRS

    def walk(node):
        for it in tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, node) or []:
            if len(res) >= limit:
                return
            d = it.get('data', '')
            if not d or not it.get('sub_items'):
                continue
            prop = tree_proc(cmd.tree, TREE_ITEM_GET_PROPS, it['id'])
            if prop and not prop.get('folded', True):
                res.append(d)
                walk(it['id'])

    items = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, 0) or []
    if items:
        walk(items[0]['id'])
    return res


def polling_round_folders(cmd):
    """The POLLING round's scan list: the ROOT FOLDERS of the
    tree's UNFOLDED nodes - one level each, no recursion. This is
    deliberately a SUBSET of the focus round's list (which walks
    the whole visible tree, at most AUTOREFRESH_FOCUS_MAX_DIRS of
    it): the poll only re-reads the top level of what is unfolded,
    which catches new/gone/renamed children of every open folder
    cheaply; deeper levels keep being refreshed by the interaction
    triggers (expand, click, keys, focus) as always. Every entry is
    the 'data' path of an unfolded node with children."""
    res = []
    if not cmd.tree:
        return res
    limit = AUTOREFRESH_FOCUS_MAX_DIRS

    def walk(node):
        for it in tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, node) or []:
            if len(res) >= limit:
                return
            d = it.get('data', '')
            if not d or not it.get('sub_items'):
                continue
            prop = tree_proc(cmd.tree, TREE_ITEM_GET_PROPS, it['id'])
            if prop and not prop.get('folded', True):
                res.append(d)
                walk(it['id'])

    items = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, 0) or []
    if items:
        walk(items[0]['id'])
    return res


def focus_roots_existence(cmd, mark_bad, mark_ok):
    """The CHEAP half of the focus round: the EXISTENCE check of
    every root node's own path - one os.path.exists per root, no
    scandir, no content read. A root whose folder/file went away on
    disk gets the red error icon (mark_bad), a dead-marked root whose
    path came BACK gets its normal icon (mark_ok). This is what
    answers 'deleted the tracked folder in the file manager, came
    back' even when the root is COLLAPSED: the red icon needs no
    content, and the content itself is refreshed by the expand when
    the user opens it.

    mark_bad / mark_ok are callables the caller passes (they touch
    the tree API and the icon helpers of the Command class - this
    module stays API-free). Each gets the tree node handle.
    Returns the number of roots whose icon state CHANGED."""
    changed = 0
    if not cmd.tree:
        return 0
    items = tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, 0) or []
    if not items:
        return 0
    for it in tree_proc(cmd.tree, TREE_ITEM_ENUM_EX, items[0]['id']) or []:
        d = str(it.get('data', '') or '')
        if not d or d == '.':
            continue
        # the favorites-section header and its children are copies of
        # nodes which exist (almost always) in the project level too;
        # the icon key differs by caller: the engine's ENUM_EX dict
        # says 'img', GET_PROPS says 'icon' - read either
        ico = it.get('img', it.get('icon', -1))
        if ico == cmd.ICON_FAV:
            continue
        exists = os.path.exists(d)
        marked = ico in (cmd.ICON_BAD, cmd._icon_bad_red_index())
        if not exists and not marked:
            mark_bad(it['id'])
            changed += 1
        elif exists and marked:
            mark_ok(it['id'])
            changed += 1
    return changed

