"""Lazy auto-refresh of the project tree (issues #6721/#6328):

Folders are re-scanned at the MOMENTS the user interacts with the tree,
never in the background: no watcher threads, no per-plugin monitors
(what the #6721 discussion converged on). The principle is the old
"lazy consistency" idea - refresh what the user is looking at, when you
look at it - taken all the way: the lazy refreshes are the ONLY
mechanism here, not a fallback beside a watcher (CudaText's core
watcher is a separate story, #6328).
One re-scan is ONE os.scandir of ONE folder plus an in-memory list
compare - #6328's point: a readdir+compare is cheap; a native watcher
only matters for changes which happen while nobody touches the tree,
and that case stays for the core's watcher (issue #6328).

TRIGGERS (each one guarded - see _autorefresh_blocked):

- CLICK on any folder node: the agreed #6721 behavior ("option 2"):
  the folder under the click is re-scanned, and so is the PARENT of a
  clicked FILE node (its rows live in the parent's level).
- EXPAND (tree_on_unfold): the level refill already re-reads the
  folder synchronously - nothing more to do there, but the TTL cache
  is refreshed so a click right after an expand does not re-scan the
  same folder.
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
runs through the SAME per-entry rules and the SAME ordering the
unfiltered expand uses (keep_dir_entry / sort_dir_entries in the
package - scan_dir_entries is their synchronous composition), so the
rows can never disagree with an expand. When nothing differs, the tree
is not touched at all - no repaint, no selection churn, the
scroll/selection never jump. When rows really changed, only the
changed spans are deleted/inserted in place under TREE_LOCK; the
folder's own unfold state is kept, and the selected node is
re-selected by its PATH (handles are not stable across deletes) when
it still exists.

WHO scans: NOBODY in the background - the main thread does, exactly
like the manual F5 refresh always did (action_refresh_int scans the
visible levels synchronously and is the proof that a main-thread
scandir is the fast path on a healthy system). A scan runs in TIME
SLICES on the UI timer: each FolderScanner.step() consumes entries
for at most SCAN_SLICE_BUDGET_MS, then returns to the message loop,
so a huge folder (or a system whose per-syscall cost is inflated by an
AV/filter driver) costs the UI a short hiccup per tick instead of one
long freeze; a folder which fits into one slice behaves EXACTLY like
the synchronous manual refresh. There are no threads at all: nothing
can be abandoned half-run, no zombie scans can pile up behind a
wedged mount, and the GIL is never contended (the original worker
model degraded exactly that way: a 20 s "stuck" bailout leaked a
daemon thread per trigger, and the pile-up then made every later scan
slower - several workers serialized inside the same filter driver).

A folder which cannot answer AT ALL (an unplugged USB disk, a dropped
network mount) can still block the ONE syscall its slice happens to be
in - that is the same exposure the synchronous expand and F5 have
always had, and it is the price of "no threads". The PER-FOLDER
CIRCUIT BREAKER on the Command side caps the repeats: a scan which
failed or crawled beyond SLOW_SCAN_MS pushes the folder into an
exponentially growing backoff window (BREAKER_BASE_SEC doubling up to
BREAKER_MAX_SEC), an explicit user action (a click on the node, F5)
bypasses it, and a clean fast scan resets it. One bad folder can
therefore cost the UI at most one blocked syscall per backoff window,
never a freeze again and again.

"if a scan is running, don't run another scan" - kept (ONE scanner at
a time; slices of two folders must not interleave) but NEVER for the
REQUESTS: dropping requests is what makes a folder miss updates. The
queue is coalescing instead: while a scan runs, requests pile into a
de-duplicated PENDING set and run when it ends, in request order. Two
more valves kill the useless repeats:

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
pure helpers and the scanner class.
"""

import os
import time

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

#: the repeating timer which drives the time slices of the running
#: main-thread scan (Command._autorefresh_tick). Short, so a sliced
#: scan of a big folder still finishes in a blink of wall time while
#: the UI keeps breathing between the slices.
SCAN_SLICE_TIMER_MS = 20
#: the wall-time budget of ONE slice: entries are consumed until it is
#: spent, then the tick returns to the message loop. A folder whose
#: whole scan fits into one budget (the normal local case) completes
#: without ever yielding - exactly the synchronous F5 behavior.
SCAN_SLICE_BUDGET_MS = 40

#: a folder whose accumulated scan WORK time (the sum of its slices,
#: idle gaps excluded) exceeds this counts as "crawling" and feeds the
#: per-folder circuit breaker: on a healthy local disk a scandir of a
#: few thousand entries is single-digit milliseconds, so this only
#: trips where the environment (AV/filter driver, a slow network
#: mount) makes every syscall expensive
SLOW_SCAN_MS = 5000
#: the breaker's backoff window for the FIRST strike of a folder; each
#: further failed/crawling scan doubles it
BREAKER_BASE_SEC = 30
#: ...capped at this (half an hour), so a permanently sick folder is
#: re-probed at most once per window instead of being dropped forever
BREAKER_MAX_SEC = 1800
#: the poll-round budget: with at least this many folders sitting in
#: the breaker's penalty box the environment (not the tree) is the
#: problem, and the optional polling round skips itself entirely -
#: the interaction triggers keep working for the healthy folders
BREAKER_MAX_LIVE = 5

#: the optional lightweight POLLING mode (the 'polling' option, on
#: a plain repeating timer): every 'polling_seconds' (60 by default,
#: never below 5) it runs EXACTLY the two cheap halves of the focus
#: round - the existence pass over every root node (one
#: os.path.exists per root) and a one-level scandir of the root
#: folders of the UNFOLDED nodes (see polling_round_folders) - and
#: only when there is an audience: the app ACTIVE (on_app_deactivate
#: clears the flag, the poll of a background app is pure disk noise)
#: and the panel VISIBLE (a hidden panel shows no rows worth
#: refreshing). It is lightweight by construction: no watchers, no
#: background threads, no recursive walks - a few stats of what the
#: tree already shows, every minute. Disabled ('polling': False) the
#: zero-cost interaction-driven model stays exactly as it is.
POLLING_DEFAULT_SEC = 60
POLLING_MIN_SEC = 5

#: keys which MOVE the tree selection and can therefore land on a
#: folder (letters belong to the type-ahead, they never move it);
#: VK codes: Up 38, Down 40, PageUp 33, PageDown 34, Home 36, End 35
NAVIG_KEYS = frozenset((33, 34, 35, 36, 38, 40))


class FolderScanner:
    """One main-thread, time-sliced re-scan of ONE folder - the manual
    F5-refresh model with NO threads at all.

    All work runs on the UI thread in bursts: each step() call
    consumes scandir entries for at most `budget_ms` of wall time and
    then returns, so the message loop stays alive between the bursts
    (a huge or filter-driver-slowed folder costs a short hiccup per
    tick, not one long freeze); a folder which completes within one
    budget behaves exactly like the synchronous manual refresh. The
    caller (Command._autorefresh_tick, on its timer) calls step()
    until it returns False, then applies .rows - the scanner keeps the
    old worker's .path/.rows result shape, so the apply side
    (_autorefresh_apply) did not change.

    The ignore rules and the ordering are NOT reimplemented here:
    step() pulls them lazily from the package (keep_dir_entry /
    sort_dir_entries - the same functions the unfiltered expand uses),
    so the rows can never disagree with an expand.

    .rows is None when the folder could not be read (missing,
    permissions, a dropped network drive) - the applying side marks
    the node with the red error icon then, exactly like before.
    .work_ms accumulates the real work time of all slices (the idle
    gaps between ticks excluded) - the breaker's "crawling" test on
    the Command side uses it, so a folder sliced over many ticks but
    cheap per syscall is NOT punished for the timer gaps."""

    def __init__(self, path, opts):
        self.path = path
        self.opts = dict(opts or {})
        #: the live os.scandir iterator, opened lazily in the first
        #: slice (the open is one potentially blocking syscall - it
        #: belongs inside a slice's budget, not in the constructor,
        #: which runs inside a click/key event handler)
        self.it = None
        #: the kept os.DirEntry objects, in scan order (sorted at the
        #: end by the shared sort_dir_entries)
        self.kept = []
        #: (name, path, is_dir)[] when finished, or None = unreadable
        self.rows = None
        self.done = False
        self.failed = False
        self.started = time.monotonic()
        self.work_ms = 0.0

    def step(self, budget_ms=SCAN_SLICE_BUDGET_MS):
        """Run ONE time slice. Returns True while the scan continues
        (call step() again on the next tick), False when this call
        finished the scan (.done set, .rows ready)."""
        t0 = time.monotonic()
        try:
            if self.it is None:
                # may raise OSError (the folder is gone/unreadable) -
                # handled by the except below: NOT an empty folder
                self.it = os.scandir(self.path)
            from . import keep_dir_entry
            for e in self.it:
                try:
                    if keep_dir_entry(e, self.opts):
                        self.kept.append(e)
                # intentional silence: the entry vanished between the
                # scandir and the stat - not in the level
                except OSError:
                    pass
                if (time.monotonic() - t0) * 1000.0 >= budget_ms:
                    return True
        except OSError:
            # the open failed, or the enumeration died mid-way: the
            # folder cannot be read - keep rows None so the applying
            # side marks the node with the red error icon instead of
            # emptying the level (the old worker's rule)
            self.failed = True
            self.done = True
            self.work_ms += (time.monotonic() - t0) * 1000.0
            return False
        self.work_ms += (time.monotonic() - t0) * 1000.0
        # iterator exhausted: sort with the shared ordering and build
        # the row tuples (e.is_dir() is cached from keep_dir_entry -
        # no new syscall)
        try:
            from . import sort_dir_entries
            rows = []
            for e in sort_dir_entries(self.kept, self.opts):
                try:
                    rows.append((e.name, e.path, e.is_dir()))
                # intentional silence: the entry vanished mid-sort
                except OSError:
                    pass
            self.rows = rows
        except Exception as ex:
            log_error('Project Manager: auto-refresh scan failed '
                      'for "{}": {}'.format(self.path, ex))
            self.rows = None
            self.failed = True
        self.done = True
        return False


def scan_rows(path, opts):
    """(name, path, is_dir)[] children of one folder with the plugin's
    ignore rules and ordering applied - the SAME rows the unfiltered
    expand shows (the shared keep_dir_entry/sort_dir_entries is the
    single source of the rules: the tree can never disagree with an
    expand). Synchronous, main thread, one giant slice - used by the
    fallback paths and by tests."""
    s = FolderScanner(path, opts)
    while not s.done:
        s.step(10 ** 9)
    return s.rows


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
