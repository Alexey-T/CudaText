import os
import sys
import re
import collections
import heapq
import json
import copy
import functools
import string
import time
import threading
from fnmatch import fnmatch
from pathlib import Path, PurePosixPath
from .projman_glob import *
from .store import (STATE_KEYS, migrate_options_file, store_read,
                    store_update)
from .projman_backup import ProjectFileBackups, DEFAULT_BACKUP_COUNT, DEFAULT_BACKUP_FOLDER
from . import projman_autorefresh as _ar
from . import projman_dirwatch as _dw
from .projman_os_sort import os_name_key
from .projman_trash import (send_to_trash, trash_label,
                             trash_supported, delete_permanently)
from .utils import (editor_default_metrics, font_row_h,
                    log_error, option_font_size)

from cudatext import *
from cudatext_keys import *
import cudatext_cmd

from cudax_lib import CONFIG_LEV_USER_ONLY, get_opt, get_translation
_   = get_translation(__file__)  # i18n

from . import favorites as _favorites
try:
    _favorites.init_on_start()
except Exception:
    log_error('Project Manager: favorites startup failed')

IS_WIN = os.name == 'nt'
IS_MAC = sys.platform == 'darwin'

S_CTRL_API = 'm' if IS_MAC else 'c'
S_CTRL_NAME = 'Meta' if IS_MAC else 'Ctrl'

# on_state code of the "UI theme changed" app event; the constant is
# missing in older cudatext.py builds, so a literal fallback is kept
try:
    APPSTATE_THEME_UI
except NameError:
    APPSTATE_THEME_UI = 21

# the two DEFAULT toolbar icon sets (app/data/projtoolbaricons): the same
# artwork as black and as white. When one of them is configured, the
# plugin auto-picks the variant the current UI theme needs (issue #6632):
# a 'black' theme gets the white icons, a 'white'/'grey' theme the black
# ones. Any other set (feather_*, a custom folder) is the user's own
# choice and is never re-picked.
ICONS_DEFAULT = 'default_16x16'
ICONS_DEFAULT_WHITE = 'default_white_16x16'

#: space between the toolbar's icon buttons (unscaled px, multiplied
#: by the UI scale at runtime): every icon button's width is set to
#: icon size + 2x this value, REPLACING the theme's default gap
#: (ATFlatControls' GapForAutoSize = 8 px per button, which made the
#: buttons too wide for the panel's factory width and wrapped them
#: to a second line). 2 = two px gap at each side of every icon (the
#: 7 buttons total ~140 px, which the factory panel width - wide
#: enough for the old 8 buttons at gap 1, ~144 px - still fits in
#: one line); 0 = the icons touch each other; raise/lower it for
#: more/less air. See
#: Command.toolbar_apply_icon_spacing.
TOOLBAR_ICON_SPACING = 2


def get_theme_category():
    """Color category of the current UI theme: 'black' (a dark theme)
    or 'grey' (a light one, what theme authors may also call 'white'),
    estimated from the LUMINOSITY of the EDITOR BACKGROUND COLOR - the
    editor is the largest colored surface of the UI, and dark/light
    themes differ in it clearly (the preinstalled themes are far from
    any threshold: their editor backgrounds measure 13-47 vs 224-255
    on the 0-255 luminosity scale). This is how the maintainer wants
    plugins to detect the category (PR #6636: "plugins should detect
    the category by reading and analysing the theme's colors. no new
    keys in themes") - an earlier round used a 'category' JSON key in
    the theme files, which was reverted: the key made every theme
    add-on expect an update, and CudaText's own theme save-cycle
    dropped it anyway. On any error '' (unknown)."""
    try:
        d = app_proc(PROC_THEME_UI_DICT_GET, '')
        # the int color is TColor, $00BBGGRR
        c = int(d['EdTextBg']['color']) & 0xFFFFFF
        r, g, b = c & 0xFF, (c >> 8) & 0xFF, (c >> 16) & 0xFF
        if 0.299 * r + 0.587 * g + 0.114 * b < 128:
            return 'black'
        return 'grey'
    # intentional silence: old CudaText builds without the theme-dict
    # API, or a theme without the key - 'unknown' is the right answer
    except Exception:
        return ''


ctypes = None
if IS_WIN:
    try:
        import ctypes
    except (ImportError, ModuleNotFoundError):
        pass

PROJECT_EXTENSION = ".cuda-proj"
PROJECT_DIALOG_FILTER = _("CudaText projects") + "|*" + PROJECT_EXTENSION
PROJECT_UNSAVED_NAME = _("(No project)")
NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD, NODE_FAV = range(5)
#: NODE_FAV marks the tree's 'Favorites' section header (the attached
#: favorites of the current project): not a path node, every handler
#: treats it as its own kind (no open, no fold, its own context menu)
OS_SUFFIX = app_proc(PROC_GET_OS_SUFFIX, '')

#: delay (ms) after the last keystroke in the tree filter field before
#: the (possibly slow) filtered scan starts: it walks the whole project
#: tree recursively, and running it per keystroke hammered the disk
FILTER_APPLY_DELAY_MS = 400

#: cache of tree node icons: (name, is_dir, locked) -> icon index.
#: The lexer detection per file name is not free, and the filtered
#: fill asks for thousands of icons
_icon_cache = {}
DEF_SES = 'default'+OS_SUFFIX+'.cuda-session'
# Suffix of the internal session created by the automatic import of the
# current (external) session when an old-format project file is opened:
# appended to the external session's name, e.g. 'default' ->
# 'default auto-imported' (a number is appended on collisions).
# Deliberately NOT translated: a session name is DATA stored inside the
# project file, it must stay identical for every UI language (same rule
# as the 'imported' fallback name in action_import_external_session).
AUTO_IMPORT_TAG = ' auto-imported'

# Dedicated migration guide for the old project file format, which the
# v2-upgrade dialog offers to open: readme/upgrade_v2.txt. The whole
# file is about the v2 upgrade, so _open_plugin_doc_v2() simply opens
# it at the top -- no scrolling to a section inside the long readme is
# needed. readme.txt keeps a short "UPGRADE TO PROJECT FILE FORMAT V2"
# section that mentions this file; keep the file name in sync with that
# section (tests assert the file exists and that the readme mentions it).
DOC_FILE_V2 = 'upgrade_v2.txt'

def _ensure_default_session_file():
    """Make sure settings/DEF_SES exists on disk, creating an EMPTY
    session file when it does not (issue #6735).

    The plugin's 'Close project' switches the app session to DEF_SES and
    loads its file; CudaText's load exits BEFORE closing any tab when the
    target file is missing, so without this helper a deleted default
    session forced the close into the close_all_tabs fallback, whose
    `if ed_handles()` cancel-check can never see an empty editor
    (cmd_FileCloseAll always leaves one fresh empty Untitled tab) - every
    close read as cancelled, the app session was re-pointed at the just
    closed project, and the ~40 s session autosave then wrote the
    current state into that unloaded project file. Recreating the file
    here keeps the normal load path (which closes the tabs itself,
    promptless, under APPSTATE_SESSION_LOAD_BEGIN_PRE) alive.

    The empty file carries the group-view defaults the core itself would
    write (DoOps_SaveHistory_GroupView: 'groups' and 'grp' sub-keys, with
    the core's own default values) - the same shape a brand-new
    default.cuda-session gets from CudaText's own session save, so the
    load restores the single default tab group instead of keeping
    whatever group layout the closed project left on screen.

    Best effort: an unwritable settings dir (read-only install, locked
    file) is reported to the console/statusbar and the caller keeps
    working (the fallback branch of 'Close project' still handles a
    missing file). Returns True when the file exists afterwards."""
    fn = os.path.join(app_path(APP_DIR_SETTINGS), DEF_SES)
    if os.path.isfile(fn):
        return True
    try:
        _write_text_file_atomic(fn, '{\n  "groups": 0,\n  "grp": {\n    "panel": "5000,5000",\n    "pages": "5000,5000;"\n  }\n}\n')
    except OSError as ex:
        # not log_error(): no exception is being handled here, the plain
        # OSError message is the whole story
        print(_('Project Manager: cannot create the default session file'
                ' %s: %s') % (fn, ex))
        msg_status(_('Cannot create the default session file'))
        return False
    msg_status(_('Created empty default session: ') + DEF_SES)
    return True

global_project_info = {}
sort_order = 'ext'

#==========================================================
# background filtering of the project tree
#
# The filtered scan walks the WHOLE project recursively; on a big
# folder tree that takes seconds, so it runs in a background THREAD
# (pure os calls, no CudaText API - the API is not thread-safe). The
# worker makes exactly ONE pass over the disk (every folder is listed
# at most once, no re-scans, no cached listings - the old listing
# cache kept millions of os.DirEntry objects in RAM while scanning a
# drive-sized project and CudaText's memory grew by gigabytes) and
# builds the result as a LAZY TREE INDEX instead of a flat row list:
# parent folder path -> [(name, path, is_dir), ...].
#
# What the filtered tree shows (the matching rules):
#   - a FILE whose name matches the filter;
#   - a FOLDER whose own name matches, or which contains (at any
#     depth) a matching node - so the path down to every match shows.
#     A name-matching folder does NOT bring its whole content: its
#     children follow the same two rules.
#
# The live behavior the user sees:
#   - typing hides every non-matching node AT ONCE (the instant view
#     of _filter_start shows only the name-matching root nodes);
#   - while the scan runs, the status line counts the matches so far,
#     and every progress tick REBUILDS the visible tree from the
#     worker's partial index: a folder appears the moment a match is
#     found inside it, and a folder the user expanded gets every new
#     finding as it comes (nothing shows only when nothing was found
#     yet - the rebuild is skipped while the worker has no news);
#   - cancelling the search KEEPS the findings so far (the tree is
#     rebuilt from a cleaned snapshot of the partial index);
#   - when the scan finishes, the tree is rebuilt from the final
#     index; deeper levels load LAZILY when their folder is expanded
#     (instant, no disk access) - a huge match list never floods the
#     tree at once, and expanding a folder while the filter is active
#     costs exactly as little as expanding it without a filter.
#==========================================================

#: interval (ms) of the UI timer which polls the running filter worker
FILTER_PROGRESS_MS = 150

#: how many search keywords the filter field's history keeps (the
#: dropdown of its 'combo'): 30 - roomy (the request), and the combo's
#: DropDownCount is 20 so the list scrolls only past that, fine
FILTER_HISTORY_MAX = 30

#: debounce (ms) of the applied tree-filter keyword's commit into the
#: history: the typing must pause this long for the keyword to count
#: as settled (committing per keystroke would fill the history with
#: every prefix of what the user typed). The same value the Favorites
#: window's filter uses - one rule for both fields
FILTER_HISTORY_DELAY_MS = 3000


def _secs_str(secs):
    """Elapsed seconds for the filter's status texts, one decimal
    ('0.4 s', '12.7 s'): the value is informational, not a
    measurement instrument."""
    return '{:.1f}'.format(max(0.0, float(secs)))


def _direntry_ordering(path, order):
    """Sort key of one os.DirEntry / pathlib.Path for an explicit
    sort order (the same rules Command.node_ordering_direntry applies
    to the visible tree). Module-level so the background worker can
    use it without touching the plugin state."""
    isfile = path.is_file()
    if order == 'ext':
        key = _file_ext(path.name).upper() if isfile else ''
    elif order == 'name':
        # the OS file browser's order (see projman_os_sort): Windows
        # Explorer / the Finder / the Linux file managers, with the
        # old .upper() order as the fallback when natsort failed to
        # load
        key = os_name_key(path.name)
    elif order == 'size':
        key = -path.stat().st_size if isfile else ''
    elif order == 'size-':
        key = path.stat().st_size if isfile else ''
    elif order == 'mtime':
        key = -path.stat().st_mtime if isfile else ''
    elif order == 'mtime-':
        key = path.stat().st_mtime if isfile else ''
    elif order == 'ctime':
        key = -path.stat().st_ctime if isfile else ''
    elif order == 'ctime-':
        key = path.stat().st_ctime if isfile else ''
    else:
        key = ''
    return isfile, key, path.name.upper()


def scan_dir_entries(fn, opts):
    """Children of a folder as os.DirEntry objects, with the ignore
    rules from the given options dict applied and sorted like the
    tree; None when the folder cannot be read. Symlinked folders are
    skipped (no cycles). NOT cached: the filtered scan walks each
    folder once anyway, and a cache of the whole walk lived in RAM
    for gigabytes on drive-sized projects (see the "background
    filtering" note above). One uncached scandir of a single folder
    is what the normal (unfiltered) tree expand does too - it is
    fast.

    Called on the UI thread AND from the background filter worker
    (os.scandir is safe to call from several threads)."""
    try:
        entries = list(os.scandir(fn))
    # intentional silence: unreadable folder (permissions, dropped
    # network drive) - the caller skips it
    except OSError:
        return None
    res = [e for e in entries if keep_dir_entry(e, opts)]
    return sort_dir_entries(res, opts)


def keep_dir_entry(e, opts):
    """The per-entry ignore rules of scan_dir_entries, extracted so
    that ALL the scan paths - the synchronous expand/F5 refill, the
    background filter worker and the time-sliced main-thread
    auto-refresh scanner (projman_autorefresh.FolderScanner) - share
    ONE filtering implementation and the tree rows can never disagree.
    True = the entry is shown, False = it is ignored."""
    try:
        is_dir = e.is_dir()
    # intentional silence: the entry vanished / is unreadable
    except OSError:
        return False
    if is_dir and e.is_symlink():
        return False
    # the opened project's .cuda-proj file never shows in the tree
    # (issue #6696); 'proj_file' is injected by the callers that
    # build tree rows (the filter worker, the fallback scan)
    proj_file = str(opts.get("proj_file", "") or "")
    if proj_file and path_equals(e.path, proj_file):
        return False
    if opts.get("no_hidden", True) and is_hidden_direntry(e):
        return False
    no_files = str(opts.get("no_files", "") or "")
    no_dirs = str(opts.get("no_dirs", "") or "")
    msk = no_dirs if is_dir else no_files
    if msk and is_mask_listed(e.name, msk):
        return False
    # the '.gitignore' option: the masks of the ROOT node owning the
    # ENTRY (resolved per entry - the children of the root itself are
    # owned by it too, the scanned folder alone would miss them). The
    # snapshot list comes in opts ('gitignore' = [(root, files masks,
    # dirs masks), ...], taken once on the UI thread - see
    # Command._gitignore_snapshot)
    gi = opts.get('gitignore') or []
    if gi:
        gi_files, gi_dirs = gitignore_masks_for(e.path, gi)
        msk = gi_dirs if is_dir else gi_files
        if msk and is_mask_listed(e.name, msk):
            return False
    return True


def sort_dir_entries(res, opts):
    """Order a list of os.DirEntry objects the way the tree shows
    them (the sort half of scan_dir_entries, extracted for the same
    single-source-of-rules reason as keep_dir_entry)."""
    order = opts.get('sort_order', 'ext')
    if order != '':
        try:
            return sorted(res, key=lambda p: _direntry_ordering(p, order))
        # intentional silence: an entry vanished during the sort -
        # keep the unsorted order
        except OSError:
            return res
    res.sort(key=lambda e: (not e.is_dir(), e.name.upper()))
    return res


class _FilterWorker(threading.Thread):
    """Background scan for the tree filter. Walks the project's root
    nodes ONCE and builds the LAZY TREE INDEX of the result:
        {parent folder path: [(name, path, is_dir), ...]}
    (the project root's children live under the key ''). The UI thread
    rebuilds the visible part of the tree from this index on every
    progress tick, so the index must be readable WHILE the scan runs:
      - every scanned folder gets an OPTIMISTIC row in its parent's
        bucket at once (the final cleanup drops the rows of the folders
        in which no match was ever found);
      - `live` collects the folders allowed to show: folders whose own
        name matches, and every ancestor folder of a match - so a
        folder row shows from the moment the scan finds a match inside
        it, and the whole path down to a match is visible at once.

    The matching rules (what the filtered tree shows):
      - a FILE whose name matches the filter;
      - a FOLDER whose own name matches, or which contains (at any
        depth) a matching node. A name-matching folder does NOT bring
        its whole content: its children follow the same two rules.

    SCAN ORDER: the walk is ITERATIVE with an explicit queue, driven by
    PRIORITIES (`pri`, {folder path: tier}, lower = sooner - see
    Command._filter_scan_priorities): tier 1 is the folder of the file
    in the current editor tab, tier 2 the folder of the tree selection,
    tier 3 the folders the user expanded, tier 4 everything else. The
    `pri` map holds ONLY the tier target folders; a scanned folder's
    effective priority comes from _pri_of(): the best tier among the
    targets RELATED to it - a target which CONTAINS it (the whole
    SUBTREE of a target is scanned with the target's tier, so a big
    expanded/selected folder is FINISHED before the queue moves on to
    the next tier) or which is INSIDE it (the path DOWN to a target:
    its ancestors must be walked first to reach it). Each tier is
    therefore scanned as one uninterrupted region, and only then does
    the next tier start. Inside one priority the order is breadth-
    first (a heapq with (priority, seq, path); seq keeps the queue
    FIFO for equal priorities). With no priorities (no editor file,
    nothing selected, nothing expanded) this is exactly the old
    plain breadth-first walk.

    The worker NEVER calls the CudaText API (not thread-safe) - it only
    touches the disk. The UI thread polls .done/.count/.version with a
    timer and reads .res/.live while the scan runs; a new filter text
    cancels the previous worker co-operatively (the .cancel flag is
    checked around every folder). The walk is ITERATIVE (an explicit
    queue), not recursive: a drive-deep folder chain cannot hit
    Python's recursion limit, and the breadth-first order makes the
    live tree grow where the user looks at it (shallow levels first)."""

    def __init__(self, text, roots, pri=None):
        threading.Thread.__init__(self)
        self.daemon = True
        self.text = text
        #: [(spath, sname, is_dir)] of the project's root nodes,
        #: pre-filtered and sorted by the UI thread
        self.roots = roots
        #: {folder path: priority} of the folders to scan first (see the
        #: class docstring); None = no priorities, plain BFS order
        self.pri = pri or {}
        #: snapshot of the options which rule the scan
        self.opts = {}
        #: monotonic clock at worker CREATION: the base of the live
        #: 'searching... N match(es) so far, X s' status and of the
        #: total a finished search reports (read by the UI thread: a
        #: single float read is safe)
        self.t0 = time.monotonic()
        #: total scan seconds, set once when the scan ends (done=True)
        self.t_total = 0.0
        self.cancel = False
        #: matches found so far - files whose name matches plus folders
        #: whose name matches (a folder which only CONTAINS matches is
        #: not itself a match): the live counter of the status line
        self.count = 0
        #: the PARTIAL lazy index, readable by the UI thread WHILE the
        #: scan runs: {parent path: [(name, path, is_dir)]}. During the
        #: walk buckets are only ever APPENDED to; the final cleanup
        #: REPLACES bucket lists instead of mutating them, so a
        #: concurrent UI read is always a consistent snapshot (CPython
        #: list/dict reads are safe against that)
        self.res = {}
        #: folder paths whose row is allowed to SHOW in the live tree: a
        #: folder whose own name does not match the filter stays hidden
        #: until the scan finds a match INSIDE it - the exact rule the
        #: live filtered tree follows. A marked folder always implies
        #: its ancestors are marked too
        self.live = set()
        #: bumped on every index/live change, so the UI timer can skip
        #: idle refreshes (e.g. the worker stuck on one slow network
        #: folder)
        self.version = 0
        #: the finished result: {parent path: [(name, path, is_dir)]}
        #: (cleaned of the optimistic rows; None when cancelled)
        self.tree = None
        #: memoized _pri_of() results, filled by the worker thread only
        self._pri_cache = {}
        self.done = False

    def _mark_chain(self, path):
        """Mark the folder `path` and every ancestor folder up to the
        top as live-visible. Early-exits on an already-marked folder
        (chains are always marked whole, so a marked folder implies
        that all its ancestors are marked too). Harmlessly also marks
        paths above the project roots: no tree row exists for them."""
        live = self.live
        p = path
        while p and p not in live:
            live.add(p)
            nxt = os.path.dirname(p)
            if nxt == p:
                break
            p = nxt

    def _pri_of(self, path):
        """Effective scan priority of a folder: the best (lowest) tier
        among the `pri` targets RELATED to it -
          - a target which CONTAINS the folder: the whole SUBTREE of a
            target folder is scanned with the target's tier, so a big
            selected/expanded folder is completely FINISHED before the
            queue moves on to the next tier (this is what keeps a tier
            contiguous - the bug the FIFO interleave used to cause);
          - a target which is INSIDE the folder: the path DOWN to a
            target must be walked first to reach it, so the ancestors
            of a target share its tier;
          - the folder's own entry, when it is a target itself.
        Folders with no related target get +inf (no priority: plain
        breadth-first among the rest). Memoized: a folder is looked up
        once."""
        p = self._pri_cache.get(path)
        if p is not None:
            return p
        pr = _rtrim_sep(path)
        best = None
        for q, qp in self.pri.items():
            # q contains path: path is inside q's subtree
            # path contains q: path is an ancestor of q
            if path_contains(q, pr) or path_contains(pr, q):
                if best is None or qp < best:
                    best = qp
        p = best if best is not None else float('inf')
        self._pri_cache[path] = p
        return p

    def run(self):
        try:
            res = self.res
            flt = self.text.lower()
            self._pri_cache = {}
            # priority queue: (priority, seq, path). seq keeps the order
            # FIFO for equal priorities; the plain integer priorities of
            # `pri` always beat 'inf' (float compares fine with int)
            queue = []
            seq = 0
            # roots: every root FOLDER gets its (optimistic) top-level
            # row immediately, so the top level of the live tree is
            # complete from the very start (a root folder shows as soon
            # as a match is found inside it, a name-matching root at
            # once); a root FILE only shows when its name matches
            for spath, sname, is_dir in self.roots:
                if is_dir:
                    res.setdefault('', []).append((sname, spath, True))
                    if flt in sname.lower():
                        self.count += 1
                        self._mark_chain(spath)
                    heapq.heappush(queue, (self._pri_of(spath), seq, spath))
                    seq += 1
                elif flt in sname.lower():
                    res.setdefault('', []).append((sname, spath, False))
                    self.count += 1
            self.version += 1
            while queue:
                if self.cancel:
                    break
                _, _, path = heapq.heappop(queue)
                for e in scan_dir_entries(path, self.opts) or []:
                    if self.cancel:
                        break
                    if e.is_dir():
                        # optimistic row: hidden (not live) until a
                        # match is found inside, or the name matches
                        res.setdefault(path, []).append(
                            (e.name, e.path, True))
                        if flt in e.name.lower():
                            self.count += 1
                            self._mark_chain(e.path)
                        # a subfolder gets its OWN priority (its own
                        # 'pri' entry, else the one it contains, else
                        # the parent's): a folder on the path down to
                        # the focused folder outranks the siblings of
                        # its parent, so the focused branch is walked
                        # to the bottom before anything else
                        heapq.heappush(queue, (self._pri_of(e.path),
                                               seq, e.path))
                        seq += 1
                    elif flt in e.name.lower():
                        res.setdefault(path, []).append(
                            (e.name, e.path, False))
                        self.count += 1
                        # a match was found: the folder chain above
                        # the file becomes visible at once
                        self._mark_chain(path)
                self.version += 1
            if not self.cancel:
                # final cleanup: drop the optimistic rows of the folders
                # in which no match was ever found (the live tree never
                # showed them - the UI filters folder rows by `live`);
                # buckets which end up empty are removed completely, so
                # the finished index holds only real findings
                cleaned = {}
                for key, bucket in res.items():
                    rows = [r for r in bucket
                            if not r[2] or r[1] in self.live]
                    if rows:
                        cleaned[key] = rows
                self.tree = cleaned
                self.version += 1
        except Exception:
            # a bug in the filter scan must not hang the panel: log it
            # with the traceback and show an empty result
            log_error('Project Manager: tree filter scan crashed')
            self.tree = {}
        finally:
            # the total search time (the status line and the statusbar
            # report it when the scan ends)
            self.t_total = time.monotonic() - self.t0
            self.done = True


# Project file format version written by this plugin. Files without a
# "version" key are the old format (version 1) and are upgraded on open.
PROJECT_FORMAT_VERSION = 2

DRAG_HOVER_TIMER_CALLBACK = 'module=cuda_project_man;cmd=_drag_hover_tick;'


def load_project_file(path):
    """Load and validate a .cuda-proj file.
    Returns (data, error): exactly one of them is non-None.
    `data` is the parsed JSON dict; `error` is a string 'kind[:detail]'
    with kind one of: io, empty, json, type, nodes, sessions."""
    try:
        with open(path, encoding='utf8') as fin:
            text = fin.read()
    except OSError as ex:
        return None, 'io: %s' % ex

    if not text.strip():
        return None, 'empty'

    try:
        data = json.loads(text)
    except ValueError as ex:
        return None, 'json: %s' % ex

    if not isinstance(data, dict):
        return None, 'type'

    nodes = data.get('nodes')
    if nodes is not None:
        if not isinstance(nodes, list) or not all(isinstance(n, str) for n in nodes):
            return None, 'nodes'

    sessions = data.get('sessions')
    if sessions is not None and not isinstance(sessions, dict):
        return None, 'sessions'

    return data, None


def normalize_project_data(data):
    """Ensure a project dict has all standard keys with correct types.
    Only adds missing keys / fixes types; never removes user keys.
    - last_session: name of the session that was used last; filled when a
      session is switched to, and loaded when the project is opened.
    Does not touch the 'version' key (managed by the save/open code)."""
    if not isinstance(data, dict):
        data = {}
    if not isinstance(data.get('nodes'), list):
        data['nodes'] = []
    else:
        data['nodes'] = [n for n in data['nodes'] if isinstance(n, str)]
    if not isinstance(data.get('vars'), list):
        data['vars'] = []
    if not isinstance(data.get('mainfile'), str):
        data['mainfile'] = ''
    if not isinstance(data.get('unfold'), list):
        data['unfold'] = []
    if not isinstance(data.get('sessions'), dict):
        data['sessions'] = {}
    if not isinstance(data.get('last_session'), str):
        data['last_session'] = ''
    return data


def make_project_backup(path):
    """Copy a project file to a backup next to it, before an automatic
    upgrade rewrites the file. Backup name: '<file>.bak'; if that name is
    already taken (an earlier upgrade, or the user's own file), a
    timestamped name '<file>.<yymmdd_hhmmss>.bak' is used — an existing
    backup is never overwritten.
    Returns the backup path, or None when the copy failed (read-only
    folder, locked file, ...)."""
    from datetime import datetime
    import shutil
    p = Path(path)
    bak = p.with_name(p.name + '.bak')
    if bak.exists():
        stamp = datetime.now().strftime('%y%m%d_%H%M%S')
        bak = p.with_name('%s.%s.bak' % (p.name, stamp))
        if bak.exists():
            return None
    try:
        shutil.copy2(str(p), str(bak))
    except OSError:
        log_error('Project Manager: cannot make the backup copy '
                  + str(bak))
        return None
    return bak


def is_session_name(s):
    allowed = string.ascii_letters+string.digits+'., ()-+_$%='
    for ch in s:
        if not ch in allowed:
            return False
    return True


def write_json_file(path, data):
    """Write `data` as pretty JSON to `path`, atomically: the JSON goes to a
    temporary file next to the target first, which then replaces the target
    in one step. A crash / power loss / full disk in the middle of the write
    can never leave a truncated file behind — for a .cuda-proj file that
    would lose ALL project data (nodes + every embedded session). Either
    the file is replaced completely, or the previous complete file stays
    intact and the error propagates to the caller (callers report OSError
    to the user)."""
    _write_text_file_atomic(path, json.dumps(data, indent=2))

def _write_text_file_atomic(path, text):
    """Write already-serialized `text` to `path` atomically (see
    write_json_file). Shared by the JSON writer and the surgical single-key
    editor of _set_last_session_in_file."""
    tmp = str(path) + '.tmp' + str(os.getpid())
    try:
        with open(tmp, 'w', encoding='utf8') as fout:
            fout.write(text)
        os.replace(tmp, str(path))
    finally:
        # the replace didn't happen -> remove the temp file
        if os.path.exists(tmp):
            try:
                os.unlink(tmp)
            # intentional silence: best-effort cleanup of the temp file
            except OSError:
                pass

# Helpers for the surgical single-key editor of _set_last_session_in_file:
# locating a JSON key in the raw text of a .cuda-proj without parsing it.
def _quote_is_structural(text, pos):
    """True when the '"' at text[pos] is a structural JSON quote (opening/
    closing a key or value), not an escaped one inside a string value: an
    escaped quote is preceded by an odd number of backslashes."""
    i = pos - 1
    bs = 0
    while i >= 0 and text[i] == '\\':
        bs += 1
        i -= 1
    return bs % 2 == 0

def _find_structural_keys(text, key):
    """Positions of the (quoted) JSON key `key` (e.g. '"last_session"')
    in `text`, counting only occurrences whose opening quote is structural.
    Uses str.find (C-speed scanning): a regex finditer over the tens of MB
    of a .cuda-proj with embedded session texts costs hundreds of ms, this
    costs one linear memmem pass. A string VALUE which happens to equal the
    key text can still show up here (its quotes are structural too) — the
    caller tolerates that by requiring exactly one hit and verifying the
    colon, and falls back to the safe full rewrite otherwise."""
    res = []
    pos = text.find(key)
    while pos != -1:
        if _quote_is_structural(text, pos):
            res.append(pos)
        pos = text.find(key, pos + 1)
    return res

def _file_open(fn, options=''):
    gr = ed.get_prop(PROP_INDEX_GROUP)
    #print('Opening file in group %d'%gr)
    file_open(fn, group=gr, options=options)

# don't allow spaces and punctuation in file extension
EXT_CH = string.ascii_letters + string.digits + '.-_'

def _file_ext(fn):
    _, s = os.path.splitext(fn)
    for ch in s:
        if not ch in EXT_CH:
            return ''
    return s

def _file_editor(fn):
    for h in ed_handles():
        e = Editor(h)
        if e.get_prop(PROP_FN, '*')==fn:
            return e
    return None

# https://stackoverflow.com/questions/377017/test-if-executable-exists-in-python
def which(program):
    def is_exe(fpath):
        return os.path.isfile(fpath) and os.access(fpath, os.X_OK)

    fpath, fname = os.path.split(program)
    if fpath:
        if is_exe(program):
            return program
    else:
        for path in os.environ["PATH"].split(os.pathsep):
            exe_file = os.path.join(path, program)
            if is_exe(exe_file):
                return exe_file

    return None

def project_variables():
    """
    gives dict with "project variables", which is ok for using from other plugins,
    e.g. ExtTools.
    add to names {} or $() if you want.
    1) predefined var ProjMainFile (defined by right-click menu in ProjMan)
    2) predefined var ProjDir (dir of .cuda-proj file)
    3) other vars are defined by user in Proj Properties dialog.
    """
    res = collections.OrderedDict()
    data = global_project_info
    res['ProjDir'] = os.path.dirname(data.get('filename', ''))

    fn = data.get('mainfile', '')
    res['ProjMainFile'] = fn
    res['ProjMainFileNameOnly'] = os.path.basename(fn)
    res['ProjMainFileNameNoExt'] = '.'.join(os.path.basename(fn).split('.')[0:-1])

    data = global_project_info.get('vars', [])
    for item in data:
        s1, s2 = item.split('=', maxsplit=1)
        res[s1] = s2
    return res

NodeInfo = collections.namedtuple("NodeInfo", "caption image")

_homedir = os.path.expanduser('~')
_appdir = os.path.dirname(app_path(APP_DIR_SETTINGS))

def collapse_macros(proj_dir, fn):
    if proj_dir and (fn+os.sep).startswith(proj_dir+os.sep):
        fn = fn.replace(proj_dir, '{ProjDir}', 1)
    if (fn+os.sep).startswith(_appdir+os.sep):
        fn = fn.replace(_appdir, '{AppDir}', 1)
    fn = fn.replace(os.sep, '/') if IS_WIN else fn
    return fn

def expand_macros(proj_dir, s):
    if proj_dir:
        s = s.replace('{ProjDir}', proj_dir, 1)
    s = s.replace('{AppDir}', _appdir, 1)
    return os.path.normpath(s)

def collapse_filename(fn):
    if (fn+'/').startswith(_homedir+'/'):
        fn = fn.replace(_homedir, '~', 1)
    return fn

def resolve_session_pointer(ptr):
    """Expand the file part of a session pointer the same way the app does
    (AppFile_Session): a pointer whose file part carries no directory names
    a file in the settings dir. The app stores such pointers with the
    settings dir stripped (AppSessionName_ForHistoryFile writes this into
    history.json), so history.json can contain e.g. 'sw.cuda-proj|/sessions/sw'
    for the project '<settings>/sw.cuda-proj'. Comparing that raw value with
    absolute project paths never matches and made on_start detach the
    project on every restart (issue #6591): resolve the pointer first."""
    if '|' not in ptr:
        return ptr
    fn, sep, rest = ptr.partition('|')
    if fn and not os.path.dirname(fn):
        fn = os.path.join(app_path(APP_DIR_SETTINGS), fn)
    return fn + sep + rest

#: file name of the app's "none" session (the core's cAppSessionNone,
#: proc_globdata.pas): the session CudaText activates when it restores
#: no session - "Restore session" (ui_reopen_session) off, or session
#: loading blocked by the command line (-ns, -nsl, file names with
#: ui_reopen_session_cmdline off). It owns no file: the core's
#: DoOps_SaveSession exits on this file name, nothing is ever written.
NONE_SESSION_FILENAME = '-.cuda-session'


def _session_restore_disabled():
    """True when CudaText's "Restore session" option (ui_reopen_session
    in user.json) is off. The app then restores NO session at start, and
    history.json's "session" key is empty - or holds a STALE pointer
    from before the option was switched off. Either way the pointer says
    nothing about a session being restored, so on_start must not judge
    by it: the project comes back on its own, with NO session loaded
    (the user turned sessions off).

    Read via cudax_lib.get_opt, not json.load: user.json allows '//'
    comments, stray commas and a BOM, and a strict parse would raise and
    silently fall back to 'not disabled'. get_opt parses all of that
    tolerantly and never raises on bad json (it logs and returns the
    default). CONFIG_LEV_USER_ONLY mirrors the core, which reads this
    option from user.json only (formmain_loadsave.inc, no entry in
    default.json); the default True matches the compiled-in default
    (proc_globdata.pas: ReopenSession:= true).

    Strictly `is False`: a missing key (fresh install - the option
    defaults to on), a foreign value, or a damaged settings dir must
    never look like 'disabled', or the plugin would detach a project
    whose session CudaText is restoring right now."""
    try:
        return get_opt('ui_reopen_session', True, CONFIG_LEV_USER_ONLY) is False
    # intentional silence: get_opt never raises on bad JSON, but the
    # default.json of a damaged install can still make its first call
    # fail (it is opened outside the tolerant parser); the option then
    # defaults to on and the startup pointer check stays in charge
    except Exception:
        return False


def _app_session_none_active():
    """True when the app's current session is the "none" session
    (NONE_SESSION_FILENAME). app_path(APP_FILE_SESSION) returns the
    session pointer with the settings dir prepended for dir-less file
    names (the core's AppFile_Session), so compare the base name of the
    file part, like the core's own IsNoneSessionActive does."""
    ptr = app_path(APP_FILE_SESSION)
    if not ptr:
        return False
    return os.path.basename(ptr.split('|', 1)[0]) == NONE_SESSION_FILENAME

def same_path(a, b):
    """Filename comparison tolerant to separators and (on Windows only)
    letter case, mirroring the app's SameFileName."""
    if not a or not b:
        return False
    return os.path.normcase(os.path.normpath(a)) == os.path.normcase(os.path.normpath(b))

def nice_filename(path):
    return os.path.basename(path) + ' ('+ collapse_filename(os.path.dirname(path)) + ')'


def is_simple_listed(name, masks):
    s = name.lower()
    for mask in masks.split(' '):
        if s.endswith(mask):
            return True
    return False

def is_mask_listed(s, masks):
    # the mask lists are ';'-separated (issue #6707: ';' is what apps
    # conventionally use, and a mask never needs the ';' char). Configs
    # of the fork builds that used '/' are migrated once at load (see
    # the 'mask_sep' handling in Command.__init__)
    for mask in masks.split(';'):
        r = fnmatch(s, mask)
        #print("fnmatch('%s', '%s') = %d"%(s, mask, int(r)))
        if r:
            return True
    return False


def parse_gitignore_lines(text):
    """The two ignore-mask list strings (files, dirs) built from the
    lines of ONE '.gitignore' file - the '.gitignore' option reduces
    the git rules to the plugin's base-name fnmatch masks, the very
    matching the 'no_files'/'no_dirs' options use. Comment lines ('#'),
    negations ('!') and sub-path rules ('docs/temp', 'a/**/b') cannot
    be expressed as base-name masks without hiding far too much, so
    they are skipped; a leading '/' (root-anchored) and a leading
    '**/' (any depth) are dropped; a trailing '/' marks a folders-only
    mask; a lone '*' (a white-list '.gitignore' built on negations) is
    skipped too - without its negations it would hide EVERYTHING.
    Every other rule hides both files and folders (the git meaning).
    Returns ('', '') when nothing applies."""
    fm, dm = [], []
    for line in str(text or '').splitlines():
        line = line.strip()
        if not line or line.startswith('#') or line.startswith('!'):
            continue
        while line.startswith('/'):
            line = line[1:]
        while line.startswith('**/'):
            line = line[3:]
        # a trailing '/' (the git folders-only marker) goes before the
        # sub-path check - 'build/' is a folder mask, not a sub-path
        dir_only = line.endswith('/')
        if dir_only:
            line = line[:-1]
        if not line or '/' in line or '**' in line or line == '*':
            continue
        if dir_only:
            dm.append(line)
        else:
            fm.append(line)
            dm.append(line)
    return ';'.join(fm), ';'.join(dm)


def is_subpath_of(path, parent):
    """True when path sits INSIDE parent (a strict descendant - path ==
    parent is False). Separator- and (on Windows) case-tolerant, like
    same_path."""
    if not path or not parent:
        return False
    p = os.path.normcase(os.path.normpath(str(path)))
    r = os.path.normcase(os.path.normpath(str(parent)))
    if len(r) > 1 and r.endswith(os.sep):
        r = r[:-1]
    # a single-char root ('/' or 'X:\\'): everything is inside it
    if len(r) == 1:
        return p.startswith(r) and p != r
    return p.startswith(r + os.sep)


def gitignore_masks_for(path, gitignores):
    """(files masks, dirs masks) of the '.gitignore' ROOTS owning the
    given path: the masks of EVERY owning root are joined (git applies
    every '.gitignore' along the way too). gitignores is the snapshot
    list [(root, files masks, dirs masks), ...]; ('', '') when no root
    owns the path."""
    fm, dm = [], []
    for root, fm_root, dm_root in gitignores or []:
        if (fm_root or dm_root) and is_subpath_of(path, root):
            if fm_root:
                fm.append(fm_root)
            if dm_root:
                dm.append(dm_root)
    return ';'.join(fm), ';'.join(dm)

# only Py 3.5 supports os.stat(s).st_file_attributes
# so this is to support Py 3.4
def is_hidden_win32(s):
    if not ctypes:
        return False
    try:
        attrs = ctypes.windll.kernel32.GetFileAttributesW(s)
        assert attrs != -1
        res = bool(attrs & 2)
    except (AttributeError, AssertionError):
        res = False
    return res

def is_hidden(s):
    if IS_WIN:
        if s=='':
            return False
        if s.endswith(':\\'):
            return False

        return is_hidden_win32(s)
        #try:
        #    return bool(os.stat(s).st_file_attributes & stat.FILE_ATTRIBUTE_HIDDEN)
        #except Exception:
        #    return True

    else:
        return os.path.basename(s).startswith('.')

#: Windows FILE_ATTRIBUTE_HIDDEN (dwFileAttributes bit 0x2), read
#: from the stat CPython builds out of the scandir find data - see
#: is_hidden_direntry
FILE_ATTRIBUTE_HIDDEN = 0x2

def is_hidden_direntry(e):
    """Hidden test for ONE os.DirEntry, straight from the directory
    scan data - NO second syscall. On Windows DirEntry.stat(
    follow_symlinks=False) is served from the scandir's find data
    (CPython builds it in DirEntry_from_find_data and caches it), so
    it replaces the old is_hidden(e.path) whose fresh
    GetFileAttributesW per entry cost more than the whole scan on
    systems where an AV/filter driver inflates metadata syscalls
    (observed: 75 s of GetFileAttributesW vs 2 ms for everything
    else, 467 entries). On a vanished/unreadable entry the answer is
    'not hidden' - the same answer is_hidden_win32 gave for
    GetFileAttributesW's INVALID_FILE_ATTRIBUTES."""
    if IS_WIN:
        try:
            st = e.stat(follow_symlinks=False)
            return bool(st.st_file_attributes & FILE_ATTRIBUTE_HIDDEN)
        except (OSError, AttributeError, ValueError):
            return False
    return e.name.startswith('.')

def is_win_root(s):
    return IS_WIN and s.endswith(':\\')

def _rtrim_sep(s):
    """Path without its trailing separator(s): 'D:\\' -> 'D:',
    '\\\\server\\share\\' -> '\\\\server\\share'. Needed to compare
    paths that keep/drop the trailing separator in different places
    (the tree, the saved nodes list, the OS dialogs). Tolerates
    pathlib.Path arguments (get_location_by_index returns them):
    os.fspath() turns Path into str, so 'Stop tracking' on the folder
    opened with "Open folder" no longer crashes with "'WindowsPath'
    object has no attribute 'rstrip'" when cur_dir holds a Path."""
    s = os.fspath(s)
    if not s:
        return s
    return s.rstrip('\\/' if IS_WIN else '/')

def path_equals(a, b):
    """True if the two paths are equal, IGNORING the trailing separator.
    The tree stores a root node's path as pathlib renders it, which KEEPS
    the backslash of a drive root ('D:\\') but DROPS it for a UNC root
    ('\\\\server\\share'), while the saved nodes list keeps what the
    folder dialog returned ('D:\\', '\\\\server\\share\\') - so an exact
    'x in nodes' compare failed for BOTH root kinds and 'Stop tracking'
    reported 'cannot find path' for a whole drive."""
    if not a or not b:
        return False
    if a == b:
        return True
    return _rtrim_sep(a) == _rtrim_sep(b)

def path_contains(parent, child):
    """True if 'child' is 'parent' itself or lies under it (the trailing
    separator is ignored on both sides; the boundary accepts both '\\'
    and '/', so mixed-separator paths compare correctly too)."""
    p = _rtrim_sep(parent)
    c = _rtrim_sep(child)
    if not p or not c:
        return False
    if c == p:
        return True
    # the char right after the common prefix must be a separator:
    # 'D:\\data' is under 'D:' but 'D:\\database' is NOT under 'D:\\data'
    return c.startswith(p) and len(c) > len(p) and c[len(p)] in '\\/'

def is_locked(s):
    if IS_WIN:
        if s.endswith(':\\'):
            return False
        return is_hidden_win32(s)
    else:
        return not os.access(s, os.R_OK)


def _open_folder_in_fileman(path):
    """Open the FOLDER 'path' itself in the OS file manager (no item
    selected inside it). Shared by "Open project folder", "Open
    containing folder" and the dead-path fallback of "Reveal in file
    manager". Returns False when the folder does not exist or the OS
    has no implementation."""
    path = str(path)
    if not path or not os.path.isdir(path):
        return False

    suffix = OS_SUFFIX
    if suffix=='':
        #Windows
        import subprocess
        subprocess.Popen(('explorer.exe', path), shell=True)
    elif suffix=='__mac':
        #macOS
        os.system('open "%s"' % path)
    elif suffix=='__haiku':
        #Haiku
        msg_status(_('Opening a folder in the file manager is not implemented for this OS'))
        return False
    else:
        #Linux and other Unixes
        os.spawnvp(os.P_WAIT, 'xdg-open', ('xdg-open', Path(path).as_uri()))
    return True


def _toolbar_add_btn(h_bar, hint, icon=-1, command=''):
    """Add a button to toolbar 'h_bar' and return its handle."""
    toolbar_proc(h_bar, TOOLBAR_ADD_ITEM)
    cnt = toolbar_proc(h_bar, TOOLBAR_GET_COUNT)
    h_btn = toolbar_proc(h_bar, TOOLBAR_GET_BUTTON_HANDLE, index=cnt-1)
    if hint=='-':
        button_proc(h_btn, BTN_SET_KIND, BTNKIND_SEP_HORZ)
    else:
        button_proc(h_btn, BTN_SET_KIND, BTNKIND_ICON_ONLY)
        button_proc(h_btn, BTN_SET_HINT, hint)
        if icon is not None and icon >= 0:
            button_proc(h_btn, BTN_SET_IMAGEINDEX, icon)
        button_proc(h_btn, BTN_SET_DATA1, command)
    return h_btn


def _time_am_pm():
    """Current local time as e.g. '4:23:07 AM' (12-hour clock, no
    leading zero, like the OS clock shows it) -- the timestamp of the
    console report of an automatic project backup."""
    from datetime import datetime
    return datetime.now().strftime('%I:%M:%S %p').lstrip('0')


def _with_backup_cause(cause):
    """Decorator for the Command methods which trigger session saves
    themselves. While a decorated method runs:

    - the automatic project backup made by its saves is labeled with
      `cause` in the console report ('Project Manager: project backup
      <cause> at <time>: ...');
    - its saves are NOT backed up one by one. One command can save the
      session several times in a row: 'Save session as...' saves the
      currently active slot AND the new one (two rewrites of the whole
      .cuda-proj), 'Save project as...' into a new path saves the old
      project's slot and the new file's slot. Backing every save up
      would rotate the backup set on half-done intermediate states --
      after 'Save session as...', the newest backup lacked the very
      session the command was creating, while another slot held the
      same state minus that session. So every APPSTATE_SESSION_SAVE_AFTER
      made inside the flow only REMEMBERS the project file it may have
      changed (on_state appends it to _backup_pending); ONE backup per
      remembered file is made when the OUTERMOST decorated method of
      the flow ends -- the final on-disk state, one rotation step.

    Only the OUTERMOST decorated method of a flow sets the label --
    action_save_project -> action_save_project_as -> session_save_as
    reports the action the user actually invoked ('on project save'),
    not the internal helper. Saves made while NO decorated method runs
    (CudaText's ~40 s session autosave, or its session manager writing
    the current session) keep the default label 'by timer' and are
    backed up immediately, one event at a time (single saves: nothing
    to coalesce)."""
    def deco(fn):
        @functools.wraps(fn)
        def wrapper(self, *args, **kwargs):
            outermost = not self._backup_flow
            prev = self._backup_cause
            if outermost:
                if not prev:
                    self._backup_cause = cause
                self._backup_pending = []
            self._backup_flow += 1
            try:
                return fn(self, *args, **kwargs)
            finally:
                self._backup_flow -= 1
                if outermost:
                    pending = self._backup_pending
                    label = self._backup_cause
                    self._backup_pending = []
                    self._backup_cause = prev
                    for fn_proj in pending:
                        self._backup_file_reported(fn_proj, label)
        return wrapper
    return deco


class Command:
    goto_history = []
    cur_dir = ''
    project_file_path = None
    # guard for on_state(APPSTATE_SESSION_SET): True while the plugin
    # itself changes the app session (see Command._set_session)
    _session_set_by_plugin = False

    # mouse movement (in px) after mouse-down, which starts a drag gesture
    # in the project tree (same value as LCL's default drag threshold)
    TREE_DRAG_THRESHOLD = 5
    # hovering a FOLDED folder node for this many seconds during a drag&drop
    # (inner drag&drop, or files dragged in from the OS file manager) unfolds
    # it, like OS file managers do
    TREE_UNFOLD_HOVER_SEC = 0.7
    # interval of the timer which runs the unfold-on-hover state machine:
    # events alone (mouse moves, on_drag_over) are not enough, the cursor is
    # often held STILL over a folder - exactly the case which must unfold
    DRAG_HOVER_TIMER_MS = 100
    # delay of the one-shot retry of the deferred watcher-event pump: when
    # the tree is STILL mid-gesture at a pump point, the events stay in
    # _dirwatch_deferred and this timer tries again until the tree is
    # stable (see _dirwatch_pump_soon). It is ALSO the grace of a drag-out
    # whose drop event is still in flight (see _drag_out_released): one
    # timer serves both, there is no second grace timer
    DIRWATCH_PUMP_RETRY_MS = 500
    #: time.monotonic() until which a kept dragged-out subject waits for
    #: its pending drop event (0.0 = no grace). Set by
    #: _end_drag_gesture(late=True), ended by the pump retry (see
    #: _drag_out_released)
    _drag_out_grace_until = 0.0

    title ="Project" # No _() here, the translation is offered in "translation template.ini".
    menuitems = (
        # item_caption, item_parent, item_types, item_action, item_hotkey
        #
        # The tree's right-click menu has these floors (see
        # generate_context_menu):
        #  - the "Project file" and "Project sessions" submenus on the
        #    PROJECT row (top), and on every row while the toolbar is
        #    hidden - the toolbar buttons are the other home of those
        #    commands;
        #  - the clicked item's common commands FLAT (parents "nodes",
        #    "dir", "file", "projnode");
        #  - ONE "More actions" submenu for the rare ones (parents
        #    "dir_more", "file_more", "extra", and "nodes" items
        #    which do not apply flat to the clicked node type);
        #  - the panel commands FLAT at the bottom (parent ""):
        #    Save project (project row / empty click), Refresh,
        #    Favorites, Options.
        # The "Project file" items (parent "proj") feed both the
        # toolbar's [Project file] button and the context submenu
        # (fill_project_file_menu is their single source). Every
        # command still exists in the Plugins menu.

        # ---- the toolbar's [Project file] menu
        (_("Create new empty project..."), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_new_project", ""),
        (_("Create new project from open tabs..."), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_save_session_as_project", ""),
        (_("Open project..."), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_open_project", ""),
        (_("Recent projects"), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "collect_recent_projects", ""),
        ("-", "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "", ""),
        (_("Save project"), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_save_project", ""),
        (_("Save project as..."), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_save_project_as", ""),
        (_("Backup project file now"), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_backup_project_now", ""),
        (_("Close project"), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_close_project", ""),
        (_("Open project folder"), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_open_project_folder", ""),
        ("-", "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "", ""),
        (_("Project properties..."), "proj", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_project_properties", ""),

        # ---- flat top: the project / a root node. The Add* items act
        # on the project, not on a nested node, so they are offered
        # only on the project row and on an empty click - NOT on the
        # Favorites header (they have nothing to do with favorites)
        # and not on a nested node. 'Stop tracking' and 'Clean up' are
        # flat on the project and on a level-1 node; for a nested node
        # they go to "More actions" (they act on the node's root)
        (_("Add folder..."), "nodes", [None, NODE_PROJECT], "cuda_project_man.action_add_folder", ""),
        (_("Add file..."), "nodes", [None, NODE_PROJECT], "cuda_project_man.action_add_file", ""),
        (_("Add current file"), "nodes", [None, NODE_PROJECT], "cuda_project_man.add_current_file", ""),
        (_("Add all opened files"), "nodes", [None, NODE_PROJECT], "cuda_project_man.add_opened_files", ""),
        ("-", "nodes", [None, NODE_PROJECT], "", ""),
        (_("Add folder of current file"), "nodes", [None, NODE_PROJECT], "cuda_project_man.add_current_dir", ""),
        (_("Add folders of all opened files"), "nodes", [None, NODE_PROJECT], "cuda_project_man.add_opened_dirs", ""),
        ("-", "nodes", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "", ""),
        # a dead node has no disk item any more, but its path string is
        # still known: the path commands work, they open the parent
        # folder / copy the path
        (_("Copy path"), "nodes", [NODE_BAD], "cuda_project_man.action_copy_path", ""),
        (_("Reveal in file manager"), "nodes", [NODE_PROJECT, NODE_BAD], "cuda_project_man.action_focus_in_fileman", ""),
        ("-", "nodes", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "", ""),
        (_("Stop tracking this folder/file"), "nodes", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_remove_node", ""),
        (_("Clean up missing paths..."), "nodes", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_remove_deleted_nodes", ""),

        # ---- flat top: the clicked folder (common verbs only)
        (_("New file..."), "dir", [NODE_DIR], "cuda_project_man.action_new_file", S_CTRL_NAME + "+N"),
        (_("New folder..."), "dir", [NODE_DIR], "cuda_project_man.action_new_directory", "F7"),
        ("-", "dir", [NODE_DIR], "", ""),
        (_("Cut"), "dir", [NODE_DIR], "cuda_project_man.action_cut", S_CTRL_NAME + "+X"),
        (_("Copy"), "dir", [NODE_DIR], "cuda_project_man.action_copy", S_CTRL_NAME + "+C"),
        (_("Paste"), "dir", [NODE_DIR], "cuda_project_man.action_paste", S_CTRL_NAME + "+V"),
        ("-", "dir", [NODE_DIR], "", ""),
        (_("Copy path"), "dir", [NODE_DIR], "cuda_project_man.action_copy_path", ""),
        ("-", "dir", [NODE_DIR], "", ""),
        (_("Rename..."), "dir", [NODE_DIR], "cuda_project_man.action_rename", "F2"),
        (_("Delete"), "dir", [NODE_DIR], "cuda_project_man.action_delete_directory", "Del"),
        ("-", "dir", [NODE_DIR], "", ""),
        (_("Find in folder..."), "dir", [NODE_DIR], "cuda_project_man.action_find_in_directory", ""),
        (_("Reveal in file manager"), "dir", [NODE_DIR], "cuda_project_man.action_focus_in_fileman", ""),

        # ---- flat top: the clicked file (common verbs only)
        (_("Open in default application"), "file", [NODE_FILE], "cuda_project_man.action_open_def", ""),
        (_("Set as main file"), "file", [NODE_FILE], "cuda_project_man.action_set_as_main_file", ""),
        ("-", "file", [NODE_FILE], "", ""),
        (_("Cut"), "file", [NODE_FILE], "cuda_project_man.action_cut", S_CTRL_NAME + "+X"),
        (_("Copy"), "file", [NODE_FILE], "cuda_project_man.action_copy", S_CTRL_NAME + "+C"),
        (_("Paste"), "file", [NODE_FILE], "cuda_project_man.action_paste", S_CTRL_NAME + "+V"),
        ("-", "file", [NODE_FILE], "", ""),
        (_("Copy path"), "file", [NODE_FILE], "cuda_project_man.action_copy_path", ""),
        ("-", "file", [NODE_FILE], "", ""),
        (_("Rename..."), "file", [NODE_FILE], "cuda_project_man.action_rename", "F2"),
        (_("Delete"), "file", [NODE_FILE], "cuda_project_man.action_delete_file", "Del"),
        ("-", "file", [NODE_FILE], "", ""),
        (_("Reveal in file manager"), "file", [NODE_FILE], "cuda_project_man.action_focus_in_fileman", ""),

        # ---- the single "More actions" submenu (rare object verbs)
        (_("Copy relative path"), "dir_more", [NODE_DIR], "cuda_project_man.action_copy_relative_path", ""),
        (_("Duplicate..."), "dir_more", [NODE_DIR], "cuda_project_man.action_duplicate", ""),
        (_("Add to ignore folders"), "dir_more", [NODE_DIR], "cuda_project_man.action_ignore_dir", ""),
        (_("Properties..."), "dir_more", [NODE_DIR], "cuda_project_man.action_get_properties", "Alt+Enter"),

        (_("Copy relative path"), "file_more", [NODE_FILE], "cuda_project_man.action_copy_relative_path", ""),
        (_("Duplicate..."), "file_more", [NODE_FILE], "cuda_project_man.action_duplicate", ""),
        (_("Add to ignore files"), "file_more", [NODE_FILE], "cuda_project_man.action_ignore_file", ""),
        (_("Properties..."), "file_more", [NODE_FILE], "cuda_project_man.action_get_properties", "Alt+Enter"),

        # a dead node's path string is still known (see the flat items
        # above); its file-type verbs are not
        (_("Copy relative path"), "dir_more", [NODE_BAD], "cuda_project_man.action_copy_relative_path", ""),

        (_("Go to main file"), "extra", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.goto_main", ""),
        (_("Open main file"), "extra", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.open_main", ""),
        (_("Go to file..."), "extra", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.menu_goto", ""),

        # ---- the project row's own commands (flat, project row only)
        (_("Close tabs not belonging to project"), "projnode", [NODE_PROJECT], "cuda_project_man.close_foreign_tabs", ""),
        (_("Close tabs not belonging to project (no prompt)"), "projnode", [NODE_PROJECT], "cuda_project_man.close_foreign_tabs_force", ""),

        # ---- flat bottom: the panel commands (Save project is added
        # from its "proj" item, so the toolbar menu and the tree menu
        # share one source)
        (_("Refresh"), "", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_refresh", "F5"),
        (_("Favorites"), "", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD, NODE_FAV], "favorites_submenu", ""),
        (_("Project Manager options..."), "", [None, NODE_PROJECT, NODE_DIR, NODE_FILE, NODE_BAD], "cuda_project_man.action_config", ""),
    )

    options = {
        # STATE KEYS ARE NOT HERE ANYMORE: "recent_projects" and
        # "opened_folder" (the "one folder" state, issue #6624) live in
        # the store file cuda_project_man_store.json (see store.py) -
        # the options file keeps only settings. They are loaded into
        # self.options at startup and saved by _save_state().
        # "Create new project from open tabs...": the last state of the
        # dialog's two checkboxes (add the files / the folders of the
        # open tabs as project nodes). Internal state like "on_start" -
        # never in the options dialog.
        "project_from_tabs_files": True,
        "project_from_tabs_folders": True,
        "no_files": "",
        "no_dirs": ".git;.svn",
        # marker of the one-way ';' migration of the two ignore-mask
        # lists above (see Command.__init__): '' = a config written by
        # a build older than the change: its '/' lists are migrated to
        # ';' once at load
        "mask_sep": "",
        "no_hidden": True,
        # read the '.gitignore' of every FOLDER root node (level-1
        # nodes only, never a nested folder's one) and hide files/
        # folders by its rules, exactly like the two ignore-mask
        # options above (base-name fnmatch masks, see
        # parse_gitignore_lines); default off
        "gitignore": False,
        "toolbar": True,
        "preview": True,
        "d_click": False,
        "goto_open": False,
        "sort_order": "ext",
        "always_sync": False,
        # lazy auto-refresh of the tree (see projman_autorefresh):
        # re-scan the folder under a click / the resting key selection /
        # the expanded unfolded folders on focus return; default on - it
        # costs one scandir per user interaction and never rebuilds an
        # unchanged level. In the watcher's polling modes this option is
        # the freshness net between the (possibly slow) poll ticks - see
        # 'watcher_mode' below
        "autorefresh": True,
        # the folder watcher's MODE - the event-driven half of the
        # 'Auto-refresh of folders' options, INDEPENDENT of
        # 'autorefresh' (the lazy interaction triggers): CudaText's
        # dirwatch API reports real disk changes of the tree's open
        # (unfolded) folders and the plugin refreshes the visible
        # levels at once - see projman_dirwatch. Every mode but
        # 'disabled' arms ENGINE watches (the engine's watcher
        # thread does every poll, the plugin runs no timer of its
        # own); Project Manager is a builtin of the same builds that
        # carry the API, so there is no fallback. While the app is
        # inactive, the polled watches are suspended and re-armed
        # (with the visible levels re-read) on return; native watches
        # stay armed. The values (a dropdown in the options dialog)
        # map to the API's DIRWMODE_* modes:
        # - 'native_fallback' (the dropdown's "Auto", the default) -
        #   DIRWMODE_NATIVE_FALLBACK: native events where the API
        #   works, and the engine's own background poll where it does
        #   not - a folder which rejects ReadDirectoryChangesW (some
        #   network shares, SMB1 servers), and EVERY watch on
        #   non-Windows, where the engine turns the whole mode into a
        #   poll watch (the API does not exist there). The native API
        #   is retried whenever the watch is re-STARTed - a
        #   fold/unfold, an option edit - the engine does not probe
        #   the share on a timer. The plugin never reads the app's
        #   "ui_notif_mode" option.
        # - 'native' - DIRWMODE_NATIVE, native or nothing: on
        #   non-Windows START returns False and nothing is watched;
        #   a Windows folder which rejects ReadDirectoryChangesW
        #   fails the START (or dies with a DIRWEVENT_ERROR event
        #   later) and keeps the interaction triggers until the next
        #   reconcile retries it
        # - 'poll' - DIRWMODE_POLL: the engine's watcher thread
        #   time-stamp-polls every watch (a folder level = one
        #   listing per interval, a single-file watch = one quick
        #   query per file), the native API is never tried
        # - 'disabled' - no watcher at all; the lazy interaction
        #   triggers are the whole story
        # Old configs which still say 'default' load as 'Auto'
        # (projman_dirwatch.mode_of).
        "watcher_mode": "native_fallback",
        # the interval of the watcher's POLL faces, milliseconds -
        # used wherever watching runs by polling: the 'poll' watcher
        # mode, non-Windows systems, and Windows folders which
        # degraded from the native API (native watches ignore it).
        # Each interval costs one background query per watched
        # subject in the engine's watcher thread, never on the UI
        # thread: a folder level is listed, a single-file watch gets
        # one quick per-file query instead. The default 60 s is
        # noise even on big trees, and the freshness between ticks
        # is covered by the 'autorefresh' interaction triggers -
        # which is exactly why a high value is the sane choice.
        # 0 means "the app's interval" (ui_notif_time - the same
        # knob which governs the notices of external changes of
        # opened tabs, a few seconds), and values below 50 are
        # raised to 50. Small values are EXPENSIVE where polling is
        # the only face: each interval costs one query per watched
        # subject
        "watcher_interval": 60000,
        "on_start": False,
        "on_start_activate": False,
        "favorites_add_opened_projects": False,
        # show the attachment columns of the Favorites window
        # ('Attached projects' on its Files/Folders tabs, 'Attachments'
        # on its Projects tab); default off - a simpler list, more
        # room for Name/Path (the attachments stay reachable in the
        # context menus / the "Attached projects" list commands)
        "favorites_show_attach_cols": False,
        "icon_theme": "vscode_16x16",
        "toolbar_theme": "auto",
        "backup_enabled": True,
        "backup_folder": DEFAULT_BACKUP_FOLDER,
        "backup_count": DEFAULT_BACKUP_COUNT,
        "projects_dir": "",
        # optional font-size overrides (whole points, 5..40; empty =
        # the engine defaults): 'ui_font_size' - the buttons and the
        # tree/list of the panel and the Favorites window;
        # 'edit_font_size' - every field where the user types (the
        # two filter fields, the edit rows of the options and
        # Project-properties dialogs, the options dropdowns) plus
        # the filter status line, which shows at the filter field's
        # font. See utils.option_font_size.
        "ui_font_size": "",
        "edit_font_size": "",
    }
    # Default options used as the base when loading from disk: any key
    # missing from the loaded file is filled in from here, so settings
    # stay fresh after adding/removing options in code. The
    # search-keyword HISTORY of the PROJECT TREE's filter is NOT here:
    # it is STATE, not a setting - it lives in the store file
    # cuda_project_man_store.json (STATE_KEYS, see store.py), like
    # recent_projects/opened_folder, and the Favorites window's filter
    # keeps its OWN separate history in its own store.

    tree = None
    tree_index = None
    h_dlg = None
    h_bar = None
    toolbar_imglist = None
    h_menu = None
    h_menu_cfg = None
    h_menu_pfile = None
    h_menu_add = None
    #: (button handle, icon file name) of the toolbar's icon buttons, in
    #: button order; filled in init_form_main, re-filled by
    #: toolbar_icons_load() (also on a UI theme change, when a default
    #: icon set re-picks its black/white variant)
    _toolbar_icon_btns = None
    #: name of the icon set currently loaded into the toolbar imagelist
    _toolbar_icons_name = ''

    #--- tree filter (the field above the tree) and type-ahead state
    #: current filter text ('' = no filtering)
    tree_filter = ''
    #: obsolete - was the Editor object of the 'editor_edit' filter
    #: index of the filter field's control (set in init_form_main;
    #: -1 before the panel is built, so key handling before that
    #: treats every keystroke as a tree keystroke)
    filter_ctl_index = -1
    #: Editor object of the 'editor_combo' filter field (None only
    #: when the control was not created - an old CudaText build; every
    #: read/write then sees '' and never raises)
    _filter_ed = None
    #: full (shown) width of the filter's (x) button, set in
    #: init_form_main; the hidden state collapses the button to w=0
    #: (see _filter_cancel_btn_update)
    _filter_cancel_w = 0
    #: image index of the red error icon (the dead-node marker);
    #: None until _icon_bad_red_index builds it once
    _icon_bad_red = None
    #: folds/selection captured when the filtering started, restored
    #: when it is cleared
    _filter_saved_folds = None
    _filter_saved_sel = ''
    #: filter text the debounce timer is waiting for (None = no timer
    #: armed); see panel_filter_on_change
    _filter_pending = None
    #: the background scan of the current filter (a _FilterWorker
    #: thread, or None); polled by _filter_progress_tick
    _filter_worker = None
    #: True while the repeating progress timer is armed
    _filter_progress_on = False
    #: match count of the last FINISHED filtered scan (used to restore
    #: the "finished, N match(es)" line when the debounce fires for an
    #: unchanged filter text)
    _filter_rows_count = 0
    #: last caption sent to the filter status label (None = unknown);
    #: _filter_label skips the dlg_proc call when the caption did not
    #: change (issue #6730: an unchanged caption must not cost an LCL
    #: relayout + repaint round-trip)
    _filter_label_last_cap = None
    #: the pixel height the filter status label was CREATED with
    #: ('lbl_fstat', grown by 'edit_font_size'): the height restored
    #: when the label gets a caption again - it is collapsed to 0
    #: while there is none (no filtering), so the tree under it moves
    #: up and no empty bar stays under the filter field
    _filter_stat_h = 17
    #: seconds the last finished/cancelled search took (restored with
    #: the count when the filter text is edited back to the same value)
    _filter_rows_secs = None
    #: the LAZY TREE INDEX of the last finished/cancelled filtered scan:
    #: {parent folder path: [(name, path, is_dir), ...]}, the project
    #: root's children under the key ''. The tree is filled from it
    #: level by level as the user expands the nodes - see
    #: _filter_rebuild / _filter_refill_children
    _filter_index = None
    #: options snapshot of the running/last scan (for the lazy
    #: single-level fallback refill of folders the index does not know)
    _filter_opts = None
    #: (roots, snapshot, per-root) cache of the '.gitignore' masks
    #: of the 'gitignore' option (see _gitignore_snapshot): 'roots'
    #: is the project's root tuple - any project change re-validates
    #: at once; 'per-root' is {root: (stat key, files masks, dirs
    #: masks)} - a root's '.gitignore' is READ AND PARSED again only
    #: when its (mtime, size) changed on disk. There is NO time
    #: component at all: the snapshot is asked for exactly when a
    #: refresh really happens (a scan start, a filter search, a
    #: refill), and each ask stats each root's file once
    _gitignore_cache = (None, [], {})
    #: the live set of the scan whose (finished or cancelled) result is
    #: in _filter_index: the uniform live filter of _filter_rows_for
    #: keeps needing it after the worker object is dropped
    _filter_live_done = None
    #: {folder path: [(name, path, is_dir)]} cached single-level
    #: fallback scans of folders no scan index knew when the user
    #: expanded them; per-search cache, so the repeating live rebuilds
    #: never re-read the disk
    _filter_fallback = None
    #: folder paths the user unfolded during the current search: a
    #: level which is (still) empty shows no expander, so the rebuild
    #: must remember its unfolded state for the rows which come later
    _filter_expanded = None
    #: worker .version last shown by a live rebuild (lets the progress
    #: tick skip a refresh when the worker found nothing new)
    _filter_live_version = -1
    #: True while _filter_rebuild recreates the filtered tree: blocks
    #: tree_on_unfold, whose refill would fight the rebuild's own
    #: programmatic unfolds
    _filter_rebuilding = False

    #: True while a full refresh is about to re-apply the captured
    #: selection after TREE_UNLOCK (refresh_int's fill skips its
    #: anchor project-node select then - a restore is pending)
    _refresh_restore_pending = False

    #--- native folder watcher (see projman_dirwatch) -----
    #: the FolderWatcher manager while the engine watcher runs (any
    #: 'watcher_mode' except 'disabled' - an INDEPENDENT trigger of
    #: the scan pipeline, not a child of 'autorefresh'; the 'poll'
    #: mode is an ENGINE mode now too, the dirwatch API polls it)
    _dirwatch = None
    #: one status-bar announcement per tree rebuild: the reconcile
    #: says "folder watcher active" once when it armed the first
    #: watches, further reconciles stay silent
    _dirwatch_announced = False
    #: folder paths of watcher events which arrived while a drag, a
    #: filter session or the applier's own refill owned the tree: the
    #: tree must not change mid-gesture, but a REAL disk change is
    #: never dropped - the set is pumped (queued with watcher=True)
    #: the moment the tree is stable again, see _dirwatch_pump_deferred
    _dirwatch_deferred = None
    #: True when the last app deactivation SUSPENDED poll watches (an
    #: unwatched gap opened: the re-arm takes a FRESH silent engine
    #: snapshot, so the gap's changes produce no events ever - the
    #: ONLY healer is the app-focus content round). The next
    #: _autorefresh_on_focus runs that round UNTHROTTLED once (the
    #: normal AUTOREFRESH_FOCUS_MIN_SEC throttle exists for alt-tab
    #: spam, not for a gap nobody watched) and clears the flag;
    #: _autorefresh_reset / _dirwatch_stop_all clear it too (a full
    #: refresh re-reads every visible level, a dead watcher has no
    #: gap to heal)
    _dirwatch_gap = False
    #: type-ahead buffer and the time of its last keystroke
    _ta_buf = ''
    _ta_time = 0.0
    #: gap (seconds) after the last typed char which resets the buffer
    TYPEAHEAD_TIMEOUT = 1.2

    #--- lazy auto-refresh state (see projman_autorefresh) -----
    #: the running FolderScanner (one at a time; None = idle): a
    #: main-thread, time-sliced scan - NO background threads anymore
    #: (the old _RescanWorker pile-up behind wedged mounts, and the
    #: GIL contention of scan threads, are gone by construction)
    _ar_scan = None
    #: folder paths queued while a scan runs (a set: one pending
    #: copy per folder, requests are NEVER dropped)
    _ar_pending = None
    #: {folder path: (name, path, is_dir)[]} cached row snapshot of
    #: every folder this module re-scanned (the diff base)
    _ar_snapshots = None
    #: {folder path: monotonic stamp} of the last accepted scan of the
    #: folder (the per-folder TTL: a scan inside the window is a no-op)
    _ar_scanned_at = None
    #: {folder path: (fail count, monotonic end of the backoff
    #: window)} - the per-folder circuit breaker: folders whose scans
    #: failed or crawled are not re-queued until the window expires
    #: (exponential, capped - see _ar_breaker_strike)
    _ar_breaker = None
    #: True while CudaText is the ACTIVE app (on_app_activate sets
    #: it, on_app_deactivate clears it): the watcher events of the
    #: inactive gap are dropped while it is False (the app-focus
    #: round re-reads the truth on return)
    _ar_app_active = True
    #: True while the auto-refresh applies its rows to the tree:
    #: blocks its own tree_on_unfold hook (TREE_ITEM_UNFOLD below would
    #: refill the level the applier is filling right now)
    _ar_applying = False
    #: tree node handle the selection last reported (keynav requests
    #: only fire when the selection really MOVED)
    _ar_last_sel = None
    #: monotonic stamp of the last focus-triggered rescan round (the
    #: focus throttle: at most one round per AUTOREFRESH_FOCUS_MIN_SEC)
    _ar_focus_stamp = 0.0
    #: options snapshot handed to the running/next scanner (built
    #: once so a scan finishes with the rows it began with)
    _ar_opts = None

    # "the clipboard content was written by action_cut": paste then
    # MOVES the paths instead of copying. Every clipboard writer must
    # keep it current (action_copy used to leave a stale True after any
    # cut - Ctrl+C then Ctrl+V silently MOVED the files).
    action_cut_activate = False
    # the exact clipboard text pm's Cut/Copy/path-copy last wrote: when
    # the OS clipboard holds something else, it is not pm's cut anymore
    # and must paste as a copy (no unexpected move of foreign content)
    _clip_last = ''

    def __init__(self):
        # state of the drag&drop in the project tree (tree_mouse_down/move/up):
        # _tree_drag_press: (x, y, item_handle) of the mouse-down, or None
        # _tree_drag_mode: None | 'inner' ('inner' = inner drag&drop tracked by
        #   mouse events; only used on OS-es without the OLE drag-out)
        # _tree_drop_target: item handle remembered as the drop target
        # _tree_drag_sel: selection to restore when a drag is cancelled
        # _tree_drag_bounds: (w, h) of the tree control, cached at drag start
        # _tree_hover_item/_tree_hover_time: unfold-on-hover state: the node
        #   currently hovered during a drag&drop, and when the hover started
        # _drag_hover_kind: None | 'inner' | 'ole': the tracked drag-hover
        #   session ('inner' = mouse-tracked inner drag&drop; 'ole' = OLE
        #   drag&drop hovering over the panel: CudaText's own drag-out
        #   round-trip, or files dragged in from the OS file manager -
        #   positions come from the form's on_drag_over event)
        # _drag_hover_pos: last known cursor pos of the drag, in tree client
        #   coords (None = not known yet, drag is starting)
        # _drag_hover_self: the tracked OLE drag-hover is CudaText's own
        #   drag-out (the inner drag&drop round-trip)
        # _tree_suppress_click: a drag gesture happened, don't open the file
        #   on the following OnClick (LCL fires OnClick even after a mouse
        #   drag inside a control, and it fires BEFORE OnMouseUp)
        # _tree_press_folded: (item_handle, folded) snapshot of the node hit
        #   by the current left-button press, taken at mouse-down; used by
        #   tree_on_click to detect a click on a node's fold +/- sign: such
        #   a click toggles the node right on mouse-down (LCL does it,
        #   without changing the selection), so the folded state changes
        #   between the press and the OnClick which follows
        # _tree_drag_out_item/_tree_drag_out_path: the node dragged out of the
        #   tree with CudaText's OLE drag ('drag_files'); on Windows the drop
        #   back onto this panel is reported to form_drop_files with
        #   self_drag=True (fired after the OLE drag returned; when the drop
        #   was not accepted by any OLE target, the release position over the
        #   panel is reported the same way), which completes the inner
        #   drag&drop
        self._tree_drag_press = None
        self._tree_drag_mode = None
        self._tree_drop_target = None
        self._tree_drag_sel = None
        self._tree_drag_bounds = None
        self._tree_hover_item = None
        self._tree_hover_time = 0.0
        self._drag_hover_kind = None
        self._drag_hover_pos = None
        self._drag_hover_self = False
        self._tree_suppress_click = False
        self._tree_press_folded = None
        self._tree_drag_out_item = None
        self._tree_drag_out_path = ''
        # modifier keys of the last mouse-down in the tree ('c'/'s'/...)
        # - tree_on_click skips the single-click OPEN while Ctrl/Shift is
        # held: the press extends/toggles the multi-selection (LCL
        # msControlSelect/msShiftSelect) instead of activating the node
        self._tree_press_state = ''
        # _session_names_cache/_session_names_key: (project-file stat,
        #   session-name list) of the last file-read fallback in
        #   session_get_names(); the fast path reads the in-memory mirror
        #   and never touches the file — see the docstring there
        self._session_names_cache = []
        self._session_names_key = None

        settings_dir = Path(app_path(APP_DIR_SETTINGS))
        self.options_filename = settings_dir / "cuda_project_man.json"
        # Rotating backups of the open project file; see projman_backup.
        # Warnings go to the console via print.
        self.project_backups = ProjectFileBackups(log=print)
        # Cause label for the automatic backup report of the session save
        # which is running now ('' = the plugin's commands did NOT
        # initiate it: CudaText's session autosave / session manager --
        # reported as 'by timer'). Set while a method decorated with
        # _with_backup_cause runs; on_exit pins it to 'on exit' so the
        # app's own exit save (which runs right after on_exit) is
        # labelled too.
        self._backup_cause = ''
        # Depth of the _with_backup_cause-decorated methods currently on
        # the stack (0 = no plugin command which saves sessions is
        # running). While a command runs, APPSTATE_SESSION_SAVE_AFTER
        # only records the project files it may have changed
        # (_backup_pending); the backups are made once, when the
        # outermost command ends -- see _with_backup_cause.
        self._backup_flow = 0
        # Project files (os.path.normpath'd) whose session was saved
        # inside the running decorated command; each gets ONE backup
        # (of the final state) when the outermost command ends. A list,
        # not a set: 'Save project as...' into a new path touches the
        # old file first and the new file second, and the backups follow
        # that order.
        self._backup_pending = []
        # Start from a fresh copy of the defaults, then merge the loaded
        # file on top. This ensures newly added options appear even in old
        # config files, while preserving the user's existing values.
        self.options = copy.deepcopy(self.options)
        if self.options_filename.exists():
            try:
                with self.options_filename.open(encoding='utf8') as fin:
                    loaded = json.load(fin)
                if not isinstance(loaded, dict):
                    raise ValueError('not a json object')
                self.options.update(loaded)
            except FileNotFoundError:
                # intentional silence: no options file yet (first run)
                pass
            except (OSError, ValueError):
                # unreadable or corrupt options file: keep the defaults,
                # but say so instead of silently ignoring them
                log_error('Project Manager: cannot load the options from '
                          + str(self.options_filename))

        # the separator of the two ignore-mask lists ('no_files'/
        # 'no_dirs') is ';' (issue #6707: "';' char is fully ok. All
        # aps use it, together with comma" - and a mask never needs
        # the ';' char). A build of this fork briefly used '/' as the
        # separator (a file NAME can contain ';' on every OS, but
        # never '/'): ONE-WAY migration of such a config - every '/'
        # of the two lists becomes ';' ('/' can never be part of a
        # base name, so every '/' IS a separator), the 'mask_sep'
        # marker remembers the done migration, and the file is
        # rewritten at once. A config already migrated ('mask_sep' ==
        # ';'), an older ';' one, or a fresh one is not touched.
        if self.options.get("mask_sep") != ";":
            self.options["mask_sep"] = ";"
            migrated_masks = False
            for key in ("no_files", "no_dirs"):
                val = self.options.get(key)
                if isinstance(val, str) and "/" in val:
                    self.options[key] = val.replace("/", ";")
                    migrated_masks = True
            if migrated_masks:
                print(_('Project Manager: ignore lists migrated to the ; separator'))
                self.save_options()

        # the options file keeps ONLY settings now (user request): the
        # state keys live in the store file, cuda_project_man_store.json
        # (see store.py). A file written by an older version still
        # carries them - migrate it away (one-way), then the store is
        # the truth. setdefault: the runtime code expects both keys to
        # always exist (menu_recents, add_recent index them directly).
        migrated = migrate_options_file(str(self.options_filename),
                                        self.options)
        state = store_read()
        for key in STATE_KEYS:
            if key in state:
                self.options[key] = state[key]
            elif key in migrated:
                self.options[key] = migrated[key]
        self.options.setdefault('recent_projects', [])
        self.options.setdefault('opened_folder', '')
        # the tree filter's search-keyword history: a plain string
        # list; junk entries are dropped entry-wise
        self.options['filter_history'] = [
            k for k in self.options.get('filter_history', [])
            if isinstance(k, str) and k.strip()][:FILTER_HISTORY_MAX]

        # the Favorites window reports its attachment changes (attach
        # / detach / delete / rename / move) back here, so the tree's
        # 'Favorites' section follows live
        # (see _favorites_tree_refresh)
        _favorites.set_tree_refresh_hook(self._favorites_tree_refresh)

        if "recent_projects" in self.options:
            # heal entries merged into one tab-joined line by the
            # buggy options dialog of older builds (the dialog-API
            # memo control separates its lines with TAB, and the
            # old code read the value with splitlines())
            healed = []
            for fn in self.options["recent_projects"]:
                healed.extend(p for p in str(fn).split("\t") if p.strip())
            self.options["recent_projects"] = [expand_macros('', fn) for fn in healed]
        if self.options.get("opened_folder"):
            # same portability treatment as the recent list: a
            # folder inside the app dir keeps working after the
            # whole app dir is moved. Only a non-empty value is
            # expanded, and the result must be absolute:
            # expand_macros ends with os.path.normpath, which maps
            # '' to '.', and a restored '.' would add the process
            # working directory to the tree (seen at a start where
            # the last project's file was deleted, so no project
            # loaded and the folder restore ran instead). "Open
            # folder" always saves absolute paths, so a relative
            # value here is garbage - drop it, the file self-heals
            # on the next save
            fn = expand_macros('', self.options["opened_folder"])
            self.options["opened_folder"] = fn if os.path.isabs(fn) else ''

        self.migrate_loaded_options()

        self.new_project() # reset to the "no project" state

    def migrate_loaded_options(self):
        """One-time migrations of values loaded from an OLDER plugin's
        options file (runs after every load; each migration is guarded
        by its own flag option so it never touches a value the user
        chose under the NEW semantics).

        'toolbar_theme': 'default_16x16' used to be THE default value
        and meant 'the default icons, auto-colored for the UI theme'.
        Since the 'auto' value exists, a fixed 'default_16x16' is a
        deliberate choice of its own - so the stored old default is
        moved to 'auto' once (behavior-preserving: it did exactly
        that), and never touched again afterwards."""
        if not self.options.get('_toolbar_theme_migrated'):
            self.options['_toolbar_theme_migrated'] = True
            if self.options.get('toolbar_theme') == 'default_16x16':
                self.options['toolbar_theme'] = 'auto'


    def init_form_main(self):

        show_toolbar = self.options.get("toolbar", True)

        self.h_dlg = dlg_proc(0, DLG_CREATE)

        dlg_proc(self.h_dlg, DLG_PROP_SET, {
            'keypreview': True,
            'on_key_down': self.form_key_down,
            'on_drop_files': self.form_drop_files,
            'on_drag_over': self.form_drag_over,
            } )

        n = dlg_proc(self.h_dlg, DLG_CTL_ADD, prop='toolbar')
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=n, prop={
            'name':'bar',
            'a_r':('',']'), #anchor to top: l,r,t
            'vis': show_toolbar,
            'h': 24,
            'autosize': True,
            } )

        self.h_bar = dlg_proc(self.h_dlg, DLG_CTL_HANDLE, index=n)
        self.toolbar_imglist = toolbar_proc(self.h_bar, TOOLBAR_GET_IMAGELIST)
        #: (button handle, icon file name, command) of the toolbar's
        #: icon buttons, in button order; toolbar_icons_load() re-fills
        #: the imagelist from this list (at panel init, and again when
        #: the UI theme changes while a default icon set is configured
        #: - see toolbar_icons_effective)
        self._toolbar_icon_btns = []
        #: name of the icon set currently loaded into the imagelist
        self._toolbar_icons_name = ''

        # (hint, plugin command, icon file) of the toolbar's icon buttons
        toolbar_buttons = [
            (_('Recent projects'), 'cuda_project_man.menu_recents', 'recents.png'),
            # opens the 'Project file' popup menu (the same items as
            # the tree context menu's 'Project file' submenu) - the
            # button used to run "Open project..." directly; the
            # separate "Save project" button is gone, both commands
            # live in this menu now
            (_('Project file'), 'cuda_project_man.menu_project_file', 'open.png'),
            # '-' separator and 'Remove node' (del.png) buttons were here.
            # ONE "Add" button: its menu holds every "Add ..." command
            # (the same items as the project row of the tree menu), so
            # no add command is lost behind a second button
            (_('Add to project'), 'cuda_project_man.menu_add', 'add-dir.png'),
            (_('Project sessions'), 'cuda_project_man.menu_cfg', 'sessions.png'),
            (_('Show current file in project tree'), 'cuda_project_man.sync_to_ed', 'locate.png'),
            (_('Favorites (bookmarks)'), 'cuda_project_man.favorites_show', 'star.png'),
        ]

        # the effective icon set for the current UI theme (a default set
        # auto-switches to its black/white variant, a custom set is kept)
        toolbar_theme = self.toolbar_icons_effective()
        dirname = os.path.join(app_path(APP_DIR_DATA), 'projtoolbaricons', toolbar_theme)
        if not os.path.isdir(dirname):
            print('ERROR: Project Manager icons-folder is deleted: '+dirname)
            dirname = os.path.join(app_path(APP_DIR_DATA), 'projtoolbaricons', 'default_16x16')
        self.set_imagelist_size(toolbar_theme, self.toolbar_imglist)
        for hint, command, fn_icon in toolbar_buttons:
            icon = imagelist_proc(self.toolbar_imglist, IMAGELIST_ADD, value = os.path.join(dirname, fn_icon))
            self._toolbar_icon_btns.append((
                _toolbar_add_btn(self.h_bar, hint=hint, icon=icon, command=command),
                fn_icon, command))
        self._toolbar_icons_name = toolbar_theme

        toolbar_proc(self.h_bar, TOOLBAR_THEME)
        # buttons were created by the loop above

        # the "Show current file in project tree" button is NOT the last
        # one (the Favorites button follows it), so its handle is found
        # by the button's command, not by the list position
        self.h_btn_sync = next(
            (h for h, _fn, cmd in self._toolbar_icon_btns
             if cmd == 'cuda_project_man.sync_to_ed'),
            self._toolbar_icon_btns[0][0])
        button_proc(self.h_btn_sync, BTN_SET_VISIBLE, not self.options.get('always_sync', False))

        toolbar_proc(self.h_bar, TOOLBAR_SET_WRAP, index=True)
        toolbar_proc(self.h_bar, TOOLBAR_UPDATE)
        # widen the icon buttons for the spacing (MUST run after the
        # last TOOLBAR_UPDATE - see toolbar_apply_icon_spacing)
        self.toolbar_apply_icon_spacing()

        #---- filter field above the tree ----
        # typing here shows only the nodes/files/folders whose name
        # matches (folders keep the path to the matches); Esc clears it
        # 'editor_edit' = the ATSynEdit-based one-line edit: the engine
        # themes it entirely (OptThemed + EditorApplyTheme), so its
        # text/border colors follow the UI theme on dark themes too -
        # the OS 'edit' control had an OS-drawn border that was too
        # light on dark themes (issue #6633). Editors are 'act':True by
        # the engine itself (issue #3361), so on_change fires without
        # any prop. The text is read/written through the Editor object
        # (the dialog 'val' prop does not serve editor controls).
        EH = app_proc(PROC_GET_GUI_HEIGHT, 'edit') or 28
        # the two optional font-size overrides: 'edit_font_size' for
        # the filter field AND its status line (their rows GROW with
        # the font - lbl_fstat is anchored below the field, the tree
        # below lbl_fstat, so the whole panel follows), 'ui_font_size'
        # for the tree and the x button. None = the engine default
        # fonts, the behavior of the versions before these options
        # existed
        edit_fs = option_font_size(self.options.get('edit_font_size'))
        ui_fs = option_font_size(self.options.get('ui_font_size'))
        if edit_fs:
            EH = font_row_h(EH, edit_fs,
                            app_proc(PROC_GET_SYSTEM_PPI, '') or 96)
        else:
            # unset: the field still renders at the USER'S EDITOR FONT
            # (see utils.editor_default_metrics) - grow the row to the
            # real metrics (runtime px here, like the whole panel)
            cell_h, _pitch = editor_default_metrics()
            if cell_h:
                EH = max(EH, cell_h + 8)
        #---- cancel tile at the right of the filter field ----
        # CANCEL-ONLY: the tile's one and only verb is to STOP a
        # RUNNING background search (the tree keeps the findings so
        # far, the status line reports them). Clearing the filter
        # text is the job of the combo's OWN native 'x' clear button
        # (the engine paints it inside the field, shown only while
        # the field has text) - a second clear verb here would only
        # duplicate it.
        # VISIBLE ONLY WHILE A SEARCH RUNS (_filter_cancel_btn_update):
        # with no running search there is nothing to cancel, the tile
        # is hidden AND collapsed to zero width so the combo stretches
        # over the full row; the moment a scan starts the red tile
        # appears at the right of the field, and it disappears again
        # when the search ends or is cancelled.
        # The control is a 'colorpanel' (TATPanelColor): a windowed
        # control that paints its whole face from its Color/Font.Color
        # properties (what the dialog API can actually recolor at
        # runtime), centers its caption itself. CanFocus()=false in
        # TATPanelColor, so clicking it never steals the keyboard
        # focus from the filter field.
        # COLORS: ALWAYS RED while it is visible (red face, white ×
        # glyph) - the color IS the message ("a search is running,
        # this stops it"). No passive state exists anymore.
        # Created BEFORE the combo: the combo's right edge is anchored
        # to this tile's left edge (the anchor chain survives, because
        # the tile is never hidden-with-width-0 while a search runs).
        # GEOMETRY - ANCHORS ONLY, no x/y/w/h at runtime:
        #   a_r ('', ']') + sp_r 2   right edge glued to the panel
        #                             edge, 2px from it
        #   a_l None                  no left anchor: the tile keeps
        #                             its width and only MOVES with
        #                             the panel's right edge
        #   a_t/a_b ('f_filter',     vertical glue to the filter
        #   '['/']' + sp 0)          field - the same height as it at
        #                             every DPI / GUI height
        # 'a_l': None is REQUIRED: the LCL default is akLeft=on, and
        # with the left anchor kept, the left edge stays pinned while
        # the right edge follows the panel - the tile would stretch
        # across the whole filter row. With akLeft removed, setting
        # 'w': 0 (the idle state) moves the left edge to the panel's
        # right edge, which is what lets the combo grow over the row.
        # The tile's TOP+BOTTOM are re-anchored to the combo AFTER the
        # combo is created (below): the engine resolves the control
        # name of an anchor only if that control already exists.
        n_x = dlg_proc(self.h_dlg, DLG_CTL_ADD, prop='colorpanel')
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=n_x, prop={
            'name': 'pnl_fcancel',
            'a_t': ('bar', ']'),
            'sp_t': 2,
            'a_l': None,
            'a_r': ('', ']'),
            'sp_r': 2,
            'w': EH,
            'h': EH,
            'cap': '×',
            'color': 0x0000FF,        # red (BGR) - always, see above
            'font_color': 0xFFFFFF,   # white glyph
            'vis': False,
            'hint': _('Cancel the running search (Esc does the same)'),
            # CLICK WIRING - the engine PRE-ASSIGNS the colorpanel's
            # OnClick to DoOnChange (the 'colorpanel' creation block in
            # proc_customdialog.pas), so the generic DoOnClick wiring
            # (which fires the 'on_click' prop) is SKIPPED for this
            # control type ('if not Assigned(Ctl.OnClick)'). A click
            # therefore fires 'on_change' - and ONLY with 'act': True,
            # for DoOnChange gates on FActive, which is false by
            # default and auto-true only for 'button*' types. This is
            # the EXACT wiring of the old button_ex cancel button,
            # which worked via on_change + the button's act=True.
            'act': True,
            'on_change': self.panel_filter_cancel_click,
        })
        #---- filter field: 'editor_combo' (TATComboEdit) ----
        # The THEMED one-line combo - the same control the options
        # dialog's "Sorting order" rows and the Favorites window's
        # filter use. The engine itself applies EditorApplyTheme to
        # every TATSynEdit-family control at creation AND on every
        # UI-theme change (its pass over the docked plugin dialogs),
        # so the field follows light/dark themes with zero plugin
        # code - the plain OS 'combo' (TComboBox) it replaced was
        # painted by the OS in OS colors and ignored every theme (the
        # same reason the options dialog moved off 'combo_ro',
        # issue #6634): its edit box, its dropdown list, the border
        # and the texthint are all theme-painted.
        # The plugin's own (x) tile stays at the right of the row -
        # the tile carries the CANCEL-THE-RUNNING-SEARCH verb (red
        # face while a search runs), the combo's own native 'x' only
        # clears text; they do different jobs, so both live.
        # The dropdown arrow shows the HISTORY of the recent searches
        # (PROP_COMBO_ITEMS, '\n'-separated). The text is read/written
        # through the Editor object (the dialog 'val' prop does not
        # serve editor-family controls).
        n = dlg_proc(self.h_dlg, DLG_CTL_ADD, prop='editor_combo')
        # stored for _filter_edit_focused(): the form's 'focused' prop
        # is a control index, like this n
        self.filter_ctl_index = n
        # the Editor of the combo: kept None only when the control was
        # not created (an old CudaText build) - every read/write then
        # sees '' and never raises
        try:
            self._filter_ed = Editor(
                dlg_proc(self.h_dlg, DLG_CTL_HANDLE, index=n) or 0)
        except Exception:
            log_error('Project Manager: cannot access the filter field')
            self._filter_ed = None
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=n, prop={
            'name': 'f_filter',
            'a_t': ('bar', ']'),
            'sp_t': 2,
            'a_l': ('', '['),
            'sp_l': 2,
            'a_r': ('pnl_fcancel', '['),
            'sp_r': 2,
            'h': EH,
            'act': True,
            # tab order: tree FIRST (0), then the filter (1) - whatever
            # focuses the panel form "in general" (DLG_FOCUS, LCL's
            # form-level focus) then lands on the tree, the panel's
            # main control, not on the filter field
            'tab_order': 1,
            'texthint': _('Filter the project tree...'),
            'hint': _('Show only the files/folders whose name matches.\rThe arrow button drops down the recent searches;\rEsc stops the running search, second Esc clears it'),
            'on_change': self.panel_filter_on_change,
        })
        # the HISTORY of the searched keywords (the combo's dropdown
        # list, PROP_COMBO_ITEMS, '\n'-separated): offered at once,
        # updated on every applied search. Kept in the plugin's store
        # file - the Favorites window's filter has its OWN separate
        # history in its own store
        if self._filter_ed:
            try:
                self._filter_ed.set_prop(PROP_COMBO_ITEMS, '\n'.join(
                    self.options.get('filter_history', [])))
            except Exception:
                log_error('Project Manager: cannot fill the filter '
                          'history dropdown')
        # 'edit_font_size' override: the combo is a TATSynEdit subclass,
        # the ctl 'font_size' prop works on it (it paints with its own
        # font) - the same override the options dialog's combos take
        if edit_fs:
            dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='f_filter',
                     prop={'font_size': edit_fs})
        # 'f_filter' exists now: glue the cancel tile's top and bottom
        # edges to the combo's ones (0 spacing) - the tile always keeps
        # the same height as the filter field, at any DPI / GUI height
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='pnl_fcancel', prop={
            'a_t': ('f_filter', '['),
            'sp_t': 0,
            'a_b': ('f_filter', ']'),
            'sp_b': 0,
        })
        # the tile starts HIDDEN and collapsed: with no filter text
        # and no running search there is nothing it could do (every
        # later filter change calls _filter_cancel_btn_update)
        self._filter_cancel_w = EH
        self._filter_cancel_btn_update()
        #---- filter status line (between the filter and the tree) ----
        # While the filter field is not empty, it ALWAYS shows what the
        # background search is doing: "searching... N match(es) so far"
        # while the scan runs, "finished, N match(es) found" when it
        # ended. Empty caption = no filtering.
        n = dlg_proc(self.h_dlg, DLG_CTL_ADD, prop='label')
        lbl_prop = {
            'name': 'lbl_fstat',
            'autosize': False, # this is a guard against issue #6730 but it have no effect on the storm bug, which is strange, it should fix it , i don t have an explanation,maybe it s bugged too. anyway cudatext is fixed now so we can set autosize here to true if we need it someday
            'a_t': ('f_filter', ']'),
            'sp_t': 2,
            'a_l': ('', '['),
            'sp_l': 4,
            'a_r': ('', ']'),
            'sp_r': 4,
            'x': 4,
            'y': EH + 4 + 2,
            'w': 400,
            'h': 17,
            'cap': '',
        }
        # the status line is in the EDIT font domain (not
        # 'ui_font_size'): with the override set it starts at that
        # size right away; the unset case is grown by the
        # apply_panel_fonts pass at the end of the build (the
        # field's engine default is readable only after the field
        # exists)
        if edit_fs:
            lbl_prop['font_size'] = edit_fs
            lbl_prop['h'] = font_row_h(17, edit_fs,
                                       app_proc(
                                           PROC_GET_SYSTEM_PPI,
                                           '') or 96)
        # remember the real height (grown by the font override above):
        # the collapsed state (no caption) restores to exactly it
        self._filter_stat_h = lbl_prop['h']
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=n, prop=lbl_prop)
        # start COLLAPSED (no filter is active at panel build): hidden,
        # zero height - the tree moves up against the filter field, no
        # empty bar under it; a caption expands the line again
        # (_filter_label). Anchors keep their paddings, so the small
        # gaps remain, but no 17-px dead row
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='lbl_fstat',
                 prop={'vis': False, 'h': 0})

        n = dlg_proc(self.h_dlg, DLG_CTL_ADD, prop='treeview')
        self.tree_index = n
        dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=n, prop={
            'name':'tree',
            'a_t':('lbl_fstat', ']'),
            'sp_t': 2,
            'a_r':('',']'), #anchor to entire form
            'a_b':('',']'),
            # first in the tab order (the filter is 1): the tree is the
            # panel's main control, a generic form-level focus must land
            # on IT - see the f_filter prop above
            'tab_order': 0,
            'on_menu': 'cuda_project_man.tree_on_menu',
            'on_unfold': 'cuda_project_man.tree_on_unfold',
            'on_fold': 'cuda_project_man.tree_on_fold',
            'on_click': 'cuda_project_man.tree_on_click',
            'on_click_dbl': 'cuda_project_man.tree_on_click_dbl',
            'on_mouse_down': self.tree_mouse_down,
            'on_mouse_move': self.tree_mouse_move,
            'on_mouse_up': self.tree_mouse_up,
            } )

        self.tree = dlg_proc(self.h_dlg, DLG_CTL_HANDLE, index=n)
        self.tree_imglist = tree_proc(self.tree, TREE_GET_IMAGELIST)
        tree_proc(self.tree, TREE_PROP_SHOW_ROOT, text='0')
        tree_proc(self.tree, TREE_ITEM_DELETE, 0)
        # 'ui_font_size' for the tree; the item heights follow the
        # font. Must ALSO be re-applied by apply_panel_theme(): the
        # engine's theming pass RESETS the treeview font
        # (ApplyThemeToTreeview in proc_miscutils.pas)
        if ui_fs:
            dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='tree',
                     prop={'font_size': ui_fs})

        self.icon_init()
        self._tree_icon_constants()

        # arm the folder watcher's watches for the freshly built
        # tree (the same reconcile re-arms them whenever the options
        # or the tree shape change)
        self._dirwatch_reconcile()

        # color the form and the filter field with the current UI theme
        # (the tree and the toolbar are themed by the engine itself)
        self.apply_panel_theme()

        # the panel is often built BEFORE CudaText loads the session
        # (the sidebar is restored first): no current editor yet, so
        # utils.editor_default_metrics has nothing to measure and the
        # row above was sized for the base GUI height. The field
        # itself was just created with the user's editor font -
        # re-apply the font options now, its own font grows the row
        if not edit_fs:
            self.apply_panel_fonts()

    def apply_panel_theme(self):
        """Re-color the panel background, the filter field and the
        filter status line to the current UI theme (the treeview and
        the toolbar are re-themed by CudaText itself - TREE_THEME /
        TOOLBAR_THEME and the app's theme-change pass over the docked
        plugin dialogs; the form, the edit and the label are ours to
        color). Also called when the UI theme is switched while
        CudaText runs (on_state, APPSTATE_THEME_UI)."""
        if not self.h_dlg:
            return
        colors = _favorites.get_theme_ui_colors()
        try:
            if colors['form_bg'] is not None:
                dlg_proc(self.h_dlg, DLG_PROP_SET, prop={
                    'color': colors['form_bg']})
            # NOTE the filter field ('editor_edit') is NOT recolored
            # here: the engine themes editor controls entirely by
            # itself, they follow every UI theme change on their own
            lbl = {}
            if colors['form_bg'] is not None:
                lbl['color'] = colors['form_bg']
            if colors['label_font'] is not None:
                lbl['font_color'] = colors['label_font']
            if lbl:
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='lbl_fstat',
                         prop=lbl)
            # the combo is re-themed by the engine itself (its pass
            # over the docked plugin dialogs re-applies
            # EditorApplyTheme to every TATSynEdit-family control);
            # the cancel tile needs no theme work at all: it is
            # ALWAYS red while visible (red is the message, not a
            # theme color) and hidden otherwise
            self._filter_cancel_btn_update()
        except Exception:
            log_error('Project Manager: cannot apply the UI theme '
                      'to the panel dialog')
        # re-apply the font overrides AFTER the engine's theming pass
        # (it resets the treeview font, which would wipe the tree's
        # set font on every theme change)
        try:
            ui_fs = option_font_size(self.options.get('ui_font_size'))
            if ui_fs:
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='tree',
                         prop={'font_size': ui_fs})
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                         name='pnl_fcancel',
                         prop={'font_size': ui_fs})
        except Exception:
            log_error('Project Manager: cannot re-apply '
                      'the panel fonts')


    def init_panel(self, and_activate=True):
        # already inited?
        if self.tree:
            return

        self.init_form_main()

        #dlg_proc(self.h_dlg, DLG_SCALE)
        tree_proc(self.tree, TREE_THEME) #TREE_THEME only after DLG_SCALE

        # multi-selection like in other editors: Ctrl+click toggles a
        # node in/out of the selection (msControlSelect), Shift+click
        # selects the range from the focused node (msShiftSelect); read
        # the set with selected_handles()/selected_locations(). LCL's
        # TTreeView does the mouse handling itself, a plain click
        # resets to a single selection. A tree refresh (F5 and every
        # node change) rebuilds the items and clears the selection.
        # MUST run AFTER the TREE_THEME call above: TREE_THEME reapplies
        # the treeview theme and its ApplyThemeToTreeview REBUILDS
        # Options, dropping tvoAllowMultiselect - enabling it before
        # that was a silent no-op (the engine also preserves the flag
        # now, but this order works on older builds too).
        tree_proc(self.tree, TREE_SET_MULSELECT, text='cs')

        app_proc(PROC_SIDEPANEL_ADD_DIALOG, (self.title, self.h_dlg, 'project.png'))

        if and_activate:
            self.do_show()

        # the docking/show pass above can re-apply stored control
        # props (the same pass that resets the treeview font): grow
        # the filter row once more, so it survives the docking when
        # 'edit_font_size' is unset (idempotent, no timers)
        if not option_font_size(self.options.get('edit_font_size')):
            self.apply_panel_fonts()

        self.action_refresh()
        self.generate_context_menu()


    def show_panel(self):
        self.do_show()

    def focus_panel(self):
        self.do_show()
        app_proc(PROC_SIDEPANEL_ACTIVATE, (self.title, True))

    def do_show(self):
        if not self.tree:
            self.init_panel(True)
        else:
            ed.cmd(cudatext_cmd.cmd_ShowSidePanelAsIs)
            app_proc(PROC_SIDEPANEL_ACTIVATE, self.title)
            # the panel just became visible again: run the focus
            # round - throttled and TTL-deduped, so it is free when
            # the tree is already fresh (the watcher's events were
            # applied to the hidden tree), and it heals the visible
            # levels when they are not (watcher off, or events
            # dropped while the app was inactive)
            self._autorefresh_on_focus()

    def tree_mouse_down(self, id_dlg, id_ctl, data='', info=''):
        # any stale suppress-flag is for a click which already happened
        self._tree_suppress_click = False
        # a new mouse gesture cancels any stale drag state (eg an inner drag
        # of the previous gesture which never saw its mouse-up)
        self._tree_drag_mode = None
        self._tree_drop_target = None
        self._drag_hover_end()
        self._tree_drag_out_item = None
        self._tree_drag_out_path = ''
        self._tree_press_folded = None
        # the engine reports the modifier state of the press as a
        # string ('c'=ctrl, 's'=shift, 'a'=alt, 'm'=meta, buttons as
        # 'L'/'R'/'M'); kept for tree_on_click and the drag start
        self._tree_press_state = (str(data.get('state', ''))
                                  if isinstance(data, dict) else '')
        if isinstance(data, dict) and data.get('btn', -1) == 0:
            x = int(data.get('x', 0))
            y = int(data.get('y', 0))
            item = tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                             '{},{}'.format(x, y))
            self._tree_drag_press = (x, y, item)
            # remember the hit node's folded state: when it changes before
            # OnClick fires, the press landed on the node's fold +/- sign
            # (LCL toggles the node on mouse-down, without selecting it) and
            # tree_on_click must not toggle that node a second time
            if item:
                props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
                if props:
                    self._tree_press_folded = (item, props.get('folded'))
        else:
            self._tree_drag_press = None

    def tree_mouse_move(self, id_dlg, id_ctl, data='', info=''):
        press = self._tree_drag_press
        if press is None or not isinstance(data, dict):
            return
        x = int(data.get('x', 0))
        y = int(data.get('y', 0))

        # a press that held Ctrl/Shift was a selection gesture, not a
        # drag intent (with multi-selection on, dragging a selection
        # would move a node the user is still busy selecting)
        if ('c' in self._tree_press_state) or ('s' in self._tree_press_state):
            return
        if self._tree_drag_mode is None:
            if max(abs(x-press[0]), abs(y-press[1])) <= self.TREE_DRAG_THRESHOLD:
                return
            item = press[2]
            if not item or not self._is_draggable(item):
                return
            if IS_WIN:
                # the drag starts immediately, exactly like the drag of files
                # out of CudaText always worked: CudaText runs an OLE
                # CF_HDROP drag, so the node can be dropped into Explorer
                # and other apps. Dropping it back onto this panel is
                # reported to form_drop_files (self_drag=True) and is
                # handled as the inner drag&drop (see _do_panel_self_drop).
                self._begin_drag_out(item)
            else:
                # OS-es without the OLE drag-out: track the inner drag&drop
                # by mouse events while the cursor stays over the tree
                self._tree_drag_mode = 'inner'
                self._tree_drop_target = None
                self._tree_drag_sel = self.selected
                self._tree_suppress_click = True
                self._drag_hover_begin('inner')
                self._tree_drag_update(x, y)
            return

        if self._tree_drag_mode == 'inner':
            if not self._point_in_tree(x, y):
                # cursor left the tree: cancel the inner drag&drop
                self._restore_drag_selection()
                self._tree_drag_press = None
                self._tree_drag_mode = None
                self._tree_drop_target = None
                self._drag_hover_end()
                return
            self._tree_drag_update(x, y)

    def tree_mouse_up(self, id_dlg, id_ctl, data='', info=''):
        press = self._tree_drag_press
        mode = self._tree_drag_mode
        target = self._tree_drop_target
        saved_sel = self._tree_drag_sel
        self._tree_drag_press = None
        self._tree_drag_mode = None
        self._tree_drop_target = None
        self._tree_drag_bounds = None
        self._drag_hover_end()
        self._tree_drag_sel = None
        self._tree_press_folded = None
        # the drag gesture just ended (or was cancelled): the tree is
        # stable again - the watcher events deferred by the gesture
        # (see _dirwatch_pump_deferred) are real disk changes, they
        # are queued right now instead of waiting for the next
        # reconcile
        self._dirwatch_pump_deferred()

        if mode != 'inner':
            return

        # a drag gesture ended with the button still held by our code:
        # the OnClick which LCL fires for this mouse-up must not open files
        self._tree_suppress_click = True

        if press and target:
            self._do_tree_drop(press[2], target)
        else:
            # dropped on nothing allowed: when the drop was on some node,
            # explain why it is not allowed; restore the selection
            if press and isinstance(data, dict):
                x = int(data.get('x', 0))
                y = int(data.get('y', 0))
                hit = tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                                '{},{}'.format(x, y))
                if hit and hit != press[2]:
                    self._msg_drop_not_allowed(press[2], hit)
            self._select_item_if_alive(saved_sel)

    #---------------------------------------------------------------------
    # drag&drop helpers (all run in the context of the tree's mouse events)

    def _point_in_tree(self, x, y):
        """Is the point (tree control client coords) inside the tree?"""
        if self._tree_drag_bounds is None:
            w, h = 0, 0
            props = dlg_proc(self.h_dlg, DLG_CTL_PROP_GET, name='tree')
            if props:
                w = int(props.get('w', 0))
                h = int(props.get('h', 0))
            self._tree_drag_bounds = (w, h)
        w, h = self._tree_drag_bounds
        return 0 <= x < w and 0 <= y < h

    def _begin_drag_out(self, item):
        """Start dragging the item's file/folder out to other apps (Windows:
        OLE CF_HDROP drag, implemented by CudaText's 'drag_files'). The OLE
        drag owns the mouse from now on. When the node is dropped back onto
        this panel, CudaText reports it to form_drop_files with
        self_drag=True (after the OLE drag returned; when no OLE target
        accepted the drop, the release position over the panel is reported
        instead), and _do_panel_self_drop() completes the inner drag&drop
        (reorder / move, with confirmation dialogs)."""
        self._tree_drag_press = None
        self._tree_drag_mode = None
        self._tree_suppress_click = True
        self._tree_drag_out_item = item
        path = str(self.get_location_by_index(item)) if item else ''
        self._tree_drag_out_path = path
        if not item or self.tree_index is None:
            return
        if path and os.path.exists(path):
            dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, index=self.tree_index,
                     prop={'drag_files': path})
            # While the OLE drag runs, the tree gets no mouse events: the
            # hover positions for the unfold-on-hover feature come from the
            # form's on_drag_over event (fired on DragEnter/DragOver of the
            # panel's OLE drop target - for this own drag-out, and for files
            # dragged in from the OS file manager alike)
            self._drag_hover_begin('ole')

    def _restore_drag_selection(self):
        """Restore the tree selection saved at drag start (drag cancelled)."""
        sel = self._tree_drag_sel
        self._tree_drag_sel = None
        self._select_item_if_alive(sel)

    def _select_item_if_alive(self, item):
        """Select the item when its handle is still valid (the tree may
        have been rebuilt in the meantime)."""
        if item and tree_proc(self.tree, TREE_ITEM_GET_PROPS, item):
            tree_proc(self.tree, TREE_ITEM_SELECT, item)

    def _is_draggable(self, item):
        """Not the project root node, not an empty placeholder: has a data-path."""
        props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
        return bool(props and props.get('data', ''))

    def _tree_drag_update(self, x, y):
        """Inner drag: remember the drop target under the cursor."""
        # feed the unfold-on-hover state machine; its timer checks the
        # hover timeout, so the cursor may also be held still over a folder
        self._drag_hover_move(x, y)

        item = tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                         '{},{}'.format(x, y))
        press = self._tree_drag_press
        src_item = press[2] if press else None
        target = item if item and src_item and \
            self._drop_kind(src_item, item) else None
        # NEVER touch the selection here: the tree is multi-select, so a
        # select ADDS the hovered row and leaves it painted after the
        # cursor moved on (user request: no highlight while dragging).
        # The target is remembered for the drop; the dragged node stays
        # selected exactly as it was at drag start.
        self._tree_drop_target = target

    #---------------------------------------------------------------------
    # unfold-on-hover during a drag&drop (any drag which hovers the tree:
    # the mouse-tracked inner drag&drop, the Windows OLE round-trip of our
    # own drag-out, and files dragged in from the OS file manager)

    def _drag_hover_begin(self, kind):
        """Begin tracking a drag-hover session. kind: 'inner' (the
        mouse-tracked inner drag&drop) or 'ole' (an OLE drag&drop hovering
        over the panel; positions come from the form's on_drag_over event).
        Starts the timer which runs the hover timeout checks: events alone
        never fire while the cursor is held still over a folder."""
        self._drag_hover_kind = kind
        self._drag_hover_pos = None
        self._drag_hover_self = False
        self._tree_hover_item = None
        self._tree_hover_time = time.time()
        timer_proc(TIMER_START, DRAG_HOVER_TIMER_CALLBACK,
                   self.DRAG_HOVER_TIMER_MS, tag='projman_drag_hover')

    def _end_drag_gesture(self, late=False):
        """The drag&drop gesture is OVER: forget the drag state and
        queue the watcher events the gesture deferred (see
        _dirwatch_pump_deferred). The callers are the places where the
        end of a drag really becomes visible: the drop event
        (form_drop_files: a drop onto the panel, our own or one from
        the OS file manager), tree_mouse_up (the mouse-tracked inner
        drag&drop of non-Windows), and the hover timer's "no mouse
        button pressed anymore" check (the Windows OLE drag-out
        delivers no mouse-up to the tree, and a drag dropped into
        another application delivers no drop event here).

        `late=True` is the hover timer's call: the drop event may still
        be in flight (the OLE round-trip fires it right after DoDragDrop
        returns, and a window timer can be dispatched between the button
        release and that event), so the dragged-out subject is KEPT for
        one grace window (see _drag_out_released) - clearing it here
        would make form_drop_files reject its own drag ("dropped paths
        do not match"). The pump retry timer ends that grace; the pump
        runs then. So a drop into another application is still applied:
        the retry clears the stale subject and queues the deferred
        events."""
        self._tree_drag_mode = None
        self._tree_drop_target = None
        self._tree_drag_sel = None
        self._drag_hover_end()
        if late and self._tree_drag_out_item:
            self._drag_out_grace_until = (time.monotonic()
                                         + self.DIRWATCH_PUMP_RETRY_MS
                                         / 1000.0)
            self._dirwatch_pump_soon()
            return
        self._tree_drag_out_item = None
        self._tree_drag_out_path = ''
        self._drag_out_grace_until = 0.0
        self._dirwatch_pump_deferred()

    def _drag_out_settle(self):
        """Forget the dragged-out subject once it is STALE (see
        _drag_out_released): the drop event it waited for never came.
        Called from every place which ASKS whether the tree is
        blocked, so a stopped or missed pump retry can never leave the
        subject - and with it the whole auto-refresh - blocked
        forever."""
        if self._tree_drag_out_item and self._drag_out_released():
            self._tree_drag_out_item = None
            self._tree_drag_out_path = ''
            self._drag_out_grace_until = 0.0

    def _drag_out_released(self):
        """True when a kept dragged-out subject is STALE: no drag runs
        right now, no mouse button is down, and its post-release grace
        (DIRWATCH_PUMP_RETRY_MS, started by _end_drag_gesture(late=True))
        passed. This is the path of a node dropped into another
        application or of a cancelled drag-out: no drop event reaches
        the panel, so nothing else clears the subject."""
        if not self._tree_drag_out_item:
            return False
        if self._tree_drag_mode or self._drag_hover_kind:
            return False
        if time.monotonic() < self._drag_out_grace_until:
            return False
        try:
            state = app_proc(PROC_GET_KEYSTATE, '')
            if 'L' in state or 'R' in state:
                return False
        except Exception:
            pass
        return True

    def _drag_hover_end(self):
        """End the tracked drag-hover session (drag ended, was dropped,
        cancelled or left the panel)."""
        if self._drag_hover_kind is None:
            return
        self._drag_hover_kind = None
        self._drag_hover_pos = None
        self._drag_hover_self = False
        self._tree_hover_item = None
        self._tree_hover_time = 0.0
        timer_proc(TIMER_STOP, DRAG_HOVER_TIMER_CALLBACK, 0,
                   tag='projman_drag_hover')

    def _drag_hover_move(self, x, y):
        """The tracked drag is at (x, y), in tree client coords (from
        tree_mouse_move, or from the form's on_drag_over event)."""
        if self._drag_hover_kind is None:
            # positions without a session we started: an OLE drag&drop from
            # the OS file manager hovering over the panel - begin one
            self._drag_hover_begin('ole')
        self._drag_hover_pos = (x, y)

    def _drag_hover_tick(self, tag='', info=''):
        """Timer tick of a drag-hover session: runs the unfold-on-hover
        state machine. It never touches the tree SELECTION: no row is
        highlighted while a drag is in progress, and so no row stays
        painted after the cursor moved away."""
        kind = self._drag_hover_kind
        if kind is None:
            return
        if not self.tree:
            self._drag_hover_end()
            return

        if kind == 'ole':
            # OLE drags deliver no mouse events, so a missed leave/drop
            # notification cannot be detected by events: no pressed mouse
            # button anymore = the drag is over (belt and braces, DragLeave
            # and on_drop_files normally end the session; this also ends
            # sessions of drags which never hovered the panel at all)
            state = app_proc(PROC_GET_KEYSTATE, '')
            if 'L' not in state and 'R' not in state:
                # the drag is over: dropped somewhere, or cancelled.
                # This is the only end-of-drag signal a Windows drag-out
                # gets when nothing accepts the drop (its OLE round-trip
                # delivers no mouse-up to the tree); `late` keeps the
                # dragged-out subject for a possible pending drop event
                self._end_drag_gesture(late=True)
                return

        pos = self._drag_hover_pos
        if pos is None:
            return # drag not started yet (the OLE drag is still queued)

        now = time.time()
        item = tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                         '{},{}'.format(pos[0], pos[1]))
        item = item if self._hover_item_allowed(item) else None

        if item != self._tree_hover_item:
            self._tree_hover_item = item
            self._tree_hover_time = now
            return
        if item is None:
            return
        if now - self._tree_hover_time < self.TREE_UNFOLD_HOVER_SEC:
            return

        props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
        if props and props.get('folded') and props.get('sub_items'):
            tree_proc(self.tree, TREE_ITEM_UNFOLD, item)
            # don't unfold it again while still hovering it
            self._tree_hover_time = now + 3600.0

    def _hover_item_allowed(self, item):
        """Is the hovered node a candidate for the unfold-on-hover?
        - inner drag&drop (mouse-tracked, or the OLE round-trip of our own
          drag-out): only nodes which are a valid drop target for the
          dragged node (same rule as the drop-target hit-test);
        - files dragged in from the OS file manager: any node (such a drop
          adds them to the project; the unfold is a navigation preview,
          like in OS file managers)."""
        if not item:
            return False
        src_item = None
        if self._drag_hover_kind == 'inner':
            press = self._tree_drag_press
            src_item = press[2] if press else None
        elif self._drag_hover_self:
            src_item = self._tree_drag_out_item
        if src_item is None:
            return True
        if not tree_proc(self.tree, TREE_ITEM_GET_PROPS, src_item):
            return True # stale handle: the dragged node left the tree
        return bool(self._drop_kind(src_item, item))

    def _drop_kind(self, src_item, tgt_item):
        """What does dropping the node src_item onto the node tgt_item mean?
        Returns 'reorder', 'reorder_end' or 'move', or None (not allowed).
        Rules:
        - a project's root node (level 1) can only change its order among the
          other root nodes; it is never moved inside another node;
        - a file/folder inside a root folder node (level 2+) can be moved
          into another folder node (moved on disk, like Cut+Paste)."""
        src = tree_proc(self.tree, TREE_ITEM_GET_PROPS, src_item) \
            if src_item else None
        dst = tree_proc(self.tree, TREE_ITEM_GET_PROPS, tgt_item)
        if not src or not dst:
            return None
        src_lvl = src.get('level', 0)
        dst_lvl = dst.get('level', 0)
        src_path = src.get('data', '')
        dst_path = dst.get('data', '')

        if not src_path or src_lvl < 1:
            return None

        if src_lvl == 1:
            # a project's root node: reorder only, never inside another node;
            # with a single root node the order cannot change at all, so no
            # drag&drop of it (no confirmation, only a statusbar message)
            if len(self.project.get('nodes', [])) < 2:
                return None
            if dst_lvl == 1:
                if self._same_path(dst_path, src_path):
                    return None
                return 'reorder'
            if dst_lvl == 0:
                # onto the project header: reorder to the end of the list
                return 'reorder_end'
            return None

        # a file/folder inside some root folder node: can be moved
        # into another folder node (never onto the project header)
        if dst_lvl == 0:
            return None
        if dst_path and os.path.isdir(dst_path) and not is_locked(dst_path):
            if self._same_path(dst_path, src_path):
                return None
            # not into a subfolder of itself (only matters for folders)
            if os.path.isdir(src_path) and \
              self._path_is_inside(dst_path, src_path):
                return None
            # not onto its own parent folder: nothing would change
            if self._same_path(os.path.dirname(src_path), dst_path):
                return None
            return 'move'
        return None

    @staticmethod
    def _same_path(p1, p2):
        if not p1 or not p2:
            return False
        return os.path.normcase(os.path.normpath(p1)) == \
               os.path.normcase(os.path.normpath(p2))

    @staticmethod
    def _path_is_inside(path, folder):
        return os.path.normcase(os.path.normpath(path)).startswith(
            os.path.normcase(os.path.normpath(folder)) + os.sep)

    def _do_tree_drop(self, src_item, tgt_item):
        """Perform the drop of src_item onto tgt_item (inner drag&drop).
        Asks the user for confirmation:
        - changing the order of a node (a root node dropped onto another
          root node / onto the project header);
        - moving a file/folder from its folder node into another folder node.
        A reorder also needs sorting to be off, else the manual order is
        overwritten by sorting: the user is asked to disable sorting."""
        kind = self._drop_kind(src_item, tgt_item)
        if kind is None:
            self._msg_drop_not_allowed(src_item, tgt_item)
            self._restore_drag_selection()
            return

        src_props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, src_item)
        tgt_props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, tgt_item)
        src_path = src_props.get('data', '')
        tgt_path = tgt_props.get('data', '')

        if kind in ('reorder', 'reorder_end'):
            if not self._confirm_disable_sorting_for_dnd():
                # user declined to disable sorting: cancel the drag&drop,
                # with sorting on the manual order is overwritten anyway
                self._restore_drag_selection()
                return
            name = os.path.basename(src_path.rstrip('/\\'))
            res = msg_box_ex(
                _('Project Manager'),
                _("Change the order of the node '{}' in the project?").format(name),
                [_('OK'), _('Cancel')],
                MB_ICONQUESTION)
            if res != 0:
                self._restore_drag_selection()
                return
            if kind == 'reorder':
                self._reorder_root_node(src_path, tgt_path)
            else:
                self._reorder_root_node(src_path, None)

        elif kind == 'move':
            src_parent = os.path.dirname(src_path.rstrip('/\\'))
            res = msg_box_ex(
                _('Project Manager'),
                _("Move '{}' from folder '{}' to folder '{}'?").format(
                    os.path.basename(src_path.rstrip('/\\')),
                    os.path.basename(src_parent.rstrip('/\\')) or src_parent,
                    os.path.basename(tgt_path.rstrip('/\\')) or tgt_path),
                [_('OK'), _('Cancel')],
                MB_ICONQUESTION)
            if res != 0:
                self._restore_drag_selection()
                return
            self._move_node_on_disk(src_path, tgt_path)

    def _confirm_disable_sorting_for_dnd(self):
        """A drag&drop which changes the order of nodes needs the option
        "Sorting order" to be empty ('none'), else the manual order is
        overwritten by sorting on the next refresh. Ask the user to disable
        sorting. Returns True when the reorder may continue (sorting was
        already off, or the user disabled it now)."""
        if not self.options.get('sort_order', 'ext'):
            return True
        res = msg_box_ex(
            _('Project Manager'),
            _('Drag & drop changes the order of project nodes, but the tree is sorted now: the new order would be overwritten by sorting.') + '\n\n' +
            _('Disable sorting (set "Sorting order" to "none")?'),
            [_('OK'), _('Cancel')],
            MB_ICONQUESTION)
        if res != 0:
            return False
        self.options['sort_order'] = ''
        self.save_options()
        self.action_refresh()
        msg_status(_('Sorting disabled (drag & drop can change the order of nodes now)'))
        return True

    def _msg_drop_not_allowed(self, src_item, tgt_item):
        """Show a statusbar message explaining why the drop of src_item onto
        tgt_item is not allowed."""
        src = tree_proc(self.tree, TREE_ITEM_GET_PROPS, src_item) \
            if src_item else None
        dst = tree_proc(self.tree, TREE_ITEM_GET_PROPS, tgt_item) \
            if tgt_item else None
        if not src or not dst:
            return
        src_lvl = src.get('level', 0)
        dst_lvl = dst.get('level', 0)
        src_path = src.get('data', '')
        dst_path = dst.get('data', '')

        if src_lvl == 1 and len(self.project.get('nodes', [])) < 2:
            # a single root node has no order to change ,so no drag&drop for it, no confirmation dialog
            msg_status(_("Cannot drag&drop single root node"))
        elif src_lvl == 1 and dst_lvl >= 2:
            msg_status(_("Project nodes can only change their order, they cannot be moved inside other nodes"))
        elif src_lvl >= 2 and dst_lvl == 0:
            msg_status(_("Cannot drop onto the project header: drop onto a folder node to move the file/folder"))
        elif src_lvl >= 2 and dst_path and os.path.isdir(dst_path) and \
                self._same_path(os.path.dirname(src_path), dst_path):
            msg_status(_("File/folder is already in this folder"))
        elif src_lvl >= 2 and dst_path and not os.path.isdir(dst_path):
            msg_status(_("Cannot drop onto a file: drop onto a folder node to move the file/folder"))
        else:
            msg_status(_("Drop not allowed here"))

    @_with_backup_cause('on project save')
    def _reorder_root_node(self, src_path, before_path):
        """Move the root project entry src_path before the root entry
        before_path (or to the end of the list when before_path is None)."""
        nodes = self.project.get('nodes', [])
        if src_path not in nodes:
            return
        nodes.remove(src_path)
        if before_path and before_path in nodes:
            nodes.insert(nodes.index(before_path), src_path)
        else:
            nodes.append(src_path)
        # no APPSTATE_PROJECT_NODE_ADD/DEL here: the same nodes, only
        # their order changed -- 'added/removed' would be a lie; the
        # save below still reports the change through the backup cause
        self.action_refresh()
        if self.project_file_path:
            self.action_save_project_as(self.project_file_path)
        msg_status(_('Project node moved'))

    @_with_backup_cause('on project save')
    def _move_node_on_disk(self, src_path, tgt_folder):
        """Move the file/folder src_path into tgt_folder, like the plugin's
        Cut+Paste does. Updates the project when the moved path was a root
        node or the main file."""
        import shutil
        dst_path = os.path.join(tgt_folder, os.path.basename(src_path))
        if os.path.isdir(src_path) and self._is_within(dst_path, src_path):
            # shutil would raise 'Cannot move a directory into
            # itself' - say it on the status line instead
            msg_status(_('Cannot move a folder into itself: ')
                       + collapse_filename(src_path))
            return
        if os.path.exists(dst_path):
            msg_status(_('Cannot move, already exists: ') + collapse_filename(dst_path))
            return
        try:
            shutil.move(src_path, dst_path)
        except OSError as ex:
            msg_status(_('Cannot move: ') + str(ex))
            return

        # a root entry which was moved (a root folder dragged deeper is not
        # allowed, but be safe): point the project to the new location
        if src_path in self.project['nodes']:
            self.project['nodes'][self.project['nodes'].index(src_path)] = dst_path
            # the node list changed: old path removed, new path added
            self._fire_project_nodes_removed()
            self._fire_project_nodes_added()
        if self.project.get('mainfile', '') == src_path:
            self.project['mainfile'] = dst_path
            self.update_global_data()

        if self.project_file_path:
            self.action_save_project_as(self.project_file_path)
        self.action_refresh()
        msg_status(_('Moved to: ') + collapse_filename(dst_path))

    #---------------------------------------------------------------------
    # drop of files onto the panel

    def form_drag_over(self, id_dlg, id_ctl, data='', info=''):
        """A file drag&drop hovers over the Project panel (Windows, OLE
        drag&drop): either files dragged in from the OS file manager, or the
        plugin's own drag-out (the inner drag&drop round-trip) hovering back
        over the panel. Drives the unfold-on-hover feature (see
        _drag_hover_tick): the position is only stored here - this handler
        runs inside the OLE drag loop (IDropTarget::DragEnter/DragOver/
        DragLeave), so it must be fast and must not show any UI.

        `data` is a dict: { 'x': int, 'y': int, 'self_drag': bool }
        ('x'/'y' are the cursor position in the panel form's client coords,
        both -1 when the drag left the panel; 'self_drag' is True for
        CudaText's own file drag-out)."""
        if not self.tree:
            return
        if not isinstance(data, dict):
            return
        try:
            x = int(data.get('x', -1))
            y = int(data.get('y', -1))
        except (TypeError, ValueError):
            return
        self._drag_hover_self = bool(data.get('self_drag', False))

        if x < 0 or y < 0:
            # the drag left the panel form (OLE DragLeave): no rows can
            # move under the cursor here anymore - try the deferred
            # events (a self drag-out keeps them deferred until its drop
            # or until the pump retry ends its grace, see
            # _drag_out_released)
            self._drag_hover_end()
            self._dirwatch_pump_deferred()
            return
        pos = self._form_to_tree_coord(x, y)
        if pos is None:
            return
        self._drag_hover_move(pos[0], pos[1])

    def _form_to_tree_coord(self, x, y):
        """Panel form client coords -> tree control client coords (live
        position of the tree control inside the panel form), or None when
        the tree control cannot be found."""
        props = dlg_proc(self.h_dlg, DLG_CTL_PROP_GET, name='tree')
        if not props:
            return None
        return (x - int(props.get('x', 0)), y - int(props.get('y', 0)))

    def form_drop_files(self, id_dlg, id_ctl, data='', info=''):
        """Files/folders dropped onto the Project panel.

        - Files/folders dropped from the OS file manager are added to the
          current project (CudaText opens files dropped anywhere else in
          the editor, as before). A FOLDER dropped with NO project open
          opens the "one folder" way instead (issue #6624): the untitled
          "Add folder" tree does not survive a restart, a dropped folder
          is clearly meant to be opened.
        - On Windows, a node dragged out of the tree (OLE 'drag_files')
          and dropped back onto the panel is the inner drag&drop: reorder
          the node / move a file/folder into a folder node, with
          confirmation dialogs. CudaText reports it with self_drag=True;
          the event is fired after the OLE drag returned (deferred by
          proc_customdialog_dummy: never from inside IDropTarget::Drop),
          and when the drop was not accepted by any OLE drop target, the
          release position over the panel is reported the same way
          (fallback), so the inner drag&drop cannot get lost. The drop
          position is in the panel form's client coords.

        `data` is a dict: { 'files': str (paths separated by chr(1)),
        'x': int, 'y': int, 'self_drag': bool } ('x'/'y' are -1 when the
        position is unknown, eg drops on non-Windows OS-es)."""
        if not self.tree:
            return
        # any drop onto the panel ends the tracked drag-hover session
        self._drag_hover_end()
        # the drop itself runs now (its handlers may show confirmation
        # dialogs): a pending deferred-event retry must not start a scan
        # whose rows would move under that dialog - _end_drag_gesture at
        # the end of the drop pumps the events again
        timer_proc(TIMER_STOP, self._dirwatch_pump_fire, 0)

        if isinstance(data, dict):
            files_str = str(data.get('files', ''))
            self_drag = bool(data.get('self_drag', False))
            try:
                x = int(data.get('x', -1))
                y = int(data.get('y', -1))
            except (TypeError, ValueError):
                x, y = -1, -1
        else:
            files_str = str(data or '')
            self_drag = False
            x, y = -1, -1

        if not files_str:
            # loud: a drop event without files is a bug, don't ignore it
            msg_status(_('Project Manager: drop event without files'))
            self._end_drag_gesture()
            return

        if self_drag:
            # round-trip of our own drag-out: inner drag&drop
            # (safety: the dropped path must be the dragged node's path)
            path = self._tree_drag_out_path
            dropped = files_str.split(chr(1))
            if path and not any(self._same_path(path, fn)
                                for fn in dropped):
                # must not happen (the event carries the 'drag_files' list
                # of our own drag); loud, so it can never be silent
                self._tree_drag_out_item = None
                self._tree_drag_out_path = ''
                msg_status(_('Project Manager: inner drop ignored, dropped paths do not match the dragged node: ') +
                           files_str.replace(chr(1), ', '))
                # the gesture is over whatever the drop did: queue the
                # watcher events it deferred
                self._end_drag_gesture()
                return
            self._do_panel_self_drop(x, y)
            # the gesture is over: forget the drag state and queue the
            # watcher events it deferred (unless the drop ran a full
            # refresh, which already dropped them - it re-read the tree)
            self._end_drag_gesture()
            return

        added = []
        opened = []
        skipped = []
        for fn in files_str.split(chr(1)):
            fn = fn.strip().strip('"').strip("'")
            if not fn:
                continue
            if not (os.path.isfile(fn) or os.path.isdir(fn)):
                skipped.append(fn + ' (' + _('not found') + ')')
                continue
            if is_locked(fn):
                skipped.append(fn + ' (' + _('hidden/locked') + ')')
                continue
            if os.path.isdir(fn) and not self.project_file_path:
                # a folder dropped with NO project open is not "Add
                # folder": the untitled tree does not survive a restart,
                # so open it the "one folder" way, exactly like a drop
                # onto the editor does (issue #6624)
                self._open_folder_any(fn)
                opened.append(fn)
                continue
            self.add_node(fn)
            added.append(fn)

        if added:
            msg_status(_('Added to project') + ': ' + str(len(added)))
        elif not opened:
            # loud and diagnostic: show what was received, so a broken
            # drop can never be silent again
            received = files_str.replace(chr(1), ', ')
            detail = ('; ' + '; '.join(skipped)) if skipped else ''
            msg_status(_('Cannot add dropped paths to the project') + ': ' +
                       received + detail)
        # a folder opened above keeps its own "Folder opened: ..." status
        # the drop ended the gesture: queue the events it deferred
        self._end_drag_gesture()

    def _do_panel_self_drop(self, x, y):
        """A node dragged out of the tree was dropped back onto this panel
        (Windows: the OLE drag of 'drag_files' ended on the panel; it is
        reported by the OLE drop target, or by the fallback in
        ExecuteAppFileDrag when the drop was not accepted by any OLE
        target). (x, y) are the drop position in the panel form's client
        coords: convert them to the tree's coords and perform the inner
        drop on the node under the cursor."""
        src_item = self._tree_drag_out_item
        self._tree_drag_out_item = None
        self._tree_drag_out_path = ''

        if not src_item or not tree_proc(self.tree, TREE_ITEM_GET_PROPS,
                                         src_item):
            msg_status(_('The dragged node is not in the tree anymore'))
            return
        if x < 0 or y < 0:
            msg_status(_('Drop position unknown'))
            return

        # panel form client coords -> tree client coords (live position
        # of the tree control inside the panel form)
        pos = self._form_to_tree_coord(x, y)
        if pos is None:
            msg_status(_('Cannot find the tree control'))
            return

        tgt_item = tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                             '{},{}'.format(pos[0], pos[1]))
        if not tgt_item:
            msg_status(_('Drop the node onto another node in the project tree'))
            return
        if tgt_item == src_item:
            return # dropped on itself: nothing to do
        self._do_tree_drop(src_item, tgt_item)

    @property
    def selected(self):
        # panel may be not created yet (plugin was lazy-loaded by a menu
        # command, side panel never shown): behave as "nothing selected"
        if not self.tree:
            return None
        res = tree_proc(self.tree, TREE_ITEM_GET_SELECTED)
        if res:
            return res
        # no focused node: LCL's Shift+click range selection clears the
        # focused node and never re-focuses one (TTreeNodes.MultiSelect
        # calls ClearMultiSelection(True) -> Selected := nil), while
        # Ctrl+click leaves the focus where it was. Without this
        # fallback a Shift+click selection had NO current node at all:
        # the context menu lost its file/folder commands and every
        # command keyed on the current node was dead. Fall back to
        # the last node of the multi-selection (the chain is in display
        # order, so this is the bottom node of the range - the clicked
        # node when the range goes downward).
        items = tree_proc(self.tree, TREE_GET_SELECTIONS)
        if isinstance(items, list) and items:
            return items[-1]
        return None

    def add_context_menu_node(self, parent, action, name):
        return menu_proc(parent, MENU_ADD, command=action, caption=name)


    def generate_context_menu(self):
        node_type = None
        if self.selected is not None:
            n = self.get_info(self.selected).image
            if n == self.ICON_PROJ: node_type = NODE_PROJECT
            elif n == self.ICON_DIR: node_type = NODE_DIR
            # the red dead-node variant is the same node kind
            elif n in (self.ICON_BAD, self._icon_bad_red_index()): node_type = NODE_BAD
            elif n == self.ICON_FAV: node_type = NODE_FAV
            else: node_type = NODE_FILE

        # a TOP-LEVEL node (level 1) must never offer "Delete": nodes
        # are only untracked ("Stop tracking this folder/file"), their
        # files/folders stay on the disk. Delete (which moves to the OS
        # trash) is offered only for items INSIDE a node. The delete
        # actions themselves make the same check, so the command
        # palette and the Del key are covered as well.
        sel_is_root_node = False
        if self.selected is not None and node_type in (NODE_DIR, NODE_FILE, NODE_BAD):
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, self.selected)
            if prop and prop.get('level') == 1:
                sel_is_root_node = True

        # a selection INSIDE the tree's 'Favorites' section never
        # offers the disk-destructive and scan-shaped commands: the
        # section is a favorites view - Del removes favorites there
        # (see action_delete_file); 'Stop tracking' would walk up to
        # the path-less section node and DELETE it; 'Delete' would
        # trash a file the user only wanted unlisted. The favorites
        # commands (in the Favorites submenu) are the section's verbs
        sel_in_favs = False
        if self.selected is not None and node_type in (NODE_DIR, NODE_FILE, NODE_BAD):
            sel_in_favs = self._in_favorites_section(self.selected)

        if not self.h_menu:
            self.h_menu = menu_proc(0, MENU_CREATE)

        menu_all = self.h_menu
        menu_proc(menu_all, MENU_CLEAR)
        has_items = False
        last_sep = False

        def item_enabled(item):
            # commands which cannot act on the CURRENT click target are
            # greyed out (they would print a hint or do nothing at all)
            action = item[3]
            if action == "cuda_project_man.action_remove_node":
                # needs a tracked node: an empty click and the project
                # row have none (action_remove_node returns silently)
                return node_type in (NODE_DIR, NODE_FILE, NODE_BAD)
            if action == "cuda_project_man.action_remove_deleted_nodes":
                # nothing to clean up while the root list is empty
                # (no project open, or a project with no nodes yet)
                return bool(self.project.get('nodes'))
            if action in ("cuda_project_man.close_foreign_tabs",
                          "cuda_project_man.close_foreign_tabs_force"):
                # the commands return at once with no project nodes
                return bool(self.project.get('nodes'))
            if action == "cuda_project_man.action_focus_in_fileman" \
                    and node_type in (None, NODE_PROJECT):
                # neither an empty click nor the project row has a disk
                # path: both reveal the PROJECT folder (greyed with no
                # project)
                return bool(self.project_file_path)
            return True

        def add_item(parent_menu, item):
            nonlocal last_sep
            caption, action, hotkey = item[0], item[3], item[4]
            if action in ("sessions_submenu", "favorites_submenu"):
                action = ""
            mid = self.add_context_menu_node(parent_menu, action, caption)
            if hotkey:
                menu_proc(mid, MENU_SET_HOTKEY, hotkey)
            if not item_enabled(item):
                menu_proc(mid, MENU_SET_ENABLED, command=False)
            if parent_menu is menu_all:
                last_sep = False
            return mid

        def add_sep():
            nonlocal last_sep
            if has_items and not last_sep:
                menu_proc(menu_all, MENU_ADD, caption='-')
                last_sep = True

        def item_ok(item):
            action = item[3]
            # no disk deletion for top-level nodes - see the comment
            # at sel_is_root_node above; the ignore commands are skipped
            # for them for the same reason: ignore masks filter only
            # the disk enumeration, they cannot hide a root node (which
            # comes from the project's node list - 'Stop tracking' is
            # the command for those)
            if sel_is_root_node and action in (
                    "cuda_project_man.action_delete_file",
                    "cuda_project_man.action_delete_directory",
                    "cuda_project_man.action_ignore_dir",
                    "cuda_project_man.action_ignore_file"):
                return False
            if sel_in_favs and action in (
                    "cuda_project_man.action_delete_file",
                    "cuda_project_man.action_delete_directory",
                    "cuda_project_man.action_remove_node",
                    "cuda_project_man.action_ignore_dir",
                    "cuda_project_man.action_ignore_file"):
                return False
            return True

        def nodes_to_more(action):
            # 'Stop tracking' / 'Clean up' are the verbs of the project
            # and of a LEVEL-1 node; a nested node is untracked with
            # its root, so they are rare there -> More actions
            if action in ("cuda_project_man.action_remove_node",
                          "cuda_project_man.action_remove_deleted_nodes"):
                return not (node_type in (None, NODE_PROJECT)
                            or sel_is_root_node)
            return False

        def add_flat_group(parent):
            # one group per visible run between the table's "-" items;
            # an empty group (all its items are hidden or moved to
            # "More actions") adds no separator
            nonlocal has_items
            groups = [[]]
            for item in self.menuitems:
                if item[1] != parent:
                    continue
                if node_type not in item[2]:
                    continue
                if item[0] == "-":
                    if groups[-1]:
                        groups.append([])
                    continue
                if not item_ok(item):
                    continue
                if parent == "nodes" and nodes_to_more(item[3]):
                    continue
                groups[-1].append(item)
            for group in groups:
                if not group:
                    continue
                add_sep()
                for item in group:
                    add_item(menu_all, item)
                    has_items = True

        # top floor: the 'Project file' and 'Project sessions'
        # submenus. They are always on the PROJECT row; while the
        # toolbar is hidden they are on EVERY row - the toolbar
        # [Project file] / [Project sessions] buttons are the other
        # home of those commands, and without them the commands would
        # be unreachable from the panel.
        top_project_menus = (node_type == NODE_PROJECT) \
            or (not self.options.get('toolbar', True))
        if top_project_menus:
            mid = self.add_context_menu_node(menu_all, "", _("Project file"))
            self.fill_project_file_menu(mid)
            last_sep = False
            mid = self.add_context_menu_node(menu_all, "", _("Project sessions"))
            self.fill_sessions_menu(mid)
            has_items = True
            last_sep = False

        # the clicked item's OWN verbs first (dir/file), then the
        # project-level verbs: for a level-1 node 'Stop tracking' and
        # 'Clean up' come after the node's folder/file commands, not
        # above them. The project row and an empty click run no
        # dir/file group, so they still start with the Add* items.
        for parent in ("dir", "file", "nodes"):
            add_flat_group(parent)

        # one "More actions" submenu: the same table, rare parents and
        # the level-1-only commands of a nested node. Three runs, with
        # a separator between them (the node's root verbs, the object
        # verbs, the project-wide ones)
        more_nodes = []
        more_obj = []
        more_extra = []
        for item in self.menuitems:
            if node_type not in item[2]:
                continue
            if item[0] == "-":
                continue
            if not item_ok(item):
                continue
            if item[1] == "nodes":
                if nodes_to_more(item[3]):
                    more_nodes.append(item)
            elif item[1] in ("dir_more", "file_more"):
                more_obj.append(item)
            elif item[1] == "extra":
                more_extra.append(item)

        more_runs = [run for run in (more_nodes, more_obj, more_extra) if run]

        if more_runs:
            add_sep()
            menu_more = self.add_context_menu_node(
                menu_all, "", _("More actions"))
            for index, run in enumerate(more_runs):
                if index:
                    menu_proc(menu_more, MENU_ADD, caption='-')
                for item in run:
                    add_item(menu_more, item)
            has_items = True
            last_sep = False

        # the project row's own commands (close the foreign tabs)
        add_flat_group("projnode")

        def add_by_action(action, fill=None, enabled=None):
            nonlocal has_items
            for item in self.menuitems:
                if item[3] != action:
                    continue
                mid = add_item(menu_all, item)
                if fill:
                    fill(mid)
                if enabled is not None and not enabled:
                    menu_proc(mid, MENU_SET_ENABLED, command=False)
                has_items = True
                return

        # bottom floor: the panel commands, flat. 'Save project' is the
        # same item as the toolbar [Project file] menu uses; it acts on
        # the project FILE, so it is offered only on the project row
        # and on an empty click (greyed with no project open)
        add_sep()
        if node_type in (None, NODE_PROJECT):
            add_by_action("cuda_project_man.action_save_project",
                          enabled=bool(self.project_file_path))
        add_by_action("cuda_project_man.action_refresh")
        add_sep()
        add_by_action("favorites_submenu", fill=self.fill_favorites_menu)
        add_sep()
        add_by_action("cuda_project_man.action_config")

    @staticmethod
    def node_ordering(node):
        # sort folders first, then by extension
        path = Path(node)
        return path.is_file(), path.suffix.upper(), path.name.upper()

    @staticmethod
    def node_ordering_direntry(path):
        ''' node_ordering() for os.DirEntry and pathlib.Path '''
        global sort_order
        isfile = path.is_file()
        if sort_order=='ext':
            key = _file_ext(path.name).upper() if isfile else ''
        elif sort_order=='name':
            # the OS file browser's order (see projman_os_sort): Windows
            # Explorer / the Finder / the Linux file managers, with the
            # old .upper() order as the fallback when natsort failed to
            # load
            key = os_name_key(path.name)
        elif sort_order=='size':
            key = -path.stat().st_size if isfile else ''
        elif sort_order=='size-':
            key = path.stat().st_size if isfile else ''
        elif sort_order=='mtime':
            key = -path.stat().st_mtime if isfile else ''
        elif sort_order=='mtime-':
            key = path.stat().st_mtime if isfile else ''
        elif sort_order=='ctime':
            key = -path.stat().st_ctime if isfile else ''
        elif sort_order=='ctime-':
            key = path.stat().st_ctime if isfile else ''
        elif sort_order=='':
            key = ''
        else:
            raise ValueError('Unknown sort_order: '+sort_order)

        return isfile, key, path.name.upper()

    @_with_backup_cause('on project save')
    def add_node(self, path):
        if path:
            # tolerant compare (path_equals): the dialog may return the
            # path with or without the trailing separator ('D:\\' vs
            # 'D:', UNC roots) - an exact 'in' check could let a root
            # node in twice
            if any(path_equals(path, n) for n in self.project["nodes"]):
                return

            msg_status(_("Adding to project: ") + '"' + collapse_filename(path) + '"', True)
            self.project["nodes"].append(path)
            self.project["nodes"].sort(key=Command.node_ordering)
            self._fire_project_nodes_added()
            self.action_refresh()
            if self.project_file_path:
                self.action_save_project_as(self.project_file_path)

    def new_project(self):
        """Reset the plugin state to "no project". Used at plugin startup
        (when nothing is open yet) and by the "one folder" flows
        (issue #6624) — it never touches sessions, tabs or files."""
        # dropping non-empty tree roots (the "one folder" state, the
        # nodes of a closed project) must reach other plugins like any
        # node removal: PROC_PROJECT_NODE_DEL is how e.g. cuda_lsp
        # learns the workspace folders are gone. The event is fired
        # AFTER update_global_data, so a listener that re-reads
        # global_project_info already sees the empty list. (The "close
        # folder" case needs it the most: APPSTATE_PROJECT does not
        # fire there — no project pointer changes in a no-project
        # state.)
        # (getattr: the very first call runs from Command.__init__,
        # before any self.project exists)
        old_proj = getattr(self, 'project', None)
        had_nodes = bool(old_proj.get('nodes')) if old_proj else False
        self.project = normalize_project_data(dict(nodes=[]))
        self.project_file_path = None
        self.update_global_data()
        if had_nodes:
            app_proc(PROC_PROJECT_NODE_DEL, '')
        self.goto_history = []
        self.cur_dir = ''

        app_proc(PROC_SET_FOLDER, '')
        app_proc(PROC_SET_PROJECT, '')

    def add_recent(self, path):
        recent = self.options["recent_projects"]
        if path in recent:
            recent.pop(recent.index(path))

        # the recent list is capped at RECENT_MAX entries (50): it is
        # shared by projects and "Open folder" folders (issue #6624)
        self.options["recent_projects"] = ([path] + recent)[:RECENT_MAX]
        self._save_state()
        self.generate_context_menu()

    def action_new_file(self):
        location = Path(self.get_location_by_index(self.selected))
        if location.is_file():
            location = location.parent

        result = dlg_input(_("New file:"), "")
        if not result:
            return

        if os.sep in result:
            msg_status(_("Incorrect file name"))
            return

        path = location / result
        if path.exists():
            msg_status(_("File already exists: ")
                       + collapse_filename(str(path)))
            self.jump_to_filename(str(path))
            return
        path.touch()
        self.action_refresh()

        #open new file
        self.jump_to_filename(str(path))
        if os.path.isfile(str(path)):
            _file_open(str(path))

    def action_open_def(self):
        # multi-selection aware: every selected FILE goes to the OS
        # default application, one OS call per file
        targets = [str(p) for p in self.selected_locations()
                   if os.path.isfile(str(p))]
        if not targets:
            return
        for sfn in targets:
            self._open_def_one(sfn)

    def _open_def_one(self, sfn):
        """Open ONE existing file with the OS default application."""
        if not os.path.isfile(sfn):
            return
        suffix = OS_SUFFIX
        if suffix=='':
            #Windows
            #os.startfile(sfn) crashes with LSP plugin
            import subprocess
            subprocess.Popen('start "" "{}"'.format(sfn), shell=True, cwd=os.path.dirname(sfn))
        elif suffix=='__mac':
            #macOS
            os.system('open "%s"'%sfn)
        elif suffix=='__haiku':
            #Haiku
            msg_status('"Open in default application" is not implemented for this OS')
        else:
            #other Unixes
            os.spawnvp(os.P_WAIT, 'xdg-open', ('xdg-open', Path(sfn).as_uri()))

    def action_focus_in_fileman(self):
        # the project row and an empty click have no disk item: reveal
        # the PROJECT folder (what "Open project folder" does). The old
        # separate "Open containing folder" command did exactly this
        # routing, it was removed as a duplicate.
        if self.get_node_type() in (None, NODE_PROJECT):
            self.action_open_project_folder()
            return
        fn = self.get_location_by_index(self.selected)
        sfn = str(fn)
        # a path that no longer exists (a dead node) cannot be selected
        # in any file manager: open its PARENT folder instead, so the
        # user still lands where the item used to live
        if not os.path.exists(sfn):
            if not _open_folder_in_fileman(fn.parent):
                msg_status(_('Path not found: ') + sfn)
            return

        suffix = OS_SUFFIX

        if suffix=='':
            #Windows
            #os.system('explorer.exe /select,'+sfn)
            import subprocess
            subprocess.Popen(('explorer.exe', '/select,', sfn), shell=True) # works better
        elif suffix=='__mac':
            #macOS
            #macOS cannot handle quoted filename
            os.system('open --new --reveal '+sfn.replace(' ', '\\ '))
        elif suffix=='__haiku':
            #Haiku
            msg_status('"Reveal in file manager" is not implemented for this OS')
        else:
            #Linux and others
            if os.spawnvp(os.P_WAIT, 'dbus-send', ('dbus-send', '--session', '--dest=org.freedesktop.FileManager1', '--type=method_call', '--print-reply', '/org/freedesktop/FileManager1', 'org.freedesktop.FileManager1.ShowItems', 'array:string:'+fn.as_uri(), 'string:')):
                os.spawnvp(os.P_WAIT, 'xdg-open', ('xdg-open', fn.parent.as_uri()))

    def action_rename(self):
        location = Path(self.get_location_by_index(self.selected))
        e = _file_editor(str(location))

        # TODO: Support unsaved changes when API available
        if e is not None \
        and e.get_prop(PROP_MODIFIED, '') == True \
        and msg_box(_('The file you are renaming has unsaved changes. Would you like to save the changes first?'), MB_OKCANCEL+MB_ICONWARNING) != ID_OK:
            return

        result = dlg_input(_("Rename to:"), str(location.name))
        if not result:
            return
        # the typed name must be a NAME: it is joined onto the parent
        # folder, so a separator or '.'/'..' would escape the folder
        if (os.sep in result) or (os.altsep and os.altsep in result) \
                or result in ('.', '..'):
            msg_status(_("Incorrect file name"))
            return

        new_location = location.parent / result
        if location == new_location:
            return
        # renaming onto an EXISTING name must fail loudly: the old
        # code called Path.replace()/e.save(), which silently
        # OVERWRITES the destination on every OS (the report: "that
        # file gets overwritten... a rename like that should fail and
        # alert"). Case-only renames ('a.txt' -> 'A.TXT') are not
        # collisions on Windows - the name is the same item there.
        if new_location.exists() and not self._same_path(location,
                                                         new_location):
            msg_box(_("Cannot rename - the name already exists:\n")
                    + str(new_location), MB_OK + MB_ICONERROR)
            return

        try:
            if e is not None:
                e.save(str(new_location))
                location.unlink(True)
            else:
                location.replace(new_location)
        except OSError as ex:
            # e.g. the node is stale and its file is gone (a dead
            # node's rename must report, not traceback)
            msg_status(_('Cannot rename: ') + str(ex))
            return

        # a favorited path must not die on a disk rename made from
        # the tree: re-point the favorites entry (and every
        # attachment list of a renamed .cuda-proj) to the new path
        _favorites.rename_path(str(location), str(new_location))

        if self.is_path_in_root(location):
            # re-point the project node DATA-level, not via
            # action_remove_node: its level-1 walk-up would hit the
            # path-less Favorites section node when the rename was
            # started from inside the section
            for n in self.project["nodes"]:
                if path_equals(n, str(location)):
                    self.project["nodes"].remove(n)
                    self._fire_project_nodes_removed()
                    break
            self.add_node(str(new_location))

        # fix filename of existing ui-tab
        for h in ed_handles():
            e = Editor(h)
            if e.get_prop(PROP_FN, '*')==str(location):
                e.save(str(new_location))

        self.action_refresh()
        self.jump_to_filename(str(new_location))
        msg_status(_("Renamed to: ") + str(collapse_filename(str(new_location.name))))

    def action_duplicate(self):
        location = Path(self.get_location_by_index(self.selected))
        e = _file_editor(str(location))

        fn_parts = location.name.split('.')
        from datetime import datetime
        fn_1 = location.name if not fn_parts[0] else fn_parts[0]
        fn_2 = '' if not fn_parts[0] else ('.' + '.'.join(fn_parts[i+1] for i in range(len(fn_parts) - 1)))
        backup_name = fn_1 + '_' + datetime.now().strftime("%y%m%d_%H%M%S") + fn_2 if not os.path.isdir(str(location)) else location.name+' copy'
        result = dlg_input(_("Duplicate to:"), str(backup_name))
        if not result:
            return
        if (os.sep in result) or (os.altsep and os.altsep in result) \
                or result in ('.', '..'):
            msg_status(_("Incorrect file name"))
            return

        new_location = location.parent / result
        if location == new_location:
            return
        # duplicating onto an EXISTING name must fail loudly - the
        # old code overwrote the destination file with copy2
        if new_location.exists():
            msg_box(_("Cannot duplicate - the name already exists:\n")
                    + str(new_location), MB_OK + MB_ICONERROR)
            return

        if e is not None:
            e.save(str(new_location), True)
        else:
            import shutil
            if os.path.isdir(location):
                shutil.copytree(location, new_location, symlinks=False)
            else:
                shutil.copy2(location, new_location)

        if self.is_path_in_root(location):
            self.add_node(str(new_location))

        self.action_refresh()
        msg_status(_("Copied to: ") + str(collapse_filename(str(new_location.name))))

    def _confirm_and_delete(self, what, location):
        """The shared confirmation + deletion of a file/folder INSIDE
        a node. Returns 'trash' / 'permanent' when the item was
        removed from the disk, None when the user cancelled or the
        deletion failed (an error dialog was already shown).

        With a trash-capable OS the confirmation dialog's button is
        "Move to trash" - not a generic "OK" - and the item goes to
        the OS trash/recycle bin. On an OS WITHOUT trash support a
        DIFFERENT dialog appears: the warning icon, the explanation
        that this OS cannot move items to the trash and that the
        deletion is permanent, and the explicit "DELETE PERMANENTLY"
        button (Cancel is focused, so Enter cancels) - the only door
        to the plugin's only permanent deletion."""
        if trash_supported():
            msg = _("Are you sure you want to delete this %s?\n\n%s\n\n"
                    "You can restore it from the %s.") \
                  % (what, str(location), trash_label())
            res = msg_box_ex(_("Delete %s") % what, msg,
                             [_("Move to trash"), _("Cancel")],
                             MB_ICONQUESTION)
            if res != 0:
                return None
            try:
                send_to_trash(location)
            except OSError as e:
                msg_box(_("Cannot move to the %s:\n%s\n\n%s")
                        % (trash_label(), str(location), str(e)),
                        MB_OK + MB_ICONERROR)
                return None
            return 'trash'

        msg = _("This operating system does not support moving files "
                "to the trash.\n\nAre you sure you want to delete this "
                "%s?\n\n%s\n\nThe %s will be deleted PERMANENTLY - "
                "this cannot be undone!") % (what, str(location), what)
        res = msg_box_ex(_("Delete %s") % what, msg,
                         [_("DELETE PERMANENTLY"), _("Cancel")],
                         MB_ICONWARNING, focused=1)
        if res != 0:
            return None
        try:
            delete_permanently(location)
        except OSError as e:
            msg_box(_("Cannot delete:\n%s\n\n%s")
                    % (str(location), str(e)), MB_OK + MB_ICONERROR)
            return None
        return 'permanent'

    def _untrack_root_by_path(self, path):
        """'Stop tracking' for one KNOWN root path (the multi-delete):
        drop only the SAVED node here - the tree itself is rebuilt by
        the caller (_delete_locations_multi refreshes on every exit
        path). Returns True."""

        node = None
        for n in self.project["nodes"]:
            if path_equals(n, str(path)):
                node = n
                break
        if node is not None:
            self.project["nodes"].remove(node)
            self._fire_project_nodes_removed()
        return True

    def _delete_locations_multi(self, locations):
        """Delete/untrack SEVERAL selected locations with grouped
        confirmations (see action_delete_file for the safety rules - a
        root node is only untracked, an inner item goes to the OS
        trash; permanent deletion only on an OS without trash support,
        after the explicit warning). One dialog for the roots, one for
        the trashable items."""
        roots = [p for p in locations if self.is_path_in_root(p)]
        inner = [p for p in locations if not self.is_path_in_root(p)]

        def listing(paths):
            MAX_ITEMS = 8
            lines = [str(p) for p in paths[:MAX_ITEMS]]
            if len(paths) > MAX_ITEMS:
                lines.append('... ' + str(len(paths) - MAX_ITEMS) + _(' more'))
            return '\n'.join(lines)

        if roots:
            msg = (_("Are you sure you want to stop tracking %d entries?\n\n"
                     "%s\n\nThey are only removed from the project tree,\n"
                     "the files/folders themselves stay on the disk.")
                   % (len(roots), listing(roots)))
            res = msg_box_ex(_("Stop tracking"), msg,
                             [_("Stop tracking"), _("Cancel")],
                             MB_ICONQUESTION)
            if res == 0:
                for p in roots:
                    self._untrack_root_by_path(p)

        if not inner:
            self.action_refresh()
            return

        if trash_supported():
            msg = (_("Are you sure you want to delete %d items?\n\n%s\n\n"
                     "You can restore them from the %s.")
                   % (len(inner), listing(inner), trash_label()))
            res = msg_box_ex(_("Delete"), msg,
                             [_("Move to trash"), _("Cancel")],
                             MB_ICONQUESTION)
            if res != 0:
                # roots (if confirmed above) are already untracked - the
                # tree must be rebuilt or they stay visible till refresh
                self.action_refresh()
                return
            failed = []
            for p in inner:
                try:
                    send_to_trash(p)
                except OSError as e:
                    failed.append((p, e))
            for p, e in failed:
                msg_box(_("Cannot move to the %s:\n%s\n\n%s")
                        % (trash_label(), str(p), str(e)),
                        MB_OK + MB_ICONERROR)
            moved = len(inner) - len(failed)
            if moved:
                msg_status(_("Moved to %s: ") % trash_label() + str(moved)
                           + _(' item(s)'))
        else:
            # the single-item flow's warning, once for the whole batch
            msg = (_("This operating system does not support moving files "
                     "to the trash.\n\nAre you sure you want to delete "
                     "%d items?\n\n%s\n\nThey will be deleted "
                     "PERMANENTLY - this cannot be undone!")
                   % (len(inner), listing(inner)))
            res = msg_box_ex(_("Delete"), msg,
                             [_("DELETE PERMANENTLY"), _("Cancel")],
                             MB_ICONWARNING, focused=1)
            if res != 0:
                # same as above: already-untracked roots need the rebuild
                self.action_refresh()
                return
            for p in inner:
                try:
                    if p.is_dir():
                        import shutil
                        shutil.rmtree(str(p))
                    else:
                        os.remove(str(p))
                except OSError as e:
                    msg_box(_("Cannot delete:\n%s\n\n%s")
                            % (str(p), str(e)), MB_OK + MB_ICONERROR)
        self.action_refresh()

    def action_delete_file(self):
        """Context menu / Del key on a file.

        A TOP-LEVEL NODE is never touched on the disk: the user is asked
        whether to stop tracking it, and the node is only removed from
        the project tree (action_remove_node).
        A file INSIDE a node is moved to the OS trash/recycle bin -
        never deleted permanently on Windows/macOS/Linux; only on an
        OS without any trash support, after the separate warning
        dialog with the "DELETE PERMANENTLY" button, can it be
        permanently deleted (_confirm_and_delete). A failed move
        leaves the file in place and reports the reason."""
        # nodes inside the tree's 'Favorites' section are REMOVED FROM
        # FAVORITES, never sent to the trash: the section is a
        # favorites view - its Del key and delete commands unlist the
        # favorites; the files themselves are deleted from their
        # normal place in the tree (or the OS), not from here. ONE
        # confirmation dialog, see _remove_section_favorites
        inside, outside = self._split_selection_favorites()
        if inside:
            if not self._remove_section_favorites(inside):
                return
            if not outside:
                return

        locations = [Path(p) for p in outside]
        if len(locations) > 1:
            self._delete_locations_multi(locations)
            return
        location = locations[0]

        # a root node: only the tree entry goes, the disk file stays
        if self.is_path_in_root(location):
            self.confirm_stop_tracking(location)
            return

        outcome = self._confirm_and_delete(_("file"), location)
        if outcome is None:
            return

        # a root node never reaches here (it returns above), so this is
        # a file inside a node: refresh the parent folder of the tree.
        # A mixed selection may still FOCUS a Favorites-section child:
        # its parent is the path-less section, so a full rebuild takes
        # the parent-refresh's place (see the guard in
        # action_refresh_int)
        if self._in_favorites_section(self.selected):
            self.action_refresh()
        else:
            h_parent = tree_proc(self.tree, TREE_ITEM_GET_PROPS, self.selected)['parent']
            tree_proc(self.tree, TREE_ITEM_SELECT, h_parent)
            self.action_refresh(h_parent)
        if outcome == 'trash':
            msg_status(_("Moved to %s: ") % trash_label() + str(location.name))
        else:
            msg_status(_("Deleted permanently: ") + str(location.name))

    def action_ignore_dir(self):
        """Context menu of a folder INSIDE a root node (issue #6696):
        append the folder's name to the 'no_dirs' ignore masks - every
        folder with this name stops showing in the tree (the same
        effect as typing the mask into the options dialog). Root nodes
        don't get the command: masks filter the disk enumeration only,
        a root node comes from the project's node list."""
        self._add_to_ignore_masks("no_dirs", _("folders"))

    def action_ignore_file(self):
        """Context menu of a file inside a root node (issue #6696):
        append the file's name to the 'no_files' ignore masks - every
        file with this name stops showing in the tree."""
        self._add_to_ignore_masks("no_files", _("files"))

    def _add_to_ignore_masks(self, opt_key, what):
        """Shared body of the two 'Add to ignore ...' context-menu
        commands: add the selected item's NAME to the option's mask
        list (';'-separated fnmatch masks over base names), save the
        options and refresh the tree so the item disappears at once.
        A name already in the list is reported, not duplicated."""
        node = self.selected
        if node is None:
            return
        path = str(self.get_location_by_index(node))
        name = os.path.basename(path)
        if not name:
            return
        masks = str(self.options.get(opt_key, "") or "").strip()
        items = [m.strip() for m in masks.split(";") if m.strip()]
        if name in items:
            msg_status(_("Already in ignore list: ") + name)
            return
        items.append(name)
        self.options[opt_key] = ";".join(items)
        self.save_options()
        self.action_refresh()
        msg_status(_("Added to ignore %s: ") % what + name)

    def confirm_stop_tracking(self, location):
        """Ask whether to stop tracking the given top-level node, then
        untrack it (action_remove_node): the entry is removed from the
        project tree ONLY - the file/folder itself is never deleted,
        moved or changed on the disk. Used by the Del key and by the
        delete commands when they land on a root node. The button says
        what it does - "Stop tracking", not a generic "OK"."""
        is_dir = location.is_dir()
        what = _("folder") if is_dir else _("file")
        msg = _("Are you sure you want to stop tracking this %s?\n\n%s\n\n"
                "It is only removed from the project tree,\n"
                "the %s itself stays on the disk.") % (what, str(location), what)
        res = msg_box_ex(_("Stop tracking"), msg,
                         [_("Stop tracking"), _("Cancel")],
                         MB_ICONQUESTION)
        if res != 0:
            return

        self.action_remove_node()

    def _clip_paths_text(self, convert):
        """Set the clipboard to the converted path(s) of the selection
        (multi-selection aware): one path = a plain line, several
        paths = OS-newline-joined lines."""
        lines = [convert(str(p)) for p in self.selected_locations()]
        lines = [ln for ln in lines if ln]
        if not lines:
            return
        text = lines[0] if len(lines) == 1 else os.linesep.join(lines)
        app_proc(PROC_SET_CLIP, text)
        # a path copy is a copy: it must never enable move-on-paste
        self._clip_last = text
        self.action_cut_activate = False

    def action_copy_relative_path(self):
        def convert(file_path):
            project_node = ''
            for node in self.project["nodes"]:
                if (file_path+os.sep).startswith(node+os.sep):
                    project_node = node
                    break
            if project_node:
                file_path = file_path[len(os.path.dirname(project_node))+1:]
            return file_path
        self._clip_paths_text(convert)

    def action_copy_path(self):
        # "Copy path" copies the FULL path; the relative form is the
        # separate "Copy relative path" command. (This used to strip
        # the project folder, i.e. it was a second relative-path copy.)
        self._clip_paths_text(str)

    def _clip_paths(self):
        """Valid paths of the selection for the clipboard. One path is
        set as a plain line (paste it anywhere); several paths are
        joined with the OS newline - action_paste understands the
        multi-line form and pastes every line."""
        paths = [str(p) for p in self.selected_locations()
                 if p.is_file() or p.is_dir()]
        if not paths:
            return None
        if len(paths) == 1:
            return paths[0]
        return os.linesep.join(paths)

    def action_cut(self):
        clip = self._clip_paths()
        if clip is not None:
            app_proc(PROC_SET_CLIP, clip)
            self._clip_last = clip
            # the marker only with a written clipboard: a cut that put
            # nothing on the clipboard must not mark the next paste
            self.action_cut_activate = True

    def action_copy(self):
        clip = self._clip_paths()
        if clip is not None:
            app_proc(PROC_SET_CLIP, clip)
            self._clip_last = clip
        # a copy NEVER means "move on paste": reset the marker even
        # when nothing was written - the user's last intent was Copy
        # (the bug: after any Cut, Ctrl+C + Ctrl+V moved the files)
        self.action_cut_activate = False

    @staticmethod
    def _same_path(a, b):
        """True when both paths name the same item - Windows compares
        file names case-insensitively ('A.txt' == 'a.txt'), so a
        case-only rename is not a name collision there."""
        return os.path.normcase(str(a)) == os.path.normcase(str(b))

    @staticmethod
    def _is_within(path, folder):
        """True when path is folder itself or lies inside it (a folder
        pasted/moved into its own subtree is impossible; shutil would
        only raise its 'into itself' error)."""
        try:
            Path(os.path.normcase(str(path))) \
                .relative_to(os.path.normcase(str(folder)))
            return True
        except ValueError:
            return False

    @staticmethod
    def _unique_path(dst):
        """The first free 'name - Copy.ext' variant of dst - the
        Windows Explorer duplicate naming ('name - Copy (2).ext',
        'name - Copy (3).ext', ...). Copy-paste uses it whenever the
        destination name is taken: a paste must NEVER overwrite."""
        p = Path(dst)
        for tail in [' - Copy'] + [' - Copy (%d)' % i
                                    for i in range(2, 100)]:
            cand = p.parent / (p.stem + tail + p.suffix)
            if not cand.exists():
                return cand
        raise OSError(_('No free file name for: ') + str(p))

    def _paste_destination(self):
        """The folder to paste into: the selected folder node (a file
        node means its parent), falling back to the folder of the last
        tree click. None (with a status message) when no folder is
        known - pasting onto a dead/root node used to build a RELATIVE
        destination and quietly drop files into the process CWD."""
        loc = str(self.get_location_by_index(self.selected))
        if loc and not loc.startswith('.'):
            p = Path(loc)
            if p.is_dir():
                return p
            if p.is_file():
                return p.parent
        cur = self.cur_dir or ''
        if cur and Path(cur).is_dir():
            return Path(cur)
        msg_status(_('Select a destination folder first'))
        return None

    def _trash_for_replace(self, dst):
        """Remove the existing dst for a confirmed 'Replace' - to the
        OS trash, so a replace stays reversible; never a silent disk
        overwrite. Returns True when dst is gone. On an OS without
        trash support the permanent deletion needs its own explicit
        confirmation (the same rule as the delete flow)."""
        if trash_supported():
            try:
                send_to_trash(dst)
                return True
            except OSError as e:
                msg_box(_("Cannot move to the %s:\n%s\n\n%s")
                        % (trash_label(), str(dst), str(e)),
                        MB_OK + MB_ICONERROR)
                return False
        msg = _("This operating system does not support moving files "
                "to the trash.\n\nThe existing item will be deleted "
                "PERMANENTLY so the pasted one can replace it - this "
                "cannot be undone!\n\n%s") % str(dst)
        res = msg_box_ex(_("Replace"), msg,
                         [_("DELETE PERMANENTLY"), _("Skip")],
                         MB_ICONWARNING, focused=1)
        if res != 0:
            return False
        try:
            delete_permanently(dst)
        except OSError as e:
            msg_box(_("Cannot delete:\n%s\n\n%s")
                    % (str(dst), str(e)), MB_OK + MB_ICONERROR)
            return False
        return True

    def action_paste(self):
        location = app_proc(PROC_GET_CLIP, '')
        # the clipboard no longer holds what pm's Cut/Copy last wrote
        # (it was replaced by another app or action): its content is
        # not pm's cut anymore - pasting it must COPY, silently moving
        # foreign content would be unexpected data loss
        if self.action_cut_activate and (location != self._clip_last):
            self.action_cut_activate = False
        # the clipboard may carry SEVERAL paths (a multi-selection copy
        # joins them with the OS newline): paste every valid line, the
        # single-path form is the old behavior
        sources = [ln for ln in str(location).splitlines()
                   if ln and (Path(ln).is_file() or Path(ln).is_dir())]
        if not sources:
            return

        dst_dir = self._paste_destination()
        if dst_dir is None:
            return

        # resolve (source, destination) pairs; the degenerate cases
        # get a status line, not an exception (the old cut-paste onto
        # an existing name crashed with a raw shutil.Error traceback)
        pairs = []
        for src in sources:
            src = Path(src)
            dst = dst_dir / src.name
            if self._same_path(src, dst):
                # pasting an item onto itself: a cut is a no-op, and
                # a copy keeps both via the 'name - Copy' stamp
                continue
            if src.is_dir() and self._is_within(dst, src):
                msg_status(_('Cannot paste a folder into itself: ')
                           + collapse_filename(str(src)))
                continue
            pairs.append((src, dst))

        # a COPY paste never asks and never overwrites: every taken
        # destination name gets the 'name - Copy' stamp. Only a CUT
        # paste onto an existing name asks - ONE dialog for the whole
        # batch, with the keep-both choice focused (the safe option)
        mode = 'stamp'
        if self.action_cut_activate:
            conflicts = [(s, d) for s, d in pairs if d.exists()]
            if conflicts:
                if len(conflicts) == 1:
                    msg = (_("The destination already has an item "
                             "named:") + "\n\n"
                           + str(conflicts[0][1].name)
                           + "\n\n" + _("Replace it with the pasted "
                                          "one?"))
                    buttons = [_("Replace"), _("Paste as copy"),
                               _("Skip")]
                else:
                    msg = (_("%d items at the destination already "
                             "exist.") % len(conflicts)
                           + "\n\n" + _("Replace them with the "
                                          "pasted ones?"))
                    buttons = [_("Replace all"), _("Paste all as copies"),
                               _("Skip all")]
                res = msg_box_ex(_("Replace"), msg, buttons,
                                 MB_ICONQUESTION, focused=1)
                mode = ('replace', 'stamp', 'skip')[res]

        for src, dst in pairs:
            self._paste_one(src, dst, mode)
        self.action_refresh()

    def _paste_one(self, src, dst, mode):
        """Paste ONE source onto its destination path; mode is the
        batch's conflict decision (see action_paste):
        - 'stamp' (a copy paste, or the 'Paste as copy' choice): the
          taken destination name is NEVER touched - the item lands as
          'name - Copy' (Windows Explorer duplicate naming) and a cut
          source stays in place (keep both)
        - 'replace' (a cut paste only): the existing destination item
          goes to the trash FIRST - reversible, never an overwrite -
          then the source moves onto it
        - 'skip': nothing happens, both items stay as they are
        Disk errors report on the status line, never a traceback."""
        import shutil
        try:
            if dst.exists():
                if mode == 'skip':
                    msg_status(_('Skipped, already exists: ')
                               + collapse_filename(str(dst)))
                    return
                if mode == 'replace':
                    if not self._trash_for_replace(dst):
                        return
                    move = self.action_cut_activate
                else:
                    # 'stamp': keep both - even a cut source is only
                    # copied, the original stays where it is
                    dst = self._unique_path(dst)
                    move = False
            else:
                move = self.action_cut_activate

            if move:
                shutil.move(str(src), str(dst))
                # a cut-paste MOVES the source: a favorited path must
                # not die on it - re-point the favorite to the new
                # location, exactly like the tree's Rename does
                _favorites.rename_path(str(src), str(dst))
            elif src.is_dir():
                # copytree, not the removed distutils (gone in Python
                # 3.12): it refuses to merge into an existing folder,
                # which is exactly the wanted never-merge behavior
                shutil.copytree(str(src), str(dst), symlinks=False)
            else:
                shutil.copy2(str(src), str(dst))
        except OSError as ex:
            msg_status(_('Cannot paste: ') + str(ex))

    def get_w_h(self):
        w_ = 600
        h_ = 600
        r = app_proc(PROC_COORD_MONITOR, 0)
        if r:
            w_ = (r[2]-r[0]) // 3
            h_ = (r[3]-r[1]) // 4

        return w_, h_

    def callback_button_ok(self, id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_HIDE)

    def show_memo(self, text, caption):
        w_, h_ = self.get_w_h()
        colors = _favorites.get_theme_ui_colors()

        def on_form_key(id_dlg, id_ctl, data='', info=''):
            # button_ex has no "default button" support, so the form
            # handles Enter itself (Esc closes the modal form - engine)
            if id_ctl == VK_ENTER and not (data or ''):
                dlg_proc(id_dlg, DLG_HIDE)
                return False
            return None

        fprop = {
            'w': w_,
            'h': h_,
            'w_min': 300,
            'h_min': 150,
            'cap': caption,
            'border': DBORDER_SIZE,
            'keypreview': True,     # needed for on_key_down (Enter = OK)
            'on_key_down': on_form_key,
        }
        if colors['form_bg'] is not None:
            fprop['color'] = colors['form_bg']
        h = dlg_proc(0, DLG_CREATE)
        dlg_proc(h, DLG_PROP_SET, prop=fprop)

        # button_ex = the flat themed CudaText button (follows the UI
        # theme); the OS 'button' cannot be themed via the dialog API.
        # It draws its caption itself, so no '&' accelerator
        n = dlg_proc(h, DLG_CTL_ADD, prop='button_ex')
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
            'name': 'btn_ok',
            'a_l': None,
            'a_t': None,
            'a_r': ('', ']'),
            'a_b': ('', ']'),
            'sp_a': 6,
            'x': w_-100,
            # BTN_OK_ADD (+7px on OK/Cancel buttons, like every dialog
            # of the plugin) - the default button height here is 25
            'y': h_-6-25-BTN_OK_ADD,
            'w': 100-6,
            'h': 25+BTN_OK_ADD,
            'cap': _('OK'),
            'on_change': 'module=cuda_project_man;cmd=callback_button_ok;',
        })

        mp = {
            'name': 'memo_log',
            'val': text,
            'a_r': ('btn_ok', ']'),
            'a_b': ('btn_ok', '['),
            'x': 6,
            'y': 6,
            'w': w_-6*2,
            'h': h_-6*3-25-BTN_OK_ADD,
            'ex0': True,           # read-only (dialog API prop of edit/memo)
            'ex1': True,           # monospaced font
        }
        if colors['edit_bg'] is not None:
            mp['color'] = colors['edit_bg']
        if colors['edit_font'] is not None:
            mp['font_color'] = colors['edit_font']
        n = dlg_proc(h, DLG_CTL_ADD, prop='memo')
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop=mp)

        dlg_proc(h, DLG_CTL_FOCUS, name='btn_ok')
        dlg_proc(h, DLG_SCALE)
        dlg_proc(h, DLG_SHOW_MODAL)
        dlg_proc(h, DLG_FREE)

    def convert_size(self, size_bytes):
        size_bytes = int(size_bytes)
        if size_bytes == 0:
            return '0 b'
        size_name = ('b', 'kB', 'mB', 'gB')
        import math
        i = int(math.floor(math.log(size_bytes, 1024)))
        p = math.pow(1024, i)
        s = round(size_bytes / p, 2)
        return str("%s %s" % (s, size_name[i]))

    def action_get_properties(self):
        import os
        import datetime
        selected = self.get_location_by_index(self.selected)
        if os.path.exists(selected):
            if os.path.isfile(selected):
                text = _('File: ') + str(selected) + "\n"
                text += _('Size: ') + self.convert_size(os.path.getsize(selected)) + "\n"
                text += _('Date of creation: ') + str(datetime.datetime.fromtimestamp(int(os.path.getctime(selected)))) + "\n"
                text += _('Date of opening: ') + str(datetime.datetime.fromtimestamp(int(os.path.getatime(selected)))) + "\n"
                text += _('Date of modification: ') + str(datetime.datetime.fromtimestamp(int(os.path.getmtime(selected)))) + "\n"
            elif os.path.isdir(selected):
                text = _('Folder: ') + str(selected) + "\n"

                def folder_stats(path):
                    # single recursive walk returns (total_size,
                    # file_count, dir_count, symlink_count): counting
                    # files, sub-directories and symlinks here avoids
                    # walking the tree a second time just for the
                    # counts. Symlinks are NOT followed (same rule as
                    # the old folder_size) so cyclic links cannot loop
                    # forever -- they are only counted.
                    total = 0
                    files = 0
                    dirs = 0
                    symlinks = 0
                    try:
                        it = os.scandir(path)
                    except OSError:
                        return total, files, dirs, symlinks
                    with it:
                        for entry in it:
                            try:
                                if entry.is_symlink():
                                    symlinks += 1
                                    continue
                                if entry.is_dir(follow_symlinks=False):
                                    dirs += 1
                                    sub_size, sub_files, sub_dirs, sub_syml = folder_stats(entry.path)
                                    total += sub_size
                                    files += sub_files
                                    dirs += sub_dirs
                                    symlinks += sub_syml
                                elif entry.is_file(follow_symlinks=False):
                                    total += entry.stat(follow_symlinks=False).st_size
                                    files += 1
                            except OSError:
                                continue
                    return total, files, dirs, symlinks

                total_size, file_count, dir_count, symlink_count = folder_stats(selected)
                text += _('Size: ') + str(self.convert_size(total_size)) + "\n"
                text += _('Files: ') + str(file_count) + "\n"
                text += _('Folders: ') + str(dir_count) + "\n"
                if symlink_count:
                    text += _('Symlinks: ') + str(symlink_count) + "\n"
        else:
            text = _('Object not found')

        if text:
            self.show_memo(text, _('Properties'))

    def action_delete_directory(self):
        """Context menu / Del key on a folder - see action_delete_file:
        a top-level node is only untracked, a folder inside a node is
        moved to the OS trash/recycle bin; only on an OS without any
        trash support, after the separate warning dialog with the
        "DELETE PERMANENTLY" button, can it be permanently deleted."""
        # see action_delete_file: a Favorites-section child is removed
        # from favorites (with the confirmation dialog), the disk
        # folder is never touched from there
        inside, outside = self._split_selection_favorites()
        if inside:
            if not self._remove_section_favorites(inside):
                return
            if not outside:
                return

        locations = [Path(p) for p in outside]
        if len(locations) > 1:
            self._delete_locations_multi(locations)
            return
        location = locations[0]

        # a root node: only the tree entry goes, the disk folder stays
        if self.is_path_in_root(location):
            self.confirm_stop_tracking(location)
            return

        outcome = self._confirm_and_delete(_("folder"), location)
        if outcome is None:
            return

        # see action_delete_file: a mixed selection may focus a
        # Favorites-section child - its path-less parent must not be
        # parent-refreshed, a full rebuild takes its place
        if self._in_favorites_section(self.selected):
            self.action_refresh()
        else:
            h_parent = tree_proc(self.tree, TREE_ITEM_GET_PROPS, self.selected)['parent']
            tree_proc(self.tree, TREE_ITEM_SELECT, h_parent)
            self.action_refresh(h_parent)

        # str() like in the tree click: cur_dir must stay a str for
        # path_contains() (see do_unfold_first); skip the parasitic '.'
        path = str(self.get_location_by_index(self.selected))
        if path and not path.startswith('.'):
            app_proc(PROC_SET_FOLDER, path)
            self.cur_dir = path

        if outcome == 'trash':
            msg_status(_("Moved to %s: ") % trash_label() + str(location.name))
        else:
            msg_status(_("Deleted permanently: ") + str(location.name))

    def action_new_directory(self):
        location = Path(self.get_location_by_index(self.selected))
        if location.is_file():
            location = location.parent
        result = dlg_input(_("New folder:"), "")
        if not result:
            return
        if (os.sep in result) or (os.altsep and os.altsep in result) \
                or result in ('.', '..'):
            msg_status(_("Incorrect file name"))
            return

        location = location / result
        if location.exists():
            msg_status(_("Folder already exists: ")
                       + collapse_filename(str(location)))
            return
        location.mkdir()
        self.action_refresh()
        self.jump_to_filename(str(location))

    def action_find_in_directory(self):
        location = str(self.get_location_by_index(self.selected))
        try:
            import cuda_find_in_files as fif
            msg_status(_('Called "Find in Files" for "%s"') % location)
            fif.show_dlg(what="", opts={"fold": location})
        except ImportError:
            try:
                from cuda_find_in_files4 import show_fif4
                msg_status(_('Called "Find in Files 4" for "%s"') % location)
                show_fif4({'with': {
                    'in_what': '',
                    'wk_fold': location,
                    'wk_incl': '*'
                    }})
            except ImportError:
                msg_box(_('Plugin "Find in Files" or "Find in Files 4" is not installed; install it first'), MB_OK + MB_ICONERROR)


    def action_refresh(self, parent=None):
        # panel may be not created yet (plugin was lazy-loaded by a menu
        # command, side panel never shown): nothing to refresh, the tree
        # is filled by init_panel() when the panel is shown
        if not self.tree:
            return

        # capture the selection's identity BEFORE the rebuild (the
        # CONTEXT: path + parent path + favorites flag - the same path
        # can sit in the tree twice, see _selected_context/_select_node)
        sel_fn = ''
        sel_ctx = ('', '', False)
        id = self.selected
        if id:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, id)
            if prop:
                sel_fn = prop.get('data', '')
                sel_ctx = self._selected_context()
        # tell refresh_int's fill whether the restore will re-select
        # after the lock (its anchor select must be skipped then)
        self._refresh_restore_pending = bool(sel_fn)

        # the Favorites section node is path-less (data=''), so
        # enum_all_getfolds cannot collect its unfold state the way it
        # collects the folder nodes' - remember it directly, or EVERY
        # full refresh (rename, a favorites edit: anything that calls
        # action_refresh) would collapse the section
        section_unfolded = False
        h_section = self._favorites_section_handle()
        if h_section is not None:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, h_section)
            section_unfolded = bool(prop and not prop['folded'])

        # it was hard to add TREE_LOCK/UNLOCK directly into action_refresh_int
        tree_proc(self.tree, TREE_LOCK)
        try:
            unfolds = []
            self.enum_all_getfolds(unfolds)
            #msg_box('unfolds:\n'+', '.join(unfolds), MB_OK)

            if self.tree_filter:
                if parent is None:
                    # the filter field is active: re-run the BACKGROUND
                    # filtered scan (action_refresh_int would show
                    # everything); the tree is refilled when it finishes
                    self._filter_start(self.tree_filter)
                else:
                    # refresh ONE node, filtered: the same cheap lazy
                    # refill an expand does (from the index / one-level
                    # name filter) - see _filter_refill_children
                    fn = str(self.get_location_by_index(parent) or '')
                    if fn:
                        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX,
                                          parent) or []
                        for item in items:
                            tree_proc(self.tree, TREE_ITEM_DELETE,
                                      item['id'])
                        self._filter_refill_children(parent, fn)
            else:
                self.action_refresh_int(parent)

            self.enum_all_setfolds(unfolds)
            if section_unfolded and not self.tree_filter:
                # restore the section's own unfold state (its path-less
                # node is never in `unfolds`); the filtered tree has no
                # section at all
                h = self._favorites_section_handle()
                if h is not None:
                    tree_proc(self.tree, TREE_ITEM_UNFOLD, h)
        finally:
            tree_proc(self.tree, TREE_UNLOCK)

        # a full refresh rebuilt the tree: the auto-refresh cached snapshots
        # belong to the old node handles - drop them (the TTL stamps
        # too: every level was just re-read from disk)
        if parent is None:
            self._autorefresh_reset()
            # the rebuilt tree has a fresh visible-folders set: match
            # the native watches to it at once (not debounced - this
            # is the one shape event which sees the whole settled
            # tree), and re-arm the one-time 'watcher active' status
            # hint
            self._dirwatch_announced = False
            self._dirwatch_reconcile()

        if sel_fn:
            # the context-aware single-select restore: a FOLDER node
            # keeps its selection across a refresh too, the EXACT node
            # of a twice-placed path is picked (not its root-node
            # sibling), and exactly ONE node ends up selected.
            # Runs OUTSIDE the tree lock: LCL's KeyDown handles
            # Left/Right through FTreeNodes.FLastMultiSelected /
            # Tree.Selected, and both the lock (BeginUpdate defers
            # nothing here) and the selection-change rebind settle
            # fully only after TREE_UNLOCK - re-selecting under the
            # lock left the multiselect chain stale, and Left/Right
            # then acted on a node that was no longer there (the keys
            # looked dead until a click re-focussed a row).
            if not self._select_node(sel_fn, sel_ctx[1], sel_ctx[2]):
                items_root = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
                if items_root:
                    tree_proc(self.tree, TREE_ITEM_SELECT,
                              items_root[0]['id'])
        self._refresh_restore_pending = False


    def get_project_name(self):

        if self.project_file_path is None:
            # the "Open folder" state is the only other persistent panel
            # state (issue #6624): mark it, so a tree restored after a
            # restart ("Folder (No project)") is told apart from a plain
            # untitled "Add folder" tree ("(No project)"), which does not
            # survive a restart
            if self.options.get('opened_folder'):
                return _("Folder (No project)")
            return PROJECT_UNSAVED_NAME
        else:
            return self.project_file_path.stem

    def _update_root_caption(self):
        """Set the tree root's text to the current panel state
        (get_project_name) in place, WITHOUT rebuilding the tree. The
        caption depends on opened_folder, which changes on paths that
        don't run a full action_refresh right after (the root node is
        removed with a single TREE_ITEM_DELETE by "Stop tracking";
        _open_folder_independent used to set opened_folder after
        add_node's refresh) — the caption must follow the state change
        immediately, not on the next manual refresh or restart."""
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0) or []
        if items:
            tree_proc(self.tree, TREE_ITEM_SET_TEXT, items[0]['id'], 0,
                      self.get_project_name())

    def action_refresh_int(self, parent=None):

        global sort_order
        sort_order = self.options.get('sort_order', 'ext')

        unfold = parent is None
        dead_roots = set()
        if parent is None:
            # the FULL refresh is a rebuild: the caller (action_
            # refresh) captures the selection's identity BEFORE the
            # lock and re-selects it AFTER TREE_UNLOCK (see the
            # comment at the method's tail) - nothing to do here
            # clear tree
            tree_proc(self.tree, TREE_ITEM_DELETE, 0)
            project_name = self.get_project_name()

            parent = tree_proc(
                self.tree,
                TREE_ITEM_ADD,
                0,
                -1,
                project_name,
                self.ICON_PROJ,
            )

            # ANCHOR SELECTION - only when NOTHING is to be restored
            # by the caller: the tree is multi-select
            # (TREE_SET_MULSELECT), and LCL's TreeNode.Selected:=true
            # ADDS to the selection - it never clears the previous
            # one. action_refresh skips this anchor when it captured
            # a selection to re-apply after TREE_UNLOCK (its restore
            # is then the only selection); without one, the project
            # node is the initial selection as before.
            #select 1st node
            if not getattr(self, '_refresh_restore_pending', False):
                items_root = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
                if items_root:
                    tree_proc(self.tree, TREE_ITEM_SELECT,
                              items_root[0]['id'])

            # the project's attached favorites sit at the very top,
            # right below the project name and before every project
            # node (see _add_favorites_section)
            self._add_favorites_section(parent)

            # the nodes list is snapshotted first (sorted like the
            # tree shows them); the DEAD ones (path gone on disk) are
            # kept in the list below, marked ICON_BAD - a root node is
            # the user's explicit tracking, never auto-removed
            nodes = list(map(Path, self.project.get("nodes", [])))
            if sort_order != '':
                nodes = sorted(nodes, key=Command.node_ordering_direntry)
            for pnode in nodes:
                spath = str(pnode)
                if not os.path.exists(spath):
                    dead_roots.add(spath)
        else:
            fn = str(self.get_location_by_index(parent)) # str() is required for old Python 3.5 for os.scandir()
            # a path-less parent must never be scanned: the tree's
            # 'Favorites' section node carries data='' which str()s to
            # '.', and os.scandir('.') would pour the CWD's content
            # into the section ("the content of other node appears in
            # the favorite list", fixed at the root here - the delete
            # flows used to parent-refresh the section). Anything not
            # a directory is equally unscannable: just skip it
            if not fn or fn == '.' or not os.path.isdir(fn):
                return
            #print('Reading dir:', fn)
            try:
                if hasattr(os, "scandir") and callable(os.scandir):
                    if sort_order == '':
                        scandir_ = list(os.scandir(fn))
                        dirs_ = [i for i in scandir_ if i.is_dir()]
                        files_ = [i for i in scandir_ if not i.is_dir()]
                        nodes = dirs_ + files_
                    else:
                        nodes = sorted(os.scandir(fn), key=Command.node_ordering_direntry)
                else:
                    # support for old Python 3.4
                    if sort_order == '':
                        nodes = Path(fn).iterdir()
                    else:
                        nodes = sorted(Path(fn).iterdir(), key=Command.node_ordering)
            except Exception:
                tree_proc(self.tree, TREE_ITEM_SET_ICON, parent,
                          image_index=self._icon_bad_red_index())
                raise # good to see the error

        # one '.gitignore' ask per refill, not one per node: the
        # per-node is_filename_ignored below takes the pre-fetched
        # snapshot (each ask stats every root's file - see
        # _gitignore_snapshot)
        gi_snap = self._gitignore_snapshot()
        for path in nodes:
            # DirEntry or Path?
            if isinstance(path, Path):
                spath = str(path)
            else:
                spath = path.path
            is_dir = path.is_dir()
            sname = path.name
            if is_win_root(spath) or (not sname):
                sname = spath
            elif spath in dead_roots:
                # dead root: KEEP the node (never auto-untrack it), mark
                # it with the error icon; the hidden/ignored checks do
                # not apply to a path which does not exist at all
                pass
            elif self.options.get("no_hidden", True) and is_hidden(spath):
                continue
            elif self.is_filename_ignored(spath, is_dir, gi_snap):
                continue
            elif self.is_opened_project_file(spath):
                continue

            if spath in dead_roots:
                # the RED error icon: the path is gone on disk
                imageindex = self._icon_bad_red_index()
            else:
                imageindex = self._node_icon(spath, sname, is_dir)

            index = tree_proc(
                self.tree,
                TREE_ITEM_ADD,
                parent,
                -1,
                sname,
                imageindex,
                data=spath
                )

            # an EMPTY-CAPTION child for folders: the node only
            # exists to give the folder its fold arrow (the real rows
            # are filled in on the expand, tree_on_unfold); its
            # caption stays EMPTY so nothing readable is ever shown -
            # the rows the fill did not place yet are simply not there
            if imageindex == self.ICON_DIR:
                tree_proc(
                    self.tree,
                    TREE_ITEM_ADD,
                    index,
                    -1,
                    '',
                    -1
                    )

        if unfold:
            tree_proc(self.tree, TREE_ITEM_UNFOLD, parent)
        # the FULL refresh is a rebuild: restore the selection the
        # user had - the EXACT node (path + parent context + favorites
        # flag, see _select_node), files and folders both. With a
        # restore pending, no anchor selection was made above, so this
        # is the ONLY selection - no double-selection. When its node
        # is gone, the fallback selects the project node alone.
        # the selection restore is NOT here anymore: a full refresh
        # (parent None) always runs inside action_refresh's
        # TREE_LOCK, and re-selecting under the lock leaves LCL's
        # multiselect chain stale (Left/Right then act on a dead
        # node - the fold keys looked dead after F5 until a click).
        # action_refresh performs the SAME context-aware restore
        # AFTER TREE_UNLOCK now. The single-node caller (tree_on_
        # unfold, parent!=None) never restores anything (sel_
        # restore stays '' there).

    #------------- lazy auto-refresh (see projman_autorefresh) ------

    def _autorefresh_state_blocked(self):
        """True while the tree is in a state NO auto-refresh trigger
        may touch - the SHARED guards, checked by every trigger
        whichever option owns it:

        - the panel/tree is not there;
        - a drag&drop is in progress: the inner mouse-tracked drag
          (_tree_drag_mode), the Windows OLE round-trip of our own
          drag-out (_tree_drag_out_item / _drag_hover_kind), or an OS
          file manager drag hovering the panel (_drag_hover_kind) -
          the tree is mid-gesture, rows must not move under it;
        - the tree filter is active or its background scan is running
          (the filtered tree has its own lazy refills - a rescan would
          fight them);
        - the filter's live rebuild is filling levels right now
          (_filter_rebuilding), or this module is applying its own
          rows (_ar_applying) - the tree_on_unfold hook of the
          programmatic unfolds below must not re-refill levels being
          filled."""
        self._drag_out_settle()
        if not self.tree:
            return True
        if self._tree_drag_mode or self._tree_drag_out_item:
            return True
        if self._drag_hover_kind:
            return True
        if self.tree_filter or self._filter_search_running():
            return True
        if self._filter_rebuilding or self._ar_applying:
            return True
        return False

    def _autorefresh_blocked(self, watcher=False):
        """True when the given trigger may not run right now: the
        shared state guards of _autorefresh_state_blocked, plus the
        OPTION gate of the caller. The two refresh options are
        INDEPENDENT triggers of one scan pipeline: 'autorefresh'
        gates the lazy interaction triggers (click, key navigation);
        'watcher' (watcher=True - any 'watcher_mode' but 'disabled',
        see projman_dirwatch.available) gates the engine watcher's
        paths (the reconcile, the events). Either works alone, and
        the focus round (the watcher's healing net) runs whenever
        either is on - see _autorefresh_on_focus."""
        if watcher:
            if not _dw.available(self):
                return True
        elif not self.options.get('autorefresh', True):
            return True
        return self._autorefresh_state_blocked()

    def _autorefresh_folder_of_item(self, item):
        """Folder path to re-scan for the tree node `item`: the node
        itself when it is a folder (a favorite folder included - its
        rows are on screen exactly like a root's); the node's PARENT
        LEVEL when it is a file under a folder NODE (a file's rows
        live in its parent's level); '' when the node must not be
        re-scanned by the level pipeline (path-less nodes: the
        project root, the 'Favorites' section header - data=''
        would scandir('.') like the same guard in action_refresh_int;
        a STANDALONE file - a file root or a favorite file, whose
        parent is not a tree node and whose own refresh verb is the
        cheap existence flip, see _autorefresh_file_flip_item; a
        dead handle)."""
        if item is None:
            return ''
        prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
        if not prop or not prop.get('data'):
            return ''
        path = str(prop['data'])
        if prop.get('icon', -1) == self.ICON_DIR:
            return path if os.path.isdir(path) else ''
        # a file node (and a dead node: its parent level still shows
        # the rows which must go) - the parent LEVEL owns its rows,
        # and the TREE parent decides which level that is, not the
        # disk: a file root's disk parent is not a tree node, and
        # scanning it would update nothing
        d = os.path.dirname(path)
        if not d or not os.path.isdir(d):
            return ''
        parent = prop.get('parent')
        if parent:
            pprop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, parent)
            if pprop and pprop.get('data') \
                    and path_equals(str(pprop['data']), d):
                return d
        return ''

    def _autorefresh_native_covered(self, path):
        """True when the folder `path` needs NO interaction trigger:
        it is watched AND its engine record runs ReadDirectoryChangesW
        RIGHT NOW (the reconcile's cache, projman_dirwatch:
        FolderWatcher.is_native) - every disk change of the level
        already arrives as an instant event, so the lazy click/key-nav
        re-scan would read a folder the events keep correct (the
        native skip, see the projman_dirwatch module docstring). Two
        folders always keep their triggers: one whose watch is
        missing or poll-faced (poll is slow by design - the interval
        may be raised BECAUSE the triggers cover the attention
        between the ticks), and one whose circuit-breaker window is
        OPEN (the click is the escape hatch which bypasses the
        breaker - it must stay). The focus round is NEVER skipped:
        it is the healing net of the events dropped while the app
        was inactive or a gesture owned the tree."""
        if not path:
            return False
        dw = self._dirwatch
        if dw is None or not dw.is_native(path):
            return False
        breaker = self._ar_breaker
        if breaker:
            rec = breaker.get(path)
            if rec and time.monotonic() < rec[1]:
                return False
        return True

    def _autorefresh_queue(self, path, fresh=False, watcher=False):
        """Queue ONE folder for a lazy re-scan. `fresh=True` ignores
        the per-folder TTL AND the circuit breaker (the click trigger:
        the user explicitly pointed AT the folder - it may always be
        re-read, at the cost of at most one blocked syscall, the same
        exposure the synchronous expand has always had). The TTL (a
        scan inside AUTOREFRESH_DIR_TTL_MS) makes the repeated
        triggers free: the app-focus spam of alt-tabbing never
        re-reads a folder twice inside the window. `watcher=True`
        (the native folder watcher reported a REAL disk change)
        ignores only the TTL - the rows changed after the last scan
        whenever that ran, so the 2 s window must not swallow the
        tail of a burst (a scan which ran mid-burst leaves the
        events after it stale) - but the breaker still guards a
        sick folder: its events are dropped while the backoff
        window is open (the engine's poll will not re-report the
        same change - its snapshot already moved past it; the
        healing is the app-focus round, which never skips a
        folder, and an explicit click/F5, which bypasses the
        breaker)."""
        if not path:
            return
        if self._ar_snapshots is None:
            self._ar_snapshots = {}
        if self._ar_scanned_at is None:
            self._ar_scanned_at = {}
        now = time.monotonic()
        if not fresh:
            if not watcher:
                stamp = self._ar_scanned_at.get(path)
                if stamp is not None and (now - stamp) * 1000.0 < _ar.AUTOREFRESH_DIR_TTL_MS:
                    return
            # the per-folder circuit breaker: a folder whose recent
            # scans failed or crawled is skipped until its backoff
            # window expires; a clean fast scan resets it
            breaker = self._ar_breaker
            if breaker:
                rec = breaker.get(path)
                if rec and now < rec[1]:
                    return
        self._ar_scanned_at[path] = now
        if self._ar_scan is not None:
            if self._ar_pending is None:
                self._ar_pending = set()
            self._ar_pending.add(path)
            return
        self._autorefresh_start(path)

    def _autorefresh_start(self, path):
        """Start the ONE main-thread re-scan of `path` - NO threads,
        the F5/manual-refresh model: the FolderScanner runs in time
        slices on the UI timer (see _autorefresh_tick), at most
        SCAN_SLICE_BUDGET_MS of work per tick, so the panel and the
        whole editor stay responsive; a scanner is never started
        while another runs - the pending set collects the requests
        instead (they are NEVER dropped). The options are snapshotted
        here so a scan finishes with the rows it began with."""
        opts = {
            'no_hidden': bool(self.options.get('no_hidden', True)),
            'no_files': str(self.options.get('no_files', '') or ''),
            'no_dirs': str(self.options.get('no_dirs', '') or ''),
            'gitignore': self._gitignore_snapshot(),
            'sort_order': self.options.get('sort_order', 'ext'),
            'proj_file': str(self.project_file_path or ''),
        }
        self._ar_opts = opts
        self._ar_scan = _ar.FolderScanner(path, opts)
        timer_proc(TIMER_START, self._autorefresh_tick,
                   _ar.SCAN_SLICE_TIMER_MS)

    def _autorefresh_tick(self, tag=''):
        """One time slice of the running main-thread re-scan (NO
        threads): the scanner consumes entries for at most
        SCAN_SLICE_BUDGET_MS, then this returns to the message loop
        and the next tick continues - a huge or filter-driver-slowed
        folder costs a short hiccup per tick, never one long freeze;
        a folder which fits into one slice behaves exactly like the
        synchronous manual refresh. When the scanner finishes, its
        rows are applied to the tree, the timer stops, and the
        requests which piled up meanwhile are pumped. A slow or
        failed scan feeds the per-folder circuit breaker."""
        s = self._ar_scan
        if s is None:
            self._autorefresh_timer_stop()
            return
        try:
            more = s.step(_ar.SCAN_SLICE_BUDGET_MS)
        except Exception:
            # a bug in the scan must not kill the timer loop: log it
            # with the traceback, finish the scanner as failed, go on
            log_error('Project Manager: auto-refresh scan crashed '
                      'for "{}"'.format(s.path))
            s.rows = None
            s.failed = True
            s.done = True
            more = False
        if more:
            return
        self._ar_scan = None
        self._autorefresh_timer_stop()
        self._autorefresh_done(s)
        self._autorefresh_pump()

    def _autorefresh_done(self, s):
        """A scanner finished: apply its rows, and feed the per-folder
        circuit breaker. A scan which failed, or whose accumulated
        WORK time (the sum of its slices - the idle gaps between
        ticks are excluded) exceeded SLOW_SCAN_MS, pushes the folder
        into an exponentially growing backoff window: one sick folder
        then costs the UI at most one blocked syscall per window
        instead of hiccuping tick after tick forever. A clean fast
        scan resets the folder's breaker state; an explicit user
        action (a click, fresh=True) bypasses the breaker at queue
        time, so the user can always force a re-read."""
        if s.failed or s.rows is None:
            self._ar_breaker_strike(s.path)
        elif s.work_ms > _ar.SLOW_SCAN_MS:
            self._ar_breaker_strike(s.path)
        else:
            self._ar_breaker_clear(s.path)
        self._autorefresh_apply(s)

    def _ar_breaker_strike(self, path):
        """Record one failed/crawling scan of `path` and open its
        backoff window: BREAKER_BASE_SEC doubling per strike, capped
        at BREAKER_MAX_SEC, so a permanently sick folder is re-probed
        at most once per window instead of being dropped forever. The
        FIRST strike of a folder says so on the status bar once (the
        red '!' icon already covers the failed case visually);
        further strikes stay silent."""
        d = self._ar_breaker
        if d is None:
            d = {}
            self._ar_breaker = d
        fails = d.get(path, (0, 0.0))[0] + 1
        until = time.monotonic() + min(
            _ar.BREAKER_MAX_SEC,
            _ar.BREAKER_BASE_SEC * (2 ** (fails - 1)))
        d[path] = (fails, until)
        if fails == 1:
            msg_status(_('Project Manager: "%s" refreshes too slowly,'
                         ' backing off its auto-refresh')
                       % (os.path.basename(path) or path,))

    def _ar_breaker_clear(self, path):
        """A clean fast scan of `path`: forget its breaker state."""
        if self._ar_breaker:
            self._ar_breaker.pop(path, None)

    def _panel_is_visible(self):
        """True when the Project Manager panel is really on screen:
        the side panel AREA must be shown (PROC_SHOW_SIDEPANEL_GET)
        and the Project panel must be the one active in it
        (PROC_SIDEPANEL_GET returns the caption of the last active
        side panel - "Project" here; the same idiom the goto command
        uses to decide whether the tree needs opening first). The
        previous probe - DLG_PROP_GET 'vis' on the dialog handle -
        was worthless for a DOCKED dialog: the form reports itself
        visible even while the side panel hosting it is hidden, so
        the guard never once fired. Best-effort BY DESIGN: anything
        unexpected answers True, so a strange app state can never
        switch the whole auto-refresh off - the guard only ever
        SKIPS work nobody can see."""
        if not self.h_dlg:
            return False
        try:
            if not app_proc(PROC_SHOW_SIDEPANEL_GET, ''):
                return False
            return app_proc(PROC_SIDEPANEL_GET, '') == self.title
        except Exception:
            # intentional silence: an unreadable app state must
            # not disable the refresh - assume visible
            return True

    def _autorefresh_timer_stop(self):
        timer_proc(TIMER_STOP, self._autorefresh_tick, 0)

    def _autorefresh_apply(self, w):
        """Apply one finished worker's rows to the tree (UI thread).
        The folder's node is found BY PATH (the tree may have been
        rebuilt while the scan ran); its children rows are diffed
        against the cached snapshot and only the changed spans are
        deleted/inserted in place, under TREE_LOCK, with the folder's
        own unfold state kept. An unreadable folder marks its node
        ICON_BAD like the expand does; an unchanged level is not
        touched at all."""
        if not self.tree:
            return
        path = w.path
        rows = w.rows
        if self._ar_snapshots is None:
            self._ar_snapshots = {}
        old = self._ar_snapshots.get(path)
        # find the folder's node by path: the fresh scan only makes
        # sense for a node which is on screen
        node = None

        def cb(fn, h):
            nonlocal node
            if fn == path:
                node = h
                # keep walking: the same path can sit in the tree
                # TWICE (a Favorites-section copy next to the real
                # node, issue #6681) - the real node must win
                return self._in_favorites_section(h)
            return True

        self.enum_all(cb)
        if node is None:
            # the node is gone (the user folded it away / the tree was
            # rebuilt): drop the stale snapshot, nothing to update
            self._ar_snapshots.pop(path, None)
            return
        if rows is None:
            # the folder cannot be read: mark the node like the expand
            # does - the shared _node_mark_dead (the red '!' icon AND
            # the stale rows of an expanded node cleared), the next
            # F5 / expand handles the rest
            self._node_mark_dead(node)
            return
        kids = [it for it in (tree_proc(self.tree,
                                        TREE_ITEM_ENUM_EX, node) or [])
                if it.get('data')]
        if old is None:
            # NO cached snapshot (the first scan of this folder, or the
            # cache was reset): diff against the rows the LEVEL really
            # shows now - rows an expand already placed are kept, not
            # duplicated, and rows the expand showed but the scan does
            # not find anymore are deleted like any change
            old = []
            for it in kids:
                p = tree_proc(self.tree, TREE_ITEM_GET_PROPS, it['id'])
                if p:
                    old.append((p.get('text', ''), p.get('data', ''),
                                bool(p.get('sub_items'))))
        if _ar.rows_equal(old, rows):
            # unchanged: refresh the snapshot stamp only - no tree call
            # at all (no repaint, no selection churn). A folder which
            # READS again after a failed scan (marked ICON_BAD, a dead
            # or unreachable path which came back) loses the error icon
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, node)
            if prop and prop.get('icon', -1) in (self.ICON_BAD,
                                                 self._icon_bad_red_index()):
                tree_proc(self.tree, TREE_ITEM_SET_ICON, node,
                          image_index=self._node_icon(
                              path, os.path.basename(path), True))
            self._ar_snapshots[path] = rows
            return
        # remember the selection to restore: the diff can delete its
        # node (the file went away) - it is re-selected by PATH when it
        # still exists
        sel_path = ''
        sel = self.selected
        if sel:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, sel)
            if prop:
                sel_path = str(prop.get('data', '') or '')
        old_rows = old
        dels, ins = _ar.rows_diff(old_rows, rows)
        self._ar_applying = True
        tree_proc(self.tree, TREE_LOCK)
        try:
            # delete back-to-front: the indices of `dels` are into the
            # OLD row list and stay valid that way
            for idx in sorted(set(dels), reverse=True):
                if idx < len(kids):
                    tree_proc(self.tree, TREE_ITEM_DELETE,
                              kids[idx]['id'])
            # insert ASCENDING by the FINAL position: each insert lands
            # where the row belongs in the new list (rows_diff gives
            # positions in `rows`), the tail shifts as they come
            for at, row in sorted(ins, key=lambda p: p[0]):
                sname, spath, is_dir = row
                child = tree_proc(self.tree, TREE_ITEM_ADD, node, at,
                                  sname,
                                  self._node_icon(spath, sname, is_dir),
                                  data=spath)
                if child and is_dir:
                    tree_proc(self.tree, TREE_ITEM_ADD, child, -1,
                              '', -1)
        finally:
            tree_proc(self.tree, TREE_UNLOCK)
            self._ar_applying = False
        self._ar_snapshots[path] = rows
        if sel_path:
            self._filter_select_by_path(sel_path)

    def _autorefresh_pump(self):
        """A scan just finished: start the next queued folder, if any.
        Takes the queue in a stable order (sorted by path) so repeated
        rounds visit the folders deterministically. Folders whose
        breaker window opened while they sat in the queue are DROPPED
        here, not deferred: a sick folder must not eat the queue's
        turn, and the healing is the app-focus round / an explicit
        click (the engine's poll will not re-report a change it
        already reported - its snapshot moved past it).
        This is also the third pump point of the watcher's DEFERRED
        events (the applier's own refill blocked them while the scan
        ran - the tree is stable again here; the deferred pump may
        itself have started the next scan, which then wins the
        single-scanner slot)."""
        self._dirwatch_pump_deferred()
        if self._ar_scan is not None:
            # the deferred pump just started the next scan
            return
        pending = self._ar_pending
        if not pending:
            return
        # one round takes ONE folder: the timer-driven loop keeps the
        # panel responsive between scans
        breaker = self._ar_breaker
        now = time.monotonic()
        for path in sorted(pending):
            pending.discard(path)
            if breaker:
                rec = breaker.get(path)
                if rec and now < rec[1]:
                    continue
            self._autorefresh_start(path)
            return

    def _autorefresh_keynav_arm(self):
        """(Re)arm the one-shot keyboard-navigation debounce: the folder
        under the selection is queued only after the selection RESTS
        (AUTOREFRESH_KEY_DEBOUNCE_MS after the LAST navigation key), so
        arrowing through a screenful of nodes fires ONE re-scan, of
        the node it lands on.

        Armed from form_key_down, which runs BEFORE the tree control
        moves the selection with the key - so the arm must NOT read
        the selection (it would record the PRE-move node, and the fire
        would then always bail as 'the selection moved on'). The
        current selection is read in fire(), after the move settles."""
        if self._autorefresh_blocked():
            return
        timer_proc(TIMER_STOP, self._autorefresh_keynav_fire, 0)
        timer_proc(TIMER_START_ONE, self._autorefresh_keynav_fire,
                   _ar.AUTOREFRESH_KEY_DEBOUNCE_MS)

    def _autorefresh_keynav_fire(self, tag=None):
        """The keynav debounce passed: the selection rested somewhere -
        queue the folder under it (a folder node itself, a file node's
        parent folder). Skipped when the selection did not really move
        since the last landing (repeated keys on the same node are not
        a navigation - nothing new to look at), when a click already
        re-scanned the same node (_ar_last_sel is set there too), and
        when a NATIVE watch covers the folder (the native skip: every
        change already arrived as an event - see
        _autorefresh_native_covered)."""
        if self._autorefresh_blocked():
            return
        sel = self.selected
        if sel is None or sel == self._ar_last_sel:
            return
        self._ar_last_sel = sel
        folder = self._autorefresh_folder_of_item(sel)
        if folder:
            if self._autorefresh_native_covered(folder):
                return
            self._autorefresh_queue(folder)
        else:
            # a standalone file node (a file root, a favorite file):
            # the cheap existence flip is its refresh verb
            self._autorefresh_file_flip_item(sel)

    def _autorefresh_on_click(self, item):
        """The click trigger (the agreed #6721 behavior): the clicked
        node's folder is re-scanned FRESH (the TTL is ignored - the
        user explicitly pointed at the node). Multi-selection clicks
        (Ctrl/Shift held) and drag gestures never reach here - the
        guards below keep them pure selection/move gestures. A NATIVE
        watch skips the re-scan (the native skip: the events already
        keep the level correct) - except for a breaker-locked folder,
        whose click is the escape hatch (see
        _autorefresh_native_covered)."""
        if self._autorefresh_blocked():
            return
        if ('c' in self._tree_press_state) or ('s' in self._tree_press_state):
            return
        if self._tree_suppress_click:
            return
        folder = self._autorefresh_folder_of_item(item)
        if folder:
            if self._autorefresh_native_covered(folder):
                return
            self._autorefresh_queue(folder, fresh=True)
        else:
            # a standalone file node (a file root, a favorite file):
            # the cheap existence flip is its refresh verb
            self._autorefresh_file_flip_item(item)

    def _autorefresh_on_unfold(self, item):
        """The expand trigger: tree_on_unfold already re-reads the level
        (action_refresh_int), so no scan is needed - only the snapshot
        cache is dropped: the refill placed rows the module did not see,
        and the TTL clock starts now (a click right after the expand
        must not re-scan the same folder). The hygiene runs whatever
        the refresh options are set to: the snapshot cache serves the
        WATCHER's scans too, and a stale snapshot after a refill would
        make the next watcher diff re-insert rows the refill already
        placed (the diff would run against the pre-refill rows)."""
        if not self.tree:
            return
        path = ''
        prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item) \
            if item else None
        if prop and prop.get('data'):
            path = str(prop['data'])
        if path and not self._in_favorites_section(item):
            if self._ar_snapshots is not None:
                self._ar_snapshots.pop(path, None)
            if self._ar_scanned_at is None:
                self._ar_scanned_at = {}
            self._ar_scanned_at[path] = time.monotonic()

    def _node_mark_dead(self, h):
        """Mark the node h as DEAD (the path is gone on disk): the red
        '!' error icon, and - when the node is EXPANDED with its
        content visible - its rows are deleted too: a deleted folder
        must not keep showing the children it had when it died, they
        are as gone as the folder itself. The node itself is NEVER
        auto-removed (a root node is the user's explicit tracking;
        'Stop tracking' / 'Clean up missing paths' is the only way).
        The shared marker of the expand's dead branch, the existence
        pass and the apply's unreadable-folder path."""
        if not self.tree or h is None:
            return
        prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, h)
        red = self._icon_bad_red_index()
        if not (prop and prop.get('icon', -1) in (self.ICON_BAD, red)):
            tree_proc(self.tree, TREE_ITEM_SET_ICON, h,
                      image_index=red)
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, h)
        # the rows under an EXPANDED dead node are stale: a folder
        # deleted in the file manager keeps its tree rows visible
        # otherwise (the level never re-reads - the node has no path
        # to scandir anymore). Delete them, and let the node stand
        # collapsed and empty with the red '!'
        if prop and not prop.get('folded', True):
            kids = tree_proc(self.tree, TREE_ITEM_ENUM_EX, h) or []
            if kids:
                tree_proc(self.tree, TREE_LOCK)
                try:
                    for it in kids:
                        tree_proc(self.tree, TREE_ITEM_DELETE,
                                  it['id'])
                finally:
                    tree_proc(self.tree, TREE_UNLOCK)
                tree_proc(self.tree, TREE_ITEM_FOLD, h)

    def _autorefresh_mark_root_dead(self, h):
        """The existence pass's mark: the root node's path is gone on
        disk - the shared _node_mark_dead (red '!' icon + the stale
        rows of an expanded node cleared)."""
        self._node_mark_dead(h)

    def _autorefresh_mark_root_alive(self, h):
        """The existence pass's un-mark: a dead-marked root's path came
        back on disk - the normal icon replaces the red one (a FOLDER
        root's folder icon, a FILE root's file icon - the old code
        hardcoded the folder icon, and a revived file root kept
        looking like a folder), and a revived FOLDER node gets its
        EXPANDER ARROW back: _node_mark_dead
        deleted every child row of the dead node, and a childless
        node shows no [+]/arrow - the restored folder looked
        unexpandable until a full refresh. The placeholder child
        (an empty-caption row, the same trick every lazy folder uses)
        gives the node its arrow back; the real rows appear on the
        expand / the next scan, exactly like any other folder."""
        path = str(self.get_location_by_index(h) or '')
        if not self.tree or h is None or not path:
            return
        is_dir = os.path.isdir(path)
        tree_proc(self.tree, TREE_ITEM_SET_ICON, h,
                  image_index=self._node_icon(path,
                                               os.path.basename(path),
                                               is_dir))
        if not is_dir:
            return
        kids = tree_proc(self.tree, TREE_ITEM_ENUM_EX, h) or []
        if not kids:
            # the empty placeholder child which carries the arrow
            tree_proc(self.tree, TREE_ITEM_ADD, h, -1, '', -1)

    def _file_nodes_mark(self, path, alive):
        """Flip the dead/alive state of EVERY tree node whose data is
        `path` - the subject of a single-file watch or of a standalone
        file node's click (a file root, a favorite file; the same path
        can sit in the tree twice, both copies flip). `alive` restores
        the FILE icon of a dead-marked node (never a folder icon: the
        subject is a file); not-alive marks the shared red '!' (a
        root node is never auto-removed - see _node_mark_dead)."""
        if not self.tree or not path:
            return
        red = self._icon_bad_red_index()
        handles = []

        def cb(fn, h):
            if fn and path_equals(str(fn), path):
                handles.append(h)
            return True

        self.enum_all(cb)
        for h in handles:
            if alive:
                prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, h)
                if prop and prop.get('icon', -1) in (self.ICON_BAD, red):
                    tree_proc(self.tree, TREE_ITEM_SET_ICON, h,
                              image_index=self._node_icon(
                                  path, os.path.basename(path), False))
            else:
                self._node_mark_dead(h)

    def _autorefresh_file_flip_item(self, item):
        """The interaction trigger of a STANDALONE file node - a file
        root ("Add file..."), a favorite file: the nodes whose parent
        is not a tree level. There is no folder level to re-scan (the
        level pipeline owns every other node), so the verb is the
        CHEAP existence flip of the file's own row - one
        os.path.exists, the red '!' icon on/off, no scandir at all.
        Not for folder nodes (their verb is the level scan) and not
        for dead FOLDER nodes (the focus round's existence pass owns
        their revival)."""
        if item is None or not self.tree:
            return
        try:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
        except Exception:
            return
        if not prop or not prop.get('data'):
            return
        if prop.get('icon', -1) == self.ICON_DIR:
            return
        path = str(prop['data'])
        if os.path.isdir(path):
            # a dead/revived FOLDER node: not a file subject (the
            # existence pass owns its revival)
            return
        self._file_nodes_mark(path, os.path.exists(path))

    def _autorefresh_on_focus(self):
        """The focus trigger (on_app_activate, and the panel's
        re-show - do_show): the round which makes the tree CORRECT
        after anything it could not see. Its head is the watcher's
        RESUME: the reconcile re-arms the watches suspended on app
        deactivation - the engine takes a fresh silent snapshot of
        each, the events of the inactive gap are swallowed by design
        - and then two halves:

        (a) the EXISTENCE pass over EVERY root node's own path - one
        os.path.exists per root, no scandir: a tracked folder/file
        deleted in the file manager gets the red error icon the
        moment the user returns (a collapsed root shows no content,
        scanning its rows would be pure waste - the expand re-reads
        them on demand anyway), and a dead-marked root whose path
        came back loses the red icon at once.

        (b) the CONTENT round over the VISIBLE UNFOLDED folders only
        (see focus_round_folders): what the user is actually looking
        at is worth one scandir each; folded levels are not (the
        expand refreshes them when they are opened).

        The content round IS the freshness answer for the inactive
        gap: the tree does not need the watcher's EVENTS, it needs to
        be CORRECT, and re-reading the visible levels from disk (the
        truth) achieves that no matter how many events were dropped
        while CudaText sat in the background. It runs when EITHER
        refresh option is on (autorefresh: the classic
        rescan-on-attention; watcher: the healing net of its dropped
        events), never for a hidden panel - a hidden tree is kept
        fresh by the watcher's events, which ARE applied to it (see
        _dirwatch_event), and the panel-show path runs this very
        round. Throttled to one round per AUTOREFRESH_FOCUS_MIN_SEC
        (the alt-tab spam stays free, the per-folder TTL covers the
        rest) - EXCEPT right after a deactivation which SUSPENDED
        poll watches (the _dirwatch_gap flag): the re-armed watches
        take a fresh silent snapshot AFTER the gap's changes, so no
        event can ever report them and this round is their only
        healer - it runs UNTHROTTLED once (see
        _dirwatch_suspend_poll)."""
        # the watcher's resume + safety-net reconcile first: re-arms
        # the watches suspended on deactivation (fresh silent
        # snapshots in the engine) and matches whatever tree shape
        # change slipped past the fold/unfold hooks
        self._dirwatch_reconcile()
        if self._autorefresh_state_blocked():
            return
        if not (self.options.get('autorefresh', True)
                or _dw.available(self)):
            # both refresh options are off: nothing to heal
            return
        now = time.monotonic()
        if not self._dirwatch_gap \
                and now - self._ar_focus_stamp < _ar.AUTOREFRESH_FOCUS_MIN_SEC:
            return
        if not self._panel_is_visible():
            # a hidden panel shows no rows; its tree stays fresh
            # through the watcher's events (applied to the hidden
            # tree) - the halves below would be scans nobody sees.
            # The throttle is NOT consumed: the panel-show round must
            # not wait behind a hidden skipped one. The SUSPEND GAP
            # flag also survives: its healing round belongs to the
            # first round which really runs (the panel's show runs
            # this very round)
            return
        self._ar_focus_stamp = now
        # the gap's healing round is running: whatever it re-reads
        # covers the changes of the unwatched gap
        self._dirwatch_gap = False
        # (a) the existence pass: cheap, no worker, no queue
        _ar.focus_roots_existence(
            self,
            self._autorefresh_mark_root_dead,
            self._autorefresh_mark_root_alive,
        )
        # (b) the content round of the visible unfolded folders
        for path in _ar.focus_round_folders(self):
            self._autorefresh_queue(path)

    def _autorefresh_reset(self):
        """Drop every auto-refresh state (project switch, full refresh:
        the snapshots belong to the old tree). A mid-scan scanner is
        simply dropped - its half-consumed iterator is closed by the
        garbage collector, there is no thread to abandon anymore. The
        breaker is dropped too: a full refresh is an explicit user
        action, the folders deserve a fresh probe. The watcher's
        DEFERRED events go with it: a full refresh re-reads every
        visible level from disk, which produces their result directly
        - queueing them afterwards would be redundant scans."""
        self._ar_snapshots = {}
        self._ar_scanned_at = {}
        self._ar_pending = None
        self._ar_last_sel = None
        self._ar_breaker = None
        self._ar_scan = None
        self._dirwatch_deferred = None
        timer_proc(TIMER_STOP, self._dirwatch_pump_fire, 0)
        # a full refresh re-reads every visible level from disk: the
        # suspend gap's changes are covered by its own result, no
        # forced heal round is needed anymore
        self._dirwatch_gap = False
        timer_proc(TIMER_STOP, self._autorefresh_tick, 0)
        timer_proc(TIMER_STOP, self._autorefresh_keynav_fire, 0)

    #------------- native folder watcher (see projman_dirwatch)

    def _dirwatch_reconcile(self):
        """Match the folder watcher to the CURRENT 'watcher_mode' and
        the CURRENT tree (the event-driven auto-refresh trigger,
        INDEPENDENT of the 'autorefresh' interaction triggers - see
        projman_dirwatch: every mode but 'disabled' arms ENGINE
        watches through the dir_watch4 mode API - 'native_fallback'
        ("Auto", the default), 'native' and 'poll' pass their
        DIRWMODE_* constant; the engine's watcher thread does every
        poll, the plugin runs no timer of its own). Runs at
        every tree shape change (full refresh, fold/unfold
        debounced, options apply, panel init) and at the head of
        every app-focus round - which also makes it the RESUME half
        of the deactivation suspend: a watch stopped by
        _dirwatch_suspend_poll is simply absent from the
        bookkeeping, and the diff STARTs it again. A tree
        mid-gesture (drag, filter, apply) is not a stable state -
        the reconcile waits for the next chance. 'disabled' stops
        everything. Announces the watcher once per tree rebuild:
        "active (N folders, native/polled)" when watches armed - or
        "off (native watching is not available)" in the 'native'
        mode where NOTHING could arm (non-Windows: the API contract
        says START itself returns False there; or the engine's
        completion port failed to create on Windows) - the
        interaction triggers and the focus round keep the tree
        correct either way."""
        if not _dw.available(self):
            if self._dirwatch is not None or self._dirwatch_deferred:
                self._dirwatch_stop_all()
            return
        if self._autorefresh_blocked(watcher=True):
            # no tree / mid-drag / filter active / rows being applied:
            # the tree is not in a stable state, the watches must not
            # be recomputed from it - the next shape event or focus
            # round reconciles
            return
        if self._dirwatch is None:
            self._dirwatch = _dw.FolderWatcher(self)
        armed, wanted = self._dirwatch.reconcile()
        if armed and not self._dirwatch_announced:
            self._dirwatch_announced = True
            # the suffix tells the user which face of the engine
            # serves the watches: ', native' (ReadDirectoryChangesW
            # serves at least one of our watches) or ', polled'
            # (the engine's background poll serves them all)
            msg_status(_('Project Manager: folder watcher active'
                         ' (%d watches%s)')
                       % (armed, self._dirwatch.mode_suffix()))
        elif not armed and wanted \
                and _dw.mode_of(self) == 'native':
            # the 'native' mode with every START rejected: non-Windows
            # (START itself returns False there - the API contract),
            # or the engine's completion port could not be created.
            # Nothing can run native - say so once; the folders keep
            # the interaction triggers and the focus round
            if not self._dirwatch_announced:
                self._dirwatch_announced = True
                msg_status(_('Project Manager: folder watcher off '
                             '(native watching is not available)'))
        # the tree is stable now: the events which arrived while a
        # gesture owned it are real disk changes - queue them
        self._dirwatch_pump_deferred()

    def _dirwatch_schedule(self):
        """(Re)arm the one-shot reconcile debounce: bursts of shape
        events (a refresh restoring 50 saved unfold levels fires
        on_unfold per node) collapse into ONE reconcile, 300 ms after
        the last of them - the pattern of the keyboard-navigation
        debounce (_autorefresh_keynav_arm)."""
        timer_proc(TIMER_STOP, self._dirwatch_fire, 0)
        timer_proc(TIMER_START_ONE, self._dirwatch_fire,
                   _dw.DIRWATCH_RECONCILE_MS)

    def _dirwatch_fire(self, tag=''):
        """The debounced reconcile (see _dirwatch_schedule)."""
        self._dirwatch_reconcile()

    def _dirwatch_pump_deferred(self):
        """Queue the watcher events which arrived while a drag, a
        filter session or the applier's own refill owned the tree
        (Command._dirwatch_deferred): rows must not move under a
        gesture, but the change is REAL - a drop could rely only on
        the interaction triggers healing it, and the native-skip
        (_autorefresh_native_covered) took exactly those away for
        natively-watched folders. Pumped with watcher=True (the TTL
        is bypassed, the breaker is respected) at the three points
        where the tree becomes stable again: the head of every stable
        reconcile (shape changes, the app-focus round), the end of a
        drag (_end_drag_gesture: the drop event, tree_mouse_up, and the
        hover timer's released-button check), and the end of every
        applied scan (_autorefresh_pump). While the tree is STILL
        unstable the set stays deferred and a one-shot retry is armed
        (_dirwatch_pump_soon): nothing is lost, and no pump point has to
        be perfectly timed."""
        # a drag-out whose drop event never came would keep the tree
        # blocked: settle it first (the retry of this pump is its grace)
        self._drag_out_settle()
        d = self._dirwatch_deferred
        if not d:
            return
        if self._autorefresh_state_blocked():
            # the tree is not stable: keep the events. A GESTURE gets a
            # retry timer (the safety net of a drag whose end no code
            # path of ours saw); a filter session or the applier's own
            # refill ends in their own pump point, so no timer is armed
            # for them (a filter left active must not tick forever)
            if self._tree_drag_mode or self._tree_drag_out_item \
                    or self._drag_hover_kind:
                self._dirwatch_pump_soon()
            return
        self._dirwatch_deferred = None
        for p in sorted(d):
            self._autorefresh_queue(p, watcher=True)

    def _dirwatch_pump_soon(self):
        """(Re)arm the one-shot retry of _dirwatch_pump_deferred: the
        blocked pump keeps the deferred events and asks for another
        try, DIRWATCH_PUMP_RETRY_MS later. Re-arming restarts the
        delay, so a long drag costs one cheap timer tick per retry
        window, never a burst of them. No retry without a tree: the
        next stable reconcile pumps the set then (a full refresh
        re-reads the levels and drops the set)."""
        if not self.tree:
            return
        timer_proc(TIMER_STOP, self._dirwatch_pump_fire, 0)
        timer_proc(TIMER_START_ONE, self._dirwatch_pump_fire,
                   self.DIRWATCH_PUMP_RETRY_MS)

    def _dirwatch_pump_fire(self, tag=''):
        """The deferred-event retry timer fired (see
        _dirwatch_pump_soon): pump now, or re-arm once more."""
        self._dirwatch_pump_deferred()

    def _dirwatch_stop_all(self):
        """Stop every watch of the folder watcher (the 'disabled'
        mode, app exit): the engine-side watches are released by
        DIRWATCH_STOP, the reconcile debounce is stopped, the
        deferred events are dropped (a dead trigger needs no
        healing), the suspend-gap flag is cleared (a dead watcher
        has no gap to heal), and the manager is dropped - a later
        reconcile (if the watcher comes back on) builds everything
        fresh."""
        timer_proc(TIMER_STOP, self._dirwatch_fire, 0)
        timer_proc(TIMER_STOP, self._dirwatch_pump_fire, 0)
        self._dirwatch_deferred = None
        self._dirwatch_gap = False
        if self._dirwatch is not None:
            self._dirwatch.stop_all()
            self._dirwatch = None

    def _dirwatch_suspend_poll(self):
        """App deactivation (on_app_deactivate): stop the watches the
        engine serves BY POLLING (a poll is a cost which runs
        whether or not anything changed, one directory listing per
        watched folder per interval in the engine's watcher thread) -
        a backgrounded app has nobody looking at the tree, whatever
        watcher mode armed them ('poll' watches, non-Windows
        watches, degraded fallback records). The watches served by
        ReadDirectoryChangesW stay armed: the kernel queues their
        events, the idle cost is a wakeup per REAL change. Events of
        the inactive gap are dropped by _dirwatch_event on purpose;
        the tree does not need them - the app-focus round which
        follows on_app_activate re-reads the visible levels from
        disk (the truth), and its head reconcile re-arms these very
        watches with a fresh silent snapshot (the gap's changes
        produce no events at all - which is why a suspend which
        stopped something sets the _dirwatch_gap flag, and the next
        focus round runs UNTHROTTLED). Never raises."""
        if self._dirwatch is None:
            return
        try:
            stopped = self._dirwatch.suspend_poll_watches()
        except Exception as ex:
            # intentional silence, one console line: the deactivation
            # path must never break on an engine hiccup - the worst
            # case is poll watches which keep running while the app
            # is inactive (the pre-suspend behavior)
            log_error('Project Manager: cannot suspend the polled '
                      'folder watches: {}'.format(ex))
            return
        if stopped:
            # an unwatched gap opened: the re-armed watches will take
            # their fresh snapshot AFTER the gap's changes, so no
            # event can ever report them - the next focus round's
            # content half is the only healer and must not be
            # throttled away (see _autorefresh_on_focus)
            self._dirwatch_gap = True

    def _dirwatch_event(self, path, filename, action, native):
        """One event of ONE watched folder, delivered by the core in
        the MAIN thread (safe to touch everything). The answer is the
        same every other trigger gives: queue the folder for a
        re-scan (watcher=True - the TTL is bypassed, the breaker is
        not). Guards, in order: the watch may be stale (the tree
        changed after the last reconcile - only folders with a LIVE
        watch react); DIRWEVENT_ERROR is handled FIRST, before every
        other guard - it is not a disk change but the engine DROPPING
        the watch (a native-only watch degraded - the 'native'
        mode's normal path for a folder which lost
        ReadDirectoryChangesW; impossible for the fallback and poll
        kinds), and it must run whatever the audience: a dead watch
        must not sit in the bookkeeping (reconcile skips the keys it
        believes armed). Then: a drag/filter/apply owns the tree - the event
        is DEFERRED, not dropped (see _dirwatch_pump_deferred); the
        app must be ACTIVE - a background app's events are dropped
        on purpose, the app-activate content round makes the tree
        correct again without them. A hidden PANEL does NOT drop the
        event, unlike the inactive app: the engine already did the
        disk read, the event carries a real change, and applying it
        to the hidden tree is CHEAPER than dropping it - a drop would
        be healed by a full visible-levels rescan when the panel is
        shown again (do_show runs the very same focus round), the
        apply already IS that refresh, folder by folder. A MODIFIED
        event - a pure content save - cannot move a row except
        under the mtime/size sorts (MOD_SORTS) and is dropped
        elsewhere (the watches are armed with a matching notify
        filter, this is the defense in depth).
        ADDED/REMOVED/RENAMED (and an atomic save's triple) all mean
        just 'rescan the level' - the diff apply sorts it out. A
        SINGLE-FILE watch (a file root, a favorite file) is the
        exception: its events are about the file's own existence and
        flip the node's red '!' icon instead - see the file branch
        below."""
        dw = self._dirwatch
        if dw is None or not dw.is_watching(path):
            return
        if action == _dw.DIRWEVENT_ERROR:
            # the engine already dropped the watch; the STOP also
            # releases the cudatext.py wrapper's callback pin, and
            # the next reconcile retries the folder fresh
            dw.forget(path)
            return
        if dw.is_file_watch(path):
            # a single-FILE watch (a file root, a favorite file): the
            # event is about the FILE ITSELF - there is no level to
            # rescan (the file's parent is not a tree node), the
            # answer is the cheap icon flip. An icon flip moves no
            # rows, so the mid-gesture deferral of the level events
            # does not apply here (the focus round's existence pass
            # heals whatever the inactive-app drop below skips).
            # REMOVED: the file is gone - the red '!' (a root node is
            # never auto-removed). ADDED, and the case-only RENAMED
            # of the poll face: the file is there - un-mark a
            # dead-marked node. MODIFIED: a content save, nothing a
            # file row shows - dropped (the mtime/size sorts reorder
            # folder LEVELS, this subject has none). A rename to a
            # DIFFERENT name arrives as REMOVED only: the engine's
            # filename filter no longer matches the new name, which
            # is exactly right - the watched file is gone, a file
            # under the new name is a different subject.
            if not self._ar_app_active:
                return
            if action == _dw.DIRWEVENT_REMOVED:
                self._file_nodes_mark(str(path), False)
            elif action in (_dw.DIRWEVENT_ADDED, _dw.DIRWEVENT_RENAMED):
                self._file_nodes_mark(str(path), True)
            return
        if self._autorefresh_state_blocked():
            # a drag/filter/apply owns the tree: rows must not move
            # under the gesture, but the change is REAL - defer it,
            # the pump at the gesture's end queues it (a plain drop
            # would rely on the interaction triggers healing it,
            # which the native skip took away for natively watched
            # folders)
            if self._dirwatch_deferred is None:
                self._dirwatch_deferred = set()
            self._dirwatch_deferred.add(str(path))
            return
        if not self._ar_app_active:
            return
        if action == _dw.DIRWEVENT_MODIFIED \
                and self.options.get('sort_order', 'ext') \
                not in _dw.MOD_SORTS:
            return
        self._autorefresh_queue(str(path), watcher=True)

    #------------- tree filter (the field above the tree)

    def _filter_text(self):
        """Current text of the tree filter field, '' on any error. The
        field is an 'editor_combo' (TATComboEdit): the text lives in
        the Editor object, not in the dialog 'val' prop (which does
        not serve editor-family controls)."""
        ed_f = self._filter_ed
        if ed_f is None:
            return ''
        try:
            return str(ed_f.get_text_all() or '')
        # intentional silence: documented '' contract - the dialog is
        # gone only while it is closing
        except Exception:
            return ''

    def _filter_set_text(self, text):
        """Programmatically replace the tree filter field's text (used
        to clear it); never raises."""
        ed_f = self._filter_ed
        if ed_f is None:
            return
        try:
            ed_f.set_text_all(str(text))
        # intentional silence: documented never-raises contract (used
        # while the dialog closes)
        except Exception:
            pass

    def panel_filter_on_change(self, id_dlg, id_ctl, data='', info=''):
        """The filter field above the tree changed. The (slow) filtered
        fill does NOT run per keystroke: a one-shot timer applies the
        text only after the typing pauses, then the scan runs in a
        BACKGROUND thread - a big tree never freezes CudaText anymore.
        Clearing the field is applied at once (it is cheap). While the
        field is not empty, the status line under it always shows what
        the search is doing."""
        if not self.tree:
            return
        text = self._filter_text()
        # the (x) button shows only with text / a running search
        self._filter_cancel_btn_update()
        if not text:
            timer_proc(TIMER_STOP, self._filter_timer_fire, 0)
            self._filter_pending = None
            self.apply_tree_filter('')
            return
        # the filter is active from the FIRST keystroke: the status
        # line shows "searching" right away (the debounce only delays
        # the scan start)
        self._filter_label_running(0)
        self._filter_pending = text
        # re-arm the debounce: stop the pending one-shot timer, then
        # start a fresh one, so it fires FILTER_APPLY_DELAY_MS after
        # the LAST keystroke, not after the first
        timer_proc(TIMER_STOP, self._filter_timer_fire, 0)
        timer_proc(TIMER_START_ONE, self._filter_timer_fire,
                   FILTER_APPLY_DELAY_MS)

    def _filter_timer_fire(self, tag=None):
        """The debounce delay passed: apply the live filter text."""
        self._filter_pending = None
        if not self.tree:
            return
        text = self._filter_text()
        if not text:
            return
        if text == self.tree_filter:
            # the field was edited back to the same text: nothing to
            # re-scan, just restore the "finished" line which the
            # keystroke had replaced with "searching"
            if text:
                self._filter_label_done(self._filter_rows_count,
                                        self._filter_rows_secs)
            return
        self.apply_tree_filter(text)

    def _filter_cancel_btn_update(self):
        """Show the red CANCEL tile ONLY while a background search is
        running - it is a cancel verb, so it exists exactly when
        something can be cancelled (a finished/cancelled search, a
        static filter text: nothing runs, the combo's own native 'x'
        clears the text). While visible the tile is ALWAYS red with
        a white glyph: the color IS the message ("a search is
        running, this stops it") - no passive state exists.
        When no search runs, the tile is hidden AND collapsed to
        zero width, so the filter field stretches over the full row
        (the field's right edge is anchored to the tile's LEFT edge;
        a hidden control keeps its bounds, so only hiding it would
        leave an empty gap at the right of the field). Called at
        panel build, on every filter-field change and whenever a
        scan starts, ends or is cancelled."""
        if not self.h_dlg:
            return
        w = self._filter_worker
        searching = (w is not None) and (not w.done)
        try:
            if searching:
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                         name='pnl_fcancel', prop={
                             'w': self._filter_cancel_w,
                             'vis': True,
                         })
            else:
                # no running search: hidden and collapsed, the field
                # takes the whole row (the combo's own 'x' clears)
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                         name='pnl_fcancel', prop={
                             'w': 0,
                             'vis': False,
                         })
        except Exception:
            log_error('Project Manager: cannot update '
                      'the filter cancel button')

    def _filter_history_add(self, text):
        """Put a keyword into the search-keyword history - the dropdown
        list of the 'combo' filter field (its 'items' prop), offered
        since the panel was built and refreshed here. Most recent
        first, duplicates only re-order (a repeated keyword moves to
        the top), capped at FILTER_HISTORY_MAX entries (the old ones
        drop off). The history lives in the plugin's store file (the
        Favorites window's filter keeps its OWN separate history in
        its own store); it is saved with the store's state and re-fed
        to the combo on the next panel build."""
        text = text.strip()
        if not text:
            return
        items = [k for k in self.options.get('filter_history', [])
                 if isinstance(k, str)]
        items = [k for k in items if k != text]
        items.insert(0, text)
        del items[FILTER_HISTORY_MAX:]
        self.options['filter_history'] = items
        # the store is the truth: write at once (atomic), so a crash
        # cannot lose the just-searched keyword. _save_state writes it
        # together with the other state keys on the normal paths
        try:
            store_update(filter_history=items)
        except Exception:
            log_error('Project Manager: cannot save '
                      'the filter history to the store')
        ed_f = self._filter_ed
        if ed_f is None:
            return
        try:
            ed_f.set_prop(PROP_COMBO_ITEMS, '\n'.join(items))
        # intentional silence: the dialog is closing (or the control
        # was not created) - the history itself is already updated
        except Exception:
            pass

    def _filter_history_commit(self, tag=None):
        """The debounce delay passed: the applied keyword is final -
        commit it into the history. Reads the CURRENT tree_filter
        (the keyword the search actually runs with), not the text
        the timer was armed for: the timer may coexist with further
        edits, the applied one wins."""
        self._filter_history_add(self.tree_filter)

    def _filter_history_schedule(self):
        """The tree filter was APPLIED (a search started): arm the
        DEBOUNCE timer of the history commit. Committing per keystroke
        would fill the history with every prefix of what the user
        typed; the keyword counts as settled only after the typing
        pauses FILTER_HISTORY_DELAY_MS. Re-arming on every apply
        resets the pause, and a CLEARED filter cancels the pending
        commit - clearing the box is not a search (see
        apply_tree_filter(''))."""
        timer_proc(TIMER_STOP, self._filter_history_commit, 0)
        timer_proc(TIMER_START_ONE, self._filter_history_commit,
                   FILTER_HISTORY_DELAY_MS)

    def apply_tree_filter(self, text):
        """Show only the matching nodes in the tree: starts the
        BACKGROUND scan and shows its INSTANT first view (only the
        root nodes whose own name matches - see _filter_start); while
        the scan runs, the progress timer grows the tree with the
        findings so far, and when it finishes the tree is refilled
        with the TOP level of the scan's lazy index (deeper levels
        load as the user expands them). Empty text cancels the scan
        and restores the normal tree, with the folds/selection
        captured before the filtering started."""
        text = (text or '').strip()
        if not self.tree:
            return
        if text == self.tree_filter:
            return

        if not self.tree_filter and text:
            # filtering starts: remember what to restore later
            folds = []
            self.enum_all_getfolds(folds)
            self._filter_saved_folds = folds
            self._filter_saved_sel = ''
            node = self.selected
            if node:
                prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, node)
                if prop:
                    self._filter_saved_sel = prop.get('data', '')

        self.tree_filter = text
        if text:
            # the applied keyword goes into the HISTORY (the combo's
            # dropdown) - after the DEBOUNCE pause (the commit reads
            # the tree_filter, the keyword the search really runs with;
            # a cleared filter below cancels the pending commit)
            self._filter_history_schedule()
            self._filter_start(text)
        else:
            # the box was CLEARED: not a search - any pending history
            # commit of the previous keyword is dropped (a keyword the
            # user immediately erased must not be remembered)
            timer_proc(TIMER_STOP, self._filter_history_commit, 0)
            self._filter_cancel_scan()
            self._filter_label_clear()
            # the (x) button hides with the scan stopped and (normally)
            # the field emptied - AFTER the cancel, so the update sees
            # the worker already gone (an update before the cancel
            # would still see it running and keep the button visible)
            self._filter_cancel_btn_update()
            # drop the lazy index of the finished scan and the fallback
            # cache: the next filtering builds fresh ones
            self._filter_index = None
            self._filter_live_done = None
            self._filter_fallback = None
            self._filter_expanded = None
            self._filter_rows_count = 0
            self._filter_rows_secs = None
            self.action_refresh()
            # restore the state from before the filtering
            if self._filter_saved_folds:
                self.enum_all_setfolds(list(self._filter_saved_folds))
            if self._filter_saved_sel:
                self._filter_select_by_path(self._filter_saved_sel)

    def panel_filter_cancel_click(self, id_dlg, id_ctl, data='', info=''):
        """The red cancel tile's click: CANCEL the running tree
        filter search - the ONLY verb of the tile (clearing the text
        is the combo's own native 'x' job, a second clear verb would
        only duplicate it; that is also why the tile is not even
        visible with no search running - see
        _filter_cancel_btn_update).
        Cancelling means: the tree is rebuilt from the findings SO
        FAR, so they stay visible and browsable (expanding their
        folders keeps refilling exactly those rows), the status line
        reports what was found, and the filter text stays - the user
        can keep browsing what is shown. The tile disappears the
        moment the search stops (this handler's own tail calls
        _filter_cancel_btn_update). Esc does exactly the same (the
        _esc_on_filter path)."""
        w = self._filter_worker
        if w is None or w.done:
            # no running search: nothing to cancel - the tile is not
            # even visible in this state; a stray event is a no-op
            return
        if not self.tree:
            return
        self._filter_cancel_scan()
        # promote the PARTIAL result to a finished-style lazy index,
        # cleaned of the optimistic rows (the folders in which no match
        # was found so far): the tree keeps showing the findings so far,
        # and expanding nodes after the cancel must refill exactly those
        # rows - not the single-level fallback, which knows nothing
        # about the deeper matches. The worker thread may still be
        # running (it dies on the cancel flag a moment later), so the
        # dict snapshot retries while it keeps adding buckets - a plain
        # .items() loop could raise "dictionary changed size during
        # iteration"
        while True:
            try:
                items = list((w.res or {}).items())
                break
            except RuntimeError:
                continue
        cleaned = {}
        for key, bucket in items:
            rows = [r for r in bucket if not r[2] or r[1] in w.live]
            if rows:
                cleaned[key] = rows
        self._filter_index = cleaned
        self._filter_live_done = w.live
        self._filter_rows_count = w.count
        self._filter_rows_secs = w.t_total
        self._filter_label_cancelled(w.count, w.t_total)
        # rebuild the visible tree from the snapshot: the findings stay
        self._filter_rebuild(cleaned, w.live)
        # the search ended (cancelled): the red tile must go and the
        # (x) button come back (it shows: the filter text stays)
        self._filter_cancel_btn_update()

    def clear_panel_filter(self):
        """Esc / the (x) button: clear the filter field and show the
        full tree again. Setting the edit's value programmatically does
        not fire its on_change event, so apply_tree_filter() must be
        called here. The field is also cleared while the typed text is
        still inside the debounce delay (not applied yet): the pending
        scan is dropped, the tree was never filtered, so there is
        nothing to restore - and the (x) button, which shows for ANY
        text, must always have an effect."""
        text = self._filter_text()
        # stop the debounce of a not-yet-applied filter text (harmless
        # when no timer is armed)
        timer_proc(TIMER_STOP, self._filter_timer_fire, 0)
        self._filter_pending = None
        if not self.tree_filter:
            # nothing applied: just empty the field (if it holds the
            # not-yet-applied text) and hide the (x) button
            if text:
                self._filter_set_text('')
                self._filter_cancel_btn_update()
            return
        self._filter_cancel_scan()
        self._filter_label_clear()
        self._filter_set_text('')
        self.apply_tree_filter('')

    #------------- background scan (the _FilterWorker thread)

    def _filter_scan_priorities(self, roots):
        """Tier map for the next filter scan: {folder path: tier}, lower
        number = scanned earlier (0 = first). Makes the search find what
        the user is most likely looking for FIRST, in this order:

        1. the folder of the file focused in the CURRENT EDITOR TAB
           (that is where the user works RIGHT NOW - the strongest
           signal there is);
        2. the folder of the tree SELECTION (a file or folder node -
           the last node the user picked in the panel);
        3. the folders the user has EXPANDED in the tree (they are
           looking at them - a match there is more interesting than one
           in a never-opened folder);
        4. everything else (collapsed / never expanded) last, keeping
           the tree's own order.

        Only the tier TARGET folders are keyed here. The worker's
        _pri_of() turns them into effective priorities: the target's
        whole SUBTREE is scanned with the target's tier (a big expanded
        folder is FINISHED before the next tier starts), and the path
        DOWN to a target (its ancestors) shares the target's tier too -
        so each tier is scanned as one uninterrupted region. Targets
        already marked by a better tier keep it (a folder can be both
        selected and expanded - the strongest context wins).

        Returns None when no editor file is open, nothing is selected
        and nothing is expanded (the plain old scan order is fine
        then)."""

        pri = {}
        next_tier = 0

        def mark(path):
            """Give `path` the next tier number when it has none yet
            (a path already marked by a better tier keeps it)."""
            nonlocal next_tier
            if path and path not in pri:
                pri[path] = next_tier
                next_tier += 1

        def folder_of_focus(path):
            """'path' is a file or folder the user focuses on; return the
            folder to prioritize for it: the file's folder, or the folder
            itself."""
            if path and not os.path.isdir(path):
                path = os.path.dirname(path)
            return path

        # tier 1: the file in the current editor tab
        try:
            focus = folder_of_focus(ed.get_prop(PROP_FN, '*') or '')
        # intentional silence: no editor / no file name
        except Exception:
            focus = ''
        mark(focus)

        # tier 2: the tree selection. While a filter is ACTIVE the tree
        # on screen is the FILTERED one: its selection is the node the
        # user clicked in the result list (the strongest live signal)
        # or an arbitrary restored row - and the REAL pre-filter
        # selection lives in _filter_saved_sel. Cumulative: the live
        # selection is marked first, then the saved one (a different
        # node is still a signal of interest; the same node keeps its
        # better tier through mark()).
        sel = self.selected
        focus = ''
        if sel:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, sel)
            if prop:
                focus = folder_of_focus(str(prop.get('data', '') or ''))
        if focus:
            mark(focus)
        if self.tree_filter and self._filter_saved_sel:
            mark(folder_of_focus(self._filter_saved_sel))

        # tier 3: the expanded folders, in the tree's top-down order (the
        # user's attention runs top-down); a folder already marked by a
        # higher tier keeps its better number. While a filter is ACTIVE
        # the on-screen folds are only those of the FILTERED tree - the
        # folders the user had open before typing are gone from the
        # screen until a match appears in them, but their 'user is
        # interested' signal is not: merge the saved pre-filter folds
        # in (the live ones win: they are the user's CURRENT view).
        expanded = self._filter_capture_expanded()
        if self.tree_filter and self._filter_saved_folds:
            expanded = set(expanded) | set(self._filter_saved_folds)
        for path in sorted(expanded, key=lambda p: (p.count(os.sep), p)):
            mark(path)

        return pri or None

    def _filter_start(self, text):
        """(Re)start the background scan for the given filter text: a
        fresh _FilterWorker thread (the previous one is cancelled
        co-operatively) + the repeating progress timer which polls it.
        The root nodes and the scan-ruling options are snapshotted
        HERE, on the UI thread - the worker never touches the plugin
        state (the CudaText API is not thread-safe).

        The tree also gets the INSTANT first view of the filter right
        here, before any scanning: only the root nodes whose own name
        matches stay visible, everything else hides at once - a node
        can only come back when the scan finds a match inside it (the
        progress timer's live rebuilds show those findings as they
        come). The previous search's lazy index and fallback cache are
        dropped as well: their rows belong to the OLD filter text and
        must never leak into a rebuild or an expand of the new search."""
        if not self.tree or not text:
            return
        self._filter_cancel_worker()
        global sort_order
        sort_order = self.options.get('sort_order', 'ext')

        roots = []
        nodes = map(Path, self.project.get("nodes", []))
        if sort_order != '':
            nodes = sorted(nodes, key=Command.node_ordering_direntry)
        # one '.gitignore' ask for the whole roots walk (see the fill
        # side and _gitignore_snapshot)
        gi_snap = self._gitignore_snapshot()
        for path in nodes:
            spath = str(path)
            sname = path.name
            is_dir = path.is_dir()
            if is_win_root(spath) or (not sname):
                sname = spath
            elif self.options.get("no_hidden", True) and is_hidden(spath):
                continue
            elif self.is_filename_ignored(spath, is_dir, gi_snap):
                continue
            elif self.is_opened_project_file(spath):
                continue
            roots.append((spath, sname, bool(is_dir)))

        # scan priorities: the folder of the editor file first, then the
        # tree selection's, then the expanded folders, then everything
        # else (see _filter_scan_priorities). Computed HERE on the UI
        # thread: it reads the editor and the tree, neither of which
        # the worker may touch.
        pri = self._filter_scan_priorities(roots)

        w = _FilterWorker(text, roots, pri)
        w.opts = {
            'no_hidden': bool(self.options.get('no_hidden', True)),
            'no_files': str(self.options.get('no_files', '') or ''),
            'no_dirs': str(self.options.get('no_dirs', '') or ''),
            # the '.gitignore' masks of the roots, frozen for the whole
            # search (taken here on the UI thread: the worker never
            # touches the plugin state)
            'gitignore': self._gitignore_snapshot(),
            'sort_order': sort_order,
            'proj_file': str(self.project_file_path or ''),
        }
        # remember the snapshot for the lazy single-level fallback
        # refill too (folders the scan index does not know)
        self._filter_opts = dict(w.opts)
        self._filter_worker = w
        # drop the previous search's lazy index and fallback cache (its
        # rows are for the OLD filter text - a rebuild or an expand of
        # the new search must never show them) and reset the live-rebuild
        # bookkeeping
        self._filter_index = None
        self._filter_live_done = None
        self._filter_fallback = {}
        self._filter_expanded = set()
        self._filter_rows_count = 0
        self._filter_rows_secs = None
        self._filter_live_version = -1
        # the instant view: the root nodes whose own name matches
        inst_rows = [(sname, spath, is_dir)
                     for spath, sname, is_dir in roots
                     if text.lower() in sname.lower()]
        try:
            w.start()
        except Exception:
            # cannot start a thread (very exotic): fall back to the
            # name-only view rather than break the panel (expands then
            # use the single-level fallback filter)
            log_error('Project Manager: cannot start the filter thread')
            self._filter_worker = None
            self._filter_index = {}
            self._fill_tree_filtered_top(inst_rows)
            self._filter_label_done(0)
            # no search is running: restore the button (a previous
            # worker was cancelled above - its red tile must not stay)
            self._filter_cancel_btn_update()
            return
        self._fill_tree_filtered_top(inst_rows)
        self._filter_label_running(0)
        self._filter_timer_start()
        # a search is running now: the (x) button must show even before
        # the next keystroke reports the text
        self._filter_cancel_btn_update()

    def _filter_cancel_worker(self):
        """Cancel the running background scan (if any): it notices the
        flag around every directory and dies quietly; its result is
        dropped by _filter_progress_tick."""
        w = self._filter_worker
        self._filter_worker = None
        if w is not None:
            w.cancel = True

    def _filter_cancel_scan(self):
        """Full stop of the filter machinery: worker + progress timer
        (there is no chunked fill anymore - the tree is filled lazily
        from the index). The status line is NOT touched here (the
        callers decide what it shows next)."""
        self._filter_cancel_worker()
        self._filter_timer_stop()

    def _filter_timer_start(self):
        if not self._filter_progress_on:
            timer_proc(TIMER_START, self._filter_progress_tick,
                       FILTER_PROGRESS_MS)
            self._filter_progress_on = True

    def _filter_timer_stop(self):
        if self._filter_progress_on:
            timer_proc(TIMER_STOP, self._filter_progress_tick, 0)
            self._filter_progress_on = False

    def _filter_progress_tick(self, tag=''):
        """Repeating UI timer which polls the running filter worker.
        While it runs, the status line shows the live match count AND
        the visible tree is REBUILT from the worker's partial index
        whenever it changed (see _filter_rebuild): the findings so far
        are always shown, at the top level and inside every folder the
        user expanded - rows only ever appear, nothing else moves.
        When the scan finishes (and its text is still the current
        filter), its cleaned index becomes the search result, the tree
        is rebuilt from it once more (deeper levels still load lazily
        on expand - see _filter_refill_children), and the line reports
        the final count. Then the timer stops: nothing is left to do.
        The result of a cancelled/stale worker is dropped."""
        w = self._filter_worker
        if w is None:
            self._filter_timer_stop()
            return
        if not w.done:
            # issue #6730: round the elapsed time to WHOLE seconds.
            # The tick fires every 150 ms, and a float 'x.yz s' text
            # changed the label caption on EVERY tick - each caption
            # set relayouts the AutoSized label and repaints the
            # surroundings (the WM_PAINT storm). With whole seconds
            # the caption only changes when the match count or the
            # second counter moved.
            # self._filter_label_running(w.count, int(time.monotonic() - w.t0))
            # we don t want to print timing here , we want to reduce GIL switch, we need max search speed 
            self._filter_label_running(w.count)
            if w.version != self._filter_live_version:
                self._filter_live_version = w.version
                # rebuild only when the VISIBLE content would change
                # (see _filter_visible_changed): a tick whose findings
                # all sit inside collapsed folders changes nothing on
                # the screen, and a clear+refill anyway would repaint
                # the whole tree - the flashing of the live growth
                if self._filter_visible_changed(w.res, w.live):
                    self._filter_rebuild(w.res, w.live)
            return

        # finished
        self._filter_worker = None
        # the search ended: the (x) button now depends on the text alone
        self._filter_cancel_btn_update()
        if not self.tree or not self.tree_filter:
            self._filter_timer_stop()
            return
        if w.text == self.tree_filter and w.tree is not None:
            self._filter_rows_count = w.count
            self._filter_rows_secs = w.t_total
            self._filter_label_done(w.count, w.t_total)
            # the user asked for the spent search time on the MAIN
            # statusbar too, not only in the panel's status line
            msg_status(_('Filter: {} match(es) found in {} s').format(
                w.count, _secs_str(w.t_total)))
            self._filter_index = w.tree
            self._filter_live_done = w.live
            self._filter_live_version = w.version
            # the cleaned final index can differ from the partial one -
            # but only in rows which were never VISIBLE (optimistic
            # rows of collapsed folders): refill only when something
            # on the screen really changes, the live gate again
            if self._filter_visible_changed(w.tree, w.live):
                self._filter_rebuild(w.tree, w.live)
        # else: stale (the filter text changed / the scan was
        # cancelled) - the newer worker reports itself
        self._filter_timer_stop()

    def _filter_scan_index(self):
        """The lazy index the filtered rows must be read from RIGHT
        NOW: the running worker's partial index, or the snapshot of the
        finished/cancelled scan."""
        w = self._filter_worker
        if w is not None and not w.done:
            return w.res
        return self._filter_index

    def _filter_scan_live(self):
        """The live set belonging to _filter_scan_index()."""
        w = self._filter_worker
        if w is not None and not w.done:
            return w.live
        return self._filter_live_done or set()

    def _filter_rows_for(self, key, index, live):
        """Rows to show under the folder `key`, read from the given
        index: its bucket (files always - a file row only enters a
        bucket when its name matched - and folders only when live: a
        match was found inside, or the folder's own name matches). A
        folder the index does not know yet (the scan has not reached
        it) shows the cached single-level fallback instead (see
        _filter_fallback_rows); the TOP level ('' key) is always read
        from the index alone - its bucket exists from the very first
        worker step."""
        bucket = (index or {}).get(key)
        if bucket is None:
            if key:
                return self._filter_fallback_rows(key)
            return []
        return [r for r in bucket if not r[2] or r[1] in live]

    def _filter_fallback_rows(self, path):
        """Cached single-level fallback for a folder no scan index
        knows: the names matching the filter in ONE listing of that
        folder - one scandir, the same cost as the normal unfiltered
        expand, never a recursive walk. Folders whose name matches show
        in it too (they ARE matches), with their +/- expander; what is
        inside them is found by the scan (or by expanding them - the
        same fallback again, one level deeper). Cached per search: the
        repeating live rebuilds must not re-read the disk, and the
        cache is dropped when the filter text changes or is cleared."""
        if self._filter_fallback is None:
            self._filter_fallback = {}
        cached = self._filter_fallback.get(path)
        if cached is not None:
            return cached
        flt = (self.tree_filter or '').lower()
        opts = self._filter_opts or self.options
        # plain options carry neither 'proj_file' nor 'gitignore':
        # inject both (into a copy, never the live options dict) so the
        # opened project file stays hidden in the fallback scan too,
        # and the fallback applies the same '.gitignore' rules the
        # scan snapshot used
        if 'proj_file' not in opts or 'gitignore' not in opts:
            opts = dict(opts)
            opts.setdefault('proj_file', str(self.project_file_path or ''))
            opts.setdefault('gitignore', self._gitignore_snapshot())
        rows = []
        for e in scan_dir_entries(path, opts) or []:
            try:
                if flt in e.name.lower():
                    rows.append((e.name, e.path, e.is_dir()))
            # intentional silence: the entry vanished - skip it
            except OSError:
                pass
        self._filter_fallback[path] = rows
        return rows

    def _filter_capture_expanded(self):
        """Folder paths whose nodes are unfolded RIGHT NOW, plus the
        folders the user unfolded earlier in this search whose level is
        (still) empty: such a level shows no expander, so its state can
        only be remembered in _filter_expanded - without that, rows
        which appear later would stay hidden behind a collapsed node.
        Folders the user folded again are NOT captured (they must stay
        folded); expanded folders hidden below a folded parent need no
        capture either - their level is refilled when the user expands
        the parent again."""
        res = set()
        if not self.tree:
            return res
        ever = self._filter_expanded or set()

        def walk(node):
            for it in tree_proc(self.tree, TREE_ITEM_ENUM_EX, node) or []:
                d = it.get('data', '')
                if not d:
                    continue    # empty placeholder / project node
                if it.get('sub_items'):
                    prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS,
                                     it['id'])
                    if prop and not prop.get('folded', True):
                        res.add(d)
                        walk(it['id'])
                elif d in ever:
                    # leaf node of a folder the user unfolded when the
                    # level was still empty: keep it expanded
                    res.add(d)

        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0) or []
        if items:
            walk(items[0]['id'])
        return res

    def _selected_context(self):
        """The selection's identity for the restore after a rebuild:
        (path, parent_path, in_favorites). The PATH alone does not
        identify a node - the same path can sit in the tree TWICE (a
        tracked root node next to the same folder as a child inside
        another node, or a Favorites-section copy); restoring by
        path alone then picks an arbitrary match, and the user sees
        the OTHER one selected. The PARENT's path (level-2 context)
        plus the favorites flag disambiguates every practical case:
        a root node's parent is the path-less project node, a nested
        child's parent is a real path, a favorites copy is flagged.
        Returns ('', '', False) when nothing usable is selected."""
        if not self.tree:
            return ('', '', False)
        sel = self.selected
        if not sel:
            return ('', '', False)
        prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, sel)
        if not prop:
            return ('', '', False)
        path = str(prop.get('data', '') or '')
        parent = prop.get('parent')
        parent_path = ''
        if parent:
            pp = tree_proc(self.tree, TREE_ITEM_GET_PROPS, parent)
            if pp:
                parent_path = str(pp.get('data', '') or '')
        return (path, parent_path, self._in_favorites_section(sel))

    def _selected_path(self):
        """Path of the CURRENT selection (file or folder node), '' when
        nothing usable is selected (no panel, no selection, or the
        path-less project/Favorites-section node)."""
        ctx = self._selected_context()
        return ctx[0]

    def _select_node(self, path, parent_path='', in_fav=False):
        """Select (and show) THE ONE node the user had selected before
        a rebuild - matched by the full CONTEXT, not the bare path:
        the same path can sit in the tree TWICE (a tracked root node
        next to the same folder nested inside another node, or a
        Favorites-section copy of a project node). A bare-path match
        picks an arbitrary one of them - the user then sees the OTHER
        node selected. The PARENT's path and the favorites flag pick
        the EXACT node: a root node's parent is the path-less project
        node (''), a nested child's parent is the real parent path, a
        favorites copy has in_fav=True. Files and folders both. Returns
        True when a node was selected.

        Exactly ONE select is made (and it starts from a fully
        cleared selection: the tree is multi-select and
        TREE_ITEM_SELECT only ADDS a node - id_item=0 resolves to a
        nil TTreeNode in the engine, its Tree.Selected:=nil branch
        deselects everything)."""
        if not path or not self.tree:
            return False
        found = []
        best = None

        def cb(fn, node):
            nonlocal best
            if fn != path:
                return True
            found.append(node)
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, node)
            par = prop.get('parent') if prop else None
            par_path = ''
            if par:
                pp = tree_proc(self.tree, TREE_ITEM_GET_PROPS, par)
                if pp:
                    par_path = str(pp.get('data', '') or '')
            fav = self._in_favorites_section(node)
            # rank: the parent matches AND the favorites flag matches
            # -> 2; one of them -> 1; a bare path-only match -> 0. The
            # highest rank wins; the walk keeps going so the best
            # candidate is seen even when an exact one comes later
            rank = 0
            if par_path == parent_path:
                rank += 1
            if fav == in_fav:
                rank += 1
            if rank == 2:
                best = node
            return True

        self.enum_all(cb)
        if best is None:
            # no context-exact match: the favorites preference of
            # issue #6681 still wins among bare matches - the real
            # project node over the section's copy
            for h in found:
                if not self._in_favorites_section(h):
                    best = h
                    break
            if best is None and found:
                best = found[0]
        if best is None:
            return False
        # clear the whole selection FIRST (see the docstring above)
        tree_proc(self.tree, TREE_ITEM_SELECT, 0)
        tree_proc(self.tree, TREE_ITEM_SELECT, best)
        tree_proc(self.tree, TREE_ITEM_SHOW, best)
        return True

    def _select_by_path(self, path):
        """Select (and show) the node whose data is `path` - a FILE or
        a FOLDER node (enum_all_sel can only re-select file nodes: its
        walk treats every sub-item node as a folder to recurse into).
        Path-only matching (no parent context): for the flows which
        genuinely do not care WHICH of the same-path nodes it lands
        on. Returns True when a node was selected."""
        return self._select_node(path)

    def _filter_select_by_path(self, path):
        """Select (and show) the tree node whose data is `path` - file OR
        folder node (the shared enum_all_sel can only select file nodes:
        its walk treats every node with sub-items as a folder to recurse
        into). Used to carry the selection over the filtered-tree
        rebuilds and back to the normal tree when the filter is
        cleared. Delegates to _select_node: exactly ONE selected node,
        with the selection cleared first (the tree is multi-select, a
        bare TREE_ITEM_SELECT only ADDS - the restore used to leave the
        old row selected NEXT TO the new one)."""
        self._select_node(path)

    def _filter_visible_changed(self, index, live):
        """True when a _filter_rebuild(index, live) would change what
        the tree SHOWS - the gate which keeps the live update calm.
        The progress tick used to clear and refill the tree on EVERY
        tick (one whole-tree repaint per tick: the flashing), while
        most ticks change nothing visible: their findings sit inside
        COLLAPSED folders, which the lazy tree does not show at all.
        Only a tick which would really add or remove a visible row
        rebuilds, so a repaint happens only when the user can see
        something change - rows appear live exactly as before, minus
        the flashing (and minus the per-tick scroll/selection churn,
        which the refill re-applied each time). The walk is cheap: it
        visits only the levels which are filled in the tree right now
        - the top level and the levels under unfolded folders - the
        exact levels a rebuild would refill."""
        if not self.tree or not self.tree_filter:
            return False
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if not items:
            return True      # no project node: a rebuild is needed
        return self._filter_level_changed(items[0]['id'], '', index,
                                          live)

    def _filter_level_changed(self, node, key, index, live):
        """One level of the _filter_visible_changed walk: compare the
        real rows under `node` (the children with a path in 'data', in
        tree order) with the rows the index holds for `key` - the
        exact list a refill would place here (see _filter_rows_for).
        Any count, path or order difference means 'changed'. An
        UNFOLDED folder row has its level filled, so the walk recurses
        into it; a folded one is skipped whatever its hidden children
        hold: they are invisible, and expanding the folder later
        refills them from the current index anyway (tree_on_unfold ->
        _filter_refill_children)."""
        rows = self._filter_rows_for(key, index, live)
        kids = [it for it in (tree_proc(self.tree, TREE_ITEM_ENUM_EX,
                                        node) or [])
                if it.get('data')]
        if len(kids) != len(rows):
            return True
        for it, row in zip(kids, rows):
            if it.get('data') != row[1]:
                return True
            if row[2]:
                prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS,
                                 it['id'])
                if prop and not prop.get('folded', True):
                    if self._filter_level_changed(it['id'], row[1],
                                                  index, live):
                        return True
        return False

    def _filter_rebuild(self, index, live):
        """Rebuild the visible part of the filtered tree from a lazy
        index - the worker's PARTIAL index while the scan runs (called
        from _filter_progress_tick), its cleaned result when it finished
        or was cancelled. The user's unfolded folders (see
        _filter_capture_expanded) and the selection are carried over,
        so a rebuild is visually calm: rows only ever appear, the folds
        and the selected node stay where they were.

        The tree stays LAZY: every folder which is not unfolded gets a
        'empty placeholder' child, and its real rows are added on the expand
        (tree_on_unfold -> _filter_refill_children) - so even a match
        list of many thousands of rows (a single common letter can
        match that many files) never floods the tree at once, and
        expanding a folder while the filter is active costs exactly as
        little as expanding it with no filter at all."""
        if not self.tree or not self.tree_filter:
            return
        expanded = self._filter_capture_expanded()
        sel_path = ''
        sel = self.selected
        if sel:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, sel)
            if prop:
                sel_path = str(prop.get('data', '') or '')
        # block tree_on_unfold: the rebuild's own programmatic unfolds
        # must not delete/refill the levels it is filling right now
        self._filter_rebuilding = True
        tree_proc(self.tree, TREE_LOCK)
        try:
            tree_proc(self.tree, TREE_ITEM_DELETE, 0)
            parent = tree_proc(
                self.tree,
                TREE_ITEM_ADD,
                0,
                -1,
                self.get_project_name(),
                self.ICON_PROJ,
            )
            self._filter_fill_level(parent, '', index, live, expanded)
            tree_proc(self.tree, TREE_ITEM_UNFOLD, parent)
        finally:
            tree_proc(self.tree, TREE_UNLOCK)
            self._filter_rebuilding = False
        # keep the selection where it was; select the project node when
        # the old selection does not exist anymore
        if sel_path:
            self._filter_select_by_path(sel_path)
        if not self.selected:
            items_root = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
            if items_root:
                tree_proc(self.tree, TREE_ITEM_SELECT, items_root[0]['id'])

    def _filter_fill_level(self, node, key, index, live, expanded):
        """Add the rows of ONE level of the filtered tree (the children
        of `node`, addressed by the index bucket key `key`): files
        always, folders only when live (see _filter_rows_for). A folder
        the user unfolded (its path is in `expanded`) gets its level
        filled recursively and STAYS unfolded - the on_unfold event of
        that programmatic unfold is blocked by _filter_rebuilding, so
        it cannot re-refill the level; every other folder gets a
        'empty placeholder' child, so expanding it later fires tree_on_unfold,
        which lazily refills the real (filtered) children."""
        for sname, spath, is_dir in self._filter_rows_for(key, index,
                                                          live):
            child = self._add_tree_node(node, sname, spath, is_dir)
            if not is_dir:
                continue
            if spath in expanded:
                self._filter_fill_level(child, spath, index, live,
                                        expanded)
                tree_proc(self.tree, TREE_ITEM_UNFOLD, child)
            else:
                # empty-caption placeholder: only the fold arrow
                tree_proc(self.tree, TREE_ITEM_ADD, child, -1,
                          '', -1)

    def _filter_label_running(self, count, seconds=None):
        cap = _('Filter: searching... {} match(es) so far').format(count)
        if seconds is not None:
            # the elapsed time ticks along with the live match count
            cap += _(', {} s').format(_secs_str(seconds))
        self._filter_label(cap)

    def _filter_label_done(self, count, seconds=None):
        cap = _('Filter: finished, {} match(es) found').format(count)
        if seconds is not None:
            cap += _(' in {} s').format(_secs_str(seconds))
        self._filter_label(cap)

    def _filter_label_cancelled(self, count, seconds=None):
        cap = _('Filter: cancelled, {} match(es) so far').format(count)
        if seconds is not None:
            cap += _(', {} s').format(_secs_str(seconds))
        self._filter_label(cap)

    def _filter_label_clear(self):
        self._filter_label('')

    def _filter_label(self, cap):
        """Set the caption of the status line under the filter field.
        Empty caption = no filtering: the line is not merely emptied -
        it is HIDDEN and collapsed to zero height, so the tree below
        moves up against the filter field and no empty bar stays under
        it (the old behavior: the bar appears only while a search is
        active). A non-empty caption restores the recorded height
        (_filter_stat_h) and shows the line again.

        Issue #6730: skip the dlg_proc call when the caption did not
        change. Setting the caption - even to the SAME text - costs an
        LCL TextChanged/Invalidate round-trip, and the label is
        AutoSized, so every change triggers DoAllAutoSize on the whole
        dialog: an anchor relayout which calls Resize on EVERY child
        (even unchanged ones), which used to invalidate the toolbars,
        tabs and statusbar around the panel (the WM_PAINT storm)."""
        if not self.h_dlg:
            return
        if cap == self._filter_label_last_cap:
            return
        self._filter_label_last_cap = cap
        try:
            if cap:
                # restore the height FIRST, then show+caption: the
                # anchor relayout of the showing control sizes right
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='lbl_fstat',
                         prop={'h': self._filter_stat_h, 'vis': True,
                               'cap': cap})
            else:
                # hide AND collapse to zero height: a merely-hidden
                # control keeps its bounds, and the tree is ANCHORED to
                # the label's bottom edge - the empty 17 px row would
                # stay between the filter and the tree (that is the
                # 'always visible bar' this replaces). The anchors'
                # sp_t/sp_b paddings remain - the small gaps the panel
                # always had - but no dead row
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='lbl_fstat',
                         prop={'cap': '', 'vis': False, 'h': 0})
        except Exception:
            # the caption state is unknown after a failure: allow the
            # next call to retry the dlg_proc set
            self._filter_label_last_cap = None
            log_error('Project Manager: cannot update '
                      'the filter status label')

    def _node_icon(self, spath, sname, is_dir):
        """Icon index of one tree node (shared by the normal and the
        filtered tree fill). Cached by (name, is_dir, locked): the
        lexer detection per file name is not free, and the filtered
        fill asks for thousands of icons."""
        locked = is_locked(spath)
        key = (sname, is_dir, locked)
        res = _icon_cache.get(key)
        if res is not None:
            return res

        if locked:
            res = self.ICON_BAD
        elif is_dir:
            res = self.ICON_DIR
        elif is_simple_listed(sname, MASKS_IMAGES):
            res = self.ICON_IMG
        elif is_simple_listed(sname, MASKS_ZIP):
            res = self.ICON_ZIP
        elif is_simple_listed(sname, MASKS_BINARY):
            res = self.ICON_BIN
        elif is_simple_listed(sname, MASKS_AUDIO):
            res = self.ICON_AUDIO
        elif is_simple_listed(sname, MASKS_VIDEO):
            res = self.ICON_VIDEO
        else:
            lexname = lexer_proc(LEXER_DETECT, sname)
            if lexname:
                res = self.icon_get(lexname)
            elif is_simple_listed(sname, MASKS_TEXT):
                res = self.ICON_TEXT
            else:
                res = self.ICON_ALL
        _icon_cache[key] = res
        return res

    def _add_tree_node(self, parent, sname, spath, is_dir, index=-1):
        """Add one tree node with the standard icon; returns its
        handle. index=-1 appends the node, otherwise it is inserted at
        that 0-based position among the parent's children (the live
        filter sync uses it to drop new findings into their place)."""
        return tree_proc(
            self.tree,
            TREE_ITEM_ADD,
            parent,
            index,
            sname,
            self._node_icon(spath, sname, is_dir),
            data=spath
            )

    def _add_favorites_section(self, parent):
        """The 'Favorites' section at the very top of the project tree:
        the file/folder favorites attached to the CURRENT project (the
        same links the Favorites window manages), right below the
        project name and before every project node - they are the
        project's picked shortcuts, so they come first. Not shown
        without a saved project file (the folder-only state has no
        project identity) and not shown when nothing is attached (an
        empty section would be pure noise). The section node itself is
        not a path: its icon (ICON_FAV) makes every click/menu handler
        treat it as its own kind (NODE_FAV) - the CHILDREN are normal
        nodes, so opening files and expanding folders work unchanged."""
        proj = str(self.project_file_path) if self.project_file_path else ''
        if not proj or proj == '.':
            return
        attached = _favorites.attached_of_project(proj)
        if not attached:
            return
        # data='': like the project root node, a non-path node every
        # path-based handler skips (its icon is the behavior key)
        section = tree_proc(self.tree, TREE_ITEM_ADD, parent, -1,
                            _('Favorites'), self.ICON_FAV, data='')
        for cat, name, path in attached:
            # the opened project's own .cuda-proj file is never shown
            # in the tree (the 'Project file' menu manages it) - an
            # attached favorite pointing at it stays hidden too
            if self.is_opened_project_file(path):
                continue
            is_dir = os.path.isdir(path)
            # a FILE favorite shows its owning folder in parentheses at
            # the end: several favorites may carry the same file name
            # from different folders, and the bare name does not tell
            # them apart (the same style as nice_filename - the home
            # dir collapsed to '~')
            if not is_dir:
                dirname = os.path.dirname(str(path))
                if dirname:
                    name += ' (' + collapse_filename(dirname) + ')'
            index = self._add_tree_node(section, name, path, is_dir)
            if is_dir:
                # the empty-caption child gives the fold arrow; the
                # real children are scanned on unfold, exactly like
                # the tree's own folder nodes
                tree_proc(self.tree, TREE_ITEM_ADD, index, -1, '', -1)

    def _favorites_section_handle(self):
        """Handle of the tree's 'Favorites' section node (the level-1
        child of the root with the star icon), or None - the section
        is absent without a saved project file or without attached
        favorites."""
        if not self.tree:
            return None
        root_items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0) or []
        if not root_items:
            return None
        for it in tree_proc(self.tree, TREE_ITEM_ENUM_EX,
                            root_items[0]['id']) or []:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, it['id'])
            if prop and prop.get('icon', -1) == self.ICON_FAV:
                return it['id']
        return None

    def _in_favorites_section(self, h):
        """True when the tree item h sits INSIDE the tree's Favorites
        section (its level-1 ancestor is the section node). The
        section header itself (level 1) is NOT 'inside' it."""
        if h is None or not self.tree:
            return False
        while True:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, h)
            if not prop:
                return False
            if prop['level'] <= 0:
                return False
            if prop['level'] == 1:
                return prop.get('icon', -1) == self.ICON_FAV
            h = prop['parent']

    def _split_selection_favorites(self):
        """Split the selection into (paths_inside_the_favorites_section,
        paths_outside_it): the delete commands remove the section's
        children from FAVORITES only (the section is a favorites view,
        the disk files are not touched from there) and hand the rest
        to the normal trash flow. The section node itself and the
        project root (both path-less) fall out of both lists."""
        inside, outside = [], []
        for h in self.selected_handles():
            s = str(self.get_location_by_index(h))
            if not s or s.startswith('.'):
                continue
            (inside if self._in_favorites_section(h)
             else outside).append(s)
        return inside, outside

    def _remove_section_favorites(self, inside):
        """Shared by action_delete_file/action_delete_directory for the
        selection's Favorites-section children: ONE confirmation for
        the whole batch (the tree's other delete flows ask too - a
        silent removal is too easy to hit with Del by accident), then
        the favorites go, the disk files stay. Returns True when the
        removal happened (or there was nothing to remove), False when
        the user cancelled."""
        if not inside:
            return True
        MAX_ITEMS = 8
        lines = [os.path.basename(p) for p in inside[:MAX_ITEMS]]
        if len(inside) > MAX_ITEMS:
            lines.append('... ' + str(len(inside) - MAX_ITEMS)
                         + _(' more'))
        res = msg_box_ex(
            _("Remove from favorites"),
            _("Are you sure you want to remove %d entries from favorites?\n\n%s\n\nThey are only removed from favorites,\nthe files/folders stay on the disk.")
            % (len(inside), '\n'.join(lines)),
            [_("Remove"), _("Cancel")],
            MB_ICONQUESTION)
        if res != 0:
            return False
        n = _favorites.remove_paths(inside)
        if n:
            msg_status(_('Removed from favorites: ') + str(n))
        return True

    def _fill_tree_filtered_top(self, rows=None):
        """Rebuild the tree showing its TOP level only: the direct
        children of the project root taken from `rows` - the explicit
        rows of the INSTANT name-only view a scan starts with (only the
        root nodes whose own name matches: everything else hides until
        the scan finds a match inside it). Each folder gets an empty placeholder
        child so it can be expanded. Deeper levels are added LAZILY
        when their folder is expanded, and the whole visible tree is
        refreshed with the findings so far by _filter_rebuild while the
        scan runs. The project root is selected."""
        if not self.tree:
            return
        if rows is None:
            rows = (self._filter_index or {}).get('') or []
        tree_proc(self.tree, TREE_LOCK)
        try:
            tree_proc(self.tree, TREE_ITEM_DELETE, 0)
            parent = tree_proc(
                self.tree,
                TREE_ITEM_ADD,
                0,
                -1,
                self.get_project_name(),
                self.ICON_PROJ,
            )
            for sname, spath, is_dir in rows:
                node = self._add_tree_node(parent, sname, spath, is_dir)
                if is_dir:
                    # empty-caption child: gives the folder its +/-
                    # expander; expanding it fires tree_on_unfold, which
                    # refills the real (filtered) children lazily
                    tree_proc(self.tree, TREE_ITEM_ADD, node, -1,
                              '', -1)
            tree_proc(self.tree, TREE_ITEM_UNFOLD, parent)
            items_root = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
            if items_root:
                tree_proc(self.tree, TREE_ITEM_SELECT, items_root[0]['id'])
        finally:
            tree_proc(self.tree, TREE_UNLOCK)

    def _filter_refill_children(self, node, path):
        """Refill the children of ONE folder of the filtered tree,
        LAZILY and CHEAPLY - this is what runs when the user expands a
        node while the filter is active (see _filter_rows_for):
        the rows the current scan state knows - the running worker's
        PARTIAL index (files always, folders only when a match was
        already found inside them), or the finished/cancelled snapshot
        (pure memory reads, no disk access at all) - and, for a folder
        no index knows yet, the cached SINGLE-LEVEL name filter over
        one directory listing (one scandir, the same cost as the normal
        unfiltered expand). The level keeps growing while the scan
        continues: every progress tick rebuilds it with the findings
        so far (see _filter_rebuild).

        It NEVER walks a folder recursively on the UI thread (the old
        implementation re-scanned whole subtrees here: expanding a
        drive-sized folder while a search was running hung CudaText
        and ate RAM). Every folder child gets an empty placeholder node, so the
        deeper levels keep loading the same lazy way."""
        if not self.tree or not self.tree_filter:
            return
        children = self._filter_rows_for(path,
                                         self._filter_scan_index(),
                                         self._filter_scan_live())
        tree_proc(self.tree, TREE_LOCK)
        try:
            for sname, spath, is_dir in children:
                child = self._add_tree_node(node, sname, spath, is_dir)
                if is_dir:
                    tree_proc(self.tree, TREE_ITEM_ADD, child, -1,
                              '', -1)
        finally:
            tree_proc(self.tree, TREE_UNLOCK)

    #------------- type-ahead (incremental search in the tree)

    def apply_panel_fonts(self):
        """(re)apply the two font-size options to the BUILT panel:
        'edit_font_size' to the filter field AND its status line
        lbl_fstat (the rows grow with the font - lbl_fstat is
        anchored below the field and the tree below lbl_fstat, so
        the whole panel reflows), 'ui_font_size' to the tree and the
        x button. Called after the options dialog OK, so a change
        applies without a restart.

        A cleared 'edit_font_size' restores the engine default
        exactly: the font of the current editor (the engine assigns
        EditorOps.OpFontSize to dialog editor controls, and
        ed.get_prop(PROP_FONT) reports that same value). The status
        line follows the FIELD: the override when set, else the
        field's own engine default read from the control itself (a
        label gets no editor font from the engine, and the empty
        startup editor may be unreadable). For the tree and the x
        button a cleared option cannot restore the previous font -
        CudaText has no API to read the UI font of a themed
        treeview - so their font stays as it was until the next
        start."""
        if not self.h_dlg:
            return
        try:
            edit_fs = option_font_size(self.options.get('edit_font_size'))
            h = font_row_h(app_proc(PROC_GET_GUI_HEIGHT, 'edit') or 28,
                           edit_fs,
                           app_proc(PROC_GET_SYSTEM_PPI, '') or 96)
            if not edit_fs:
                # the field renders the default at the USER'S EDITOR
                # FONT (see utils.editor_default_metrics): grow the row
                # to the real metrics too (runtime px, like the panel)
                cell_h, _pitch = editor_default_metrics()
                if cell_h:
                    h = max(h, cell_h + 8)
            prop = {'h': h}
            if edit_fs:
                prop['font_size'] = edit_fs
            else:
                # cleared: back to the default = the current editor's
                # font; unreadable -> only the height resets
                try:
                    prop['font_size'] = int(ed.get_prop(PROP_FONT)[1])
                except Exception:
                    # intentional silence: no readable editor font -
                    # keep the field's current font
                    pass
            dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='f_filter',
                     prop=prop)
            # the status line under the field is in the EDIT font
            # domain too (not 'ui_font_size'): it shows at the font
            # the FIELD renders - the override when set, else the
            # main editor's font (a plain LCL combo has no readable
            # per-control font API, and the empty startup editor may
            # be unreadable)
            lbl_fs = edit_fs
            if not lbl_fs:
                try:
                    lbl_fs = int(ed.get_prop(PROP_FONT)[1])
                except Exception:
                    # intentional silence: no readable editor font -
                    # the label keeps its current font and height
                    lbl_fs = None
            if lbl_fs:
                # 17 = the label's base height (its creation h);
                # remember the grown height for the next caption
                # (_filter_label restores it when the collapsed line
                # expands again), and apply it NOW only when the line
                # is expanded (a caption exists) - collapsed-with-no-
                # caption is the state _filter_label clears to, the
                # h=0 of the collapsed line must survive this pass
                lbl_h = font_row_h(17, lbl_fs,
                                   app_proc(PROC_GET_SYSTEM_PPI,
                                            '') or 96)
                self._filter_stat_h = lbl_h
                if self._filter_label_last_cap:
                    dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                             name='lbl_fstat',
                             prop={'font_size': lbl_fs, 'h': lbl_h})
                else:
                    # collapsed stays collapsed at the new font size
                    dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                             name='lbl_fstat',
                             prop={'font_size': lbl_fs})
            # the x tile keeps the field's height via its anchors;
            # its cached WIDTH is the same value (a square tile)
            self._filter_cancel_w = h
            self._filter_cancel_btn_update()
            ui_fs = option_font_size(self.options.get('ui_font_size'))
            if ui_fs:
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='tree',
                         prop={'font_size': ui_fs})
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET,
                         name='pnl_fcancel',
                         prop={'font_size': ui_fs})
        except Exception:
            log_error('Project Manager: cannot apply '
                      'the panel font options')

    def _filter_edit_focused(self):
        """True while the user types in the panel's filter field (those
        keystrokes belong to the filter, not to the type-ahead)."""
        if self.filter_ctl_index < 0 or not self.h_dlg:
            return False
        try:
            props = dlg_proc(self.h_dlg, DLG_PROP_GET) or {}
            return int(props.get('focused', -1)) == self.filter_ctl_index
        except Exception:
            log_error('Project Manager: cannot test the filter focus')
            return False

    def _typeahead_scope(self):
        """(node handles, position of the selection) of the level the
        type-ahead searches in: the children of the selected node's
        parent. Being 'inside' a folder means the selection is one of
        its children, so typing jumps only inside that folder."""
        if not self.tree:
            return [], -1
        items_root = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0) or []
        if not items_root:
            return [], -1
        root = items_root[0]['id']

        parent = root
        sel = self.selected
        cur = -1
        if sel:
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, sel)
            if prop:
                parent = prop.get('parent') or root

        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, parent) or []
        handles = []
        for i, it in enumerate(items):
            handles.append(it['id'])
            if it['id'] == sel:
                cur = i
        return handles, cur

    def _typeahead_match(self, text, select=False):
        """First node of the current level whose caption starts with
        text (case-insensitive), searched cyclically AFTER the selected
        node - so pressing the same letter again jumps to the next
        match. Selects the found node when select=True. Returns the node
        handle, or None when nothing matches."""
        text = (text or '').lower()
        if not text:
            return None
        items, cur = self._typeahead_scope()
        count = len(items)
        if not count:
            return None
        for i in range(1, count + 1):
            index = (cur + i) % count
            node = items[index]
            prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, node)
            if not prop:
                continue
            caption = prop.get('text', '')
            if not caption or not prop.get('data', ''):
                continue  # skip the empty placeholders of folded dirs
            if caption.lower().startswith(text):
                if select:
                    tree_proc(self.tree, TREE_ITEM_SELECT, node)
                    tree_proc(self.tree, TREE_ITEM_SHOW, node)
                return node
        return None

    def _typeahead_key(self, key):
        """Windows-Explorer-like incremental search: plain letters and
        digits jump to the first node of the current level starting with
        the typed text ("myf" finds "myfile"); pressing the same letter
        again cycles to the next match; the buffer resets after
        TYPEAHEAD_TIMEOUT seconds of pause. Returns True when the key
        was consumed."""
        # on_key_down reports raw VK codes: letters are ALWAYS 65..90
        # ('A'..'Z' - lowercase never appears), digits are 48..57 (top
        # row). 96..111 are the NUMPAD keys - they must not be taken
        # for letters (VK_NUMPAD1=97 would collide with ord('a'))
        is_letter = ord('A') <= key <= ord('Z')
        is_digit = ord('0') <= key <= ord('9')
        if not (is_letter or is_digit):
            self._ta_buf = ''  # any other key restarts the search
            return False
        if self._filter_edit_focused() or not self.tree:
            return False

        ch = chr(key).lower()
        now = time.time()
        if now - self._ta_time > self.TYPEAHEAD_TIMEOUT:
            self._ta_buf = ''
        self._ta_time = now

        if self._ta_buf != ch:
            # extend the buffer when the longer text still matches
            # something ("m" + "y" -> "my"); when it doesn't, the buffer
            # stays as it was and the same letter keeps cycling
            if self._typeahead_match(self._ta_buf + ch) is not None:
                self._ta_buf += ch

        if self._typeahead_match(self._ta_buf, select=True) is None:
            msg_status(_('No match in this folder: ') + self._ta_buf)
        return True

    def get_projects_dir(self):
        """The default folder for new .cuda-proj files (the option
        "projects_dir", empty by default). Supports the $settings
        prefix - the CudaText settings folder - e.g. "$settings" or
        "$settings/projects"; '~' is expanded too. A missing folder is
        created. Returns '' when the option is empty or cannot be
        resolved (the dialogs then use the last used folder as before)."""
        s = (self.options.get('projects_dir') or '').strip()
        if not s:
            return ''
        if '$settings' in s:
            s = s.replace('$settings', app_path(APP_DIR_SETTINGS))
        s = os.path.expanduser(s)
        s = os.path.normpath(s)
        try:
            if not os.path.isdir(s):
                os.makedirs(s, exist_ok=True)
        except OSError as ex:
            msg_status(_('Project Manager: cannot create projects folder: ')
                       + s + ' (' + str(ex) + ')')
            return ''
        return s

    def action_new_project(self, info=None):
        """Create a new project. Prompts for save location, creates an empty
        session called 'session1' inside the project, and loads it."""

        path = info
        if path is None:
            # the configured default projects folder, when set: the save
            # dialog opens directly in it (the user just types a name)
            path = dlg_file(False, "", self.get_projects_dir(),
                            PROJECT_DIALOG_FILTER)
        if not path:
            return

        path = Path(path)
        if path.suffix != PROJECT_EXTENSION:
            path = path.parent / (path.name + PROJECT_EXTENSION)

        if (self.project_file_path
        and os.path.normpath(str(self.project_file_path)) == os.path.normpath(str(path))):
            msg_status(_('Project is already open'))
            return

        self._create_project_file(path, close_tabs=True)
        msg_status(_("Created project: ") + '"' + os.path.basename(str(path)) + '"')

    @_with_backup_cause('on project switch')
    def _create_project_file(self, path, close_tabs=True, init_nodes=None):
        """Create a new project file at `path` and make it the current
        project. Saves the current project (and its session slot) first.
        With close_tabs=True all tabs are closed and session 'session1'
        starts empty (used by New project); with close_tabs=False the
        current tabs are embedded as session 'session1' (used by
        'New project from open tabs...'). init_nodes is an optional list
        of root node paths the new project starts with (used by
        'New project from open tabs...' for the files and/or folders of
        the open tabs the user checked in the options dialog)."""

        # The command can run with the side panel not created yet: the
        # plugin was lazy-loaded by the menu command itself and the panel
        # was never shown (issue #6582). The new project must be visible
        # in the panel, and the code below reads the panel tree (saving
        # the previous project, refresh) — create the panel first.
        if not self.tree:
            self.init_panel()

        path_str = str(path)

        # Save the current project and its session slot before switching
        had_project = bool(self.project_file_path)
        # Abort-revert target for the load below: the session owning the
        # current tabs (the old project's slot / the app session file),
        # captured before the flow re-points it
        old_ptr = self._current_state_session_ptr()
        if had_project:
            self.action_save_project_as(self.project_file_path)
            # (action_save_project_as -> session_save_as saves the CURRENT
            # session into its slot synchronously; the explicit extra
            # PROC_SAVE_SESSION which was here rewrote the whole big project
            # file a second time for the same state)

        if close_tabs:
            # Save the current state into the session it belongs to (the
            # old project's slot / the app session file), then only clear
            # the modified flags: the closing of the old tabs is left to
            # the PROC_LOAD_SESSION(sess1) below (session1 does not exist
            # in the new project file yet, so the load closes the tabs and
            # restores nothing). The load's closes run under
            # APPSTATE_SESSION_LOAD_BEGIN_PRE, so plugins like cuda_differ
            # keep the closing tabs' per-session registrations.
            saved = self._save_session_before_close_tabs(already_saved=had_project)
            if saved:
                self._clear_modified_all_tabs()

        # Reset project state; the new project may start with root nodes
        # (the folders of the open tabs, when the user accepted them)
        nodes = list(init_nodes) if init_nodes else []
        self.project = normalize_project_data(dict(nodes=nodes))
        self.project_file_path = path
        # a project is open now — the remembered "one folder" state (if
        # any) is over
        self._forget_opened_folder()
        self._auto_favorite_opened_project()
        self.update_global_data()
        self.goto_history = []
        self.cur_dir = ''

        app_proc(PROC_SET_FOLDER, '')
        app_proc(PROC_SET_PROJECT, path_str)

        # Save the initial project file (current format version)
        d = copy.deepcopy(self.project)
        d['version'] = PROJECT_FORMAT_VERSION
        d['last_session'] = 'session1'
        write_json_file(path, d)

        # Create session1 inside the project and set as active
        sess1 = path_str + '|/sessions/session1'
        if close_tabs:
            # Point the app session at session1 BEFORE the load (the
            # APPSTATE_SESSION_LOAD the load fires must find the pointer
            # inside the project, else on_state closes the project). The
            # load of the not-yet-existing session1 closes the old tabs
            # and restores none of them; the save below then stores the
            # now-empty state as session1. (An empty target session also
            # resets the tab-group layout to the default single group —
            # acceptable for a brand-new empty project.)
            self._set_session(sess1)
            # On an ABORTED load (Cancel in 'Save modified tab?' -- only
            # reachable when the state save failed, so modified flags
            # stayed) skip the save too: it would bake the still-open OLD
            # tabs into the new project's session1. The repair re-points
            # the app session to old_ptr, so the ~40 s session autosave
            # writes the tabs into their owner's slot instead.
            if self._load_session_repairing_abort(sess1, old_ptr,
                    _('Tab closing cancelled; old tabs kept')):
                app_proc(PROC_SAVE_SESSION, sess1)
        else:
            # 'Create project from open tabs': the current tabs BECOME
            # session1 — save them into it, then point the app session.
            app_proc(PROC_SAVE_SESSION, sess1)
            self._set_session(sess1)

        # refresh the in-memory project from the file on disk (it now
        # contains session1 and last_session)
        try:
            with open(path_str, 'r', encoding='utf8') as f:
                data = json.load(f)
            self.project = normalize_project_data(data)
        except (OSError, ValueError):
            log_error('Project Manager: cannot re-read the project file '
                      + path_str)
        self.project['last_session'] = 'session1'

        self.update_global_data()
        self.add_recent(path_str)
        self.options['on_start'] = True
        self.save_events()
        self.save_options()

        self.action_refresh()

    @_with_backup_cause('on project save')
    def action_save_session_as_project(self, info=None):
        """Save the current editor state as a NEW project: prompts for the
        .cuda-proj location, embeds the currently open tabs as session
        'session1', makes it the default session and switches to the new
        project. Open tabs are NOT closed — the current state becomes the
        new project's session. (Migration helper for the old workflow which
        kept sessions in external .cuda-session files.)

        Before the location dialog, an options dialog asks what else
        goes into the new project besides the session: the FILES of the
        open tabs and/or their FOLDERS, added as root nodes (a project
        made from open tabs usually wants to browse the code it was
        made from). Both checkboxes default to on, and the choice is
        remembered for the next call."""

        from .projman_dlg import dialog_project_from_tabs

        # ask FIRST, before the location dialog: both unchecked keeps
        # the flow exactly the old one (a session-only project)
        res = dialog_project_from_tabs(
            bool(self.options.get('project_from_tabs_files', True)),
            bool(self.options.get('project_from_tabs_folders', True)))
        if res is None:
            return
        add_tab_files, add_tab_dirs = res
        # remember the choice for the next call (saved right away, so
        # it survives even when the location dialog is then cancelled)
        if (self.options.get('project_from_tabs_files') != add_tab_files
                or self.options.get('project_from_tabs_folders') != add_tab_dirs):
            self.options['project_from_tabs_files'] = add_tab_files
            self.options['project_from_tabs_folders'] = add_tab_dirs
            self.save_options()

        tab_files = self._collect_opened_files() if add_tab_files else []
        tab_dirs = self._collect_opened_dirs() if add_tab_dirs else []

        path = info
        if path is None:
            # the configured default projects folder, when set: the save
            # dialog opens directly in it (the user just types a name)
            path = dlg_file(False, "", self.get_projects_dir(),
                            PROJECT_DIALOG_FILTER)
        if not path:
            return

        path = Path(path)
        if path.suffix != PROJECT_EXTENSION:
            path = path.parent / (path.name + PROJECT_EXTENSION)

        if (self.project_file_path
        and os.path.normpath(str(self.project_file_path)) == os.path.normpath(str(path))):
            msg_status(_('This file is already the current project'))
            return

        self._create_project_file(path, close_tabs=False,
                                  init_nodes=(tab_files + tab_dirs) or None)
        msg_status(_("Created project from current session: ") + os.path.basename(str(path)))

    @_with_backup_cause('on project save')
    def action_save_project(self):
        """Save project in place. Falls back to Save as... if no path yet.

        No project open: does NOTHING (status bar hint). Saving is a
        project command; with no project loaded there is no session to
        keep in step with it ('a project is a session': a project must
        never become loaded without loading its internal session), and
        the old fall-through created exactly that broken state — the
        file was written, the project became 'open', but no session of
        it was ever created or loaded, while the external session (e.g.
        default.cuda-session) kept owning the tabs. The user must
        create or open a project first ('Create new empty project...',
        'Create new project from open tabs...', 'Open project...')."""
        if not self.project_file_path:
            msg_status(_('No project is loaded to save. Create or open a project first'))
            return
        self.action_save_project_as(self.project_file_path)
    @_with_backup_cause('on project close')
    def action_close_project(self):
        """Close the current project: save session, close all tabs, load
        default.cuda-session (restoring, not overwriting, its tabs).
        With no project open but an "Open folder" folder, close the
        FOLDER instead — no session is touched at all (a folder is not a
        session, issue #6624). Returns True when the close completed,
        False when the user cancelled it (used by
        _open_folder_independent).

        With NEITHER a project NOR an opened folder: does NOTHING
        (status hint) — there is nothing to close, and the fall-through
        would load DEF_SES for no reason (the menu entry is greyed out
        the same way; the command palette / hotkey still reaches this
        guard, which prints the hint)."""

        if not self.project_file_path and not self.options.get('opened_folder'):
            msg_status(_('No project is loaded to close. Create or open a project first'))
            return True

        if not self.project_file_path and self.options.get('opened_folder'):
            # "one folder" state: closing the folder only resets the panel
            # tree — no session is saved or loaded, no tab is closed, the
            # current external session simply keeps owning its tabs
            # (scenario 1 of issue #6624: "user closes folder1, no session
            # is closed or opened"). Forget BEFORE the refresh:
            # action_refresh rebuilds the root caption from
            # get_project_name(), which must already see the folder as
            # gone ("(No project)", not a stale "Folder (No project)")
            self._forget_opened_folder()
            self.new_project()
            self.action_refresh()
            self._update_on_start_subscription(False)
            msg_status(_("Folder closed"))
            return True

        # Saving the project also saves the current session into its slot
        # inside the project file
        had_project = bool(self.project_file_path)
        # Abort-revert target, captured before the project is forgotten:
        # with a project open, its session slot owns the current tabs
        # (without a project the app session already IS the DEF_SES the
        # flow switches to -- nothing to protect, no revert)
        old_ptr = self._current_state_session_ptr() if had_project else ''
        if had_project:
            self.action_save_project_as(self.project_file_path)

        # Save the current state into the session it belongs to (the
        # project's session slot / the app's session file), so unsaved text
        # is not lost. skip_session_save: the save just happened inside
        # action_save_project_as, no tab could change since (synchronous
        # code) — a second PROC_SAVE_SESSION would rewrite the whole big
        # project file again for the same state. The CLOSING of the tabs is
        # left to the default-session load below.
        saved = self._save_session_before_close_tabs(already_saved=had_project)

        # Forget the project BEFORE touching the app session: the
        # _set_session/PROC_LOAD_SESSION calls below fire app state events,
        # and the on_state handler must not see a foreign session with a
        # still-open project.
        self._close_project_silent()

        # No project is loaded anymore: the plugin must not load at the
        # next CudaText start. Remove the on_start subscription from
        # plugins.ini [events] (a later open/create/save of a project
        # subscribes it again).
        self._update_on_start_subscription(False)

        # Load default session via PROC_LOAD_SESSION (reads, doesn't
        # overwrite). The load itself closes the old tabs (all groups,
        # pinned included) under APPSTATE_SESSION_LOAD_BEGIN_PRE, so
        # plugins like cuda_differ keep the closing tabs' per-session
        # registrations -- the project's tabs, compare tabs included, come
        # fully back when the project is opened again. Clear the modified
        # flags first (the state is in its session now): a tab still marked
        # modified would make the load ask 'Save modified tab?', and a
        # Cancel there aborts the load -- _load_session_repairing_abort
        # then re-points the app session back to the project's slot, so
        # the ~40 s session autosave cannot write the still-open project
        # tabs into default.cuda-session.
        # The default session FILE is recreated empty when the user
        # deleted it (issue #6735): without it the load would exit
        # before closing any tab and fall into the close_all_tabs
        # fallback below, whose `if ed_handles()` cancel-check can never
        # see an empty editor (cmd_FileCloseAll always leaves one fresh
        # empty Untitled tab), so every close read as cancelled and the
        # app session was re-pointed at the just-closed project -- letting
        # the autosave write the state into that unloaded project file.
        # The user must never be left in a no-session state either: with
        # the file back, the app session is a real session again.
        self._set_session(DEF_SES)
        default_sess_path = os.path.join(app_path(APP_DIR_SETTINGS), DEF_SES)
        aborted = False
        if _ensure_default_session_file():
            if saved:
                self._clear_modified_all_tabs()
            ok = self._load_session_repairing_abort(default_sess_path,
                old_ptr, _('Project close cancelled; tabs kept'))
            # _real_tabs_left(), not ed_handles(): a completed close
            # (or a failed parse of the session file) leaves ONE fresh
            # empty Untitled tab behind, which must not read as
            # 'cancelled' (issue #6735)
            aborted = (not ok) and self._real_tabs_left()
        else:
            # The empty file could not be created (unwritable settings
            # dir): the old close_all_tabs fallback, kept as the last
            # resort -- PROC_LOAD_SESSION exits BEFORE closing any tab
            # when the target file is missing, so close here.
            self.close_all_tabs(silent=saved)
            # _real_tabs_left(), not ed_handles(): after a completed
            # close_all_tabs only the fresh empty Untitled tab remains,
            # which must not read as 'cancelled' (issue #6735); a
            # cancelled 'save changes?' confirm keeps REAL tabs open
            # and still reads as cancelled below
            if self._real_tabs_left():
                # The close was cancelled in its own confirm: same repair
                # as a load abort -- the still-open tabs belong to old_ptr,
                # and the autosave must not write them into DEF_SES.
                if old_ptr:
                    self._set_session(old_ptr)
                msg_status(_('Project close cancelled; tabs kept'))
                aborted = True

        if not aborted:
            msg_status(_("Project closed"))
        return not aborted

    def _set_session(self, ptr):
        """app_proc(PROC_SET_SESSION, ...) wrapper for session changes made
        by the plugin itself. Sets a guard flag so the on_state handler
        doesn't treat our own change as an external session switch (which
        would close the project); see APPSTATE_SESSION_SET, issue #6366.
        Also records project sessions as the project's "last_session" —
        the session loaded the next time the project is opened."""
        self._session_set_by_plugin = True
        try:
            app_proc(PROC_SET_SESSION, ptr)
        finally:
            self._session_set_by_plugin = False
        self._remember_last_session(ptr)

    def _remember_last_session(self, ptr):
        """Store the session named by `ptr` as the project's "last_session"
        (in memory and in the project file on disk), so the project reopens
        with the session that was used last.
        Only INTERNAL session pointers (own .cuda-proj path +
        "|/sessions/" + name) are recorded — external session pointers
        (e.g. the default cuda-session) never change, and never overwrite,
        the project's last used session. Also drops the removed
        "def_session" key still present in older project files.

        The file update is SURGICAL when possible (_set_last_session_in_file):
        a .cuda-proj with big unsaved/untitled tabs embeds their full texts
        (tens of MB), and this runs after every session switch — the old
        json.load+json.dump of the whole file cost seconds per switch just
        to change one string value."""
        fn_proj = str(self.project_file_path) if self.project_file_path else ''
        if not fn_proj or '|/sessions/' not in ptr:
            return
        # tolerate pointers whose file part carries no directory (history.json
        # stores settings-dir files that way) and compare paths like
        # SameFileName does, instead of raw startswith (issue #6591)
        ptr = resolve_session_pointer(ptr)
        ptr_file, _, name = ptr.partition('|/sessions/')
        if not name:
            return
        if not same_path(ptr_file, fn_proj):
            return
        if not self._set_last_session_in_file(fn_proj, name):
            # surgical edit not possible: full parse + rewrite (also handles
            # the 'def_session' migration of old files and inserts the key
            # into files which don't have it yet)
            try:
                with open(fn_proj, 'r', encoding='utf8') as f:
                    data = json.load(f)
                if data.get('last_session') != name or 'def_session' in data:
                    data['last_session'] = name
                    data.pop('def_session', None)
                    write_json_file(fn_proj, data)
            # intentional silence: unreadable project file here - the
            # next full project save writes the key anyway
            except (OSError, ValueError):
                pass
        self.project['last_session'] = name

    def _set_last_session_in_file(self, fn, name):
        """Replace the value of the top-level 'last_session' key in the JSON
        file `fn` with `name`, WITHOUT parsing and re-serializing the whole
        file: the new text is built from the old text by swapping the string
        literal after the key. On a .cuda-proj which embeds session texts
        (big unsaved tabs) this is much faster than json.load+json.dump, and
        it runs after every session switch.

        Returns True when the file is (or already was) in the wanted state;
        False when the caller must fall back to the full parse+rewrite:
        unreadable file, name needing JSON escaping, 'last_session' key
        absent (nothing to replace), key not exactly once / not followed
        by a string value (corrupt, hand-written or exotic JSON: a string
        value equal to the key text also matches the scan), legacy
        'def_session' key present, write error.
        The write is atomic (tmp+replace), like write_json_file."""
        try:
            with open(fn, 'r', encoding='utf8') as f:
                text = f.read()
        except OSError:
            return False

        # only fast-path names which need no JSON escaping (session names
        # are restricted to safe ASCII by is_session_name, but a hand-edited
        # project file can contain anything)
        if json.dumps(name)[1:-1] != name:
            return False

        occ = _find_structural_keys(text, '"last_session"')
        if len(occ) != 1:
            # zero: no key yet (insert needs a structural edit, the caller's
            # full rewrite does it); 2+: duplicated key or exotic content
            return False
        if _find_structural_keys(text, '"def_session"'):
            # legacy key to remove as well: full rewrite path handles both
            return False

        n = len(text)
        i = occ[0] + len('"last_session"')
        while i < n and text[i] in ' \t\r\n':
            i += 1
        if i >= n or text[i] != ':':
            return False
        i += 1
        while i < n and text[i] in ' \t\r\n':
            i += 1
        if i >= n or text[i] != '"':
            return False # not a string value

        # end of the value string: next structural quote
        j = text.find('"', i + 1)
        while j != -1 and not _quote_is_structural(text, j):
            j = text.find('"', j + 1)
        if j == -1:
            return False

        if text[i + 1:j] == name:
            return True # already the wanted value: no write at all

        new_text = text[:i + 1] + name + text[j:]
        try:
            _write_text_file_atomic(fn, new_text)
        except OSError:
            log_error('Project Manager: cannot update "last_session" in '
                      + fn)
            return False
        return True

    @staticmethod
    def _read_session_keys(path):
        """Read the 'sessions' and 'last_session' keys from a .cuda-proj
        file on disk. Returns a dict holding only the keys that were found
        with valid types; {} when the file cannot be read or parsed.
        CudaText writes session sub-keys straight into the project file
        (PROC_SAVE_SESSION on session switches, the ~40 s session
        autosave, the save on exit), bypassing every in-memory copy —
        the file on disk is the only up-to-date source for them."""
        try:
            with open(path, 'r', encoding='utf8') as f:
                data = json.load(f)
        # intentional silence: no session file yet - an empty dict is
        # the correct value
        except (OSError, ValueError):
            return {}
        res = {}
        if isinstance(data, dict):
            if isinstance(data.get('sessions'), dict):
                res['sessions'] = data['sessions']
            if isinstance(data.get('last_session'), str):
                res['last_session'] = data['last_session']
        return res

    def _sync_sessions_from_disk(self):
        """Refresh the in-memory project's 'sessions' and 'last_session'
        from the project file on disk. Must be called after anything
        saves a session into the file (PROC_SAVE_SESSION), so that a
        later project-file save can never write stale session data back
        over the file — that reverted every non-current session to an
        old state and silently lost typed text (found via on_exit)."""
        if not self.project_file_path:
            return
        fresh = self._read_session_keys(str(self.project_file_path))
        if 'sessions' in fresh:
            self.project['sessions'] = fresh['sessions']
        if 'last_session' in fresh:
            self.project['last_session'] = fresh['last_session']

    def _close_project_silent(self):
        """Reset project state without touching tabs or sessions. Used when
        an external session switch is detected — the foreign session is now
        active and we must detach from the project without disrupting it."""
        # fire the node-removal event like new_project does (see its
        # comment): the tree roots die here too, and with a real project
        # closing, APPSTATE_PROJECT alone covers only listeners of that
        # one event
        had_nodes = bool(self.project.get('nodes'))
        self.project = normalize_project_data(dict(nodes=[]))
        self.project_file_path = None
        self.update_global_data()
        if had_nodes:
            app_proc(PROC_PROJECT_NODE_DEL, '')
        self.goto_history = []
        self.cur_dir = ''

        app_proc(PROC_SET_FOLDER, '')
        app_proc(PROC_SET_PROJECT, '')

        self.action_refresh()

    @_with_backup_cause('on project switch')
    def action_open_project(self, info=None, load_session=True):
        # the "Recent projects" list also carries folders opened with
        # "Open folder" (issue #6624): a directory entry opens the "one
        # folder" way, not as a project file
        if info and os.path.isdir(str(info)):
            self._open_folder_any(info)
            return

        had_project = bool(self.project_file_path)
        # Abort-revert target for the load at the bottom: the session
        # owning the current tabs (the old project's slot / the app
        # session file), captured before the flow re-points it
        old_ptr = self._current_state_session_ptr()
        # Name of the session auto-imported into an old-format project
        # file in the load_session block below ('' = no import); see
        # _auto_import_current_session (issue #6600)
        imported_name = ''
        # Outcome of the on-disk upgrade of an old-format file:
        # (rewritten_on_disk, backup_path_or_None); reported to the user
        # by _show_upgrade_v2_dialog after the open finishes
        upgrade_info = None
        if had_project:
            self.action_save_project_as(self.project_file_path)

        path = info
        if path is None:
            path = dlg_file(True, "", "", PROJECT_DIALOG_FILTER)
        if not path:
            return

        # Make the path absolute (callers like on_open_pre or the command
        # line can pass a relative one). project_file_path, the recent list,
        # PROC_SET_PROJECT and every session pointer built below must be
        # absolute: the app's session-pointer comparisons
        # (session_cur_name, _remember_last_session, on_start vs history.json)
        # fail on relative paths (issue #6591).
        path = os.path.abspath(path)

        if not Path(path).exists():
            msg_status(_("Project file not found: ") + collapse_filename(str(path)))
            return

        proj_dir = os.path.dirname(path)

        # Load and validate the project file BEFORE closing any tab, so a
        # broken file leaves the editor state untouched
        print(_('Loading project: ') + '"' + collapse_filename(path) + '"')
        data, err = load_project_file(path)
        if err:
            self._report_project_load_error(path, err)
            return

        ver = data.get('version', 1)
        if not isinstance(ver, int):
            ver = 1
        if ver > PROJECT_FORMAT_VERSION:
            msg_box(
                _('Cannot open project:\n%s\n\nThe file uses project format version %d,\nbut this Project Manager supports only version %d.\nPlease update CudaText and its plugins.') %
                    (collapse_filename(str(path)), ver, PROJECT_FORMAT_VERSION),
                MB_OK + MB_ICONERROR)
            return

        old_format = ver < PROJECT_FORMAT_VERSION
        if old_format:
            # Old format: normalize the structure in memory, then upgrade the
            # file on disk automatically. The upgrade only adds missing
            # standard keys and a backup of the original is kept next to the
            # file, so it is lossless and reversible — the open is never
            # blocked or confirmed (a blocking prompt would only prevent
            # users from opening their own projects; the file is rewritten
            # on exit anyway). An INFORMATIONAL dialog about the upgrade is
            # shown after the project is fully open, see
            # _show_upgrade_v2_dialog below.
            data = normalize_project_data(data)
            self._migrate_last_session(data)
            upgrade_info = self.upgrade_project_file_on_disk(path, data)
        else:
            data = normalize_project_data(data)
            self._migrate_last_session(data)

        # "Open project" can run with the side panel not created yet: the
        # command was called from the "Plugins" menu while the panel was
        # never shown (issue #6582). The opened project must appear in the
        # panel, and the code below reads the panel tree (unfolds,
        # refresh, context menu) — create the panel first.
        if not self.tree:
            self.init_panel()

        # Save the current session to its slot, then prepare the tabs for
        # the closing load below. Skipped when load_session=False (on_start
        # when CudaText already loaded the project session from
        # history.json) and when load_session=None (on_start with
        # "Restore session" off: no session belongs to the tabs and none
        # must be created or loaded - the user turned sessions off).
        # skip_session_save: with a project open, action_save_project_as
        # above saved the current session into its slot already (same
        # synchronous call, no tab could change since); without a project
        # the state goes to the app session file as before.
        if load_session:
            saved = self._save_session_before_close_tabs(already_saved=had_project)
            # Old-workflow migration (issue #6600): an old-format project
            # file with NO internal sessions, opened with NO project open
            # before it — the current tabs belong to the app's external
            # session (default.cuda-session or another .cuda-session),
            # exactly the state the old (pre-versioning) workflow kept
            # next to the project. Embed it as the project's first
            # internal session instead of dropping the user into an
            # empty 'session1' — the tabs then simply stay open, and no
            # manual 'Import external session...' is needed.
            # NOT when another project was open before (had_project):
            # those tabs belong to THAT project's session slot, importing
            # them here would bake the wrong tab set into this project
            # (the app session is also not an external file then, so
            # 'save the loaded session to its external file' would
            # violate the plugin's rules). NOT when the editor is empty
            # (nothing to import; a plain 'session1' below keeps its
            # standard name instead of a confusing empty '...
            # auto-imported' one).
            if old_format and not data.get('sessions') and not had_project:
                imported_name = self._auto_import_current_session(path, data, saved)
            if imported_name:
                # The current tabs ARE the imported session now: nothing
                # is closed here, and the modified flags stay as they
                # are — no load below will close these tabs either (the
                # flow only re-points the app session at the imported
                # session), so the flags keep matching the live tabs.
                pass
            elif data.get('sessions'):
                # The project has sessions: DON'T close the old tabs here.
                # The PROC_LOAD_SESSION at the bottom of this method closes
                # them itself (its DoFileCloseAll runs under
                # APPSTATE_SESSION_LOAD_BEGIN_PRE, issue #6496), so plugins
                # like cuda_differ can tell these closes from user closes
                # and keep the closing tabs' per-session registrations -- a
                # compare tab created in the old project then comes fully
                # back (toolbar, overview, title color) when that project's
                # session is loaded again. Only clear the modified flags
                # here: the state is stored in its session now, and a tab
                # still marked modified would make the load ask
                # 'Save modified tab?' -- where Cancel aborts the whole
                # switch with the session pointer already re-pointed.
                if saved:
                    self._clear_modified_all_tabs()
            else:
                # Legacy session-less project file: no session exists to
                # load, so no load would close the old tabs -- close them
                # here (the current state was saved into its session first,
                # so unsaved text is not lost).
                self.close_all_tabs(silent=saved)

        # Adopt the validated project
        self.project = data
        for i in range(len(self.project['nodes'])):
            node = self.project['nodes'][i]
            # normalize os separators
            node = os.path.normpath(node)
            self.project['nodes'][i] = expand_macros(proj_dir, node)

        # detect orphan items (only reported, not removed)
        bads = [fn for fn in self.project["nodes"] if not os.path.exists(fn)]

        self.project_file_path = Path(path)
        # a project is open now — the remembered "one folder" state (if
        # any) is over (issue #6624: opening a project closes the folder)
        self._forget_opened_folder()
        self.add_recent(path)
        self._auto_favorite_opened_project()
        self.action_refresh()
        self.options['on_start'] = True
        self.save_events()
        self.save_options()

        self.update_global_data()
        self.goto_history = []

        for fn in self.project["nodes"]:
            if os.path.isdir(fn):
                app_proc(PROC_SET_FOLDER, fn)
                self.cur_dir = fn
                break

        app_proc(PROC_SET_PROJECT, path)

        s = _("Opened project: ") + '"' + os.path.basename(path) + '"'
        if bads:
            s += ', ' + _('%d missing item(s)')%len(bads)
        msg_status(s)

        if load_session:
            names = list(self.project.get('sessions', {}).keys())
            if imported_name:
                # The current state was embedded as the imported session
                # moments ago: re-point the app session WITHOUT a load —
                # the state on screen already IS that session's state
                # (PROC_SAVE_SESSION captured it from the live tabs), so a
                # load would only close and reopen the identical tabs,
                # and its 'Save modified tab?' confirm could abort the
                # switch for no benefit. Same pattern as 'Create new
                # project from open tabs...': the open tabs become the
                # project's session, nothing flickers, and the ~40 s
                # session autosave keeps writing them into the project
                # file from now on.
                self._set_session(str(path) + '|/sessions/' + imported_name)
            elif names:
                # load the session that was used last (the first one when
                # the project has no "last_session" yet or it names a
                # session that no longer exists)
                sess = self.project.get('last_session', '')
                if sess not in names:
                    sess = names[0]
                sess_path = str(path) + '|/sessions/' + sess
                self._set_session(sess_path)
                # A cancelled load (Cancel in 'Save modified tab?', only
                # reachable when the slot save failed) is repaired by
                # re-pointing the app session to old_ptr: the still-open
                # old tabs then stay in their owner's slot, and this
                # project's session cannot be clobbered by the ~40 s
                # session autosave.
                self._load_session_repairing_abort(sess_path, old_ptr,
                    _('Project switch cancelled; old tabs kept'))
            else:
                # A project always keeps at least one session (a project is
                # itself a session): create 'session1' from the current
                # (empty) state, so the app session stays inside the project
                # and can never leak onto an external session file.
                sess_path = str(path) + '|/sessions/session1'
                app_proc(PROC_SAVE_SESSION, sess_path)
                self._set_session(sess_path)
                try:
                    with open(path, 'r', encoding='utf8') as f:
                        self.project['sessions'] = json.load(f).get('sessions', {})
                # intentional silence: the session write failed - the
                # in-memory project keeps the old session list
                except (OSError, ValueError):
                    pass
        elif load_session is False and not self.project.get('sessions'):
            # Startup path (load_session=False): CudaText is restoring the
            # project's session from history.json itself. If the file has
            # no sessions at all (left over by old builds), create
            # 'session1' from the restored state now — a project is itself
            # a session, it always keeps one (otherwise the ~40 s session
            # autosave would write the app session pointer's sub-key into
            # the file only much later, and the sessions menu would be
            # empty meanwhile).
            # NOT for load_session=None ("Restore session" off): no
            # session belongs to the tabs and none may be created or
            # loaded - the user turned sessions off.
            sess_path = str(path) + '|/sessions/session1'
            if app_proc(PROC_SAVE_SESSION, sess_path):
                self._set_session(sess_path)
                self._sync_sessions_from_disk()
        if 'unfold' in self.project:
            unfolds = self.project['unfold']
            for i in range(len(unfolds)):
                unfolds[i] = expand_macros(proj_dir, unfolds[i])
            self.enum_all_setfolds(unfolds)

        if old_format:
            # The file was just upgraded from the old format, and the project
            # is open with its session loaded now — the user can SEE that
            # everything works. Tell them what was done, and about the one
            # breaking change of v2, with the migration guide one click
            # away. Issue #6600 taught that users don't re-read a plugin's
            # documentation after an update: the information must come to
            # them, or the v2 session rule looks like 'tabs lost' /
            # 'the project closed itself' and lands in the issue tracker.
            self._show_upgrade_v2_dialog(path, upgrade_info, imported_name)

    @staticmethod
    def _migrate_last_session(data):
        """Migrate the removed 'def_session' key (written by earlier
        builds) to 'last_session'. Files with neither key get their
        last_session filled when a session is switched to / the project
        is opened."""
        if 'def_session' in data:
            # 'not data.get(...)' also covers the '' normalize may have
            # just inserted for a missing key
            if not data.get('last_session'):
                data['last_session'] = data['def_session']
            del data['def_session']
        if not isinstance(data.get('last_session'), str):
            data['last_session'] = ''

    def upgrade_project_file_on_disk(self, path, data):
        """Rewrite an old-format (version-less) project file in the current
        format, after normalize_project_data() was applied to `data`.

        A backup of the original file is saved next to it first (see
        make_project_backup). When the backup or the write fails (read-only
        folder, locked file, ...), the project is still opened with the
        upgraded data in memory and the file on disk is upgraded on the
        first successful save — opening a project must never be blocked.
        The user is informed via the status bar and the console panel.

        Returns (rewritten_on_disk, backup_path): rewritten_on_disk tells
        whether the file on disk carries the new format now (False = it
        keeps the old format until the first successful save),
        backup_path is the .bak copy just written or None. Consumed by
        _show_upgrade_v2_dialog to report the exact outcome.
        """
        data['version'] = PROJECT_FORMAT_VERSION

        bak = make_project_backup(path)
        if bak is None:
            msg_status(_('Project opened; its file could not be upgraded on disk'))
            print(_('Project Manager: cannot back up old project file, '
                'the file on disk was not upgraded: ') + collapse_filename(path))
            print(_('Project Manager: it will get the current format on the first successful save'))
            return False, None

        try:
            write_json_file(path, data)
        except OSError as ex:
            msg_status(_('Project opened; its file could not be upgraded on disk'))
            print(_('Project Manager: cannot upgrade project file on disk: %s') % ex)
            print(_('Project Manager: the original file is kept in the backup: ') +
                collapse_filename(str(bak)))
            print(_('Project Manager: it will get the current format on the first successful save'))
            return False, bak

        msg_status(_('Project file upgraded to v%d (backup: %s)') %
            (PROJECT_FORMAT_VERSION, os.path.basename(bak)))
        print(_('Project Manager: old project file was upgraded to format v%d: ') %
            PROJECT_FORMAT_VERSION + collapse_filename(path))
        print(_('Project Manager: backup of the original saved as: ') +
            collapse_filename(str(bak)))
        print(_('Project Manager: you can delete the backup file if everything works fine'))

        # tip for the old (pre-versioning) workflow: a sibling external
        # session file can be embedded into the project
        ses = Path(path).with_suffix('.cuda-session')
        if ses.exists():
            print(_('Project Manager: found an external session file: ') +
                collapse_filename(str(ses)))
            print(_('Project Manager: to embed it into the project, use '
                '"Import external session..." in the sessions menu'))

        return True, bak

    def _auto_import_current_session(self, path, data, ext_saved):
        """Import the CURRENT editor state into the session-less project
        being opened, as its first internal session. Migration helper for
        the old (pre-versioning) workflow, issue #6600: the user worked
        with an external session file (default.cuda-session or another
        .cuda-session) next to the project; that state now becomes a
        session of the project itself, so it loads with the project from
        now on and no manual "Import external session..." is needed.

        Called from action_open_project ONLY when the project file has no
        internal sessions, no project was open before this open (the
        current tabs belong to the app's external session), and the
        editor has tabs. The caller saved the state into its external
        session file first (_save_session_before_close_tabs, right
        before this call): `ext_saved` reports whether THAT succeeded,
        so the external .cuda-session file ends up holding the final
        state too and nothing is lost on either side.

        The new session is named after its source: the external session
        file's base name ('default.cuda-session' -> 'default', the OS
        suffix stripped) plus AUTO_IMPORT_TAG -> 'default auto-imported';
        a name that already exists gets a number appended
        ('... auto-imported 2'). Returns the created session's name, or
        '' when there was nothing to import (no tabs open) or the save
        failed — the caller then falls back to the legacy empty-
        'session1' flow.

        The capture is done by the app itself (PROC_SAVE_SESSION into
        the project's session pointer), not by embedding the external
        file's JSON: the app's save stores the LIVE state — including
        the text of modified and untitled tabs — so the import is
        lossless even when the external save (ext_saved) failed, and
        writing straight into the project file also re-reads whatever
        is on disk, keeping the just-upgraded file's other keys intact.
        """
        if not ed_handles():
            # nothing to import: keep the plain 'session1' name for the
            # empty session created by the legacy flow (an empty
            # '... auto-imported' session would be a confusing name)
            return ''

        # session name from the app's CURRENT session pointer (an
        # external session file: its base name; a pointer into some
        # project file -- a foreign session left active by the session
        # manager while no project is open: that session's name)
        ptr = app_path(APP_FILE_SESSION)
        base = ''
        ext_fn = ''    # external session file to report, '' when none
        if ptr:
            if '|/sessions/' in ptr:
                base = ptr.split('|/sessions/', 1)[1]
            else:
                ext_fn = ptr
                base = os.path.splitext(os.path.basename(ext_fn))[0]
                # 'default' + OS_SUFFIX + '.cuda-session' would make an
                # ugly session name ('default_linux_'): strip the suffix
                if OS_SUFFIX and base.endswith(OS_SUFFIX):
                    base = base[:-len(OS_SUFFIX)]
                # a pointer without a directory part names a file in the
                # settings dir (how the app itself stores it) -- show it
                # with its folder in the report below
                if not os.path.dirname(ext_fn):
                    ext_fn = os.path.join(app_path(APP_DIR_SETTINGS), ext_fn)
        allowed = string.ascii_letters + string.digits + '., ()-+_$%='
        base = ''.join(ch if ch in allowed else '_' for ch in base).strip()
        if not base:
            # no session pointer at all (session saving switched off):
            # still import the open tabs, under a generic name
            base = 'session'

        wanted = base + AUTO_IMPORT_TAG
        names = list(data.get('sessions', {}).keys())
        name = wanted
        n = 2
        while name in names:
            name = '%s %d' % (wanted, n)
            n += 1

        # save the CURRENT state into the project file as that session;
        # the file was just upgraded on disk (or the project still opens
        # with in-memory upgraded data when that failed — the app's
        # read-modify-write works on whatever JSON is there, and the
        # same failure would make this save fail too, falling back to
        # the legacy flow)
        sess = str(path) + '|/sessions/' + name
        if not app_proc(PROC_SAVE_SESSION, sess):
            print(_('Project Manager: could not import the current session '
                'into the project file; an empty session will be created instead'))
            return ''

        # refresh the project data being adopted: session names come
        # from the file on disk (written by the app a moment ago; the
        # session DATA in the mirror is never trusted anywhere, but the
        # names must be exact), and the imported session becomes the
        # one the project loads
        fresh = self._read_session_keys(str(path))
        if 'sessions' in fresh:
            data['sessions'] = fresh['sessions']
        else:
            data.setdefault('sessions', {})[name] = {}
        data['last_session'] = name

        # rotating backup: APPSTATE_SESSION_SAVE_AFTER (fired by the
        # save above) records only the OPEN project's file, and this
        # project is not adopted yet -- record it manually, so the
        # imported file gets its backup when the open command ends.
        # Parity with the legacy empty-session1 flow, whose
        # PROC_SAVE_SESSION runs after the adoption and is recorded by
        # the event itself.
        if self._backup_flow:
            p = os.path.normpath(str(path))
            if p not in self._backup_pending:
                self._backup_pending.append(p)

        msg_status(_('Imported session into the project: ') + name)
        print(_('Project Manager: old project file had no sessions, '
            'the current session was imported automatically as "%s"') % name)
        if ext_fn:
            if ext_saved:
                print(_('Project Manager: the external session file is kept '
                    '(updated with the final state, not deleted): ') +
                    collapse_filename(ext_fn))
            else:
                print(_('Project Manager: could not update the external '
                    'session file; the current tabs are stored in the '
                    'imported project session: ') + collapse_filename(ext_fn))
        return name

    def _show_upgrade_v2_dialog(self, path, upgrade_info, imported_name):
        """Show the one-time information dialog after an old-format project
        file was upgraded to v2 and the project finished opening (issue
        #6600: users don't re-read a plugin's documentation after an
        update, so the information must come to them — without it, the v2
        session rule looks like 'tabs lost' / 'the project closed itself'
        and lands in the issue tracker).

        Called at the END of action_open_project, after the project is open
        and its session is loaded, so the user first SEES the working end
        state. Shown once per project file: after a successful on-disk
        upgrade the file carries "version": 2 and is never old-format
        again; a file whose on-disk rewrite failed keeps the old format,
        so the dialog honestly reappears on the next open (the upgrade is
        still pending then).

        The message reports only what actually happened: the automatic
        upgrade, the backup file name (or why the file was not rewritten),
        the auto-imported session when one was created, and the ONE
        breaking change users notice (a project and an external session
        can no longer be open at the same time). 'Open documentation'
        opens the dedicated migration guide (readme/upgrade_v2.txt,
        DOC_FILE_V2) in a new tab -- the whole file is about the upgrade,
        so it opens at the top, no scrolling; 'OK' just closes the dialog.
        """
        written, bak = upgrade_info
        fn = os.path.basename(path)

        parts = [
            _('Project "%s" was automatically upgraded to the new file format v2.') % fn,
            _('Nothing is required from you: the project is open and your tabs are restored.'),
            '',
        ]
        if written:
            parts.append(_('A backup of the original file was saved next to it: "%s".') %
                os.path.basename(str(bak)))
            parts.append(_('You can delete the backup when everything works fine.'))
        elif bak is not None:
            parts.append(_('The original file was backed up as "%s", but the project file could not be rewritten (locked file? read-only folder?).') %
                os.path.basename(str(bak)))
            parts.append(_('The original is kept; it will get the new format on the first successful save.'))
        else:
            parts.append(_('The project file could not be backed up or rewritten (read-only folder? locked file?).'))
            parts.append(_('The original is untouched; it will get the new format on the first successful save.'))
        if imported_name:
            parts.append(_('Your open tabs were saved as the project session "%s", inside the project file: from now on they load with the project.') %
                imported_name)

        parts.append('')
        parts.append(_('Attention — one breaking change in v2: the session is now always stored INSIDE the project file.'))
        parts.append(_('A project and an external session (e.g. default.cuda-session) can no longer be open at the same time.'))
        parts.append(_('This rule fixed real bugs of lost and overwritten sessions. External .cuda-session files are never deleted: "Import external session..." embeds one into a project.'))
        parts.append('')
        parts.append(_('The details — why the change, which bugs it fixes, and how to get an external session back into a project — are in the migration guide "%s" (in the plugin readme folder).') %
            DOC_FILE_V2)

        res = msg_box_ex(
            _('Project Manager'),
            '\n'.join(parts),
            [_('Open documentation'), _('OK')],
            MB_ICONINFO)
        if res == 0:
            self._open_plugin_doc_v2()

    def _open_plugin_doc_v2(self):
        """Open the plugin's v2 migration guide in a new editor tab — the
        'Open documentation' button of the v2-upgrade dialog calls this.

        The guide is a SEPARATE file, readme/upgrade_v2.txt (DOC_FILE_V2):
        its whole content is the v2 story, so it simply opens at the top —
        no section lookup or caret scrolling inside the long readme.txt
        (which keeps only a short summary section pointing here). When the
        file is missing (an exotic install?), a status-bar message names
        the missing path instead of failing silently.
        """
        fn = os.path.join(os.path.dirname(__file__), 'readme', DOC_FILE_V2)
        if not os.path.isfile(fn):
            msg_status(_('Documentation file not found: ') + str(fn))
            return
        file_open(fn)

    def _report_project_load_error(self, path, err):
        """Show a dialog for a project file that failed validation.
        An empty (0-byte) file is special-cased: it holds no data, so the
        user is offered to create a new empty project in it."""

        err_kind = err.split(':', 1)[0]
        err_detail = err.split(':', 1)[1] if ':' in err else ''

        if err_kind == 'empty':
            if msg_box(
                _('The project file is empty:\n%s\n\nCreate a new empty project in this file?') %
                    collapse_filename(str(path)),
                MB_OKCANCEL + MB_ICONQUESTION) == ID_OK:
                self._create_project_file(Path(path), close_tabs=True)
            else:
                msg_status(_('No project open'))
            return

        reasons = {
            'io': _('Cannot read the file.'),
            'json': _('The file does not contain valid JSON.'),
            'type': _('The file is not a CudaText project (a JSON object is expected).'),
            'nodes': _('The file is not a valid CudaText project ("nodes" must be a list of paths).'),
            'sessions': _('The file is not a valid CudaText project ("sessions" must be an object).'),
        }
        reason = reasons.get(err_kind, err)
        if err_detail:
            reason += '\n' + err_detail

        msg_box(_('Cannot open project file:\n%s\n\n%s') % (collapse_filename(str(path)), reason),
            MB_OK + MB_ICONERROR)

    def action_add_folder(self):
        fn = dlg_dir("")
        self.add_node(fn)

    def action_add_file(self):
        fn = dlg_file(True, "", "", "")
        self.add_node(fn)

    @_with_backup_cause('on project save')
    def action_remove_node(self):

        items_sel = tree_proc(self.tree, TREE_GET_SELECTIONS)
        if not items_sel: return
        for index in reversed(items_sel):
            while True:
                prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, index)
                if prop["level"] == 0:
                    return
                if prop["level"] == 1:
                    path = prop["data"]
                    break
                index = prop["parent"]

            if not path:
                # the level-1 walk-up hit a path-less node (the
                # tree's 'Favorites' section): not a trackable
                # project node - skip this item, the section must
                # survive
                continue

            tree_proc(self.tree, TREE_ITEM_DELETE, index)

            # find the SAVED node that matches the tree item's path: the tree
            # renders a root path as pathlib does ('D:\\' for a drive root,
            # '\\server\share' for a UNC root) while the saved nodes list
            # keeps the folder dialog's form ('D:\\', '\\server\share\') -
            # an exact compare failed for both root kinds (the old code
            # blindly stripped the trailing backslash for UNC and then broke
            # the drive roots: 'Stop tracking' on 'D:\' errored with
            # 'cannot find path "D:"' and the node returned on refresh).
            # Remove the entry that is ACTUALLY saved, so the removal sticks.
            node = None
            for n in self.project["nodes"]:
                if path_equals(n, path):
                    node = n
                    break

            if node is not None:
                self.project["nodes"].remove(node)
                self._fire_project_nodes_removed()
                # reset the 'current folder' if it was under the removed
                # node (trailing-separator-tolerant: 'D:\foo' IS under 'D:\')
                if path_contains(node, self.cur_dir):
                    app_proc(PROC_SET_FOLDER, '')
                    self.cur_dir = ''
            else:
                msg_box(_('Cannot find path "%s" in root nodes list') % path, MB_OK + MB_ICONERROR)

        if self.project_file_path:
            self.action_save_project_as(self.project_file_path)
        # the removed root node may have been the opened "one folder"
        # folder: forget the remembered state, or the next start would
        # re-add it
        self._forget_opened_folder_if_removed()

    @_with_backup_cause('on project save')
    def action_remove_deleted_nodes(self):

        if msg_box(_("Remove missing paths from the project?"), MB_OKCANCEL + MB_ICONWARNING) != ID_OK:
            return

        nodes_deleted = []
        # iterate over a COPY: removing from the same list that is being
        # iterated skips every second matching entry (two adjacent missing
        # paths -> only the first one was removed)
        for node in list(self.project["nodes"]):
            path_ = Path(node)
            if not path_.exists():
                self.project["nodes"].remove(str(path_))
                nodes_deleted.append(str(path_))

        if len(nodes_deleted) > 0:
            self._fire_project_nodes_removed()
            self.action_refresh()

            if self.project_file_path:
                self.action_save_project_as(self.project_file_path)
            # the opened "one folder" folder may be among the missing
            # paths: forget the remembered state with it
            self._forget_opened_folder_if_removed()
            msg_status(_('Removed missing paths: ') + ', '.join(nodes_deleted))
        else:
            msg_status(_('No missing paths'))

    @_with_backup_cause('on project save')
    def action_set_as_main_file(self):

        path = self.get_location_by_index(self.selected)
        self.project["mainfile"] = str(path)
        self.update_global_data()

        if self.project_file_path:
            self.action_save_project_as(self.project_file_path)

    @_with_backup_cause('on project save')
    def action_save_project_as(self, path=None):

        # No project open: REFUSE. Save-As must not create a project
        # — with no project loaded, no session of it exists and none
        # would be created here (session_save_as below skips the embed
        # when no session slot is active), so the file would be written
        # and the plugin would switch to it with the project 'open' but
        # WITHOUT its internal session loaded: the external session
        # (e.g. default.cuda-session) would keep owning the tabs, in
        # violation of 'a project is a session' (a project must never
        # be loaded without loading its internal session). Creating a
        # project is the job of the dedicated commands ('Create new
        # empty project...', 'Create new project from open tabs...',
        # 'Open project...'), which create/load the session properly —
        # repeating that flow here would only duplicate them (and drift
        # apart). The menu items are greyed out the same way (see
        # fill_project_file_menu); this guard also covers the command
        # palette / hotkeys / the tree context menu.
        if not self.project_file_path:
            msg_status(_('No project is loaded to save. Create or open a project first'))
            return

        need_refresh = path is None
        if path is None:
            # the configured default projects folder wins; without it the
            # dialog starts in the folder of the current project file
            proj_dir = self.get_projects_dir()
            if not proj_dir:
                if self.project_file_path:
                    proj_dir = str(self.project_file_path.parent)
                else:
                    proj_dir = ""
            path = dlg_file(False, "", proj_dir, PROJECT_DIALOG_FILTER)

        if path:
            proj_dir = os.path.dirname(str(path))

            path = Path(path)
            if path.suffix != PROJECT_EXTENSION:
                path = path.parent / (path.name + PROJECT_EXTENSION)

            # pre-processing of dict before saving
            # 'sessions' can hold tens of MB of embedded session texts (the
            # in-memory mirror); it is REPLACED below with data read fresh
            # from disk whenever a source file exists, and json.dump only
            # reads it — deep-copying that subtree was pure waste, seconds
            # on a project with big unsaved tabs (attach it by reference)
            sess_mirror = self.project.get('sessions')
            if not isinstance(sess_mirror, dict):
                sess_mirror = {}
            d = {k: copy.deepcopy(v) for k, v in self.project.items()
                 if k != 'sessions'}
            d['sessions'] = sess_mirror
            if 'nodes' in d:
                for i in range(len(d['nodes'])):
                    d['nodes'][i] = collapse_macros(proj_dir, d['nodes'][i])
            d.setdefault('nodes', [])

            unfolds = []
            self.enum_all_getfolds(unfolds)
            unfolds = list(map(lambda x: collapse_macros(proj_dir, x), unfolds))
            d['unfold'] = unfolds
            d['version'] = PROJECT_FORMAT_VERSION

            # 'sessions' and 'last_session' in the in-memory project can be
            # STALE: CudaText writes session sub-keys straight into the
            # project file on disk (PROC_SAVE_SESSION on session switches,
            # the ~40 s session autosave, the save on exit), and those
            # writes don't pass through this dict. Dumping the dict here
            # would revert every session except the current one to an old
            # state — silent data loss (text typed in a session before
            # switching away from it reappeared as the old text after a
            # CudaText restart). Always take the fresh values from the
            # file on disk; the in-memory copy is only the fallback for a
            # first-ever save. For Save-As to a new path, the sessions of
            # the OLD project file are carried over to the new file.
            old_path = str(self.project_file_path) if self.project_file_path else ''
            target = str(path)
            carry_name = ''
            if old_path and os.path.normpath(old_path) != os.path.normpath(target):
                src = old_path      # Save As: carry the open project's sessions
                # Save the active session into the OLD project first, so it
                # doesn't lag one state behind, and remember its name — the
                # current state must land in the new file under the SAME
                # session name, not a generic 'session1'
                cur_sess = self.session_cur_name()
                if cur_sess:
                    app_proc(PROC_SAVE_SESSION, old_path + '|/sessions/' + cur_sess)
                    carry_name = cur_sess
            elif os.path.isfile(target):
                src = target        # normal save: the file being rewritten
            else:
                src = ''
            if src:
                fresh = self._read_session_keys(src)
                if 'sessions' in fresh:
                    d['sessions'] = fresh['sessions']
                if 'last_session' in fresh:
                    d['last_session'] = fresh['last_session']

            # Point the plugin to the new path BEFORE saving the session,
            # so the session is embedded into the new file, not the old one
            self.project_file_path = path
            # saving under a NEW path (also: the "one folder" state saved
            # as a project file) makes that file the opened project - the
            # auto-favorite option applies to it too (a plain save passes
            # the same path and is a no-op there)
            self._auto_favorite_opened_project()
            # saving the "one folder" state as a project file ends the
            # folder state: the folder node now lives in the project
            self._forget_opened_folder()
            write_json_file(path, d)

            # Save the current session into the file. This round-trips the
            # JSON file on disk, so it runs AFTER the initial write — no
            # final rewrite with stale data (previously the last write
            # clobbered the just-saved session). _set_session inside also
            # persists "last_session".
            self.session_save_as(False, sess_name=carry_name)

            # any saving of project file makes on_start On: a project is
            # in use, so the plugin must load at the next CudaText start
            # (save_options persists the on_start flag for consistency;
            # plugins.ini is what CudaText actually reads on start)
            self.options['on_start'] = True
            self.save_events()
            self.save_options()

            self.update_global_data()
            print(_('Saving project: ') + '"' + collapse_filename(str(path)) + '"')
            msg_status(_("Project saved"))

            if need_refresh:
                self.add_recent(str(path))
                self.action_refresh()
                self.save_options()

    def _backup_file_reported(self, fn_proj, cause):
        """One AUTOMATIC backup of the project file fn_proj, with the
        console report line. The two callers: the on_state handler for
        session saves the plugin did NOT initiate (no decorated command
        running -- 'by timer' / the pinned 'on exit'), and the
        _with_backup_cause flush for the saves made inside a plugin
        command (one backup per touched project file, of the FINAL
        state -- the intermediate half-done states are skipped, see
        _with_backup_cause).

        `cause` labels the save which changed the file ('' = the app
        saved on its own). Returns the new backup path, or None when no
        backup was made (unchanged / disabled / failed -- failures are
        reported through the ProjectFileBackups log callback)."""
        if not fn_proj:
            return None
        if not self.options.get('backup_enabled', True):
            return None
        res = self.project_backups.run(
            fn_proj,
            folder=self.options.get('backup_folder', ''),
            count=self.options.get('backup_count', DEFAULT_BACKUP_COUNT),
            )
        if res:
            # console, NOT the status bar: the automatic backup can fire
            # every ~40 s while typing, a status bar line per backup
            # would be spam; the status bar is reserved for the manual
            # 'Backup project file now'
            print(_('Project Manager: project backup %s at %s: %s')
                  % (_(cause or 'by timer'), _time_am_pm(), res))
        return res

    def _backup_project_file(self, force=False):
        """Backup of the OPEN project file -- the MANUAL path (the menu
        command 'Backup project file now', force=True): no console
        report here, the command itself reports to the status bar. The
        automatic path is _backup_file_reported.

        force=True ignores the 'backup_enabled' option and a
        'backup_count' below 1 -- a manual snapshot is always allowed
        and always keeps the newest copy."""
        if not self.project_file_path:
            return None
        if not force and not self.options.get('backup_enabled', True):
            return None
        return self.project_backups.run(
            str(self.project_file_path),
            folder=self.options.get('backup_folder', ''),
            count=self.options.get('backup_count', DEFAULT_BACKUP_COUNT),
            force=force,
            )

    def action_backup_project_now(self):
        """Menu command 'Backup project file now': make one rotating
        backup of the open project file even when it did not change --
        a manual snapshot point (e.g. before risky edits).

        Works regardless of the backup options: with 'Backup project
        file when its sessions change' unchecked, and with 'Backups to
        keep' at 0 (a manual snapshot always keeps the single newest
        copy). Reports to the status bar -- the automatic backups
        report to the console only (they are too frequent for the
        status bar)."""
        if not self.project_file_path:
            msg_status(_('No project open'))
            return
        res = self._backup_project_file(force=True)
        if res:
            msg_status(_('Project backup: ') + res)
        else:
            msg_status(_('Project backup was not created (see console messages)'))

    def action_go_to_file(self):
        self.menu_goto()

    #----- Favorites (bookmarks) - see favorites.py -----

    def favorites_show(self):
        """Open the Favorites (bookmarks) window: projects, files and
        folders in one resizable manager dialog."""
        _favorites.show_favorites()

    def favorites_find(self):
        """'Find favorites...' - the CudaText list dialog (with its own
        filter field) over ALL favorites, prefixed project:/file:/
        folder: and '?' for absent paths; Enter opens the pick."""
        _favorites.find_favorites()

    def favorites_list_attached(self):
        """'List attached files/folders...' as a command-palette command:
        the filterable list of everything attached to a project - the
        OPEN project when it has attachments, else the project
        favorites with attachments (picked from a list when there are
        several). Enter opens the picked file/folder. The same list
        the Favorites window's Projects tab offers in its context
        menu, available without opening the window."""
        _favorites.list_attached()

    def favorites_add_current_file(self):
        """Bookmark the file open in the editor."""
        _favorites.add_current_file()

    def favorites_add_current_dir(self):
        """Bookmark the folder of the file open in the editor."""
        _favorites.add_current_dir()

    def favorites_add_current_project(self):
        """Bookmark the currently opened project."""
        _favorites.add_current_project()

    def favorites_add_opened(self):
        """'Add opened...' - a dialog to choose between the opened
        project, the opened editor file, and the folder of the opened
        file (same chooser as the Add opened... button)."""
        _favorites.add_opened()

    def action_add_to_favorites(self):
        """Context-menu command: add the selected tree node(s) to
        favorites - every node of a multi-selection is added (the
        project root node still needs a saved project file)."""
        node = self.selected
        if node is None:
            return
        node_type = self.get_node_type()
        if node_type == NODE_FAV:
            # the tree's 'Favorites' section header is not a path
            msg_status(_('Project Manager: the Favorites section is not a path'))
            return
        if node_type == NODE_PROJECT:
            path = str(self.project_file_path) if self.project_file_path else ''
            if not path or path == '.':
                msg_status(_('Project is not saved yet, cannot add it to favorites'))
                return
            _favorites.add_favorite('projects', path)
            return
        # file/folder nodes: multi-selection aware
        added = 0
        for loc in self.selected_locations():
            cat = 'folders' if os.path.isdir(str(loc)) else 'files'
            if _favorites.add_favorite(cat, str(loc)):
                added += 1
        if added:
            msg_status(_('Added to favorites: ') + str(added))

    def _favorites_project_path(self):
        """Path of the opened project file ('' when none is saved) -
        the attach/detach commands and their enable states need it."""
        proj = str(self.project_file_path) if self.project_file_path else ''
        return proj if proj and proj != '.' else ''

    def _favorites_selection_paths(self):
        """Paths the favorites context commands act on: the selection's
        file/folder nodes; with the project root selected, the project
        file itself ('Remove from favorites' un-favorites the project).
        Empty for the Favorites section header and for nothing
        selected."""
        if self.selected is None:
            return []
        node_type = self.get_node_type()
        if node_type == NODE_FAV:
            return []
        if node_type == NODE_PROJECT:
            proj = self._favorites_project_path()
            return [proj] if proj else []
        inside, outside = self._split_selection_favorites()
        return inside + outside

    def action_remove_from_favorites(self):
        """Context-menu command: 'Remove from favorites' - remove the
        selected file(s)/folder(s) from favorites; with the project
        root selected, remove the opened PROJECT from favorites (its
        attachments go with it). Multi-selection aware; the disk is
        never touched - favorites are only references. Inside the
        tree's Favorites section this is also what the Del key
        runs."""
        paths = self._favorites_selection_paths()
        if not paths:
            msg_status(_('Project Manager: nothing favorited is selected'))
            return
        n = _favorites.remove_paths(paths)
        if n:
            msg_status(_('Removed from favorites: ') + str(n))
        else:
            msg_status(_('Favorites: nothing of this is favorited'))

    def action_attach_favorites_to_project(self):
        """Context-menu command: 'Attach as favorite to this project' -
        add the selected file(s)/folder(s) to favorites when missing
        AND attach them to the current project in one step, so they
        appear in the tree's 'Favorites' section at once. Multi-
        selection aware; needs a saved project file."""
        proj = self._favorites_project_path()
        if not proj:
            msg_status(_('Project Manager: no saved project to attach to'))
            return
        if self.get_node_type() == NODE_PROJECT:
            msg_status(_('Project Manager: the project cannot attach to itself'))
            return
        paths = self._favorites_selection_paths()
        if not paths:
            msg_status(_('Project Manager: nothing to attach is selected'))
            return
        added, links = _favorites.attach_paths_to_project(proj, paths)
        if links:
            msg = _('Attached to the project: ') + str(links)
            if added:
                msg += _(' (new favorites: ') + str(added) + ')'
            msg_status(msg)
        else:
            msg_status(_('Favorites: everything of this is already attached'))

    def action_detach_favorites_from_project(self):
        """Context-menu command: 'Detach favorite from this project' -
        remove ONLY the attachment to the current project: the entries
        stay in favorites (and attached to other projects). Multi-
        selection aware; needs a saved project file."""
        proj = self._favorites_project_path()
        if not proj:
            msg_status(_('Project Manager: no saved project to detach from'))
            return
        paths = self._favorites_selection_paths()
        if not paths:
            msg_status(_('Project Manager: nothing to detach is selected'))
            return
        n = _favorites.detach_paths_from_project(proj, paths)
        if n:
            msg_status(_('Detached from the project: ') + str(n))
        else:
            msg_status(_('Favorites: nothing of this is attached to the project'))

    def _auto_favorite_opened_project(self):
        """Option 'favorites_add_opened_projects' ("Add all opened
        projects to favorites"): the project file that just became the
        current one (opened, newly created, or saved-as) goes into the
        'projects' favorites - see favorites.auto_add_project for the
        already-favorited / deleted-by-user cases."""
        if self.options.get("favorites_add_opened_projects", False) \
                and self.project_file_path:
            _favorites.auto_add_project(str(self.project_file_path))

    def _favorites_ctx(self, info=None):
        """Internal: callback of the favorites list context menu."""
        _favorites.context_action(info)

    def _favorites_tree_refresh(self):
        """Callback of favorites.py (set_tree_refresh_hook, registered
        in __init__): the favorites' attachment links or names changed
        in the Favorites window - rebuild the tree so its 'Favorites'
        section (the attached favorites of the current project)
        follows live. Only with a saved project file: the section
        needs the project identity, and a folder-only panel has
        nothing to rebuild (a needless full refresh would also
        collapse the expanded nodes)."""
        if not self.tree:
            return
        proj = str(self.project_file_path) if self.project_file_path else ''
        if proj and proj != '.':
            self.action_refresh()

    def action_project_properties(self):
        self.config_proj()

    def action_config(self):
        self.config()

    def menu_cfg(self):
        """Toolbar button "Project sessions": show the session menu."""
        if self.h_menu_cfg is None:
            self.h_menu_cfg = menu_proc(0, MENU_CREATE)
        menu_proc(self.h_menu_cfg, MENU_CLEAR)

        self.fill_sessions_menu(self.h_menu_cfg)

        menu_proc(self.h_menu_cfg, MENU_SHOW)

    def menu_add(self):
        """Toolbar button "Add to project": show every "Add ..." command
        of the tree menu - the Add* items of the "nodes" parent of
        self.menuitems. The parent also holds the untrack/cleanup and
        the path/reveal items of the tree menu - they are NOT Add
        commands and must not leak into this menu, so the items are
        taken by their action, one source for both places."""
        if self.h_menu_add is None:
            self.h_menu_add = menu_proc(0, MENU_CREATE)
        menu_proc(self.h_menu_add, MENU_CLEAR)

        add_actions = (
            "cuda_project_man.action_add_folder",
            "cuda_project_man.action_add_file",
            "cuda_project_man.add_current_file",
            "cuda_project_man.add_opened_files",
            "cuda_project_man.add_current_dir",
            "cuda_project_man.add_opened_dirs",
        )
        groups = [[]]
        for item in self.menuitems:
            if item[1] != "nodes":
                continue
            if item[3] not in add_actions:
                continue
            if item[0] == "-":
                if groups[-1]:
                    groups.append([])
                continue
            groups[-1].append(item)

        first = True
        for group in groups:
            if not group:
                continue
            if not first:
                menu_proc(self.h_menu_add, MENU_ADD, caption='-')
            first = False
            for caption, _parent, _types, action, hotkey in group:
                mid = self.add_context_menu_node(self.h_menu_add, action, caption)
                if hotkey:
                    menu_proc(mid, MENU_SET_HOTKEY, hotkey)

        menu_proc(self.h_menu_add, MENU_SHOW)

    def menu_project_file(self):
        """Toolbar button "Project file" (the open.png icon): show the
        project-file menu - the same items as the tree context menu's
        "Project file" submenu (new/open/save/close project, recent
        projects, properties). The button used to run "Open
        project..." directly, and there was a separate "Save project"
        button - both commands live in this menu now."""
        if self.h_menu_pfile is None:
            self.h_menu_pfile = menu_proc(0, MENU_CREATE)
        menu_proc(self.h_menu_pfile, MENU_CLEAR)

        self.fill_project_file_menu(self.h_menu_pfile)

        menu_proc(self.h_menu_pfile, MENU_SHOW)

    def fill_project_file_menu(self, menu):
        """Fill the given menu with the "Project file" items of
        self.menuitems - the single source of the project-file commands,
        used both by the tree's context menu (its "Project file"
        submenu) and by the toolbar's [Project file] button menu."""
        for item_caption, item_parent, _item_types, item_action, item_hotkey in self.menuitems:
            if item_parent != "proj":
                continue
            # the "Recent projects" item only carries its submenu
            action = "" if item_action == "collect_recent_projects" else item_action
            menu_added = self.add_context_menu_node(menu, action, item_caption)
            if item_hotkey:
                menu_proc(menu_added, MENU_SET_HOTKEY, item_hotkey)
            # Save / Save-as / Backup / Open project folder / Project
            # properties need a project to act on: greyed out with none
            # open (see the guards in action_save_project_as,
            # action_backup_project_now, action_open_project_folder,
            # config_proj - running them would print the same 'No
            # project open' hint). 'Close project' stays ENABLED with
            # no project when the "Open folder" state is active (issue
            # #6624: closing then closes the FOLDER, no session is
            # touched); with neither a project nor a folder it is
            # greyed too. The command palette / hotkeys still reach the
            # guarded methods, which print the hint themselves.
            if (not self.project_file_path) and item_action in (
                    "cuda_project_man.action_save_project",
                    "cuda_project_man.action_save_project_as",
                    "cuda_project_man.action_backup_project_now",
                    "cuda_project_man.action_open_project_folder",
                    "cuda_project_man.action_project_properties",
                    "cuda_project_man.action_close_project") \
                    and not (item_action == "cuda_project_man.action_close_project"
                             and self.options.get('opened_folder')):
                menu_proc(menu_added, MENU_SET_ENABLED, command=False)
            if item_action == "collect_recent_projects":
                for path in self.options["recent_projects"]:
                    if os.sep in path:
                        action = str.format("module=cuda_project_man;cmd=action_open_project;info={};", path)
                        self.add_context_menu_node(menu_added, action, nice_filename(path))

    def fill_sessions_menu(self, menu):
        """Fill the given menu with the project-session commands: the list
        of the project's sessions plus save/delete/default/import items.
        Used both for the toolbar button menu (menu_cfg) and for the
        "Project sessions" submenu of the panel context menu."""
        cur_name = self.session_cur_name()

        names = self.session_get_names()
        if names:
            for (index, name) in enumerate(names):
                id = menu_proc(menu, MENU_ADD,
                    command="module=cuda_project_man;cmd=session_load;info=%s;"%name,
                    caption=_('Project session:')+' '+name
                    )
                if name==cur_name:
                    menu_proc(id, MENU_SET_ENABLED, command=False)
        else:
            id = menu_proc(menu, MENU_ADD, caption=_('Project session:'))
            menu_proc(id, MENU_SET_ENABLED, command=False)

        menu_proc(menu, MENU_ADD, caption='-')

        id = menu_proc(menu, MENU_ADD, command='cuda_project_man.session_save_inplace', caption=_('Save session'))
        if (not self.project_file_path) or (not cur_name):
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD, command='cuda_project_man.session_save_as', caption=_('Save session as...'))
        if not self.project_file_path:
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD, command='cuda_project_man.session_new_empty', caption=_('New empty session (closes all tabs)'))
        if not self.project_file_path:
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD, command='cuda_project_man.session_delete', caption=_('Delete session...'))
        # a project must always keep at least one session
        if len(names) < 2:
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD, command='cuda_project_man.action_import_external_session', caption=_('Import external session...'))
        if not self.project_file_path:
            menu_proc(id, MENU_SET_ENABLED, command=False)

    def fill_favorites_menu(self, menu):
        """Fill the context-menu "Favorites" submenu: the Favorites
        window first (the most used command), then Find favorites, then
        the add-commands (the same items as the Plugins-menu Favorites
        submenu - see the Favorites > items in install.inf)."""
        menu_proc(menu, MENU_ADD,
                  command='cuda_project_man.favorites_show',
                  caption=_('Show Favorites window...'))

        menu_proc(menu, MENU_ADD,
                  command='cuda_project_man.favorites_find',
                  caption=_('Find favorites...'))

        menu_proc(menu, MENU_ADD, caption='-')

        id = menu_proc(menu, MENU_ADD,
                       command='cuda_project_man.action_add_to_favorites',
                       caption=_('Add to favorites'))
        if self.selected is None or self.get_node_type() == NODE_FAV:
            # nothing selected, or the tree's 'Favorites' section
            # header (not a path - nothing to add)
            menu_proc(id, MENU_SET_ENABLED, command=False)

        # the quick-access trio of the project tree's favorites
        # workflow, right below 'Add to favorites': remove entirely /
        # add+attach in one step / detach only. Each is enabled only
        # when it can do something with the current selection
        # (multi-selection: one qualifying path is enough)
        sel_paths = self._favorites_selection_paths()
        proj = self._favorites_project_path()

        id = menu_proc(menu, MENU_ADD,
                       command='cuda_project_man.action_remove_from_favorites',
                       caption=_('Remove from favorites'))
        if not sel_paths or not _favorites.favorited_count(sel_paths):
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD,
                       command='cuda_project_man.action_attach_favorites_to_project',
                       caption=_('Attach as favorite to this project'))
        if not proj or not sel_paths \
                or self.get_node_type() == NODE_PROJECT \
                or _favorites.attached_count(proj, sel_paths) >= len(sel_paths):
            menu_proc(id, MENU_SET_ENABLED, command=False)

        id = menu_proc(menu, MENU_ADD,
                       command='cuda_project_man.action_detach_favorites_from_project',
                       caption=_('Detach favorite from this project'))
        if not proj or not sel_paths \
                or not _favorites.attached_count(proj, sel_paths):
            menu_proc(id, MENU_SET_ENABLED, command=False)

        menu_proc(menu, MENU_ADD, caption='-')
        menu_proc(menu, MENU_ADD, command='cuda_project_man.favorites_add_opened',
                  caption=_('Add opened...'))

    def update_global_data(self):
        """Refresh global_project_info - THE cross-plugin API of this
        plugin (consumers: cuda_lsp workspace folders, ExtTools
        variables, anything reading cuda_project_man.global_project_info):

        - 'nodes': the CURRENT TREE ROOTS, in EVERY state - the nodes
          of an opened project, the folder of "Open folder" (issue
          #6624), and folders added with "Add folder..." while no
          project is open (kept in memory only). Listeners must NOT
          treat an empty 'filename' as "no folders": the folder-only
          states have no project file but their folders are right
          here. Consumers that need only folders filter with
          os.path.isdir (the list also carries FILE nodes).
        - 'filename': the .cuda-proj path, '' when no project is open.
        - 'vars'/'mainfile': project properties, empty without a
          project.

        In-place changes of the root list are announced with
        APPSTATE_PROJECT_NODE_ADD / _DEL (see _fire_project_nodes_added
        / _fire_project_nodes_removed / new_project) - consumers re-read
        this dict in the on_state handler, the events carry no payload.
        Project open/close/switch is additionally announced by the core
        as APPSTATE_PROJECT (fired when this plugin calls
        PROC_SET_PROJECT)."""
        global global_project_info
        global_project_info['filename'] = str(self.project_file_path) if self.project_file_path else ''
        global_project_info['nodes'] = self.project.get('nodes', [])
        global_project_info['vars'] = self.project.setdefault('vars', [])
        global_project_info['mainfile'] = self.project.setdefault('mainfile', '')

    def _fire_project_nodes_added(self):
        """Fire APPSTATE_PROJECT_NODE_ADD: node(s) were added to the open
        project's tree. For OTHER plugins: until now only project
        open/close had an app event (APPSTATE_PROJECT, fired by the core
        when this plugin calls PROC_SET_PROJECT), tree node changes were
        invisible and listeners had to poll global_project_info. The
        dict is refreshed FIRST, so an on_state listener already sees
        the new node list. Fired once per finished operation, not per
        node. Additions funnel through add_node ('Add folder/file',
        drag&drop from the OS file manager, file creation and rename
        flows); _move_node_on_disk fires it directly for the new path
        of a moved node."""
        self.update_global_data()
        app_proc(PROC_PROJECT_NODE_ADD, '')

    def _fire_project_nodes_removed(self):
        """Fire APPSTATE_PROJECT_NODE_DEL: node(s) were removed from the
        open project's tree; see _fire_project_nodes_added. Fired once
        per finished operation ('Remove missing paths' removes a whole
        batch with one event)."""
        self.update_global_data()
        app_proc(PROC_PROJECT_NODE_DEL, '')

    def get_info(self, index):
        if index is None:
            return
        info = tree_proc(self.tree, TREE_ITEM_GET_PROPS, index)
        if info:
            return NodeInfo(info['text'], info['icon'])

    def selected_handles(self):
        """Handles of every selected tree item - the LCL
        multi-selection (TREE_GET_SELECTIONS) when several items are
        selected, the focused item otherwise. Deduped, order kept.
        Works without the panel too (empty list)."""
        if not self.tree:
            return []
        items = tree_proc(self.tree, TREE_GET_SELECTIONS)
        if not isinstance(items, list):
            items = []
        seen = set()
        res = []
        for h in items:
            if h and h not in seen:
                seen.add(h)
                res.append(h)
        if not res and self.selected is not None:
            res.append(self.selected)
        return res

    def selected_locations(self):
        """Paths of every selected node (multi-selection aware). The
        root node's parasitic '.' location is skipped, like in
        tree_on_click. Order: the tree's selection order."""
        res = []
        for h in self.selected_handles():
            s = str(self.get_location_by_index(h))
            if s and not s.startswith('.'):
                res.append(Path(s))
        return res

    def get_location_by_index(self, index):
        '''
        path = []
        while index and index not in self.top_nodes:
            path.append(self.get_info(index).caption)
            index = tree_proc(self.tree, TREE_ITEM_GET_PROPS, index)['parent']

        path.reverse()
        node = self.top_nodes.get(index, None)
        full_path = Path(node / str.join(os.sep, path)) if node else Path('')

        return full_path
        '''
        # same guard as get_info(): a None index (nothing selected) or an
        # unknown item must not reach tree_proc/props parsing (issue #6582
        # error class: tree_proc with a None param)
        if index is None:
            return Path('')
        p = tree_proc(self.tree, TREE_ITEM_GET_PROPS, index)
        return Path(p.get('data', '')) if p else Path('')

    def save_options(self):
        # Only save keys that exist in the current defaults dict. This
        # automatically drops stale keys that were removed from the code,
        # keeping the config file clean and in sync with the code - and,
        # since the state keys left the defaults, it also drops any
        # state key that a stale in-memory dict still carries: the
        # options file keeps only settings (see store.py).
        defaults = type(self).options
        d = {k: copy.deepcopy(v) for k, v in self.options.items() if k in defaults}
        write_json_file(self.options_filename, d)

    def _save_state(self):
        """Persist the state keys (recent_projects, opened_folder, and
        the tree filter's search-keyword history) to the store file -
        they are not in the options file anymore. Like the old options
        save, paths are stored macro-collapsed, so a folder inside the
        app dir keeps working after the app dir moves."""
        store_update(
            recent_projects=[collapse_macros('', fn)
                             for fn in self.options.get('recent_projects', [])],
            opened_folder=(collapse_macros('', self.options['opened_folder'])
                           if self.options.get('opened_folder') else ''),
            filter_history=[str(k) for k in
                            self.options.get('filter_history', [])],
        )

    def menu_recents(self):
        items = list(self.options["recent_projects"])

        if '' in items:
            items.remove('')
        if str(self.project_file_path) in items:
            items.remove(str(self.project_file_path))
        fn_folder = self.options.get('opened_folder', '')
        if fn_folder and fn_folder in items:
            # the opened "one folder" folder is already in the panel
            items.remove(fn_folder)
        # folders opened with "Open folder" share the recent list with
        # projects (issue #6624) — accept both kinds; a folder entry
        # opens back as a folder (see action_open_project)
        items = [item for item in items if os.path.isfile(item) or os.path.isdir(item)]
        if not items:
            return

        items_nice = [os.path.basename(fn)+'\t'+collapse_filename(str(os.path.dirname(fn))) for fn in items]
        # clip=CLIP_MIDDLE: long paths get a middle ellipsis, so the end
        # of the folder path stays visible in the dialog
        res = dlg_menu(DMENU_LIST, items_nice,
                       caption=_('Recent projects'), clip=CLIP_MIDDLE)
        if res is None:
            return

        self.init_panel()
        self.action_open_project(items[res])

    def do_unfold_first(self):
        """unfold 1st item under root"""
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if not items:
            return
        h_first = items[0]['id']
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, h_first)
        if not items:
            return
        tree_proc(self.tree, TREE_ITEM_UNFOLD, h_first)
        tree_proc(self.tree, TREE_ITEM_SELECT, h_first)

        # str() like in the tree click: get_location_by_index returns a
        # pathlib.Path, and cur_dir must stay a str — "Stop tracking"
        # feeds it to path_contains() (issue #6624 traceback). The '.'
        # guard is the tree click's: str(Path('')) is '.', the parasitic
        # caption of the project root node.
        path = str(self.get_location_by_index(self.selected))
        if path and not path.startswith('.'):
            app_proc(PROC_SET_FOLDER, path)
            self.cur_dir = path

    def _find_folder_project(self, fn):
        """Project detection for "Open folder" (issue #6624): return the
        .cuda-proj file the folder carries, to open instead of the plain
        folder. The rules (agreed with badrelmers):
        - the project named after the folder ('<folder>/<name>.cuda-proj')
          wins, like the old rule;
        - else, if the folder carries exactly ONE project, open it,
          whatever its name;
        - else, if it carries several, let the user pick from a dialog
          listing them all;
        - no project inside (or the dialog cancelled): '' — the plain
          "one folder" open.
        Only the folder's top level is scanned: a project nested deeper
        must not be opened behind the user's back."""

        try:
            names = os.listdir(fn)
        except OSError:
            return ''
        projects = [name for name in names
                    if name.endswith(PROJECT_EXTENSION)
                    and os.path.isfile(os.path.join(fn, name))]

        base = os.path.basename(fn.rstrip('\\/')) or 'project'
        same = os.path.join(fn, base + PROJECT_EXTENSION)
        # isfile(), not list membership: on Windows the file system is
        # case-insensitive, 'MyApp.cuda-proj' is the folder's project too
        if os.path.isfile(same):
            return same

        if len(projects) == 1:
            return os.path.join(fn, projects[0])

        if projects:
            projects.sort()
            res = dlg_menu(DMENU_LIST, projects,
                           caption=_('Choose project to open'),
                           clip=CLIP_MIDDLE)
            if res is None:
                # cancelled: the user still wanted the FOLDER open
                return ''
            return os.path.join(fn, projects[res])

        return ''

    def _open_folder_any(self, fn):
        """Shared "Open folder" flow (issue #6624): open the folder the
        "one folder" way (_open_folder_independent) — or, when the folder
        carries a .cuda-proj file, open THAT project instead (the folder
        is then a project, with its sessions); see _find_folder_project
        for which project that is. Used by "File - Open folder...",
        'cudatext <folder>' / the OS shell's "Open in CudaText" (via
        open_dir), and by the folder entries of the "Recent projects"
        list (via action_open_project)."""

        if not os.path.isdir(fn):
            print(_('Project Manager: folder not found: ') + fn)
            return

        #expand "." to fully qualified name
        fn = os.path.abspath(fn)

        if is_locked(fn):
            print(_('Project Manager: folder is locked: ') + fn)
            return

        self.init_panel()
        proj = self._find_folder_project(fn)
        if proj:
            # the folder carries a project: open it instead
            self.action_open_project(proj)
            return

        self._open_folder_independent(fn)

    def _open_folder_independent(self, fn):
        """The "one folder" open (issue #6624): `fn` becomes the single
        root node of the panel with NO project — a folder is just a
        folder, not a project and not a session. Nothing is created
        inside the folder (no .cuda-proj, no .cudatext/), and no session
        is closed or opened: the active external session (the default
        cuda-session, when no project was open) keeps owning the tabs. If
        a project is open, it is closed first by the normal "Close
        project" flow, so the panel shows only the new folder. The folder
        replaces any previously opened folder ("one folder" at a time)
        and is remembered for the next start (restored by on_start).
        Returns False when the user cancelled the closing of the current
        project."""

        self.init_panel()
        if self.project_file_path:
            if not self.action_close_project():
                # the user cancelled "Save modified tab?" — the project
                # stays open, the folder must not join its tree
                msg_status(_('Project close cancelled; folder not opened'))
                return False

        # reset to "no project" and add the single node: add_node saves
        # nothing with no project file, exactly the wanted state (the
        # folder node lives only in memory + the opened_folder option)
        # opened_folder must be set BEFORE add_node: add_node ends with
        # action_refresh, which builds the root caption from
        # get_project_name(), and that must already see the "one folder"
        # state ("Folder (No project)"), not a stale "(No project)"
        self.options['opened_folder'] = fn
        self.new_project()
        self.add_node(fn)
        # the store, not the options file, keeps the state keys now
        self._save_state()

        # the folder is one click away after it is closed: recent entries
        # that are directories open back as folders (see
        # action_open_project)
        self.add_recent(fn)

        # keep the plugin loading at the next start while a folder is
        # open (like an open project does); _update_on_start_subscription
        # saves the options, so opened_folder must be set first (it is,
        # above)
        self._update_on_start_subscription(True)

        self.do_unfold_first()
        app_proc(PROC_SIDEPANEL_ACTIVATE, self.title)
        msg_status(_('Folder opened: ') + '"' + collapse_filename(fn) + '"')
        return True

    def new_project_open_dir(self):
        """CudaText's "File - Open folder..." command (the core calls this
        method by name, it is not in this plugin's own menus): pick a
        folder and open it — the "one folder" way, see _open_folder_any.
        The old behavior (creating a project file inside the picked
        folder) is gone: issue #6624."""

        fn = dlg_dir("")
        if fn is None: return

        self._open_folder_any(fn)

    def open_dir(self, dirname, new_proj=False):
        """Called by CudaText itself (the core calls this method by name,
        it is not in this plugin's own menus). Two sources, told apart by
        the core's flag:
        - new_proj=True: the command line ('cudatext <folder>', the OS
          shell's "Open in CudaText") — always the "one folder" open of
          _open_folder_any (the core passes True for the first folder
          argument only).
        - new_proj=False: a folder dragged from the OS file manager and
          dropped onto the editor (and the 2nd+ folders of one command
          line, where no project can be open anymore): with a project
          open, the folder is ADDED to that project (the old drag&drop
          behavior, which was correct); with no project open, the "one
          folder" open, which replaces a previously opened folder."""

        if not new_proj and self.project_file_path:
            # drag&drop with a project open: add the folder to the
            # project, like before (issue #6624 only rejects the
            # project-creating open, not this)
            if not os.path.isdir(dirname):
                print(_('Project Manager: folder not found: ') + dirname)
                return

            #expand "." to fully qualified name
            dirname = os.path.abspath(dirname)

            if is_locked(dirname):
                print(_('Project Manager: folder is locked: ') + dirname)
                return

            self.init_panel()
            self.add_node(dirname)
            app_proc(PROC_SIDEPANEL_ACTIVATE, self.title)
            return

        self._open_folder_any(dirname)

    def on_open_pre(self, ed_self, filename):
        if filename.endswith(PROJECT_EXTENSION):
            self.init_panel()
            self.action_open_project(filename)
            return False #block opening

    def on_exit(self, ed_self):
        # save the favorites window size now: a window still open at
        # the app exit never runs its on_close, so its last size would
        # be lost for the next start (intentional silence: saving must
        # never break the exit flow)
        try:
            _favorites.save_window_state()
        except Exception as e:
            log_error('Project Manager: cannot save the favorites '
                      'window state on exit: ' + str(e))
        # label the backups made by the exit saves -- this one, and the
        # app's own session save which runs right after on_exit (the core
        # fires OnExit first, then DoOps_SaveHistory saves the session) --
        # instead of the default 'by timer'
        self._backup_cause = 'on exit'
        # stop the background filter scan and its progress timer: no
        # dialog/tree updates may run after this point
        self._filter_cancel_scan()
        # stop the auto-refresh timers as well (its worker only
        # touches the disk and can die out on its own; the timers
        # would fire into a closing panel)
        self._autorefresh_reset()
        # release the native folder watches too: the core's watcher
        # service outlives the plugins for a moment (it stops at
        # DirWatchAppStop), and a watch firing into a closing plugin
        # is noise (intentional silence: the exit flow must not
        # break on a stuck engine call)
        try:
            self._dirwatch_stop_all()
        except Exception:
            pass
        if self.project_file_path:
            self.action_save_project_as(self.project_file_path)
        else:
            # No project is loaded at exit: the plugin must not load at
            # the next CudaText start. It would only find a non-project
            # session in history.json and detach again. Remove the on_start
            # subscription from plugins.ini [events] — unless an "Open
            # folder" folder is open: on_start then restores it into the
            # panel at the next start (_update_on_start_subscription
            # keeps the key while opened_folder is set).
            self._update_on_start_subscription(False)

    def config(self):

        from .projman_dlg import dialog_config
        # dialog_config() MUTATES self.options in place on OK, so the
        # "before" values must be captured here
        old_icon_theme = self.options.get('icon_theme')
        if dialog_config(self.options):
            print(_('Project Manager: saving options'))
            self.save_options()

            # the dialog also edits the STATE key 'recent_projects'
            # (the "Recent projects" box): save_options() writes the
            # OPTIONS file only, and the state keys are not in the
            # class defaults, so they are dropped there by design -
            # write the state store too, or the edit would be lost at
            # the next start (the store would still hold the old list)
            self._save_state()

            # the watcher's watches follow the options right now
            # (arm, disarm, or re-interval) - not on the next
            # restart
            self._dirwatch_reconcile()

            # the column options of an open/hidden Favorites window
            # (the attachment columns) follow the saved file right now
            # - the window itself re-reads them on its next show too
            try:
                _favorites.apply_column_options()
            except Exception:
                log_error('Project Manager: cannot apply the '
                          'favorites columns')

            if self.h_dlg:
                # the two font-size options apply immediately; the
                # filter row grows/shrinks and everything below it
                # follows via the anchors
                self.apply_panel_fonts()
                dlg_proc(self.h_dlg, DLG_CTL_PROP_SET, name='bar', prop={
                    'vis': self.options.get('toolbar', True)
                    })
                button_proc(self.h_btn_sync, BTN_SET_VISIBLE, not self.options.get('always_sync', False))
                # a changed toolbar icon set applies immediately too (no
                # restart needed anymore)
                self.toolbar_icons_refresh()

            if self.tree:
                if self.options.get('icon_theme') != old_icon_theme:
                    # a changed file-type icon set refills the tree's
                    # imagelist in place and rebuilds the tree
                    self.tree_icons_reload()
                else:
                    # everything else the tree shows (sorting order,
                    # the ignore masks, the '.gitignore' rules,
                    # hidden files) applies right now too - a refresh
                    # keeps the folds + selection
                    self.action_refresh()

            # keep the on_start subscription in sync with the project
            # state (the hidden on_start option is not in the dialog; a
            # stale True in a hand-edited options file must not
            # re-subscribe the plugin with no project open)
            self._update_on_start_subscription(bool(self.project_file_path))

    def _forget_opened_folder(self):
        """Drop the remembered "one folder" state (issue #6624): a project
        just became open (the folder's node now lives in the project
        file), or the folder was closed/removed. Cheap no-op when nothing
        is remembered, so the frequent callers (every project open/save)
        cost nothing."""
        if self.options.get('opened_folder'):
            self.options['opened_folder'] = ''
            # the root caption ("Folder (No project)") must drop to
            # "(No project)" right here: not every caller runs a full
            # action_refresh afterwards ("Stop tracking" removes the
            # node with a single TREE_ITEM_DELETE)
            self._update_root_caption()
            self._save_state()

    def _forget_opened_folder_if_removed(self):
        """After root nodes were removed from the tree: when the
        remembered "one folder" folder is not among the nodes anymore
        ("Stop tracking this folder", "Clean up missing paths"), forget
        it — or the next start would re-add a folder the user just
        removed from the panel."""
        if self.project_file_path:
            return
        fn = self.options.get('opened_folder', '')
        if fn and not any(path_equals(fn, n) for n in self.project['nodes']):
            self._forget_opened_folder()
            self._update_on_start_subscription(False)

    def _update_on_start_subscription(self, loaded):
        """Keep the on_start subscription in plugins.ini [events] in sync
        with whether a project is loaded or an "Open folder" folder is
        open. CudaText loads this plugin at start ONLY to restore an open
        project's session or the opened folder (the lazy '~' events of
        install.inf still work and load it on demand), so plugins.ini
        must not keep a stale on_start key.

        The key is subscribed by every project open/create/save (they set
        options['on_start']=True and call save_events) and by the "one
        folder" open (which remembers the folder for on_start). This
        method is the single unsubscribe point, called on EVERY path that
        ends with no project: "Close project", the on_start detach
        branches (foreign or plain session restored at start), the
        external-session-switch close in on_state, and on_exit with no
        project. With no project and no folder open the plugin then never
        loads at the next CudaText start.

        The hidden on_start option is set off, which makes save_events()
        delete the plugins.ini key, and the option file records it too."""
        self.options['on_start'] = bool(loaded) or bool(self.options.get('opened_folder'))
        self.save_events()
        self.save_options()

    def save_events(self):
        # The on_start event is subscribed via plugins.ini (in addition
        # to the lazy '~' events of install.inf). CudaText loads this
        # plugin on start only when on_start is subscribed here, so
        # users who don't use Project Manager get a fast start: the
        # plugin is not loaded at all.
        ev = []

        if self.options.get('on_start', False):
            ev.append('on_start')

        # save events to plugins.ini [events], they work additionally to install.inf events
        if ev:
            ini_write('plugins.ini', 'events', 'cuda_project_man', ','.join(ev))
        else:
            ini_proc(INI_DELETE_KEY, 'plugins.ini', 'events', 'cuda_project_man')

    @_with_backup_cause('on project save')
    def config_proj(self):
        """'Project properties...' menu command: the dialog edits the
        OPEN project's options (root captions, ignore masks, the
        project-specific options live in the project file). No project
        open: does nothing but the status hint - with only the 'Open
        folder' state there is no project to edit (greyed out in the
        menus the same way)."""
        if not self.project_file_path:
            msg_status(_('No project is loaded to edit. Create or open a project first'))
            return

        from .projman_dlg import dialog_proj_prop
        if dialog_proj_prop(
                self.project,
                option_font_size(self.options.get('edit_font_size'))):
            self.update_global_data()
            if self.project_file_path:
                self.action_save_project_as(self.project_file_path)

    def _gitignore_snapshot(self):
        """[(root, files masks, dirs masks), ...] of the project's
        FOLDER root nodes - the 'gitignore' option (the request: read
        the '.gitignore' of the NODE ROOTS only, never of a nested
        folder). [] when the option is off or no root carries a usable
        '.gitignore' (a FILE root node contributes nothing: its
        '<root>/.gitignore' cannot exist and the open below fails).
        The masks hide files/folders exactly like the 'no_files'/
        'no_dirs' options do (base-name fnmatch, see
        parse_gitignore_lines).

        The READ is asked for exactly WHEN A REFRESH HAPPENS, and
        nowhere else: a scan start (the masks decide which rows
        exist - a diff against a snapshot computed with different
        masks would be wrong), a filter search, the lazy fallback
        refill. The plugin has NO periodic asker and NO time-based
        short-circuit at all (an earlier revision kept a 1-second
        stamp, which both invited reading it as a timer and could
        serve one refresh round the previous round's masks); every
        ask stats each root's '.gitignore' once (one metadata
        syscall - the callers hoist the ask out of their per-node
        loops, so one refresh round costs one stat per root) and
        READS + PARSES the file only when its (mtime_ns, size)
        changed on disk, the project's roots changed, or it was
        never read. The APPLY still runs on every scan - against
        the cached parse, which is pure in-memory string work per
        entry."""
        if not self.options.get('gitignore', False):
            return []
        roots = tuple(str(n) for n in self.project.get('nodes', []) or [])
        ckey, snapshot, per_root = self._gitignore_cache
        if ckey != roots:
            # a different project (or the first ask): the per-root
            # parse cache belongs to other folders - start clean
            per_root = {}
        snapshot = []
        for root in roots:
            gi = os.path.join(root, '.gitignore')
            try:
                st = os.stat(gi)
                skey = (st.st_mtime_ns, st.st_size)
            except OSError:
                # no '.gitignore' (or an unreadable path): the root
                # contributes no masks, and a cached parse of a file
                # which existed a moment ago must not survive
                per_root.pop(root, None)
                continue
            got = per_root.get(root)
            if got is not None and got[0] == skey:
                fm, dm = got[1], got[2]
            else:
                # the file is new or changed on disk: read + parse it
                try:
                    with open(gi, encoding='utf8',
                              errors='replace') as fin:
                        fm, dm = parse_gitignore_lines(fin.read())
                # intentional silence: unreadable, or a foreign
                # encoding - the root contributes no masks
                except OSError:
                    per_root.pop(root, None)
                    continue
                per_root[root] = (skey, fm, dm)
            if fm or dm:
                snapshot.append((root, fm, dm))
        self._gitignore_cache = (roots, snapshot, per_root)
        return snapshot

    def is_filename_ignored(self, fn, is_dir, gi=None):
        if is_dir:
            msk = self.options.get("no_dirs", "")
        else:
            msk = self.options.get("no_files", "")
        if msk and is_mask_listed(os.path.basename(fn), msk):
            return True
        # the 'gitignore' option: the '.gitignore' masks of every root
        # node owning fn (level-1 folder nodes only - a nested
        # folder's '.gitignore' is never read). `gi` is the caller's
        # pre-fetched _gitignore_snapshot() - the per-node loops pass
        # it so one refresh round asks (and stats) once, not per node
        if self.options.get('gitignore', False):
            if gi is None:
                gi = self._gitignore_snapshot()
            fm, dm = gitignore_masks_for(fn, gi)
            msk = dm if is_dir else fm
            if msk and is_mask_listed(os.path.basename(fn), msk):
                return True
        return False

    def is_opened_project_file(self, fn):
        """True when 'fn' is the .cuda-proj file of the currently
        opened project: that file never shows in the tree (issue
        #6696) - clicking it could not open it for editing anyway,
        it is managed by the 'Project file' menu."""
        p = self.project_file_path
        return bool(p) and path_equals(str(p), str(fn))

    def on_start(self, ed_self):
        # on_start is subscribed via plugins.ini, so it only runs when the
        # plugin was loaded on start, i.e. when a project or an "Open
        # folder" folder was open on the previous run. Auto-open the most
        # recent project, but only if CudaText is restoring that project's
        # session (detected via history.json). If history.json points at a
        # different session, detach silently to avoid overwriting it. The
        # "one folder" restore runs at the end, see below.
        and_activate = self.options.get("on_start_activate", False)
        self.init_panel(and_activate)

        items = self.options.get("recent_projects", [])
        if items:
            # Read history.json to see which session CudaText is loading.
            # The "session" key is "project_path|/sessions/name" for a
            # project session, or a plain filename (e.g. default.cuda-session)
            # for a non-project session.
            history_path = os.path.join(app_path(APP_DIR_SETTINGS), 'history.json')
            sess_ptr = ''
            try:
                with open(history_path, encoding='utf8') as f:
                    hist = json.load(f)
                sess_ptr = hist.get('session' + OS_SUFFIX, '')
            # intentional silence: CudaText's own history file - missing
            # on a fresh install, its format is not ours to validate
            except (OSError, ValueError):
                pass

            # "Restore session" (ui_reopen_session) off in user.json: the
            # app restores NO session at start and leaves history.json's
            # "session" key empty - or a STALE pointer from before the
            # option was switched off (the key was last written while the
            # option was still on). The pointer check below can never
            # match in the first case and must not be trusted in the
            # second, so decide by the OPTION, not by the pointer. The
            # project still comes back, but with NO session at all: the
            # user turned sessions off, the plugin must not load one
            # (load_session=None also creates no 'session1' and touches
            # no tab - the editor stays exactly as CudaText left it).
            # The on_state handler keeps this project open against the
            # app's "none" session, which the app's own startup session
            # init (running AFTER on_start, FormShow order) sets then.
            if _session_restore_disabled():
                if os.path.isfile(str(items[0])):
                    self.action_open_project(str(items[0]), load_session=None)
                else:
                    # a "one folder" folder entry, or a dead path: no
                    # project to restore. Detach like the branches below
                    # (the subscription stays while an "Open folder"
                    # folder is remembered - the folder restore at the
                    # end of on_start needs it); a dead project path is
                    # reported the same way as in the pointer-matching
                    # branch.
                    if not os.path.isdir(str(items[0])):
                        msg_status(_("Project file not found: ") +
                                   collapse_filename(str(items[0])))
                    self._close_project_silent()
                    self._update_on_start_subscription(False)
            elif sess_ptr and '|' in sess_ptr:
                # history.json stores the pointer of a session file located
                # in the settings dir WITHOUT its directory part (the app's
                # AppSessionName_ForHistoryFile strips the settings dir), so
                # 'sw.cuda-proj|/sessions/sw' means the project
                # '<settings>/sw.cuda-proj'. Resolve it before comparing,
                # or the comparison below never matches such projects and
                # the project is detached on every restart (issue #6591).
                sess_ptr = resolve_session_pointer(sess_ptr)
                proj_in_hist = sess_ptr.split('|', 1)[0]
                if same_path(proj_in_hist, items[0]):
                    if os.path.isfile(items[0]):
                        # CudaText is loading this project's session — let it
                        # proceed, just load the project metadata (no session
                        # save/close/load, which would prompt for modified tabs).
                        # CudaText restores the last used session itself; only
                        # record it in the project file as "last_session".
                        self.action_open_project(items[0], load_session=False)
                        self._remember_last_session(sess_ptr)
                    else:
                        # the project file is gone (deleted/renamed while
                        # CudaText was closed): nothing is opened or added.
                        # Detach too: the plugin must not load at every
                        # next start just to find the file dead again
                        # (report for issue #6624)
                        msg_status(_("Project file not found: ") +
                                   collapse_filename(items[0]))
                        self._update_on_start_subscription(False)
                else:
                    # CudaText is loading a session that belongs to a
                    # DIFFERENT project. This happens if history.json was
                    # changed manually after CudaText was closed. Close the
                    # project silently (no tab closing, no DEF_SES load)
                    # so the foreign session's tabs stay open and the
                    # project's session isn't overwritten.
                    self._close_project_silent()
                    # No project is in use now — also drop the on_start
                    # subscription (unless an "Open folder" folder is
                    # open, which on_start restores), so the next start
                    # doesn't load the plugin just to detach again.
                    self._update_on_start_subscription(False)
            else:
                # No project session in history.json (either empty or a
                # plain session like default.cuda-session). Don't auto-open
                # the project — let the foreign/default session stand.
                self._close_project_silent()
                # No project is in use now — also drop the on_start
                # subscription (unless an "Open folder" folder is open,
                # which on_start restores), so the next start doesn't load
                # the plugin just to detach again.
                self._update_on_start_subscription(False)

        # "one folder" restore (issue #6624): no project was restored
        # above (history.json carried a plain session, or a foreign
        # project's session, or the recent list is empty — a user who
        # only ever opens folders has no recent projects), so if a folder
        # was open at exit, bring it back into the panel. It is only tree
        # state: the app itself has restored the external session, and
        # the folder deliberately owns no session of its own.
        fn = self.options.get('opened_folder', '')
        if fn and not self.project_file_path:
            # isabs: a restored folder is always absolute; a relative
            # leftover ('.' from a buggy value) is not a folder to open -
            # the else branch forgets it, the options file self-heals
            if os.path.isdir(fn) and os.path.isabs(fn):
                self.new_project()
                self.add_node(fn)
                self.do_unfold_first()
                # the subscription stays on: the folder must restore
                # again at the next start (the _update_on_start_subscription
                # calls above kept it while opened_folder is set)
            else:
                # the folder is gone (deleted, renamed, unplugged drive):
                # forget it, and drop the on_start subscription with it
                self.options['opened_folder'] = ''
                self._save_state()
                self._update_on_start_subscription(False)

    def enum_all(self, callback):
        """
        Enum for all items.
        Until callback gets false.
        """
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if items:
            return self.enum_subitems(items[0]['id'], callback)

    def enum_subitems(self, item, callback):
        """
        Callback for all subitems of given item.
        Until callback gets false.
        """
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, item)
        if items:
            for i in items:
                subitem = i['id']
                fn = i.get('data', '')
                if not callback(fn, subitem):
                    return False
                if not self.enum_subitems(subitem, callback):
                    return False
        return True


    def enum_all_getfolds(self, unfolds):
        # no panel yet: no unfolded items to collect
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if items:
            return self.enum_subitems_getfolds(items[0]['id'], unfolds)

    def enum_subitems_getfolds(self, item, unfolds):
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, item)
        if items:
            for i in items:
                if i['sub_items']:
                    id = i['id']
                    prop = tree_proc(self.tree, TREE_ITEM_GET_PROPS, id)
                    if not prop['folded']:
                        fn = i.get('data', '')
                        if fn:
                            unfolds.append(fn)
                    self.enum_subitems_getfolds(id, unfolds)


    def enum_all_setfolds(self, unfolds):
        if not unfolds:
            return
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if items:
            return self.enum_subitems_setfolds(items[0]['id'], unfolds)

    def enum_subitems_setfolds(self, item, unfolds):
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, item)
        if items:
            for i in items:
                if i['sub_items']:
                    id = i['id']
                    fn = i.get('data', '')
                    if fn in unfolds:
                        # NO remove() from `unfolds`: the same path can
                        # sit in the tree TWICE now (a Favorites-
                        # section child next to the same project node)
                        # and every occurrence must be re-unfolded
                        tree_proc(self.tree, TREE_ITEM_UNFOLD, id)
                    #else:
                    #    tree_proc(self.tree, TREE_ITEM_FOLD, id)
                    self.enum_subitems_setfolds(id, unfolds)


    def enum_all_fn(self, filename, and_open):
        """
        Enum for all items.
        Find 'filename', and focus its node.
        """
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if not items:
            return
        # issue #6681: a file/folder attached to the project sits in the
        # tree TWICE - as the top 'Favorites' section's child and as the
        # real node below. The REAL node must win: the project nodes are
        # walked first, and the 'Favorites' section is searched only as
        # the fallback (the path is a favorite and not in the project at
        # all, so the section's copy is its only node)
        if not self.enum_subitems_fn(items[0]['id'], filename, and_open):
            return False
        h_section = self._favorites_section_handle()
        if h_section is None:
            return True
        return self.enum_subitems_fn(h_section, filename, and_open)

    def enum_subitems_fn(self, item_src, filename, and_open):
        """
        Callback for all subitems of given item_src.
        When found 'filename', focus it and return False
        """
        def _need(dirpath):
            # data='' (the 'Favorites' section header, the project root)
            # must never look like a parent folder of an absolute
            # filename: on POSIX, filename.startswith(''+os.sep) is
            # filename.startswith('/'), True for EVERY absolute path,
            # so the section was walked into and its favorite copy of
            # the file got the selection before the real node - on
            # Windows startswith('\\') is False and the bug hid
            # (issue #6681)
            return bool(dirpath) and filename.startswith(dirpath+os.sep)

        prop_list = tree_proc(self.tree, TREE_ITEM_ENUM_EX, item_src) or []
        for prop in prop_list:
            fn = prop['data']
            is_dir = prop['sub_items']

            if is_dir:
                if _need(fn):
                    node = prop['id']
                    tree_proc(self.tree, TREE_ITEM_UNFOLD, node)
                    if not self.enum_subitems_fn(node, filename, and_open):
                        return False

            elif fn==filename:
                node = prop['id']
                tree_proc(self.tree, TREE_ITEM_SELECT, node)
                tree_proc(self.tree, TREE_ITEM_SHOW, node)
                if is_dir:
                    tree_proc(self.tree, TREE_ITEM_UNFOLD, node)
                if and_open:
                    _file_open(fn)
                return False

        return True


    def enum_all_sel(self, filename):
        """
        Enum for all items.
        Find 'filename', and select/show its node.
        """
        if not self.tree:
            return
        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, 0)
        if not items:
            return
        # issue #6681: like enum_all_fn, the real project node wins over
        # the 'Favorites' section's copy of the same path; the section is
        # searched only as the fallback
        if not self.enum_subitems_sel(items[0]['id'], filename):
            return False
        h_section = self._favorites_section_handle()
        if h_section is None:
            return True
        return self.enum_subitems_sel(h_section, filename)

    def enum_subitems_sel(self, item_src, filename):
        """
        Callback for all subitems of given item_src.
        When found 'filename', focus it and return False
        """

        prop_list = tree_proc(self.tree, TREE_ITEM_ENUM_EX, item_src) or []
        for prop in prop_list:
            fn = prop['data']
            is_dir = prop['sub_items']

            if is_dir:
                # issue #6681: never recurse into path-less nodes
                # (data=''): the 'Favorites' section header is such a
                # node, and its children are the favorites' copies of
                # nodes which (almost always) exist below as the real
                # project nodes - they must not shadow the real ones
                if not fn:
                    continue
                node = prop['id']
                if not self.enum_subitems_sel(node, filename):
                    return False

            elif fn==filename:
                node = prop['id']
                tree_proc(self.tree, TREE_ITEM_SELECT, node)
                tree_proc(self.tree, TREE_ITEM_SHOW, node)
                #print('enum_subitems_sel found node!')
                return False

        return True


    def menu_goto(self):
        """ Show menu-dialog with all files in project, and jump to chosen file """
        if not self.tree:
            msg_status(_('No project open'))
            return

        files = self.enum_all_files()
        if self.is_project_empty():
            msg_status(_('Project is empty'))
            return

        files.sort()
        for item in self.goto_history:
            if item in files:
                files.remove(item)
        files = self.goto_history + files
        files_nice = [os.path.basename(fn)+'\t'+collapse_filename(os.path.dirname(fn)) for fn in files]

        res = dlg_menu(DMENU_LIST_ALT+DMENU_NO_FULLFILTER, #fuzzy search is needed for users
                       files_nice,
                       caption=_('Go to file'),
                       clip=CLIP_MIDDLE
                       )
        if res is None:
            return
        fn = files[res]

        if fn in self.goto_history:
            self.goto_history.remove(fn)
        self.goto_history.insert(0, fn)

        and_open = self.options.get('goto_open', False) \
            or not app_proc(PROC_SHOW_SIDEPANEL_GET, '') \
            or app_proc(PROC_SIDEPANEL_GET, '')!='Project'
        self.jump_to_filename(fn, and_open)

    def jump_to_filename(self, filename, and_open=False):
        """ Find filename in entire project and focus its tree node """
        msg_status(_('Located in project: ') + '"' + collapse_filename(filename) + '"')
        return self.enum_all_fn(filename, and_open)

    def sync_to_ed(self):
        """ Jump to active editor file, if it's in project """
        if not self.tree:
            msg_status(_('No project open'))
            return

        # 'always sync' fires on EVERY tab switch; with neither a
        # project nor an "Open folder" folder loaded there is nothing
        # to sync to (the tree is just the empty untitled panel) - the
        # 'Not found in project' line would only spam the status bar
        # on every switch of the editor tabs. Silently skip instead.
        if not self.project_file_path and not self.options.get('opened_folder'):
            return

        fn = ed.get_prop(PROP_FN, '*')
        if fn:
            if self.jump_to_filename(fn): #gets False if found
                msg_status(_('Not found in project: ') + '"' + collapse_filename(fn) + '"')


    def tree_on_unfold(self, id_dlg, id_ctl, data='', info=''):
        # a filtered-tree rebuild is filling the levels itself: its own
        # programmatic unfolds must not delete/refill anything (the
        # rebuild already placed the correct rows)
        if self._filter_rebuilding:
            return
        info = self.get_info(data)
        path = self.get_location_by_index(data)
        # the RAW 'data' of the node: '' for the path-less containers
        # (the project anchor, the Favorites section header). It must
        # not be taken from str(path): Path('') str()s to '.', which
        # is truthy and would hide the container case below
        props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, data) \
            if data else None
        path_str = str(props.get('data', '')) if props else ''

        if not path.is_dir():
            # a DEAD node is never auto-removed: the user tracks the
            # folder/file explicitly, only "Stop tracking" removes a
            # root node. The node stays, marked with the red '!'
            # error icon - and its EXPANDED rows are cleared too (see
            # _node_mark_dead): a deleted folder must not keep
            # showing the children it had when it died. "Clean up
            # missing paths..." or "Stop tracking" is the explicit way
            # to remove it.
            self._node_mark_dead(data)
            # the level's rows are gone and the folder is dead: its
            # watch (if any) is dropped by the next reconcile - which
            # the debounce below schedules
            self._dirwatch_schedule()
            return

        if info.image != self.ICON_DIR:
            # a path-less container unfolded (the project anchor, the
            # Favorites section header - data=''): its subtree just
            # became visible, the reconcile must arm the levels which
            # the folded container kept unwatched (desired_folders
            # skips folded containers exactly like folded folders)
            if not path_str:
                self._dirwatch_schedule()
            return

        # auto-refresh: the level the expand is about to refill
        # is re-read from disk right here - drop this folder's cached
        # snapshot and start its TTL window, so a click right after an
        # expand does not re-scan the same folder (see
        # _autorefresh_on_unfold)
        self._autorefresh_on_unfold(data)

        items = tree_proc(self.tree, TREE_ITEM_ENUM_EX, data)
        if items:
            for item in items:
                tree_proc(self.tree, TREE_ITEM_DELETE, item['id'])

        if self.tree_filter:
            # the filter is active: remember the unfold (the repeating
            # live rebuilds of this search must keep the level visible
            # and growing), then refill the children LAZILY and cheaply
            # (from the scan's partial/finished index, or a single-level
            # name filter) - see _filter_refill_children. NEVER the
            # normal unfiltered refill (it would show everything), and
            # never a recursive re-scan of the subtree (that hung
            # CudaText on drive-sized folders while a search ran)
            if self._filter_expanded is None:
                self._filter_expanded = set()
            self._filter_expanded.add(str(path))
            self._filter_refill_children(data, str(path))
            return

        self.action_refresh_int(data) # call _int version, to avoid recursion
        # a new level just became visible (its rows are on screen
        # now): schedule the debounced watcher reconcile - bursts of
        # unfolds (a refresh restoring saved levels) collapse into
        # one reconcile
        self._dirwatch_schedule()

    def tree_on_fold(self, id_dlg, id_ctl, data='', info=''):
        """A tree node was COLLAPSED (the on_fold event - the engine
        fires it for the user's collapse AND for programmatic
        TREE_ITEM_FOLD, and its return value gates the fold; None
        allows it, exactly like tree_on_unfold's contract). A folded
        folder shows no rows: nothing watches it anymore - schedule
        the debounced reconcile which drops the stale watch. That is
        ALL the handler does on purpose: folding must stay cheap and
        can never block the gesture."""
        self._dirwatch_schedule()

    def tree_on_menu(self, id_dlg, id_ctl, data='', info=''):

        self.generate_context_menu()
        menu_proc(self.h_menu, MENU_SHOW, command='')


    def do_open_current_file(self, options, keep_panel_focus=True):
        """Open the file of the selected tree node. keep_panel_focus
        (issue #6441) splits the two open styles: True (single click,
        Space) - the focus STAYS on the file-list, so keyboard browsing
        continues in the tree; False (Enter, F4, double-click) - the
        editor keeps the focus the open gave it."""

        info = self.get_info(self.selected)
        if not info:
            return
        path = self.get_location_by_index(self.selected)
        if not path:
            return

        if info.image == self.ICON_DIR:
            tree_proc(self.tree, TREE_ITEM_UNFOLD if tree_proc(self.tree, TREE_ITEM_GET_PROPS, self.selected)['folded'] else TREE_ITEM_FOLD, self.selected)
            return
        elif info.image in [self.ICON_BAD, self._icon_bad_red_index(),
                            self.ICON_PROJ, self.ICON_FAV]:
            return

        if not os.path.isfile(str(path)):
            tree_proc(self.tree, TREE_ITEM_SET_ICON, self.selected, image_index=self.ICON_BAD)
            return

        open_def_ext = tuple(MASKS_ZIP.split(' ') + MASKS_BINARY.split(' ') + MASKS_AUDIO.split(' ') + MASKS_VIDEO.split(' '))
        if info.caption.endswith(open_def_ext):
            self.action_open_def()
            return

        # multi-selection (Ctrl/Shift click): open EVERY selected file
        # - folders and dead nodes are skipped (the focused node's fold
        # state was already toggled by the click/Enter above for the
        # single case; with several items, toggling makes no sense)
        handles = self.selected_handles()
        if len(handles) > 1:
            opened_n = 0
            for h in handles:
                info_h = self.get_info(h)
                path_h = self.get_location_by_index(h)
                if (not info_h) or (not path_h) \
                        or info_h.image in (self.ICON_DIR, self.ICON_BAD,
                                            self._icon_bad_red_index(),
                                            self.ICON_PROJ):
                    continue
                s_loc = str(path_h)
                if s_loc.startswith('.'):
                    continue
                if not os.path.isfile(s_loc):
                    tree_proc(self.tree, TREE_ITEM_SET_ICON, h,
                              image_index=self.ICON_BAD)
                    continue
                if info_h.caption.endswith(open_def_ext):
                    # zip/media: hand it to the OS default application
                    self._open_def_one(s_loc)
                    continue
                _file_open(s_loc, options=options)
                opened_n += 1
            if keep_panel_focus:
                dlg_proc(self.h_dlg, DLG_FOCUS)
                dlg_proc(self.h_dlg, DLG_CTL_FOCUS, name='tree')
            if opened_n:
                msg_status(_('Opened: ') + str(opened_n))
            return

        _file_open(str(path), options=options)

        if keep_panel_focus:
            # avoid stealing focus by editor: give the focus back to the
            # panel form, then to the TREE itself (the file-list) - the
            # form-level focus alone restores whatever control had it
            # last, which is not always the tree (e.g. after the filter
            # field was used)
            dlg_proc(self.h_dlg, DLG_FOCUS)
            dlg_proc(self.h_dlg, DLG_CTL_FOCUS, name='tree')


    def get_open_options(self):

        s = '/preview' if self.options.get('preview', True) else ''
        s += ' /nozip /nontext-view-text'
        return s

    def _tree_click_item(self, data):
        """Node handle under the click position given in the event data
        (on_click/on_click_dbl pass a tuple (x, y) with tree client
        coordinates), or None when the click hit no node at all — LCL fires
        OnClick/OnDblClick for ANY left press+release inside the tree
        control, also for clicks on the empty area (below the items, the
        panel's margin), and such a click does NOT change the tree
        selection: acting on self.selected there would fold/unfold (or
        open, or re-base the 'current folder' of) a node which was not
        clicked.
        Returns False when the click position cannot be read from the
        event data (unexpected data): callers then fall back to the legacy
        behavior of acting on the selected node."""
        if not isinstance(data, (tuple, list)) or len(data) != 2:
            return False
        try:
            x = int(data[0])
            y = int(data[1])
        except (TypeError, ValueError):
            return False
        return tree_proc(self.tree, TREE_FIND_BY_COORD, 0, -1,
                         '{},{}'.format(x, y))

    def _tree_click_skips_node(self, item):
        """True when a click which hit the node `item` must NOT act on the
        selected node (used by tree_on_click/tree_on_click_dbl):

        - the hit node is not the selected one: this happens when the
          click landed on a node's fold +/- sign — LCL toggles that node
          right on mouse-down and does NOT select it, so the still-selected
          node was not clicked at all;

        - the hit node IS the selected one, but its folded state changed
          since the mouse-down (see _tree_press_folded): the click landed
          on that node's fold +/- sign and LCL already toggled it — acting
          here would toggle it a second time (the fold would visibly stay
          unchanged)."""
        if item != self.selected:
            return True
        press = self._tree_press_folded
        if press and press[0] == item:
            props = tree_proc(self.tree, TREE_ITEM_GET_PROPS, item)
            if props and props.get('folded') != press[1]:
                return True
        return False

    def tree_on_click(self, id_dlg, id_ctl, data='', info=''):

        # a mouse click moves the selection: restart the type-ahead
        self._ta_buf = ''

        # a drag gesture in the tree just ended on this mouse-up: LCL fires
        # OnClick even after a drag inside a control (and before OnMouseUp),
        # don't let it open the dropped-on node
        if self._tree_suppress_click:
            self._tree_suppress_click = False
            return

        # Ctrl/Shift were held: LCL just toggled/extended the
        # multi-selection - the click must NOT open the file (nor change
        # the current folder): the user is selecting, not activating
        if ('c' in self._tree_press_state) or ('s' in self._tree_press_state):
            return

        # LCL fires OnClick for every left press+release inside the tree,
        # even when the click hit no node (the empty area below the items,
        # a fold +/- sign): such a click doesn't change the selection, so
        # don't act on the still-selected node — folding/unfolding (and
        # file opening) must only happen for a click on the node itself
        item = self._tree_click_item(data)
        if item is None:
            return

        # auto-refresh (see projman_autorefresh): the folder under
        # the CLICK is re-scanned - the agreed #6721 behavior. Runs after
        # the drag/multi-select guards above, so a Ctrl/Shift click and a
        # drag-release click never refresh anything; 'fresh' bypasses
        # the TTL because the user explicitly pointed at this node
        self._autorefresh_on_click(item)

        # set folder in project as current folder for Open/Save-as dialogs
        node = self.selected
        if not node: # may be from some OnClick events
            return
        s = str(self.get_location_by_index(node))
        if s and not s.startswith('.'): # skip parasitic '.' for project root node
            if os.path.isdir(s):
                app_proc(PROC_SET_FOLDER, s)
                self.cur_dir = s
            elif os.path.isfile(s):
                app_proc(PROC_SET_FOLDER, os.path.dirname(s))
                self.cur_dir = os.path.dirname(s)

        if self.options.get('d_click', False):
            return
        if item and self._tree_click_skips_node(item):
            # click was on a fold +/- sign (the node was already toggled by
            # LCL on mouse-down): don't toggle/open a node which was not
            # clicked with the intent of activating it
            return
        self.do_open_current_file(self.get_open_options())

    def tree_on_click_dbl(self, id_dlg, id_ctl, data='', info=''):

        # like in tree_on_click: a double-click which hit no node (the
        # empty area of the tree) must not act on the selected node
        item = self._tree_click_item(data)
        if item is None:
            return

        if not self.options.get('d_click', False):
            #turn off 'preview' tab kind on dbl-click
            ed.set_prop(PROP_PREVIEW, False)
            # a double-click always means "go to the editor" (issue
            # #6441, like Enter/F4): the first click of this very
            # double-click opened the file in preview and kept the
            # focus on the file-list, so the active editor IS that
            # file. Only FILE nodes: a folder node was not opened, and
            # its editor must not steal the focus
            info = self.get_info(item)
            if info and info.image not in (self.ICON_DIR,
                                           self.ICON_PROJ,
                                           self.ICON_BAD,
                                           self.ICON_FAV):
                ed.focus()
            return
        if item and self._tree_click_skips_node(item):
            return
        # 'open by double-click' mode: the open itself carries the
        # focus to the editor (keep_panel_focus=False, issue #6441)
        self.do_open_current_file(self.get_open_options(),
                                  keep_panel_focus=False)


    def set_imagelist_size(self, theme_name, imglist):
        """Size the given imagelist to the icon size encoded in the
        set folder's name ('<name>_<W>x<H>'), 8..64 px. Remembers
        WHICH list got sized: the toolbar's size feeds
        toolbar_apply_icon_spacing (the button widths), the tree's
        size feeds _favorites_section_icon (which star variant to
        load) - the two lists run at different sizes, the toolbar
        sets are all 16x16 while the tree follows the file-type icon
        set the user chose."""

        res = re.match(r'^\S+x(\d+)$', theme_name)
        if not res:
            return msg_box(_('Project Manager: bad icons folder name: "%s"') % theme_name, MB_OK+MB_ICONERROR)
        n = int(res.group(1))
        if not 8<=n<=64:
            return msg_box(_('Project Manager: bad icons size: "%s"') % theme_name, MB_OK+MB_ICONERROR)

        imagelist_proc(imglist, IMAGELIST_SET_SIZE, (n, n))
        if imglist == self.toolbar_imglist:
            #: the toolbar button widths are computed from this
            self._toolbar_icon_px = n
        else:
            #: the tree's icon size: the star of the Favorites section
            #: is picked in this size
            self._tree_icon_px = n

    def toolbar_icons_effective(self):
        """Icon set the toolbar actually uses. The 'toolbar_theme'
        option is either 'auto' (the default: the default icons colored
        for the current UI theme, issue #6632 - a 'black' theme gets the
        white set default_white_16x16, a 'white'/'grey' theme or an
        unknown category gets the black set default_16x16) or a FIXED
        icon folder used as-is, whatever the UI theme: feather_* and
        custom folders, and the two default sets too - only 'auto'
        follows the UI theme."""
        name = self.options.get('toolbar_theme', 'auto')
        if name == 'auto':
            if get_theme_category() == 'black':
                return ICONS_DEFAULT_WHITE
            return ICONS_DEFAULT
        return name

    def toolbar_icons_load(self, theme_name):
        """(Re)load the toolbar icons from icon set 'theme_name' (a
        folder of app/data/projtoolbaricons): clear the toolbar's
        imagelist, add every button's png again and point the buttons to
        their images. Used at panel init, and when the UI theme changes
        while a default set is configured (it re-colors itself for the
        new theme) or the option was changed in the options dialog."""
        dirname = os.path.join(app_path(APP_DIR_DATA), 'projtoolbaricons', theme_name)
        imagelist_proc(self.toolbar_imglist, IMAGELIST_DELETE_ALL)
        self.set_imagelist_size(theme_name, self.toolbar_imglist)
        for h_btn, fn_icon, _cmd in self._toolbar_icon_btns:
            fn = os.path.join(dirname, fn_icon)
            if not os.path.isfile(fn):
                # a 3rd-party icon set may lack a NEWER icon file (a
                # set saved before sessions.png/star.png existed):
                # fall back to the default set's copy of that icon, so
                # the button never ends up blank
                fn = os.path.join(app_path(APP_DIR_DATA),
                                  'projtoolbaricons', ICONS_DEFAULT, fn_icon)
            n = imagelist_proc(self.toolbar_imglist, IMAGELIST_ADD,
                               value=fn)
            if n is not None:
                button_proc(h_btn, BTN_SET_IMAGEINDEX, n)
        self._toolbar_icons_name = theme_name
        toolbar_proc(self.h_bar, TOOLBAR_UPDATE)
        # TOOLBAR_UPDATE just reset the button widths - re-apply the
        # spacing on top of them
        self.toolbar_apply_icon_spacing()

    def toolbar_apply_icon_spacing(self):
        """Set every toolbar icon button's width to
        icon size + 2xTOOLBAR_ICON_SPACING (scaled) - this REPLACES
        the toolbar's own default width (icon size + the theme's
        GapForAutoSize = 8 px per button): smaller values TIGHTEN the
        buttons (the factory panel width fits all 7 icons in one line
        again), larger ones give them more air. An icon-only button
        CENTERS its icon (ATFlatControls paints it at
        (width-icon)/2), so the width shows as an even gap on both
        sides of every icon; the width never goes below the icon
        size, so the icons are never clipped.

        MUST run AFTER every toolbar_proc(TOOLBAR_UPDATE) (and after
        TOOLBAR_SET_WRAP, which also relayouts): the toolbar's
        UpdateControls recomputes every icon-only button's width from
        the image size + the theme gap, discarding any width set
        before. Nothing else touches the widths - a later toolbar
        resize only re-anchors the buttons, keeping their sizes."""
        if not self.h_bar or not self._toolbar_icon_btns:
            return
        # _ui_scale() never raises (it falls back to 1.0 internally)
        # and the int() calls on our own constants cannot fail
        scale = _favorites._ui_scale()
        icon = int(getattr(self, '_toolbar_icon_px', 16) * scale) or 16
        gap = max(0, int(round(TOOLBAR_ICON_SPACING * scale)))
        w = icon + 2 * gap
        for h_btn, _fn_icon, _cmd in self._toolbar_icon_btns:
            try:
                button_proc(h_btn, BTN_SET_WIDTH, w)
            except Exception:
                log_error('Project Manager: cannot set '
                          'the toolbar icon width')

    def toolbar_icons_refresh(self):
        """Make the toolbar icons match the current UI theme and options:
        reload the icon set when the effective one differs from the
        loaded one (only a default set can differ - custom sets do not
        depend on the theme)."""
        if not self.h_bar:
            return
        theme_name = self.toolbar_icons_effective()
        if theme_name != self._toolbar_icons_name:
            self.toolbar_icons_load(theme_name)

    def _icon_bad_red_index(self):
        """Image index of the RED '!' error icon (the dead-node
        marker): a red face with a white exclamation - an alert, not
        a delete cross (the old X read as 'delete me'). DRAWN at the
        imagelist's CURRENT size (the chosen file-type icon set's
        16..64 px): a bitmap generated at one size and stretched to
        another is the pixelated icon the bigger sets used to show.
        Generated ONCE into the settings folder as a small PNG (pure
        stdlib: zlib + struct - no Pillow dependency), then loaded
        into the tree imagelist like any theme icon; the cache dies
        with every imagelist refill (tree_icons_reload resets it, the
        dead nodes re-mark on the next refresh). Any failure falls
        back to the plain _bad index (the marker still works, only
        less loud)."""
        if self._icon_bad_red is not None:
            return self._icon_bad_red
        try:
            import zlib
            import struct
            import uuid
            # drawn at the imagelist's CURRENT size (the file-type icon
            # set the user chose - 16..64 px): a 16px bitmap stretched
            # onto a 64px list is exactly the pixelated mess the plain
            # X used to be; drawing at the native size stays crisp
            size = int(getattr(self, '_tree_icon_px', 16) or 16)
            if not 8 <= size <= 128:
                size = 16
            red = (0xC3, 0x2D, 0x36)     # dark red, readable on light+dark
            white = (255, 255, 255)
            px = [[red for _ in range(size)] for _ in range(size)]
            # a white '!' across the face, drawn like a real
            # exclamation: a ROUND dot, and a bar that TAPERS (its
            # widest at the top, narrower toward the bottom) with a
            # ROUNDED top cap and rounded bottom corners. Everything
            # is computed on a unit grid and sampled with 2x2
            # subsampling per pixel (4 samples), so the edges come
            # out antialiased at every icon size - and the glyph is
            # generated AT the imagelist's size, so nothing is ever
            # stretched (the pixelation the old fixed 16px bitmap had
            # on a 64px set)
            def cov_dot(x, y):
                """Coverage of the dot at (x, y), unit coords 0..1:
                a disk of radius 0.09 at (0.5, 0.78)."""
                dx = x - 0.5
                dy = y - 0.78
                r2 = dx * dx + dy * dy
                r = 0.09
                # 1 inside, falls to 0 over one pixel of the edge
                edge = 1.0 / size
                d = (r - (r2 ** 0.5)) / edge
                return max(0.0, min(1.0, 0.5 + d))

            def cov_bar(x, y):
                """Coverage of the bar at (x, y), unit coords 0..1.
                The bar runs from y=0.22 to y=0.60, centered at
                x=0.5, its HALF-WIDTH tapering linearly from 0.085
                at the top to 0.055 at the bottom. The top gets a
                rounded cap (an added disk of the top radius at the
                top center), the bottom corners are rounded by the
                same radial fall-off used for the edges."""
                if not 0.22 <= y <= 0.60:
                    return 0.0
                t = (y - 0.22) / (0.60 - 0.22)
                half = 0.085 - t * 0.030
                # distance outside the slab, in pixels of THIS icon
                edge = 1.0 / size
                dx = (abs(x - 0.5) - half) / edge
                cov = max(0.0, min(1.0, 0.5 - dx))
                # the rounded top cap: a disk of radius `half` at
                # (0.5, 0.22) ORs onto the coverage (the slab alone
                # would start with square corners)
                rdx = x - 0.5
                rdy = y - 0.22
                rr = (rdx * rdx + rdy * rdy) ** 0.5
                d_cap = (half - rr) / edge
                cov = max(cov, max(0.0, min(1.0, 0.5 + d_cap)))
                # the rounded bottom: the last `round` of the bar
                # blends out - a disk of the BOTTOM half-width at
                # (0.5, 0.60) caps the slab's end the same way
                rdx = x - 0.5
                rdy = y - 0.60
                rr = (rdx * rdx + rdy * rdy) ** 0.5
                d_bot = (0.055 - rr) / edge
                cov = max(cov, max(0.0, min(1.0, 0.5 + d_bot)))
                return cov

            def blend(cov, a, b):
                return tuple(int(round(a[k] * (1 - cov) + b[k] * cov))
                             for k in range(3))

            # 2x2 subsampling: 4 samples per pixel, the average is
            # the pixel's coverage - smooth edges at 16px already
            for y in range(size):
                for x in range(size):
                    cov = 0.0
                    for sx in (0.25, 0.75):
                        for sy in (0.25, 0.75):
                            ux = (x + sx) / size
                            uy = (y + sy) / size
                            cov += cov_bar(ux, uy) + cov_dot(ux, uy)
                    cov = min(1.0, cov / 4.0)
                    if cov > 0.02:
                        px[y][x] = blend(cov, red, white)
            raw = b''.join(b'\x00' + b''.join(bytes(p) for p in row)
                           for row in px)
            def chunk(tag, data):
                c = struct.pack('>I', len(data)) + tag + data
                return c + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
            ihdr = struct.pack('>IIBBBBB', size, size, 8, 2, 0, 0, 0)
            png = (b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', ihdr)
                   + chunk(b'IDAT', zlib.compress(raw, 9))
                   + chunk(b'IEND', b''))
            fn = os.path.join(app_path(APP_DIR_SETTINGS),
                              'projman_icon_bad_red_%dx%d.png' % (size, size))
            with open(fn, 'wb') as f:
                f.write(png)
            n = imagelist_proc(self.tree_imglist, IMAGELIST_ADD, value=fn)
            self._icon_bad_red = n if n is not None else self.ICON_BAD
        except Exception:
            log_error('Project Manager: cannot build the red error icon')
            self._icon_bad_red = self.ICON_BAD
        return self._icon_bad_red

    def icon_init(self):

        self.icon_theme = self.options.get('icon_theme', 'vscode_16x16')
        self.set_imagelist_size(self.icon_theme, self.tree_imglist)

        self.icon_dir = os.path.join(app_path(APP_DIR_DATA), 'filetypeicons', self.icon_theme)
        if not os.path.isdir(self.icon_dir):
            self.icon_dir = os.path.join(app_path(APP_DIR_DATA), 'filetypeicons', 'vscode_16x16')

        self.icon_json = os.path.join(self.icon_dir, 'icons.json')
        self.icon_json_dict = json.loads(open(self.icon_json, encoding='utf8').read())
        self.icon_indexes = {}

    def _tree_icon_constants(self):
        """Fetch the special tree icons' image indexes (the project
        root, a folder, the error marker, the generic file types, the
        Favorites section) into self.ICON_* attributes. Runs at panel
        init AND from
        tree_icons_reload() - the indexes change with every imagelist
        refill (IMAGELIST_DELETE_ALL restarts them at 0)."""
        self.ICON_ALL = self.icon_get('_')
        self.ICON_DIR = self.icon_get('_dir')
        self.ICON_PROJ = self.icon_get('_proj')
        self.ICON_BAD = self.icon_get('_bad')
        self.ICON_ZIP = self.icon_get('_zip')
        self.ICON_BIN = self.icon_get('_bin')
        self.ICON_IMG = self.icon_get('_img')
        self.ICON_TEXT = self.icon_get('_text')
        self.ICON_AUDIO = self.icon_get('_audio')
        self.ICON_VIDEO = self.icon_get('_video')
        self.ICON_FAV = self._favorites_section_icon()

    def _favorites_section_icon(self):
        """Image index of the tree's 'Favorites' section: the SAME
        star the toolbar's Favorites button wears, from the effective
        toolbar icon set (it follows the UI theme - black glyphs on a
        light theme, white on a dark one; the filetype icon sets have
        no star). Loaded into the TREE imagelist here, not via
        icon_get: the star is not part of a filetypeicons theme.

        SIZED to the tree's own icon size (self._tree_icon_px, parsed
        from the filetype icon set's folder name by
        set_imagelist_size): the toolbar star pngs are 16x16, but the
        tree imagelist runs at the file-type set's size - a 16px star
        stretched up to a 64px set is the blurred Favorites section
        icon. Each toolbar set therefore ships the star at
        16/24/32/48/64 (star.png is the 16, star_24/32/48/64.png are
        the rest, the same Font Awesome star rendered for the bigger
        tree sizes) and the one closest to the tree's size is loaded
        - an exact size matches 1:1, a near miss is still a small
        crisp resample, not a 4x stretch. Fallbacks: the default set's
        star of the same size, then the generic file icon. Re-run by
        _tree_icon_constants on every imagelist refill - the index
        changes with every refill."""
        px = getattr(self, '_tree_icon_px', 16)
        tried = []
        for name in (self.toolbar_icons_effective(), ICONS_DEFAULT):
            if name in tried:
                continue
            tried.append(name)
            fn = self._star_png_for(name, px)
            if fn:
                n = imagelist_proc(self.tree_imglist, IMAGELIST_ADD, value=fn)
                if n is not None:
                    return n
        return self.ICON_TEXT

    def _star_png_for(self, set_name, px):
        """The star png of the toolbar icon set `set_name` closest to
        the tree's icon size `px` (see _favorites_section_icon), or
        None when the set has no star at all. star.png is the native
        16px one, star_24/32/48/64.png the bigger renders. The
        closest size wins; a tie between a smaller and a bigger
        variant takes the BIGGER one (a slightly big icon downscaled
        stays crisp, a small one upscaled blurs)."""
        dirname = os.path.join(app_path(APP_DIR_DATA), 'projtoolbaricons',
                               set_name)
        best = None
        for size, fname in ((16, 'star.png'), (24, 'star_24.png'),
                            (32, 'star_32.png'), (48, 'star_48.png'),
                            (64, 'star_64.png')):
            if not os.path.isfile(os.path.join(dirname, fname)):
                continue
            # nearest distance wins; at a TIE a size >= px (second
            # item False) beats a smaller one: a slightly big icon
            # downscaled stays crisp, a small one upscaled blurs
            key = (abs(size - px), size < px)
            if best is None or key < best[0]:
                best = (key, os.path.join(dirname, fname))
        return best[1] if best else None

    def tree_icons_reload(self):
        """File-type icon theme changed in the options: refill the
        tree's imagelist IN PLACE - clear it (IMAGELIST_DELETE_ALL),
        re-read the new set (icon_init re-reads the option, the icons
        .json and resets the ext->index cache), re-fetch the special
        icons' indexes - and rebuild the tree, which re-assigns every
        node's icon. No CudaText restart needed anymore (the option
        used to be marked "(*)" for that)."""
        if not self.tree:
            return
        try:
            imagelist_proc(self.tree_imglist, IMAGELIST_DELETE_ALL)
            # every index cache dies with the cleared imagelist:
            # - the red '!' error icon's (built into the OLD list)
            # - the FILE-NAME icon cache (_icon_cache: (name, is_dir,
            #   locked) -> index, see _node_icon). Its stale values
            #   are the wrong-icons bug: the refill RESTARTS the
            #   indexes at 0, so an old 'text file' index can now
            #   point at the star the new list placed there - a .txt
            #   node showed the FAVORITES icon after a theme switch
            #   until a restart cleared the cache. Both are re-built
            #   on demand into the refilled list.
            self._icon_bad_red = None
            _icon_cache.clear()
            self.icon_init()
            self._tree_icon_constants()
            # action_refresh (not _int): it keeps the tree's folds and
            # selection and handles an active tree filter; the rebuild
            # re-marks the dead roots via _icon_bad_red_index()
            self.action_refresh()
        except Exception:
            log_error('Project Manager: cannot reload the file type icons')


    def icon_get(self, key):

        s = self.icon_indexes.get(key, None)
        if s:
            return s

        fn = self.icon_json_dict.get(key, None)
        if fn is None:
            n = self.ICON_ALL
            self.icon_indexes[key] = n
            return n

        fn = os.path.join(self.icon_dir, fn)
        n = imagelist_proc(self.tree_imglist, IMAGELIST_ADD, value=fn)
        if n is None:
            print(_('Project Manager: incorrect filetype icon:'), fn)
            n = self.ICON_ALL
        self.icon_indexes[key] = n
        return n

    def get_node_type(self):
        node_type = None
        if self.selected is not None:
            n = self.get_info(self.selected).image
            if n == self.ICON_PROJ: node_type = NODE_PROJECT
            elif n == self.ICON_DIR: node_type = NODE_DIR
            elif n == self.ICON_BAD: node_type = NODE_BAD
            elif n == self.ICON_FAV: node_type = NODE_FAV
            else: node_type = NODE_FILE
        return node_type

    def _filter_search_running(self):
        """True while the background filter scan is RUNNING (the
        worker exists and is not done yet) - the state ESC's first
        press targets (see form_key_down)."""
        w = self._filter_worker
        return (w is not None) and (not w.done)

    def _esc_on_filter(self):
        """ESC pressed with an active tree filter (the field focused
        or anywhere in the panel). TWO-STEP (the request):
          1. a RUNNING search is STOPPED first - the findings so far
             stay visible and browsable, the keyword stays in the
             field (exactly what the (x) tile's click does - the
             partial result is promoted to a finished-style lazy
             index, the status line reports what was found);
          2. the second ESC then CLEARS the filter box and restores
             the full tree.
        With NO search running, ONE ESC clears it (the pre-two-step
        behavior). Returns True when the key was handled (the caller
        blocks the key)."""
        if not self.tree:
            return False
        if self._filter_search_running():
            # first ESC: stop the running search only - the tree keeps
            # the findings so far, the keyword stays (a second ESC
            # clears). Same path as the (x) tile's cancel branch
            self.panel_filter_cancel_click(0, 0)
            return True
        self.clear_panel_filter()
        return True

    def form_key_down(self, id_dlg, id_ctl, data):
        reg_key = ('a' in data) or ('c' in data) or ('s' in data) or ('m' in data)

        if self._filter_edit_focused():
            # the user types in the tree filter field: Esc is the
            # two-step stop/clear (see _esc_on_filter), everything
            # else belongs to the edit (the form has keypreview=True,
            # so every keystroke passes here first)
            if id_ctl == VK_ESCAPE and not reg_key and self.tree_filter:
                if self._esc_on_filter():
                    return False  # block key
            return None

        # Esc anywhere else in the panel: the same two-step stop/clear
        # of the active tree filter
        if id_ctl == VK_ESCAPE and not reg_key:
            if self.tree_filter:
                if self._esc_on_filter():
                    return False  # block key

        # type-ahead: plain letters/digits jump to the node starting
        # with the typed text (Explorer-like)
        if not reg_key and self._typeahead_key(id_ctl):
            return False  # block key

        # lazy folder auto-refresh: a NAVIGATION key (Up/Down/PgUp/
        # PgDn/Home/End) arms the one-shot debounce - the folder under
        # the RESTING selection is re-scanned once the user stops
        # moving it (one re-scan for the whole key sweep, not one per
        # key). This runs BEFORE the tree moves the selection with the
        # key, so it only ARMS the timer; _autorefresh_keynav_fire
        # reads the selection after the debounce, when it has settled.
        if not reg_key and id_ctl in _ar.NAVIG_KEYS:
            # the key is handled by the tree itself - do not block it
            self._autorefresh_keynav_arm()

        # the two open styles of issue #6441: Space opens like a click
        # and the focus STAYS on the file-list (keyboard browsing
        # continues in the tree); Enter and F4 open like a double-click
        # and the focus moves to the editor
        if id_ctl == VK_SPACE and not reg_key:
            self.do_open_current_file(self.get_open_options(),
                                      keep_panel_focus=True)
            return False #block key
        if id_ctl in [VK_ENTER, VK_F4] and not reg_key:
            self.do_open_current_file(self.get_open_options(),
                                      keep_panel_focus=False)
            return False #block key
        elif id_ctl == VK_DELETE and not reg_key:
            node_type = self.get_node_type()
            # Del is trash-safe by design: a top-level node is asked
            # whether to stop tracking (removed from the tree only),
            # a file/folder inside a node is moved to the OS trash /
            # recycle bin - only on an OS WITHOUT trash support, after
            # the separate "DELETE PERMANENTLY" warning dialog, can it
            # be permanently deleted. The root node check lives in the
            # delete actions themselves, so every caller (key, context
            # menu, command) is covered.
            if node_type in (NODE_FILE, NODE_BAD):
                self.action_delete_file()
            elif node_type == NODE_DIR:
                self.action_delete_directory()
            return False #block key
        elif (id_ctl == VK_F5) or (data == S_CTRL_API and (id_ctl in (ord('r'), ord('R')))):
            self.action_refresh()
            return False #block key
        elif id_ctl == VK_F2 and not reg_key:
            self.action_rename()
            return False #block key
        elif id_ctl == VK_F7 and not reg_key:
            self.action_new_directory()
            return False #block key
        elif (data == S_CTRL_API and (id_ctl in (ord('n'), ord('N')))):
            self.action_new_file()
            return False #block key
        elif (data == S_CTRL_API and (id_ctl in (ord('x'), ord('X')))):
            self.action_cut()
            return False #block key
        elif (data == S_CTRL_API and (id_ctl in (ord('c'), ord('C')))):
            self.action_copy()
            return False #block key
        elif (data == S_CTRL_API and (id_ctl in (ord('v'), ord('V')))):
            self.action_paste()
            return False #block key
        elif (data == 'a' and id_ctl == VK_ENTER):
            self.action_get_properties()
            return False #block key

    def add_current_file(self):

        if not self.tree:
            self.init_panel(False)

        fn = ed.get_prop(PROP_FN, '*')
        self.add_node(fn)

    def add_current_dir(self):

        if not self.tree:
            self.init_panel(False)

        fn = ed.get_prop(PROP_FN, '*')
        if fn:
            d = os.path.dirname(fn)
            if not (IS_WIN and d.endswith(':\\')):
                self.add_node(d)

    def add_opened_files(self):

        if not self.tree:
            self.init_panel(False)

        for h in ed_handles():
            e = Editor(h)
            fn = e.get_prop(PROP_FN, '*')
            self.add_node(fn)

    def _collect_opened_files(self):
        """Deduplicated list of the FILE names of all opened tabs (every
        tab group), in tab order - the file half of the 'New project
        from open tabs' dialog. Untitled tabs (no file name) are
        skipped; a file is not filtered by whether its folder is also
        collected - the dialog's checkboxes say exactly what the user
        wants."""
        files = []
        seen = set()
        for h in ed_handles():
            e = Editor(h)
            fn = e.get_prop(PROP_FN, '')
            if not fn or fn == '*':
                continue
            key = os.path.normcase(os.path.normpath(fn))
            if key in seen:
                continue
            seen.add(key)
            files.append(fn)
        return files

    def _collect_opened_dirs(self):
        """Deduplicated list of the folders of ALL opened tabs (every tab
        group), in tab order. Untitled tabs (no file name) are skipped;
        Windows drive roots ('D:\\') are skipped like add_current_dir
        does - a whole drive is rarely what one wants in a project."""
        dirs = []
        seen = set()
        for h in ed_handles():
            e = Editor(h)
            fn = e.get_prop(PROP_FN, '*')
            if not fn:
                continue
            d = os.path.dirname(fn)
            if not d:
                continue
            if IS_WIN and d.endswith(':\\'):
                continue
            key = _rtrim_sep(d)
            if key in seen:
                continue
            seen.add(key)
            dirs.append(d)
        return dirs

    def add_opened_dirs(self):
        """Command "Add to project: folders of all opened files": adds the
        folder of every opened tab (all tab groups), skipping duplicates -
        several tabs of one folder add it once."""
        self.init_panel()
        dirs = self._collect_opened_dirs()
        if not dirs:
            msg_status(_('No opened files with a folder to add'))
            return
        for d in dirs:
            self.add_node(d)

    def add_folder(self):
        """Command "Add to project: folder...": pick a folder and add it
        to the project."""
        self.init_panel()
        self.action_add_folder()

    def add_file(self):
        """Command "Add to project: file...": pick a file and add it
        to the project."""
        self.init_panel()
        self.action_add_file()

    def action_open_project_folder(self):
        """Open the folder that contains the project's .cuda-proj file in
        the OS file manager (Windows Explorer, Finder, ...). Added folders
        are not used here — they already have "Reveal in file manager"
        in their own context menu."""
        if not self.project_file_path:
            msg_status(_('No project open'))
            return

        path = str(self.project_file_path.parent)
        if not path or not os.path.isdir(path):
            msg_status(_('Project folder not found: ') + path)
            return

        _open_folder_in_fileman(path)


    def goto_main(self):
        if not self.tree:
            msg_status(_('No project open'))
            return

        fn = self.project.get('mainfile', '')
        if not fn:
            msg_status(_('Project main file is not set'))
            return
        self.jump_to_filename(fn)

    def open_main(self):
        fn = self.project.get('mainfile', '')
        if fn:
            _file_open(fn)
        else:
            msg_status(_('Project main file is not set'))

    def is_project_empty(self):
        return not bool(self.project.get('nodes'))

    def enum_all_files(self):
        files, dirs = [], []
        for root in self.project['nodes']:
            if os.path.isdir(root):
                dirs.append(root)
            elif os.path.isfile(root):
                files.append(root)

        # one '.gitignore' ask for the whole walk - the per-entry
        # is_filename_ignored below takes the pre-fetched snapshot
        # (see _gitignore_snapshot)
        gi_snap = self._gitignore_snapshot()
        while dirs:
            try:
                next_dir = dirs.pop(0)
                for found in os.scandir(next_dir):
                    # Ignoring symlinks prevents infinite loops with cyclic directory layouts
                    if found.is_dir() and not found.is_symlink() and not self.is_filename_ignored(found.path, True, gi_snap):
                        dirs.append(found.path)
                    elif found.is_file() and not self.is_filename_ignored(found.path, False, gi_snap):
                        files.append(found.path)
            # intentional silence: permission problem on that folder -
            # not much a scan can do about it
            except OSError:
                pass
        return files

    def open_all(self):
        if not self.tree:
            msg_status(_('No project open'))
            return

        files = self.enum_all_files()
        if self.is_project_empty():
            msg_status(_('Project is empty'))
            return

        if msg_box(_('Open all %d file(s) in editor?') % len(files), MB_OKCANCEL+MB_ICONQUESTION)!=ID_OK:
            return

        for (i, fn) in enumerate(files):
            _file_open(fn, options="/nontext-cancel")
            if i%10==0:
                app_proc(PROC_IDLE, False)

    def session_cur_name(self):

        fn_proj = str(self.project_file_path) if self.project_file_path else ''
        if not fn_proj:
            return ''

        s = ''
        sess = resolve_session_pointer(app_path(APP_FILE_SESSION))
        if '|' in sess:
            l = sess.split('|')
            if same_path(l[0], fn_proj):
                s = l[1]
                k = '/sessions/'
                if s.startswith(k):
                    s = s[len(k):]
        return s

    def session_get_names(self):
        """Names of the project's sessions, for the sessions menus.

        Fast path: the in-memory mirror self.project['sessions']. Every
        flow which can change the set of session names updates the mirror:
        action_open_project loads it from the project file,
        _sync_sessions_from_disk refreshes it after every plugin
        PROC_SAVE_SESSION (session_save, session_save_as, session_load,
        _save_session_before_close_tabs), session_delete pops the name
        from it, action_import_external_session stores into it.

        The old code json.load()-ed the ENTIRE project file here on every
        call. A .cuda-proj file embeds the full session data — the complete
        text of every unsaved and untitled tab, and of the secondary
        editor of split tabs ('pair') — so with a few big unsaved tabs open
        (cuda_differ comparing 3MB files, split tabs with big files) the
        file grows to tens of MB, and ONE right-click in the project tree
        (context-menu rebuild -> fill_sessions_menu -> here) froze the
        panel for 1-2 seconds at 100% of one core: the whole file was
        parsed just to read the session NAMES. The app's ~40 s session
        autosave rewrites the file (new mtime) but never adds/removes a
        session name, so the mirror cannot go stale for these menus.

        Fallback (mirror empty but a project file exists — a file written
        by an external tool or an older build): read the names from the
        file, cached on (path, mtime, size) so the big parse runs only
        when the file really changed, not on every autosave tick."""
        sess = self.project.get('sessions')
        if isinstance(sess, dict) and sess:
            return list(sess.keys())

        res = []
        fn = str(self.project_file_path) if self.project_file_path else ''
        if not (fn and os.path.isfile(fn)):
            return res
        try:
            st = os.stat(fn)
            key = (fn, st.st_mtime_ns, st.st_size)
        except OSError:
            key = None
        if key is not None and key == self._session_names_key:
            return list(self._session_names_cache)
        try:
            with open(fn, 'r', encoding='utf8') as f:
                data = json.load(f)
                k = data.get('sessions')
                if type(k)==dict:
                    res = list(k.keys())
        except (OSError, ValueError):
            pass
        if key is not None:
            self._session_names_key = key
            self._session_names_cache = list(res)
        return res

    def session_delete(self):
        """Delete a session from the project.

        A project must always keep at least one session (a project is
        itself a session), so the last remaining session cannot be
        deleted — the menu item is disabled and the command explains why.

        When the deleted session is the active one, the user picks another
        session OF THE PROJECT to load instead. The app session never
        leaves the project for an external one (switching to e.g.
        default.cuda-session while the project stays open would let the
        session autosave overwrite that external file — data loss)."""

        names = self.session_get_names()
        if not names:
            return msg_status(_('No project sessions'))

        if len(names) == 1:
            msg_box(
                _('The project has only one session, "%s".\n\nA project always keeps at least one session, so it cannot be deleted.') % names[0],
                MB_OK + MB_ICONINFO)
            return

        res = dlg_menu(DMENU_LIST, names,
                       caption=_('Delete project session'), clip=CLIP_MIDDLE)
        if res is None:
            return
        name = names[res]

        fn = self.project_file_path
        if not (fn and os.path.isfile(fn)):
            return

        # deleting the ACTIVE session: let the user pick another session
        # of this project to load instead (never an external session)
        if name == self.session_cur_name():
            rest = [n for n in names if n != name]
            res2 = dlg_menu(DMENU_LIST, rest,
                caption=_('Session to load instead of "%s"') % name,
                clip=CLIP_MIDDLE)
            if res2 is None:
                return
            repl = rest[res2]
            # no need to save the doomed session's state — it is deleted.
            # Tabs keep their 'modified' flag, so CudaText asks "save
            # changes?" for unsaved text — the session is deleted on
            # purpose, but files can still be saved to disk.
            self.close_all_tabs(silent=False)
            ptr = str(fn) + '|/sessions/' + repl
            self._set_session(ptr)
            # A cancelled load MUST stop the deletion: the doomed session's
            # tabs are still open, and deleting the session (file +
            # in-memory) with the pointer at the replacement would let the
            # ~40 s session autosave clobber the REPLACEMENT session with
            # them. The repair re-points to the doomed session -- it stays
            # fully alive.
            ok = self._load_session_repairing_abort(ptr,
                str(fn) + '|/sessions/' + name,
                _('Session delete cancelled; session kept'))
            # _real_tabs_left(), not ed_handles(): a completed close
            # (or a failed parse of the replacement's session data)
            # leaves only the fresh empty Untitled tab behind, which
            # must not stop the deletion (issue #6735); only REAL
            # still-open tabs -- a cancelled 'save changes?' confirm or
            # a cancelled load -- keep the doomed session alive
            if not ok and self._real_tabs_left():
                return

        # 1. delete the session from the .cuda-proj file
        with open(fn, 'r', encoding='utf8') as f:
            data = json.load(f)
        if isinstance(data.get('sessions'), dict):
            data['sessions'].pop(name, None)
        if data.get('last_session') == name:
            rest = list((data.get('sessions') or {}).keys())
            data['last_session'] = rest[0] if rest else ''
        data.pop('def_session', None)
        write_json_file(fn, data)

        # 2. delete from the in-memory project dict too (pop, not del: the
        # in-memory copy may lag the file — a KeyError here would crash
        # the command right after the file was already updated)
        if isinstance(self.project.get('sessions'), dict):
            self.project['sessions'].pop(name, None)
        if self.project.get('last_session') == name:
            self.project['last_session'] = data.get('last_session', '')
        elif not self.project.get('last_session'):
            self.project['last_session'] = data.get('last_session', '')

        msg_status(_('Deleted session: ') + name)

    @_with_backup_cause('on session save')
    def session_save_as(self, is_request=True, sess_name=None):
        """Save the current editor state as a session of the project.

        Interactive (menu command "Save session as..."): asks for the new
        session's name. The state is written BOTH to the new session and
        to the currently active session — the changes were made while it
        was active, so they belong to it (switching sessions always saves
        the active one too). No tabs are closed: the full current state
        (including tabs not belonging to the project) is saved as is.

        Non-interactive (called after saving the project file): saves the
        current state into the current session slot. `sess_name` (used by
        "Save project as...") keeps the active session's NAME in the new
        file instead of the generic name — the session keeps its identity
        across the save-as.

        NO session slot active (the app session pointer sits outside the
        project: the none session '-.cuda-session' when "Restore session"
        is off, or an external .cuda-session left by the session
        manager): the embed step is SKIPPED. Saving the project file must
        not write the editor state into a session that was never loaded —
        the old fallback 'session1' OVERWROTE the project's saved
        session1 with tabs the user never opened as a session (silent
        data loss, reported 2026.11.28). The project file itself is
        still written by the caller with its sessions block taken fresh
        from disk (action_save_project_as / _read_session_keys), so the
        saved sessions survive untouched. The state in the tabs is not
        lost either: it belongs to whatever the app session pointer says
        (the none session is never saved by the app; an external session
        file is written by the app's own exit save / autosave), not to
        the project."""

        fn = str(self.project_file_path) if self.project_file_path else ''
        if not fn:
            msg_status(_('Untitled project'))
            return

        names = self.session_get_names()
        if is_request:
            s = 'new'
            while True:
                s = dlg_input(_('Save session with name:'), s)
                if s is None:
                    return
                s = s.strip()
                if not s:
                    msg_status(_('Empty session name'))
                    continue
                if not is_session_name(s):
                    msg_status(_('Not allowed char(s) in the session name'))
                    continue
                if s in names:
                    msg_status(_('Session "%s" already exists')%s)
                    continue
                break
        else:
            s = sess_name or self.session_cur_name()
            if not s:
                # No active session slot: write NOTHING into the
                # project's sessions. See the docstring — the 'session1'
                # fallback here overwrote a never-loaded session (data
                # loss). The caller already wrote the project file with
                # the sessions block fresh from disk.
                return

        # the changes were made while the current session was active:
        # save them into it as well, before switching to the new one
        cur_sess = self.session_cur_name()
        if is_request and cur_sess and cur_sess != s:
            app_proc(PROC_SAVE_SESSION, fn + '|/sessions/' + cur_sess)

        sess = fn+'|/sessions/'+s
        app_proc(PROC_SAVE_SESSION, sess)
        self._set_session(sess)

        # Refresh the in-memory mirror ONLY when the save added a NEW
        # session name (interactive 'Save session as...'), so the sessions
        # menus list it: re-reading the whole big project file after every
        # in-place save (action_save_project_as) was the main cost of
        # project switches. The session DATA in the mirror can stay stale:
        # it is never trusted — action_save_project_as re-reads it from
        # disk before writing the file, and only names are read elsewhere
        # (session_get_names). When the name-set changes without the
        # plugin's involvement (external edit of the file), the next
        # save-as falls back to the stat-cached file read.
        if s not in self.project.get('sessions', {}):
            self._sync_sessions_from_disk()

    @_with_backup_cause('on session save')
    def session_new_empty(self):
        """Menu command 'New empty session (closes all tabs)': save the
        current session, then switch the project to a brand-new EMPTY
        session and close all tabs - the project stays open, only the
        session changes.

        Order matters (no session is ever clobbered):
        1. the current editor state is saved into the session it
           belongs to (the project's active slot, or the app session
           file when the pointer sits outside the project) - the close
           below loses nothing;
        2. the app session pointer is re-pointed to the NEW slot
           BEFORE any tab is closed: a session-autosave tick in between
           writes the still-open tabs into the new slot (overwritten by
           the final empty save), never into the just-saved old slot;
        3. all tabs close (silently only when the state was stored;
           otherwise CudaText asks 'save changes?' per tab);
        4. PROC_SAVE_SESSION of the empty state CREATES the session in
           the project file. No load runs - the empty state is already
           current, so close_all_tabs (not a session load) owns the
           closing."""

        fn = str(self.project_file_path) if self.project_file_path else ''
        if not fn:
            msg_status(_('No project open'))
            return

        names = self.session_get_names()
        s = 'new'
        while True:
            s = dlg_input(_('New empty session name:'), s)
            if s is None:
                return
            s = s.strip()
            if not s:
                msg_status(_('Empty session name'))
                continue
            if not is_session_name(s):
                msg_status(_('Not allowed char(s) in the session name'))
                continue
            if s in names:
                msg_status(_('Session "%s" already exists') % s)
                continue
            break

        # 1. save the current state into the session owning it
        saved = self._save_session_before_close_tabs()
        if saved:
            # the state (incl. the text of modified/untitled tabs) is
            # stored: the close needs no prompt
            self._clear_modified_all_tabs()

        # 2. re-point before closing (see the docstring)
        ptr_new = fn + '|/sessions/' + s
        self._set_session(ptr_new)

        # 3. close all tabs
        self.close_all_tabs(silent=saved)

        # 4. the empty state becomes the new session
        app_proc(PROC_SAVE_SESSION, ptr_new)
        self._sync_sessions_from_disk()
        msg_status(_('Created empty session: ') + s)

    def session_load_menu(self):

        names = self.session_get_names()
        res = dlg_menu(DMENU_LIST, names,
                       caption=_('Open project session'), clip=CLIP_MIDDLE)
        if res is None:
            return
        self.session_load(names[res])

    @_with_backup_cause('on session switch')
    def session_load(self, name=''):
        """Load another session of the current project.

        The active session is ALWAYS saved into its slot first — changes
        are never lost on switching, and no prompt is shown: CudaText's
        session autosave writes the state out every ~40 seconds anyway,
        so asking adds nothing (the only thing the "No" answer did was
        create a state the autosave would overwrite moments later)."""

        if not name:
            return

        if not name in self.session_get_names():
            msg_status(_('Project session "%s" not found')%name)
            return

        fn = str(self.project_file_path) if self.project_file_path else ''
        if not fn:
            msg_status(_('Untitled project'))
            return

        # always save the current session before switching (or RE-loading
        # the same one: its unsaved text goes into the slot and is restored
        # from there — skipping the save discarded it silently)
        cur_sess = self.session_cur_name()
        saved = False
        if cur_sess:
            # no _sync_sessions_from_disk here: saving an EXISTING session
            # cannot change the set of session names, and the session data
            # mirror is never trusted (re-read from disk before any write,
            # see session_save_as) — the full-file parse was pure cost on
            # every session switch
            saved = bool(app_proc(PROC_SAVE_SESSION, fn + '|/sessions/' + cur_sess))

        # Clear the modified flags (the state was just saved into its slot;
        # sessions embed the text of modified and untitled tabs) and leave
        # the CLOSING of the tabs to the PROC_LOAD_SESSION below: its
        # DoFileCloseAll runs under APPSTATE_SESSION_LOAD_BEGIN_PRE, so
        # plugins like cuda_differ keep the closing tabs' per-session
        # registrations and re-attach the tabs when this session is loaded
        # again. A tab still marked modified would make the load ask
        # 'Save modified tab?', where a Cancel aborts the whole switch —
        # so when the slot save above failed, the flags stay and the load
        # asks: unsaved text is never discarded silently. A Cancel is then
        # repaired by the load call below (the app session goes back to
        # this slot, so the autosave cannot clobber the target session).
        if saved:
            self._clear_modified_all_tabs()

        ptr_new = fn + '|/sessions/' + name
        # Abort-revert target: the session owning the still-open tabs
        # (the active slot -- the app pointer is not re-pointed yet)
        old_ptr = self._current_state_session_ptr()
        self._set_session(ptr_new)
        self._load_session_repairing_abort(ptr_new, old_ptr,
            _('Session switch cancelled; tabs kept'))

    def action_import_external_session(self):
        """Import an external .cuda-session file into the current project
        as an internal session. Migration helper for the old (pre-
        versioning) workflow which allowed external session files to be
        used with projects."""

        if not self.project_file_path:
            msg_status(_('No project open'))
            return

        fn = dlg_file(True, "", "", _("CudaText sessions") + "|*.cuda-session")
        if not fn:
            return

        try:
            with open(fn, encoding='utf8') as f:
                ses_data = json.load(f)
        except (OSError, ValueError) as ex:
            msg_box(_('Cannot read session file:\n%s\n\n%s') % (collapse_filename(fn), ex),
                MB_OK + MB_ICONERROR)
            return

        if not isinstance(ses_data, dict):
            msg_box(_('File is not a valid CudaText session:\n%s') % collapse_filename(fn),
                MB_OK + MB_ICONERROR)
            return

        # session name from the file name, sanitized and made unique
        base = os.path.splitext(os.path.basename(fn))[0]
        allowed = string.ascii_letters + string.digits + '., ()-+_$%='
        base = ''.join(ch if ch in allowed else '_' for ch in base) or 'imported'
        names = self.session_get_names()
        name = base
        n = 2
        while name in names:
            name = '%s_%d' % (base, n)
            n += 1

        # store the session inside the project file
        fn_proj = str(self.project_file_path)
        try:
            with open(fn_proj, 'r', encoding='utf8') as f:
                data = json.load(f)
        except (OSError, ValueError) as ex:
            msg_box(_('Cannot read project file:\n%s\n\n%s') % (collapse_filename(fn_proj), ex),
                MB_OK + MB_ICONERROR)
            return

        data.setdefault('sessions', {})
        data['sessions'][name] = ses_data
        data.pop('def_session', None)
        if data.get('last_session', '') not in data['sessions']:
            data['last_session'] = name

        try:
            write_json_file(fn_proj, data)
        except OSError as ex:
            msg_box(_('Cannot write project file:\n%s\n\n%s') % (collapse_filename(fn_proj), ex),
                MB_OK + MB_ICONERROR)
            return

        # update the in-memory project
        self.project['sessions'] = data['sessions']
        self.project['last_session'] = data['last_session']

        msg_box(
            _('Imported session "%s" into the project.\n\nLoad it when needed via the "Project sessions" menu.') % name,
            MB_OK + MB_ICONINFO)

    def close_foreign_tabs(self, confirm=True):
        """Close editor tabs that don't belong to the current project.

        confirm=True (menu command "Close tabs not belonging to project"):
        asks once whether to close the foreign tabs, then closes them.
        PROP_MODIFIED is not cleared, so tabs with unsaved changes get
        CudaText's own "save changes?" prompt — nothing is lost silently.

        confirm=False (menu command "... (no prompt)" and internal callers
        like session saving): all foreign tabs are closed at once, without
        any dialogs — unsaved changes in them are discarded (in both
        editors of split tabs, see _clear_modified_all_editors)."""

        # don't detect if project is empty
        items = self.project['nodes']
        if not items:
            return

        files, dirs = [], []
        for root in items:
            if os.path.isdir(root):
                dirs.append(root)
            else:
                files.append(root)

        def is_from_proj(fn):
            if not fn: # untitled tabs
                return False
            for d in dirs:
                if fn.startswith(d+os.sep):
                    return True
            for f in files:
                if f==fn:
                    return True
            return False

        import cudatext_cmd as cmds

        to_close = []
        for h in ed_handles():
            e = Editor(h)
            if not is_from_proj(e.get_prop(PROP_FN, '*')):
                to_close.append(e)

        if to_close:
            msg = _('CudaText has opened %d tab(s) not belonging to the project "%s". Close them?') \
                % (len(to_close), self.get_project_name())

            if not confirm or msg_box(msg, MB_OKCANCEL+MB_ICONQUESTION)==ID_OK:
                for e in reversed(to_close):
                    if not confirm:
                        self._clear_modified_all_editors(e)
                    e.cmd(cmds.cmd_FileClose)
                    time.sleep(0.2)

    def close_foreign_tabs_force(self):
        """Menu command "Close tabs not belonging to project (no prompt)":
        closes all foreign tabs without any dialogs, discarding unsaved
        changes (the old behavior of the main command)."""
        self.close_foreign_tabs(confirm=False)

    def _clear_modified_all_editors(self, e):
        """Clear PROP_MODIFIED on the given editor's ui-tab, in BOTH its
        editors. ed_handles() enumerates only the primary editor of each
        ui-tab, but a tab split into two unlinked editors
        (PROP_EDITORS_LINKED=False + PROP_SPLIT) has a secondary editor
        with its own text buffer and its own modified flag: the app counts
        a tab as modified when EITHER editor is modified
        (TEditorFrame.Modified = EdFirst.Modified or EdSecond.Modified).
        Clearing only the primary one made the app show the "save
        changes?" dialog on tab closing (cmd_FileCloseAll), even though
        the state had just been saved into a session — the session keeps
        the unsaved text of the secondary editor too (sub-key 'pair')."""
        e.set_prop(PROP_MODIFIED, False)
        h2 = e.get_prop(PROP_HANDLE_SECONDARY)
        if h2:
            # handle of the secondary editor object (PROP_HANDLE_SECONDARY
            # is a memory-address int, accepted by Editor()): for editors
            # not living in a ui-tab it is None
            Editor(h2).set_prop(PROP_MODIFIED, False)

    def _clear_modified_all_tabs(self):
        """Clear PROP_MODIFIED on every ui-tab (both editors of each, see
        _clear_modified_all_editors) WITHOUT closing anything.

        Used right before a PROC_LOAD_SESSION whose own DoFileCloseAll will
        close the tabs: after the state was saved into the session it
        belongs to, clearing the flags loses nothing (CudaText sessions
        embed the text of modified and untitled tabs) and keeps the switch
        promptless -- the app's load path first runs
        ConfirmAllFramesAreSaved, which asks 'Save modified tab?' for every
        tab still marked modified, and a CANCEL there aborts the WHOLE
        session load with the session pointer already switched by the
        caller (repaired by _load_session_repairing_abort: the app session
        goes back to the session owning the still-open tabs). The same
        contract as close_all_tabs(silent=True) minus the
        unpin and the close: the load's DoCloseAllTabs(AClosePinned=true)
        closes pinned tabs itself (AppSessionIsClosing suppresses its
        'Close pinned tab?' confirm)."""
        for h in ed_handles():
            self._clear_modified_all_editors(Editor(h))

    def _current_state_session_ptr(self):
        """The session pointer the CURRENT editor state belongs to: the
        open project's active session slot, or (no project open / the app
        session outside the project) the app's current session file.
        The abort-revert target of _load_session_repairing_abort: after a
        cancelled load the still-open tabs belong to THAT session, and
        the ~40 s session autosave must write them there, not into the
        not-loaded target."""
        fn_proj = str(self.project_file_path) if self.project_file_path else ''
        if fn_proj:
            cur = self.session_cur_name()
            if cur:
                return fn_proj + '|/sessions/' + cur
        return app_path(APP_FILE_SESSION)

    @staticmethod
    def _real_tabs_left():
        """True when the editor holds at least one REAL tab: one with a
        file name, or unsaved changes, or text (also in the secondary
        editor of a split tab -- ed_handles() enumerates only the
        primary one, but a split tab's second half carries its own
        buffer, exactly like _clear_modified_all_editors walks it).

        A plain `bool(ed_handles())` cannot answer this: closing ALL
        tabs in CudaText always leaves exactly ONE fresh empty Untitled
        tab behind (cmd_FileCloseAll / DoCloseAllTabs keep one frame so
        the editor is never frameless), so ed_handles() is non-empty
        even on a fully-closed editor. Every post-close/abort check
        that used its truthiness therefore misread a completed close as
        a cancelled one (issue #6735: 'Close project' reported
        'cancelled; tabs kept' and re-pointed the app session at the
        just-closed project, whose file the autosave then clobbered;
        _load_session_repairing_abort diagnosed a failed parse (tabs
        closed, nothing restored) as an abort and re-pointed too;
        session_delete of the active session silently kept a session
        whose tabs were already closed).

        The fresh leftover Untitled tab is indistinguishable from a
        REAL untitled scratch tab by handle count -- only by content:
        a real tab has a filename, a modified flag, or some text.
        (An untitled UNMODIFIED tab with text cannot exist: touching an
        untitled buffer sets the modified flag, so an unmodified
        untitled tab's buffer is empty and get_text_all() is cheap.)"""
        for h in ed_handles():
            e = Editor(h)
            if e.get_filename():
                return True
            if e.get_prop(PROP_MODIFIED):
                return True
            if e.get_text_all():
                return True
            # secondary editor of a split tab: own buffer, own flag
            h2 = e.get_prop(PROP_HANDLE_SECONDARY)
            if h2:
                e2 = Editor(h2)
                if e2.get_filename():
                    return True
                if e2.get_prop(PROP_MODIFIED):
                    return True
                if e2.get_text_all():
                    return True
        return False

    def _load_session_repairing_abort(self, ptr_new, ptr_old, cancelled_msg):
        """app_proc(PROC_LOAD_SESSION, ptr_new) with repair of the aborted
        state. Returns the load's bool result.

        The load returns False in two shapes (verified in the core,
        formmain_loadsave.inc / formmain.pas):
        - ABORT: its ConfirmAllFramesAreSaved -- which runs BEFORE any
          tab is closed -- was cancelled (reachable only when the state
          save failed earlier, so modified tabs kept their flag). Every
          tab is still open, but the app session pointer was already
          switched to ptr_new by the caller, so the ~40 s session
          autosave (SessionSaveInterval) and the exit save would write
          the still-open tabs into ptr_new's slot, CLOBBERING that
          session's saved tab set. Repair: re-point the app session to
          ptr_old -- the session owning the still-open tabs -- so the
          autosave writes them where they belong. The switch itself is
          not unwound (the project bookkeeping already ran); the on_state
          guard closes the project at the next session event when its
          session no longer belongs to it.
        - FAIL: the session file could not be parsed -- the tabs ARE
          closed already and nothing was restored; re-pointing would
          only aim the autosave at ptr_old's slot and wipe it with the
          now-empty state. Reported only."""
        ok = bool(app_proc(PROC_LOAD_SESSION, ptr_new))
        if ok:
            return True
        if self._real_tabs_left():
            # abort: the confirm was cancelled before any close
            if ptr_old and ptr_old != ptr_new:
                self._set_session(ptr_old)
                msg_status(cancelled_msg)
                print(_('Project Manager: session load cancelled; tabs kept,'
                        ' app session re-pointed to the tabs\' owner'))
            else:
                msg_status(cancelled_msg)
                print(_('Project Manager: session load cancelled; tabs kept'))
        else:
            # fail: the tabs are closed, nothing was restored (only the
            # fresh empty Untitled tab of the closed editor remains --
            # _real_tabs_left(), not ed_handles(), tells the two apart,
            # issue #6735: the old check misread this as an abort and
            # re-pointed the app session to ptr_old, whose slot the
            # autosave then wiped with the now-empty state)
            msg_status(_('Session file could not be loaded; tabs were closed'))
            print(_('Project Manager: session file could not be parsed;'
                    ' tabs were closed, nothing restored'))
        return False

    def close_all_tabs(self, silent=True):
        """Close all tabs in all groups without changing the session pointer.

        Only used where NO session load follows the close (legacy
        session-less project files, a missing default session file on
        'Close project', deleting the active project session) -- every
        session/project SWITCH flow leaves the closing to the session load
        itself (PROC_LOAD_SESSION closes all ui-tabs under
        APPSTATE_SESSION_LOAD_BEGIN_PRE, so plugins can tell these closes
        from user closes; see _clear_modified_all_tabs).

        silent=True: clears PROP_MODIFIED (in the primary AND secondary
        editor of every tab, see _clear_modified_all_editors) and unpins
        pinned tabs first, so no "save changes?" prompt appears — ONLY for
        callers that have just saved the state into a session
        (PROC_SAVE_SESSION also stores the text of modified and untitled
        tabs, of both editors of split tabs, so a saved state loses
        nothing), or that discard the state on purpose.

        silent=False: keeps PROP_MODIFIED, so CudaText itself asks "save
        changes?" for every modified tab — used when the state could NOT be
        saved into any session; unsaved text is never discarded silently.
        Does NOT switch to DEF_SES — that's the caller's responsibility."""
        import cudatext_cmd as cmds
        for h in ed_handles():
            e = Editor(h)
            if silent:
                self._clear_modified_all_editors(e)
            if e.get_prop(PROP_TAB_PINNED):
                e.set_prop(PROP_TAB_PINNED, False)
        ed.cmd(cmds.cmd_FileCloseAll)

    def _save_session_before_close_tabs(self, already_saved=False):
        """Best-effort save of the current editor state into the session it
        belongs to, right before the tabs are closed (by close_all_tabs, or
        by the session load's own DoFileCloseAll) — the
        state (INCLUDING the text of modified and untitled tabs, which the
        app embeds into the session) must be stored somewhere before the
        buffers are gone.

        - While a project session is active: the project's session slot.
        - Otherwise (no project open, e.g. about to open/create a project):
          the app's current session file (typically default.cuda-session) —
          the very file CudaText's ~40 s session autosave and its exit save
          write anyway, so this cannot harm an external session; with no
          project open it IS the user's working session.

        Returns True when the state was stored. Callers use this to decide
        whether the closing may be silent: clear the modified flags
        (_clear_modified_all_tabs before a load, close_all_tabs(silent=True)
        otherwise) only when True; when False, CudaText's own "save
        changes?" prompt appears for modified tabs instead."""
        fn_proj = str(self.project_file_path) if self.project_file_path else ''
        cur = self.session_cur_name()
        if fn_proj and cur:
            if already_saved:
                # action_save_project_as -> session_save_as saved this very
                # session into its slot moments ago, in the same synchronous
                # call (no tab could change since): a second
                # PROC_SAVE_SESSION would just re-read and re-rewrite the
                # whole big project file for the identical state
                return True
            if bool(app_proc(PROC_SAVE_SESSION, fn_proj + '|/sessions/' + cur)):
                return True
            return False
        ptr = app_path(APP_FILE_SESSION)
        if not ptr:
            return False
        return bool(app_proc(PROC_SAVE_SESSION, ptr))

    @_with_backup_cause('on project save')
    def on_delete_file(self, ed_self, fn):

        #print('on_delete_file', fn)
        if fn in self.project["nodes"]:
            self.project["nodes"].remove(fn)
            self._fire_project_nodes_removed()
            self.action_refresh()
            if self.project_file_path:
                self.action_save_project_as(self.project_file_path)

    @_with_backup_cause('on session save')
    def session_save_inplace(self):
        """Save current state into the current session slot (no prompt).
        Menu entry point for 'Save session'."""
        if not self.project_file_path:
            msg_status(_('No project open'))
            return
        cur_sess = self.session_cur_name()
        if not cur_sess:
            msg_status(_('No active session'))
            return
        self.session_save()
        msg_status(_('Session saved: ') + cur_sess)

    def session_save(self):
        """Save the current state into the current session slot (no prompt,
        no session switch)."""
        cur_fn = str(self.project_file_path)
        cur_sess = self.session_cur_name()
        if cur_fn and cur_sess:
            sess = cur_fn+'|/sessions/'+cur_sess
            app_proc(PROC_SAVE_SESSION, sess)
            # no _sync_sessions_from_disk: the session name exists already
            # and the data mirror is never trusted (see session_save_as)

    def is_path_in_root(self, path):
        """True when 'path' is one of the project's top-level nodes.
        Tolerant compare (path_equals): the tree renders a root node
        as pathlib does ('D:\\' keeps the backslash, a UNC root drops
        it) while the saved nodes list keeps the dialog's spelling, so
        an exact compare missed root nodes and broke the 'a node is
        never deleted, only untracked' rule for them."""
        return any(path_equals(n, str(path)) for n in self.project['nodes'])

    def on_tab_change(self, ed_self):

        if self.options.get('always_sync', False):
            if self.tree:
                self.sync_to_ed()

    def on_app_activate(self, ed_self):
        """App activation event (fired with a ~500 ms debounce by the
        core when CudaText becomes the active app again - the lazy
        subscription 'on_app_activate~' in install.inf keeps the
        plugin load off a mere alt-tab when it is not loaded yet).

        This is the RESUME + focus trigger of the folder refresh:
        the tree is stalest right now - files may have changed while
        CudaText sat in the background. _autorefresh_on_focus does
        the whole job: its head reconcile re-arms the watches
        suspended on deactivation (a fresh silent snapshot in the
        engine - the gap's events are not needed, see below), then
        the existence pass over every root node (red icon on/off)
        and the content round over the visible unfolded folders
        re-read the truth from disk, which is what makes the tree
        CORRECT - the watcher's events of the inactive gap were
        dropped on purpose (a background app must not burn CPU on
        tree diffs nobody sees) and nothing was lost: the tree
        never needed the events, only their RESULT, and this round
        produces the result directly. When the gap went truly
        UNWATCHED (the deactivation suspended poll watches - their
        fresh snapshot swallows the gap's changes silently), the
        round runs UNTHROTTLED once (_dirwatch_gap). Alt-tab spam
        stays free (throttled), the per-folder TTL covers the
        rest."""
        self._ar_app_active = True
        self._autorefresh_on_focus()

    def on_app_deactivate(self, ed_self):
        """App de-activation event (the counterpart of
        on_app_activate, fired by the same core dispatcher with the
        same ~500 ms debounce - TAppPyEvent.OnAppDeactivate).
        Two things happen: the audience flag falls (the event
        handler drops the events of a background app - its tree
        slices would steal CPU from the user's foreground work),
        and the watches the engine serves BY POLLING are suspended
        (_dirwatch_suspend_poll): a poll is a cost which runs
        whether or not anything changed (one directory listing per
        watched folder per interval in the engine's watcher thread),
        and nobody looks at the tree of a backgrounded app -
        whatever watcher mode armed them. The watches served by
        ReadDirectoryChangesW stay armed - the kernel queues their
        events, the idle cost is near zero - and on_app_activate
        re-reads the visible levels and re-arms the rest."""
        self._ar_app_active = False
        self._dirwatch_suspend_poll()

    def on_state(self, ed_self, state):
        """App state events.

        - APPSTATE_SESSION_SAVE_AFTER: a session save just finished (the
          ~40 s autosave with real tab changes, a session switch, a
          project save/switch, the save on exit -- see DoOps_SaveSession
          in formmain_loadsave.inc, which fires it for project-internal
          sessions too). While a project is open, the saved session is
          one of the project's slots inside the .cuda-proj file, so the
          file may have changed. When NO plugin command is running
          (_backup_flow == 0: the app saved on its own -- the autosave /
          the session manager / the exit save), the rotating backup is
          refreshed now (_backup_file_reported; it skips the copy when
          the file did not change on disk, so saves which rewrote
          nothing cost nothing). While a command decorated with
          _with_backup_cause IS running, the save is only recorded in
          _backup_pending: one command can save several times ('Save
          session as...' saves the current slot AND the new one), and
          one backup of the final state is made when the command ends.
          A made backup is reported to the CONSOLE (with the cause and
          the time), never to the status bar: the status bar is
          reserved for the manual 'Backup project file now'.
        - APPSTATE_SESSION_SET / APPSTATE_SESSION_LOAD: detect external
          session switching (issue #6366). If a project is open and the
          app's session no longer belongs to it, close the project
          silently (no tab closing, no DEF_SES load), so the project's
          session and the foreign session don't fight over the app's
          session slot.

        Session changes made by the plugin itself are guarded with
        _session_set_by_plugin and ignored here."""
        if state == APPSTATE_THEME_UI:
            # the UI theme was switched while CudaText runs: the app
            # re-themes the panel tree and toolbar itself (its pass over
            # the docked plugin dialogs), our own parts (the panel form
            # background, the filter field) and the favorites windows
            # are re-colored here
            if self.tree:
                self.apply_panel_theme()
            # a default toolbar icon set follows the new theme: a black
            # theme needs the white icons, a white/grey theme the black
            # ones (a custom set is kept as configured, issue #6632)
            self.toolbar_icons_refresh()
            try:
                _favorites.apply_theme_all()
            except Exception:
                log_error('Project Manager: cannot re-theme '
                          'the Favorites windows')
            return

        if state == APPSTATE_SESSION_SAVE_AFTER:
            if self._backup_flow:
                # a plugin command is running which saves the session:
                # remember the project file it may have changed -- the
                # backup is made once, of the final state, when the
                # outermost command ends (_with_backup_cause)
                if self.project_file_path:
                    p = os.path.normpath(str(self.project_file_path))
                    if p not in self._backup_pending:
                        self._backup_pending.append(p)
            else:
                # not initiated by this plugin: back up now (the copy
                # itself is skipped when the file did not change)
                fn = str(self.project_file_path) if self.project_file_path else ''
                self._backup_file_reported(fn, self._backup_cause)
            return

        if state in (APPSTATE_SESSION_SET, APPSTATE_SESSION_LOAD):
            if self._session_set_by_plugin:
                return
            if self.project_file_path:
                if not self.session_cur_name():
                    if _app_session_none_active() and \
                            _session_restore_disabled():
                        # "Restore session" off: on_start opened the
                        # project with load_session=None (no session
                        # anywhere), and this event is the app's own
                        # startup session init (FormShow runs it AFTER
                        # on_start) setting the "none" session. That is
                        # the state the user configured - the project
                        # stays open, nothing is re-pointed or closed.
                        # The none-session owns no file: the core's
                        # DoOps_SaveSession exits on this file name, no
                        # session can be clobbered by the autosave.
                        return
                    print(_('Project Manager: app session was changed outside the project, closing the project'))
                    self._close_project_silent()
                    # No project is in use anymore — drop the on_start
                    # subscription too, so the next CudaText start doesn't
                    # load the plugin for a project that is no longer open.
                    self._update_on_start_subscription(False)
                    msg_status(_('Project closed: another session is now active'))
