# cuda_project_man — documentation for developers

This document is for plugin authors/maintainers who want to change this
plugin. The end-user documentation is `readme/readme.txt` (plus the
migration guide `readme/upgrade_v2.txt` for the old-format upgrade) —
this file describes the internals: the design concepts, the invariants
that MUST hold, and the traps that have already caused data-loss bugs
(every one of the rules below exists because its violation lost
somebody's data).

Reference discussions: CudaText issues #6352 (project/session redesign)
and #6366 (external session switch detection).

---
## Contents

1. Core concepts
2. The session pointer system
3. Who writes the .cuda-proj file (the #1 trap)
4. Invariants (checklist before merging any change)
5. Tab closing rules
6. Startup / shutdown flow
7. External session switches
8. Project file format and versioning
9. Options, events, install.inf
10. API for other plugins
11. Writing files
12. Known non-obvious behaviors
13. Drag & drop
14. Project file backups
15. Trash and deletion safety (projman_trash)
16. Options dialog + toolbar internals (issues #6633/#6634)
17. Error handling policy
18. The OS name order and the hideable attachment columns
19. The folder auto-refresh engine and the folder watcher

---
## 1. Core concepts

**A project is a session by itself.**
This is the central idea of the redesign (#6352): a `.cuda-proj` file is
not only a list of folders — it *contains* the project's sessions under
the `sessions` key. A project without sessions cannot exist:

- opening a session-less project file auto-creates `session1`, or —
  when the file is old-format and no project was open before the open
  (the old pre-versioning workflow) — first imports the current
  (external-session) tabs as the project's first internal session
  (`_auto_import_current_session`, issue #6600);
- the last remaining session cannot be deleted (menu item disabled,
  command explains it in a dialog);
- at startup, if CudaText restores a project's session from a file that
  somehow has no `sessions` key, `session1` is created from the restored
  state.

Consequence: while a project is open, the *app's session* is always one
of the project's internal sessions. The app session never "leaks" onto
an external session file.

**`last_session`, not "default session".**
The project file stores the name of the session that was used last. It
is updated on every session switch (`Command._remember_last_session`)
and used when the project is opened. There is deliberately no
"user-chosen default session" anymore — that concept (the removed
`def_session` key) fought with both the save flow and CudaText's own
restore; old files carrying `def_session` are migrated on open.

**The tree shows roots only.**
`nodes` holds the top-level paths (roots). Folder contents are
enumerated on demand when a node is expanded (`tree_on_unfold` →
`action_refresh_int`). Project files stay small even for huge
codebases. "Stop tracking" always walks up to the root entry.

**In-memory project vs file on disk.**
`Command.project` is the in-memory dict (nodes, vars, mainfile, unfold,
plus a *cached copy* of sessions/last_session). `Command.project_file_path`
is a `Path` or `None` (no project open). `global_project_info` is the
module-level export for other plugins (see §10).

**Why an in-memory copy exists at all** (a fair question — keeping a
second copy of data that lives in a file is what once caused a data
loss, see §3): the tree, menus, node add/remove and macros all need
project data without re-reading and re-parsing the file on every click,
and CudaText offers no API to enumerate the sessions inside a project
file — the plugin must know the session names itself. The copy is a
*cache*: correct for everything CudaText does not write (nodes, vars,
mainfile, unfold), but only a cache for `sessions`/`last_session`,
which the app writes behind the plugin's back (see §3).

---
## 2. The session pointer system

CudaText addresses sessions with pointer strings:

    <path-to-file>|/sessions/<name>     internal (project) session
    <path-to-file>                      external session file,
                                        e.g. settings/default.cuda-session

Relevant API calls:

- `app_proc(PROC_SET_SESSION, ptr)` — make `ptr` the app's current
  session (subsequent autosaves write into it);
- `app_proc(PROC_SAVE_SESSION, ptr)` — write the current editor state
  into `ptr` (the app does a read-modify-write of the *file on disk*;
  for a project pointer it updates only that session's sub-key);
- `app_proc(PROC_LOAD_SESSION, ptr)` — load tabs from `ptr`;
- `app_path(APP_FILE_SESSION)` — the app's current session pointer.

Plugin rules:

- **Never call `PROC_SET_SESSION` directly.** Always go through
  `Command._set_session(ptr)`: it sets the guard flag
  `_session_set_by_plugin` (so `on_state` does not treat our own change
  as an external switch, see §7) and records project sessions as
  `last_session`.
- The **only** allowed external pointer set is `_set_session(DEF_SES)`
  inside `action_close_project`, and it runs strictly AFTER
  `_close_project_silent()` has forgotten the project.
- `session_cur_name()` returns the active internal session name, or
  `''` when the app session is not inside the open project file.
- Ordering: always `_set_session(ptr)` **before**
  `app_proc(PROC_LOAD_SESSION, ptr)`. `PROC_LOAD_SESSION` fires
  `APPSTATE_SESSION_LOAD`, and the `on_state` handler must already see
  the pointer inside the project, otherwise it closes the project.

---
## 3. Who writes the .cuda-proj file (the #1 trap)

The `.cuda-proj` file has TWO writers, and only one of them is this
plugin:

1. **CudaText itself** writes session sub-keys straight into the file:
   on every `PROC_SAVE_SESSION`, on the ~40-second session autosave,
   and on exit (after plugin `on_exit` handlers have run). These writes
   update `sessions.<name>` (and nothing else) via the app's own
   read-modify-write. They do not pass through the plugin and never
   update `Command.project`.

   The exit write follows three rules of its own (core fix 2026.11.26,
   `DoOps_SaveHistory` in formmain_loadsave.inc). The exit save now
   happens ONLY when all of these hold:
   - the "Save tabs?" dialog was answered "Save" or "Don't save / keep
     in session" — or was not shown at all (`ASaveModifiedTabs`, i.e.
     `UiOps.SaveModifiedTabsOnClose`);
   - `ui_reopen_session` is on: the option promises "Save current
     session on program closing, and restore it on start", so off = no
     session saving on close, for ANY session file (the "keep in
     session" button is hidden then anyway, the user cannot even ask
     to keep texts);
   - the command line allows it (no `-ns`/`-nss`).
   Before, the dialog's "Don't save" (which answers "write modified
   FILES to disk?") was also applied as "don't keep the texts in the
   session", so the app's exit write — running right AFTER the plugin's
   on_exit save — rewrote the just-saved session without the texts of
   modified tabs; and `ui_reopen_session:false` did not stop the exit
   save at all (only named/project sessions were exempted via a 2020
   workaround clause). After a restart the session loaded with empty
   buffers; untitled tabs lost their content entirely. `APP_PROC_
   CONFIG_HISTORY_SAVE` was never affected — it passes
   `ASaveSession=false`, which short-circuits the gate in both the old
   and the new core. A companion fix in `FormCloseQuery` resets
   `UiOps.SaveModifiedTabsOnClose` before the exit decision: the flag
   can hold a stale "Don't save" from an earlier palette "Save tabs?"
   dialog (`cmd_DialogSaveTabs`) in the same run. Verified by
   scripts/test_session_exit_matrix.py.

   The third request of issue #6715 — `PROC_LOAD_SESSION` should not
   make the loaded session the persistent default one (previously
   issue #6341, rejected as "as intended") — is deliberately NOT
   implemented, after re-analysis on 2026.11.27:
   - every letter scenario of problem 1 is already fixed by the exit
     gate above: the pointer being persisted by the load is harmless
     once no disallowed write can follow it;
   - the core's startup session restore (formmain.pas,
     `_Init_StartupSession`) is itself a `DoOps_LoadSession` call that
     MUST set the pointer (it loads what history.json names; not
     setting it would make `AppFile_Session` fall back to the default
     name and write project-session state into
     default.cuda-session), so "load never persists" cannot be a
     uniform rule anyway;
   - removing the persistence ONLY from the Python API path cannot
     break any known plugin (all four PROC_LOAD_SESSION sites in this
     plugin pair the load with `_set_session`, and upstream
     cuda_sess_manager calls PROC_SET_SESSION on the very next line
     after its single load) — but it silently redirects the ALLOWED
     exit/autosave writes to the OLD session pointer for any future
     plugin that loads without setting, overwriting THAT session with
     work done in the loaded one. Modeled in
     scripts/test_load_persistence_analysis.py (23 checks): the
     proposal trades a documented, now-harmless side effect for a new
     undocumented data hazard.
   The documented contract stands (wiki since #6341): LOAD makes the
   session the default one, SET sets the pointer only; a plugin
   wanting a non-persistent load emulates it with PROC_SET_SESSION
   back after the load (exactly what this plugin and
   cuda_sess_manager already do).
2. **The plugin** writes the whole file in `action_save_project_as`
   (also used for in-place saves), plus read-modify-write helpers
   (`_remember_last_session`, `session_delete`,
   `action_import_external_session`, `upgrade_project_file_on_disk`,
   `_create_project_file`).

   Third rule (2026.11.28, none-session mode): **the plugin never
   writes editor state into a project session slot that is not
   active**. `session_save_as`'s non-interactive branch used to fall
   back to `'session1'` when no session of the project was active —
   in none-session mode ("Restore session" off, on_start opens the
   project with `load_session=None`) the exit save then OVERWROTE the
   project's saved session1 with tabs that were never loaded as a
   session. Now the embed is skipped entirely when
   `session_cur_name()` is empty and no `sess_name` was passed: the
   project file is still written (sessions block fresh from disk,
   §rule below), but the tabs' state belongs to the app session
   pointer (the none session is never written by the app either —
   `DoOps_SaveSession` exits on `-.cuda-session`). The same audit
   confirmed every other `PROC_SAVE_SESSION` site already follows this
   rule: they save only into the active slot (guarded by
   `session_cur_name`) or create brand-new unique names. Verified by
   scripts/test_none_session_clobber.py (13 checks).

This two-writer setup caused the worst data-loss bug this plugin ever
had (fixed 2026.10, see history.txt). To understand it, remember that
the plugin used to dump its **whole in-memory project dict** — with the
`sessions` it had read when the project was *opened* — into the file on
every save, including the automatic save on exit. The victim's script:

1. Open a project. The plugin caches `sessions` — the state of every
   session **at this moment**.
2. Work in session "A": type text, don't save. Switch to session "B".
   CudaText writes the current state of "A" into the project file
   (as it does on every switch, autosave and exit).
3. Close CudaText. The plugin's exit save writes its cached copy —
   the one from step 1 — over the file. The text typed in "A" in
   step 2 is gone; switching back to "A" shows its old content.
   No error message anywhere — silent, and it also fired on every
   ordinary project save, not just on exit.

Every session except the currently active one was reverted to its
step-1 state this way. Two rules prevent any recurrence:

- **`action_save_project_as` always takes `sessions`/`last_session`
  fresh from the file on disk** (`_read_session_keys`), read AFTER the
  last app call in the function (the tree enumeration) and immediately
  before the write. The in-memory copy is only the fallback for a
  first-ever save. For Save-As to a new path, the fresh values come
  from the OLD file (carry-over), after the active session was saved
  into it once more.
- **After every `PROC_SAVE_SESSION` the plugin performs, call
  `_sync_sessions_from_disk()`** so the cache can never regress.

If you add any code that writes the project file, it must either go
through those helpers or re-read the session keys first.

Also note: a failed session save does not raise into the plugin — the
app swallows write errors and `PROC_SAVE_SESSION` merely returns False.
Check the return value when the next step closes tabs (see §5).

---
## 4. Invariants (checklist before merging any change)

1. While a project is open, the app session pointer is INSIDE that
   project's file (or the project is being closed: pointer switched to
   DEF_SES only after the project is forgotten).
2. A project always keeps at least one session (`sessions` never
   becomes empty).
3. `last_session` is only ever set to a session that exists in the same
   project file; `_remember_last_session` ignores external pointers and
   also strips the legacy `def_session` key.
4. The plugin never writes an external session file while a project is
   open. The only external write is in
   `_save_session_before_close_tabs`, which runs when NO project
   session is active and saves the app's own current session — the very
   file the app's autosave/exit write anyway.
5. Nothing closes tabs silently unless the state was just saved into a
   session, or the discard is the user's explicit intent (§5).
6. `sessions`/`last_session` written to disk are always the fresh
   on-disk values (§3).
7. Project files are written atomically (§11); a crash must never leave
   a truncated file.
8. Opening a project never closes tabs before the file passed
   validation (`load_project_file`) — a broken file must leave the
   editor state untouched.
9. Old-format files are upgraded losslessly: only missing standard keys
   are added, a backup is kept next to the file (never overwritten),
   and failure to write never blocks opening. The automatic session
   import during that upgrade follows the same rules: the external
   session is saved FIRST (while no project is open — the only window
   in which the plugin may write the app's own session file), the
   import is a `PROC_SAVE_SESSION` into the project pointer (the live
   state, unsaved texts included — never a re-embed of the external
   file's JSON, which can be stale), the app session is re-pointed
   WITHOUT a load (the state on screen already is the imported
   session's state), and the imported project file is appended to
   `_backup_pending` manually (the `APPSTATE_SESSION_SAVE_AFTER` of
   that save records only the OPEN project, and the new project is
   not adopted yet). No import when another project was open before
   the open (the tabs belong to that project) or when the editor is
   empty (plain `session1`).
10. Version check: files with `"version"` newer than
    `PROJECT_FORMAT_VERSION` are refused with an explanation.
11. A public `Command` method is never removed as "unused" without
    checking the CudaText core first: some methods have no install.inf
    entry and no caller inside this plugin, yet the core calls them by
    name (see §9). This exact mistake once removed `open_dir()` and
    broke drag&drop of folders onto the editor.
12. Drag&drop never deletes or overwrites anything without the checks
    in `_drop_kind`/`_move_node_on_disk` (no overwrite, no move of a
    folder into itself / its own subfolder, root nodes are only
    reordered, never relocated). See §13.
13. Project file backups always copy the ON-DISK file, never the
    in-memory mirror, and run only from APPSTATE_SESSION_SAVE_AFTER
    with an on-disk change check (§14) — a backup never depends on
    plugin bookkeeping being current, and a no-op save never writes
    one.

---
## 5. Tab closing rules

Two closing regimes exist.

**Regime A — the session load closes the tabs (all switch flows).**
`PROC_LOAD_SESSION` itself closes every ui-tab (all groups, pinned
included — its `DoFileCloseAll(true, true)` runs with
`AppSessionIsClosing`, which suppresses the "Close pinned tab?"
confirm) BEFORE restoring the target session's tabs. The closes fire
`on_close_pre`/`on_close` under `APPSTATE_SESSION_LOAD_BEGIN_PRE`
(fired before everything else a load does, issue #6496), so plugins
can tell them from user closes: cuda_differ (Differ 2) keeps the
closing tabs' per-session registrations in `cuda_differ2_state.json`
this way and re-attaches the tabs (toolbar, overview, title color)
when their session is loaded again. Flows using this regime:
`action_open_project` (target has sessions), `action_close_project`
(default session file exists), `_create_project_file(close_tabs=True)`
(loads the not-yet-existing `session1`: the load closes the old tabs
and restores none), `session_load`. Before the load, the caller must:

1. save the state into the session it belongs to
   (`_save_session_before_close_tabs()` — see below), and
2. call `_clear_modified_all_tabs()` when that save succeeded: the
   app's load first runs `ConfirmAllFramesAreSaved`, which asks
   "Save modified tab?" for every tab still marked modified, and a
   **Cancel there aborts the WHOLE load** (before any tab is closed —
   the confirm is a pre-pass). When the save failed, keep the flags:
   the load then asks, and unsaved text is never discarded silently.

Every switch load runs through `_load_session_repairing_abort(ptr_new,
ptr_old, msg)`. On the cancelled shape (tabs still open) it re-points
the app session to `ptr_old` — the session owning the still-open tabs,
captured before the flow re-pointed it (`_current_state_session_ptr()`) —
so the ~40 s session autosave / the exit save write them into their
owner's slot instead of clobbering the not-loaded target session (the
cancel runs before any close, so the repaired state is exactly the
pre-switch tab set). The switch itself is not unwound (the on_state
guard closes the project at the next session event when its session no
longer belongs to it). On the parse-fail shape (tabs already closed,
nothing restored) it only reports — re-pointing would aim the autosave
at ptr_old's slot and wipe it with the now-empty state. Callers that
must not continue on an abort branch on the result + `ed_handles()`:
`_create_project_file` skips the session1 save (it would bake the old
tabs into the new project), `session_delete` skips the deletion (the
doomed session's tabs are still open), `action_close_project` skips the
"Project closed" status (and repairs the no-default-file close path the
same way).

**Regime B — the plugin closes the tabs itself** (`close_all_tabs`):

- `close_all_tabs(silent=True)` — clears `PROP_MODIFIED`, unpins, then
  `cmd_FileCloseAll`. **Only** allowed when the caller has just saved
  the state into a session, or the discard is deliberate. Never
  touches the session pointer.
- `close_all_tabs(silent=False)` — keeps `PROP_MODIFIED`, so CudaText
  itself shows "save changes?" for modified tabs. Used when the state
  could NOT be saved (e.g. read-only project file) and when deleting
  the active session.

Regime B is used ONLY where no session load follows (so nothing else
would close the tabs): `action_open_project` for a legacy
session-less project file (when the automatic import did not happen —
no old format, another project was open before, no tabs, or the import
save failed), `action_close_project` when the default session file
does not exist (`PROC_LOAD_SESSION` exits before closing
anything when the target file is missing), and `session_delete` of
the ACTIVE session — the doomed session's per-tab registrations must
NOT survive, the session never comes back. `cmd_FileCloseAll` alone
would also SKIP pinned tabs (the app respects pins by design — see
the comment in the core's `formmain_cmd.inc`), which is why
`close_all_tabs` unpins first.

CudaText sessions store the TEXT of modified and untitled tabs
(`'text'` + `'modified'` keys in the session JSON; restored as
unsaved buffers on load). Therefore "saved into a session" == "no
unsaved text lost". Every flow that closes tabs (Regime A or B) must
first call `_save_session_before_close_tabs()`:

- active project session → save into the project session slot;
- no project open (opening/creating/closing a project) → save into the
  app's current session file (`APP_FILE_SESSION`, typically
  default.cuda-session). This is the app's own autosave target, so it
  is safe and loses nothing.

`close_foreign_tabs` (foreign tabs only, the two menu commands) is
separate and has its own prompt/no-prompt contract — it is not part
of session switching.

Do not re-add a "save current state first?" question on session
switch: the ~40 s session autosave overwrites the "don't save" answer
moments later, so the prompt protected nothing (decided in #6352).

---
## 6. Startup / shutdown flow

**The on_start subscription mirrors "a project is in use".**
install.inf declares no event that loads the plugin unconditionally:
`on_open_pre` is key-filtered (`keys=cuda-proj` — it loads the plugin
only when a project file itself is opened, which is intended), and
`on_delete_file~`, `on_tab_change~`, `on_state~` are lazy (the `~`
suffix means "never load the plugin for this event"; `on_exit` is
always lazy in CudaText core no matter how it is declared). The plugin
additionally subscribes `on_start` in `plugins.ini [events]` (key
`cuda_project_man`), which is its ONLY unconditioned subscription —
this key alone decides whether CudaText loads the plugin at start.

Invariant: the key exists ⟺ a project is in use.

- **Subscribed** (`options['on_start']=True` + `save_events()`) by every
  project open / create / save — `action_open_project`,
  `_create_project_file`, `action_save_project_as`.
- **Removed** (`_update_on_start_subscription(False)`, the single
  unsubscribe point) on EVERY path that ends with no project:
  - `action_close_project` ("Close project"),
  - the detach branches of `on_start` (history.json restored a foreign
    or plain non-project session),
  - the external-session-switch close in `on_state` (§7),
  - `on_exit` when no project is open.
  Removing sets the hidden `on_start` option off, so `save_events()`
  calls `ini_proc(INI_DELETE_KEY, 'plugins.ini', 'events',
  'cuda_project_man')` and the options file records it too.
- `config()` re-enforces the invariant after any options change with
  `_update_on_start_subscription(bool(project_file_path))` — the
  hidden option is not in the dialog, and a stale `true` in a
  hand-edited options file must not re-subscribe the plugin with no
  project open.

Because the key is dropped the moment the project is gone (not just at
exit), the invariant survives a crash, and with no project loaded the
plugin never loads at the next CudaText start — the earlier behavior
("Close project" left the key in plugins.ini, so the plugin kept
loading and re-detaching on every start) is what this fixes. Users who
never use projects never load the plugin at all.

- **`on_start`**: reads `history.json` (CudaText's state file; its
  `session` key holds the session pointer being restored). If it
  points into the most-recent project, the project is adopted with
  `action_open_project(path, load_session=False)` — no tab closing, no
  session load; CudaText is already restoring that session; the plugin
  only records `last_session` (and re-subscribes on_start, per the
  invariant). Otherwise (foreign session / plain default session) the
  plugin detaches silently (`_close_project_silent`) so the two
  sessions don't fight — and unsubscribes.
- **`on_start` with "Restore session" off** (`ui_reopen_session:
  false` in user.json, checked by `_session_restore_disabled()` via
  `cudax_lib.get_opt('ui_reopen_session', True,
  CONFIG_LEV_USER_ONLY)` — user.json legally carries `//` comments,
  stray commas and a BOM that a strict `json.load` would reject, so
  the option is never read with the stdlib parser; `get_opt` parses
  all of that tolerantly and never raises on bad json; its USER_ONLY
  level + default `true` mirror the core, which reads this option
  from user.json only with a compiled-in default of on): the
  app restores NO session and leaves history.json's `session` key
  empty — or a STALE pointer from before the option was switched off,
  so the pointer is not trusted. The most-recent project still
  reopens, with `action_open_project(path, load_session=None)`: NO
  session is loaded or created (the user turned sessions off), no tab
  is touched, the editor stays exactly as CudaText left it. The app's
  own startup session init (FormShow runs it AFTER on_start) then
  sets the "none" session (`-.cuda-session`), whose
  APPSTATE_SESSION_SET would normally close the project via §7 — the
  on_state handler explicitly keeps the project open for the
  none-session while the option is off (`_app_session_none_active`).
  The none-session owns no file (the core's DoOps_SaveSession exits
  on that file name), so nothing can be clobbered by the autosave.
- **`on_exit`**: with a project open, saves it
  (`action_save_project_as`) — which per §3 takes fresh sessions from
  disk and then saves the current session slot (and keeps on_start
  subscribed: the project is in use, the next start must restore it).
  CudaText saves the app session AFTER plugin exit handlers (verified
  in formmain.pas), so the app's final write lands on the
  already-correct file — and since the core fix of 2026.11.26 (§3)
  that write does not even happen with `ui_reopen_session` off or a
  "Don't save" exit answer: the exit save is fully gated now, so the
  plugin's own saves are the last word on the session's contents.
  With NO project open, it unsubscribes on_start instead (see the
  invariant above).

---
## 7. External session switches

`on_state` handles `APPSTATE_SESSION_SET` and
`APPSTATE_SESSION_LOAD` (issue #6366). If a project is open and
`session_cur_name()` is empty (app session no longer inside the
project), the project is closed silently: no tabs closed, no DEF_SES
loaded — the foreign session just takes over and the project's session
data is protected from being overwritten by the ~40 s autosave. The
on_start subscription is removed as well (§6): no project is in use
anymore.

Exception: the app's "none" session (`-.cuda-session`, what the core
activates when it restores no session) while `ui_reopen_session` is
off. That is not a foreign session taking over: it is the state the
user configured, reached at every start after §6's load_session=None
open — the app's own startup session init (FormShow, AFTER on_start)
switches the session from the plain default (or a stale pointer, what
DoOps_LoadHistory set at OnCreate) to the none session, and that
switch fires this very event. The project stays open, nothing is
re-pointed or closed. No data can be lost through it: the none-session
owns no file (the core's DoOps_SaveSession exits on that file name),
so there is nothing to clobber.

- Own changes are ignored via the `_session_set_by_plugin` guard flag
  (set only around the `PROC_SET_SESSION` call inside `_set_session`).
- Own `PROC_LOAD_SESSION` calls are safe because they always follow
  `_set_session` with the same pointer (§2).

If you add a new way to switch sessions, it must go through
`_set_session` or must consciously detach the project first.

---
## 8. Project file format and versioning

Current format version: `PROJECT_FORMAT_VERSION = 2`, written as
`"version": 2`.

```
{
  "version": 2,
  "nodes":       ["C:\\code\\myapp"],          # roots; {ProjDir} macros allowed
  "vars":        ["Name=Value"],               # project variables
  "mainfile":    "",                           # optional "main" file
  "unfold":      ["C:\\code\\myapp"],          # expanded tree nodes
  "last_session": "session1",                  # session used last
  "sessions":    { "session1": { ...app-written session JSON... } }
}
```

- `load_project_file(path)` validates and returns `(data, error)` with
  error kinds `io`, `empty`, `json`, `type`, `nodes`, `sessions`.
  An empty (0-byte) file is special-cased: the user is offered to
  create a new project in it.
- `normalize_project_data(data)` only ADDS missing keys / fixes types
  (never removes user keys). Unknown keys are preserved everywhere.
- `_migrate_last_session(data)` moves `def_session` → `last_session`.
- Paths support `{ProjDir}` (= directory of the project file) and
  `{AppDir}` macros: `collapse_macros` on save, `expand_macros` on
  open. This makes projects portable when moved together with their
  folders.
- Session internals are written by CudaText's session API; the plugin
  treats them as opaque except when copying dicts around.
- Unknown/extra keys in hand-edited files are kept on every save.

**The old-format open flow (upgrade + automatic session import).**
`action_open_project` on a version-less file, in order:

1. validate the file (invariant 8), normalize + migrate `def_session`,
   `upgrade_project_file_on_disk` (backup `.bak` + rewritten file,
   §11);
2. `_save_session_before_close_tabs` — with no project open before the
   open, this saves the CURRENT state into the app's external session
   file, so that file ends up holding the final state too (issue
   #6600: the old workflow kept the tabs there);
3. `_auto_import_current_session` (only: old format + no sessions in
   the file + no project was open + tabs exist): one
   `PROC_SAVE_SESSION` into `<proj>|/sessions/<name>` writes the live
   state (modified/untitled texts embedded) into the just-upgraded
   file; `data['sessions']`/`data['last_session']` are refreshed from
   disk, and the path is appended to `_backup_pending` (the save's own
   APPSTATE_SESSION_SAVE_AFTER records only the open project, which
   this one is not yet);
4. adoption (tree, recents, `PROC_SET_PROJECT`) as for any project;
5. bottom of the flow: with an import, `_set_session` only — NO
   `PROC_LOAD_SESSION` (Regime A is skipped entirely: no tab is closed,
   no flags are cleared, the load's abort path cannot trigger). The
   name is `<external session name> auto-imported`
   (`AUTO_IMPORT_TAG`, untranslated data), the OS suffix stripped,
   number appended on collisions; failures fall back to the legacy
   empty-`session1` flow (Regime B).
6. `_show_upgrade_v2_dialog` (issue #6600: users don't re-read the doc
   after an update, so the information is pushed to them): AFTER the
   project is adopted and its session is loaded, one `msg_box_ex`
   reports the automatic upgrade, the backup file name, the imported
   session, and the v2 rule (project + external session cannot be open
   at the same time). `upgrade_project_file_on_disk` returns
   `(rewritten_on_disk, bak)` so the message states the exact outcome
   (a file that was not rewritten keeps the old format, so the dialog
   reappears on its next open — honest, the upgrade is pending). The
   "Open documentation" button calls `_open_plugin_doc_v2()`:
   `file_open` on readme/upgrade_v2.txt (`DOC_FILE_V2`) — a DEDICATED
   migration-guide file whose whole content is the v2 story, so it
   opens at the top; no section lookup / `set_caret` scrolling inside
   the long readme.txt. readme.txt keeps only a short
   "UPGRADE TO PROJECT FILE FORMAT V2" summary section that mentions
   the file (keep the file name in sync there; tests assert the file
   exists, that the readme mentions it, and that the dialog names it).
   No dialog for v2 files, and
   none when the open is aborted (validation errors, future-format
   files: those return before the upgrade runs).

---
## 9. Options, events, install.inf

- Options live in `settings/cuda_project_man.json`.
  `Command.options` (class attr) is the source of defaults;
  `__init__` merges the file on top; `save_options` writes back only
  keys that still exist in the defaults (stale keys from removed
  options are dropped automatically). `recent_projects` paths are
  stored macro-collapsed and expanded on load.
- install.inf: `[item2]`/`[item3]` subscribe the events (see §6 for
  the laziness rules). Commands live in `[itemN] section=commands`
  entries; `caption=&Project Manager\...` builds the Plugins menu.
  `menu=op` marks commands that also appear in CudaText's Settings
  menu — used exactly for `config` (Config...) and `config_proj`
  (Project properties...), nothing else. Commands needing a selected
  tree node are context-menu only and are not declared in install.inf.
- **Commands called by CudaText itself** (no install.inf entry, no
  caller inside this plugin — grep the plugin for callers and you find
  nothing, the callers live in the CudaText source, `formmain.pas` /
  `formmain_cmd.inc`, via `DoPyCommand('cuda_project_man', ...)`):
  - `open_dir(dirname, new_proj)` — a folder dragged from the OS file
    manager and dropped onto the editor (`DoFolderOpen`); adds the
    folder as a root node of the current project;
  - `new_project_open_dir()` — CudaText's "File - Open folder..."
    command (`DoFolderAdd`); makes a project from a picked folder in
    one step;
  - `show_panel` / `focus_panel` — the side-panel button
    (`[sidebar1] method=show_panel`) and its command entry.
  Removing or renaming any of these breaks a core integration with an
  AttributeError at runtime — this happened to `open_dir` once.
  When cleaning up "unused" methods, always search the CudaText repo
  for `'cuda_project_man'` string usages first.
- The panel context menu is built from `Command.menuitems`
  (caption, parent, node types, action, hotkey). Floors: the "Project
  file" and "Project sessions" submenus at the top (project row, and
  every row while `toolbar` is off), flat common commands (parents
  `nodes`, `dir`, `file`, `projnode`), ONE "More actions" submenu
  (parents `dir_more`, `file_more`, `extra`, plus `nodes` items that
  do not apply flat to the clicked node type), and flat panel commands
  (parent `''`). Parent `proj` feeds both the toolbar [Project file]
  menu and the context submenu (`fill_project_file_menu`). Session
  menus (toolbar + context submenu + Plugins submenu) are all built by
  `fill_sessions_menu`.
- `generate_context_menu` runs the flat groups in the order `dir`,
  `file`, `nodes`, then `projnode` on the project row: the clicked
  item's own verbs come first, the project-level ones (`Stop
  tracking`, `Clean up`) after them. The project row and an empty
  click have no dir/file group, so they start with the Add* items.
  `item_enabled` greys out `Stop tracking` without a selected node,
  `Clean up` while the root list is empty, the two close-foreign-tabs
  commands with no nodes, and `Reveal in file manager` on the project
  row / empty click with no project file. The "More actions" submenu
  is built as three runs (nested-node root verbs, object verbs,
  project-wide verbs) with a separator between them. `add_sep()`
  tracks `last_sep`, so no double separators. `menu_add()` (toolbar
  [Add to project]) shows the `nodes` Add* items from the same table.
- `menu_cfg()` is the toolbar sessions button, NOT the options dialog.

---
## 10. API for other plugins

- `cuda_project_man.project_variables()` → OrderedDict with `ProjDir`,
  `ProjMainFile`, `ProjMainFileNameOnly`, `ProjMainFileNameNoExt` and
  the user variables from Project properties. Used e.g. by ExtTools.
- `global_project_info` (module level) mirrors filename/nodes/vars/
  mainfile; updated by `update_global_data()`.
- **Settings vs state files.** `cuda_project_man.json` (the options
  file) keeps ONLY settings - values the user configures; every
  runtime STATE lives in `cuda_project_man_store.json` (module
  `store.py`), each subsystem in its own namespace: `favorites` (the
  whole Favorites data dict - this used to be the
  `cuda_project_man_favorites.json` file), `recent_projects`,
  `opened_folder`. All writers MUST go through `store_update(**kv)`
  (read-modify-write of their own keys only - the file is shared).
  One-way migrations run on load: state keys found in an old options
  file move to the store and are dropped from the options file; a
  leftover `cuda_project_man_favorites.json` is imported into the
  `favorites` namespace and removed. `Command._save_state()` persists
  the two Project Manager state keys (paths macro-collapsed, like the
  options file always did). `nodes` are the CURRENT
  TREE ROOTS in EVERY state - an opened project, the "Open folder"
  folder, "Add folder" folders with no project open (in-memory only).
  `filename` is EMPTY in the folder-only states while `nodes` still
  lists their folders: consumers (cuda_lsp reads this for its LSP
  workspaceFolders) must not treat an empty `filename` as "no folders"
  - filter the list with os.path.isdir, it also carries file nodes.
  In-place node changes fire APPSTATE_PROJECT_NODE_ADD / _DEL (see
  `update_global_data`'s docstring for the full event contract).

If you change these names, grep the CudaText ecosystem for users first.

---
## 11. Writing files

Every JSON write goes through `write_json_file(path, data)`:
write to `<path>.tmp<pid>`, then `os.replace()` over the target.
Either the file is replaced completely, or the previous complete file
stays intact and the OSError propagates to the caller (callers report
it). This is what keeps a crash / power loss / full disk from
destroying a .cuda-proj (nodes + all embedded sessions) or the options
file. Do not add bare `open(path, 'w')` + `json.dump` calls.

The upgrade path additionally makes a backup first:
`make_project_backup` → `<file>.bak`, or `<file>.<yymmdd_hhmmss>.bak`
when that name is taken; an existing backup is NEVER overwritten, and
when the backup fails the file is not touched (the project still opens
with upgraded data in memory; the disk is upgraded on the first
successful save).

---
## 12. Known non-obvious behaviors

- `action_save_project_as(path)` is the universal save: in-place saves
  and automatic saves (add node, properties, exit, ...) all funnel
  into it. It ends with `session_save_as(False, ...)` which saves the
  current session slot AFTER writing the file (the app's session write
  round-trips the JSON, so it must come last) and re-points the app
  session via `_set_session`.
- "Save project as..." to a new path first saves the active session
  into the OLD file, then carries `sessions`/`last_session` and the
  active session NAME over to the new file.
- `add_node` saves the whole project after each add (deliberate:
  roots survive a crash right after adding).
- `session_get_names()` reads the file from disk on every call — menus
  always reflect reality even if the app created/removed sub-keys.
- `tree_on_unfold` removes a root node from the in-memory project when
  its path no longer exists (the tree prunes dead roots); the file
  follows on the next save (including on_exit).
- `on_open_pre` returns False for `.cuda-proj` files — opening a
  project file from File>Open / command line opens it as a project
  instead of loading raw JSON into the editor.
- `DEF_SES` = `default<os-suffix>.cuda-session` (os suffix from
  `PROC_GET_OS_SUFFIX`).
- Sorting: `sort_order` is a module-level global consumed by
  `node_ordering_direntry` (perf: no attribute lookups in the sort
  key).
- The side panel is built ONCE per CudaText run, on the first
  `init_panel()` call (`init_form_main`: dialog, toolbar, tree, both
  icon imagelists, `icon_init`). CudaText has no API to recreate a
  docked plugin panel in place, so the file-type icon theme option can
  only take effect on a panel that does not exist yet — that is why
  the options dialog marks it with "(*)": a new file-type icon theme
  needs a CudaText restart. (Changed before the panel is first shown,
  it applies without a restart.)
- The TOOLBAR icons are different: `toolbar_icons_load()` can refill
  the toolbar's imagelist in place (it clears it with
  `IMAGELIST_DELETE_ALL`, re-adds the pngs and re-points the buttons
  with `BTN_SET_IMAGEINDEX`), so the "Toolbar icons" option applies
  immediately. It runs at panel init, after the options dialog, and
  from `toolbar_icons_refresh()` on every UI theme change
  (on_state/APPSTATE_THEME_UI): while a DEFAULT icon set is
  configured (`default_16x16` / `default_white_16x16`), the set is
  re-picked for the theme (a "black" theme gets the white icons, a
  "white"/"grey" theme the black ones; `toolbar_icons_effective()` /
  `get_theme_category()`, the latter estimates the category from the
  LUMINOSITY of the theme's EDITOR BACKGROUND color -
  `PROC_THEME_UI_DICT_GET` gives every UI color, the editor
  background is the surface dark/light themes always differ in; this
  color-reading detection is what the maintainer asked for, instead
  of new keys in theme files (PR #6636)). A non-default set never
  depends on the theme.

---
- The optional font-size options ('ui_font_size',
  'edit_font_size', empty = the engine defaults, the pre-option
  behavior): 'edit_font_size' covers every TYPING field - the panel
  filter, the Favorites filter, the edit rows of the options dialog,
  the recent/vars editors (dialog editor controls otherwise get the
  EDITOR font, DoControl_ApplyEditorProps - oversized for people
  editing at 15-16 px), and the one-line boxes grow with the font
  (utils.font_row_h). The panel's filter STATUS line (lbl_fstat) is
  in the EDIT domain too, not the UI one: it shows at the font the
  filter field renders (the override when set, else the field's own
  engine default, read from the control itself), and its row grows
  the same way (base height 17). 'ui_font_size' covers the panel
  tree and x button and the Favorites buttons/tabs/list (row
  heights included).
  The tree font is RE-applied in apply_panel_theme():
  ApplyThemeToTreeview resets the treeview font on every theme pass.
  The Favorites window is rebuilt by show_favorites() when the
  options changed - the hidden form is reused only while they stay
  the same, because every row height was computed from the fonts at
  build time.
  The Favorites list columns: TATListbox indents its whole column
  grid - the header captions and the engine-drawn cells - by its
  IndentLeft property (default 4 px, not DPI-scaled, not exposed
  via listbox_proc). The plugin's owner-drawn rows and the header
  divider hit-tests use the same origin (favorites.LIST_INDENT), or
  every row column sits 4 px left of the header's.
  The column SET is tab-dependent: the Files and Folders tabs show the
  'Attached projects' column (COL_PROJECTS, between Path and State),
  the Projects tab does not. The hidden column sits BEFORE State, so
  the tab's columns cannot be sliced off self.cols - FavoritesForm
  _col_const()/_live_col() map between the live (in-listbox) column
  indexes and the self.cols/COL_* constants (sort clicks and divider
  drags arrive with LIVE indexes, the drawing and widths use the
  constants), and _apply_columns/_live_cols remove the column instead.
  The FIRST column is COL_KEY ('#'): the quick-select labels
  (favorites.quick_label - 1-9, then bijective base-26 a-z, aa-zz,
  aaa-zzz, ...), assigned per VIEW position in fill_list and typed
  with plain keys in form_on_key (a type-ahead buffer with
  KEY_SELECT_PAUSE; _select_by_typed/_select_row select and scroll).
  COL_KEY is never hidden, so it needs no live/constant mapping.
  The options-dialog dropdowns are 'editor_combo' controls
  (TATComboEdit - a TATSynEdit subclass): the dialog 'font_size' prop
  works on them directly, so they follow 'edit_font_size' and their
  rows grow with it (a dropdown is a typing field - its engine
  default is the editor font, not the UI one; 'ui_font_size' owns
  nothing in this dialog). The buttons CANNOT follow the option:
  'button_ex' (TATButton) paints its caption from the global
  ATFlatTheme on every repaint (atbuttons.pas PaintTo), and
  button_proc() has no font action - no API exists to change one
  button's font size.

  The DEFAULT of a dialog editor control is NOT the GUI 'edit'
  height: the engine creates editor_edit/editor_combo/'editor' with
  the USER'S EDITOR FONT (proc_customdialog.pas
  DoControl_ApplyEditorProps: Font.Name/Size := EditorOps.OpFontName/
  OpFontSize), and multiline 'editor' boxes additionally get the
  editor LINE SPACING (proc_editor.pas EditorApplyOps: OptSpacingTop/
  Bottom). With a font option unset, the layouts therefore grow
  their rows/boxes to the REAL metrics, measured from the main editor
  (utils.editor_default_metrics: the char cell via PROP_CELL_SIZE,
  the line pitch via CONVERT_CARET_TO_PIXELS of two lines - skipped
  while word-wrap is on, a wrapped first line would inflate it;
  (None, None) = unmeasurable, the base heights stay).

  The pixel measures need a RENDERED editor - which the side panel's
  build at CudaText's startup cannot count on (no document yet, or
  nothing painted): the helper then reads the font DIRECTLY - the
  SIZE via ed.get_prop(PROP_FONT) (a plain property readable at any
  time; the engine assigns the raw points to every editor control,
  EditorApplyOps / DoControl_ApplyEditorProps) and the scale the
  engine applies for rendering (the per-editor zoom PROP_SCALE_FONT,
  0 = not zoomed, else the app's global font scale
  PROC_CONFIG_SCALE_GET - the same arithmetic as the engine's own
  listbox row, AppListboxItemHeight in proc_globdata.pas) - and
  estimates the cell (utils.font_size_to_cell, ~1.25 line-height:
  10 pt ~ 17 px at 96 ppi). The side panel is built even BEFORE the
  session's editors exist (the sidebar is restored first), so at
  build time even PROP_FONT has nothing to report: the panel instead
  reads the filter field's OWN font (Command._filter_editor_cell -
  the engine creates the field with the user's editor font at
  DLG_CTL_ADD time, raw points, no rendering needed; scaled by the
  app's global font scale via utils.app_font_scale() - parsed
  defensively, since dialog controls have no per-editor zoom; the
  field's own pixel cell PROP_CELL_SIZE is the fallback when
  PROP_FONT is unreadable on the control), init_form_main ends with
  apply_panel_fonts(), which grows the just-built row from it, and
  init_panel re-grows the row after docking/activation (the engine
  pass that resets the treeview font could re-apply stored props).
  The startup measurement has a plausibility floor: an EMPTY
  never-painted editor answers PROP_CELL_SIZE with garbage like
  (4, 4) (observed on a real build), so cells below
  utils.MIN_PLAUSIBLE_CELL (8 px) count as "not rendered" and fall
  through to the font estimates.

## 13. Drag & drop

Three directions exist; each uses a different mechanism. (A fourth one,
dragging selected TEXT from the editor onto the tree, was implemented via
dialog API events `on_drag_over`/`on_drag_drop` and REMOVED again: it was
not wanted. Dragging a ui-TAB onto the tree is not implementable in this
plugin: the tab dragging lives in the external ATTabs component.)

### a) Tree item → other applications (drag-out, Windows)

The tree control's `drag_files` property (dialog API). Setting it during
`on_mouse_move` makes CudaText start an OLE `DoDragDrop` with CF_HDROP
(the app defers it out of the mouse-move handler and checks the button
state, see `proc_customdialog_dummy`/`proc_windows_dragfiles`).

`_begin_drag_out()` sets the property on the first
`TREE_DRAG_THRESHOLD`-px move of a left-button press on a draggable
item, and remembers the dragged item/path in `_tree_drag_out_item` /
`_tree_drag_out_path`. IMPORTANT: the drag-out must start right on the
mouse drag, while the cursor is still over the tree — the tree control
does NOT receive mouse events once the cursor is outside its bounds, so
a "start the drag-out when the cursor leaves the tree" logic can never
fire (this was tried in 1.239.1 and broke the drag-out entirely).

### b) OS file manager → panel (drop-in of files)

Form event `on_drop_files` (dialog API, added in app 1.239.0). On
Windows the dialog form is registered as an OLE drop target
(`proc_ole_droptarget.AttachWithFilesHandler`): OLE routes a drop to
the deepest registered target, so the panel takes the files dropped on
it before the main window's handler (which opens them as editors).
`panel_on_drop_files()` receives the dict `{files, x, y, self_drag}`
(files = paths chr(1)-separated; x, y = drop position in the panel
form's client coords, -1 when unknown; self_drag = the drop is the
round-trip of the plugin's own drag-out, see c)) and runs each path
through `add_node` (dedup + save). Non-Windows goes through the LCL
`AllowDropFiles`/`OnDropFiles` support (best effort, no position).

### c) Inside the tree (inner drag&drop)

Windows: the inner drag&drop is the ROUND-TRIP of the drag-out from a).
Dropping the dragged node back onto the panel hits the panel's OLE drop
target; `proc_customdialog_dummy` recognizes it (the app's own
`DoDragDrop` is running at that moment, see `AppFileDragInProgress`).
The event is NOT fired from inside IDropTarget::Drop (that runs during
DoDragDrop; the plugin's modal confirmation dialogs there are unsafe):
the drop is recorded and fired by the drag-out code
(`ExecuteAppFileDrag` → `FirePendingSelfDropEvent`) right after the
OLE drag returned, with the exact drop position. When the drop was not
accepted by any drop target (eg no drop target resolved the release
position) and the button was released over the panel, the RELEASE
POSITION is reported as the self-drop instead (fallback), so the inner
drag&drop cannot get lost. Only the form which started the drag records
the drop-back; a drop of that drag on another form is ignored.
`panel_on_drop_files()` gets it with `self_drag=True`;
`_do_panel_self_drop()` converts the position from panel-form client
coords to tree client coords (live `x`,`y` of the tree control from
`DLG_CTL_PROP_GET`) and hit-tests the target node with
`TREE_ITEM_FIND_BY_POS`. Every failure is reported in the statusbar
(stale dragged node, unknown position, missing tree control, no node at
the drop position), so a broken inner drop can never be silent.

Non-Windows (no OLE drag-out exists): a hand-rolled state machine on
`on_mouse_down/move/up` (the LCL tree drag is NOT used — the treeview
must not start drags itself):

- `_tree_drag_press`: (x, y, hit-tested item) at mouse-down; item via
  the `tree_proc` API `TREE_ITEM_FIND_BY_POS` (added in app 1.239.0).
- move > `TREE_DRAG_THRESHOLD` px, pressed item draggable (has a
  data-path: not the project header, not a 'dummy') → mode `'inner'`;
  selection is saved, the drop target under the cursor is hit-tested
  and remembered in `_tree_drop_target`. The SELECTION IS NOT
  TOUCHED during the drag: the tree is multi-select, so a select
  would paint the hovered row and leave it painted after the cursor
  moved away (and the rows must not change under the gesture).
- `_drop_kind(src, tgt)` decides what a drop means, and doubles as the
  "is this a valid target" check: root→root /
  root→header = `reorder` (header = to the end of the list),
  child→folder = `move` (on disk, like Cut+Paste); everything else
  (file targets, self, own subfolder, own parent, root→deeper,
  child→header) is refused → no target, no drop.
- cursor leaves the tree → cancel the inner drag&drop, restore the
  saved selection.
- mouse-up: perform `_do_tree_drop` or cancel+restore selection.

`_do_tree_drop()` asks the user for confirmation before doing anything
(msg_box_ex):
- reorder: when the option "Sorting order" is not "none", first a
  dialog offers to disable sorting ("Disable sorting" / "Cancel";
  cancelling aborts the whole drag&drop — with sorting on, the manual
  order would be overwritten by the next refresh anyway). Then a dialog
  "Change the order of the node '...'?" ("Accept" / "Cancel").
- move: a dialog "Move '...' from folder '...' to folder '...'?"
  ("Accept" / "Cancel"); `_move_node_on_disk` keeps its safety checks
  (no overwrite, no move into itself / own subfolder).
- not-allowed drops explain themselves in the statusbar
  (`_msg_drop_not_allowed`).

The dialogs are shown AFTER the node paths have been read from the item
handles, and the operations work on paths (not handles), so the tree
rebuild done by `action_refresh` (called by the sorting dialog and by
the operations themselves) cannot invalidate anything.

Two LCL details the code compensates for (non-Windows inner drag):
- OnClick fires on mouse-up EVEN after a drag inside the control, and
  BEFORE OnMouseUp — `_tree_suppress_click` (set when the gesture
  starts, cleared on the click or on the next mouse-down) prevents the
  dropped-on node from being opened by that click.

### d) Unfold-on-hover during any drag (`TREE_UNFOLD_HOVER_SEC`)

Hovering a folded folder for `TREE_UNFOLD_HOVER_SEC` seconds during a
drag&drop unfolds it (`_drag_hover_tick`); the unfold triggers
`tree_on_unfold`, which rebuilds only that folder's children, so the
dragged item's handle (which lives elsewhere and must be visible to be
draggable) stays valid. Works for all drags which hover the tree:

- non-Windows inner drag&drop: positions from `tree_mouse_move`;
- Windows inner drag&drop (the OLE round-trip of the drag-out) and files
  dragged in from the OS file manager: positions from the form's
  `on_drag_over` event (dialog API, fired by the OLE drop target on
  DragEnter/DragOver, `(-1,-1)` on DragLeave).

A timer (`timer_proc`, `DRAG_HOVER_TIMER_MS`) runs the hover state
machine, NOT the events alone: the cursor is usually held STILL over
the folder, and a still cursor fires no mouse-move/drag-over which
itself could time anything. The session state lives in
`_drag_hover_kind`/`_drag_hover_pos`/`_drag_hover_self`; it is ended by
mouse-up (inner), `on_drag_over` with negative coords / `on_drop_files`
(OLE), and as a safety net by the tick itself when no mouse button is
held anymore (`PROC_GET_KEYSTATE`). For inner drags only nodes which
are valid drop targets (`_drop_kind`) unfold — the same nodes the
drop-target hit-test accepts; for file-manager drags any node unfolds
(navigation preview, like in OS file managers). The tick never changes
the tree selection, so no folder is left highlighted during or after
the drag.

## 14. Project file backups

Rotating backups of the whole .cuda-proj live in
`projman_backup.py` (`ProjectFileBackups`), options `backup_enabled` /
`backup_folder` / `backup_count`. See readme.txt ("Project file
backups") for the user-facing rules; the developer-facing ones:

- Trigger: `on_state(APPSTATE_SESSION_SAVE_AFTER)`, i.e. the app
  finished a session save — timer autosave, exit save, session
  switches, plugin `PROC_SAVE_SESSION` calls. The event fires for
  every save OPERATION, including ones that rewrote nothing
  (non-timer saves always set `bSessionUpdated` in the core), so the
  dedup is the (size, mtime_ns) of the file vs the newest backup
  (copy2 preserves mtime → survives restarts). While a project is
  open the saved session is always one of its slots (invariant 1), so
  "project open" is the only gating the handler needs.
- Coalescing: saves made while a `_with_backup_cause` command runs
  (`_backup_flow > 0`) are NOT backed up one by one — the handler only
  appends the current `project_file_path` to `_backup_pending`
  (normpath'd, insertion order kept), and the decorator's finally
  makes ONE backup per remembered file via `_backup_file_reported`, of
  the final on-disk state. Reason: one command can save several times
  — `session_save_as` (interactive) saves the currently active slot
  AND the new one, `action_save_project_as` into a new path saves the
  old project's slot and the new file's slot — and a backup per save
  would rotate the set on half-done states (the first copy after
  'Save session as...' lacked the session the command was creating;
  reported in the console as two identical-looking 'project backup on
  session save' lines for one click). Two files in one command (the
  Save-As case) still make two backups — two different project files,
  not a double. Saves with no command running (timer autosave, the
  exit save) are single saves and are backed up immediately. On exit
  two backups are made by design: one for the plugin's own exit save
  (full state, unsaved texts included) and one for the app's exit save
  right after it (the final file — the app's lighter rewrite does not
  delete the slot texts the plugin's save wrote, so the second copy
  supersedes the first, but a failed app exit save must not leave the
  last state unbacked, so both are kept).
- Reporting: an automatic backup prints ONE line to the console
  (`print`), never to the status bar — it can fire every ~40 s while
  typing. The line carries the trigger cause and the wall-clock time:
  `'Project Manager: project backup %s at %s: %s'` with
  `_time_am_pm()` (e.g. "by timer at 4:23:07 AM"). The status bar is
  reserved for the manual command's confirmation.
- Cause labeling: `_backup_cause` (instance str) holds the label of
  the session save in progress; `''` (the app saved on its own — the
  session autosave or the session manager) is reported as 'by timer'.
  `_with_backup_cause(cause)` decorates the Command methods which
  trigger saves themselves (`action_save_project`,
  `action_save_project_as`, `action_close_project`,
  `action_open_project`, `session_save_inplace`, `session_save_as`,
  `session_load`, and the tree-editing flows `add_node`,
  `action_remove_node`, `action_remove_deleted_nodes`,
  `_reorder_root_node`, `_move_node_on_disk`, `action_set_as_main_file`,
  `config_proj`, `on_delete_file`, plus `_create_project_file` /
  `action_save_session_as_project` for the new-project flows — all
  labeled 'on project save' except the switch-like ones); only the
  OUTERMOST decorated method of a flow sets the label (nested ones
  keep it), and it is restored on exit — the synchronous event
  dispatch inside `app_proc(PROC_SAVE_SESSION)` always sees the label
  of the action the user invoked. Before the tree-edit flows were
  decorated, their saves were mislabeled 'by timer' although no timer
  ran. `on_exit` pins it to 'on exit' WITHOUT restoring: the core
  fires OnExit first, then saves the session itself (formmain.pas,
  `DoOps_SaveHistory(..., ASaveSession=True)` right after the
  `DoPyEvent(nil, TAppPyEvent.OnExit, [])`) — so the app's own exit
  save is labelled 'on exit' too.
- Session saving must be ON for the PERIODIC backups: the core's
  autosave timer runs `((ui_session_save_interval>0) and
  ui_reopen_session) or ui_session_save_interval<0`, and only when a
  tab is modified (`IsAnyFrameTextModified`); with session saving
  disabled there are no periodic saves — only the switch/save/exit
  ones remain (documented in readme.txt, "Project file backups").
- The backup copies the on-disk file, never the in-memory mirror:
  after any write the disk file is the freshest complete state (§3,
  §11), and reading the mirror would duplicate tens of MB needlessly.
- The copy is atomic (temp + `os.replace`) and guarded by a JSON-tail
  check: a torn file (which §11 already makes impossible for plugin
  writes — the check covers foreign/truncated files) never enters the
  backup chain; warnings fire once per path until a backup succeeds.
- One set per project lives in `resolve_backup_dir(fn_proj, folder)`:
  relative folder values resolve against the project file's dir; both
  `/` and `\` are accepted as separators on every OS.
- `action_backup_project_now` (menu command, in the toolbar's
  [Project file] menu) is the same code path with
  `force=True`: it rotates even when the stat is unchanged. `force`
  bypasses BOTH gates of the automatic run — the `backup_enabled`
  option is skipped in `_backup_project_file`, and a `backup_count`
  below 1 is raised to 1 in `ProjectFileBackups.run` — so the manual
  snapshot always works and always keeps the single newest copy.

## 15. Trash and deletion safety (projman_trash)

`projman_trash.py` is the ONLY module that removes anything from the
disk — every delete of the plugin funnels through it, so the safety
policy is auditable in one file. The engine is the bundled Send2Trash
library (vendored in `libs/send2trash/`, BSD license, see
`libs/send2trash/LICENSE`):

- `send_to_trash(path)` — the normal delete. Moves the item to the OS
  trash (Recycle Bin / Trash / GIO-or-FreeDesktop-spec). NEVER deletes
  permanently: any failure raises `OSError` with a readable message,
  and the caller shows it — no caller ever falls back to a real delete.
  On Windows a `SHQueryRecycleBinW` pre-check REFUSES drives with no
  Recycle Bin (network/removable): the shell file operation would
  delete PERMANENTLY there, and Send2Trash's legacy backend has no
  guard of its own for that case (its modern pywin32 backend does —
  the `PreDeleteItem` sink blocks non-recycled deletes). On Linux,
  when Send2Trash's own FreeDesktop backend cannot handle an exotic
  filesystem (overlay/container layers can fool its `os.path.ismount`
  walk), `_trash_freedesktop_manual` retries the SAME spec-conforming
  trash move (device-walk + `/proc/mounts` real-mount check) before
  the error is reported.
- `trash_supported()` — True on Windows/macOS/Linux (a real OS trash
  exists), False on the other Unixes. The delete commands choose the
  dialog from it: True → the "Move to trash" confirmation; False →
  the warning dialog with the "DELETE PERMANENTLY" button.
- `delete_permanently(path)` — the ONLY permanent deletion in the
  plugin (`os.remove` / `shutil.rmtree`). It runs ONLY after the user
  pressed "DELETE PERMANENTLY" in that warning dialog — on an OS
  without trash support; there is no other caller, no fallback path.
- `trash_label()` — localized "Recycle Bin"/"Trash" for dialog texts.

Vendoring note: the vendored `send2trash` copy lives in the plugin's
`libs/` folder and is loaded as a PRIVATE subpackage of the plugin. Its
internal imports were rewritten to relative ones (`from .util import
...`, `from .mac import ...`), so `projman_trash` imports it as
`cuda_project_man.libs.send2trash` through the plugin package's own
`__path__` — like every other relative import of the plugin. NOTHING
is ever added to `sys.path`, and no top-level `send2trash` module is
ever registered: other plugins can neither see this copy nor shadow it
with their own, and this copy cannot shadow a real system-wide
Send2Trash installation. (Should the plugin ever be loaded NOT as a
package — an exotic embedder — `projman_trash` registers a synthetic
private host `_cuda_project_man_s2t` pointing at the plugin folder and
imports `_cuda_project_man_s2t.libs.send2trash` instead; `sys.path`
stays untouched either way.) Python >= 3.8 is
required (Send2Trash 2.2.0). The dialogs are `msg_box_ex()` calls —
custom captions, custom button lists, an icon, a focused-button
index, and a 0-based button index (or `None` when cancelled) as the
result.

### API additions this plugin depends on (app 1.239.0)

- `dlg_proc` form event `on_drop_files` (dict data: files/x/y/self_drag)
- `dlg_proc` form event `on_drag_over` (dict data: x/y/self_drag)
- `tree_proc` action `TREE_ITEM_FIND_BY_POS`
- `app_proc` commands `PROC_PROJECT_NODE_ADD` (178) /
  `PROC_PROJECT_NODE_DEL` (179): fire the new app events
  `APPSTATE_PROJECT_NODE_ADD` (48) / `APPSTATE_PROJECT_NODE_DEL` (49)
  to the other plugins (exposed in `cudatext.py` too). This plugin
  fires them from `_fire_project_nodes_added` / `_fire_project_nodes_removed`
  — once per finished operation, after `update_global_data()` refreshed
  `global_project_info`, so an `on_state` listener already sees the new
  node list. `add_node` is the single funnel for additions; removals
  fire from `action_remove_node`, `action_remove_deleted_nodes` (once
  per batch), `tree_on_unfold` (its file-node cleanup), `on_delete_file`
  and `_move_node_on_disk` (DEL+ADD, the path was replaced). A pure
  reorder of root nodes (`_reorder_root_node`) fires nothing — the
  same nodes, only their order changed.

---
## 16. Options dialog + toolbar internals (issues #6633/#6634)

- The options dialog is resizable (`border: DBORDER_SIZE`) with an
  `on_resize` handler that refits the options `scrollbox` and re-pins
  the OK/Cancel buttons to the dialog bottom. Every option control is
  parented DIRECTLY into the scrollbox (no intermediate panel), so
  TScrollBox.AutoScroll shows/hides the scrollbar from the children
  bounds - the pattern of the reference plugin the user attached.
- The dialog opens at the fixed `DEF_CLIENT_H` client height
  (projman_dlg.py); on small screens `_monitor_client_h()` lowers it
  (monitor minus taskbar minus title bar, all sanity-checked). A
  broken monitor API is simply ignored - the dialog then keeps the
  default size, never the full content height.
- The boolean options are drawn checkboxes without image files, one
  SANDWICH of two `colorpanel` controls per square: the OUTER panel
  draws only the 1 px border (ButtonBorderPassive blended 40% toward
  the theme's text color - plain ButtonBorderPassive is nearly
  invisible on grey themes), the INNER panel (1 px inset) carries the
  '✓' glyph caption in the text color. Two panels are needed because
  TATPanelColor paints a caption with Canvas.TextOut, whose text
  BACKGROUND (the panel's fill brush, as large as the text extent) is
  not clipped - on a single 15 px panel the glyph extent overpainted
  the border ring, so a CHECKED box lost its border; the inner panel
  is clipped 1 px inside the ring. A click on either panel or on the
  caption label toggles the option.
- The group separator lines are 2 px `colorpanel` fills EXACTLY as
  wide as the option rows. They were labels with a 92-character '─'
  caption before - that text renders wider than the scrollbox, which
  made TScrollBox show a horizontal scrollbar although every option
  control fits.
- The file-type icon theme applies without a restart:
  `tree_icons_reload()` clears the tree's imagelist, re-runs
  `icon_init()` (which re-reads the option, the set's icons.json and
  resets the ext->index cache), re-fetches the ICON_* indexes
  (`_tree_icon_constants()` - the indexes change on every refill) and
  rebuilds the tree via `action_refresh()` (not `_int`: it keeps the
  folds and the selection and handles an active tree filter). The
  other tree-affecting options (sorting order, ignore masks, hidden
  files) apply through a plain `action_refresh()` - `config()`
  dispatches on whether the icon theme changed.
- The "Project sessions" toolbar button uses `sessions.png` (the
  feather-"layers" geometry: three stacked sheets, one per saved
  state - the old gear read as "settings"). A 3rd-party icon set
  without a newer file (sessions.png, star.png, locate.png) falls
  back to the default set's copy in `toolbar_icons_load()`, so no
  button ever ends up blank.
- The `toolbar_theme` option value `auto` (the default) is resolved
  to `default_16x16` / `default_white_16x16` by the UI theme's color
  category (detected from the editor background luminosity, see
  `get_theme_category()`) in `toolbar_icons_effective()`; every other
  value -
  including the two default sets themselves - is used as a FIXED set
  (only `auto` follows the theme; before this round both default sets
  auto-switched). The options dialog lists `auto` first with a
  friendlier label (display list and value list are separate, like
  the sorting combo). `migrate_loaded_options()` one-time-moves the
  stored OLD default `default_16x16` to `auto` (flagged by the
  `_toolbar_theme_migrated` option key): under the old semantics that
  value meant exactly "auto", so the migration is
  behavior-preserving, and a `default_16x16` chosen under the NEW
  semantics is never touched again.
- The toolbar is 6 icon buttons now: [Recent projects] [Project file]
  [Add to project] [Project sessions] [Show current file in project
  tree] [Favorites]. The [Project file] button (the old [Open project]
  icon, open.png) shows a popup menu filled by `fill_project_file_menu()`
  - the single source of the "Project file" items, used by the toolbar
  menu and the context submenu (the separate [Save project] button is
  gone; the tree menu shows a flat Save project on the project row and
  on an empty click, from the same table entry). [Add to project]
  (add-dir.png) shows every Add* command via `menu_add()`, so no add
  command is lost. The sync button uses `locate.png`, a crosshair - the
  standard "locate the current thing" metaphor (the old sync.png was
  a "send/share" arrow).
- The group separator colorpanels have their y SNAPPED up to a
  multiple of 8 layout px: DPI scaling (DLG_SCALE -> LCL
  AutoAdjustLayout) rounds every control's scaled Top and Bottom
  independently with round-half-to-even, so a 2px panel renders 2px
  or 3px thick depending on its y phase - at 125% the four
  separators rendered 3,2,2,3 px (measured in the user's screenshot).
  Separators sharing one phase (mod 8: 8px at every 25% scale step
  stays an even integer, fixing phase AND rounding parity) always
  render equally thick at any scale CudaText offers.
- Toolbar icon spacing: `TOOLBAR_ICON_SPACING` (unscaled px) sets
  every icon button's width to icon size + 2x its value via
  `button_proc(BTN_SET_WIDTH)` - REPLACING ATFlatControls' own
  default (icon + GapForAutoSize = 8 px per button, too wide for the
  panel's factory width). The button centers its icon, so the width
  becomes an even gap at both sides. The toolbar's UpdateControls
  (behind every `toolbar_proc(TOOLBAR_UPDATE)`) recomputes icon-only
  widths, so `toolbar_apply_icon_spacing()` must run after every
  toolbar update: at panel init and after every `toolbar_icons_load()`.

## 17. Error handling policy

An exception is never swallowed silently - a crash must be visible so
it can be fixed. Every `except` handler in the plugin is one of these
forms (the AST-based policy test scripts/test_projman_errors.py checks
the rules on every run):

- NARROW: it catches only the expected error type (OSError,
  ValueError, TypeError, ImportError, ...) and falls back on purpose -
  the type documents what is expected (an unreadable folder during a
  scan, a drag payload without coordinates, ...).
- REPORT: it calls `log_error()` from utils.py - full traceback
  to the console, one-line hint to the status bar - where raising
  would be worse than the bug itself (paint callbacks, the background
  filter thread, per-keystroke refreshes).
- ESCAPE: no handler at all (or a re-raise): CudaText catches uncaught
  plugin errors and shows them in a box with the traceback - the most
  visible option, used wherever nothing speaks against it.
- SILENT ON PURPOSE: an `# intentional silence:` comment with the
  reason sits on the handler (greppable). The intentional silences
  are: old-CudaText API compat (the theme dict, UI scale, monitor
  size, the 'ex3'/'cursor' props, editor_edit controls,
  APPSTATE_THEME_UI), optional modules/plugins (ctypes, cudax_lib,
  the send2trash probing, Find in Files), routine per-entry scanning
  (permission errors are normal), best-effort cleanup (temp files,
  .trashinfo), the documented hot-path contracts of the filter field,
  and the dialog-closing races when the options are read back.

The same principle protects user data in the Favorites: a CORRUPT
favorites.json raises ValueError from `_read_json`, `load()` renames
the file to `.corrupt` (and starts empty) - when even the rename
fails, the core goes read-only and `save()` refuses, so an empty list
is never written over the user's data. A merely MISSING file returns
None and stays silent (a fresh install is not an error).

## 18. The OS name order and the hideable attachment columns

Two 2026.11.28 features that touch module-level invariants:

### The tree's "by name" order (projman_os_sort + libs/natsort)

The user asks for the OS file browser's order, not Python's plain
string order (`'file1' < 'file10' < 'file2'`): `sort_order == 'name'`
builds its key with `os_name_key(path.name)` (projman_os_sort.py) in
BOTH sort-key functions - the module-level `_direntry_ordering`
(the background filter worker) and `Command.node_ordering_direntry`
(the UI thread). Every other order (extension, size, dates) still
uses the old plain keys, and the final tiebreak stays `name.upper()`
so two names with equal OS keys (a case-insensitive collision) keep a
deterministic order. IMPORTANT: all keys of one sorted() call must
come from the SAME branch - a mixed key list (some OS keys, some
plain strings) would raise TypeError mid-sort - which is guaranteed
because the loader resolves once, before the first key is built.

The engine is the bundled natsort library (vendored in `libs/natsort/`,
MIT license, see `libs/natsort/LICENSE`; version 8.4.0, pure Python,
no hard dependencies, Python >= 3.7 so the plugin's Python 3.8
minimum is safe - `fastnumbers` and PyICU are optional extras that
simply speed it up / improve the macOS-Linux collation when present):

- Windows: the OS's own `StrCmpLogicalW` via ctypes - the exact
  Windows Explorer comparison.
- macOS / Linux: the PyICU collator with numeric collation when the
  `icu` module is importable, else natsort's OWN built-in fallback -
  its natural sort with `ns.LOCALE | ns.PATH | ns.IGNORECASE`. The
  library ships that fallback for every OS, so no extra fallback code
  was needed; any OTHER OS (*BSD, ...) gets the same fallback.
- any failure to load the vendored copy: `os_name_key` silently
  returns `name.upper()` - the exact old order of the tree, so a
  broken copy degrades, never crashes.

Vendoring note: the same rules as send2trash's (see section 15): the
`libs/natsort` internal imports were rewritten to relative ones
(`from .natsort import ...`, `from .compat import locale as
compat_locale`, `from ..unicode_numbers import ...` in compat/), so
`projman_os_sort` imports it as `cuda_project_man.libs.natsort`
through the plugin package's own `__path__`. NOTHING is ever added to
`sys.path`, no top-level `natsort` module is registered, and the
loose-module fallback host is `_cuda_project_man_natsort` (the
send2trash one is `_cuda_project_man_s2t` - one private host per
vendored library, nothing shares).

### The hideable attachment columns (favorites.py)

Option `favorites_show_attach_cols` (default False = hidden) hides the
Favorites window's COL_PROJECTS column - 'Attached projects' on the
Files/Folders tabs, 'Attachments' on the Projects tab. The
listbox_ex engine cannot hide a column (a width of 0 means
AUTO-STRETCH there, not hidden), so the column is DROPPED from the
engine's column list. The invariants that keep this safe:

- `self.cols` always keeps ALL 7 slots (widths, indexes) in both
  modes; `_eng_cols()` builds the 6/7-slot engine list, `_ecol` /
  `_lcol` map logical COL_* <-> engine indexes, `_live_cols` /
  `_col_bounds` / `_apply_columns` work on the ENGINE list.
- `_ecol(COL_PROJECTS)` returns None while hidden (not a silently
  wrong slot) - a caller that forgets the guard fails loudly.
- The columns LEFT of COL_PROJECTS (key, check, star, name, path)
  never shift: their engine index equals their logical index in both
  modes, so the checkbox/star hit-tests need no mapping.
- The resize dividers and the header clicks report ENGINE indexes:
  `_lcol` converts before any `self.cols` / `COL_MIN_W` access (which
  are 7-slot logical).
- The option is read fresh from cuda_project_man.json on every window
  build/show (`_attach_cols_opt`, like `_font_opts`), and
  `Command.config()` calls the module-level `apply_column_options()`
  after the options dialog's OK so an OPEN window follows it live -
  no rebuild needed, everything column-related is dynamic.
- The attachments keep working while the columns are hidden: the
  links, the attach/detach commands, "List attached files/folders..."
  and the filter's search over the attachment text are data-driven,
  only the painting/header cell of the column is gone.

---
## 19. The folder auto-refresh engine and the folder watcher

Two INDEPENDENT triggers, ONE pipeline. Every trigger only QUEUES a
folder path; the queue (`_autorefresh_queue`) applies the valves
(per-folder TTL, circuit breaker - `watcher=True` events bypass only
the TTL, `fresh=True` user actions bypass both), the `FolderScanner`
(projman_autorefresh.py) scans it in main-thread time slices, and
`_autorefresh_apply` diffs the rows in place under TREE_LOCK. There
is NO plugin-owned poll in ANY configuration: Project Manager is a
builtin of the same builds that carry the dirwatch mode API, and
every watcher mode - 'poll' included - is an ENGINE mode (the
plugin passes the mode to DIRWATCH_START; the engine's own watcher
thread does every poll, and only real changes arrive as events).

- Interaction triggers (click / resting key selection / expand /
  app-activate / panel re-show), the 'autorefresh' option:
  `projman_autorefresh.py` holds the helpers; the state lives on
  the Command (`_ar_*` class attrs, so a pickled command from an
  old session keeps working).
- Engine watcher (`projman_dirwatch.py`, the 'watcher_mode' option,
  INDEPENDENT of 'autorefresh'): CudaText's `dirwatch_proc` - native
  ReadDirectoryChangesW on Windows, the engine's own background poll
  on the other OSes and on the folders which reject the native API,
  whichever way the watcher MODE asks for (below). `FolderWatcher.
  reconcile()` diffs `_dw.desired_folders()` (BFS over the UNFOLDED
  nodes plus the STANDALONE files - see below - the project section
  first, the Favorites section with the leftover budget, dedup by
  `watch_key`, cap 512 of the engine's global 1024)
  against the armed watches; one cached closure per watch subject
  STARTs and STOPs its watch (the engine keys a watch by callback
  string, the cudatext.py wrapper keys that by `str(callable)` - a
  fresh closure for the same subject would LEAK the old watch,
  never rebuild closures for live watches). START carries the MODE's
  DIRWMODE_* constant (`engine_mode()`; see below), the
  `poll_interval()` ms (the 'watcher_interval' option, default
  60000; 0 = the app's ui_notif_time; only the poll faces use it)
  and the `notify_filter()` mask (name bits, plus LAST_WRITE under
  `_dw.MOD_SORTS`) - a filter or interval change re-STARTs the
  SAME closure, the API moves an already-watching callback to the
  new params (the engine keys its folder RECORDS by (path,
  recursive, filter, kind), so the old record dies with the old
  watch). `DIRWEVENT_ERROR` is the engine
  dropping a watch - a native-KINDED watcher which degraded (the
  'native' mode's NORMAL path; impossible for the fallback and
  poll kinds), or a watch dropped by a LIVE MODE MIGRATION which
  hit the engine's folder budget (any kind can get it there); the
  handler's `FolderWatcher.forget()` does the
  bookkeeping drop + STOP (the STOP is what releases the
  wrapper's callback pin), and the next reconcile retries the
  subject. A GET_LIST answer is matched by our own RECORD
  (`FolderWatcher._own_records`), never by path alone: every
  watch of ours is STARTed with its own unique TAG
  ('projman:<id>:<n>', kept across re-STARTs of the same watch),
  and the engine echoes the tags of a record's plugin watches in
  its 'tags' field - so the record carrying our tag is exactly
  OUR watch's record, and another watcher of the same folder
  (e.g. the app's own opened-file watching with its own mask, or
  another plugin's poll watch of the same path) either is a
  DIFFERENT record or SHARES ours with a tag of its own - neither
  can be mistaken for ours, whatever mask, mode or recursion it
  uses, and the tag travels with the request through every re-
  START and every live mode migration (the record's `mode`
  field says which face serves it right now).
  The one-time
  status announcement suffix (`mode_suffix()`: ', native' /
  ', polled') is answered from the LAST reconcile's own records
  (the `_native_keys` cache) - never by GET_STATE, which
  summarizes the WHOLE engine (other plugins' and the app's
  records included) and says nothing about which record is ours;
  the watches are armed whatever any state says.
  Reconcile hooks: `action_refresh` (full rebuild, immediate),
  `tree_on_unfold` / `tree_on_fold` (debounced 300 ms -
  programmatic TREE_ITEM_FOLD/UNFOLD also fire these events, the
  engine's BlockedOnFold blocking is commented out), the panel
  init, the options-apply path, and the head of every app-focus
  round. Events land in `Command._dirwatch_event` in the MAIN
  thread (signature: tag, path, filename, action, native, is_dir -
  the last two not forwarded: every kept LEVEL event just means
  'rescan the level'; a single-FILE watch's events flip the node's
  red '!' icon instead - REMOVED dead, ADDED (and the case-only
  RENAMED of the poll face) alive, MODIFIED dropped); ERROR runs
  first (bookkeeping), a drag/filter/apply
  DEFERS the level events instead of dropping them (below), the
  inactive app drops the rest, a MODIFIED under a non-MOD sort is
  dropped;
  a hidden PANEL does NOT drop events - the engine already did
  the disk read, and applying to the hidden tree is cheaper than
  healing it on the panel's next show.

THE 'watcher_mode' OPTION (the options-dialog dropdown):

- 'native_fallback' (the dropdown's "Auto", the default) - START
  with DIRWMODE_NATIVE_FALLBACK: native events where the API works,
  the engine's own background poll where it does not (a folder
  which rejects ReadDirectoryChangesW, and every watch on
  non-Windows, where the engine turns the whole mode into a poll
  watch - the API does not exist there). The native API is retried
  whenever the watch is re-STARTed (a fold/unfold, an option edit);
  the engine does not probe the share on a timer. The old config
  value 'default' (the removed "Default (CudaText ui_notif_mode)"
  mode) normalizes to this one (`mode_of`). The plugin does NOT
  read the app's "ui_notif_mode" option at all: the watch's own TAG
  in the GET_LIST answer is the identification (see `_own_records`),
  and the record's `mode` field (read per reconcile from GET_LIST)
  says which face serves the watch right now. `mode_suffix` (the
  ', native' / ', polled' status tail) is answered from the
  `_native_keys` cache, never by GET_STATE.
- 'native' - START with DIRWMODE_NATIVE: ReadDirectoryChangesW or
  nothing. On non-Windows the START itself returns False (the API
  contract), so NOTHING is watched; a Windows folder which cannot
  run the native API fails the START (its record is 'dead') or
  dies later with one DIRWEVENT_ERROR - either way the folder
  keeps the interaction triggers and every reconcile retries it
  (the share may come back). A native-kinded record is NEVER
  served by polling - the engine kills it with DIRWEVENT_ERROR
  instead - so no plugin-side gate or post-check is needed.
- 'poll' - START with DIRWMODE_POLL: the native API is never
  tried, the engine's watcher thread time-stamp-polls every watch
  at `poll_interval()` and delivers real changes as events - the
  watches sit in the engine's GET_LIST like any others (kind
  'poll'), and the deactivation suspend / focus-round resume
  treat them exactly like the degraded fallback records.
- 'disabled' - `_dw.available()` is False, `_dirwatch_stop_all`
  tears everything down.

WHAT is watched - every node the tree SHOWS, each with the cheapest
watch that covers it: every UNFOLDED folder node (a level watch,
`desired_folders` walks the project section breadth-first, then the
Favorites section with the leftover budget - an unfolded favorite
folder is a watched level like any other), and every FILE node whose
parent is NOT a watched level - a file root ("Add file...") or a
favorite file - as a SINGLE-FILE watch: the engine watches the
file's PARENT folder and delivers only that filename's events (the
DIRWATCH_START path may name a file), and those events flip the
node's red '!' icon (`_file_nodes_mark` / REMOVED-dead,
ADDED-alive) instead of queueing a level rescan. A file under a
watched folder level needs no watch of its own (the level watch
reports its add/remove/rename); a folded folder and a dead node are
never watched. The interaction triggers follow the same map
(`_autorefresh_folder_of_item` follows the TREE parent, not the
disk parent; a standalone file node's click/keynav verb is the
existence flip, `_autorefresh_file_flip_item`), and the focus
round's existence pass covers the favorites' children too.

THE NATIVE SKIP of the interaction triggers
(`_autorefresh_native_covered`): a folder whose watch runs
ReadDirectoryChangesW RIGHT NOW (the reconcile's cache,
`FolderWatcher._native_keys` / `is_native()`: the GET_LIST records
matched as our own with mode 'native' - see `_own_records`)
needs no lazy click/key-nav re-scans - every change of the
level already arrived as an instant event. Two-sided by design: a
folder whose watch is missing, poll-faced or breaker-locked KEEPS
its triggers (poll is slow by design - the interval may be raised
BECAUSE the triggers cover the attention; the click is the escape
hatch which bypasses a breaker window), and the focus round is
NEVER skipped - it is the healing net. The cache can go stale when
a folder degrades between reconciles: the next reconcile refreshes
it, the poll face still delivers events, the focus round still
re-reads - the worst case is one skipped click.

DEFERRED EVENTS (`_dirwatch_deferred` / `_dirwatch_pump_deferred`):
an event which arrives while a drag, a filter session or the
applier's own refill owns the tree is DEFERRED, not dropped - rows
must not move under a gesture, but the change is real, and a plain
drop could rely only on the interaction triggers healing it, which
the native skip took away for natively watched folders. The set is
pumped (queued with watcher=True - TTL bypassed, breaker kept) at
the points where the tree becomes stable again: the head of every
stable reconcile, the end of a drag, and the end of every applied
scan (`_autorefresh_pump` - which guards against the pump having
started the next scan already). The end of a drag has THREE signals,
because the Windows drag-out is an OLE round-trip which delivers no
mouse-up to the tree: the drop event (`form_drop_files`: a drop onto
the panel, our own node or files from the OS file manager),
`tree_mouse_up` (the mouse-tracked inner drag&drop of non-Windows),
and the hover timer's "no mouse button pressed anymore" check
(`_drag_hover_tick`: a drop into another application, a cancelled
drag). All three end in `_end_drag_gesture`, which forgets the drag
state and pumps. The timer's call is the `late` one: it keeps the
dragged-out subject for one grace window, because the OLE drop event
is fired right after `DoDragDrop` returns and a pending window timer
can be dispatched between the button release and that event - an
immediate clear would make `form_drop_files` reject the plugin's own
drop. ONE timer serves both needs, the pump retry
(`_dirwatch_pump_soon`, `DIRWATCH_PUMP_RETRY_MS`): every pump point
which still sees a gesture arms it instead of returning silently, so
the accumulated folders are never lost to a mistimed pump point
(`_dirwatch_pump_fire` re-runs the pump; no retry without a tree -
the next stable reconcile pumps then). The same retry ends the grace:
`_drag_out_released` says the kept subject is stale when no drag runs,
no mouse button is down and the grace passed, and the pump then
forgets it before it queues the events. That is what applies a drop
into another application - no drop event ever reaches the panel, so
only the retry clears the stale subject and pumps it. The check runs
in `_drag_out_settle`, called from `_autorefresh_state_blocked` (the
question every trigger asks) and from the pump, NOT only from the
retry timer: `form_drop_files`, `_autorefresh_reset` and
`_dirwatch_stop_all` stop that timer, and a kept subject whose timer
was stopped early would block every auto-refresh forever otherwise.
`_autorefresh_reset` drops the set (a full refresh re-reads every
visible level, the deferred events' result is produced directly),
and the 'disabled' mode clears it in `_dirwatch_stop_all`.

SUSPEND / RESUME around the app's deactivation
(`_dirwatch_suspend_poll` on on_app_deactivate): the watches
served by POLLING are stopped, because a poll is a cost which
runs whether or not anything changed, and a backgrounded app has
nobody looking at the tree. Which of OUR watches poll is answered
per record by DIRWATCH_GET_LIST - never by GET_STATE, which
summarizes the WHOLE engine (other plugins' and the app's records
included) and says nothing about which record is ours: the
records matched by `_own_records` with mode 'poll' (or 'dead',
defensively) are stopped (`suspend_poll_watches()`). The watches
served by ReadDirectoryChangesW stay armed - the kernel queues
their events, the idle cost is near zero. The events of the
inactive gap are dropped by the app-active guard, and nothing is
lost by design: the tree does not need the events, it needs to be
CORRECT - the app-focus round re-reads the visible levels from
disk (the truth), and its head reconcile re-arms the suspended
watches with a fresh silent snapshot (a stopped watch is simply
absent from the FolderWatcher bookkeeping, the reconcile diff
STARTs it again). That fresh snapshot is taken AFTER the gap's
changes, so the gap can never produce events - which is why a
suspend which stopped something sets `_dirwatch_gap`, and the
next `_autorefresh_on_focus` runs its content round UNTHROTTLED
once (the normal AUTOREFRESH_FOCUS_MIN_SEC throttle exists for
alt-tab spam, not for a gap nobody watched); the flag is cleared
when that round really runs, and by `_autorefresh_reset` /
`_dirwatch_stop_all` (a full refresh re-reads the truth, a dead
watcher has no gap).

The option gates: `_autorefresh_blocked(watcher)` routes the
'watcher_mode' option (anything but 'disabled' - `_dw.available()`)
to the watcher's paths (reconcile, events) and the 'autorefresh'
option to the interaction triggers; the shared mid-gesture guards
(drag, filter, rows being applied) live in
`_autorefresh_state_blocked()` and block every trigger. The
app-focus round (`_autorefresh_on_focus`) runs whenever EITHER
option is on - it is the watcher's healing net - skips its scan
halves for a hidden panel (the watcher's events still refresh the
hidden tree in every mode, 'poll' included - the engine already
did the disk read), and is throttled to one round per
AUTOREFRESH_FOCUS_MIN_SEC.

- `on_exit` and every tree-clearing flow end in `action_refresh`,
  which reconciles with an empty desired set - no watch outlives
  its tree. A failed DIRWATCH_START (folder gone, engine budget
  full) is retried on the next reconcile by design.
