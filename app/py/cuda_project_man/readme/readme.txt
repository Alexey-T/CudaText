Project Manager for CudaText
============================

A side-panel plugin for CudaText that lets you group folders and files into
"projects" (files with the .cuda-proj extension). A project stores the
top-level paths you add (folders and files), plus optional sessions that
remember which tabs were open and how the editor was configured.

The plugin lives in the "Project" side panel. Activate it via the sidebar
icon, or via the menu: Project Manager > Show Project panel.


QUICK START
-----------

1. Plugins > Project Manager > Create new empty project... - pick where
   to save the .cuda-proj file.
2. Right-click in the panel and use Add folder... / Add file... (or drag
   folders from the OS file manager onto the panel).
3. Browse the tree, click files to open them; save with "Save project".
4. Optional: right-click a file > Set as main file; bookmark often-used
   items in Favorites; keep several named sessions per project.

Nothing you delete from this panel is removed permanently on Windows,
macOS or Linux - see "DELETING AND TRASH SAFETY" below. (On the rare
OSes without a trash the plugin warns you explicitly before any
permanent deletion.)


------------------------------------------------------------------------------
DELETING AND TRASH SAFETY
------------------------------------------------------------------------------

On Windows, macOS and Linux no command of this plugin ever deletes a
file or folder permanently.

- Deleting a file or folder INSIDE a node (the "Delete" context-menu
  item, or the Del key) moves it to the OS trash - the Recycle Bin on
  Windows, the Trash on macOS and Linux. The confirmation dialog's
  button says "Move to trash" (not a bare "OK"), and its text reminds
  you that the item can be restored from there. Restore it with your
  file manager whenever you need it back. If the move is not possible
  (a drive without a Recycle Bin, a locked file), an error dialog
  explains why and NOTHING happens to the file.

- On an operating system WITHOUT trash support (e.g. the BSDs,
  Haiku) the delete command shows a DIFFERENT dialog: a warning icon,
  the explanation that this OS cannot move items to the trash and
  that the deletion would be permanent, and the buttons
  "DELETE PERMANENTLY" and "Cancel". The file is permanently deleted
  ONLY after you press "DELETE PERMANENTLY" - and this is the only
  permanent deletion the plugin can ever perform.

- A TOP-LEVEL NODE (a root folder/file you added to the project) cannot
  be deleted from here at all: the "Delete" item does not even show for
  it. Pressing Del on it (or running any delete command on it) asks
  "Are you sure you want to stop tracking this file/folder?" (the
  button says "Stop tracking") and then only untracks it - the entry is
  removed from the project tree, while the file/folder itself stays on
  the disk, untouched. Re-add it any time with Add folder... /
  Add file....


------------------------------------------------------------------------------
CONCEPTS
------------------------------------------------------------------------------

Project file (.cuda-proj)
  A JSON file that stores:
  - nodes: list of top-level folders/files you added (the project "roots")
  - vars: optional name=value variables used by macros
  - mainfile: optional path to the project's "main" file
  - unfold: which tree nodes should be expanded
  - last_session: name of the session that was used last
  - sessions: named sessions, each storing tab layout, cursors, etc.

  The tree only shows root nodes and their contents, which are read from
  the disk on demand - not stored in the project file. This keeps
  project files small even for huge codebases.

Session
  A saved snapshot of the editor state: which tabs are open, in which
  groups, cursor and scroll positions, etc. Each project can have
  multiple named sessions; they live inside the .cuda-proj file. The
  default CudaText session (default.cuda-session) is separate and is
  used when no project is open. While a project is open, only that
  project's sessions are ever loaded or saved: switching to a foreign
  session (from another session-manager plugin) detaches from the
  project silently, so the project's saved sessions can never be
  overwritten by it.

Opened folder ("Open folder")
  "Open folder" (CudaText's File-menu command, the OS file manager's
  "Open in CudaText", or 'cudatext <folder>' on the command line) opens
  the folder in the Project panel as just a folder: no project is
  created for it, and nothing is written inside the folder (no
  .cuda-proj file, no .cudatext/ backup folder). Only one folder is
  open this way at a time - opening another folder closes the previous
  one. The folder is remembered and shown again after a CudaText
  restart; "Close project" with no project open closes it. While such
  a folder is open, the tree root reads "Folder (No project)" - a plain
  untitled "Add folder" tree reads "(No project)" and does not survive
  a restart.

  A folder is not a session: while it is open, the current external
  session (usually default.cuda-session) keeps owning the tabs - files
  opened from the folder simply become tabs of that session. When a
  project is open and a folder is opened, the project is closed first
  (its session is saved into the project file, the default session
  loads), so the panel shows only the new folder; opening a project
  closes the opened folder. When the opened folder carries .cuda-proj
  file(s) in its top level, a project is opened instead of the plain
  folder: the project named after the folder wins; else, if the folder
  carries exactly one project, that one; else a dialog lists all of
  them for you to choose (cancelling the dialog opens the plain
  folder).

  A folder dragged from the OS file manager onto the editor - or onto
  the Project panel - works differently: with a project open it is
  added to that project (as before); with no project open it is opened
  the "one folder" way.
  "Add folder..." always adds to the current project, it never replaces
  the opened folder.

  Opened folders also enter the "Recent projects" list; clicking such
  an entry opens the folder again.


------------------------------------------------------------------------------
UPGRADE TO PROJECT FILE FORMAT V2
------------------------------------------------------------------------------

Project files (.cuda-proj) carry a "version" key since format v2; files
written by older plugin versions have no version key and are upgraded
automatically the first time they are opened - no confirmation is asked,
the open is never blocked. The upgrade is lossless: a backup of the
original file is saved next to it ("<file>.bak"), the missing standard
keys are added, your currently open tabs are saved into the project as
its first internal session (named after the external session plus
"auto-imported"), and a one-time dialog explains all of this.

The one breaking change to know: the session is now always stored INSIDE
the project file, so a project and an external session (e.g.
default.cuda-session) can no longer be open at the same time.

The complete guide to the v2 change - why it was needed, the workflows
before and after, all breaking changes, and answers to common questions
("My tabs are gone after the update!") - is in the separate file
"upgrade_v2.txt", kept in the plugin's readme folder next to this
readme; the upgrade dialog's "Open documentation" button opens it.


------------------------------------------------------------------------------
MENU STRUCTURE
------------------------------------------------------------------------------

The context menu (right-click in the panel) has these floors:

  - on the PROJECT row: the "Project file" submenu and, below it,
    the "Project sessions" submenu;
  - the COMMON commands of the clicked item, flat at the top (no
    submenu to open);
  - ONE "More actions" submenu with the rare commands;
  - the PANEL commands flat at the bottom: Refresh, Favorites,
    Project Manager options, plus Save project on the project row.

When "Show toolbar" is off, the "Project file" and "Project sessions"
submenus are added to EVERY row: the toolbar buttons are their other
home, so those commands would be unreachable from the panel.

On the PROJECT row the menu also has two commands that close the tab
of another project: "Close tabs not belonging to project" and its
"(no prompt)" variant.

PROJECT FILE (project row submenu and toolbar [Project file] button)
  Create new empty project...
      Prompts for a save location, creates an empty .cuda-proj file with
      a session named "session1" inside it, and loads that session. Any
      currently open project is saved and closed first. Cancel the
      dialog to abort - no untitled or temporary project is created.

  Create new project from open tabs...
      Turns the current working set into a NEW project: prompts for a
      .cuda-proj location, embeds the currently open tabs as a session
      named "session1", and switches to the new project. Tabs are not
      closed.
      Before the location dialog, a small options dialog asks what
      else the new project should contain:
        "Add the files of the open tabs to the project tree"
        "Add the folders of the open tabs to the project tree"
      Both are checked by default (deduplicated; several tabs of one
      file or folder add it once), so the new project already lists
      the code it was made from. Uncheck both to start with an empty
      root list - the session alone is a fine project too. The choice
      is remembered for the next call of the command.

  Open project...
      Opens an existing .cuda-proj file. Saves the current project's
      session, closes all tabs, loads the new project and its last used
      session.

  Recent projects >
      Submenu listing recently opened projects. Click one to open it.

  Save project
      Saves the current project in place (no dialog). Falls back to
      Save project as... when the project has no file path yet. Also
      at the bottom of the tree context menu, on the project row and
      on an empty click only.

  Save project as...
      Prompts for a new file location and saves the project there. The
      current session keeps its name in the new file; both the old and
      the new file get the latest session states.

  Backup project file now
      Makes one backup copy of the project file on demand (see
      "Project file backups"). Works even with the automatic backups
      disabled.

  Close project
      Saves the current session, closes all tabs, and restores the
      default CudaText session (restored, not overwritten - tabs you
      had there before opening a project come back).

  Open project folder
      Opens the folder that CONTAINS the .cuda-proj file in the OS file
      manager (Windows Explorer, Finder, ...).

  Project properties...
      Edits project variables (Name=Value pairs, one per line) and the
      main file. Variables can be used in macros via {VarName}.

TOP OF THE MENU - PROJECT / LEVEL-1 NODE
  Add folder... / Add file...
      Adds a folder/file to the project's root list (a browse dialog
      opens).

  Add current file / Add all opened files / Add folder of current
  file / Add folders of all opened files
      Adds the file open in the editor / every opened file (all tab
      groups) / the folder of the current file / the folders of every
      opened tab (all tab groups), skipping duplicates - several tabs
      of one folder add it once.
      These six Add* items act on the project, not on a nested node:
      they are flat on the project row and on an empty click. A nested
      file/folder does not show them, and the Favorites header does
      not show them either (they have nothing to do with favorites;
      they stay in the Plugins menu).

  Stop tracking this folder/file
      Removes the selected top-level entry from the project. The actual
      file or folder on disk is NOT deleted - it is simply no longer
      listed in the project. When you right-click a file inside a
      tracked folder, the command walks up to the folder's root entry
      and lives in "More actions". On a level-1 node it comes AFTER the
      node's own folder/file commands. It is greyed out on the project
      row and on an empty click (there is no tracked node to remove).

  Clean up missing paths...
      Removes every root entry whose path no longer exists on disk
      (e.g. deleted or moved folders), after a confirmation. Flat on
      the project and on a level-1 node; in "More actions" for a
      nested node. Greyed out while the project has no root entries.

TOP OF THE MENU - FOLDER / FILE (when a folder/file is right-clicked)
  New file... (Ctrl+N), New folder... (F7)
  Cut / Copy / Paste (Ctrl+X / Ctrl+C / Ctrl+V)
  Copy path
  Rename... (F2)
  Delete (Del)
      Moves the file/folder to the OS trash (never deletes permanently)
      after a confirmation - see "DELETING AND TRASH SAFETY". This item
      is not shown for top-level nodes: they can only be untracked
      ("Stop tracking this folder/file").
  Find in folder... (folders only)
  Reveal in file manager
      Opens the folder of the clicked item in the OS file manager, with
      the item selected. For a path that no longer exists, opens its
      parent folder. On the project row (and an empty click) it opens
      the folder of the .cuda-proj file. This is the only command of
      its kind - the old duplicate "Open containing folder" is gone.
  Open in default application, Set as main file (files only)

  A dead (missing) node shows Copy path, Copy relative path and
  Reveal in file manager: its path string is still known, so these
  commands work even when the item is gone from the disk.

MORE ACTIONS (one submenu, the rare commands)
  The submenu has up to three groups, separated by lines: the root
  verbs of a nested node, the object verbs, the project-wide verbs.
  Copy relative path
  Duplicate...
  Add to ignore folders / Add to ignore files
      Adds the clicked name to the ignore mask, so it stops appearing
      in the tree scan.
  Properties... (Alt+Enter)
      Read-only info window (size, dates, ...).
  Go to main file / Open main file
      Highlights / opens the project's main file in the editor.
  Go to file...
      Shows the fuzzy-search list of every file in the project and
      opens the chosen one. Right below "Open main file".
  Stop tracking this folder/file, Clean up missing paths...
      Only when a NESTED node is clicked: they act on the node's root
      entry (see "TOP OF THE MENU - PROJECT / LEVEL-1 NODE").

PROJECT SESSIONS (also on the toolbar button)
  Project session: <name>
      One item per session in the project; the currently active one is
      greyed out. Click a session to switch to it. Switching always
      saves first: the active session's state is written into its slot
      before the new one loads, so changes are never lost. The saved
      state includes the text of unsaved tabs.

  Save session
      Saves the current editor state into the current session slot
      (no prompt). Disabled if no session is active.

  Save session as...
      Prompts for a name and saves the current editor state into a new
      session slot; the new session becomes the active one. No tabs are
      closed - the full current state is saved as is, and the previously
      active session is updated with the same state.
      The unsaved text of modified tabs is stored IN the session,
      so it survives a CudaText restart even when you answer
      "Don't save" to the exit prompt about modified files.

  New empty session (closes all tabs)
      Prompts for a name and creates a brand-new EMPTY session of the
      same project: the current session is saved first (nothing is
      lost), all tabs close, and the new session - with no tabs -
      becomes the active one. The project stays open; only the session
      changes. Disabled without an open project.

  Delete session...
      Prompts to pick a session and deletes it from the project. The
      last remaining session cannot be deleted (a project is itself a
      session, it must keep one) - the item is disabled then. If the
      deleted session is the active one, you pick another session of
      the project to load instead.

  Import external session...
      Imports an external .cuda-session file into the project as an
      internal session, named after the file. Migration helper for the
      old workflow that kept project sessions in separate files; rarely
      needed since old-format projects import their session
      automatically on first open.

BOTTOM OF THE MENU (panel commands, flat)
  Save project
      Same item as the toolbar [Project file] menu (see above); shown
      on the project row and on an empty click only, greyed out with
      no project open.

  Refresh (F5)
      Re-reads the project file and refreshes the tree.

  Favorites >
      The bookmarks submenu: "Show Favorites window...", "Find
      favorites...", then "Add to favorites" (bookmarks the
      right-clicked node; disabled when nothing is selected) and
      "Add opened..." - see FAVORITES (BOOKMARKS) below.

  Project Manager options...
      Opens the plugin options dialog (see OPTIONS).


------------------------------------------------------------------------------
TOOLBAR
------------------------------------------------------------------------------

The toolbar (top of the panel) has these buttons, left to right:

  [Recent projects]  - shows the recent projects menu
  [Project file]     - shows the "Project file" menu: new/open/save/
                      close project, recent projects, properties
                      (also on the project row of the context menu)
  ---
  [Add to project]   - shows every "Add ..." command (folder, file,
                      current file, all opened files, folders of the
                      opened files) - the same items as the project
                      row of the context menu
  ---
  [Project sessions] - shows the sessions menu
  [Show current file in project tree]
  [Favorites]        - opens the Favorites window

The "Show current file" button is hidden if "Automatically show current
file in project tree" is enabled in options (it then happens on every
tab switch).


------------------------------------------------------------------------------
FILTERING AND TYPE-AHEAD IN THE TREE
------------------------------------------------------------------------------

The field between the toolbar and the tree filters the project tree:
type a few letters and only the files and folders whose NAME contains
them are shown. A folder is shown when its own name matches, or when
something matches inside it - together with the path down to the match;
a folder whose name matches does not bring its whole content. The
"Ignore files/folders/hidden" options are respected while scanning.

The search runs in the background, so even a huge folder tree never
hangs CudaText, and the result is LIVE: rows appear while the scan runs
(a status line under the field counts the matches), and deeper levels
load lazily when you expand them - a big match list never floods the
tree at once. The red x button at the right of the field appears ONLY
while a search is running: clicking it (or pressing Esc) cancels the
search and KEEPS everything found so far - the tree stays browsable,
the findings stay visible, the keyword stays in the field. When no
search runs the button is simply not there: clearing the filter text
is the job of the field's own native x clear button (shown while the
field has text). A second Esc clears the filter entirely and restores
the tree with the folds and the selection from before the filtering.
The field is a themed control (it follows light/dark UI themes), its
dropdown arrow drops down the history of the recent searches. The scan
starts 0.4 s after the typing pauses, not on every keystroke.

The scan order is PRIORITIZED, so what you are most likely looking for
is found first, and each priority region is scanned to its FULL END
before the next one starts: the folder of the file in the current
editor tab is scanned first, then the folder of the selected tree
node, then the folders you have expanded in the tree, and only then
everything else. The whole SUBTREE of a tier's folder is scanned
inside that tier (a big expanded folder is completely finished before
anything else starts), and the path down to it is walked first. While
a filter is active, the selection and the expansions from before the
typing stay in effect for every re-scan. Nothing changes about WHAT is
found - only the order in which matches appear while the scan runs.
The result tree grows WITHOUT flicker: new findings
are inserted in place while the scan runs (only new rows appear,
nothing jumps), and the tree is refilled once when the search
finishes.

While the panel has the keyboard focus (and you are not typing in the
filter field), plain letters and digits jump to the first node of the
current level whose name starts with the typed text - "myf" selects
"myfile". Pressing the same letter again jumps to the next match; the
typed text is forgotten after about a second of pause. Like in Windows
Explorer, the search is scoped to the folder you are in.

Multi-selection (Ctrl+click toggles a node, Shift+click selects the
range from the focused node): while several nodes are selected, the
commands act on the WHOLE selection -

- Space / Enter / double-click opens every selected FILE (folders are
  skipped);
- Del untracks the selected root nodes and moves the selected inner
  files/folders to the OS trash, with ONE grouped confirmation per kind
  (the safety rules of the single-item delete apply unchanged: a root
  node is never deleted from the disk, permanent deletion only on an OS
  without trash support, after the explicit warning);
- Ctrl+C / Ctrl+X copy/cut every selected path (several paths are
  joined with the OS newline; Ctrl+V in the tree pastes them all);
- "Copy path" / "Copy relative path" put every selected path on the
  clipboard, one per line;
- "Add to favorites" adds every selected node;
- "Open in default application" opens every selected file.

Commands that work on exactly ONE node (rename, properties, new
file/folder, drag&drop, type-ahead) still act on the focused node.
Any tree refresh (F5, node changes) rebuilds the tree and clears the
multi-selection.


------------------------------------------------------------------------------
PLUGINS MENU COMMANDS
------------------------------------------------------------------------------

All commands are in the top menu: Plugins > Project Manager (and in the
command palette), grouped by purpose, most used first. The panel context
menu and the Plugins menu share every command that makes sense in both
places; commands that need a selected tree node (New file/folder,
Cut/Copy/Paste, Rename, Delete, ...) live only in the context menu.

  Show Project panel / Show and focus Project panel
      Open (and focus) the Project side panel.

  Go to file..., Go to main file, Open main file,
  Open all project files..., Show current file in project tree
      Quick navigation inside the project.

  Create new empty project... / Create new project from open tabs... /
  Open project... / Open recent project... / Save project /
  Save project as... / Backup project file now / Close project /
  Open project folder
      The project lifecycle: create, open, save, close.

  Add to project: folder... / file... / current file /
  all opened files / folder of the current file
  Clean up missing paths...
      Managing the project's root list.

  Project sessions >
      Open session..., Save session, Save session as...,
      New empty session (closes all tabs),
      Delete session..., Import external session... - the same items as
      the sessions menu of the panel.

  Favorites >
      Show Favorites window..., Find favorites..., Add to favorites:
      current file / current folder / current project, Add opened... -
      see FAVORITES
      (BOOKMARKS) below.

  Close tabs not belonging to project
      Closes editor tabs whose files are not part of the project. Tabs
      with unsaved changes and untitled tabs get CudaText's own "save
      changes?" prompt, so nothing is lost silently. The "(no prompt)"
      variant closes all foreign tabs at once - unsaved changes in them
      are discarded.

  Project properties... / Project Manager options...
      Project variables and main file; plugin options. Both are also
      added to CudaText's Settings menu.


------------------------------------------------------------------------------
HOW THE FOLDER AUTO-REFRESH WORKS
------------------------------------------------------------------------------

The project tree keeps TWO independent ways to learn that a folder
changed, stacked so that each one covers the gaps of the other:

1. The LAZY triggers (below): a folder is re-read at the moments
   you interact with the tree. "Auto-refresh while the tree is
   used", zero cost while the tree is untouched.
2. The FOLDER WATCHER ("Folder watcher", the default "Auto" mode):
   CudaText's dirwatch API reports real disk changes of the
   tree's OPEN folders the moment they happen - natively on Windows
   (ReadDirectoryChangesW), by the engine's own background poll on
   Linux/macOS and on Windows folders which reject the native API -
   whichever way the watcher MODE (a dropdown, below) asks for.
   Project Manager is a builtin of the same builds that carry the
   API, so every mode is an ENGINE mode: the plugin runs no watcher
   code of its own.

Both feed the SAME scan pipeline (the coalescing queue, the
per-folder TTL, the circuit breaker, the main-thread time-sliced
scanner, the in-place diff), and either one works ALONE. And
whichever are on, nothing refreshes while CudaText sits in the
background: the events of a background app are dropped, and the
watches served by polling are even STOPPED until you come back -
by design.

The base model is "lazy consistency": a folder is re-read FROM DISK
at the moments you already interact with the tree, so the scan costs
nothing while you are not looking, and the tree is fresh exactly when
you look at it. One re-scan is one os.scandir of ONE folder plus an
in-memory list compare - a millisecond-scale operation. The watcher
only adds the passive moments: changes that happen while you sit and
look at an open tree.

THE REFRESH OPTIONS
The options dialog groups the folder-refresh options in ONE section
"Auto-refresh of folders", as the answers to one question - WHEN the
tree re-reads a folder from disk:

  "Auto-refresh while the tree is used" - the lazy half: a folder is
  re-read exactly when you interact with the tree - click, expand,
  keyboard navigation, app focus. One quick scandir per action;
  costs nothing while the tree is untouched.

  "Folder watcher" - the event-driven half, a DROPDOWN with four
  modes (the dirwatch mode API: every mode is served by the
  ENGINE, the plugin runs no watcher code of its own):
  * "Auto" (the default) - the best watch available: instant
    events from the native API on Windows, and the engine's own
    background polling where that API cannot run - on non-Windows
    systems (the whole mode runs as polling there) and for a folder
    which rejects it (some network shares, SMB1 servers, a share
    which drops offline). The native API is retried whenever the
    watch is re-STARTed - the folder folded and unfolded again, a
    watcher option edited - the engine does not probe the share on
    a timer.
  * "Native only" - ReadDirectoryChangesW or nothing: a folder
    which cannot run the native API (some network shares) is not
    watched at all - it keeps the refresh-on-interaction and is
    retried by every tree change (the share may come back). And on
    non-Windows, where NO folder can run it, the API rejects the
    watch START itself - nothing is watched, and native-only never
    silently degrades to polling.
  * "Poll only" - polling only, and the ENGINE does it: the native
    API is never tried, the engine's own watcher thread polls the
    watched folders at the "Poll interval" below and reports real
    changes as events. On non-Windows this is also what "Auto"
    gives.
  * "Disabled" - no watcher at all.

  "Poll interval, milliseconds" - the interval of the watcher's
  POLL faces (default 60000): used only where watching runs by
  polling - the "Poll only" mode, non-Windows systems, and Windows
  folders which degraded from the native API; native watches
  ignore it. Every interval costs ONE background query per watched
  subject, in the engine's watcher thread - never on the UI thread:
  a folder level is listed, a single watched file is checked with
  one quick per-file query, no listing. A LOW interval is expensive
  and should be avoided; a higher one is safe - the "Auto-refresh
  while the tree is used" option re-reads a folder the moment you
  interact with the tree: cheap in the background, fresh on
  attention. 0 is special: it means "the app's ui_notif_time
  option" - the same knob which governs how fast CudaText notices
  external changes of opened tabs (a few seconds) - convenient for
  small trees, costly for big ones. Values below 50 are raised to 50.

The two options are INDEPENDENT: with the watcher "Disabled" and
the lazy half off nothing ever refreshes on its own; with only the
lazy half you get the full interaction-driven model; with only the
watcher you still get the app-focus round - it is the watcher's
healing net (below), and it needs no lazy triggers to run. The
watcher's own events are applied even while the Project panel is
hidden (the engine already did the disk read - a hidden tree might
as well take the result), and the panel's next show re-syncs
everything anyway.

FOLDER WATCHER - the event-driven trigger
CudaText's dirwatch API (issue #6328) watches everything whose rows
are ON SCREEN, each with the cheapest watch that covers it: every
UNFOLDED folder node (the whole ancestor chain unfolded) gets a LEVEL
watch, deduplicated by path - the same folder tracked twice (as a
root and nested inside another) does not spend a second watch. Every
FILE whose parent level is not watched - a file root "Add file...",
a favorite file - gets its own SINGLE-FILE watch instead: the engine
watches the file's PARENT folder and delivers only that filename's
events, and those events are about the FILE ITSELF, not about a level
- its REMOVED marks the node with the red '!' icon (a root node is
never auto-removed), its ADDED un-marks a dead-marked node, a
MODIFIED save cannot move a file row and is dropped. The Favorites
section is walked like the project level: an unfolded favorite folder
is a watched level like any other (armed after the project levels,
with whatever budget is left), a favorite file gets its single-file
watch; the section header itself is path-less and never watched.
Whenever the disk under a watched subject changes - a file or
subfolder added, removed, renamed, a save - the engine notifies the
plugin (in the main thread), and the folder is queued through the
same pipeline every other trigger uses (a single-file watch's events
flip its node's icon instead). The tree updates while you watch it,
with no background disk traffic of the plugin's own.
How the events are DETECTED is the engine's business:
ReadDirectoryChangesW on Windows, its own background polling on
Linux/macOS and on the folders which reject the native API (at the
"Poll interval, milliseconds" option - 60 s by default; 0 means the
app's "ui_notif_time" cadence, the same knob which governs how fast
CudaText notices external changes of opened tabs).

Details worth knowing:

- WHAT is watched: the visible unfolded folder levels plus the
  standalone files above, walked breadth-first so the shallow (more
  central) levels win - the project section first, then the Favorites
  section with the leftover budget - at most 512 of them: the core's
  watcher service keeps one global budget of 1024 watched folder
  records for the whole app (shared with the watching of opened
documents' folders); the plugin's cap leaves the app its half.
  Subjects beyond the cap are not lost: the interaction triggers keep
  covering them. Expanded-but-EMPTY folders are watched too: the
  first file landing in an empty folder is exactly the change a tree
  wants to catch.
- WHEN the watch set changes: on every full refresh, on every
  expand/collapse (bursts debounced into one reconcile), when the
  options change, and at the head of every app-focus round. A
  folder which is folded stops being watched - it shows no rows,
  its expand re-reads the level.
- WHILE THE APP IS INACTIVE the watches served by polling are
  STOPPED (a poll is a cost which runs whether or not anything
  changed, and nobody looks at the tree of a backgrounded app);
  the watches served by ReadDirectoryChangesW stay armed (the
  kernel queues their events, the idle cost is near zero). The
  events of the inactive gap are dropped either way - and nothing
  is lost: the tree does not need the events, it needs to be
  CORRECT, and the app-focus round re-reads the visible levels
  from disk on your return, then re-arms the stopped watches with
  a fresh silent snapshot. Because that fresh snapshot is taken
  AFTER the gap's changes (they produce no events at all), the
  first focus round after such a suspend runs UNTHROTTLED - the
  normal 2 s focus throttle exists for alt-tab spam, not for a
  gap nobody watched.
- A HIDDEN PANEL still receives events, unlike the inactive app:
  the engine already did the disk read, and applying the change
  to the hidden tree is cheaper than healing a stale one when the
  panel is shown again (the show runs the very same focus round).
- Events which arrive while a DRAG, a tree FILTER session or the
  applier's own refill owns the tree are DEFERRED, not dropped:
  rows must not move under a gesture, but the change is real - the
  folder is queued the moment the tree is stable again (at the end
  of the drag, at the end of every applied scan, and at the head
  of every tree-shape reconcile). The end of a drag is read from
  the drop event, from the mouse-up of the inner drag&drop (non-
  Windows) and from the drag timer's "no mouse button" check (a
  drop into another application, a cancelled drag), and a pump
  point which still sees a gesture simply retries half a second
  later - so a change made during a drag is applied when the drag
  ends, in every watcher mode.
- MODIFIED events (content saves) are ignored unless the tree is
  sorted by modification time or size - the only sorts a pure
  content save can move a row under (the watches are armed with a
  matching OS notify filter, so the engine does not even report
  the others). Added/removed/renamed is what moves rows, and that
  is what is answered.
- Network folders which reject ReadDirectoryChangesW (SMB1
  servers, some NAS, a share which drops offline) are handled per
  the watcher MODE: "Auto" lets the engine silently degrade that
  one folder to its own background poll - the tree keeps following
  the disk, and when the share comes back the events heal (a
  reconnect's files arrive as one added-burst); "Native only" drops
  such a watch instead - the folder keeps the interaction triggers
  and is retried by every tree change.
- The watcher MODES are the engine's own watch modes (the dirwatch
  mode API): "Auto" STARTs the watches with
  DIRWMODE_NATIVE_FALLBACK (the engine degrades a folder which
  rejects the native API to its own poll, and on non-Windows, where
  the API does not exist, it runs the whole mode as polling);
  "Native only" and "Poll only" pass DIRWMODE_NATIVE and
  DIRWMODE_POLL directly, and the engine serves each mode itself.
  A switched MODE re-STARTs the watches on the next reconcile (a
  tree change or app focus).
- A NATIVELY WATCHED folder needs no lazy re-scans: every change
  of the level already arrived as an instant event, so the click
  and keyboard-navigation triggers skip it ("the native skip").
  The skip is per folder and careful: a folder whose watch is
  missing, poll-faced, or breaker-locked KEEPS its triggers - and
  the app-focus round never skips anything, it is the healing net
  of the events dropped while the app was inactive or a gesture
  owned the tree.
- A folder whose scans keep failing or crawling keeps its circuit
  breaker backoff: watcher events do not bypass it (only an
  explicit click or F5 does) - a sick network share must not turn
  into an endless hiccup.
- Renames arrive as two events (old name removed, new name
  renamed), an atomic editor save (write temp + rename) as three;
  the plugin does not decode them - every kept event just means
  "rescan that level", and the diff apply works the semantics out.

WHEN a refresh happens - the interaction triggers:

1. CLICK on a folder node (or on a file): the clicked folder itself
   is re-scanned fresh (the TTL cache below is ignored - you pointed
   AT it). For a clicked FILE, the PARENT folder is re-scanned, its
   row lives in the parent's level. A folder whose watch runs
   ReadDirectoryChangesW right now is skipped - its events already
   keep the level correct (the native skip) - unless its circuit
   breaker is open (the click is then the escape hatch).

2. KEYBOARD NAVIGATION: arrowing through the tree does not scan per
   key; a one-shot ~0.35 s debounce timer restarts on every Up/Down/
   Home/End/PgUp/PgDn, and the folder under the selection is scanned
   once it RESTS there (the file's parent folder for a resting file
   selection). The native skip applies here too.

3. EXPAND of a node: the level refill already reads the folder from
   disk - nothing extra runs, but the scan cache is stamped so a
   click right after the expand does not re-read the same folder.

4. RETURNING TO CUDATEXT (the app was activated again, on_app_
   activate), two halves, at most once per 2 seconds:
   (a) an EXISTENCE pass over EVERY root node's own path - one
   os.path.exists per root, no scandir: a tracked folder/file deleted
   in the file manager gets the red error icon the moment you come
   back, and a dead-marked root whose path came back loses it.
   (b) a CONTENT round over the UNFOLDED VISIBLE levels only (what
   you are actually looking at, at most 50 folders): the rows are
   re-read and diffed. FOLDED levels - root or nested - are never
   content-scanned here: a collapsed folder shows no rows, so the
   scan would be pure waste; the expand re-reads the level the
   moment you open it.

WHAT exactly is refreshed: only the ONE folder the trigger points at -
never its parents, never its siblings, never anything recursive. For
that folder, its direct children rows are compared with the cached
snapshot of what the tree shows now; when nothing differs, the tree
is not touched at all (no repaint, no flicker, the scroll and the
selection never jump); when rows really changed, only the changed
spans are deleted/inserted in place - the folder's own expand state
is kept, and the selected node is re-selected by its path. The
hidden/ignore options and the .gitignore rules are applied exactly
like a manual expand, so a rescan can never disagree with it.

A FOLDER SCANNED RECENTLY is not scanned again: every scanned folder
gets a ~2 s TTL; triggers inside the window are dropped (the click
trigger ignores it - you explicitly asked). Requests which arrive
while a scan is already running are queued, de-duplicated, and run
when it ends - never dropped, so a folder cannot miss an update.

WHAT NEVER auto-refreshes: nothing at all while you are away from
CudaText - the watcher's events of the inactive time are dropped and
the polled watches are stopped, and the app-focus round re-reads the
visible levels the moment you come back. A hidden panel still
receives the watcher's events (its tree stays fresh out of sight);
only the focus round's scans wait for the panel to be shown.


DEAD NODES: a root node whose folder/file no longer exists on disk is
NEVER silently removed - removing a tracked path is the user's
decision ("Stop tracking", "Clean up missing paths"). The node stays
with the red error icon so the gone path is visible at a glance, and
it recovers automatically (icon and rows) when the path exists again
and is scanned.

The scans run on the MAIN thread, in small time slices - there are
no background threads at all. Each slice consumes scandir entries
for at most ~40 ms and returns to the message loop (the UI timer
re-enters every 20 ms), so a huge or filter-driver-slowed folder
costs a short hiccup per tick instead of one long freeze, and a
folder which fits into one slice behaves exactly like the
synchronous manual refresh. A folder which cannot answer at all
(an unplugged USB disk, a dropped network mount) can still block
the one syscall its slice is in - the same exposure the
synchronous expand and F5 have always had. The per-folder circuit
breaker caps the repeats: a folder whose scan failed or crawled
(over 5 s of accumulated work) is not re-scanned for an
exponentially growing backoff window (30 s doubling, capped at
half an hour); an explicit click on the node or F5 always bypasses
it, and a clean fast scan resets it. With at least 5 folders in
such a backoff the periodic poll round skips itself entirely -
the environment, not the tree, is the problem then.

------------------------------------------------------------------------------
FAVORITES (BOOKMARKS)
------------------------------------------------------------------------------

Favorites are quick bookmarks for projects, files and folders,
independent of the opened project. They live in the "Favorites" submenus
(panel context menu and Plugins menu), on the toolbar button, and in
their own window.

THE FAVORITES WINDOW (toolbar button, or Favorites > Show Favorites
window...)
  A resizable, non-modal window with three tabs: Projects, Files,
  Folders. The active tab and the sort order are remembered between
  CudaText sessions. Columns: # | check | star | Name | Path |
  [Attached projects |] State - the "Attached projects" column exists
  only on the Files and Folders tabs (see Attachments below); the
  column widths are resizable (drag the divider between two header
  captions), the Path column fills the remaining width.
  The attachment columns can be hidden entirely - the option
  "Show the attachment columns in the Favorites window" of the
  options dialog ("Favorites" section) shows them back.

  Quick-select labels (the "#" column, first)
      Every row carries a short label: 1 to 9, then a to z, then aa,
      ab ... az, ba ... zz, then aaa ... and so on. TYPE a label with
      plain keys (while the filter field is not focused) and that row
      is selected: press "3" to select row 3, "a" for the first row
      after 9, "a" then "b" for the row "ab". A pause of one second
      starts the label from scratch. Like the shortcuts of the old
      "Favorites" plugin - but without its 1-9/a-z limit.

  Tab switching from the keyboard (from any focused control):
      Ctrl+PgUp / Ctrl+PgDn     previous / next tab (wraps around)
      Ctrl+Left / Ctrl+Right    previous / next tab (wraps around)
      Alt+P / Alt+F / Alt+O     Projects / Files / Folders tab

  Checkbox column
      Check several rows, then run ONE command on all of them at once:
      open, star/unstar, copy paths, rename (one by one, Cancel stops),
      move up/down as a block, delete. The commands are in the
      "Checked" button and in the right-click menu; the status line
      shows how many rows are checked. Space checks/unchecks the
      selected row; checking never changes the selection.

  Star column
      The "favorite of favorites" flag: click the star cell of a row to
      toggle it. The default sort is starred first, then by name.

  State column
      Shows "?" when the favorite's path no longer exists on disk (a
      dead favorite); its name is painted in the theme's accent color
      too. Sort by it to gather the dead favorites at one end.

  Attached projects column (Files and Folders tabs)
      The project favorites a file/folder favorite is attached to (see
      Attachments below), comma-separated. Not sortable - click the
      header of the other columns to sort.
      Hidden by the option "Show the attachment columns in the
      Favorites window" (the options dialog, "Favorites" section)
      - default: off.

  Filter
      The field at the top filters by name AND path as you type. Clear
      it by deleting the text (Ctrl+A / Backspace) - Esc does not touch
      it.

  Sorting
      Click a column header: 1st click sorts ascending, 2nd descending,
      3rd switches to manual (custom) order - the order that Move
      up/down and Alt+Up/Alt+Down edit. The right-click menu always has
      the same Sort commands.

  Buttons (right edge): Open, Add..., Add opened..., Checked,
  Move up / Move down, Delete, Close.

  Keyboard (active while the window has the focus):
      Ctrl+1..9 / Alt+1..9    open the favorite at that position
      a label, typed          select the favorite carrying it (see the
                              "#" column above; 1-9, a-z, aa-zz, ...)
      Enter / double-click    open the selected favorite
      Del                     delete it (from the favorites list) - but
                              while the FILTER is focused, Del stays in
                              the field and deletes the next letter, as
                              in any editor
      F2                      rename it
      Space                   check/uncheck it
      Up / Down               cycle the list from ANY focused control
                              (the filter field included - no need to
                              click the list first); wraps at the ends
      Alt+Up / Alt+Down       move it up/down
      Esc                     close the window

  Right-click menu: Open, Reveal in file manager, Copy path,
  Star/Unstar, Rename..., Delete, the attachment commands (see
  Attachments), the "Checked (N):" commands, Sort commands, Add current
  file/folder/project. A right-click on the header offers the Sort
  commands + Check/Uncheck all.

ATTACHMENTS (files/folders <-> projects)
  A file or folder favorite can be ATTACHED to one or several project
  favorites - a simple link, handy to see which files/folders belong to
  which projects.
  The two columns that show them ("Attached projects" on the
  Files/Folders tabs, "Attachments" on the Projects tab) can be
  hidden by the option "Show the attachment columns in the
  Favorites window" (the options dialog, "Favorites" section -
  default: off): the links keep working, and they stay visible
  in the "List attached files/folders..." lists and the
  attach/detach commands.

  Attach favorite to project...
      (context menu of a file/folder favorite) A filterable list of the
      project favorites opens (the CudaText list dialog with its own
      filter field); pick one and the favorite attaches to it. It shows
      up in the "Attached projects" column immediately.

  Detach from project...
      (context menu of a file/folder favorite) The same list, limited
      to the projects the favorite is attached to; pick one to remove
      that link.

  Attach checked to project...
      Bulk attach: check several files/folders (the checkbox column),
      then run it from the "Checked" button menu or the right-click
      menu - ONE picker, and every checked favorite attaches to the
      picked project at once.

  List attached files/folders...
      (context menu of a PROJECT favorite) The filterable list of
      everything attached to that project, prefixed file:/folder: and
      "?" when the path is gone; Enter opens the picked entry.

  Deleting a project favorite drops every link to it; deleting a
  file/folder favorite drops its links. Attachments live in the
  favorites json (see below).

FIND FAVORITES
  Favorites > Find favorites... (panel context menu, Plugins menu,
  command palette): the CudaText list dialog - with its own filter
  field - over ALL favorites at once. Every entry is prefixed
  "project:", "file:" or "folder:", and a favorite whose path no longer
  exists on disk gets "?" before its name. Enter opens the picked
  favorite.

  "Delete" here only removes the BOOKMARK from the list - it never
  touches the file/folder on the disk.

WHERE THE DATA LIVES
  settings/cuda_project_man_store.json (in the CudaText settings
  folder) - the state store shared with the Project Manager itself
  (recent projects, the opened folder); the favorites sit in its
  "favorites" namespace. Each entry keeps its path, display name
  (rename with F2) and star flag. The file is created on the first
  change. An older version kept the favorites in a file of their own,
  cuda_project_man_favorites.json - it is imported once and removed.

IMPORT FROM THE "FAVORITES" PLUGIN (cuda_favorites)
  If you also use kvichans' "Favorites" plugin, its
  settings/cuda_favorites.json is READ (never written): entries missing
  from our list are imported when Project Manager starts and when a
  favorites window is opened. The sync is strictly one-way; entries you
  delete here are not resurrected by the next import.


------------------------------------------------------------------------------
OPTIONS
------------------------------------------------------------------------------

Open via the menu: Project Manager > Project Manager options..., the
panel context menu (at the bottom), or CudaText's Settings menu.

  Ignore files:           Semicolon-separated mask of filenames to hide
                          in the tree (e.g., "*.tmp;*.bak").

  Ignore folders:         Semicolon-separated mask of folder names to
                          hide (default: ".git;.svn").

  Ignore all hidden
  files/folders:          Hides files/folders with the hidden attribute.

  Auto-refresh
  while the tree
  is used:              Re-reads a folder from disk exactly when you
                        interact with the tree: on click, on expand,
                        on keyboard navigation, on app focus. One
                        quick scan per action, no cost while the tree
                        is untouched. Independent of the folder
                        watcher below; skipped for a folder whose
                        native watch already reports every change
                        instantly. See "How the folder auto-refresh
                        works" above. Default: on.


  Folder watcher:       A dropdown with four modes. CudaText's
                        dirwatch API watches every node the tree
                        shows - the open (unfolded) folder levels
                        (natively on Windows:
                        ReadDirectoryChangesW, instant; by the
                        engine's own background poll on other
                        systems and wherever native is not wanted),
                        and the standalone files whose parent is
                        not a tree level (file roots added with
                        "Add file...", favorite files) through
                        single-file watches - the Favorites section
                        included - and the plugin refreshes the
                        visible levels the moment the disk changes.
                        "Auto" (the default) watches natively on
                        Windows and falls back to the engine's own
                        background polling where the native API is
                        not available - a folder which rejects it,
                        and every non-Windows system, where the
                        mode runs as polling; "Native only" does
                        not watch folders which reject the native
                        API - and on non-Windows (where the API
                        rejects the watch START itself) watches
                        nothing at all; "Poll only" never tries the
                        native API - the engine's watcher thread
                        polls the watched folders at the "Poll
                        interval" below; "Disabled" watches
                        nothing.
                        Independent of the option above: either one
                        alone refreshes the tree, and the app-focus
                        round (the watcher's healing net) runs
                        whenever either is on. While CudaText sits
                        in the background, the polled watches are
                        stopped and re-armed (with the visible
                        levels re-read) on your return. At most 512
                        watches are kept (folder levels and
                        standalone files), the shallowest first.
                        See "How the folder auto-refresh works"
                        above. Default: "Auto".

  Poll interval,
  milliseconds:         The interval of the watcher's POLL faces:
                        used only where watching runs by polling
                        (the "Poll only" mode, non-Windows systems,
                        and Windows folders which degraded from the
                        native API) - every interval, one background
                        query per watched subject in the engine's
                        watcher thread (a folder level is listed, a
                        single watched file gets one quick per-file
                        query), so a LOW interval is expensive and
                        should be avoided. A higher interval is fine:
                        the
                        "Auto-refresh while the tree is used" option
                        re-reads a folder the moment you look at it
                        - cheap in the background, fresh on
                        attention. Native watching ignores the
                        interval. 0 = the app option
                        "ui_notif_time" (a few seconds); values
                        below 50 are raised to 50. Default: 60000
                        (one minute).


  Read '.gitignore' of
  root folders:           The '.gitignore' file of every ROOT node
                          folder (level-1 nodes only - the
                          '.gitignore' of a nested folder is never
                          read) hides files and folders in the
                          tree, like the two mask options above:
                          every rule is reduced to a base-name mask
                          (comments, negations and sub-path rules
                          are skipped; a trailing '/' marks a
                          folders-only rule). The files are asked
                          for exactly when a refresh really happens
                          (a scan start, a filter search, a refill)
                          - one stat per root per round - and a
                          file is re-read and re-parsed only when
                          it really changed on disk (its time stamp
                          and size). Default: off.

  Recent projects:        Editable list of recently opened projects -
                          one project per line.

  Show toolbar:           Shows/hides the panel toolbar.

  Open file after
  "Go to file" command:   If checked, Go to file opens the file in the
                          editor; if unchecked, it only highlights it in
                          the tree.

  Use "preview tab" on
  item clicking:          Single-click opens files in a preview tab
                          (temporary, replaced on the next click).

  Open files by
  double-click:           If unchecked, single-click opens files. If
                          checked, single-click previews, double-click
                          opens permanently.

  Automatically show
  current file in
  project tree:           Highlights the current editor file in the tree
                          on every tab change. When enabled, the
                          "Show current file" toolbar button is hidden.

  Sorting order:          How to sort items in the tree: by name,
                          extension, size, date, etc. (applies
                          immediately, no restart).
                          "By name" sorts like the OS file browser
                          does (Windows Explorer, the macOS Finder,
                          the Linux file managers - numbers inside
                          names compare as numbers: file2 comes
                          before file10), powered by the bundled
                          natsort library; its plain old order is
                          the fallback when the library cannot
                          load.

  File type icons:        Icon theme for file types in the tree
                          (applies immediately, no restart).

  Toolbar icons:          Icon theme for the toolbar buttons.

  Show the attachment
  columns in the
  Favorites window:       Shows/hides the two attachment
                          columns of the Favorites window:
                          "Attached projects" on its Files/Folders
                          tabs and "Attachments" on its Projects
                          tab. Default: off - a simpler list with
                          more room for Name and Path; the
                          attachment links keep working, they stay
                          visible in the "List attached
                          files/folders..." lists and the
                          attach/detach commands.
                          "auto" (the default) uses the default icons
                          and automatically switches between the black
                          set (default_16x16) for a light UI theme and
                          the white set (default_white_16x16) for a
                          dark one (dark or light is detected from
                          the theme's editor background color), also
                          when the theme changes while CudaText
                          runs. Every other choice - the two
                          "default" sets included - is a fixed set,
                          used exactly as configured whatever the
                          theme is.

  Backup project file
  when its sessions
  change:                 Switches the AUTOMATIC backups on/off (see
                          "Project file backups"). Default: on. The
                          command "Backup project file now" works even
                          when this is unchecked.

  Backup folder:          Folder for the backups: an absolute path, or
                          a path relative to the project file (default:
                          ".cudatext/proj_bckp", so the backups live
                          next to the project). Supports $settings
                          (the CudaText settings folder) and "~" (the
                          home folder). Empty = the default.

  Backups to keep:        How many backup files to keep per project,
                          rotating (default: 4; 0 keeps none of the
                          automatic ones - "Backup project file now"
                          still works and always keeps the single
                          newest copy).

  Default projects
  folder:                 The folder where the "Create new project..."
                          and "Save project as..." dialogs start, so
                          you only type the project name. The folder is
                          created when it does not exist. Empty
                          (default) = the dialog starts in the last
                          used folder.



------------------------------------------------------------------------------
AUTOMATIC BEHAVIORS
------------------------------------------------------------------------------

Startup
  When CudaText starts, if a project was previously open, the plugin
  checks which session CudaText is restoring:

  - If the session belongs to the most-recent project, the project
    metadata is loaded and CudaText's session restore proceeds
    normally  CudaText itself restores the last used session (it is
    also recorded in the project file, so the project reopens with it
    later). No extra prompts, no session switching.

  - If CudaText's option "Restore session" (ui_reopen_session) is off,
    no session is restored at all - the most recent project still
    reopens (project panel, nodes, favorites), but NO session is
    loaded or created: the editor stays exactly as CudaText left it,
    per the user's choice of not using sessions.

  - If the session belongs to a different project, or is a plain
    non-project session, the plugin detaches from the project silently.
    The session's tabs load without interruption, and the project
    panel stays empty.

External session switch detection
  While a project is open, only that project's sessions are ever
  loaded or saved. If the app is switched to a session that does not
  belong to the open project (by another session-manager plugin, or a
  manual command), the plugin detaches from the project silently.
  No tabs are closed, no default session is loaded  the other session
  simply takes over, and the project's saved sessions are protected
  from being overwritten by it. Session switches made by the Project
  Manager itself never trigger this.

Unsaved text when switching sessions or projects
  Sessions store more than the list of open tabs: text typed but not
  yet saved to disk is stored inside the session too, and comes back as
  an unsaved tab when the session loads again. Before any command
  closes tabs (switching sessions, opening/creating/closing a project),
  the current state is saved into the session it belongs to, so unsaved
  text is never lost. If storing the state fails (e.g. a read-only
  project file), CudaText's own "save changes?" prompt appears for
  modified tabs instead - nothing is discarded silently.

Old project format (automatic upgrade)
  Project files carry a "version" key (current format version: 2).
  Files created by older plugin versions have no version key. Such a
  file is upgraded automatically when it is opened  no confirmation
  is asked, the open is never blocked. First a backup of the original
  file is saved next to it:
  "<file>.bak" (if that name is already taken, "<file>.<date>.bak" 
  an existing backup is never overwritten); then the file is
  rewritten. The upgrade only ADDS missing standard keys ("nodes",
  "vars", "mainfile", "unfold", "last_session", "version")  no
  existing content is removed. If the project contains sessions but no
  "last_session", the first session is used when it is opened.

  After the project finishes opening, a one-time information dialog
  tells the user about the upgrade, the backup file, and the v2 rule
  that a project and an external session cannot be open at the same
  time; its "Open documentation" button opens the separate migration
  guide upgrade_v2.txt (kept next to this readme, in the plugin's
  readme folder). The dialog appears once per project file: after a
  successful upgrade the file carries "version": 2 and is never
  old-format again. It also appears on the startup auto-open of an
  old-format project. When the file could not be rewritten on disk,
  the dialog says so (the upgrade is still pending, so it reappears
  on the next open).

  The status bar and the console panel report the upgrade and the
  backup file name; you can delete the backup file when everything
  works fine. If the folder is read-only or the file cannot be
  written, the project still opens with the upgraded data in memory,
  and the file on disk is upgraded on the first successful save.

  Old external-session workflow (automatic import). When the upgraded
  file has no internal sessions and no project was open before it was
  opened  the typical situation of the old workflow, where the open
  tabs belong to an external session like default.cuda-session  the
  currently open tabs are saved into the project as its first internal
  session, so the session automatically becomes part of the project
  file. The tabs simply stay open; from now on they load with the
  project, and no manual "Import external session..." is needed.
  The imported session is named after the external session plus
  "auto-imported" (e.g. "default auto-imported"); if that name is
  taken, a number is appended. The external .cuda-session file itself
  is kept on disk (updated with the final state, never deleted), and
  the .bak backup next to the project still holds the original file.
  Nothing is imported when another project was open before the open
  (those tabs belong to that project, not this one) or when no tabs
  are open (an empty "session1" is created, as before). When the
  session cannot be written into the project file (read-only folder,
  locked file), the empty "session1" is created as before  nothing
  is lost, the state is still saved into the external session file.

  Tip for the old external-session workflow: if a
  "<project>.cuda-session" file exists next to the project, a hint is
  printed in the console panel  use "Import external session..." in
  the sessions menu to embed it into the project (useful when the
  sibling file holds a DIFFERENT tab set than the session that was
  imported automatically).

  The full story of the v2 change  why it was needed, what bugs it
  solved, and the breaking changes  is in the separate migration
  guide upgrade_v2.txt (next to this readme, in the plugin's readme
  folder).

  Files marked with a version newer than the plugin supports are
  refused with an explanation (update CudaText / plugins first).

Project file backups
  The plugin keeps rotating backups of the open project file: the whole
  .cuda-proj (nodes, vars and every embedded session) is copied into
  the backup folder whenever the file changed on disk - after every
  session save (including the ~40 s autosave), session switch and
  project save/switch/close, and on exit. Saves which rewrote nothing
  write nothing; a command that saves several times in a row makes one
  backup of the final state.

  NOTE: the periodic backups ride on CudaText's session autosave. If
  you disable CudaText's session saving ("Restore session" option, or
  a zero session-save interval), the periodic backups stop; a backup is
  then made only when a session is switched, when the project is
  saved/switched/closed, and on exit. The manual "Backup project file
  now" always works.

  Automatic backups are reported to the console panel (one line with
  the trigger and the time); the manual "Backup project file now"
  reports to the status bar.

  Backups are named "<project>.cuda-proj.1.bak" (newest) up to
  "<project>.cuda-proj.N.bak" (oldest, dropped when the set rotates).
  To restore one: close the project, copy the chosen .bak file over
  the .cuda-proj file, reopen the project.

  Caution: several projects with the same file name sharing ONE
  absolute backup folder collide (same backup names) - keep the default
  per-project folder, or use unique project file base names.

Broken project files
  Before opening, project files are validated: unreadable files,
  invalid JSON, or wrong key types are reported with a dialog and the
  project is not opened. An empty (0-byte) file is special-cased: the
  plugin offers to create a new empty project in it.

Exit
  On CudaText exit, the current project is saved (if it has a file
  path).


------------------------------------------------------------------------------
DRAG AND DROP
------------------------------------------------------------------------------

The project tree supports drag&drop in both directions. On Windows, the
drag to other applications uses the standard file format, so items can
be dropped into Explorer, archivers, mail clients, browser upload
dialogs etc.

Dragging a tree item to other applications
  Press the left mouse button on a tree item and move the mouse: the
  dragged file/folder follows the cursor and can be dropped into any
  application which accepts files. Esc cancels the drag. (On other
  OS-es the drag-out is not supported and the gesture is the inner
  drag&drop below.)

Dropping files from the file manager onto the panel
  Files/folders dropped from the OS file manager are added to the
  current project as root nodes (they are NOT opened in the editor -
  that is what drops onto the rest of the CudaText window do). Paths
  which cannot be added are not added silently: the statusbar message
  shows every rejected path with the reason.

Drag&drop inside the tree
  Drag a node and drop it onto another node of the tree. Every drop
  asks for confirmation:

  - Dragging a top-level NODE only changes its order (it is never moved
    inside another node). Dropping onto the project header (the
    top-most row) moves it to the end of the list. When "Sorting
    order" is not "none", a dialog offers to disable sorting first.
  - Dragging a FILE/FOLDER from inside a node onto a FOLDER moves it on
    disk into that folder, exactly like the plugin's Cut+Paste;
    the tree is refreshed. Refused (with an explaining message):
    overwriting an existing path, moving a folder into itself, moving
    into the folder it already is in.
  - Other drops are refused with an explaining statusbar message.

  A folded folder node unfolds after the cursor rests on it for a
  moment (0.7 s), like in OS file managers, so nested folders can be
  opened without interrupting the drag.


------------------------------------------------------------------------------
PROJECT FILE FORMAT
------------------------------------------------------------------------------

A .cuda-proj file is JSON. Minimal example (no sessions):

  {
    "version": 2,
    "nodes": ["C:\\code\\myapp"],
    "vars": ["ProjDir=C:\\code\\myapp"],
    "mainfile": "",
    "unfold": ["C:\\code\\myapp"]
  }

Sessions are stored under "sessions" as named objects; their internals
("tabs", "carets", ...) are managed by CudaText's session API. Files
without the "version" key (older plugin versions) are upgraded
automatically on open (see AUTOMATIC BEHAVIORS). Missing standard keys
are always auto-filled, so hand-edited or partial files load fine as
long as the present keys have the right types.

Paths inside "nodes" and "unfold" support the {ProjDir} macro: paths
inside the project file's folder are stored relative to it. This makes
projects portable - you can move the project file and its referenced
folders together.


------------------------------------------------------------------------------
KEYBOARD SHORTCUTS (project tree)
------------------------------------------------------------------------------

  Space                          open the selected file / unfold the
                                 selected folder; the focus STAYS on
                                 the file-list, so you can keep
                                 browsing with the keyboard (issue
                                 #6441)
  Enter or F4                    open the selected file / unfold the
                                 selected folder; the focus moves to
                                 the editor (same as double-click,
                                 issue #6441)
  Ctrl+click / Shift+click       multi-selection (see below): Ctrl
                                 toggles a node in/out of the
                                 selection, Shift selects the range
                                 from the focused node; a click with
                                 Ctrl/Shift held never opens a file
  double-click                   open the selected file: in "open by
                                 double-click" mode it opens and
                                 focuses the editor; in the default
                                 preview mode the first click opened
                                 the file already and the double-click
                                 turns the preview into a normal tab
                                 and focuses the editor
  Del                            move to trash (files/folders inside a
                                 node; the dialog button says "Move to
                                 trash"), or - only on an OS without
                                 trash support - permanent deletion after
                                 the explicit warning dialog; a root
                                 node: stop tracking (nothing is deleted
                                 from the disk)
  F2                             rename
  F5 (or Ctrl+R)                 refresh the tree
  F7                             new folder
  Ctrl+N                         new file
  Ctrl+X / Ctrl+C / Ctrl+V       cut / copy / paste
  Alt+Enter                      properties
  letters, digits                type-ahead: jump to the node starting
                                 with the typed text
  Esc                            clear the tree filter

(Favorites-window shortcuts are listed in FAVORITES (BOOKMARKS).)


------------------------------------------------------------------------------
NOTES
------------------------------------------------------------------------------

- "Stop tracking this folder/file" only removes the top-level entry you
  right-clicked. If you right-click a file inside a tracked folder, the
  command walks up to the folder's root entry.

- Opening a .cuda-proj file directly (via File > Open or the command
  line) opens it as a project instead of showing raw JSON.

- The most recent project reopens automatically on CudaText start. The
  plugin is only loaded on start when a project is in use; users who
  don't use projects keep CudaText's fast startup.

- The session loaded when a project is opened is the one that was used
  last in it; it is remembered in the project file on every session
  switch.

- Developer documentation (design concepts, session handling rules,
  file format details for plugin authors) is in the file
  doc_for_dev.md next to the plugin source code.

- The trash support is powered by the bundled Send2Trash library
- The tree's "by name" order is the OS file browser's order,
  powered by the bundled natsort library
  (https://pypi.org/project/natsort/) - it ships inside the
  plugin's libs/natsort/ subfolder, so nothing extra needs to be
  installed. It is loaded privately inside the plugin only: it
  never touches the global Python module path, so it cannot
  conflict with other plugins or with a natsort you may have
  installed yourself.

  (https://pypi.org/project/Send2Trash/) - it ships inside the
  plugin's libs/send2trash/ subfolder, so nothing extra needs to be
  installed. It is loaded privately inside the plugin only: it never
  touches the global Python module path, so it cannot conflict with
  other plugins or with a Send2Trash you may have installed yourself.


------------------------------------------------------------------------------
AUTHORS
------------------------------------------------------------------------------

- Nikita Melentev  https://github.com/pohmelie
- Alexey Torgashin (CudaText)
- ildar r. khasanshin  https://github.com/ildarkhasanshin
- Badr ELmers  https://github.com/badrelmers

License: MIT. The plugin bundles the BSD-licensed Send2Trash library
(https://pypi.org/project/Send2Trash/) in its libs/send2trash/
subfolder (its license text is kept in libs/send2trash/LICENSE), and
the MIT-licensed natsort library (https://pypi.org/project/natsort/)
in its libs/natsort/ subfolder (its license text is kept in
libs/natsort/LICENSE).
