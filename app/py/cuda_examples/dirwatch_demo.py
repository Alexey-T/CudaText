"""Demo of API dirwatch_proc() - watch a folder/file for changes, issue #6328.

Commands in this module:
  - "dirwatch demo: watch folder"   asks for a folder, starts watching it
  - "dirwatch demo: watch subtree"  like above, but recursive, content-changes only
  - "dirwatch demo: watch file"     asks for a file, watches only that file
  - "dirwatch demo: stop watching"  stops the current watch

Windows uses ReadDirectoryChangesW; folders which reject that API (e.g. some
network shares) automatically fall back to time-stamp polling, unless you
pass fallback=False. Other OSes always use polling.
"""

import os
from cudatext import *

TAG = 'dirwatch_demo'

_callback = None  # keep a reference so the callable is not garbage-collected

_names_actions = {
    DIRWATCH_EVENT_ADDED: 'ADDED',
    DIRWATCH_EVENT_REMOVED: 'REMOVED',
    DIRWATCH_EVENT_MODIFIED: 'MODIFIED',
    DIRWATCH_EVENT_RENAMED: 'RENAMED',
    DIRWATCH_EVENT_ERROR: 'ERROR',
    }
_names_states = {
    DIRWATCH_STATE_OFF: 'off',
    DIRWATCH_STATE_POLL_ONLY: 'polling only',
    DIRWATCH_STATE_NATIVE: 'native API',
    DIRWATCH_STATE_NATIVE_FALLBACK: 'native API + polling fallback',
    }


def _on_event(tag, path, filename, action, native, is_dir):
    src = 'ReadDirectoryChangesW' if native else 'polling'
    if action == DIRWATCH_EVENT_ERROR:
        msg_status('[{}] watch was dropped: native API failed and fallback is off'.format(tag))
        return
    kind = 'folder' if is_dir else 'file'
    msg_status('[{}] {} {} ({}, {})'.format(tag,
        _names_actions.get(action, '?'),
        os.path.join(path, filename),
        kind, src))
    # safe to use the full API here: callback runs in the main thread


def _start(**kwargs):
    global _callback
    _callback = _on_event
    ok = dirwatch_proc(DIRWATCH_START, _callback, **kwargs)
    state = dirwatch_proc(DIRWATCH_GET_STATE, '')
    msg_status('dirwatch demo: {} / engine: {}'.format(
        'started' if ok else 'FAILED',
        _names_states.get(state, '?')))


class Command:

    def watch_folder(self):
        folder = dlg_dir('')
        if not folder:
            return
        # defaults: non-recursive, poll fallback on, app poll interval
        _start(folder=folder, tag=TAG)

    def watch_subtree(self):
        folder = dlg_dir('')
        if not folder:
            return
        # recursive, only saved-content changes, poll every 500 ms if needed
        _start(folder=folder, tag=TAG, recursive=True,
               filter=DIRWATCH_NOTIFY_LAST_WRITE, interval=500)

    def watch_file(self):
        fname = dlg_file('', '', '', '')
        if not fname:
            return
        folder = os.path.dirname(fname)
        # watch the parent folder, but report only this filename
        _start(folder=folder, tag=TAG, filename=os.path.basename(fname))

    def stop_watching(self):
        global _callback
        if _callback is None:
            msg_status('dirwatch demo: nothing is watched')
            return
        ok = dirwatch_proc(DIRWATCH_STOP, _callback)
        _callback = None
        msg_status('dirwatch demo: stopped: ' + str(ok))
