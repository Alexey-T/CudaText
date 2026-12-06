"""Demo of API dirwatch_proc() - watch a folder/file for changes, issue #6328.

Commands in this module:
  - "dirwatch demo: watch folder"   asks for a folder, starts watching it
  - "dirwatch demo: watch subtree"  like above, but recursive, content-changes only
  - "dirwatch demo: watch file"     asks for a file, watches it (its parent folder
                                     is watched, events filtered to that filename)
  - "dirwatch demo: stop watching"  stops the current watch
  - "dirwatch demo: show watched"   shows all watched folders/files, for
                                     troubleshooting (dirwatch_proc with
                                     DIRWATCH_GET_LIST)

Windows uses ReadDirectoryChangesW; folders which reject that API (e.g. some
network shares) automatically fall back to time-stamp polling, unless you
pass fallback=False. Other OSes always use polling.
"""

import os
from cudatext import *

TAG = 'dirwatch_demo'

_callback = None  # keep a reference so the callable is not garbage-collected

_names_actions = {
    DIRWEVENT_ADDED: 'ADDED',
    DIRWEVENT_REMOVED: 'REMOVED',
    DIRWEVENT_MODIFIED: 'MODIFIED',
    DIRWEVENT_RENAMED: 'RENAMED',
    DIRWEVENT_ERROR: 'ERROR',
    }
_names_states = {
    DIRWSTATE_OFF: 'off',
    DIRWSTATE_POLL_ONLY: 'polling only',
    DIRWSTATE_NATIVE: 'native API',
    DIRWSTATE_NATIVE_FALLBACK: 'native API + polling fallback',
    }


def _on_event(tag, path, filename, action, native, is_dir):
    src = 'ReadDirectoryChangesW' if native else 'polling'
    if action == DIRWEVENT_ERROR:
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
        _start(path=folder, tag=TAG)

    def watch_subtree(self):
        folder = dlg_dir('')
        if not folder:
            return
        # recursive, only saved-content changes, poll every 500 ms if needed
        _start(path=folder, tag=TAG, recursive=True,
               filter=DIRWFILTER_LAST_WRITE, interval=500)

    def watch_file(self):
        fname = dlg_file('', '', '', '')
        if not fname:
            return
        # path can name a file: its parent folder is watched,
        # events are filtered to that filename
        _start(path=fname, tag=TAG)

    def stop_watching(self):
        global _callback
        if _callback is None:
            msg_status('dirwatch demo: nothing is watched')
            return
        ok = dirwatch_proc(DIRWATCH_STOP, _callback)
        _callback = None
        msg_status('dirwatch demo: stopped: ' + str(ok))

    def show_watched(self):
        state = dirwatch_proc(DIRWATCH_GET_STATE, '')
        msg_status('dirwatch demo: engine: ' + _names_states.get(state, '?'))
        items = dirwatch_proc(DIRWATCH_GET_LIST, '')
        if not items:
            msg_status('  (nothing is watched)')
            return
        for it in items:
            if it['kind'] == 'folder':
                msg_status('  folder "{}": mode={}, plugin watches={}, app files={}, recursive={}, filter={}'.format(
                    it['path'], it['mode'], it['n'], it['appfiles'],
                    bool(it['rec']), it['filter']))
            else:
                msg_status('  file "{}": watched={}'.format(
                    it['path'], bool(it['watched'])))
