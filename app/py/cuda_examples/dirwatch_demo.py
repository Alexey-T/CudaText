"""Demo of API dirwatch_proc() - watch a folder/file for changes, issue #6328.

Commands in this module:
  - "dirwatch demo: watch folder"   asks for a folder, starts watching it
                                     (default mode: what option "ui_notif_mode"
                                     configures)
  - "dirwatch demo: watch subtree"  like above, but recursive, content-changes only
  - "dirwatch demo: watch file"     asks for a file, watches it (its parent folder
                                     is watched, events filtered to that filename)
  - "dirwatch demo: watch native"   asks for a folder, watches it with
                                     ReadDirectoryChangesW only: when the folder
                                     rejects the API (e.g. some network shares),
                                     the watch is dropped with DIRWEVENT_ERROR
  - "dirwatch demo: stop watching"  stops the current watch
  - "dirwatch demo: show watched"   shows all watched folders/files, for
                                     troubleshooting (dirwatch_proc with
                                     DIRWATCH_GET_LIST)

Windows uses ReadDirectoryChangesW; folders which reject that API (e.g. some
network shares) fall back to time-stamp polling in the default and
NATIVE_FALLBACK modes. Other OSes always use polling.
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
_names_modes = {
    DIRWMODE_DEFAULT: 'default (option ui_notif_mode)',
    DIRWMODE_NATIVE_FALLBACK: 'native+poll fallback',
    DIRWMODE_NATIVE: 'native only',
    DIRWMODE_POLL: 'polling only',
    }


def _on_event(tag, path, filename, action, native, is_dir):
    src = 'ReadDirectoryChangesW' if native else 'polling'
    if action == DIRWEVENT_ERROR:
        msg_status('[{}] watch was dropped: native API failed and the mode forbids the poll fallback'.format(tag))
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
        # default mode (option ui_notif_mode), non-recursive,
        # app poll interval; distinct tag, so GET_LIST records of this
        # watch can be found among watches other plugins made
        _start(path=folder, tag=TAG + ':folder')

    def watch_subtree(self):
        folder = dlg_dir('')
        if not folder:
            return
        # recursive, only saved-content changes, poll every 500 ms if needed
        _start(path=folder, tag=TAG + ':subtree', recursive=True,
               filter=DIRWFILTER_LAST_WRITE, interval=500)

    def watch_file(self):
        fname = dlg_file('', '', '', '')
        if not fname:
            return
        # path can name a file: its parent folder is watched,
        # events are filtered to that filename
        _start(path=fname, tag=TAG + ':file')

    def watch_native(self):
        folder = dlg_dir('')
        if not folder:
            return
        # strict native: no poll fallback, DIRWEVENT_ERROR when the folder
        # rejects ReadDirectoryChangesW (on non-Windows START returns False)
        _start(path=folder, tag=TAG + ':native', mode=DIRWMODE_NATIVE)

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
                # 'tags' holds the tag of every plugin watch on the folder:
                # a record with our tag is OUR watch, even when other
                # plugins watch the same folder (same path+filter, other
                # records) - matching by path alone cannot tell them apart.
                # Our tags are TAG and TAG:<subject> ('dirwatch_demo:file' etc)
                tags = [t.strip() for t in it.get('tags', '').split(',')]
                ours = any(t == TAG or t.startswith(TAG + ':') for t in tags)
                # 'files': single-file subjects (filename filters of
                # single-file watches + app-watched filenames); absent =
                # the whole folder content is watched
                files = it.get('files', '')
                msg_status('  folder "{}": mode={}, watches={}, tags={}, plugin watches={}, app files={}, recursive={}, filter={}{}{}'.format(
                    it['path'], it['mode'], it.get('watches', ''),
                    it.get('tags', '') or '(none)',
                    it['n'], it['appfiles'],
                    bool(it['rec']), it['filter'],
                    ', files=[{}]'.format(files) if files else '',
                    ' [OURS]' if ours else ''))
            else:
                # 'by': 'engine' = dirwatch engine (native API / its poll
                # fallback), 'app-poll' = the app's notification-thread
                # polling (non-Windows, option ui_notif_mode='poll')
                msg_status('  file "{}": watched={}, by={}'.format(
                    it['path'], bool(it['watched']), it.get('by', '?')))
