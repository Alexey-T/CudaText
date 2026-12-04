"""'All in one' window for the cuda_testing_dlg_proc_2 plugin.

It shows every dlg_proc dialog-control API of CudaText in a single scrollable
window. Blocks are grouped into two categories:

- THEME-AWARE: controls painted by CudaText, colors are taken from the
  current CudaText UI theme (they adapt to dark UI themes automatically):
  button_ex, listbox_ex, statusbar, toolbar, treeview, editor*,
  md_view, progressbar_ex.
- OS COLORS: native LCL widgets, their look comes from the OS and is not
  affected by the CudaText UI theme (all other control types), plus the
  form-level APIs (form_api, dlg_custom).

Extra features:
- every block has a 'code' button which shows a minimal, copy-pasteable
  example of that API (dialog with a memo + 'copy to clipboard');
- a filter edit at the top hides non-matching blocks live;
- the bottom statusbar shows live events from all examples;
- the window itself demonstrates: scrollbox, statusbar, form on_resize /
  on_key_down ('keypreview') / on_show, DLG_LOCK/DLG_UNLOCK.

High-DPI support: all dialogs of this plugin are built with coordinates in
"design pixels" (96 DPI) and then scaled with dlg_proc(h, DLG_SCALE), which
multiplies sizes of the form and all controls by the current OS scale factor.
The live filter re-reads control positions AFTER the scaling, so it works
at any DPI.

Themed window chrome (form bg, labels, category headers, separator lines)
is colored from app_proc(PROC_THEME_UI_DICT_GET) so the window looks correct
in dark UI themes too - this is the recommended technique for plugin dialogs.
"""

import os
from cudatext import *

from . import dlg_aio_blocks_theme
from . import dlg_aio_blocks_native


CAT_THEME = 'theme'
CAT_OS = 'os'

CATEGORY_NAMES = {
    CAT_THEME: 'THEME-AWARE: colors come from the CudaText UI theme',
    CAT_OS: 'OS COLORS: native look of the OS, not affected by CudaText theme',
}

CONTENT_W = 850          # width of block content (design pixels, 96 DPI)
TITLE_H = 32             # per-block title row
PAD_BOTTOM = 16          # space between block content and its separator line
SEP_BELOW = 18           # space below the separator line, before next block
ML = 16                  # left margin of blocks
SB_H = 28                # statusbar height
HDR_H = 38               # category header height (big title font)

BLOCKS = []
for b in dlg_aio_blocks_theme.BLOCKS:
    BLOCKS.append(dict(cat=CAT_THEME, title=b['id'], **b))
for b in dlg_aio_blocks_native.BLOCKS:
    BLOCKS.append(dict(cat=CAT_OS, title=b['id'], **b))

BLOCK_MAP = dict((b['id'], b) for b in BLOCKS)


def get_theme_colors():
    """Read a few colors of the current CudaText UI theme.

    Returned ints are passed back to dlg_proc props as-is (same color layout).
    """
    try:
        d = app_proc(PROC_THEME_UI_DICT_GET, '') or {}
    except Exception:
        d = {}

    def col(key, fallback):
        try:
            c = d[key]['color']
            if isinstance(c, int) and 0 <= c <= 0xFFFFFF:
                return c
        except Exception:
            pass
        return fallback

    return {
        'bg': col('TabBg', 0xF0F0F0),
        'font': col('TabFont', 0x000000),
        'hdr_bg': col('ButtonBgPassive', 0xD8D8D8),
        'hdr_font': col('ButtonFont', 0x000000),
        'border': col('ButtonBorderPassive', 0xA0A0A0),
        }


def key_state_str(data):
    """'c'+'a' etc -> 'Ctrl+Alt+' (data of on_key_down events)."""
    return (
        ('Meta+' if 'm' in data else '') +
        ('Ctrl+' if 'c' in data else '') +
        ('Alt+' if 'a' in data else '') +
        ('Shift+' if 's' in data else '')
        )


#------------------------------------------------------------------------------
# build context, passed to every block builder

class BuildCtx(object):
    """Helpers for block builders: adds controls to the given parent,
    auto-names them, provides labels and statusbar feedback."""

    def __init__(self, h, parent, api, x, y, w, colors, status, opener=None):
        self.h = h
        self.parent = parent
        self.api = api
        self.x = x
        self.y = y
        self.w = w
        self.colors = colors
        self.status = status
        self.opener = opener
        self._n = 0

    def gen_name(self):
        self._n += 1
        return '%s_c%d' % (self.api, self._n)

    def add(self, wtype, props):
        """Add control of given type, apply props; 'name' and 'p' are auto-filled."""
        props = dict(props)
        props.setdefault('name', self.gen_name())
        props.setdefault('p', self.parent)
        n = dlg_proc(self.h, DLG_CTL_ADD, wtype)
        dlg_proc(self.h, DLG_CTL_PROP_SET, index=n, prop=props)
        return n

    def label(self, text, x, y, w, **kw):
        """Add a label. Note: labels auto-size to their caption, so captions
        must be short; a caption with '\\r' takes several text lines (~24px
        each), controls below it need that much clearance."""
        props = dict(cap=text, x=x, y=y, w=w)
        props.update(kw)
        return self.add('label', props)


#------------------------------------------------------------------------------
# snippet viewer ('code' button of every block)

def show_snippet(api_id, snippet):
    text = ('# minimal example of API "%s"\n'
            '# (needs: from cudatext import *)\n\n' % api_id) + snippet
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'dlg_proc example: %s' % api_id,
        'w': 660, 'h': 520,
        'w_min': 420, 'h_min': 260,
        'border': DBORDER_SIZE,
        })

    def on_copy(id_dlg, id_ctl, data='', info=''):
        app_proc(PROC_SET_CLIP, snippet)
        dlg_proc(id_dlg, DLG_PROP_SET,
                 prop={'cap': 'dlg_proc example: %s  (copied to clipboard)' % api_id})

    def on_close(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_HIDE)

    n = dlg_proc(h, DLG_CTL_ADD, 'memo')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'sn_text',
        'x': 10, 'y': 10, 'w': 632, 'h': 440,
        'val': text.replace('\t', chr(3)).replace('\n', '\t'),
        'ex0': True,   # read-only
        'ex1': True,   # monospaced
        'ex2': True,   # border
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'button')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'sn_btn_copy',
        'x': 10, 'y': 460, 'w': 200,
        'cap': 'Copy to clipboard',
        'on_change': on_copy,
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'button')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'sn_btn_close',
        'x': 220, 'y': 460, 'w': 120,
        'cap': 'Close',
        'on_change': on_close,
        })

    dlg_proc(h, DLG_SCALE)
    dlg_proc(h, DLG_SHOW_MODAL)
    dlg_proc(h, DLG_FREE)


#------------------------------------------------------------------------------
# block builders

def build_block(h, parent, b, y, colors, status_fn, opener=None,
                separator=True):
    """Build one API block (title + 'code' button + example) at given y.
    Returns (total_height, names_of_top_level_controls)."""
    api = b['id']
    n0 = dlg_proc(h, DLG_CTL_COUNT)

    ctx = BuildCtx(h, parent, api, ML, y+TITLE_H, CONTENT_W, colors,
                   status_fn, opener)

    ctx.add('label', dict(
        name=api+'_t',
        x=ML, y=y+7, w=CONTENT_W-ML-100,
        cap='%s: %s' % (b['title'], b['desc']),
        font_style='b',
        font_color=colors['font'],
        hint='click the "code" button for a minimal working example',
        ))

    def on_code(id_dlg, id_ctl, data='', info=''):
        show_snippet(api, b['snippet'])

    ctx.add('button', dict(
        name=api+'_code',
        x=ML+CONTENT_W-86, y=y+4, w=86, h=24,
        cap='code',
        on_change=on_code,
        ))

    content_h = b['build'](ctx)

    extra = PAD_BOTTOM
    if separator:
        # thin themed line between API examples
        ctx.add('colorpanel', dict(
            name=api+'_sep',
            x=ML, y=y+TITLE_H+content_h+PAD_BOTTOM-2,
            w=CONTENT_W, h=2,
            cap='', ex0=0, ex1=colors['border'],
            ))
        extra = PAD_BOTTOM+SEP_BELOW
    total = TITLE_H+content_h+extra

    # collect names of the top-level controls created above
    names = []
    cnt = dlg_proc(h, DLG_CTL_COUNT)
    for i in range(n0, cnt):
        d = dlg_proc(h, DLG_CTL_PROP_GET, index=i)
        if not d:
            # helper component which is not a dialog control, e.g. TImageList
            # created by imagelist_proc(IMAGELIST_CREATE, owner=this form):
            # it is freed with the form, has no name and no position,
            # so it must not take part in the filter repositioning
            continue
        nm = d.get('name') or ''
        if not nm:
            nm = '%s_auto%d' % (api, i)
            dlg_proc(h, DLG_CTL_PROP_SET, index=i, prop={'name': nm})
        # only direct children of the block parent are moved by the filter,
        # nested controls are moved by their parent controls
        if d.get('p') == parent:
            names.append(nm)

    return total, names


def build_category_header(h, parent, y, colors, text, key):
    """Colored header bar between block groups: big bold title, so the two
    sections (theme-aware / OS colors) are clearly distinguishable from the
    per-block captions."""
    n = dlg_proc(h, DLG_CTL_ADD, 'panel')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_cat_'+key,
        'p': parent,
        'x': 0, 'y': y,
        'w': CONTENT_W+ML+8, 'h': HDR_H,
        'cap': '',
        'color': colors['hdr_bg'],
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'label')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_cat_'+key+'_lab',
        'p': 'aio_cat_'+key,
        'x': 10, 'y': 9, 'w': CONTENT_W,
        'cap': text,
        'font_size': 13,     # big section title (other labels stay default)
        'font_style': 'b',
        'font_color': colors['hdr_font'],
        })

    return HDR_H+14, ['aio_cat_'+key]


#------------------------------------------------------------------------------
# 'all in one' window

_aio = None    # info about the shown window, to support the live filter


def show():
    """Show the 'all in one' window (command: all in one)."""
    global _aio
    if _aio is not None:
        try:
            dlg_proc(_aio['h'], DLG_FREE)
        except Exception:
            pass
        _aio = None

    colors = get_theme_colors()
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Testing of dlg_proc: all in one (%d APIs)' % len(BLOCKS),
        'w': CONTENT_W+56, 'h': 620,
        'w_min': 560, 'h_min': 400,
        'border': DBORDER_SIZE,
        'color': colors['bg'],
        'keypreview': True,
        })

    #----------------------- header (form child, align TOP)

    n = dlg_proc(h, DLG_CTL_ADD, 'panel')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_header',
        'align': ALIGN_TOP, 'h': 70,
        'cap': '',
        'color': colors['bg'],
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'label')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_title',
        'p': 'aio_header',
        'x': 12, 'y': 10, 'w': 560,
        'cap': 'All dialog APIs in one window - "code" opens a minimal example',
        'font_style': 'b',
        'font_color': colors['font'],
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'label')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_size',
        'p': 'aio_header',
        'x': 700, 'y': 10, 'w': 180,
        'cap': 'form: - x -',
        'font_color': colors['font'],
        'a_l': None, 'a_r': ('', ']'), 'a_t': ('', '['), 'sp_r': 12,
        })

    def on_filter(id_dlg, id_ctl, data='', info=''):
        apply_filter()

    def on_clear(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='aio_filter', prop={'val': ''})
        apply_filter()

    n = dlg_proc(h, DLG_CTL_ADD, 'button')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_btn_clear',
        'p': 'aio_header',
        'x': 856, 'y': 40, 'w': 34, 'h': 26,
        'cap': 'x',
        'hint': 'clear the filter',
        'on_change': on_clear,
        # 'a_l' must be removed, else the button keeps its left edge fixed
        # too, and stretching to both sides makes it huge when maximized;
        # anchored to the right border only, it keeps its width and the
        # same height as the filter edit (which is anchored to its left)
        'a_l': None, 'a_r': ('', ']'), 'sp_r': 12,
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'edit')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_filter',
        'p': 'aio_header',
        'x': 12, 'y': 40, 'w': 800, 'h': 26,
        'texthint': 'type here to filter API names, e.g. "combo", "list"...',
        'act': True,
        'on_change': on_filter,
        'a_l': ('', '['), 'a_r': ('aio_btn_clear', '['), 'sp_r': 8,
        })

    #----------------------- statusbar (form child, align BOTTOM)

    n = dlg_proc(h, DLG_CTL_ADD, 'statusbar')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_status',
        'align': ALIGN_BOTTOM, 'h': SB_H,
        'color': colors['bg'],
        })
    h_sb = dlg_proc(h, DLG_CTL_HANDLE, name='aio_status')
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=2)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=2, value=220)
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=3)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=3, value=110)
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=1)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_AUTOSTRETCH, tag=1, value=True)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=1,
                   value='status: live events of the examples')

    def status(msg):
        statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=1, value=str(msg))

    try:
        theme_name = app_proc(PROC_THEME_UI_GET, '')
    except Exception:
        theme_name = ''
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=2,
                   value='UI theme: %s' % (theme_name if theme_name else 'default'))
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=3,
                   value='%d APIs' % len(BLOCKS))

    #----------------------- scrollbox (form child, align CLIENT)

    n = dlg_proc(h, DLG_CTL_ADD, 'scrollbox')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_scroll',
        'align': ALIGN_CLIENT,
        'cap': '',
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'panel')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'aio_content',
        'p': 'aio_scroll',
        'x': 0, 'y': 0,
        'w': CONTENT_W+ML+8, 'h': 400,
        'cap': '',
        'color': colors['bg'],
        })

    #----------------------- content: category headers + all blocks

    dlg_proc(h, DLG_LOCK)  # no flickering while adding many controls

    flow = []

    def add_flow_item(kind, cat, names, match=''):
        flow.append(dict(kind=kind, cat=cat, names=names, match=match))

    y = 0
    for cat in (CAT_THEME, CAT_OS):
        _, names = build_category_header(
            h, 'aio_content', y, colors, CATEGORY_NAMES[cat], cat)
        add_flow_item('hdr', cat, names)
        y += HDR_H+14

        for b in BLOCKS:
            if b['cat'] != cat:
                continue
            total, names = build_block(h, 'aio_content', b, y, colors,
                                       status, opener=show_form_events)
            match = '%s %s %s' % (b['id'], b['desc'], b.get('match', ''))
            add_flow_item('block', cat, names, match.lower())
            y += total

    dlg_proc(h, DLG_CTL_PROP_SET, name='aio_content', prop={'h': y+8})

    # scale the whole window for OS High-DPI; after that, all real
    # positions/sizes (used by the filter below) are re-read from controls
    dlg_proc(h, DLG_SCALE)
    dlg_proc(h, DLG_UNLOCK)

    # compute item offsets/heights from the SCALED positions,
    # so the filter works at any DPI
    for it in flow:
        ys = {}
        for nm in it['names']:
            d = dlg_proc(h, DLG_CTL_PROP_GET, name=nm)
            if d:
                ys[nm] = d['y']
        if not ys:
            continue
        it['y0'] = min(ys.values())
        it['off'] = dict((nm, yy-it['y0']) for nm, yy in ys.items())

    flow = [it for it in flow if 'y0' in it]
    content_h = dlg_proc(h, DLG_CTL_PROP_GET, name='aio_content')['h']
    for i, it in enumerate(flow):
        it['h'] = (flow[i+1]['y0'] if i+1 < len(flow) else content_h) - it['y0']

    #----------------------- form events of this window

    def on_resize(id_dlg, id_ctl, data='', info=''):
        try:
            d = dlg_proc(id_dlg, DLG_PROP_GET)
            dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='aio_size',
                     prop={'cap': 'form: %d x %d' % (d['w'], d['h'])})
        except Exception:
            pass

    def on_key_down(id_dlg, id_ctl, data='', info=''):
        # 'keypreview' must be True for this to work; return True to not block
        status('form on_key_down: %s' %
               (key_state_str(data) + app_proc(PROC_HOTKEY_INT_TO_STR, str(id_ctl))))
        return True

    def on_show(id_dlg, id_ctl, data='', info=''):
        status('type in the filter box to hide non-matching blocks')

    dlg_proc(h, DLG_PROP_SET, prop={
        'on_resize': on_resize,
        'on_key_down': on_key_down,
        'on_show': on_show,
        })

    dlg_proc(h, DLG_SHOW_NONMODAL)
    _aio = dict(h=h, h_sb=h_sb, flow=flow, status=status)
    return h


def apply_filter():
    """Hide blocks which don't match the filter text, reposition the rest."""
    if _aio is None:
        return
    h = _aio['h']
    d = dlg_proc(h, DLG_CTL_PROP_GET, name='aio_filter')
    needle = (d.get('val') or '').strip().lower()

    for it in _aio['flow']:
        if it['kind'] == 'block':
            it['vis'] = (needle == '') or (needle in it['match'])
    for it in _aio['flow']:
        if it['kind'] == 'hdr':
            blocks = [x for x in _aio['flow']
                      if x['kind'] == 'block' and x['cat'] == it['cat']]
            it['vis'] = (needle == '') or any(x['vis'] for x in blocks)

    y = 0
    shown = 0
    for it in _aio['flow']:
        if it['vis']:
            for nm, dy in it['off'].items():
                dlg_proc(h, DLG_CTL_PROP_SET, name=nm,
                         prop={'y': y+dy, 'vis': True})
            y += it['h']
            shown += 1
        else:
            for nm in it['off']:
                dlg_proc(h, DLG_CTL_PROP_SET, name=nm, prop={'vis': False})

    dlg_proc(h, DLG_CTL_PROP_SET, name='aio_content', prop={'h': y+8})
    _aio['status']('%d of %d APIs shown (filter: %r)' %
                  (shown, len(BLOCKS), needle))


#------------------------------------------------------------------------------
# standalone dialog per API (command for every control type / API)

def show_standalone(api_id):
    """Show a small dialog with just one API block (plus its own statusbar)."""
    b = BLOCK_MAP.get(api_id)
    if not b:
        msg_box('Unknown API id: %s' % api_id, MB_OK)
        return

    colors = get_theme_colors()
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Testing of dlg_proc: %s' % api_id,
        'w': CONTENT_W+56, 'h': 300,
        'w_min': 460, 'h_min': 240,
        'border': DBORDER_SIZE,
        'color': colors['bg'],
        })

    n = dlg_proc(h, DLG_CTL_ADD, 'statusbar')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'sa_status',
        'align': ALIGN_BOTTOM, 'h': SB_H,
        'color': colors['bg'],
        })
    h_sb = dlg_proc(h, DLG_CTL_HANDLE, name='sa_status')
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=1)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_AUTOSTRETCH, tag=1, value=True)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=1, value=b['desc'])

    def status(msg):
        statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=1, value=str(msg))

    n = dlg_proc(h, DLG_CTL_ADD, 'panel')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'sa_content',
        'align': ALIGN_CLIENT,
        'cap': '',
        'color': colors['bg'],
        })

    total, _ = build_block(h, 'sa_content', b, 10, colors, status,
                           opener=show_form_events, separator=False)

    dlg_proc(h, DLG_PROP_SET, prop={'h': min(total+SB_H+50, 740)})
    dlg_proc(h, DLG_SCALE)
    dlg_proc(h, DLG_SHOW_MODAL)
    dlg_proc(h, DLG_FREE)


#------------------------------------------------------------------------------
# standalone demo of form-level API (events, props, actions)

def show_form_events(x=-1, y=-1):
    """Demo dialog for form props/events: resize, show/hide, activate,
    form state, mouse, keys, dropped files, close query, topmost, autosize,
    popup menu (menu_proc), cloning the dialog, DLG_LOCK/DLG_UNLOCK."""
    colors = get_theme_colors()
    h = dlg_proc(0, DLG_CREATE)
    prop = {
        'cap': 'Testing of dlg_proc: form events',
        'w': 560, 'h': 380,
        'w_min': 460, 'h_min': 360,
        'border': DBORDER_SIZE,
        'color': colors['bg'],
        'keypreview': True,
        }
    if x >= 0 and y >= 0:
        prop['x'] = x
        prop['y'] = y
    dlg_proc(h, DLG_PROP_SET, prop=prop)
    log_lines = []

    def log(msg):
        msg = str(msg).replace('\t', ' ').replace('\r', ' ').replace('\n', ' ')
        log_lines.append(msg)
        del log_lines[:-14]
        dlg_proc(h, DLG_CTL_PROP_SET, name='fe_log',
                 prop={'val': '\t'.join(log_lines)})

    def add(wtype, name, props):
        n = dlg_proc(h, DLG_CTL_ADD, wtype)
        props = dict(props)
        props['name'] = name
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop=props)
        return n

    add('label', 'fe_lbl_log', dict(
        x=12, y=8, w=400,
        cap='log of form events:',
        font_style='b', font_color=colors['font']))
    add('memo', 'fe_log', dict(
        x=12, y=30, w=536, h=170,
        ex0=True, ex1=True, ex2=True))

    add('label', 'fe_lbl_size', dict(
        x=12, y=212, w=250, cap='(form on_resize)',
        font_color=colors['font']))
    add('label', 'fe_lbl_state', dict(
        x=270, y=212, w=270, cap='(on_form_state)',
        font_color=colors['font']))
    add('label', 'fe_lbl_key', dict(
        x=12, y=236, w=536, cap='(on_key_down with keypreview=True)',
        font_color=colors['font']))

    def on_topmost(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='fe_topmost')
        on = d['val'] == '1'
        dlg_proc(id_dlg, DLG_PROP_SET, prop={'topmost': on})
        log('prop "topmost" set to %s' % on)

    def on_autosize(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='fe_autosize')
        on = d['val'] == '1'
        dlg_proc(id_dlg, DLG_PROP_SET, prop={'autosize': on})
        log('prop "autosize" set to %s' % on)

    def on_props(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_PROP_GET)
        msg_box('form props (DLG_PROP_GET):\n%s' % sorted(d.keys()), MB_OK)

    def on_menu(id_dlg, id_ctl, data='', info=''):
        # popup menu under the button: form-local -> screen coordinates
        nctl = dlg_proc(id_dlg, DLG_CTL_FIND, prop='fe_btn_menu')
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, index=nctl)
        nx, ny = d['x'], d['y']+d['h']
        nx, ny = dlg_proc(id_dlg, DLG_COORD_LOCAL_TO_SCREEN, index=nx, index2=ny)
        h_menu = menu_proc(0, MENU_CREATE)
        menu_proc(h_menu, MENU_ADD, command=2700, caption='About CudaText')
        menu_proc(h_menu, MENU_ADD, command=2707, caption='Hotkey help')
        menu_proc(h_menu, MENU_SHOW, command='%d,%d' % (nx, ny))
        log('menu_proc: popup menu at screen %d,%d' % (nx, ny))

    def on_clone(id_dlg, id_ctl, data='', info=''):
        # clone this dialog, like the old plugin's "clone dlg" test
        d = dlg_proc(id_dlg, DLG_PROP_GET)
        log('cloning this dialog...')
        show_form_events(d['x']+24, d['y']+24)

    def on_lock(id_dlg, id_ctl, data='', info=''):
        # add many labels in one DLG_LOCK..DLG_UNLOCK block, without flicker;
        # positions are taken from existing (already scaled) controls,
        # so this works at any OS DPI
        lh = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='fe_lbl_log')['h']
        if lh <= 0:
            lh = 20
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='fe_btn_lock')
        y0 = d['y']+d['h']+10
        dlg_proc(id_dlg, DLG_LOCK)
        for i in range(30):
            n = dlg_proc(id_dlg, DLG_CTL_ADD, 'label')
            dlg_proc(id_dlg, DLG_CTL_PROP_SET, index=n, prop={
                'name': 'fe_batch_%d' % i,
                'x': 12, 'y': y0+i*lh, 'w': 420,
                'cap': 'label %d, added inside DLG_LOCK..DLG_UNLOCK' % i,
                'font_color': colors['font'],
                })
        dlg_proc(id_dlg, DLG_UNLOCK)
        dlg_proc(id_dlg, DLG_PROP_SET, prop={'h': y0+30*lh+30})
        log('30 labels added in one DLG_LOCK..DLG_UNLOCK block')

    add('check', 'fe_topmost', dict(
        x=12, y=264, w=170, cap='form topmost', val=False,
        act=True, on_change=on_topmost))
    add('check', 'fe_autosize', dict(
        x=190, y=264, w=170, cap='form autosize', val=False,
        act=True, on_change=on_autosize))
    add('check', 'fe_canclose', dict(
        x=368, y=264, w=170, cap='allow to close', val=True))

    add('button', 'fe_btn_menu', dict(
        x=12, y=298, w=130, cap='Menu here', on_change=on_menu))
    add('button', 'fe_btn_clone', dict(
        x=150, y=298, w=140, cap='Clone dialog', on_change=on_clone))
    add('button', 'fe_btn_props', dict(
        x=298, y=298, w=130, cap='Form props', on_change=on_props))
    add('button', 'fe_btn_lock', dict(
        x=436, y=298, w=112, cap='Add 30 labels', on_change=on_lock))

    def on_resize(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_PROP_GET)
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='fe_lbl_size',
                 prop={'cap': 'form on_resize: %d x %d' % (d['w'], d['h'])})

    def on_key_down(id_dlg, id_ctl, data='', info=''):
        s = key_state_str(data) + app_proc(PROC_HOTKEY_INT_TO_STR, str(id_ctl))
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='fe_lbl_key',
                 prop={'cap': 'form on_key_down: %s' % s})
        log('on_key_down: %s' % s)
        return True

    def on_key_press(id_dlg, id_ctl, data='', info=''):
        log('on_key_press: char %r' % data)
        return True

    def on_form_state(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='fe_lbl_state',
                 prop={'cap': 'form_state: %s' % data})
        log('on_form_state: %s' % data)

    def on_close_query(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='fe_canclose')
        ok = d['val'] == '1'
        log('on_close_query -> %s' % ok)
        return ok

    dlg_proc(h, DLG_PROP_SET, prop={
        'on_resize': on_resize,
        'on_key_down': on_key_down,
        'on_key_press': on_key_press,
        'on_form_state': on_form_state,
        'on_close_query': on_close_query,
        'on_show': lambda id_dlg, id_ctl, data='', info='': log('on_show'),
        'on_hide': lambda id_dlg, id_ctl, data='', info='': log('on_hide'),
        'on_act': lambda id_dlg, id_ctl, data='', info='': log('on_act (got focus)'),
        'on_deact': lambda id_dlg, id_ctl, data='', info='': log('on_deact (lost focus)'),
        'on_mouse_enter': lambda id_dlg, id_ctl, data='', info='': log('on_mouse_enter'),
        'on_mouse_exit': lambda id_dlg, id_ctl, data='', info='': log('on_mouse_exit'),
        'on_drop_files': lambda id_dlg, id_ctl, data='', info='': log(
            'on_drop_files: %s' % data.get('files', '').replace(chr(1), ', ')),
        })

    dlg_proc(h, DLG_SCALE)
    dlg_proc(h, DLG_SHOW_MODAL)
    dlg_proc(h, DLG_FREE)
