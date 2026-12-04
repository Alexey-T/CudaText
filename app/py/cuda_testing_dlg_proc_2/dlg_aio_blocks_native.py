"""Building blocks for the 'all in one' window - part 2: OS-colored controls.

Controls in this module are native LCL widgets: their look (colors) comes
from the OS theme, they are NOT affected by the CudaText UI theme. When a
dark CudaText UI theme is active, these controls keep their OS look - this is
exactly what this window demonstrates. You can still set some colors/fonts
manually via control props ('color', 'font_color', 'font_style'...) and you
can read UI-theme colors via app_proc(PROC_THEME_UI_DICT_GET).

Also this module hosts the form-level demos (form_api, dlg_custom), which
are about the dialog window itself, not a specific control type.

Every build function gets a BuildCtx object (see dlg_all_in_one.py), places
its controls starting at (ctx.x, ctx.y), and returns the used height.

Layout notes:
- all sizes are "design pixels" for 96 DPI; the parent window calls
  dlg_proc(h, DLG_SCALE), which scales them for OS High-DPI;
- labels auto-size to their captions, so captions must be short, and
  controls placed below a multi-line caption need ~24px per line.
"""

import os
from cudatext import *


def icon_path(name):
    """Full path of a standard CudaText side-icon (20x20 octicons)."""
    return os.path.join(app_path(APP_DIR_DATA), 'sideicons', 'octicons_20x20', name)


ALL_WTYPES = [
    'button', 'button_ex', 'check', 'checkbutton', 'checkgroup',
    'checklistbox', 'checklistview', 'colorpanel', 'combo', 'combo_ro',
    'edit', 'edit_pwd', 'editor', 'editor_combo', 'editor_edit',
    'filter_listbox', 'filter_listview', 'group', 'image', 'label',
    'linklabel', 'listbox', 'listbox_ex', 'listview', 'md_view', 'memo',
    'pages', 'panel', 'progressbar', 'progressbar_ex', 'radio',
    'radiogroup', 'scrollbox', 'splitter', 'statusbar', 'tabs', 'toolbar',
    'trackbar', 'treeview',
]


#------------------------------------------------------------------------------
# button, check, radio, checkbutton

def build_button(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_btn(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, index=id_ctl)
        ctx.status('button clicked: %r' % d['cap'])

    ctx.add('button', dict(
        name='btn_ok', x=x0, y=y, w=170, h=32,
        cap='normal button', on_change=on_btn))
    ctx.add('button', dict(
        name='btn_def', x=x0+180, y=y, w=190, h=32,
        cap='default for Enter (ex0)', ex0=True, on_change=on_btn))
    ctx.add('button', dict(
        name='btn_dis', x=x0+380, y=y, w=200, h=32,
        cap='disabled (en=False)', en=False))
    return 42

SNIPPET_BUTTON = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'button', 'w': 400, 'h': 140})

def on_change(id_dlg, id_ctl, data='', info=''):
    print('button clicked')

n = dlg_proc(h, DLG_CTL_ADD, 'button')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'cap': 'click me',
    'x': 20, 'y': 20, 'w': 150, 'h': 30,
    'on_change': on_change,   # for buttons on_change means click
    })

# other variants:
# 'ex0': True  - default button for Enter key
# 'en': False  - disabled button

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_check(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        for name in ('chk_a', 'chk_b', 'chk_c'):
            if id_ctl == dlg_proc(id_dlg, DLG_CTL_FIND, prop=name):
                d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name=name)
                ctx.status('check %s: val=%r' % (name, d['val']))

    ctx.add('check', dict(
        name='chk_a', x=x0, y=y, w=180, cap='unchecked',
        act=True, on_change=on_change))
    ctx.add('check', dict(
        name='chk_b', x=x0+190, y=y, w=210, cap='checked (val=1)',
        val=True, act=True, on_change=on_change))
    ctx.add('check', dict(
        name='chk_c', x=x0+410, y=y, w=220, cap='grayed (val="?")',
        val='?', act=True, on_change=on_change))
    return 36

SNIPPET_CHECK = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'check', 'w': 400, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'check')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'cap': 'enable something',
    'x': 20, 'y': 20, 'w': 200,
    'val': True,    # 0/1, or '?' for grayed state
    'act': True,    # needed to fire on_change
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('toggled'),
    })

d = dlg_proc(h, DLG_CTL_PROP_GET, name='my')
print('state:', d['val'])   # '0', '1' or '?'

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_radio(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    names = ('rad_g1_r1', 'rad_g1_r2', 'rad_g1_r3')

    def on_change(id_dlg, id_ctl, data='', info=''):
        for name in names:
            if dlg_proc(id_dlg, DLG_CTL_PROP_GET, name=name)['val'] == '1':
                ctx.status('radio group A: %s selected' % name)
                break

    def on_change_b(id_dlg, id_ctl, data='', info=''):
        for name in ('rad_g2_r1', 'rad_g2_r2'):
            if dlg_proc(id_dlg, DLG_CTL_PROP_GET, name=name)['val'] == '1':
                ctx.status('radio group B: %s selected' % name)
                break

    ctx.add('group', dict(
        name='rad_g1', x=x0, y=y, w=240, h=122, cap='group A (parent)'))
    for i, name in enumerate(names):
        ctx.add('radio', dict(
            name=name, p='rad_g1', x=14, y=26+i*30, w=210,
            cap='radio-A%d' % (i+1), val=(i==1), act=True, on_change=on_change))

    ctx.add('group', dict(
        name='rad_g2', x=x0+260, y=y, w=240, h=122, cap='group B (parent)'))
    for i, name in enumerate(('rad_g2_r1', 'rad_g2_r2')):
        ctx.add('radio', dict(
            name=name, p='rad_g2', x=14, y=26+i*30, w=210,
            cap='radio-B%d' % (i+1), val=(i==0), act=True, on_change=on_change_b))

    ctx.label('radios on one parent form one group;\r'
              'separate groups need separate parents',
              x=x0+520, y=y+30, w=w-520)
    return 130

SNIPPET_RADIO = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'radio', 'w': 400, 'h': 200})

# radios on the same parent auto-group; to make several independent groups,
# place radios on separate parents (e.g. 'group' container controls):
n = dlg_proc(h, DLG_CTL_ADD, 'group')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'groupA', 'x': 20, 'y': 10, 'w': 340, 'h': 80,
    'cap': 'group A' })

n = dlg_proc(h, DLG_CTL_ADD, 'group')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'groupB', 'x': 20, 'y': 100, 'w': 340, 'h': 80,
    'cap': 'group B' })

def make_cb(title):
    def on_change(id_dlg, id_ctl, data='', info=''):
        print('radio clicked:', title)
    return on_change

for i in range(3):
    n = dlg_proc(h, DLG_CTL_ADD, 'radio')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'ra%d' % i,
        'p': 'groupA',            # parent control name
        'x': 14, 'y': 26+i*26, 'w': 300,
        'cap': 'radio A%d' % i,
        'val': (i == 0),
        'act': True,
        'on_change': make_cb('A%d' % i),
        })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_checkbutton(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, index=id_ctl)
        ctx.status('checkbutton: %r, val=%r' % (d['cap'], d['val']))

    ctx.add('checkbutton', dict(
        name='chb_a', x=x0, y=y, w=200, h=32,
        cap='toggle-box A', val=True, act=True, on_change=on_change))
    ctx.add('checkbutton', dict(
        name='chb_b', x=x0+210, y=y, w=200, h=32,
        cap='toggle-box B', act=True, on_change=on_change))
    ctx.label('button-like checkbox, dialog stays open',
              x=x0+430, y=y+7, w=w-430)
    return 40

SNIPPET_CHECKBUTTON = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'checkbutton', 'w': 400, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'checkbutton')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'cap': 'toggle me',
    'x': 20, 'y': 20, 'w': 150,
    'val': True,   # checked state: 0/1
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('toggled'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# edit, edit_pwd, memo, spinedit

def build_edit(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='edt_a')
        ctx.status('edit on_change: %r' % d['val'])

    ctx.add('edit', dict(
        name='edt_a', x=x0, y=y, w=420,
        texthint='normal edit, type here...',
        act=True, on_change=on_change))
    ctx.add('edit', dict(
        name='edt_b', x=x0, y=y+38, w=420,
        val='read-only + monospaced (ex0, ex1)', ex0=True, ex1=True))
    ctx.add('edit', dict(
        name='edt_c', x=x0, y=y+76, w=420,
        val='border off (ex2=False)', ex2=False))

    ctx.label('ex0: read-only, ex1: monospaced,\rex2: border on/off, "texthint"',
              x=x0+440, y=y+8, w=w-440)
    return 108

SNIPPET_EDIT = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'edit', 'w': 400, 'h': 170})

n = dlg_proc(h, DLG_CTL_ADD, 'edit')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 360,
    'val': 'initial text',
    'texthint': 'shown when empty...',
    'act': True,  # needed to fire on_change
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# ex0: read-only, ex1: monospaced font, ex2: show border (default True)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_edit_pwd(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='epw_a')
        ctx.status('edit_pwd on_change: %d chars' % len(d['val']))

    ctx.add('edit_pwd', dict(
        name='epw_a', x=x0, y=y, w=300,
        val='secret', act=True, on_change=on_change))
    ctx.label('password input, chars masked',
              x=x0+310, y=y+4, w=w-310)
    return 38

SNIPPET_EDIT_PWD = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'edit_pwd', 'w': 400, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'edit_pwd')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300,
    'val': 'password',
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_memo(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='mem_a')
        ctx.status('memo on_change: %d lines' % (d['val'].count('\t')+1))

    ctx.add('memo', dict(
        name='mem_a', x=x0, y=y, w=500, h=110,
        val='first line\tsecond line, quite a long line to demonstrate word wrap\tthird line',
        ex0=False,    # read-only
        ex1=False,    # monospaced
        ex2=True,     # border
        ex3=True,     # word wrap
        act=True, on_change=on_change))
    ctx.label('multi-line input, ex3=word-wrap;\rlines of "val" are tab-separated',
              x=x0+510, y=y+20, w=w-510)
    return 118

SNIPPET_MEMO = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'memo', 'w': 420, 'h': 270})

n = dlg_proc(h, DLG_CTL_ADD, 'memo')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 400, 'h': 210,
    'val': 'line one\\tline two\\tline three',  # lines are tab-separated
    'ex0': False,  # read-only
    'ex1': False,  # monospaced font
    'ex2': True,   # border
    'ex3': True,   # word wrap
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# reading returns tab-separated lines (real tabs inside -> chr(3)):
d = dlg_proc(h, DLG_CTL_PROP_GET, name='my')
lines = d['val'].split('\\t')

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_spinedit(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='spn_a')
        ctx.status('spinedit on_change: %s' % d['val'])

    ctx.add('spinedit', dict(
        name='spn_a', x=x0, y=y, w=150,
        ex0=0, ex1=100, ex2=5, val=40,
        act=True, on_change=on_change))
    ctx.label('numeric input: ex0=min ex1=max ex2=increment',
              x=x0+160, y=y+4, w=w-160)
    return 38

SNIPPET_SPINEDIT = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'spinedit', 'w': 400, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'spinedit')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 150,
    'ex0': 0,      # min
    'ex1': 100,    # max
    'ex2': 5,      # increment
    'val': 40,
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

d = dlg_proc(h, DLG_CTL_PROP_GET, name='my')
print('value:', d['val'])  # str(int)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# combo, combo_ro

def build_combo(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='cmb_a')
        ctx.status('combo on_change: text=%r' % d['val'])

    ctx.add('combo', dict(
        name='cmb_a', x=x0, y=y, w=380,
        items='\t'.join(['editable item-1', 'editable item-2', 'editable item-3']),
        val='type or choose', act=True, on_change=on_change))
    ctx.label('editable combobox, value is text',
              x=x0+390, y=y+4, w=w-390)
    return 40

SNIPPET_COMBO = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'combo', 'w': 420, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'combo')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300,
    'items': 'one\\ttwo\\tthree',   # tab-separated items
    'val': 'initial text',          # value is text
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_combo_ro(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='cmr_a')
        ctx.status('combo_ro on_change: index=%s' % d['val'])

    ctx.add('combo_ro', dict(
        name='cmr_a', x=x0, y=y, w=380,
        items='\t'.join(['drop-down only-1', 'drop-down only-2', 'drop-down only-3']),
        val=1, act=True, on_change=on_change))
    ctx.label('not editable, value is item index',
              x=x0+390, y=y+4, w=w-390)
    return 42

SNIPPET_COMBO_RO = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'combo_ro', 'w': 420, 'h': 140})

n = dlg_proc(h, DLG_CTL_ADD, 'combo_ro')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300,
    'items': 'one\\ttwo\\tthree',
    'val': 1,   # index of selected item, 0-based
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# listbox, checklistbox, checkgroup, radiogroup

def build_listbox(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='lst_a')
        ctx.status('listbox on_change: index=%s' % d['val'])

    ctx.add('listbox', dict(
        name='lst_a', x=x0, y=y, w=300, h=120,
        items='\t'.join(['native listbox-%d' % i for i in range(1, 11)]),
        val=3, act=True, on_change=on_change))
    ctx.label('single choice, value is index;\rsee also themed "listbox_ex"',
              x=x0+310, y=y+30, w=w-310)
    return 128

SNIPPET_LISTBOX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'listbox', 'w': 420, 'h': 280})

n = dlg_proc(h, DLG_CTL_ADD, 'listbox')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 300, 'h': 250,
    'items': 'one\\ttwo\\tthree\\tfour',
    'val': 0,   # index of selected item
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_checklistbox(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='clb_a')
        ctx.status('checklistbox on_change: val=%r ("index;states")' % d['val'])

    ctx.add('checklistbox', dict(
        name='clb_a', x=x0, y=y, w=300, h=120,
        items='\t'.join(['check item-%d' % i for i in range(1, 6)]),
        val='0;1,0,1,1,0', act=True, on_change=on_change))
    ctx.label('listbox with a checkbox per row,\rclick boxes to fire on_change',
              x=x0+310, y=y+20, w=w-310)
    return 128

SNIPPET_CHECKLISTBOX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'checklistbox', 'w': 420, 'h': 280})

n = dlg_proc(h, DLG_CTL_ADD, 'checklistbox')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 300, 'h': 250,
    'items': 'one\\ttwo\\tthree',
    'val': '1;0,1,0',  # format: selected-index ; checked-states
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_checkgroup(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='cgp_a')
        ctx.status('checkgroup on_change: val=%r' % d['val'])

    ctx.add('checkgroup', dict(
        name='cgp_a', x=x0, y=y, w=300, h=112,
        items='apple\tbanana\tcherry\tdates',
        val='1,0,1,0', act=True, on_change=on_change))
    ctx.label('group of checkboxes,\rval is comma-separated states',
              x=x0+310, y=y+30, w=w-310)
    return 120

SNIPPET_CHECKGROUP = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'checkgroup', 'w': 420, 'h': 200})

n = dlg_proc(h, DLG_CTL_ADD, 'checkgroup')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300, 'h': 100,
    'items': 'one\\ttwo\\tthree',
    'val': '1,0,1',   # comma-separated checked states
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_radiogroup(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='rgp_a')
        ctx.status('radiogroup on_change: index=%s' % d['val'])

    ctx.add('radiogroup', dict(
        name='rgp_a', x=x0, y=y, w=380, h=112,
        items='option-1\toption-2\toption-3\toption-4',
        columns=2, val=1, act=True, on_change=on_change))
    ctx.label('group of radio-buttons,\rcolumns=2, val is index',
              x=x0+390, y=y+30, w=w-390)
    return 120

SNIPPET_RADIOGROUP = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'radiogroup', 'w': 420, 'h': 200})

n = dlg_proc(h, DLG_CTL_ADD, 'radiogroup')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 340, 'h': 100,
    'items': 'one\\ttwo\\tthree\\tfour',
    'columns': 2,   # number of vertical columns of radiobuttons
    'val': 0,       # index of selected item
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

#------------------------------------------------------------------------------
# listview, checklistview, filter_listview

LV_HEADER = 'Name\rValue\rN'
LV_ROWS = [
    'first\t100\t1',
    'second\t200\t2',
    'third\t300\t3',
    'fourth\t400\t4',
]

def lv_items(rows):
    return LV_HEADER + '\t' + '\t'.join(rows)

LV_COLUMNS = '\t'.join([
    '\r'.join(['Name', '200', '', '', 'L']),
    '\r'.join(['Value', '100', '', '', 'R']),
    '\r'.join(['N', '50', '', '', 'R']),
    ])

def build_listview(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_select(id_dlg, id_ctl, data='', info=''):
        ctx.status('listview on_select: (index, selected)=%r' % (data, ))

    def on_header(id_dlg, id_ctl, data='', info=''):
        # cycle the clicked column: sort-up '++', sort-down '--', off
        col = int(data)
        ctx.lv_num = 1 if ctx.lv_col != col else (ctx.lv_num+1) % 3
        ctx.lv_col = col
        cols = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='lv_a')['columns']
        parts = [c.split('\r') for c in cols.split('\t')]
        parts[col][0] = parts[col][0].strip('+-')
        parts[col][0] += '++' if ctx.lv_num == 1 else '--' if ctx.lv_num == 2 else ''
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='lv_a',
                 prop={'columns': '\t'.join('\r'.join(c) for c in parts)})
        ctx.status('listview on_click_header: column %d, sorting %s' %
                   (col, ['off', 'up', 'down'][ctx.lv_num]))

    def on_add(id_dlg, id_ctl, data='', info=''):
        ctx.lv_added += 1
        n = len(LV_ROWS) + ctx.lv_added
        items = lv_items(LV_ROWS + ['row-%d\t%d\t%d' % (n, n*10, n)])
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='lv_a', prop={'items': items})
        ctx.status('listview: added row-%d via prop "items"' % n)

    ctx.lv_col = -1
    ctx.lv_num = 0
    ctx.lv_added = 0
    n = ctx.add('listview', dict(
        name='lv_a', x=x0, y=y, w=w-240, h=130,
        items=lv_items(LV_ROWS),
        columns=LV_COLUMNS,
        val=1,
        on_select=on_select, on_click_header=on_header))
    # icons in rows
    il = dlg_proc(ctx.h, DLG_CTL_PROP_GET, index=n)['imagelist_small']
    imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
    ic1 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('find.png'))
    ic2 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('console.png'))
    dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='lv_a',
             prop={'imageindexes': '\t'.join([str(ic1), str(ic2), str(ic1), str(ic2)])})

    ctx.add('button', dict(
        name='lv_btn_add', x=x0+w-230, y=y, w=230, h=28,
        cap='Add row', on_change=on_add))
    ctx.label('click column headers to sort;\rrow icons via "imagelist_small"',
              x=x0+w-230, y=y+38, w=230)
    return 144

SNIPPET_LISTVIEW = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'listview', 'w': 520, 'h': 330})

n = dlg_proc(h, DLG_CTL_ADD, 'listview')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 490, 'h': 270,
    'items': 'Name\\rValue\\rone\\r111\\ntwo\\r222',  # 1st item = headers
    'columns': '\\t'.join([                        # full column setup
        '\\r'.join(['Name', '200', '', '', 'L']),
        '\\r'.join(['Value', '120', '', '', 'R']),
        ]),
    'val': 0,   # index of selected row
    'on_select': lambda id_dlg, id_ctl, data='', info='': print('sel:', data),
    'on_click_header': lambda id_dlg, id_ctl, data='', info='': print('col:', data),
    })

# per-row icons:
il = dlg_proc(h, DLG_CTL_PROP_GET, name='my')['imagelist_small']
imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
ic = imagelist_proc(il, IMAGELIST_ADD, value='C:\\\\full\\\\path\\\\icon.png')
dlg_proc(h, DLG_CTL_PROP_SET, name='my', prop={'imageindexes': str(ic)})

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_checklistview(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_select(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='clv_a')
        ctx.status('checklistview on_select: %r / val=%r' % (data, d['val']))

    ctx.add('checklistview', dict(
        name='clv_a', x=x0, y=y, w=w-280, h=120,
        items=lv_items(['row-A\t10\t1', 'row-B\t20\t2', 'row-C\t30\t3']),
        columns=LV_COLUMNS,
        val='0;1,0,1',
        on_select=on_select))
    ctx.label('listview with a checkbox per row,\rval="index;checked-states"',
              x=x0+w-270, y=y+20, w=270)
    return 130

SNIPPET_CHECKLISTVIEW = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'checklistview', 'w': 520, 'h': 300})

n = dlg_proc(h, DLG_CTL_ADD, 'checklistview')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 490, 'h': 250,
    'items': 'Name\\rValue\\rone\\r111\\ntwo\\r222',
    'columns': '\\t'.join([
        '\\r'.join(['Name', '200', '', '', 'L']),
        '\\r'.join(['Value', '120', '', '', 'R']),
        ]),
    'val': '1;1,0',   # format: selected-index ; checked-states
    'on_select': lambda id_dlg, id_ctl, data='', info='': print('sel:', data),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_filter_listview(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    ctx.add('filter_listview', dict(
        name='f_flv_l', x=x0, y=y, w=430,
        val='', ex0=True))
    ctx.label('type=filter_listview:\rfilters the listview below (all columns)',
              x=x0+440, y=y+2, w=w-440)

    sample = [
        ('button_ex', 'theme'), ('listbox_ex', 'theme'), ('treeview', 'theme'),
        ('editor', 'theme'), ('md_view', 'theme'), ('progressbar_ex', 'theme'),
        ('button', 'os'), ('check', 'os'), ('edit', 'os'),
        ('listview', 'os'), ('combo', 'os'), ('tabs', 'os'),
        ]
    ctx.add('listview', dict(
        name='flv_l', x=x0, y=y+52, w=430, h=110,
        items='API\tGroup\r' + '\r'.join(
            '%s\t%s' % pair for pair in sample),
        columns='\t'.join([
            '\r'.join(['API', '240', '', '', 'L']),
            '\r'.join(['Group', '90', '', '', 'L']),
            ]),
        val=0))
    return 168

SNIPPET_FILTER_LISTVIEW = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'filter_listview', 'w': 520, 'h': 320})

# 1) listview, any name:
n = dlg_proc(h, DLG_CTL_ADD, 'listview')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'flist',
    'x': 10, 'y': 40, 'w': 490, 'h': 260,
    'items': 'Name\\rValue\\rone\\r111\\ntwo\\r222',
    'columns': '\\t'.join([
        '\\r'.join(['Name', '200', '', '', 'L']),
        '\\r'.join(['Value', '120', '', '', 'R']),
        ]),
    })

# 2) filter, its name must be 'f_' + name of listview:
n = dlg_proc(h, DLG_CTL_ADD, 'filter_listview')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'f_flist',   # must be 'f_' + listview name
    'x': 10, 'y': 10, 'w': 490,
    'ex0': True,   # filter works for all columns
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# trackbar, progressbar

def build_trackbar(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, index=id_ctl)
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='trk_val',
                 prop={'cap': 'position: %s' % d['val']})
        ctx.status('trackbar on_change: position=%s' % d['val'])

    ctx.add('trackbar', dict(
        name='trk_h', x=x0, y=y, w=380, h=40,
        ex0=0, ex1=0, ex2=100, ex3=1, val=30,
        act=True, on_change=on_change))

    ctx.add('label', dict(
        name='trk_val', x=x0+400, y=y+10, w=150,
        cap='position: 30'))

    # LCL quirk: TTrackBar.SetOrientation swaps w/h when ex0 changes 0->1,
    # so 'ex0' must be applied BEFORE 'w'/'h' (prop dict keeps insertion
    # order), then the geometry applies as written: w=56, h=180
    ctx.add('trackbar', dict(
        name='trk_v',
        ex0=1,
        x=x0+560, y=y, w=56, h=180,
        ex1=0, ex2=100, ex3=1, val=60,
        act=True, on_change=on_change))

    ctx.label('ex0: 0=horizontal, 1=vertical\r'
              'ex1: min, ex2: max\r'
              'ex3: line size',
              x=x0+650, y=y+4, w=w-650)
    ctx.label('horizontal', x=x0, y=y+46, w=150)
    ctx.label('vertical', x=x0+545, y=y+186, w=100)
    return 210

SNIPPET_TRACKBAR = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'trackbar', 'w': 440, 'h': 260})

n = dlg_proc(h, DLG_CTL_ADD, 'trackbar')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my_h',
    'x': 20, 'y': 20, 'w': 300, 'h': 40,
    'ex0': 0,     # orientation: 0 horz, 1 vert
    'ex1': 0,     # min value
    'ex2': 100,   # max value
    'ex3': 1,     # line size
    'val': 30,
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# vertical trackbar: LCL swaps w/h when 'ex0' changes 0->1, so 'ex0' must
# be set BEFORE 'w'/'h' in the prop dict, then w/h apply as written
n = dlg_proc(h, DLG_CTL_ADD, 'trackbar')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my_v',
    'ex0': 1,                   # <- must go before 'w'/'h'
    'x': 350, 'y': 20, 'w': 48, 'h': 200,
    'ex1': 0, 'ex2': 100, 'ex3': 1, 'val': 60,
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_progressbar(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_more(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='pgb_a')
        v = (int(d['val']) + 15) % 100
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='pgb_a', prop={'val': v})
        ctx.status('progressbar: position %d (updated via prop "val")' % v)

    ctx.add('progressbar', dict(
        name='pgb_a', x=x0, y=y, w=320, h=24,
        ex0=0, ex1=0, ex2=100, ex3=True, val=30))
    ctx.add('progressbar', dict(
        name='pgb_b', x=x0+420, y=y, w=28, h=90,
        ex0=1, ex1=0, ex2=100, val=60))
    ctx.add('button', dict(
        name='pgb_btn', x=x0, y=y+34, w=120, h=28,
        cap='+15%', on_change=on_more))
    ctx.label('horz smooth (ex3) and vert (ex0=1);\rcontrol has no events',
              x=x0+140, y=y+36, w=260)
    ctx.label('vertical', x=x0+400, y=y+94, w=90)
    return 118

SNIPPET_PROGRESSBAR = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'progressbar', 'w': 420, 'h': 160})

n = dlg_proc(h, DLG_CTL_ADD, 'progressbar')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300, 'h': 22,
    'ex0': 0,     # 0 horz, 1 vert, 2 right-to-left, 3 top-down
    'ex1': 0,     # min
    'ex2': 100,   # max
    'ex3': True,  # smooth
    'val': 40,    # position (control has no events)
    })

# update later:
dlg_proc(h, DLG_CTL_PROP_SET, name='my', prop={'val': 90})

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# tabs, pages, group, panel, bevel, splitter

def build_tabs(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='tab_a')
        s = 'clicked: tab-%s (tab_hovered=%s)' % (d['val'], d.get('tab_hovered'))
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='tab_lab', prop={'cap': s})
        ctx.status('tabs on_change: ' + s)

    ctx.add('tabs', dict(
        name='tab_a', x=x0, y=y, w=420, h=44,
        items='tab-A\ttab-B\ttab-C',
        val=1, act=True, on_change=on_change))
    ctx.add('label', dict(
        name='tab_lab', x=x0, y=y+54, w=420,
        cap='(not clicked yet)'))
    ctx.label('TabControl without attached pages,\rsee also type=pages',
              x=x0+440, y=y+8, w=w-440)
    return 80

SNIPPET_TABS = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'tabs', 'w': 420, 'h': 170})

n = dlg_proc(h, DLG_CTL_ADD, 'tabs')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 380, 'h': 44,
    'items': 'tab-1\\ttab-2\\ttab-3',
    'val': 0,   # active tab index
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# reading prop 'tab_hovered' gives index of tab under mouse, if any

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_pages(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='pag_a')
        ctx.status('pages on_change: page=%s, tab_hovered=%s' %
                   (d['val'], d.get('tab_hovered')))

    def on_btn(id_dlg, id_ctl, data='', info=''):
        ctx.status('pages: button on page-1 clicked (parent "pag_a.1")')

    ctx.add('pages', dict(
        name='pag_a', x=x0, y=y, w=420, h=140,
        items='General\tAdvanced\tAbout',
        val=0, act=True, on_change=on_change))

    # children on pages: parent = pages-name + '.' + str(page_index)
    ctx.add('label', dict(name='pag_lab0', p='pag_a.0',
                          x=14, y=34, w=350, cap='label on page 0 ("pag_a.0")'))
    ctx.add('check', dict(name='pag_chk0', p='pag_a.0',
                          x=14, y=58, w=350, cap='check on page 0'))
    ctx.add('label', dict(name='pag_lab1', p='pag_a.1',
                          x=14, y=34, w=350, cap='label on page 1 ("pag_a.1")'))
    ctx.add('button', dict(name='pag_btn1', p='pag_a.1',
                           x=14, y=58, w=180, cap='button on page 1',
                           on_change=on_btn))

    ctx.label('PageControl with pages,\rchildren live on "pag_a.N" parents',
              x=x0+440, y=y+8, w=w-440)
    return 152

SNIPPET_PAGES = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'pages', 'w': 420, 'h': 280})

n = dlg_proc(h, DLG_CTL_ADD, 'pages')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'mypages',
    'x': 10, 'y': 10, 'w': 400, 'h': 240,
    'items': 'General\\tAdvanced',
    'val': 0,   # active page index
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# put a control on page N: parent = pages-name + '.' + str(N)
n = dlg_proc(h, DLG_CTL_ADD, 'check')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'chk',
    'p': 'mypages.1',
    'x': 14, 'y': 30, 'w': 300,
    'cap': 'check on page 1',
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_group(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_btn(id_dlg, id_ctl, data='', info=''):
        ctx.status('group: button child clicked (parent=grp_a)')

    ctx.add('group', dict(
        name='grp_a', x=x0, y=y, w=420, h=118,
        cap='type=group'))
    ctx.add('label', dict(name='grp_lab', p='grp_a',
                          x=14, y=26, w=380, cap='label, child of group'))
    ctx.add('check', dict(name='grp_chk', p='grp_a',
                          x=14, y=52, w=380, cap='check, child of group'))
    ctx.add('button', dict(name='grp_btn', p='grp_a',
                           x=14, y=80, w=180, cap='button, child of group',
                           on_change=on_btn))
    ctx.label('rectangle with OS border+caption;\rchildren via prop "p"',
              x=x0+440, y=y+8, w=w-440)
    return 130

SNIPPET_GROUP = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'group', 'w': 420, 'h': 210})

n = dlg_proc(h, DLG_CTL_ADD, 'group')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'mygroup',
    'x': 20, 'y': 20, 'w': 380, 'h': 150,
    'cap': 'group caption',
    })

# children: prop 'p' = name of group control
n = dlg_proc(h, DLG_CTL_ADD, 'check')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'chk',
    'p': 'mygroup',
    'x': 14, 'y': 30, 'w': 300,
    'cap': 'child of group',
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_panel(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_btn(id_dlg, id_ctl, data='', info=''):
        ctx.status('panel: button child clicked (parent=pnl_a)')

    def on_panel(id_dlg, id_ctl, data='', info=''):
        ctx.status('panel on_click at %r' % (data, ))

    ctx.add('panel', dict(
        name='pnl_a', x=x0, y=y, w=420, h=96,
        cap='', color=0xE8E8E8, on_click=on_panel))
    ctx.add('label', dict(name='pnl_lab', p='pnl_a',
                         x=12, y=10, w=380, cap='label, child of panel'))
    ctx.add('button', dict(name='pnl_btn', p='pnl_a',
                           x=12, y=42, w=180, cap='button, child of panel',
                           on_change=on_btn))
    ctx.label('plain container, color via prop "color";\rmoving the panel moves all children',
              x=x0+440, y=y+10, w=w-440)
    return 108

SNIPPET_PANEL = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'panel', 'w': 420, 'h': 210})

n = dlg_proc(h, DLG_CTL_ADD, 'panel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'mypanel',
    'x': 20, 'y': 20, 'w': 380, 'h': 150,
    'cap': '',
    'color': 0xE8E8E8,
    })

# children: prop 'p' = name of panel control;
# moving the panel moves all children
n = dlg_proc(h, DLG_CTL_ADD, 'button')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'btn',
    'p': 'mypanel',
    'x': 12, 'y': 12, 'w': 150,
    'cap': 'child of panel',
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_bevel(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    ctx.add('bevel', dict(
        name='bvl_a', x=x0, y=y, w=260, h=44, ex0=1))
    ctx.label('controls inside a frame', x=x0+14, y=y+13, w=230)

    ctx.add('bevel', dict(
        name='bvl_b', x=x0+280, y=y+18, w=260, h=8, ex0=2))
    ctx.label('ex0=2: top line', x=x0+280, y=y+34, w=200)

    ctx.label('ex0: 0=sunken, 1=frame, 2=top, 3=bottom,\r4=left, 5=right, 6=empty space',
              x=x0+560, y=y+6, w=w-560)
    return 62

SNIPPET_BEVEL = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'bevel', 'w': 420, 'h': 170})

# ex0 - shape: 0 sunken panel, 1 border of 4 lines,
#              2 top line, 3 bottom line, 4 left line, 5 right line,
#              6 empty space
n = dlg_proc(h, DLG_CTL_ADD, 'bevel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 380, 'h': 60,
    'ex0': 1,
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_splitter(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_moved(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, name='spl_L')
        ctx.status('splitter on_change: panel L width=%d' % d['w'])

    ctx.label('drag the 3 splitters; a splitter needs the same "align" as the panel it resizes',
              x=x0, y=y, w=w)

    ctx.add('panel', dict(
        name='spl_par', x=x0, y=y+30, w=w, h=118, cap='', color=ctx.colors['bg']))

    # order matters: aligned controls are processed in reverse creation order,
    # so the client panel goes first, panels next, splitters last
    ctx.add('panel', dict(
        name='spl_c', p='spl_par', x=0, y=0, w=10, h=10,
        align=ALIGN_CLIENT, cap='panel C', color=0xC8C8D8))
    ctx.add('panel', dict(
        name='spl_L', p='spl_par', x=0, y=0, w=170, h=10,
        align=ALIGN_LEFT, cap='panel L', color=0xB8D8B8))
    ctx.add('panel', dict(
        name='spl_R', p='spl_par', x=0, y=0, w=170, h=10,
        align=ALIGN_RIGHT, cap='panel R', color=0xD8B8D8))
    ctx.add('panel', dict(
        name='spl_B', p='spl_par', x=0, y=0, w=10, h=36,
        align=ALIGN_BOTTOM, cap='panel B', color=0xD8D8B8))
    # floating sub-panel of panel L, anchored to its right side,
    # vertically centered
    ctx.add('panel', dict(
        name='spl_LL', p='spl_L', x=10, y=46, w=56, h=30,
        cap='LL', color=0x8080B0,
        a_l=None, a_t=('', '-'), a_r=('', ']')))

    # initial x/y of splitters matter: LCL sorts same-aligned controls by
    # their current position, and a LEFT-aligned splitter resizes the panel
    # on its LEFT, so its initial x must be to the right of panel L
    ctx.add('splitter', dict(
        name='spl_spL', p='spl_par', x=176, y=0, w=6, h=10,
        align=ALIGN_LEFT, ex0=True, ex1=True, ex2=True,
        act=True, on_change=on_moved))
    ctx.add('splitter', dict(
        name='spl_spR', p='spl_par', x=0, y=0, w=6, h=10,
        align=ALIGN_RIGHT, ex0=True, ex1=True, ex2=True))
    ctx.add('splitter', dict(
        name='spl_spB', p='spl_par', x=0, y=0, w=10, h=6,
        align=ALIGN_BOTTOM, ex0=True, ex1=True, ex2=True))
    return 160

SNIPPET_SPLITTER = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'splitter', 'w': 520, 'h': 270})

# container panel with 2 panels and a draggable splitter between;
# the splitter must have the same "align" as the panel it resizes
n = dlg_proc(h, DLG_CTL_ADD, 'panel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'par', 'x': 10, 'y': 10, 'w': 490, 'h': 230, 'cap': '' })

n = dlg_proc(h, DLG_CTL_ADD, 'panel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'pl', 'p': 'par', 'x': 0, 'y': 0, 'w': 150, 'h': 230,
    'align': ALIGN_LEFT, 'cap': 'L' })

n = dlg_proc(h, DLG_CTL_ADD, 'panel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'pr', 'p': 'par', 'x': 0, 'y': 0, 'w': 10, 'h': 230,
    'align': ALIGN_CLIENT, 'cap': 'C' })

n = dlg_proc(h, DLG_CTL_ADD, 'splitter')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'sp', 'p': 'par',
    # initial x must be > width of 'pl': LCL places a LEFT-aligned
    # splitter after the panel on its left, and the splitter resizes
    # that panel, so x=0 would put it at the left edge, where it
    # cannot resize anything
    'x': 156, 'y': 0, 'w': 6, 'h': 230,
    'align': ALIGN_LEFT,   # must be the same align as the linked control
    'ex0': True,   # paint border
    'ex1': True,   # instant repainting on drag
    'act': True,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('moved'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

#------------------------------------------------------------------------------
# label, linklabel, colorpanel, image, scrollbox, filter_listbox

def build_label(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    ctx.add('label', dict(
        name='lab_a', x=x0, y=y, w=200,
        cap='plain label', hint='hint of label'))
    ctx.add('label', dict(
        name='lab_b', x=x0+220, y=y, w=200,
        cap='right aligned (ex0)', ex0=True))
    ctx.add('label', dict(
        name='lab_c', x=x0, y=y+30, w=260,
        cap='styled: bold+italic+underline', font_style='biu'))
    ctx.add('label', dict(
        name='lab_d', x=x0+280, y=y+30, w=260,
        cap='red color (font_color)', font_color=0x0000FF))
    return 58

SNIPPET_LABEL = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'label', 'w': 420, 'h': 160})

n = dlg_proc(h, DLG_CTL_ADD, 'label')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 300,
    'cap': 'read-only text',
    'hint': 'tooltip text',
    # 'ex0': True,              # right aligned
    # 'font_style': 'biu',      # bold/italic/underline/strikeout
    # 'font_color': 0x0000FF,   # red (int color, BGR layout of TColor)
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_linklabel(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_click(id_dlg, id_ctl, data='', info=''):
        ctx.status('linklabel on_click; URL opening is enabled by prop ex0')

    ctx.add('linklabel', dict(
        name='lnk_a', x=x0, y=y, w=330,
        cap='https://github.com/Alexey-T/CudaText',
        ex0='https://github.com/Alexey-T/CudaText',
        on_click=on_click))
    ctx.add('linklabel', dict(
        name='lnk_b', x=x0+350, y=y, w=260,
        cap='custom click (no URL)', on_click=on_click))
    return 30

SNIPPET_LINKLABEL = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'linklabel', 'w': 420, 'h': 150})

n = dlg_proc(h, DLG_CTL_ADD, 'linklabel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 380,
    'cap': 'https://cudatext.github.io',
    'ex0': 'https://cudatext.github.io',   # URL to open (no commas!)
    'on_click': lambda id_dlg, id_ctl, data='', info='': print('clicked'),
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_colorpanel(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_click(id_dlg, id_ctl, data='', info=''):
        ctx.status('colorpanel on_click at %r' % (data, ))

    def on_enter(id_dlg, id_ctl, data='', info=''):
        ctx.status('colorpanel on_mouse_enter')

    def on_exit(id_dlg, id_ctl, data='', info=''):
        ctx.status('colorpanel on_mouse_exit')

    def on_down(id_dlg, id_ctl, data='', info=''):
        ctx.status('colorpanel on_mouse_down at %r' % (data, ))

    def on_up(id_dlg, id_ctl, data='', info=''):
        ctx.status('colorpanel on_mouse_up at %r' % (data, ))

    ctx.add('colorpanel', dict(
        name='clp_a', x=x0, y=y, w=150, h=44,
        ex0=0, ex1=0xA0A0FF, cap='',
        on_click=on_click,
        on_mouse_enter=on_enter, on_mouse_exit=on_exit,
        on_mouse_down=on_down, on_mouse_up=on_up))
    ctx.add('colorpanel', dict(
        name='clp_b', x=x0+160, y=y, w=150, h=44,
        ex0=5, ex1=0xE0E0E0, ex3=0x00A0A0))
    ctx.add('colorpanel', dict(
        name='clp_c', x=x0+320, y=y, w=160, h=44,
        ex0=2, ex1=0x505050, ex2=0xFFFFFF, cap='caption'))
    ctx.label('ex0=border width, ex1=fill,\rex2=font, ex3=border color',
              x=x0+500, y=y+12, w=w-500)
    return 54

SNIPPET_COLORPANEL = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'colorpanel', 'w': 420, 'h': 160})

n = dlg_proc(h, DLG_CTL_ADD, 'colorpanel')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 200, 'h': 40,
    'cap': 'colored panel',
    'ex0': 4,          # border width
    'ex1': 0xE0E0E0,   # color of fill
    'ex2': 0x000000,   # color of font
    'ex3': 0x00A0A0,   # color of border
    # anchors example: attach to the right side of form:
    # 'a_l': None, 'a_r': ('', ']'), 'a_b': ('', ']'), 'sp_a': 6,
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_image(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_click(id_dlg, id_ctl, data='', info=''):
        ctx.status('image on_click at %r' % (data, ))

    def on_paint(id_dlg, id_ctl, data='', info=''):
        # random art painted on the image canvas; the bitmap is sized to
        # the control's CURRENT size (already scaled by DLG_SCALE), so
        # the art fills the whole control at any OS DPI
        from random import randint
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='img_a')
        w_c = max(int(d['w']), 60)
        h_c = max(int(d['h']), 40)

        def rnd_color():
            # bright valid color: each channel 0x60..0xFF
            return (randint(0x60, 0xFF) << 16) + \
                   (randint(0x60, 0xFF) << 8) + randint(0x60, 0xFF)

        def rnd_rect():
            # big rect: always at least 1/3 of the canvas size
            x1 = randint(0, w_c*2//3)
            y1 = randint(0, h_c*2//3)
            x2 = randint(x1+w_c//3, w_c)
            y2 = randint(y1+h_c//3, h_c)
            return x1, y1, x2, y2

        h_img = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='img_a')
        h_bmp = image_proc(h_img, IMAGE_GET_BITMAP)
        cnv = bitmap_proc(h_bmp, BITMAP_GET_CANVAS)
        bitmap_proc(h_bmp, BITMAP_SET_SIZE, w_c, h_c)
        canvas_proc(cnv, CANVAS_SET_ANTIALIAS, style=ANTIALIAS_ON)

        # gradient background (color=from, size=to, style: 0 vert, 1 horz)
        canvas_proc(cnv, CANVAS_GRADIENT, x=0, y=0, x2=w_c, y2=h_c,
                    color=rnd_color(), size=rnd_color(), style=0)

        # several big filled shapes
        for i in range(4):
            xa, ya, xb, yb = rnd_rect()
            canvas_proc(cnv, CANVAS_SET_BRUSH, color=rnd_color(),
                        style=BRUSH_SOLID)
            if i % 2 == 0:
                canvas_proc(cnv, CANVAS_ELLIPSE, x=xa, y=ya, x2=xb, y2=yb)
            else:
                canvas_proc(cnv, CANVAS_RECT_ROUND, x=xa, y=ya, x2=xb, y2=yb,
                            style=12)

        # a few thick random lines
        canvas_proc(cnv, CANVAS_SET_PEN, color=rnd_color(), size=8,
                    style=PEN_STYLE_SOLID)
        for i in range(3):
            xa, ya, xb, yb = rnd_rect()
            canvas_proc(cnv, CANVAS_LINE, x=xa, y=ya, x2=xb, y2=yb)

        # a random triangle
        pts = (randint(0, w_c), randint(0, h_c),
               randint(0, w_c), randint(0, h_c),
               randint(0, w_c), randint(0, h_c))
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=rnd_color(), style=BRUSH_SOLID)
        canvas_proc(cnv, CANVAS_POLYGON, text=pts)

        # caption in a dark strip at the bottom, always readable
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0x101010, style=BRUSH_SOLID)
        canvas_proc(cnv, CANVAS_RECT_FILL, x=0, y=h_c-30, x2=w_c, y2=h_c)
        canvas_proc(cnv, CANVAS_SET_FONT, text='default', color=0xFFFFFF,
                    size=13, style=FONT_B)
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0, style=BRUSH_CLEAR)
        canvas_proc(cnv, CANVAS_TEXT, x=8, y=h_c-25,
                    text='random art %d x %d' % (w_c, h_c))

        # top-right corner: 2 icons of the standard file-tabs imagelist
        # + a small bitmap (IMAGELIST_PAINT + CANVAS_BITMAP_SIZED demos)
        il = app_proc(PROC_GET_TAB_IMAGELIST, '')
        imagelist_proc(il, IMAGELIST_PAINT, (cnv, w_c-40, 6, 0))
        imagelist_proc(il, IMAGELIST_PAINT, (cnv, w_c-20, 6, 1))
        h_bmp2 = bitmap_proc(0, BITMAP_CREATE, 20, 20)
        cnv2 = bitmap_proc(h_bmp2, BITMAP_GET_CANVAS)
        canvas_proc(cnv2, CANVAS_SET_BRUSH, color=0xFF, style=BRUSH_SOLID)
        canvas_proc(cnv2, CANVAS_RECT_FILL, x=0, y=0, x2=20, y2=20)
        canvas_proc(cnv, CANVAS_BITMAP_SIZED, p1=h_bmp2, x=w_c-66, y=6,
                    x2=w_c-46, y2=26)
        bitmap_proc(h_bmp2, BITMAP_FREE)
        ctx.status('image: random art painted (image_proc/bitmap_proc/canvas_proc)')

    def on_clear(id_dlg, id_ctl, data='', info=''):
        # fill the whole canvas with white
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='img_a')
        w_c = max(int(d['w']), 60)
        h_c = max(int(d['h']), 40)
        h_img = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='img_a')
        h_bmp = image_proc(h_img, IMAGE_GET_BITMAP)
        cnv = bitmap_proc(h_bmp, BITMAP_GET_CANVAS)
        bitmap_proc(h_bmp, BITMAP_SET_SIZE, w_c, h_c)
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0xFFFFFF, style=BRUSH_SOLID)
        canvas_proc(cnv, CANVAS_RECT_FILL, x=0, y=0, x2=w_c, y2=h_c)
        ctx.status('image: canvas cleared')

    # left: picture file (prop "items"); checkers = its transparent background
    fn = os.path.join(os.path.dirname(__file__), 'testing_doc1', 'pic', 'nature1.jpg')
    ctx.add('image', dict(
        name='img_pic', x=x0, y=y, w=130, h=110,
        items=fn, ex0=True, ex1=True, on_click=on_click))

    # right: canvas for painting; note: no "items" here - the bitmap is
    # created with image_proc(IMAGE_GET_BITMAP) when the button is clicked
    ctx.add('image', dict(
        name='img_a', x=x0+140, y=y, w=w-140, h=110,
        on_click=on_click))

    ctx.label('left: picture file (prop "items"), checkers = transparent bg;\r'
              'right: canvas for painting - image_proc + bitmap_proc + canvas_proc',
              x=x0, y=y+116, w=w)
    ctx.add('button', dict(
        name='img_btn_paint', x=x0, y=y+170, w=170, h=28,
        cap='Paint random art', on_change=on_paint))
    ctx.add('button', dict(
        name='img_btn_clear', x=x0+180, y=y+170, w=120, h=28,
        cap='Clear canvas', on_change=on_clear))
    return 204

SNIPPET_IMAGE = """import os
h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'image', 'w': 460, 'h': 300})

# 1) static picture from file (prop 'items' = filename);
#    the checkered background is the standard "transparent" fill:
n = dlg_proc(h, DLG_CTL_ADD, 'image')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my_pic',
    'x': 20, 'y': 20, 'w': 160, 'h': 120,
    'items': 'C:\\\\full\\\\path\\\\picture.png',
    'ex0': True,   # center
    'ex1': True,   # stretch
    })

# 2) canvas for painting: image WITHOUT 'items', its bitmap is created by
#    image_proc(IMAGE_GET_BITMAP); size the bitmap to the control's current
#    size (after DLG_SCALE it is already scaled):
n = dlg_proc(h, DLG_CTL_ADD, 'image')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 150, 'w': 420, 'h': 120,
    })
h_image = dlg_proc(h, DLG_CTL_HANDLE, name='my')
d = dlg_proc(h, DLG_CTL_PROP_GET, name='my')
w_px, h_px = int(d['w']), int(d['h'])
h_bitmap = image_proc(h_image, IMAGE_GET_BITMAP)
h_canvas = bitmap_proc(h_bitmap, BITMAP_GET_CANVAS)
bitmap_proc(h_bitmap, BITMAP_SET_SIZE, w_px, h_px)
canvas_proc(h_canvas, CANVAS_GRADIENT, x=0, y=0, x2=w_px, y2=h_px,
            color=0xFFA0A0, size=0xA0A0FF, style=0)
canvas_proc(h_canvas, CANVAS_SET_BRUSH, color=0x00FF00, style=BRUSH_SOLID)
canvas_proc(h_canvas, CANVAS_ELLIPSE, x=10, y=10, x2=w_px-10, y2=h_px-10)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_scrollbox(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_btn(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(id_dlg, DLG_CTL_PROP_GET, index=id_ctl)
        ctx.status('scrollbox child clicked: %r' % d['cap'])

    ctx.label('this whole window is one big type=scrollbox;\r'
              'below is a smaller nested scrollbox with 3 buttons',
              x=x0, y=y, w=w)

    ctx.add('scrollbox', dict(
        name='scr_mini', x=x0, y=y+54, w=330, h=76, cap=''))
    for i in range(3):
        ctx.add('button', dict(
            name='scr_b%d' % i, p='scr_mini',
            x=10, y=8+i*32, w=180,
            cap='button %d in scrollbox' % i, on_change=on_btn))

    ctx.label('children which don\'t fit get auto-shown\rscrollbars; "val" = 2 scroll positions',
              x=x0+350, y=y+54, w=w-350)
    return 138

SNIPPET_SCROLLBOX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'scrollbox', 'w': 400, 'h': 290})

n = dlg_proc(h, DLG_CTL_ADD, 'scrollbox')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'myscroll',
    'x': 10, 'y': 10, 'w': 370, 'h': 260,
    })

# children which don't fit -> auto-shown scrollbars:
for i in range(10):
    n = dlg_proc(h, DLG_CTL_ADD, 'button')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'b%d' % i,
        'p': 'myscroll',
        'x': 10, 'y': 8+i*40, 'w': 200,
        'cap': 'button %d' % i,
        })

# 'val' on reading: 'vert_pos,horz_pos,vert_range,horz_range,vert_page,horz_page'
# 'val' on writing: 'vert_pos,horz_pos'
d = dlg_proc(h, DLG_CTL_PROP_GET, name='myscroll')
print('scroll pos:', d['val'])

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_filter_listbox(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    ctx.add('filter_listbox', dict(
        name='f_flb_l', x=x0, y=y, w=300,
        val=''))
    ctx.label('filters the listbox below;\rfilter name = "f_" + listbox name',
              x=x0+320, y=y+2, w=w-320)

    ctx.add('listbox', dict(
        name='flb_l', x=x0, y=y+54, w=300, h=120,
        items='\t'.join(ALL_WTYPES),
        val=0))
    return 178

SNIPPET_FILTER_LISTBOX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'filter_listbox', 'w': 420, 'h': 330})

# 1) listbox, any name:
n = dlg_proc(h, DLG_CTL_ADD, 'listbox')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'flist',
    'x': 10, 'y': 40, 'w': 400, 'h': 270,
    'items': 'one\\ttwo\\tthree\\tfour',
    })

# 2) filter, its name must be 'f_' + name of listbox:
n = dlg_proc(h, DLG_CTL_ADD, 'filter_listbox')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'f_flist',   # must be 'f_' + listbox name
    'x': 10, 'y': 10, 'w': 400,
    })

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

#------------------------------------------------------------------------------
# legacy dlg_custom info block

def run_dlg_custom():
    """The whole legacy one-call dialog, command 'test dlg_custom'."""
    dlg_custom('TestDlg', 320, 120,
               'type=label\1pos=6,6,310,0\1cap=Legacy one-call dialog\1'
               'type=button\1pos=20,50,100,0\1cap=OK\1ex0=1\1')

def build_dlg_custom(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_run(id_dlg, id_ctl, data='', info=''):
        run_dlg_custom()
        ctx.status('dlg_custom() called - legacy one-call dialog API')

    ctx.label('legacy API: one call builds the entire dialog and returns on the first\r'
              'button click (no callbacks, no live updates); kept for old plugins',
              x=x0, y=y, w=w)
    ctx.add('button', dict(
        name='dcu_btn', x=x0, y=y+56, w=200, h=28,
        cap='Run dlg_custom', on_change=on_run))
    return 92

SNIPPET_DLG_CUSTOM = """# legacy API: one call builds the entire dialog, returns on any button click
# or on changing a control with act=1; no callbacks, no live updates
res = dlg_custom(
    'TestDlg',          # caption
    320, 120,           # size
    'type=label\\1pos=6,6,310,0\\1cap=Test\\1'
    'type=button\\1pos=20,50,100,0\\1cap=OK\\1ex0=1',
    )
print(res)   # (clicked_control_index, state_text) or None if cancelled
"""


#------------------------------------------------------------------------------
# form-level API info block + standalone form demos

def build_form_api(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_events(id_dlg, id_ctl, data='', info=''):
        if ctx.opener:
            ctx.opener()
            ctx.status('form-events demo dialog opened (DLG_SHOW_MODAL)')

    def on_scale(id_dlg, id_ctl, data='', info=''):
        show_scale_demo()
        ctx.status('DLG_SCALE demo dialog opened')

    def on_props(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_PROP_GET)
        msg_box('form props (DLG_PROP_GET):\n%s' % sorted(d.keys()), MB_OK)

    def on_menu(id_dlg, id_ctl, data='', info=''):
        # popup menu at the mouse cursor: MENU_SHOW without coordinates
        h_menu = menu_proc(0, MENU_CREATE)
        menu_proc(h_menu, MENU_ADD, command=2700, caption='About CudaText')
        menu_proc(h_menu, MENU_ADD, command=2707, caption='Hotkey help')
        menu_proc(h_menu, MENU_SHOW)
        ctx.status('menu_proc: popup menu shown at mouse cursor')

    def on_border(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_PROP_GET)
        val = DBORDER_NONE if d['border'] == DBORDER_SIZE else DBORDER_SIZE
        dlg_proc(ctx.h, DLG_PROP_SET, prop={'border': val})
        ctx.status('form border changed (prop "border")')

    def on_sidepanel(id_dlg, id_ctl, data='', info=''):
        show_sidepanel_demo()
        ctx.status('dialog added to the side panel (PROC_SIDEPANEL_ADD_DIALOG)')

    def on_dock(id_dlg, id_ctl, data='', info=''):
        show_docking_demo()
        ctx.status('dialog docked to the editor (DLG_DOCK)')

    ctx.label('this window itself uses form API: on_resize (label top-right), on_key_down\r'
              '(keypreview=True, see statusbar), on_show, DLG_LOCK/UNLOCK, DLG_SCALE',
              x=x0, y=y, w=w)

    ctx.add('button', dict(
        name='frm_btn_events', x=x0, y=y+58, w=200, h=28,
        cap='Open form-events demo', on_change=on_events))
    ctx.add('button', dict(
        name='frm_btn_scale', x=x0+208, y=y+58, w=150, h=28,
        cap='DLG_SCALE demo', on_change=on_scale))
    ctx.add('button', dict(
        name='frm_btn_props', x=x0+366, y=y+58, w=150, h=28,
        cap='Form props', on_change=on_props))

    ctx.add('button', dict(
        name='frm_btn_menu', x=x0, y=y+96, w=140, h=28,
        cap='Menu at mouse', on_change=on_menu))
    ctx.add('button', dict(
        name='frm_btn_border', x=x0+148, y=y+96, w=140, h=28,
        cap='Toggle border', on_change=on_border))
    ctx.add('button', dict(
        name='frm_btn_side', x=x0+296, y=y+96, w=140, h=28,
        cap='Sidepanel demo', on_change=on_sidepanel))
    ctx.add('button', dict(
        name='frm_btn_dock', x=x0+444, y=y+96, w=140, h=28,
        cap='Dock to editor', on_change=on_dock))
    ctx.add('button', dict(
        name='frm_btn_strcb', x=x0+592, y=y+96, w=170, h=28,
        cap='String callback',
        hint='on_change given as a string callback "module=...;func=...;info=...",\r'
             'it prints to the Console panel',
        on_change='module=cuda_testing_dlg_proc_2.testcall;func=callback_main_complex;info=1234;'))
    return 140

SNIPPET_FORM_API = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={
    'cap': 'form features',
    'w': 460, 'h': 300,
    'border': DBORDER_SIZE,   # sizeable border, see DBORDER_nnn
    'color': 0xF0F0F0,
    'keypreview': True,      # needed to get form on_key_down
    'w_min': 300, 'h_min': 200,
    # form events:
    'on_resize': lambda id_dlg, id_ctl, data='', info='': print('resized'),
    'on_show':   lambda id_dlg, id_ctl, data='', info='': print('shown'),
    'on_close_query': lambda id_dlg, id_ctl, data='', info='': True,
    'on_key_down': lambda id_dlg, id_ctl, data='', info='': print(id_ctl, data),
    })

# useful actions:
# dlg_proc(h, DLG_PROP_GET)              - get all form props
# dlg_proc(h, DLG_SCALE)                 - scale form for OS High-DPI
# dlg_proc(h, DLG_LOCK) ... DLG_UNLOCK   - remove flickering on many adds
# dlg_proc(h, DLG_COORD_LOCAL_TO_SCREEN, index=x, index2=y) - to screen coords
# dlg_proc(h, DLG_DOCK, index=h_parent, prop='R')  - dock into another form
# dlg_proc(h, DLG_UNDOCK)                - undock back

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_NONMODAL)
"""


def show_scale_demo():
    """Small dialog which is intentionally NOT scaled on creation: every
    press of its button calls dlg_proc(h, DLG_SCALE) once more, so the
    effect is visible at any DPI (at 100% DPI it does nothing)."""
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Testing of dlg_proc: DLG_SCALE',
        'w': 400, 'h': 200,
        'border': DBORDER_SIZE,
        })

    def add(wtype, name, props):
        n = dlg_proc(h, DLG_CTL_ADD, wtype)
        props = dict(props)
        props['name'] = name
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop=props)
        return n

    add('label', 'sc_lab', dict(
        x=12, y=10, w=360,
        cap='This dialog was created without DLG_SCALE.'))
    add('button', 'sc_btn', dict(
        x=12, y=40, w=230, h=28, cap='Call DLG_SCALE once more'))
    add('edit', 'sc_ed', dict(
        x=12, y=82, w=230, val='some control'))
    add('check', 'sc_chk', dict(
        x=12, y=116, w=230, cap='some check', val=True))
    add('label', 'sc_lab2', dict(
        x=260, y=40, w=120,
        cap='DLG_SCALE multiplies all sizes by the OS High-DPI factor.\r'
            'All other dialogs of this plugin call it once, before showing.',
        font_color=0x808080))

    count = [0]

    def on_scale(id_dlg, id_ctl, data='', info=''):
        count[0] += 1
        dlg_proc(id_dlg, DLG_SCALE)
        dlg_proc(id_dlg, DLG_CTL_PROP_SET, name='sc_lab',
                 prop={'cap': 'DLG_SCALE called %d time(s).' % count[0]})

    dlg_proc(h, DLG_CTL_PROP_SET, name='sc_btn', prop={'on_change': on_scale})

    dlg_proc(h, DLG_SHOW_MODAL)
    dlg_proc(h, DLG_FREE)


def show_sidepanel_demo():
    """Add a small dialog to the CudaText side panel
    (app_proc PROC_SIDEPANEL_ADD_DIALOG), like the old 'test side-panel'."""
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Side dialog',
        'w': 310, 'h': 230,
        'border': DBORDER_SIZE,
        })

    def add(wtype, name, props):
        n = dlg_proc(h, DLG_CTL_ADD, wtype)
        props = dict(props)
        props['name'] = name
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop=props)
        return n

    add('label', 'sd_lab', dict(
        x=12, y=10, w=270,
        cap='Dialog added to the side panel via app_proc\r'
            '(PROC_SIDEPANEL_ADD_DIALOG, (title, handle, icon)).'))

    def on_props(id_dlg, id_ctl, data='', info=''):
        res = dlg_input_ex(2,
            'Set sidebar icon props',
            'ImageIndex:', '5',
            'Hint:', 'side dialog')
        if res is None:
            return
        app_proc(PROC_SIDEPANEL_SET_PROP, ('Side dialog', str(res[0]), res[1]))

    def on_close(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_HIDE)
        app_proc(PROC_SIDEPANEL_REMOVE, 'Side dialog')
        app_proc(PROC_SIDEPANEL_ACTIVATE, 'Tree')

    add('button', 'sd_btn_props', dict(
        x=12, y=76, w=150, h=28, cap='Sidebar icon...', on_change=on_props))
    add('button', 'sd_btn_close', dict(
        x=12, y=110, w=150, h=28, cap='Close', on_change=on_close))

    dlg_proc(h, DLG_SCALE)
    app_proc(PROC_SIDEPANEL_ADD_DIALOG, ('Side dialog', h, 'project.png'))
    app_proc(PROC_SIDEPANEL_ACTIVATE, 'Side dialog')


def show_docking_demo():
    """Dock a non-modal dialog to the current editor split
    (dlg_proc DLG_DOCK + Editor props PROP_SPLIT / PROP_HANDLE_PARENT),
    like the old 'test docking'."""
    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Docked dialog',
        'w': 310, 'h': 150,
        'color': 0xC0E0C0,
        })

    def add(wtype, name, props):
        n = dlg_proc(h, DLG_CTL_ADD, wtype)
        props = dict(props)
        props['name'] = name
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop=props)
        return n

    add('label', 'dk_lab', dict(
        x=12, y=10, w=280,
        cap='Non-modal dialog docked to the editor:\r'
            'dlg_proc(h, DLG_DOCK, prop="R", index=parent_handle)'))

    def on_undock(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_UNDOCK)
        dlg_proc(id_dlg, DLG_PROP_SET, prop={'x': 100, 'y': 100})

    def on_close(id_dlg, id_ctl, data='', info=''):
        dlg_proc(id_dlg, DLG_FREE)

    add('button', 'dk_btn_undock', dict(
        x=12, y=80, w=140, h=28, cap='Undock', on_change=on_undock))
    add('button', 'dk_btn_close', dict(
        x=162, y=80, w=120, h=28, cap='Close', on_change=on_close))

    dlg_proc(h, DLG_SCALE)
    ed.set_prop(PROP_SPLIT, ('v', 500))
    dlg_proc(h, DLG_SHOW_NONMODAL)
    h_parent = ed.get_prop(PROP_HANDLE_PARENT)
    dlg_proc(h, DLG_DOCK, prop='R', index=h_parent)


BLOCKS = [
    dict(id='button',
         desc='native push button; on_change means click',
         match='push native',
         build=build_button,
         snippet=SNIPPET_BUTTON),
    dict(id='check',
         desc='checkbox: 0/1/"?" grayed states',
         match='checkbox',
         build=build_check,
         snippet=SNIPPET_CHECK),
    dict(id='radio',
         desc='radio-button; grouped by parent',
         match='radio button group',
         build=build_radio,
         snippet=SNIPPET_RADIO),
    dict(id='checkbutton',
         desc='toggle-box: button-like checkbox',
         match='toggle box',
         build=build_checkbutton,
         snippet=SNIPPET_CHECKBUTTON),
    dict(id='edit',
         desc='single-line input: ex0/ex1/ex2, texthint',
         match='input line',
         build=build_edit,
         snippet=SNIPPET_EDIT),
    dict(id='edit_pwd',
         desc='input with masked characters',
         match='password',
         build=build_edit_pwd,
         snippet=SNIPPET_EDIT_PWD),
    dict(id='memo',
         desc='multi-line input, ex3=word-wrap',
         match='multiline multi-line text',
         build=build_memo,
         snippet=SNIPPET_MEMO),
    dict(id='spinedit',
         desc='numeric input: min/max/increment',
         match='number spin numeric',
         build=build_spinedit,
         snippet=SNIPPET_SPINEDIT),
    dict(id='combo',
         desc='editable combobox, value is text',
         match='combobox dropdown editable',
         build=build_combo,
         snippet=SNIPPET_COMBO),
    dict(id='combo_ro',
         desc='drop-down only, value is index',
         match='combobox dropdown readonly',
         build=build_combo_ro,
         snippet=SNIPPET_COMBO_RO),
    dict(id='listbox',
         desc='single-choice list, value is index',
         match='list box native',
         build=build_listbox,
         snippet=SNIPPET_LISTBOX),
    dict(id='checklistbox',
         desc='listbox with a checkbox per row',
         match='list box checkboxes',
         build=build_checklistbox,
         snippet=SNIPPET_CHECKLISTBOX),
    dict(id='checkgroup',
         desc='group of checkboxes, val="0,1,0"',
         match='group checkboxes',
         build=build_checkgroup,
         snippet=SNIPPET_CHECKGROUP),
    dict(id='radiogroup',
         desc='radio-buttons in N columns',
         match='group radio buttons columns',
         build=build_radiogroup,
         snippet=SNIPPET_RADIOGROUP),
    dict(id='listview',
         desc='table: columns, icons, sorting',
         match='table report columns rows sort',
         build=build_listview,
         snippet=SNIPPET_LISTVIEW),
    dict(id='checklistview',
         desc='listview with a checkbox per row',
         match='table report columns checkboxes',
         build=build_checklistview,
         snippet=SNIPPET_CHECKLISTVIEW),
    dict(id='trackbar',
         desc='slider, horz/vert (ex0)',
         match='slider',
         build=build_trackbar,
         snippet=SNIPPET_TRACKBAR),
    dict(id='progressbar',
         desc='native progress, no events',
         match='progress bar native',
         build=build_progressbar,
         snippet=SNIPPET_PROGRESSBAR),
    dict(id='tabs',
         desc='TabControl: tabs without pages',
         match='tab control',
         build=build_tabs,
         snippet=SNIPPET_TABS),
    dict(id='pages',
         desc='PageControl, children on "name.N"',
         match='page control notebook',
         build=build_pages,
         snippet=SNIPPET_PAGES),
    dict(id='group',
         desc='titled container (prop "p")',
         match='groupbox titled container',
         build=build_group,
         snippet=SNIPPET_GROUP),
    dict(id='panel',
         desc='plain colored container',
         match='container',
         build=build_panel,
         snippet=SNIPPET_PANEL),
    dict(id='bevel',
         desc='border line (ex0=shape)',
         match='border lines separator',
         build=build_bevel,
         snippet=SNIPPET_BEVEL),
    dict(id='splitter',
         desc='draggable divider, needs "align"',
         match='divider resize',
         build=build_splitter,
         snippet=SNIPPET_SPLITTER),
    dict(id='label',
         desc='read-only text: align, styles, colors',
         match='text caption',
         build=build_label,
         snippet=SNIPPET_LABEL),
    dict(id='linklabel',
         desc='opens URL or handles on_click',
         match='link url',
         build=build_linklabel,
         snippet=SNIPPET_LINKLABEL),
    dict(id='colorpanel',
         desc='colored panel + mouse events',
         match='colored panel',
         build=build_colorpanel,
         snippet=SNIPPET_COLORPANEL),
    dict(id='image',
         desc='picture + canvas for painting',
         match='picture bitmap canvas',
         build=build_image,
         snippet=SNIPPET_IMAGE),
    dict(id='filter_listbox',
         desc='filters a paired listbox "f_xxx"',
         match='search filter listbox',
         build=build_filter_listbox,
         snippet=SNIPPET_FILTER_LISTBOX),
    dict(id='filter_listview',
         desc='filters a paired listview "f_xxx"',
         match='search filter listview',
         build=build_filter_listview,
         snippet=SNIPPET_FILTER_LISTVIEW),
    dict(id='scrollbox',
         desc='container with auto scrollbars',
         match='scroll scrollable',
         build=build_scrollbox,
         snippet=SNIPPET_SCROLLBOX),
    dict(id='dlg_custom',
         desc='legacy one-call dialog API',
         match='legacy simple dialog custom',
         build=build_dlg_custom,
         snippet=SNIPPET_DLG_CUSTOM),
    dict(id='form_api',
         desc='form props, events, DLG_SCALE, dock',
         match='form window events props actions scale dock sidepanel',
         build=build_form_api,
         snippet=SNIPPET_FORM_API),
]
