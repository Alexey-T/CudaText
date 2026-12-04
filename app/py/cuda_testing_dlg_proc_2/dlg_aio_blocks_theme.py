"""Building blocks for the 'all in one' window - part 1: theme-aware controls.

Controls in this module are painted by CudaText itself, and their colors are
taken from the current CudaText UI theme (they change automatically when the
user switches the UI theme, e.g. to a dark one):

- button_ex       (TATButton, colors from the global ATFlatTheme)
- listbox_ex      (TATListbox, incl. owner-drawn items via on_draw_item)
- statusbar       (TATStatus, font/lines from ATFlatTheme; set 'color' for bg)
- toolbar         (TATFlatToolbar, call toolbar_proc(h, TOOLBAR_THEME))
- treeview        (call tree_proc(h, TREE_THEME))
- editor          (ATSynEdit, OptThemed), also editor_edit / editor_combo
- md_view         (TMarkdownControl, ApplyThemeToMarkdown)
- progressbar_ex  (TATGauge, colors from the global ATFlatTheme)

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


# callbacks which must be module-level strings: statusbar cells and toolbar
# buttons accept only string callbacks, and the "func=" form calls
# a module-level function (no Command class is needed for it)

def cb_statusbar_cell(*args, **kwargs):
    msg_box('statusbar: cell clicked\n'
            '(callback of STATUSBAR_SET_CELL_CALLBACK,\n'
            'string form "module=...;func=...")', MB_OK)

def cb_toolbar_about(*args, **kwargs):
    msg_box('toolbar: About pressed\n'
            '(callback via BTN_SET_DATA1,\n'
            'string form "module=...;func=...")', MB_OK)

def cb_toolbar_choice(*args, **kwargs):
    msg_box('toolbar: choice item selected\n'
            '(callback via BTN_SET_DATA1)', MB_OK)


#------------------------------------------------------------------------------
# button_ex

def build_button_ex(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_btn(id_dlg, id_ctl, data='', info=''):
        h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='bex_btn1')
        b = button_proc(h_b, BTN_GET_CHECKED)
        button_proc(h_b, BTN_SET_CHECKED, not b)
        button_proc(h_b, BTN_SET_BOLD, not b)
        ctx.status('button_ex: checked=%s bold=%s (button_proc)' % (not b, not b))

    def on_choice(id_dlg, id_ctl, data='', info=''):
        h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='bex_btn2')
        ctx.status('button_ex kind=choice: item %d (BTN_GET_ITEMINDEX)' %
                   button_proc(h_b, BTN_GET_ITEMINDEX))

    def on_icon(id_dlg, id_ctl, data='', info=''):
        h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='bex_btn3')
        n = button_proc(h_b, BTN_GET_OVERLAY)
        n = 'ovr' if not n else ''
        button_proc(h_b, BTN_SET_OVERLAY, n)
        ctx.status('button_ex: overlay text=%r (BTN_SET_OVERLAY)' % n)

    def on_lines(id_dlg, id_ctl, data='', info=''):
        h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='bex_btn4')
        ctx.bex_n += 1
        button_proc(h_b, BTN_SET_COLOR_LINE, 0x00ff00)
        button_proc(h_b, BTN_SET_COLOR_LINE2, 0x0000ff)
        button_proc(h_b, BTN_SET_OVERLAY, str(ctx.bex_n))
        ctx.status('button_ex: BTN_SET_COLOR_LINE/LINE2 + BTN_SET_OVERLAY %d' %
                   ctx.bex_n)

    il = imagelist_proc(0, IMAGELIST_CREATE, ctx.h)
    imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
    idx = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('find.png'))
    ctx.bex_n = 0

    ctx.add('button_ex', dict(
        name='bex_btn1', x=x0, y=y, w=230, h=32,
        cap='button_ex (click me)', on_change=on_btn))

    n = ctx.add('button_ex', dict(
        name='bex_btn2', x=x0+240, y=y, w=200, h=32,
        cap='kind=choice', on_change=on_choice))
    h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    button_proc(h_b, BTN_SET_KIND, BTNKIND_TEXT_CHOICE)
    button_proc(h_b, BTN_SET_ARROW, True)
    button_proc(h_b, BTN_SET_ITEMS, '\n'.join(['choice-A', 'choice-B', 'choice-C']))
    button_proc(h_b, BTN_SET_ITEMINDEX, 1)

    n = ctx.add('button_ex', dict(
        name='bex_btn3', x=x0+450, y=y, w=w-450, h=32,
        cap='icon + overlay', on_change=on_icon))
    h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    button_proc(h_b, BTN_SET_KIND, BTNKIND_TEXT_ICON_HORZ)
    button_proc(h_b, BTN_SET_IMAGELIST, il)
    button_proc(h_b, BTN_SET_IMAGEINDEX, idx)

    n = ctx.add('button_ex', dict(
        name='bex_btn4', x=x0, y=y+44, w=230, h=48,
        cap='vert icon + lines', on_change=on_lines))
    h_b = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    button_proc(h_b, BTN_SET_KIND, BTNKIND_TEXT_ICON_VERT)
    button_proc(h_b, BTN_SET_IMAGELIST, il)
    button_proc(h_b, BTN_SET_IMAGEINDEX, idx)

    ctx.label('BTNKIND_TEXT_ICON_VERT + 2 color lines + overlay counter',
              x=x0+250, y=y+58, w=w-250)
    return 104

SNIPPET_BUTTON_EX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'button_ex', 'w': 400, 'h': 160})

def on_change(id_dlg, id_ctl, data='', info=''):
    h_btn = dlg_proc(id_dlg, DLG_CTL_HANDLE, name='my')
    button_proc(h_btn, BTN_SET_BOLD, True)
    print('clicked, text:', button_proc(h_btn, BTN_GET_TEXT))

n = dlg_proc(h, DLG_CTL_ADD, 'button_ex')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'cap': 'flat themed button',
    'x': 20, 'y': 20, 'w': 200, 'h': 30,
    'on_change': on_change,
    })

# kind=choice with drop-down items:
n = dlg_proc(h, DLG_CTL_ADD, 'button_ex')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my2',
    'cap': 'choose',
    'x': 20, 'y': 60, 'w': 200, 'h': 30,
    })
h_btn = dlg_proc(h, DLG_CTL_HANDLE, name='my2')
button_proc(h_btn, BTN_SET_KIND, BTNKIND_TEXT_CHOICE)
button_proc(h_btn, BTN_SET_ARROW, True)
button_proc(h_btn, BTN_SET_ITEMS, 'one\\ntwo\\nthree')

dlg_proc(h, DLG_SCALE)   # scale for OS High-DPI
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# listbox_ex

def build_listbox_ex(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        n = listbox_proc(ctx.h_list, LISTBOX_GET_SEL)
        ctx.status('listbox_ex on_change: index %d' % n)

    def on_x(id_dlg, id_ctl, data='', info=''):
        ctx.status('listbox_ex: X mark clicked at item %d (on_click_x)' %
                   listbox_proc(ctx.h_list, LISTBOX_GET_SEL))

    def on_header(id_dlg, id_ctl, data='', info=''):
        ctx.status('listbox_ex on_click_header: column %s' % (data, ))

    def on_cols(id_dlg, id_ctl, data='', info=''):
        cols = listbox_proc(ctx.h_list, LISTBOX_GET_COLUMNS)
        if not cols:
            listbox_proc(ctx.h_list, LISTBOX_SET_COLUMN_SEP, text='|')
            listbox_proc(ctx.h_list, LISTBOX_SET_COLUMNS, text=[-40, 0])
        else:
            listbox_proc(ctx.h_list, LISTBOX_SET_COLUMNS, text=[])
        ctx.status('listbox_ex: columns %r (LISTBOX_SET_COLUMNS)' %
                   listbox_proc(ctx.h_list, LISTBOX_GET_COLUMNS))

    def on_xmarks(id_dlg, id_ctl, data='', info=''):
        n = listbox_proc(ctx.h_list, LISTBOX_GET_SHOW_X)
        n = (n+1) % 3
        listbox_proc(ctx.h_list, LISTBOX_SET_SHOW_X, index=n)
        listbox_proc(ctx.h_list, LISTBOX_SET_HOTTRACK, index=(1 if n else 0))
        ctx.status('listbox_ex: LISTBOX_SET_SHOW_X=%d (0 off, 1 all, 2 hovered)' % n)

    def on_drawn(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='lbx_chk_drawn')
        on = d['val'] == '1'
        listbox_proc(ctx.h_list2, LISTBOX_SET_DRAWN, index=(1 if on else 0))
        ctx.status('listbox_ex: LISTBOX_SET_DRAWN=%d (owner-drawn items on/off)' %
                   (1 if on else 0))

    def on_draw_item(id_dlg, id_ctl, data='', info=''):
        # owner-drawn painting: 'data' has canvas handle, item index, item rect
        cnv = data['canvas']
        index = data['index']
        rect = data['rect']
        sel = listbox_proc(ctx.h_list2, LISTBOX_GET_SEL)
        # make every 5th item bold+italic
        if index % 5 == 0:
            style = FONT_B + FONT_I
            color = 0xB00000
        else:
            style = 0
            color = 0
        canvas_proc(cnv, CANVAS_SET_FONT, text='default', color=color, style=style)
        if index == sel:
            back = 0x806000 + (0xF << index)
            if back > 0xFFFF00:
                back = 0xFFFF00
            canvas_proc(cnv, CANVAS_SET_BRUSH, color=back, style=BRUSH_SOLID)
            canvas_proc(cnv, CANVAS_SET_PEN, color=0x00F0F0, size=1, style=PEN_STYLE_SOLID)
            canvas_proc(cnv, CANVAS_RECT, x=rect[0], y=rect[1], x2=rect[2], y2=rect[3])
        else:
            canvas_proc(cnv, CANVAS_SET_BRUSH, color=0x6060D0, style=BRUSH_SOLID)
            canvas_proc(cnv, CANVAS_RECT_FILL, x=rect[0], y=rect[1], x2=rect[2], y2=rect[3])
        canvas_proc(cnv, CANVAS_TEXT, text='item %d' % index,
                    x=rect[0]+24, y=rect[1]+2)
        # paint an icon of the standard file-tabs imagelist
        il = app_proc(PROC_GET_TAB_IMAGELIST, '')
        imagelist_proc(il, IMAGELIST_PAINT, (cnv, rect[0]+2, rect[1], index % 2))

    n = ctx.add('listbox_ex', dict(
        name='lbx_list', x=x0, y=y, w=410, h=150,
        on_change=on_change, on_click_x=on_x, on_click_header=on_header))
    ctx.h_list = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)

    listbox_proc(ctx.h_list, LISTBOX_SET_HEADER, text='name|value')
    for i in range(10):
        listbox_proc(ctx.h_list, LISTBOX_ADD, index=-1,
                    text='item-%02d|value-%d' % (i, i*7))
    listbox_proc(ctx.h_list, LISTBOX_SET_SEL, index=1)
    listbox_proc(ctx.h_list, LISTBOX_SET_ITEM_H, index=24)
    listbox_proc(ctx.h_list, LISTBOX_SET_SHOW_X, index=2)
    listbox_proc(ctx.h_list, LISTBOX_SET_HOTTRACK, index=1)

    n = ctx.add('listbox_ex', dict(
        name='lbx_list2', x=x0+420, y=y, w=210, h=150,
        on_draw_item=on_draw_item))
    ctx.h_list2 = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    for i in range(12):
        listbox_proc(ctx.h_list2, LISTBOX_ADD, index=-1, text='item-%02d' % i)
    listbox_proc(ctx.h_list2, LISTBOX_SET_SEL, index=2)
    listbox_proc(ctx.h_list2, LISTBOX_SET_ITEM_H, index=24)
    listbox_proc(ctx.h_list2, LISTBOX_SET_DRAWN, index=1)

    ctx.add('button', dict(
        name='lbx_btn_cols', x=x0+640, y=y, w=w-640, h=28,
        cap='Make columns', on_change=on_cols))
    ctx.add('button', dict(
        name='lbx_btn_x', x=x0+640, y=y+34, w=w-640, h=28,
        cap='Toggle X marks', on_change=on_xmarks))
    ctx.add('check', dict(
        name='lbx_chk_drawn', x=x0+640, y=y+70, w=w-640,
        cap='Owner-drawn', val=True, act=True, on_change=on_drawn))

    ctx.label('left: columns+X-marks+hot-track; right: on_draw_item paints items itself',
              x=x0, y=y+158, w=w)
    return 182

SNIPPET_LISTBOX_EX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'listbox_ex', 'w': 420, 'h': 330})

n = dlg_proc(h, DLG_CTL_ADD, 'listbox_ex')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 400, 'h': 270,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('sel changed'),
    })
h_list = dlg_proc(h, DLG_CTL_HANDLE, name='my')

listbox_proc(h_list, LISTBOX_SET_HEADER, text='name|value')
listbox_proc(h_list, LISTBOX_SET_SHOW_X, index=2)  # 0 off, 1 all, 2 hovered
for i in range(10):
    listbox_proc(h_list, LISTBOX_ADD, index=-1, text='item-%d|val-%d' % (i, i))
listbox_proc(h_list, LISTBOX_SET_SEL, index=0)

# columns (negative width = percents, 0 = auto-stretch):
listbox_proc(h_list, LISTBOX_SET_COLUMN_SEP, text='|')
listbox_proc(h_list, LISTBOX_SET_COLUMNS, text=[-50, 0])

# owner-drawn items (see also the "code" button of listbox_ex block
# in cuda_testing_dlg_proc_2 plugin for a full on_draw_item example):
# listbox_proc(h_list, LISTBOX_SET_DRAWN, index=1)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# statusbar

def build_statusbar(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    # 'statusbar' is created docked to the bottom edge of the parent
    # (align=ALIGN_BOTTOM, like a form statusbar); to show it inline in
    # this block, align must be reset to ALIGN_NONE
    n = ctx.add('statusbar', dict(
        name='sb_bar', x=x0, y=y, w=w, h=30,
        align=ALIGN_NONE,
        color=ctx.colors['bg']))
    h_sb = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)

    il = imagelist_proc(0, IMAGELIST_CREATE, ctx.h)
    imagelist_proc(il, IMAGELIST_SET_SIZE, value=(16, 16))
    ic1 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('console.png'))
    statusbar_proc(h_sb, STATUSBAR_SET_IMAGELIST, value=il)

    # cell 1: text+icon, font and lines come from the UI theme
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=11)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=11, value=250)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=11, value='text+icon (themed font)')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_IMAGEINDEX, tag=11, value=ic1)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_HINT, tag=11, value='hint of cell')

    # cell 2: per-cell custom colors
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=22)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=22, value=150)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=22, value='per-cell colors')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_COLOR_BACK, tag=22, value=0x00A0A0)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_COLOR_FONT, tag=22, value=0xFFFFFF)

    # cell 3: per-cell font name and font size
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=44)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=44, value=180)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=44, value='custom font')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_FONT_NAME, tag=44, value='Courier')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_FONT_SIZE, tag=44, value=15)

    # cell 4: right-aligned, clickable (only string callbacks here)
    statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=33)
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=33, value='click me')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_ALIGN, tag=33, value='R')
    statusbar_proc(h_sb, STATUSBAR_SET_CELL_CALLBACK, tag=33,
                   value='module=cuda_testing_dlg_proc_2.dlg_aio_blocks_theme;func=cb_statusbar_cell;')

    ctx.label('this bar is shown inline because its prop "align" is ALIGN_NONE;\r'
              'a statusbar is usually docked to the bottom edge of the window\r'
              '("align": ALIGN_BOTTOM) - like the bar at the bottom of this window',
              x=x0, y=y+40, w=w)
    return 118

SNIPPET_STATUSBAR = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'statusbar', 'w': 500, 'h': 130})

n = dlg_proc(h, DLG_CTL_ADD, 'statusbar')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 480, 'h': 28,
    'align': ALIGN_NONE,  # else the bar docks to the bottom of the parent
    })
h_sb = dlg_proc(h, DLG_CTL_HANDLE, name='my')

statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=101)  # tag to address the cell
statusbar_proc(h_sb, STATUSBAR_SET_CELL_SIZE, tag=101, value=200)
statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=101, value='cell A')
statusbar_proc(h_sb, STATUSBAR_SET_CELL_HINT, tag=101, value='hint of cell A')

statusbar_proc(h_sb, STATUSBAR_ADD_CELL, tag=102)
statusbar_proc(h_sb, STATUSBAR_SET_CELL_AUTOSTRETCH, tag=102, value=True)
statusbar_proc(h_sb, STATUSBAR_SET_CELL_TEXT, tag=102, value='stretched cell')
statusbar_proc(h_sb, STATUSBAR_SET_CELL_ALIGN, tag=102, value='R')
statusbar_proc(h_sb, STATUSBAR_SET_CELL_CALLBACK, tag=102,
    value='module=my_plugin;func=my_click;')  # only string callbacks here

# font/line colors follow the UI theme; per-cell extras are optional:
statusbar_proc(h_sb, STATUSBAR_SET_CELL_COLOR_BACK, tag=101, value=0x00A0A0)
statusbar_proc(h_sb, STATUSBAR_SET_CELL_COLOR_FONT, tag=101, value=0xFFFFFF)
statusbar_proc(h_sb, STATUSBAR_SET_CELL_FONT_NAME, tag=101, value='Courier')
statusbar_proc(h_sb, STATUSBAR_SET_CELL_FONT_SIZE, tag=101, value=15)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# toolbar

def build_toolbar(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_menu(id_dlg, id_ctl, data='', info=''):
        h_tb = dlg_proc(ctx.h, DLG_CTL_HANDLE, name='tb_bar')
        n = toolbar_proc(h_tb, TOOLBAR_GET_INDEX_HOVERED)
        ctx.status('toolbar on_menu (right-click): hovered button index %d' % n)

    n = ctx.add('toolbar', dict(
        name='tb_bar', x=x0, y=y, w=w, h=40, on_menu=on_menu))
    h_tb = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)

    il = toolbar_proc(h_tb, TOOLBAR_GET_IMAGELIST)
    imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
    ic1 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('find.png'))
    ic2 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('console.png'))

    def add_btn():
        toolbar_proc(h_tb, TOOLBAR_ADD_ITEM)
        return toolbar_proc(h_tb, TOOLBAR_GET_BUTTON_HANDLE,
                            index=toolbar_proc(h_tb, TOOLBAR_GET_COUNT)-1)

    btn = add_btn()
    button_proc(btn, BTN_SET_KIND, BTNKIND_TEXT_ICON_HORZ)
    button_proc(btn, BTN_SET_TEXT, 'About')
    button_proc(btn, BTN_SET_IMAGELIST, il)
    button_proc(btn, BTN_SET_IMAGEINDEX, ic1)
    button_proc(btn, BTN_SET_DATA1, 'module=cuda_testing_dlg_proc_2.dlg_aio_blocks_theme;func=cb_toolbar_about;')

    btn = add_btn()
    button_proc(btn, BTN_SET_KIND, BTNKIND_ICON_ONLY)
    button_proc(btn, BTN_SET_IMAGELIST, il)
    button_proc(btn, BTN_SET_IMAGEINDEX, ic2)
    button_proc(btn, BTN_SET_HINT, 'icon-only button')

    btn = add_btn()
    button_proc(btn, BTN_SET_KIND, BTNKIND_TEXT_CHOICE)
    button_proc(btn, BTN_SET_TEXT, 'choice')
    button_proc(btn, BTN_SET_ARROW, True)
    button_proc(btn, BTN_SET_ITEMS, '\n'.join(['choice-A', 'choice-B', 'choice-C']))
    button_proc(btn, BTN_SET_WIDTH, 140)
    button_proc(btn, BTN_SET_DATA1, 'module=cuda_testing_dlg_proc_2.dlg_aio_blocks_theme;func=cb_toolbar_choice;')

    # BTN_SET_DATA1 can also hold str(command code) to run a CudaText command
    btn = add_btn()
    button_proc(btn, BTN_SET_KIND, BTNKIND_TEXT_ICON_HORZ)
    button_proc(btn, BTN_SET_TEXT, 'Help')
    button_proc(btn, BTN_SET_IMAGELIST, il)
    button_proc(btn, BTN_SET_IMAGEINDEX, ic2)
    button_proc(btn, BTN_SET_DATA1, '2707')  # command: Hotkey help

    toolbar_proc(h_tb, TOOLBAR_UPDATE)
    toolbar_proc(h_tb, TOOLBAR_THEME)  # apply UI theme colors, keep it themed
    return 50

SNIPPET_TOOLBAR = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'toolbar', 'w': 520, 'h': 150})

n = dlg_proc(h, DLG_CTL_ADD, 'toolbar')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 500, 'h': 40,
    })
h_tb = dlg_proc(h, DLG_CTL_HANDLE, name='my')

il = toolbar_proc(h_tb, TOOLBAR_GET_IMAGELIST)
imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
ic = imagelist_proc(il, IMAGELIST_ADD, value='C:\\\\full\\\\path\\\\icon.png')

toolbar_proc(h_tb, TOOLBAR_ADD_ITEM)
btn = toolbar_proc(h_tb, TOOLBAR_GET_BUTTON_HANDLE,
                   index=toolbar_proc(h_tb, TOOLBAR_GET_COUNT)-1)
button_proc(btn, BTN_SET_KIND, BTNKIND_TEXT_ICON_HORZ)
button_proc(btn, BTN_SET_TEXT, 'About')
button_proc(btn, BTN_SET_IMAGELIST, il)
button_proc(btn, BTN_SET_IMAGEINDEX, ic)
button_proc(btn, BTN_SET_DATA1, 'module=my_plugin;func=on_about;')  # string callback
# or run a CudaText command: button_proc(btn, BTN_SET_DATA1, '2707')

toolbar_proc(h_tb, TOOLBAR_UPDATE)
toolbar_proc(h_tb, TOOLBAR_THEME)  # apply colors of current UI theme

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# treeview

def build_treeview(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def sel_text():
        h_item = tree_proc(ctx.h_tree, TREE_ITEM_GET_SELECTED)
        if not h_item:
            return '(none)'
        return tree_proc(ctx.h_tree, TREE_ITEM_GET_PROPS, id_item=h_item)['text']

    def on_change(id_dlg, id_ctl, data='', info=''):
        ctx.status('treeview on_change: selected %r' % sel_text())

    def on_dbl(id_dlg, id_ctl, data='', info=''):
        ctx.status('treeview on_click_dbl: %r' % sel_text())

    def on_fold(id_dlg, id_ctl, data='', info=''):
        prop = tree_proc(ctx.h_tree, TREE_ITEM_GET_PROPS, id_item=data)
        ctx.status('treeview on_fold: %r' % prop['text'])

    def on_unfold(id_dlg, id_ctl, data='', info=''):
        prop = tree_proc(ctx.h_tree, TREE_ITEM_GET_PROPS, id_item=data)
        ctx.status('treeview on_unfold: %r' % prop['text'])

    def on_add(id_dlg, id_ctl, data='', info=''):
        h_item = tree_proc(ctx.h_tree, TREE_ITEM_GET_SELECTED) or 0
        h_new = tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=h_item, index=-1,
                          text='added-%d' % ctx.tree_added, image_index=ctx.tree_icon2)
        ctx.tree_added += 1
        tree_proc(ctx.h_tree, TREE_ITEM_UNFOLD, id_item=h_item)
        tree_proc(ctx.h_tree, TREE_ITEM_SELECT, id_item=h_new)
        ctx.status('treeview: TREE_ITEM_ADD under %r' % (sel_text() or 'root'))

    def on_range(id_dlg, id_ctl, data='', info=''):
        h_item = tree_proc(ctx.h_tree, TREE_ITEM_GET_SELECTED) or 0
        tree_proc(ctx.h_tree, TREE_ITEM_SET_RANGE, id_item=h_item, text=(2, 2, 5, 5))
        r = tree_proc(ctx.h_tree, TREE_ITEM_GET_RANGE, id_item=h_item)
        ctx.status('treeview: TREE_ITEM_SET/GET_RANGE -> %r' % (r, ))

    n = ctx.add('treeview', dict(
        name='tv_tree', x=x0, y=y, w=w-200, h=170,
        on_change=on_change, on_click_dbl=on_dbl,
        on_fold=on_fold, on_unfold=on_unfold))
    ctx.h_tree = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    ctx.tree_added = 1

    tree_proc(ctx.h_tree, TREE_THEME)  # apply UI theme colors

    il = imagelist_proc(0, IMAGELIST_CREATE, ctx.h)
    imagelist_proc(il, IMAGELIST_SET_SIZE, value=(20, 20))
    ctx.tree_icon1 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('tree.png'))
    ctx.tree_icon2 = imagelist_proc(il, IMAGELIST_ADD, value=icon_path('tabs.png'))
    tree_proc(ctx.h_tree, TREE_SET_IMAGELIST, text=il)

    tree_proc(ctx.h_tree, TREE_LOCK)
    it1 = tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=0, index=-1,
                    text='item-1', image_index=ctx.tree_icon1)
    it2 = tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=0, index=-1,
                    text='item-2', image_index=ctx.tree_icon2)
    it11 = tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=it1, index=-1,
                     text='sub-item-1.1', image_index=ctx.tree_icon1)
    it12 = tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=it1, index=-1,
                     text='sub-item-1.2')
    tree_proc(ctx.h_tree, TREE_ITEM_ADD, id_item=it11, index=-1,
              text='sub-sub-item-1.1.1')
    tree_proc(ctx.h_tree, TREE_UNLOCK)
    tree_proc(ctx.h_tree, TREE_ITEM_UNFOLD_DEEP, id_item=0)
    tree_proc(ctx.h_tree, TREE_ITEM_SELECT, id_item=it12)

    ctx.add('button', dict(
        name='tv_btn_add', x=x0+w-190, y=y, w=190, h=28,
        cap='Add sub-item', on_change=on_add))
    ctx.add('button', dict(
        name='tv_btn_range', x=x0+w-190, y=y+34, w=190, h=28,
        cap='Range test (set/get)', on_change=on_range))

    return 178

SNIPPET_TREEVIEW = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'treeview', 'w': 420, 'h': 340})

n = dlg_proc(h, DLG_CTL_ADD, 'treeview')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 400, 'h': 280,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('sel changed'),
    })
h_tree = dlg_proc(h, DLG_CTL_HANDLE, name='my')

tree_proc(h_tree, TREE_THEME)  # apply colors of current UI theme

tree_proc(h_tree, TREE_LOCK)
it1 = tree_proc(h_tree, TREE_ITEM_ADD, id_item=0, index=-1, text='item-1')
it2 = tree_proc(h_tree, TREE_ITEM_ADD, id_item=0, index=-1, text='item-2')
tree_proc(h_tree, TREE_ITEM_ADD, id_item=it1, index=-1, text='sub-1.1')
tree_proc(h_tree, TREE_ITEM_ADD, id_item=it1, index=-1, text='sub-1.2')
tree_proc(h_tree, TREE_UNLOCK)
tree_proc(h_tree, TREE_ITEM_UNFOLD_DEEP, id_item=0)

h_sel = tree_proc(h_tree, TREE_ITEM_GET_SELECTED)
if h_sel:
    print('selected:', tree_proc(h_tree, TREE_ITEM_GET_PROPS, id_item=h_sel))

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# editor, editor_edit, editor_combo

ED_SAMPLE = (
    '# Markdown in type=editor\r'
    'full-featured editor with lexer,\r'
    '**bold** *italic* `code`\r'
)

def build_editor(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_change: %d lines' % ctx.ed.get_line_count())

    def on_caret(id_dlg, id_ctl, data='', info=''):
        (x, y1, x2, y2) = ctx.ed.get_carets()[0]
        ctx.status('editor on_caret: line %d, col %d' % (y1+1, x+1))

    def on_scroll(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_scroll')

    def on_paste(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_paste: %r' % (data, ))

    def on_key_down(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_key_down')

    def on_key_up(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_key_up')

    def on_click_gutter(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_click_gutter: %r' % (data, ))

    def on_click_gap(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_click_gap: %r' % (data, ))

    def on_click_link(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor on_click_link: %r' % (data, ))

    def on_menu(id_dlg, id_ctl, data='', info=''):
        # return False to block the standard context menu
        ctx.status('editor on_menu: std context menu blocked (returned False)')
        return False

    def on_minimap(id_dlg, id_ctl, data='', info=''):
        d = dlg_proc(ctx.h, DLG_CTL_PROP_GET, name='ed_chk_minimap')
        on = d['val'] == '1'
        ctx.ed.set_prop(PROP_MINIMAP, on)
        ctx.status('editor: PROP_MINIMAP=%s' % on)

    def on_gap(id_dlg, id_ctl, data='', info=''):
        # paint a bitmap and attach it to the gutter of line 3 (ed.gap)
        h_bmp = bitmap_proc(0, BITMAP_CREATE, 320, 36)
        cnv = bitmap_proc(h_bmp, BITMAP_GET_CANVAS)
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0xa0ffa0)
        canvas_proc(cnv, CANVAS_SET_ANTIALIAS, style=ANTIALIAS_ON)
        canvas_proc(cnv, CANVAS_POLYGON, '100,0,200,18,100,35')
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0xffffff, style=BRUSH_CLEAR)
        canvas_proc(cnv, CANVAS_TEXT, x=220, y=10, text='gap')
        canvas_proc(cnv, CANVAS_SET_BRUSH, color=0xffffff, style=BRUSH_SOLID)
        ctx.ed.gap(GAP_ADD, 2, h_bmp, tag=10)
        ctx.status('editor: bitmap gap added to line 3 (ed.gap, GAP_ADD)')

    n = ctx.add('editor', dict(
        name='ed_main', x=x0, y=y, w=w, h=170,
        on_change=on_change, on_caret=on_caret, on_scroll=on_scroll,
        on_paste=on_paste, on_key_down=on_key_down, on_key_up=on_key_up,
        on_click_gutter=on_click_gutter, on_click_gap=on_click_gap,
        on_click_link=on_click_link, on_menu=on_menu))
    ctx.ed = Editor(dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n))
    ctx.ed.set_text_all(ED_SAMPLE)
    ctx.ed.set_prop(PROP_LEXER_FILE, 'Markdown')
    ctx.ed.set_prop(PROP_MINIMAP, False)

    ctx.add('check', dict(
        name='ed_chk_minimap', x=x0, y=y+178, w=110,
        cap='Minimap', act=True, on_change=on_minimap))
    ctx.add('button', dict(
        name='ed_btn_gap', x=x0+120, y=y+176, w=190, h=28,
        cap='Add gap to line 3', on_change=on_gap))
    ctx.label('events: on_change, on_caret, on_scroll, on_paste, on_key_down/up,\r'
              'on_click_gutter/gap/link; on_menu blocks the std menu',
              x=x0+320, y=y+176, w=w-320)
    return 224

SNIPPET_EDITOR = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'editor', 'w': 600, 'h': 400})

n = dlg_proc(h, DLG_CTL_ADD, 'editor')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 580, 'h': 380,
    'on_change': lambda id_dlg, id_ctl, data='', info='': print('changed'),
    })

# full Editor API works on the control:
ed = Editor(dlg_proc(h, DLG_CTL_HANDLE, name='my'))
ed.set_text_all('# Hello\\n')
ed.set_prop(PROP_LEXER_FILE, 'Markdown')
ed.set_prop(PROP_MINIMAP, False)

# attach a painted bitmap to the gutter of line 3:
h_bmp = bitmap_proc(0, BITMAP_CREATE, 320, 36)
cnv = bitmap_proc(h_bmp, BITMAP_GET_CANVAS)
canvas_proc(cnv, CANVAS_SET_BRUSH, color=0xa0ffa0)
canvas_proc(cnv, CANVAS_RECT_FILL, x=0, y=0, x2=320, y2=36)
ed.gap(GAP_ADD, 2, h_bmp, tag=10)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_editor_edit(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor_edit on_change: %r' % ctx.ed1.get_text_all())

    n = ctx.add('editor_edit', dict(
        name='ed_line', x=x0, y=y, w=430, h=26,
        texthint='one-line editor, arrow-down for history',
        on_change=on_change))
    ctx.ed1 = Editor(dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n))
    ctx.ed1.set_prop(PROP_COMBO_ITEMS, '\n'.join(['suggestion-1', 'suggestion-2', 'suggestion-3']))
    ctx.ed1.set_text_all('editable text')

    ctx.label('type=editor_edit: history via PROP_COMBO_ITEMS',
              x=x0+440, y=y+3, w=w-440)
    return 36

SNIPPET_EDITOR_EDIT = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'editor_edit', 'w': 420, 'h': 130})

n = dlg_proc(h, DLG_CTL_ADD, 'editor_edit')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 400, 'h': 26,
    'texthint': 'type here...',
    })

ed = Editor(dlg_proc(h, DLG_CTL_HANDLE, name='my'))
ed.set_prop(PROP_COMBO_ITEMS, '\\n'.join(['first', 'second']))  # drop-down history
ed.set_text_all('initial text')

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""

def build_editor_combo(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_change(id_dlg, id_ctl, data='', info=''):
        ctx.status('editor_combo on_change: %r' % ctx.ed2.get_text_all())

    n = ctx.add('editor_combo', dict(
        name='ed_combo', x=x0, y=y, w=430, h=26,
        on_change=on_change))
    ctx.ed2 = Editor(dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n))
    ctx.ed2.set_prop(PROP_COMBO_ITEMS, '\n'.join(['history-A', 'history-B', 'history-C']))
    ctx.ed2.set_text_all('editor_combo text')

    ctx.label('type=editor_combo: arrow + history via PROP_COMBO_ITEMS',
              x=x0+440, y=y+3, w=w-440)
    return 36

SNIPPET_EDITOR_COMBO = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'editor_combo', 'w': 420, 'h': 130})

n = dlg_proc(h, DLG_CTL_ADD, 'editor_combo')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 400, 'h': 26,
    })

ed = Editor(dlg_proc(h, DLG_CTL_HANDLE, name='my'))
ed.set_prop(PROP_COMBO_ITEMS, '\\n'.join(['aa', 'bb']))  # items of drop-down
ed.set_text_all('text')

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# md_view

MD_SAMPLE = (
    '# Markdown viewer\r'
    'Themed control: **bold**, *italic*, `code`, [link](https://cudatext.github.io)\r'
    '\r'
    '* list item 1\r'
    '* list item 2\r'
    '\r'
    '```\r'
    'fenced code block\r'
    '```\r'
)

# full-size demo document shipped with the plugin; the md_view keeps its
# fixed size and is scrolled with the "Scroll up/down" buttons (md_proc)
MD_DOC_FILE = os.path.join('testing_doc1', 'markdown+html.md')

MD_SCROLL_STEP = 60      # scroll step of the buttons, design pixels


def md_doc_path():
    """Absolute path of the shipped demo .md document ('' if not installed)."""
    fn = os.path.join(os.path.dirname(__file__), MD_DOC_FILE)
    return fn if os.path.isfile(fn) else ''


def md_doc_lines():
    """Line count of the shipped demo .md document ('?' if not installed)."""
    fn = md_doc_path()
    if not fn:
        return '?'
    try:
        with open(fn, 'r', encoding='utf-8-sig', errors='replace') as f:
            return sum(1 for _ in f)
    except Exception:
        return '?'


_mdw = None    # handle of the shown single-window markdown viewer


def show_md_view_window():
    """Show the markdown viewer as a single resizable window: one big
    md_view occupies all the free space (it grows/shrinks when the window
    is resized), the control buttons (load file, custom colors, scrolling)
    are at the bottom. Called by the "Open in window" button of the
    md_view block; showing it again re-creates the window."""
    global _mdw
    if _mdw is not None:
        try:
            dlg_proc(_mdw, DLG_FREE)
        except Exception:
            pass
        _mdw = None

    from .dlg_all_in_one import get_theme_colors   # late import (circular)
    colors = get_theme_colors()

    h = dlg_proc(0, DLG_CREATE)
    dlg_proc(h, DLG_PROP_SET, prop={
        'cap': 'Testing of dlg_proc: md_view (single window)',
        'w': 700, 'h': 500,
        'w_min': 540, 'h_min': 300,
        'border': DBORDER_SIZE,     # sizable window
        'color': colors['bg'],
        })

    # bottom panel with the control buttons ("at the end" of the window)
    n = dlg_proc(h, DLG_CTL_ADD, 'panel')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'mdw_panel',
        'align': ALIGN_BOTTOM, 'h': 44,
        'cap': '',
        'color': colors['bg'],
        })

    # the md_view itself: fills all the space above the buttons and
    # follows the window size (align=ALIGN_CLIENT)
    n = dlg_proc(h, DLG_CTL_ADD, 'md_view')
    dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
        'name': 'mdw_view',
        'align': ALIGN_CLIENT,
        'autosize': False,
        'border': False,
        })
    h_md = dlg_proc(h, DLG_CTL_HANDLE, name='mdw_view')
    md_y = [0]

    def set_cap(basename=''):
        dlg_proc(h, DLG_PROP_SET, prop={
            'cap': 'Testing of dlg_proc: md_view (single window)%s'
                   % ((' - ' + basename) if basename else '')})

    def on_load_doc(id_dlg, id_ctl, data='', info=''):
        fn = md_doc_path()
        if fn:
            md_proc(h_md, MD_SET_FOLDER, os.path.dirname(fn))
            md_proc(h_md, MD_LOAD_FILE, fn)
            set_cap(os.path.basename(fn))

    def on_load_file(id_dlg, id_ctl, data='', info=''):
        fn = dlg_file(True, '', os.path.dirname(__file__),
                      'Markdown files|*.md', 'Open Markdown file')
        if fn:
            md_proc(h_md, MD_SET_FOLDER, os.path.dirname(fn))
            md_proc(h_md, MD_LOAD_FILE, fn)
            set_cap(os.path.basename(fn))

    def on_colors(id_dlg, id_ctl, data='', info=''):
        md_proc(h_md, MD_SET_COLOR_BACK, 0xD0D0C0)
        md_proc(h_md, MD_SET_COLOR_FONT, 0x008000)
        md_proc(h_md, MD_SET_COLOR_BACK_CODE, 0xE0E080)

    def on_scroll(dy):
        def _on_click(id_dlg, id_ctl, data='', info=''):
            md_y[0] = md_proc(h_md, MD_SET_SCROLL_Y,
                              max(0, md_y[0]+dy))
            md_y[0] = md_proc(h_md, MD_GET_SCROLL_Y)
        return _on_click

    btns = [
        ('mdw_up', 'Scroll up', 85, on_scroll(-MD_SCROLL_STEP)),
        ('mdw_dn', 'Scroll down', 95, on_scroll(+MD_SCROLL_STEP)),
        ('mdw_doc', 'Load doc1', 88, on_load_doc),
        ('mdw_file', 'Load file...', 100, on_load_file),
        ('mdw_col', 'Custom colors', 102, on_colors),
        ]
    x = 10
    for nm, cap, wbtn, cb in btns:
        n = dlg_proc(h, DLG_CTL_ADD, 'button')
        dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
            'name': nm, 'p': 'mdw_panel',
            'x': x, 'y': 9, 'w': wbtn, 'h': 26,
            'cap': cap, 'on_change': cb,
            })
        x += wbtn+6

    fn = md_doc_path()
    if fn:
        md_proc(h_md, MD_SET_FOLDER, os.path.dirname(fn))
        md_proc(h_md, MD_LOAD_FILE, fn)
        set_cap(os.path.basename(fn))
    else:
        md_proc(h_md, MD_SET_TEXT, MD_SAMPLE)

    dlg_proc(h, DLG_SCALE)
    dlg_proc(h, DLG_SHOW_NONMODAL)
    _mdw = h
    return h


def build_md_view(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def scroll_by(dy):
        ctx.md_y = md_proc(ctx.h_md, MD_SET_SCROLL_Y,
                           max(0, ctx.md_y+dy))
        ctx.md_y = md_proc(ctx.h_md, MD_GET_SCROLL_Y)
        ctx.status('md_view: scroll y=%d' % ctx.md_y)

    def on_up(id_dlg, id_ctl, data='', info=''):
        scroll_by(-MD_SCROLL_STEP)

    def on_down(id_dlg, id_ctl, data='', info=''):
        scroll_by(+MD_SCROLL_STEP)

    def on_load_doc(id_dlg, id_ctl, data='', info=''):
        # load the shipped big demo document ('markdown+html.md'):
        # a folder must be set for relative paths of images inside it
        fn = md_doc_path()
        if fn:
            md_proc(ctx.h_md, MD_SET_FOLDER, os.path.dirname(fn))
            md_proc(ctx.h_md, MD_LOAD_FILE, fn)
            ctx.status('md_view: MD_LOAD_FILE %r (scroll it with the buttons)'
                       % os.path.basename(fn))

    def on_load_file(id_dlg, id_ctl, data='', info=''):
        fn = dlg_file(True, '', os.path.dirname(__file__),
                      'Markdown files|*.md', 'Open Markdown file')
        if fn:
            md_proc(ctx.h_md, MD_SET_FOLDER, os.path.dirname(fn))
            md_proc(ctx.h_md, MD_LOAD_FILE, fn)
            ctx.status('md_view: MD_LOAD_FILE %r' % fn)

    def on_load_editor(id_dlg, id_ctl, data='', info=''):
        md_proc(ctx.h_md, MD_LOAD_EDITOR, ed.get_prop(PROP_HANDLE_SELF))
        ctx.status('md_view: MD_LOAD_EDITOR (current editor)')

    def on_sel_clear(id_dlg, id_ctl, data='', info=''):
        md_proc(ctx.h_md, MD_SEL_CLEAR)
        ctx.status('md_view: MD_SEL_CLEAR')

    def on_colors(id_dlg, id_ctl, data='', info=''):
        md_proc(ctx.h_md, MD_SET_COLOR_BACK, 0xD0D0C0)
        md_proc(ctx.h_md, MD_SET_COLOR_FONT, 0x008000)
        md_proc(ctx.h_md, MD_SET_COLOR_BACK_CODE, 0xE0E080)
        ctx.status('md_view: MD_SET_COLOR_BACK/FONT/BACK_CODE set (overrides theme)')

    # 'autosize': False is important: md_view auto-sizes to its document,
    # which would overlap the controls below; the control keeps its fixed
    # size and the big document is scrolled inside it (buttons below)
    n = ctx.add('md_view', dict(
        name='md_view1', x=x0, y=y, w=640, h=235,
        autosize=False,
        border=False))
    ctx.h_md = dlg_proc(ctx.h, DLG_CTL_HANDLE, index=n)
    ctx.md_y = 0
    fn = md_doc_path()
    if fn:
        md_proc(ctx.h_md, MD_SET_FOLDER, os.path.dirname(fn))
        md_proc(ctx.h_md, MD_LOAD_FILE, fn)
    else:
        md_proc(ctx.h_md, MD_SET_TEXT, MD_SAMPLE)

    def on_open_win(id_dlg, id_ctl, data='', info=''):
        show_md_view_window()
        ctx.status('md_view: opened in a resizable single window')

    btns = [
        ('md_btn_win', 'Open in window', on_open_win),
        ('md_btn_up', 'Scroll up', on_up),
        ('md_btn_dn', 'Scroll down', on_down),
        ('md_btn_doc', 'Load doc1', on_load_doc),
        ('md_btn_file', 'Load file...', on_load_file),
        ('md_btn_ed', 'Load cur. editor', on_load_editor),
        ('md_btn_sel', 'Clear selection', on_sel_clear),
        ('md_btn_col', 'Custom colors', on_colors),
        ]
    for i, (nm, cap, cb) in enumerate(btns):
        ctx.add('button', dict(
            name=nm, x=x0+650, y=y+i*30, w=w-650, h=26,
            cap=cap, on_change=cb))

    ctx.label('loaded "testing_doc1/markdown+html.md" (%s lines);\r'
              'the doc is bigger than the control - scroll it with the buttons;\r'
              '"Open in window" shows it in a resizable single window\r'
              '(md_view occupies all its space); colors follow the UI theme' % md_doc_lines(),
              x=x0, y=y+243, w=w)
    return 350

SNIPPET_MD_VIEW = """import os
h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'md_view', 'w': 500, 'h': 400})

n = dlg_proc(h, DLG_CTL_ADD, 'md_view')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 10, 'y': 10, 'w': 480, 'h': 380,
    'border': False,
    'autosize': False,   # md_view auto-sizes to its document by default!
    })
h_md = dlg_proc(h, DLG_CTL_HANDLE, name='my')

md_proc(h_md, MD_SET_TEXT, '# Hello\\n**bold** *italic* `code`\\n* item 1\\n')

# or load a big .md file - it is scrolled inside the fixed-size control:
# (set the folder first, so images inside the document are found)
fn = os.path.join(os.path.dirname(__file__), 'testing_doc1', 'markdown+html.md')
md_proc(h_md, MD_SET_FOLDER, os.path.dirname(fn))
md_proc(h_md, MD_LOAD_FILE, fn)

# scrolling of the document inside the control:
#   y = md_proc(h_md, MD_GET_SCROLL_Y)
#   md_proc(h_md, MD_SET_SCROLL_Y, y+60)
# or the current editor: md_proc(h_md, MD_LOAD_EDITOR, ed.get_prop(PROP_HANDLE_SELF))
# a full-window resizable viewer: set 'align': ALIGN_CLIENT on the md_view
# and put the control buttons on a panel with 'align': ALIGN_BOTTOM
# (see the "Open in window" button in the plugin's all-in-one window)
# colors (optional, they override the UI theme):
# md_proc(h_md, MD_SET_COLOR_BACK, 0xD0D0C0)
# md_proc(h_md, MD_SET_COLOR_FONT, 0x008000)

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


#------------------------------------------------------------------------------
# progressbar_ex

PGX_STYLES = (
    (0, 'text only'),
    (1, 'horz bar'),
    (3, 'pie'),
    (4, 'needle'),
    (5, 'half-pie'),
)

def build_progressbar_ex(ctx):
    x0, y, w = ctx.x, ctx.y, ctx.w

    def on_random(id_dlg, id_ctl, data='', info=''):
        import random
        for i in range(len(PGX_STYLES)+1):
            dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='pgx_%d' % i,
                     prop={'val': random.randint(20, 100)})
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='pgx_txt',
                 prop={'val': random.randint(20, 100)})
        dlg_proc(ctx.h, DLG_CTL_PROP_SET, name='pgx_bar',
                 prop={'val': random.randint(20, 100)})
        ctx.status('progressbar_ex: random values set via prop "val"')

    for i, (style, label) in enumerate(PGX_STYLES):
        ctx.add('progressbar_ex', dict(
            name='pgx_%d' % i,
            x=x0+i*80, y=y, w=74, h=74,
            ex0=style, ex1=0, ex2=100, ex3=True,
            val=45+i*10))
        ctx.label(label, x=x0+i*80, y=y+78, w=74)

    ctx.add('progressbar_ex', dict(
        name='pgx_5', x=x0+5*80, y=y, w=34, h=74,
        ex0=2, ex1=0, ex2=100, ex3=True, val=70))
    ctx.label('vert', x=x0+5*80-4, y=y+78, w=40)

    ctx.add('progressbar_ex', dict(
        name='pgx_txt', x=x0+5*80+44, y=y, w=w-5*80-44, h=32,
        ex0=0, ex1=0, ex2=100, ex3=True, val=42))
    ctx.add('progressbar_ex', dict(
        name='pgx_bar', x=x0+5*80+44, y=y+40, w=w-5*80-44, h=32,
        ex0=1, ex1=0, ex2=100, ex3=True, val=66))
    ctx.add('button', dict(
        name='pgx_btn', x=x0+5*80+44, y=y+82, w=130, h=26,
        cap='Randomize', on_change=on_random))

    return 110

SNIPPET_PROGRESSBAR_EX = """h = dlg_proc(0, DLG_CREATE)
dlg_proc(h, DLG_PROP_SET, prop={'cap': 'progressbar_ex', 'w': 420, 'h': 150})

# ex0 - style: 0 text, 1 horz bar, 2 vert bar, 3 pie, 4 needle, 5 half-pie
# ex1/ex2 - min/max, ex3 - show text
n = dlg_proc(h, DLG_CTL_ADD, 'progressbar_ex')
dlg_proc(h, DLG_CTL_PROP_SET, index=n, prop={
    'name': 'my',
    'x': 20, 'y': 20, 'w': 360, 'h': 28,
    'ex0': 1, 'ex1': 0, 'ex2': 100, 'ex3': True,
    'val': 65,
    })

# update later:
dlg_proc(h, DLG_CTL_PROP_SET, name='my', prop={'val': 90})

dlg_proc(h, DLG_SCALE)
dlg_proc(h, DLG_SHOW_MODAL)
dlg_proc(h, DLG_FREE)
"""


BLOCKS = [
    dict(id='button_ex',
         desc='themed button: kinds, icons, overlay, color lines',
         match='button flat themed',
         build=build_button_ex,
         snippet=SNIPPET_BUTTON_EX),
    dict(id='listbox_ex',
         desc='themed listbox: columns, X-marks, drawn items',
         match='list box flat themed owner drawn',
         build=build_listbox_ex,
         snippet=SNIPPET_LISTBOX_EX),
    dict(id='statusbar',
         desc='themed cells: icon, colors, font, click',
         match='status bar cells',
         build=build_statusbar,
         snippet=SNIPPET_STATUSBAR),
    dict(id='toolbar',
         desc='themed buttons+icons; call TOOLBAR_THEME',
         match='tool bar buttons icons',
         build=build_toolbar,
         snippet=SNIPPET_TOOLBAR),
    dict(id='treeview',
         desc='themed tree: icons, folding; call TREE_THEME',
         match='tree view nodes fold',
         build=build_treeview,
         snippet=SNIPPET_TREEVIEW),
    dict(id='editor',
         desc='full editor, many events; Editor() API',
         match='synedit text edit lexers events gaps',
         build=build_editor,
         snippet=SNIPPET_EDITOR),
    dict(id='editor_edit',
         desc='one-line editor, drop-down history',
         match='input line one-line editor',
         build=build_editor_edit,
         snippet=SNIPPET_EDITOR_EDIT),
    dict(id='editor_combo',
         desc='one-line editor with drop-down arrow',
         match='input line one-line editor combo dropdown',
         build=build_editor_combo,
         snippet=SNIPPET_EDITOR_COMBO),
    dict(id='md_view',
         desc='renders Markdown; md_proc(); themed',
         match='markdown md render view',
         build=build_md_view,
         snippet=SNIPPET_MD_VIEW),
    dict(id='progressbar_ex',
         desc='themed gauge: bars, pie, needle (ex0)',
         match='gauge progress bar pie needle',
         build=build_progressbar_ex,
         snippet=SNIPPET_PROGRESSBAR_EX),
]
