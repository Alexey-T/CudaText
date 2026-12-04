"""Plugin 'Testing of dlg_proc' - test of the CudaText dialog API.

This module only wires menu commands (see install.inf) to the actual
implementations. All dialog examples live in these modules:

- dlg_all_in_one.py       - engine of the 'all in one' window: builds all
                            blocks in one scrollable window, live filter,
                            per-API standalone dialogs, form-events demo;
- dlg_aio_blocks_theme.py - blocks of THEME-AWARE controls (colors follow
                            the CudaText UI theme): button_ex, listbox_ex,
                            statusbar, toolbar, treeview, editor*,
                            md_view, progressbar_ex; also the resizable
                            single-window markdown viewer;
- dlg_aio_blocks_native.py- blocks of OS-COLORED controls (native LCL
                            widgets, look comes from the OS) + form-level
                            APIs (form_api, dlg_custom) + sidepanel /
                            docking / DLG_SCALE demos;
- repro_labels.py         - reproduction case of a labels-rendering bug
                            (kept as-is, not scaled on purpose);
- testcall.py             - helper module for testing string callbacks.

Menu layout (same order in install.inf and here): "all in one" first, a
separator, then the form-level commands, a separator, then one
"test type=..." command per control type, in alphabetical order.

All example dialogs are built with "design pixels" (96 DPI) and scaled
with dlg_proc(h, DLG_SCALE), so they respect OS High-DPI settings.
"""

from cudatext import *

from . import dlg_all_in_one
from . import dlg_aio_blocks_native
from .repro_labels import test_labels_render


class Command:
    """One method per menu item (see install.inf)."""

    #--------- 'all in one' + form-level commands ---------

    def run_all_in_one(self):
        """All 43 dialog APIs in one scrollable window."""
        dlg_all_in_one.show()

    def menu_separator(self):
        """No-op for the two separator items of install.inf (their captions
        end with "\\-", CudaText renders such items as menu lines and never
        invokes the method - but install.inf requires a non-empty method)."""
        pass

    def run_modal(self):
        """Demo of DLG_SHOW_MODAL (form-events dialog)."""
        dlg_all_in_one.show_form_events()

    def run_nonmodal(self):
        """Demo of DLG_SHOW_NONMODAL (the 'all in one' window)."""
        dlg_all_in_one.show()

    def test_form_events(self):
        dlg_all_in_one.show_form_events()

    def test_sidepanel(self):
        dlg_aio_blocks_native.show_sidepanel_demo()

    def test_docking(self):
        dlg_aio_blocks_native.show_docking_demo()

    def test_labels_render(self):
        test_labels_render()

    def test_dlg_custom(self):
        dlg_aio_blocks_native.run_dlg_custom()

    def test_form_api(self):
        dlg_all_in_one.show_standalone('form_api')

    #--------- one command per control type, alphabetical ------
    # (both themed and OS-colored types in one alphabetical list,
    #  like in install.inf; the categories are explained in the
    #  'all in one' window itself)

    def test_bevel(self):
        dlg_all_in_one.show_standalone('bevel')

    def test_button(self):
        dlg_all_in_one.show_standalone('button')

    def test_button_ex(self):
        dlg_all_in_one.show_standalone('button_ex')

    def test_check(self):
        dlg_all_in_one.show_standalone('check')

    def test_checkbutton(self):
        dlg_all_in_one.show_standalone('checkbutton')

    def test_checkgroup(self):
        dlg_all_in_one.show_standalone('checkgroup')

    def test_checklistbox(self):
        dlg_all_in_one.show_standalone('checklistbox')

    def test_checklistview(self):
        dlg_all_in_one.show_standalone('checklistview')

    def test_colorpanel(self):
        dlg_all_in_one.show_standalone('colorpanel')

    def test_combo(self):
        dlg_all_in_one.show_standalone('combo')

    def test_combo_ro(self):
        dlg_all_in_one.show_standalone('combo_ro')

    def test_edit(self):
        dlg_all_in_one.show_standalone('edit')

    def test_edit_pwd(self):
        dlg_all_in_one.show_standalone('edit_pwd')

    def test_editor(self):
        dlg_all_in_one.show_standalone('editor')

    def test_editor_combo(self):
        dlg_all_in_one.show_standalone('editor_combo')

    def test_editor_edit(self):
        dlg_all_in_one.show_standalone('editor_edit')

    def test_filter_listbox(self):
        dlg_all_in_one.show_standalone('filter_listbox')

    def test_filter_listview(self):
        dlg_all_in_one.show_standalone('filter_listview')

    def test_group(self):
        dlg_all_in_one.show_standalone('group')

    def test_image(self):
        dlg_all_in_one.show_standalone('image')

    def test_label(self):
        dlg_all_in_one.show_standalone('label')

    def test_linklabel(self):
        dlg_all_in_one.show_standalone('linklabel')

    def test_listbox(self):
        dlg_all_in_one.show_standalone('listbox')

    def test_listbox_ex(self):
        dlg_all_in_one.show_standalone('listbox_ex')

    def test_listview(self):
        dlg_all_in_one.show_standalone('listview')

    def test_md_view(self):
        dlg_all_in_one.show_standalone('md_view')

    def test_memo(self):
        dlg_all_in_one.show_standalone('memo')

    def test_pages(self):
        dlg_all_in_one.show_standalone('pages')

    def test_panel(self):
        dlg_all_in_one.show_standalone('panel')

    def test_progressbar(self):
        dlg_all_in_one.show_standalone('progressbar')

    def test_progressbar_ex(self):
        dlg_all_in_one.show_standalone('progressbar_ex')

    def test_radio(self):
        dlg_all_in_one.show_standalone('radio')

    def test_radiogroup(self):
        dlg_all_in_one.show_standalone('radiogroup')

    def test_scrollbox(self):
        dlg_all_in_one.show_standalone('scrollbox')

    def test_spinedit(self):
        dlg_all_in_one.show_standalone('spinedit')

    def test_splitter(self):
        dlg_all_in_one.show_standalone('splitter')

    def test_statusbar(self):
        dlg_all_in_one.show_standalone('statusbar')

    def test_tabs(self):
        dlg_all_in_one.show_standalone('tabs')

    def test_toolbar(self):
        dlg_all_in_one.show_standalone('toolbar')

    def test_trackbar(self):
        dlg_all_in_one.show_standalone('trackbar')

    def test_treeview(self):
        dlg_all_in_one.show_standalone('treeview')
