---
categories:
  - "CudaText"
  - "Applications written in Free Pascal"
  - "Applications created with Lazarus"
  - "Tools"
---

## Introduction

CudaText documentation subpages:

- [API](CudaText_API)
- [Comparisons with other text editors](CudaText_VS_other_editors)
- [Plugins](CudaText_plugins)
- [LSP Client](CudaText/LSP_Client)
- [Supported file formats](CudaText_files_formats)

External Links:

- [Project homepage](https://cudatext.github.io/)
- [Downloads](https://sourceforge.net/projects/cudatext/files/release/)
- [GitHub repository](https://github.com/Alexey-T/CudaText)
- [Other required Lazarus packages](https://github.com/Alexey-T)

**CudaText** is a cross-platform text editor, written in Object Pascal language using the Lazarus IDE, with a focus on performance and a broad featureset, which includes:

- [Syntax highlighting for 300+ languages](#List_of_lexers)
- [Multi-carets](#Multi-carets), [multi-selections](#Multi-selections)
- [Code folding](#Folding)
- [Code-tree](#Code-Tree) (list of functions/classes/etc., if lexer-supported)
- [Search/replace](#Dialog_Find/Replace) with [regular expressions](#Regular_expressions)
- [Command palette](#Command_Palette)
- [Configuration files in JSON](#Configuration)
- [Interface- and syntax-themes](#Color_themes)
- [Support for many encodings](#Encodings)
- Based on the [ATSynEdit](ATSynEdit) engine
- [Extensibility via Python add-ons](#Add-ons), e.g. LSP (Language Server Protocol) support
- Built-in HTML and CSS auto-completion
- HTML tag completion with Tab-key
- HTML tooltips on mouse-over
- Hex color code underlining
- Viewer for picture files (jpeg, png, gif, bmp, ico, webp)

## GUI elements

![Screenshot on Windows](/_files/Cudatext.png)

![CudaText GUI elements](/_files/Cudatext-ui-elements.png)

- **ed**: Main editor field.
- **gut**: Gutter, contains several columns for the active editor: bookmark icons, line numbers, folding icons, line-state marks.
- **tabs**: UI-tabs, to switch between different documents.
- **map**: Mini-map (left side), which is shown here together with micro-map (thin bar on the right side).
- **tree**: Code-tree, shows 'symbols' from the active document (functions, classes, structs etc) in the tree view.
- **filt**: Filtering input field for the code-tree. Leaves only those items which contain entered text.
- **tb**: Toolbar: buttons for some commands. Hidden by default. Configurable via plugin Config Toolbar.
- **sb**: Sidebar. Vertical bar with buttons to activate different parts of the **side panel**: [Code-Tree](#Code-Tree) (built-in), Project Manager (plugin), Snippet Panel (plugin) etc. Sidebar buttons on the bottom half activate parts of the **bottom (horizontal) panel**: [Console panel](#Console_panel), [Output panel](#Output/Validate_panels) etc. Plugins can add buttons to sidebar, for example the bottom black icon is the ExTerminal plugin.
- **cons**: [Console](#Console_panel). One of the bottom panels. You can activate others ([Output and Validate panels](#Output/Validate_panels)) via sidebar.
- **stat**: Statusbar. Has several cells to show some current states.
- **bre**: Breadcrumb bar, clickable filepath entries provided by an optional [plugin](https://github.com/CudaText-addons/cuda_breadcrumbs) available in the [Addons Manager](#Add-ons).

## Configuration files

The CudaText configuration system uses JSON files: call menu item "Options | Settings - default" and you'll see the default configuration file "default.json". Copy lines from this file to the file "user.json" displayed by selecting the menu item "Options | Settings - user" and edit the values there to customize your user configuration. The "user.json" is the actual configuration file, the default configuration is provided solely to use as a reference.

- **Default config**: File "settings\_default/default.json", can be opened via menu item "Options | Settings - default". CudaText doesn't use this file, it's only for user reference. CudaText only opens this file by the command, and this file is parsed by plugin "Options Editor Lite".
- **User config**: File "settings/user.json". Can be opened via menu item "Options | Settings - user".
- **Default lexer-specific configs**: Files "settings\_default/lexer NNN.json". It is layer which is read after user config, but before lexer specific config. CudaText provides several such files, with useful defaults.
- **User lexer-specific configs**: Files "settings/lexer NNN.json". It is layer which is read after user config, when user activates some lexer. E.g. if you open C file, config file "lexer C.json" is read. You should not write "ui\_" options to lexer-specific configuration files (they may produce weird effects when changing lexers), and some other global options. For (None) lexer, config file is named "lexer -.json". For lite lexers, configuration filenames are appended with a circumflex, e.g. "lexer XML ^.json".
- **Hotkeys config** (keyboard shortcuts): File "settings/keys.json". Special dialog allows to change all hotkeys in CudaText. You should not edit this file directly, without using the dialog. Dialog is called from "View | Command palette" by pressing F9. Dialog allows to set primary+secondary hotkeys for any command (except dynamically added commands which, for example, change current lexer).
- **Lexer-specific hotkeys configs**: Files "settings/keys lexer NNN.json". Each such config contains hotkeys for one lexer only.
- **History file**: File "settings/history.json". Mentioned here because sometimes users need to delete their history file (dialog positions, recent files list etc, recent search strings etc).
- **Plugin configs**: Files "settings/cuda\_\*". Plugins store their settings in there, and files can be in any format (most commonly JSON or INI). Good quality plugins provide menu items in "Options | Settings - plugins" to open their config file, or to show configuration dialog.

Note: You can copy JSON-comments from the default-config into your user-config. In the user-config, surround useful lines inside the curly braces, because this is JSON formatting. Trailing commas on the final key:value pair before a closing brace are allowed here.

### File-types configuration

The key:value pairs in the `"detect"` object in the "user.json" specify mappings from filename to lexer name.

```json
{
  ...
  "detect": {
    "*.mht": "HTML",
    "myconfig.conf": "Nginx",
    ".profile": "Bash script"
  },
  ...
}
```


- Each key name represents a single mask or several ';'-separated masks. Masks can be "foo", "\*foo", "foo\*", "\*.foo", "\*.foo.bar" etc.
- Each key value must map to a lexer name. A value of "-" prevents all automatic lexer activation.

Another method to specify these mappings is the "Lexer properties" dialog where you can add extension or name+extension assignments to a specific lexer, however it has limitations; notably, since it saves the custom mappings to the lexer file itself (located in "data/lexlib/lexername.lcf"), those settings will be erased upon re-installation of the lexer or (if it is among the preinstalled lexers) updating to a new version of CudaText.

### Language detection by first line regex

The key:value pairs in the `"detect_line"` object in the "user.json" create rule definitions that trigger lexer activation based on the contents of the first line of a file. For example:

```json
{
  ...
  "detect_line": {
    "<html.*": "HTML",
    "<!DOCTYPE.*": "HTML"
  },
  ...
}
```

- Key name: A case-sensitive (you can use the `(?i)` modifier to disable case-sensitivity) regular expression evaluated using the first line of the file. Note that this is a regular expression using syntax similar to "Perl Compatible Regular Expressions", so for example the "#" character must be escaped with a backslash, and instead of a simple "*" filemask, you must use ".\*". Also note that the current implementation cannot handle forward slashes "/" well, so escape them or use a "." wildcard instead.
- Key value: Lexer name. As noted earlier, a value of "-" means "don't activate a lexer".

CudaText has several predefined key:value pairs, here are their initing-code from app's Pascal sources:

```pascal
  AppConfig_DetectLine.Add('<\?xml .+', 'XML');
  AppConfig_DetectLine.Add('\#!\/bin\/(ba)?sh', 'Bash script');
  AppConfig_DetectLine.Add('\#!\/usr\/bin\/env (ba)?sh', 'Bash script');
  AppConfig_DetectLine.Add('\#!\/usr\/bin\/env python\d*', 'Python');
  AppConfig_DetectLine.Add('\#!.*\b(node|js|bun|osascript\s+-l\s+JavaScript)', 'JavaScript');
```

### Plugins menu custom groupings

The `"plugin_groups"` object in "user.json" allows configuring custom groupings in the Plugins menu, e.g. putting all "HTML ..." and "CSS ..." menu items into a "Web" submenu. For example:

```json
{
  ...
  "plugin_groups": {
    "CSS .+": "Web",
    "HTML .+": "Web",
    "JS .+": "Web",
    "Config.+": "Config",
    "Option.+": "Config"
  },
  ...
}
```

- Key name: A regular expression for the top level of the menu name, e.g. if the menu name in a plugin's "install.inf" is "CSS Utils\\Misc\\Action", the top level is "CSS Utils".
- Key value: The group name; the "\\" character provides the ability make nested sub-menus.

### Location of 'settings', 'py', 'data' folders

CudaText distributions are portable, if the executable file is located near the "data" sub-folder. So the distribution for Windows is portable (executable "cudatext.exe" is located near "data"), and distributions from .xz archives are portable too.

Not portable CudaText:

- Linux: .deb package, which installs binary file to "/usr/bin/cudatext" and several data folders to "/usr/share/cudatext".
- macOS: package, which installs to the "Applications" system folder.
- Haiku.

For not portable usage, folders "settings" / "py" / "data" are created here:

- Linux, \*BSD, Solaris: "~/.config/cudatext", or "${XDG\_CONFIG\_HOME}/cudatext" if that environment variable is set
- macOS: "~/Library/Application Support/CudaText"
- Haiku: "/boot/home/config/settings/cudatext"

## Command line flags/arguments

Usage:

```
cudatext [ flag ... ] filename ...
```

Supported flags:

- `-h` / `--help`: Show command-line help and exit.
- `-v` / `--version`: Show application version and exit.
- `-z`: Open files from command-line in internal viewer, using given viewer mode:
  - `-z=text`: Text mode with variable line length, single-byte encodings
  - `-z=binary`: Text mode with fixed line length, single-byte encodings
  - `-z=hex`: Hexadecimal mode, single-byte encodings
  - `-z=unicode`: Text mode with variable line length, UTF-16 LE/BE encodings
  - `-z=uhex`: Hexadecimal mode, UTF-16 LE/BE encodings
- `-r`: Open files from command-line in read-only mode.
- `-n`: Ignore option "ui\_one\_instance", and open new app window.
- `-nsl`: Don't load last session on start.
- `-nss`: Don't save last session on exit.
- `-nh`: Don't load saved file history (caret, selection, scroll position, etc.).
- `-nn`: Don't suggest to create new file if command-line filename is not found.
- `-e=value`: Open all files from command-line in given encoding.
- `-el`: Show possible encoding names and exit.
- `-s=folder`: Specify full path of the "settings" folder, which contains all configuration files.
- `-i`: (Unix-like only.) Read the contents of stdin to a new document. It can be used in a Linux shell like: "ls -l | cudatext -i".
- `-verbose`: (Unix-like only.) Copy Python messages from Console panel to stdout.
- `-id=name`: (Unix-like only.) Set a "group" for single-instance mode, so that an instance of "group1" will not interfere with instances of "group2". The default id is "cudatext.0"..
- `-w=left,top,width,height`: Set the position/size of the main window. Up to 4 numbers, comma-separated, can be specified, and any number can be skipped to keep its previous value.
- `-c=cuda_module,method_name`: Run the specified command plugin on startup. The command plugin is only applied to the currently active editor tab, so make sure you don't pass multiple filenames in the command line, and that the current session doesn't have multiple files. It is often used along with the "-n" and/or "-nsl" flags. Need to learn the name of a "cuda\_module"? It is the name of subfolder under the "py" folder. Likewise, to discover the "method\_name" look for the value of the "method=" key in the "py/cuda\_module/install.inf" file.
- `-p=cuda_module#param1#param2...`: Run the specified plugin, and pass to its "on\_cli" event the specified param strings. The number of params must be expected by the plugin, e.g. the Differ plugin supports "on\_cli" and expects two filenames. If params contain spaces, you must double-quote that entire command-line flag beginning with `-p=`.

Notes:

- Filenames can be passed with suffix (at the end of each filename) specifying the line/column numbers for the initial placement of the caret: "@line" or "@line@column".
- Folders can be specified too, they will be opened as a "project" in the Project Manager.
- Project files "\*.cuda-proj" can be loaded from the command line.
- Non-existing filename can be specified, CudaText will ask if you wish to create the file.
- File masks with the "\*" wildcard are supported, e.g. "cudatext test/t\*.htm\*" will work.
- Zip filenames can be specified, if they are zipped CudaText add-ons (zip file must contain "install.inf" in proper format).

On macOS, you cannot run "cudatext" from the Terminal out of the box, but you can create an alias "cudatext" like this:

```
alias cudatext=open\ /Applications/CudaText.app\ --args
```

## Mouse shortcuts

Note: For macOS, use the Cmd key instead of the Ctrl key in all of the mouse shortcuts listed below.

### Multi-carets

Multi-carets are several carets at once. All carets work together for many editing commands: caret moving, text typing, deleting, selection with keyboard.

![Multi-carets in action](/_files/Atsynedit-carets.gif)

- Ctrl+Left\_click - Add/remove caret.
- Ctrl+Middle\_click - Add/remove caret.
- Ctrl+Left\_click and drag - Add caret with selection.
- Ctrl+Shift+Left\_click - Add column of vertically-aligned carets, from the previous caret position to the clicked line.

Dragging:

- Alt+drag - Make [column selection](#Behaviour_of_column_selection).
- Drag on Gutter line numbers - Select text by entire lines.
- Double left click and immediately drag - Select text by words.

Clicks:

- Double left click - Select clicked word; this behavior can be customized as described in **[§ How to select extra symbols by double-click](#How_to_select_extra_symbols_by_double-click)** using the "nonword\_chars" option.
- Triple left click - Select entire line (block is limited by newline characters).
- Middle click - Configurable by option "mouse\_middle\_click", choices are:
  - 0: Nothing.
  - 1: Start "browser scrolling" mode: circle mark appears and mouse moving around this mark auto-scrolls text in 4 directions; speed of scrolling depends on distance of cursor from circle mark (any click to turn off).
  - 2: Paste from clipboard. This mimics Linux apps behaviour.
  - 3: Call "Go to definition" command.
- Click on Backward/Forward mouse buttons - These clicks do nothing by default, but they produce keyboard actions BrowserBack/BrowserForward (extended keys on Windows keyboards), and so they can be assigned in the hotkeys setup dialog (F9 in the Command Palette). For example, Ctrl+Back produces Ctrl+BrowserBack keyboard action.

Miscellaneous:

- Shift+Alt+Left_click - Make vertical (column) selection, from the first caret to the clicked position.
- Shift+Scroll\_mouse\_wheel - Scroll text horizontally.
- Ctrl+Scroll\_mouse\_wheel (with option `"mouse_wheel_zoom": true`) - Zoom text in/out.
- Ctrl+Scroll\_mouse\_wheel (in the picture viewer) - Zoom picture in/out.
- Shift+Left\_click on gutter line number - Select lines, from first caret position to the index of clicked line.

Drag-drop of selected text block:

- Dragging inside single document: if Ctrl is pressed during the drop (you should press Ctrl after dragging is started), block will be copied (not moved) to the pointed position.
- Dragging to a different document (see **[Groups of tabs](#Groups_of_tabs)**): if Ctrl is pressed during the drop, block will be moved (otherwise it will be copied).

The command "Go to definition" can be called by different mouse shortcuts: by Ctrl+Alt+Left\_click (default), Alt+Left\_click, etc.; this depends on the `"mouse_goto_definition"` option.

## Multi-selections

![Multi-selection feature](/_files/Atsynedit-sel.gif)

If you place a caret with Ctrl+Left\_click, the caret has no selection, whereas if you add a caret with Ctrl+Drag, the caret will have a selection. You can add selections to carets later, by Shift+arrows/Home/End, etc.

Multi-selections are handled specially on copy/paste. If you copy selections, then move carets, then paste, paste will insert clipboard lines into carets: line-1 at caret-1, line-2 at caret-2 etc (only if carets count equals to lines count in clipboard, otherwise result is different).

### Commands with selections

Clipboard commands work with multi-carets and multi-selections the special way. Also "Delete char" commands (Del/Backspace keys) works the special way.

| Command | Behaviour with no selections | Behaviour with at least one selection |
| --- | --- | --- |
| Copy to clipboard | Copies entire lines, containing carets. Ignores multiple carets on a same line. | Copies only selections text. Ignores carets without selections. |
| Cut to clipboard | Similarly to "Copy" without selections. | Similarly to "Copy" with selections. |
| Paste from clipboard | First, selections are cleared (deleted). Then, command pastes text into each caret position. Special case is when clipboard lines count equals to carets count - in this case, first line is inserted at first caret, second line is inserted at 2nd caret, etc. | See lefter table cell. |
| Delete char left (Backspace) / Delete char right | Deletes one char at each caret position. | Deletes only selections text. Ignores carets without selections. |

## Lexers

Syntax highlighters in CudaText are called *lexers*, and are compatible with the SynWrite editor (which is frozen). The lexer engine itself is borrowed from EControl Syntax Editor SDK, with heavy modifications by CudaText author Alexey Torgashin. The primary modification is the addition of support for folding code blocks in Python and other languages with indentation-based folding, while others include the porting from Delphi to Free Pascal along with various optimizations. EControl's original lexer engine is closed source, but CudaText's version is open source, with the permission from EControl's main author.

- The **Lexer properties** dialog provides access to the configurable properties of the current lexer (selected via the status bar). Those properties are: lexer name, file types, commenting style, token colors, font styles (bold/italic/underline) and token borders.
- The **Lexer library** dialog shows a list of the installed lexers, which reside in the folder "data/lexlib". This dialog has the following hotkeys:
  - Enter: same as "Configure" button
  - Del: same as "Delete" button
  - Esc: closes the dialog

![CudaText lexer library](/_files/Cudatext-lexer-library.png)

### Lexers on SourceForge

CudaText installs with a limited set of lexers. All other lexers are available as [individual downloads hosted on cudatext.sf.net](https://sourceforge.net/projects/cudatext/files/addons/lexers/) or collectively as part of the [complete add-ons package](https://sourceforge.net/projects/cudatext/files/addons_all/), too.

To install "lexer.nnnn.zip" (or any add-on ZIP file) in CudaText: open this ZIP file via "File / Open file...", CudaText will suggest to install it.

![Add-on ZIP file install dialog](/_files/Cudatext-zip-install-prompt.png)

### List of lexers

The following lexers (counting only important ones) exist for CudaText. They are available through the Addons Manager's "Install" command.

All these lexers, and preinstalled lexers, are published in the repository: https://github.com/CudaText-addons/CudaText-lexers . This link may be needed for people wanting to make 'Pull Requests' in Git.

- [1C:Enterprise script](https://1c-dn.com/1c_enterprise/1c_programming_language/)
- [ABAP](https://learning.sap-press.com/abap)
- [Abaqus Keywords](https://www.3ds.com/products-services/simulia/products/abaqus/)
- [abc notation](https://abcnotation.com/)
- [ActionScript](https://help.adobe.com/en_US/as3/learn/index.html)
- [ACUCOBOL](https://www.microfocus.com/en-us/products/acucobol-gt/overview)
- [Ada](http://www.ada-auth.org/standards/rm12_w_tc1/html/RM-TTL.html)
- [Adept](https://www.met.reading.ac.uk/clouds/adept)
- [Amazon Ion](https://amazon-ion.github.io/ion-docs/)
- [AMPL](https://ampl.com/)
- [AngelScript](https://www.angelcode.com/angelscript/)
- [ANTLR](https://www.antlr.org/)
- [ANSYS APDL](https://www.ansys.com/blog/what-is-apdl)
- [AppleScript](https://developer.apple.com/library/archive/documentation/AppleScript/Conceptual/AppleScriptLangGuide/introduction/ASLR_intro.html)
- [Arduino](https://www.arduino.cc/reference/en/)
- [AsciiDoc](https://asciidoc.org/)
- Assembly (ASM)
  - [ARM Assembly (armasm)](https://developer.arm.com/documentation/102438/0100/Learning-about-assembly-language)
    - [STM32 ARM Assembly](https://blog.st.com/stdevcon18-stm32-embedded-systems-assembly/)
  - [AVR Assembly (AVRASM2)](https://ww1.microchip.com/downloads/en/DeviceDoc/40001917A.pdf)
  - [Dalvik bytecode (Smali)](https://source.android.com/docs/core/runtime/dalvik-bytecode)
  - [Flat Assembly (fasm)](https://flatassembler.net/)
  - [Game Boy/GB Color Assembly (RGBDS)](https://rgbds.gbdev.io/)
  - [GNU Assembly (as/gas)](https://sourceware.org/binutils/docs-2.41/as.html)
  - [JWasm Assembly](https://www.japheth.de/JWasm/Manual.html)
  - [Microsoft Macro Assembler x86/x64 (MASM)](https://learn.microsoft.com/en-us/cpp/assembler/masm/microsoft-macro-assembler-reference?view=msvc-170)
  - [MIPS Assembly](https://web.cse.ohio-state.edu/~crawfis.3/cse675-02/Slides/MIPS%20Instruction%20Set.pdf)
  - [Motorola 68000 Assembly](http://68k.hax.com/)
  - [Netwide Assembly x86 (NASM)](https://www.nasm.us/)
  - PowerPC Assembly
  - RISC-V Assembly
  - [SHARC DSP Assembly](https://www.analog.com/media/en/dsp-documentation/processor-manuals/236999443isr_21xxx.pdf)
  - SPARC Assembly
  - [Z80 Assembly (SjASM)](https://xl2s.tk/sjasmmanual.html)
- [Astro](https://astro.build/)
- Asymptote
- [AutoHotkey](https://www.autohotkey.com/docs/v2/Language.htm)
- AutoIt
- Automake
- [Automation Basic (B&R Automation Studio)](https://www.br-automation.com/en-us/products/software/additional-information/programming/#c56724)
- [AviSynth](http://avisynth.nl/index.php/The_full_AviSynth_grammar)
- AWK
- Ballerina
- Bash shell
- Batch file
- [Bazel configuration (bazelrc)](https://bazel.build/run/bazelrc)
- BibTeX
- [Bicep (Azure Resource Manager)](https://learn.microsoft.com/en-us/azure/azure-resource-manager/bicep/file)
- [Blueprint (GTK 4 UI compiler)](https://gnome.pages.gitlab.gnome.org/blueprint-compiler/)
- [Bohemia Real Virtuality (SQF)](https://community.bistudio.com/wiki/SQF_Syntax)
- Boo
- Brainfuck
- C
- C++
- C#
- [C3](https://c3-lang.org/)
- [Caffe (prototxt)](https://caffe.berkeleyvision.org/)
- Cangjie
- Carbon
- Clarion
- Clavier
- Clipper
- Clojure
- CMake
- COBOL
- [CodeVisionAVR](https://www.codevision.be/)
- CoffeeScript
- ColdFusion markup
- Conditional Random Fields (CRF)
- Crystal
- CSS
- [CUDA C++](https://docs.nvidia.com/cuda/cuda-programming-guide/02-basics/intro-to-cuda-cpp.html)
- [CUE](https://cuelang.org/)
- Cue sheet
- [Colecovision BASIC {CVBasic)](https://nanochess.org/cvbasic.html)
- [D](https://dlang.org/)
- [Dafny](https://dafny.org/)
- [Dart](https://dart.dev/)
- [Delphi resources](https://www.delphibasics.info/home/delphibasicssnippets/usingresourcefileswithdelphi)
- [Dhall](https://dhall-lang.org/)
- [Dictu](https://dictu-lang.com/)
- Diff / Patch files
- [Dockerfile](https://docs.docker.com/build/concepts/dockerfile/)
- DOORS Extension Language (DXL)
- Eiffel
- [Elixir](https://elixir-lang.org/)
- [Elm](https://elm-lang.org/)
- [.env files](https://www.dotenv.org/docs)
- [Erlang](https://www.erlang.org/)
- [Embedded Lua templates](https://github.com/leafo/etlua)
- Euphoria
- F#
- Factor
- Falcon
- Fish
- FIX Message (Financial Information eXchange)
- foobar2000 title formatting (it's for Mp3tag too)
- Forth
- Fortran
- FoxPro
- FreeBASIC
- Futhark
- G-code (this is "lite" lexer)
- GAMS
- GDScript
- [Gel Schema Definition Language (EdgeQL)](https://docs.geldata.com/learn/schema)
- Gemini (web pages)
- Gherkin (Cucumber; Behat)
- GHS.com MULTI IDE (3 lexers)
- Gleam
- GLSL
- GNU linker
- Gnuplot
- Go
- Gold Parser
- Grails Server Pages (GSP)
- Graphviz DOT
- GraphQL
- Great Cow Basic
- Groovy (Gradle)
- Grub4Dos
- Haml
- Harbour
- Hare
- Haskell
- Haxe
- HCL (HashiCorp Configuration Language)
- Heta
- [HiveQL (Apache Hive)](https://cwiki.apache.org/confluence/display/Hive/LanguageManual)
- HJSON
- HLSL
- HTML
  - HTML Diafan
  - HTML Django DTL
  - HTML Embedded JS
  - HTML Handlebars
  - HTML Laravel Blade
  - HTML Liquid
  - HTML Mustache
  - HTML Ruby-ERB
  - HTML Smarty
- [httpd.conf (Apache HTTP Server)](https://httpd.apache.org/docs/2.4/configuring.html)
- Huawei VRP
- IDL files
- IDL language
- Informix 4GL
- Ini files
- Inno Setup
- Intel HEX
- Intel ISPC (Implicit SPMD Program Compiler)
- Janet
- Jasmine JVM Assembler
- Java
- Java Velocity
- JavaScript
  - JavaScript Babel/React JSX
- JCL
- Jinja2
- JQ
- JSON
  - [Bitsquid Simplified JSON (SJSON)](https://bitsquid.blogspot.com/2009/10/simplified-json-notation.html)
- Jsonnet
- Julia
- Just
- [KDL](https://kdl.dev/)
- Kivy
- KiXtart
- Koka
- Kontakt Script Processor (KSP)
- Kotlin
- languageONE
- LaTeX
- Lean
- LESS
- Lisp
  - Common Lisp
- LiveCode script
- Log files
- Logstash DSL
- Lola-2
- LS-DYNA
- Lua
- M4
- Macro Scheduler script
- Makefile
- Markdown
- MATLAB
- Maya
- MDX (Markdown with JSX)
- MediaWiki
- Meson
- Metafont
- MIB files
- MikroTik Script
- MiniZinc
- Modelica
- Modula-2
- Modula-3
- Mojo
- Monkey
- MoonBit
- MS Visual Studio Solution
- MusicBrainz Picard Tagger Script
- MySQL
- Nelua
- Nemerle
- Nginx
- Nim
- Nix
- nnCron
- NSIS
- NSL Assembler
- Oberon (and Component Pascal)
- Objeck
- Objective-C
- OCaml
- Odin
- OpenCL
- OpenEdge
- OpenSCAD
- Org-mode
- P4 (Programming Protocol-independent Packet Processors)
- Papyrus (for Skyrim game)
- Parser3
- Pascal
- Pawn
- PECmd script
- Perforce Jam
- Perl
- PHP
- PICL
- [Pig Latin (Apache Pig)](https://pig.apache.org/docs/r0.17.0/start.html#pl-statements)
- Pike
- Pixilang
- PKGBUILD
- Pkl
- PL/SQL
- PlantUML
- Pony
- PostScript
- Power Query M
- PowerShell
- Prolog
- Properties
- Protocol Buffers
- Pug (previosly named "Jade")
- Puppet
- PureBasic
- PureScript
- PyMOL
- Pyret
- Python
  - [Cython](https://cython.org/)
- QML (Qt Modeling Language)
- R
- R Markdown
- Racket
- Rainmeter
- Ragel
- Raku
- Razor
- ReasonML
- Red
- ReScript
- reStructuredText
- Rexx
- Rhai
- Ring
- Roc
- Rocq Prover
- RON
- RPG/IV
- RTF (Rich Text)
- Ruby
- Rust
- Sass
- Scala
- Scheme
- Scilab
- SCSS
- SFZ Format
- Singularity
- Slim
- Smalltalk
- Snowflake SQL
- Solidity (Ethereum)
- Specman
- SPICE (PSpice, HSPICE)
- SPIR
- SQL (normal and "lite" lexers available)
- Squirrel
- SRT Subtitles
- Standard ML
- STAR (Self-defining Text Archive and Retrieval) (this is "lite" lexer)
- Stata
- Strace
- Structured Text (IEC 61131-3)
- Stylus
- Svelte
- Swift
- SystemTap
- T-SQL
- TAGML
- TakeCommand
- Tcl/Tk
- Textile
- ToDo (for plugin "Plain Tasks")
- Todo.txt (format from todotxt.org)
- TOML
- Tree
- Twig
- TypeScript
- Typst
- Umka
- V
- Vala
- VBScript
- Verilog HDL
- VHDL
- Vimscript
- Virgil
- Visual Basic
- Visual dBase
- VRML
- Vue
- WGSL
- WikidPad (normal and "lite" lexers available)
- WinBuilder script
- Windows Resource Script
- Wolfram
- Wren
- WSH script
- XML
- XSLT
- Yacc (Bison)
- YAML
- ZenScript (MineTweaker)
- Zephir
- Zig
- Ziggy

### Lexers modification and creation

![Screenshot of SynWrite's "Lexer properties" dialog](/_files/Cudatext-lexer-editor-dlg.png)

You can modify/create lexers. But not in CudaText. Install [SynWrite](https://cudatext.github.io/synwrite/) (Windows program, which can be run under Wine on Linux). There, you have lexer editor dialog.

- First, install your lexer to SynWrite. From the lexer's .zip package, copy files lexername.lcf and lexername.cuda-lexmap into SynWrite's "data\lexlib" folder.
- In SynWrite, call "Lexer properties" dialog and edit all you need.
- In SynWrite, install "ExLexer" addon. Then call "ExLexer" from the "Plugins" menu, choose needed lexer to export. You will have exported .zip file.
- In CudaText open this .zip file, confirm installation of lexer.

### Lexers editing - styles only

For full-featured lexer editing, you must use SynWrite as described in the topic above. CudaText itself allows to edit only lexer styles, ie colors/ borders/ font-style (bold/italic/strikeout) of lexer styles. How to do that:

- Activate some lexer for the current document.
- Call CudaText menu "Options / Lexers / Lexer properties", dialog "Lexer properties" will open.
- In the "Lexer properties" dialog, activate "Styles" tab, it has UI to customize styles in the active lexer. This UI is enabled only when lexer themes are Off, ie option `"ui_lexer_themes":false`.

By default that option is On so UI is disabled. If you enable the UI, you can customize all lexer styles. Configuration will be saved to the files "settings/\*.cuda-lexops". These files are auto-loaded by CudaText on start.

### How to setup styles of hidden sublexer

Some lexers are distributed in packages together with sub-lexer, and sub-lexer is hidden. Example: "HTML Django" with sub-lexer "HTML Django internal" (the second one isn't visible in the Lexers menu, so it's called hidden). Users, which have option `"ui_lexer_themes":false`, want to configure styles of all lexers. How to access hidden ones?

- Open "Lexer library" dialog (menu: Options / Lexer / Lexer library).
- In dialog, focus needed lexer, press "Configure" button
- Dialog "Lexer properties" will open for selected lexer
- In dialog's "Styles" tab, configure all you need

You can change visibility of lexer in SynWrite lexer editor (the checkbox will write line "Internal = True" at the end of .lcf file).

### How to create distributive of new lexer

In SynWrite, you've created .lcf file in folder SynWrite/Data/LexLib. If you configured "Commenting" options, also file .cuda-lexmap is created. Now you need to create .zip installation of lexer, for both editors: SynWrite, CudaText.

- In lexer file, replace system colors to usual colors: replace "clWindowText" to "clBlack" (clWindowText may be light on CudaText on Linux); replace "clInfoText" and "clInfoBk" too.
- In SynWrite, in Addons Manager, install plugin "ExLexer".
- In SynWrite, run menu item "Plugins / ExLexer", to create .zip for your lexer.
- In CudaText, open this new zip file, this installs lexer to CudaText.
- In CudaText, activate your lexer, dialog should show: "Lexer style mapping". Fill items in this dialog.
- In CudaText, test this "lexer style map" in action: open file with your lexer active, and activate "default" UI theme, then activate "sub" UI theme. Main themes must show nice colors in your syntax file. Call dialog "Options / Lexers / Lexer style mapping" to fix colors.
- In prev step, you configured .cuda-lexmap file, in folder CudaText/data/lexlib. Copy this file to zip installation of your lexer.
- Zip must contain: install.inf, .lcf file(s), .cuda-lexmap file per each lexer.

You can place file(s) "lexer LexerName.json" into zip archive, per each lexer in zip archive. These JSON files will be installed to the folder "settings\_default" of CudaText. Ie, these are lexer-specific configs for lexers. Some lexers do this already: Lua, Pascal, PHP, Ruby, TypeScript.

### Lite lexers

Lite lexers are lexers is special format (internally it's JSON file), with very limited features. They don't support code-tree, folding, don't support multi-line comments, don't have rich highlighting (e.g. background highlight of string `"12+$var"` with additional highlight for `12` and `$var` inside). And they don't keep tokens information in memory (positions of found tokens in text). Lite lexers process only lines visible on screen, not all document lines. So, they work fast for any file size.

Limitation: on lines longer than 4K chars, only first 4K chars have the syntax highlighting.

Lite lexers have the " ^" suffix in name. You can activate lite lexers from the usual lexers menu. Several lite lexers are preinstalled:

- Ini files ^
- JSON ^
- Log files ^
- SQL ^
- XML ^

Lite lexers are automatically activated for big files, when file size is bigger than option `"ui_max_size_lexer"`. For example, for small sized JSON files normal "JSON" lexer is activated, but for huge JSON files - lite lexer "JSON ^" is automatically activated. Lite lexers are activated for small files, if normal lexer for file-extension is not found. For example, "SQL ^" is used for small SQL files, because "normal" SQL lexer is not preinstalled.

How to change styles in lite lexers? For example, "Log files ^" uses styles "Id"/"Id2", and you want to change that? It's easy:

- open the file: [CudaText]/data/lexliblite/Log files.cuda-litelexer
- find and edit styles names
- all possible styles are listed in the CudaText dialog "Options / Themes / Settings - theme - syntax..."

Here is short description of file fields, on the example file "data/lexliblite/Ini files.cuda-litelexer":

```json
{
  "about": "INI lexer by Alexey Torgashin",
  "files": "*.ini;*.dsk;*.dti;*.dof;*.inf;*.lng;*.srv;*.reg;*.sas;*.cfg;*.desktop",
  "cmt_line": ";",
  "case_sens": true,
  "consider_spaces": true,
  "rules": {
    "cmt": {
      "regex": "^\\s*[;\\#].*",
      "style": "Comment"
    },
    ...
    "val": {
      "regex": "\\w+",
      "style": "Id"
    }
  }
}
```

- `"about"`: Info about file's author.
- `"files"`: One or several file masks, separated by ";".
- `"cmd_line"`: Single-line comment chars. Used by "Comments" plugin when you call commands of this plugin.
- `"case_sens"`: Boolean flag for case-sensitivity for RegEx-rules listed below in that file.
- `"consider_spaces"`: Boolean flag which enables to parse spaces/tabs between words by RegEx-rules. Otherwise, parser will skip spaces/tabs silently.
- `"rules"`: Dictionary with parser rules, which must have one or more dictionaries with any names but fixed contents:
  - `"regex"`: RegEx (ie regular expression) of the rule.
  - `"style"`: Style name, to color that rule results. Possible values are listed in the CudaText dialog "Options / Themes / Settings - theme - syntax..."

### Differences in lexer support in CudaText/SynWrite

- SynWrite supports "lexer grammar", while CudaText does not support "grammar" anymore.
- SynWrite lexers need constructs like \x0D\x0A or \z (to catch any line-break: LF, CRLF, CR), while CudaText lexers are OK with simple \n (because internal buffer always has LF separator).
- Some lexers need to find equal identifiers at begin/end of blocks: HTML, Bash, others. Bash lexer needs extended feature: to see NAME and 'NAME' and "NAME" as equal identifiers (word and quoted word). Only CudaText has this extended feature, not SynWrite.
- For CudaText you must avoid "system colors" in lexer styles (e.g. "window background", "window text", "hint background"), because OS'es have different system colors.
- SynWrite lexer settings are not used in CudaText:
  - Option "Restart analysis from the line start" has no effect, it is forced to On in CudaText
  - Default style
  - Selection mark style
  - Search mark style
  - Current line style
  - Collapse mark style
  - Character set
  - Multiline border
  - Options in groups "Syntax tree decoration", "Pen"

### How to make editor re-scan entire document on editing

The question makes sense, because when user types the block ending (e.g. "}" in C syntax), editor re-scans the document from the last changed line, and cannot detect that new block is just appeared.

Find the lexer file, .lcf file in the folder "data/lexlib". This file has the ending with "end", before "end" you see several lexer settings. You can add there line `FullRefreshSize = 5000`.

Insert it near the end of file, like here:

```
   FullRefreshSize = 5000
   Charset = DEFAULT_CHARSET
end
```

This tells lexer to re-scan entire document, on editing in any document place, when document size is less than 5000 chars.

### How to support Spell Checker in lexer

Plugin "Spell Checker" checks text, which is inside "strings" and "comments". So you must configure lexer and set there, which lexer elements (tokens) are "strings" and "comments". It is options in the "Lexer properties" dialog of SynWrite, in the "Commenting" tab of dialog. You can change these options without SynWrite too - they are in the "data/lexlib/LexerName.cuda-lexmap" file, both options are comma-separated names of lexer styles.

For example, let's see XML lexer. Spell Checker must handle these styles:

- style applied to XML/HTML comments
- style applied to quoted strings in XML tags
- style applied to usual text out of angle brackets

If you see lexer config in SynWrite, you will find that we need styles "Comment", "Text" and "Tag val". So we specify in the file "data/lexlib/XML.cuda-lexmap":

```ini
[comments]
styles_cmt=Comment
styles_str=Text,Tag val
```

## Fenced code-blocks

![Fenced code blocks](/_files/Cudatext-fenced-blocks.png)

This is the feature of Markdown syntax: fenced code blocks. Blocks begin with:

- start of line
- optional spaces
- 3 or more backtick-chars (also tilde-chars are allowed)
- optional spaces
- lexer alias like "cpp" or "cs"
- optional spaces
- end of line.

Blocks end with:

- start of line
- optional spaces
- 3 or more backtick-chars (also tilde-chars are allowed)
- optional spaces
- end of line.

The beginning and ending sequences are tokenized as single token.

CudaText has the file which lists the supported lexer aliases: data/lexlib/aliases.ini. The file was compiled from [this document](https://github.com/highlightjs/highlight.js/blob/main/SUPPORTED_LANGUAGES.md).
Lexer alias will be resolved to the actual lexer name, only if that lexer is installed, otherwise you won't see an error, but block will not be syntax-highlighted.

**Limitations:**

- Markdown standard tells that the beginning backticks must match the ending backticks, it must be the same amount of backticks. (And the same is valid for tildes.) This is currently not supported in CudaText.
- Python Markdown description tells that the lexer alias may be replaced with the curly-brackets construct like "{ .lang }" or "{ .lang .foo .bar }" or even "{ #someid .lang .foo .bar }". This is currently not supported in CudaText.
- The similar feature of the reStructuredText, as [documented here](https://pandemic-overview.readthedocs.io/en/latest/myGuides/reStructuredText-Source-Code.html), is not supported.

**Note about SQL blocks.**

CudaText has lexer preinstalled, it's lite lexer "SQL ^", and it cannot be used here, because lite lexer cannot be called from normal lexer. But you can install (from "Plugins / Addons Manager") normal lexers: SQL; T-SQL (T-SQL has it's own alias "tsql"). Just install one of them, and it will be used for SQL blocks.

**Note about Typst lexer.**

This lexer also supports fenced code blocks but it has its own independent rules of sub-lexers. It means Typst lexer does not rely on CudaText special code to search for sub-lexers. It has own rules. For example, for sub-lexer 'Bash script', Typst has such RegEx to search for block beginning:

```
`{3,}(shell-script|sh|bash|zsh)\b
```

and such RegEx to search for block ending:

```
`{3,}(?!\w)
```

## Dynamic highlight

![Dynamic highlighting for HTML/XML/Lua](/_files/Cudatext-dynamic-hi.png)

Dynamic highlight is controlled by option `"dynamic_highlight"`. Option allows the caret-dependant highlighting only in documents which have not more than N (option value) lines. This limitation is useful because dynamic highlight makes lexer parsing slower.

Feature enables to highlight some 'tokens' dynamically (with default greenish background color), when caret changes position. It works only when lexer is configured to use this feature. These lexers in the CudaText distro use it:

- HTML, PHP, XML: opening tag and corresponding closing tag are highlighted, when caret is over one of them
- CSS: rule highlights {} block with different background color, when caret is inside that block
- Bash: block edge tokens are highlighted when caret is inside the block: 'if'/'fi', 'case'/'esac', 'do'/'done'
- Lua: block edge tokens are highlighted when caret is inside the block: 'function'/'end', 'if'/'end', 'do'/'end'

**Examples:**

- On the HTML example editor, 2 fragments have dynamic highlighting (because of 2 multi-carets). First caret is placed inside tag 'h1' but before tag 'a'. Second caret is placed inside tag 'a'. So second caret enables dynamic highlight of angle brackets too, not only of a tag.
- On the XML example editor, lexer highligts 'data' tag, surrounding the caret.
- On the Lua example editor, lexer highlights 2 nested blocks, surrounding the caret: function/end and do/end.

In the old times, dynamic highlight was also utilized in Pascal lexer to highlight tokens 'begin'/'end' when caret is inside the block. Later Pascal lexer was simplified and setting was removed. Few other lexers from Addons Manager also utilize this feature.

It is possible to detect if some lexer utilizes this feature. Look inside LexerName.lcf file, find there "DynHighlight" parameter. Two typical configurations allow dynamic highlight:

HTML, PHP, Lua:

```
  DynHighlight = dhBound
  HighlightPos = cpRange
```

CSS:

```
  DynHighlight = dhRange
  HighlightPos = cpRange
```

## Folding

![Code folding context menu, accessed from the gutter](/_files/Cudatext-folding-gutter-ctx-menu.png)

"Folding" is the feature allowing to collapse (ie fold) multi-line blocks of code. Collapsed block usually shows the rectangle-like mark on the first line, and other block lines become fully hidden. Collapsed block can start from any column, but it consumes entire next lines. App shows special column in the "gutter" (vertical band with line numbers), with plus/minus icons - click on these icons collapses/uncollapses the corresponding block. Folding rules, about what blocks can be folded, are configured in the lexer file.

There are several options to customize related functionality: to find them all, call menu item "Plugins / Options Editor Lite" and enter the dialog filter string "fold".

Folded blocks can be shown in few different ways, see the option `"fold_style"`:

- rectangle-mark at the beginning of the range (maybe after some text in the line)
- rectangle-mark after the end of the first line of the range
- "− − −" dashed line below the first line of the range

Clicks on the first partially folded line:

- Click on the rectangle-mark does not unfold the block, because double-click must be handled. Double-click on the rectangle-mark selects the entire block (even if it's folded and user cannot see the selection).
- When option `"fold_style"` has value 0 to 2, clicking of the first partially folded line (out of rectangle-mark) unfolds the block. When `"fold_style"` has another value, click does not unfold the block, and user can mouse-select some part of the line.

To select an entire folded block by keyboard, place the caret right before the beginning of the block, and press Shift+Down. Ie, make selection to the beginning of the next *unfolded* line.

### Gutter folding right-click menu

Gutter's folding band supports right-click menu. It gives commands to fold/unfold all blocks which touch the right-clicked editor line. When it can be useful? For example, you have JSON file with line:

```
"data": [{
```

Here you have outer block (square brackets) with inner block (curly brackets).
Click on folding icon will fold the outer block. What if you want to fold the inner block? Right-click on gutter's folding band, and you will see the popup menu with menu items:

```
Line 6:    "data": [{
Line 6:    "data": [{
```

Clicking the first item will fold/unfold the outer block, clicking the second item will fold/unfold the inner block.

### Excluding of last line from folding

Lexer JSON has special behaviour of folding, for such situations:

```json
[
  {
   1: 2
  }, {
   3: 4
  }, {
   5: 6
  }
]
```

Try to fold first 2 blocks in this example. You see that last line of block is excluded from folding, it is a feature.

Auto-excluding of last line works automatically. But for rare cases, it is needed to disable it. For example, Rainmeter lexer: its folding rules fits the criteria of last line excluding, but it is bad for the user. So last line excluding must be disabled manually for Rainmeter lexer. Setting exists in the file "data/lexlib/\*.cuda-lexmap":

```
[op]
fold_exclude_line=0
```

### Automatic folding of comments

![Auto-folding of comments](/_files/Cudatext-fold-comments.png)

There is an option `"auto_fold_comments"` (default is 0 - it's turned off) which allows to automatically create folding ranges from N (or more) consecutive lines, which are all "syntax comments" and/or "syntax strings". This works for both line-comments and stream-comments, they can be even mixed (one comment after another without blank lines in between, but not for several stream-comments on a single line). This works for multi-line string literals and for single-line string literals (single-line literals can go one after another without symbols in between, which is rarely supported by languages, but it occurs sometimes).

Which lexer literals are "comment"/"string"? This is setting of lexer, it is stored in the data/lexlib/\*.cuda-lexmap file like this:

```
[comments]
styles_cmt=Comment,Comment doc
styles_str=Text,Tag string
```

There is also per-lexer setting to disable auto-folding for lexer, in the file "data/lexlib/\*.cuda-lexmap":

```
[op]
auto_fold=0
```

This setting is present for lexers:

- Markdown
- reStructuredText
- MediaWiki
- WikidPad
- Textile

ie for all lexers which support built-in Pascal tree-helpers. Because Pascal tree-helpers make folding ranges which conflict with auto-folding ranges.

## Encodings

You can change encoding of document by clicking on statusbar item, or by using menu "File / Encoding". Menu will give list of encodings. Menu gives 2 sub-menus:

- "Reload as": Reload file in given encoding from disk.
- "Convert to": Change encoding in memory only (this doesn't save the file).

Possible encoding names for command-line usage:

- utf8
- utf8_bom
- utf16le
- utf16le_bom
- utf16be
- utf16be_bom
- utf32le
- utf32le_bom
- utf32be
- utf32be_bom
- cp1250
- cp1251
- cp1252
- cp1253
- cp1254
- cp1255
- cp1256
- cp1257
- cp1258
- cp437
- cp850
- cp852
- cp861
- cp865
- cp866
- cp874
- shift-jis
- gbk
- cns
- uhc
- big5
- gb2312
- euc-kr
- iso-8859-1
- iso-8859-2
- iso-8859-3
- iso-8859-4
- iso-8859-5
- iso-8859-7
- iso-8859-9
- iso-8859-10
- iso-8859-13
- iso-8859-14
- iso-8859-15
- iso-8859-16
- mac
- koi8r
- koi8u
- koi8ru

## Line ends

All major types of line-ends are supported:

- CR LF (usual for Windows)
- LF (usual for Linux and Unix)
- CR (usual for Mac OS 9, now almost not used)

Mixed line-ends (LF with CR with CR LF) in one document are supported. Because of this feature, CudaText saves binary files to disk without corrupting them. To see mixed line-ends, use application option `"unprinted_content"`, which can show text marks ("lf" etc) at line-ends.

Commands:

- To change line-ends for all lines in the current document, click statusbar cell for line-ends, menu will appear. You need to save file then. Changed line-ends can be undone via "Undo". Also 3 commands are available in the Command Palette.
- To change line-ends for individial lines, use 3 commands in the Command Palette: "change line ends, for line(s) with caret: CR LF / LF / CR".

# Additional indentation on Enter

Some languages need that after pressing Enter, you make the additional indentation on the next line. For example, Python: it needs additional indentation after "def name():" and in some other cases. CudaText solves this via option `"indent_auto_rule"`. Option must contain the regular expression which will be tested against the line on which you press Enter. CudaText ships predefined setting `"indent_auto_rule"` for several lexers: look at files "settings\_default/lexer \*.json".

Example for Nim lexer. It needs indentation when you press Enter on a line ending with "=" or ":". And on a line with keywords "let", "var", "import". So write to the lexer-specific config "settings/lexer Nim.json":

```
{
  "indent_auto_rule": "^\\s*(let|var|import)$|.+[=:]$",
}
```

Note for C-like lexers. Pressing Enter when caret is inside {} brackets (just after the brackets auto-pairing) - this is handled by CudaText specially, no option is needed here.

# Groups of tabs

"Groups" are sets of ui-tabs, where each ui-tab has attached editor control. By default only the first group is shown. Totally 6 "fixed" groups (located in the main app window) + 3 "floating" groups can be shown. Menu item "Split" allows to choose grouping mode:

- One group
- 2 groups: vertically or horizontally
- 3 groups: vertically, horizontally or 1+2
- 4 groups: vertically, horizontally or grid
- 6 groups: vertically, horizontally or grid

First group cannot be empty, at least one tab exists in it. Other groups can be empty: on closing last tab, if it's active, the first group activates.

- You can drag-drop tabs from any group to any other visible group (drop only on tabs area).
- You can move tabs to other groups (by group number or to the next/previous), using commands in tab headers context menu.
- In grouping modes "2 groups" and "1+2" there's a context menu for splitter, to choose splitting 50/50, 40/60 etc.
- On changing grouping mode, tabs from disappearing group(s) are moved to still visible group.

3 "floating" groups are available, besides 6 "fixed" groups, they are inside separate windows (so can be moved to separate monitor). To move some ui-tab to floating group, call context menu over ui-tab title, choose menu item "Move tab to group / Floating n" (n = 1, 2, 3).

If a "floating" group is focused, you should not click main window's menu items to perform commands. Instead, call commands by hotkeys. By clicking on the main window (for example: on the code-tree, when code-tree is in the main window), you move the focus to the "fixed" group and editor command will execute for the "fixed" group.

# Auto-completion

Command "auto-completion menu" (default hotkey: Ctrl+Space) shows auto-completion listbox.

Command "go to definition" (default activation: see [#Mouse_shortcuts](#Mouse_shortcuts)), jumps to the declaration of the identifier under first caret.

"Go to definition" and "auto-completion menu" require installed plugin (for example, "LSP Client" with configuration file "settings/lsp_xxxx.json"). If you did not install plugin yet - "go to defintion" does nothing, showing the error "No goto-definition plugin installed for this lexer" in the bottom statusbar.

## IntelliSense

Intelligent completion is supported via plugins. For the 2026 year, such plugins exist:

- [LSP Client](CudaText_plugins#LSP_Client) - supports Microsoft LSP protocol, for lot of languages. Plugin was tested to work good with servers: Python, C++, C#, CSS/SCSS/LESS, JavaScript/TypeScript, Go, Rust.

If you don't want to use LSP plugin, several specialized plugins may help you:

- for Python lexer - "Python IntelliSense"
- for HTML lexer - "HTML Completion", gives additional completion for "id" and "class" names
- for AutoIt lexer - "AutoIt Helper"
- for SPIR lexer - "SPIR Helper"

In the case of files without lexer, consider to use plugins:

- "Complete From Text"
- "Intext Complete" (this plugin has weaker support, in 2024...2026 author is passive)

These 2 plugins suggest completions from all words from the current document (or all opened documents, by option).

## Static auto-completion files

Some lexers (e.g. PHP, Pascal, Clojure) provide .acp files, which are fixed set of special words, to show in completion listbox. This is very simple completion, which ignores current context, it only suggests matching strings for the word (or string) under caret. These .acp files are stored in the folder "data/autocomplete".

## Special HTML auto-completion

Lexer HTML (and lexers with "HTML" in name, see the option `"autocomplete_html_lexers"`) has its special logic, which is built-in in CudaText. It uses data files in the folder "data/autocompletespec" plus built-in code.

Note: what is "tag", "attribute", "value" below? HTML lines has the form like:

```
<tag attribute1="value1" attribute2="value2" ...>some text</tag>
```

Completion listbox shows different information depending on context:

- Caret is on empty space or after "<". Listbox shows list of tags.
- Caret is on tag name (opening or closing). Listbox shows list of tags (beginning with typed tag).
- Caret is after opening tag, before closing bracket, on empty space. Listbox shows list of tag's attributes.
- Caret is on tag's attribute, before "=". Listbox shows list of attributes (beginning with typed attribute).
- Caret is after tag's attribute, after "=". Listbox shows list of possible values of attribute, for fixed set of values.
- Caret is inside attribute's quoted value. Possible cases:
  - Some tag/attribute with fixed set of values. Listbox shows list of possible values (beginning with typed value).
  - Tag A, attribute HREF. Listbox shows list of folders and all files (all files can be hyper-linked).
  - Tag LINK, attribute HREF. Listbox shows list of folders and CSS files.
  - Tag SCRIPT, attribute SRC. Listbox shows list of folders and JS files.
  - Tag IMG/INPUT, attribute SRC. Listbox shows list of folders and picture files.
  - Tag FRAME/IFRAME, attribute SRC. Listbox shows list of folders and HTML/PHP/ASP files.
  - Tag AUDIO, attribute SRC. Listbox shows list of folders and audio files (HTML supports few extensions).
  - Tag VIDEO, attribute SRC. Listbox shows list of folders and video files (HTML supports few extensions).
  - Tag SOURCE, attribute SRC. Listbox shows list of folders and audio+video files (code doesn't detect the outer tag: audio, video etc).
- Caret is after '&' char with optional word-chars after '&'. Listbox shows HTML entities.

![](/_files/Cudatext-complete-pics.png)

About folders/filenames completion. Listbox items list depends on part of the quoted value before the caret. Folder/file names are taken from the folder/subfolder/up-folder of the current editor's document. Some examples, where caret is shown as "|".

- Value "|end": All filenames.
- Value "ab|end": Filenames beginning with "ab".
- Value "bar/foo/|end": All filenames, from subfolder "bar/foo".
- Value "../foo/bar/ab|end": Filenames beginning with "ab", from relative folder "../foo/bar".

![](/_files/Cudatext-complete-filenames.png)

To use auto-completion of CLASS= and ID= names (ie suggest mentioned names for partially typed names), you need the plugin "HTML Completion".

## Special CSS auto-completion

Lexer CSS (see the option `"autocomplete_css_lexers"`) has its special logic, which is built-in CudaText. It uses data files in the folder "data/autocompletespec". Several possible cases are handled:

1) Caret is inside {} brackets:

- Caret is on CSS property name. Listbox shows list of properties (beginning with the typed value).
- Caret is after CSS property and ":". If that CSS property has fixed set of values, listbox shows list of those values (beginning with the typed value).
- Special case is "custom CSS properties", which start with double dashes, like "--my-var1". App supports completion of these names, when caret in inside "var()" function. App searches for all custom properties names mentioned in the current document.

2) Caret is outside of {} brackets:

- Caret is after tag name with char "@". Listbox shows list of CSS at-rules.
- Caret is after tag name with char ":". Listbox shows list of CSS pseudo-elements, beginning with ":" and "::".

3) Caret is in URL specifier (which is used to specify relative filename of a picture):

```
url(path|)
url("path|")
url('path|')
```

Listbox shows folder/file names, if "path" lefter than the caret contains valid partial path. Slashes must be forward ones.
For example, url("./|") shows folders/files from the document's folder.
For example, url("subdir/|") shows files/folders from the subfolder "subdir".

## File URI auto-completion

File URI is file path in the form like 'file://localhost/dir/filename' or 'file:///dir/filename' (host name 'localhost' is often missed).
On Windows URI can look like 'file:///c:/dir/filename'.

CudaText supports auto-completion for file URIs, when caret is on 'dir/filename' part,
and file path exists on local user's PC.

![](/_files/Cudatext-complete-fileuri.png)

Auto-completion behaviour for this case is described in the
[topic about HTML completion](#Special_HTML_auto-completion), see "folders/filenames completion".

# Code-Tree

Code-tree is treeview UI control which shows list of document's 'symbols': classes/functions/structs/etc, from the lexer (only if lexer supports this).
To show code-tree, activate the side-panel (default hotkey: F12). Many lexers support code-tree: most C-based, HTML, XML, CSS, JS etc. Example of tree for Pascal:

![](/_files/Atsynedit_tree.png)

- Double-click on a tree node moves caret to the source code, where 'symbol' was found.
- Code-tree is filled after few seconds after file opening.
- When you move caret in the source code, code-tree shows tree node for caret position, after a pause.
- All pauses mentioned here can be adjusted via options, search for options `"ui_tree_nnnnn"`.

Code-tree has the "filter" input field: when not empty, code-tree shows only items containing the filter text. This field also supports filtering by few space-separated words.
There is also **Shift+Enter hotkey** in the filter field: it adds current filter string to the drop-down combobox history. Last entered filter strings are saved/restored to/from sessions.

Code-tree has the context menu with items:

- "Fold all"
- "Unfold all"
- "Fold level", 2 to 9
- "Sorted": to toggle the alphabetical sorted mode of the tree

Code-tree for CSS lexer has additional feature: in the "Colors" node, it shows colored preview-squares for such HTML color tokens:

- #AABBCC
- #ABC

![](/_files/Cudatext-tree-css-colors.png)

# Console panel

Panel is called by key Ctrl+tilde (Ctrl+backtick). It has read-only memo with output and edit field. You can type Python commands in the edit field, they will run and show output in the memo. E.g. enter "print(10+12)" and you'll see output "22". Can enter complex commands: e.g. "for i in range(10): print(i)".

![](/_files/Cudatext-console.png)

- If you enter command beginning with "=", then it's the same as you enterted "print()". E.g. command "=10+12" will give "22".
- If you end command with ";", it won't be added to dropdown history.
- Double-click on memo lines:
  - If line starts with ">>>", it repeats the old command (after ">>>" symbols).
  - For other lines, it runs "Navigate" context-menu command.

You can enter commands from CudaText API. Example clears all bookmarks and sets bookmark on line 11 (these are several commands, run one by one):

```python
from cudatext import *
ed.bookmark(BOOKMARK_CLEAR_ALL, 0)
ed.bookmark(BOOKMARK_SET, 10)
```

## How to use Console as calculator

Call Console panel with Ctrl+tilde (Ctrl+backtick). In its input field, enter valid Python expressions with leading "=" char. To use "sin", "cos", "pi" etc, first enter command "from math import *".

Example of 3 entered lines and their log in console:

  >>> from math import *
  >>> =pi
  3.141592653589793
  >>> =100/5+2
  22.0

# Command Palette

Command Palette is a dialog which shows all embedded and external (plugin) commands in a single list. To call it, use hotkey Ctrl+Shift+P (or alias hotkey F1). To configure hotkey for some command in Palette, focus this command in listbox and press F9 - additional dialog will appear. CudaText remembers last chosen listbox item in the history file.

Command Palette (and menu-like dialog in Python API) has the filter field. Filter supports fuzzy search, if the option `"ui_listbox_fuzzy":true`. "Fuzzy" means that filter leaves only those listbox items, which contain all filter chars in ascending order. Example of fuzzy matches:

- "fop" matches "File: OPen file"
- "gttb" matches "GoTo Text Begin"

If option is off, filter uses normal search. "Normal" means that filter leaves only those listbox items, which contain all words from the filter (in any order).

Filter field can find hotkeys too. Enter only hotkey substring, with first "@" char. E.g. "@ho" finds "Ctrl+Home". This search is not fuzzy.

Command Palette lists all internal CudaText commands, all plugin commands (prefixed with "plugin:"), all lexers (prefixed with "lexer:"), and currently opened files (prefixed with "opened file:"). Filter field allows to type hash symbol "#" followed by a letter, to make filtering by category:

- #p - plugins
- #l - lexers
- #f - opened files
- #r - recently used files

You can type those "hash tags" at begin or end of the field, even without separating space. E.g. "bar#p" will show only plugin commands containing "bar", "#f.md" will show only Markdown files (with .md extension).

# Regular expressions

Lexer parser uses EControl regex engine. You use this regex syntax only in the "Lexer Properties" dialog in SynWrite, not in the CudaText normal usage. EControl regex has custom features:

- class \A: begin of the document
- class \Z: end of the document
- class \l: Unicode word-char except the underscore char
- class \L: inversion to \l
- lookahead/lookbehind can find match of variable length
- modifier (?r): \w catches all Unicode letters too
- modifier (?g): greedy

CudaText search/replace uses [TRegExpr engine](https://regex.sorokin.engineer/en/latest/regular_expressions.html) (by Sorokin, later improved by Alexey Torgashin).

- To refer to regex groups in the regular expression itself, in the "Find what" field, use syntax \1 ... \9 and \0 for entire match.
- To perform replacements with groups, in the "Replace with" field, use syntax $1 ... $9 and $0 for entire match. To use group 1 with following "00", use this: ${1}00.

## Change case on replaces

With regex, you can change case of found fragments, use modifiers in replace-with field:

- \l - First char to lower
- \L - All chars to lower
- \u - First char to upper
- \U - All chars to upper

E.g. if found a word, use replace-with field "\L$0" to change word to lowercase (here $0 is group 0, found text).

Modifiers affect only element after them, element is:

- one char (not string), so "\Uabc" and "\uabc" give same result "Abc" (only one char changed),
- or group $0 ... $9, so modifier changes case of this group (not only one char).

# Output/Validate panels

Output and Validate panels are embedded in the bottom panel, they can be shown by clicking their icons in the lower part of the sidebar. These panels allow to highlight (e.g. in blue) lines which match some RegEx. RegEx must be set by plugins which need that.

- Plugin "External Tools" highlights the resulting lines in the Output panel, by setting the RegEx from the user tool's properties.
- Plugin "HTML Tidy" uses Validate panel and sets RegEx for HTML Tidy resulting lines.

Double-click is reserved in the Output/Validate panels - it is busy here for navigation from the clicked position to the source code. For example, "External Tools" plugin tries to perform this navigation when you double-click lines (even not highlighted lines).

These panels have hotkeys:

- Up/Down/PgUp/PgDown/Home/End: Move selection in list
- Enter: Try to navigate to source file, like double-click
- Esc: Focus the editor
- Ctrl+Del: Clear the entire list
- Ctrl+C: Copy to clipboard entire list
- Ctrl+D: Copy to clipboard selected line

# Dialog Find/Replace

Find/Replace dialog has hotkeys, which work only when this dialog is focused. Hotkeys can be customized via options `"find_hotkey_xxxx"`.

- Alt+Enter: Find first
- Enter: Find next / Replace next (depends of focused input)
- Shift+Enter: Find previous
- Ctrl+Enter: Add new line in multi-line input (multi-line mode is activated by "+" button)
- Ctrl+Alt+Z: Replace and find next
- Ctrl+Alt+Shift+Z: Replace and don't find next
- Ctrl+Alt+A: Replace all occurrences
- Ctrl+Alt+O: Count all occurrences
- Ctrl+Alt+E: Select all occurrences
- Ctrl+Alt+K: Mark all occurrences (with markers)
- Ctrl+Alt+Q: Extract all RegEx matches
- and hotkeys to toggle search/replace options (case sensitive, reg.ex., whole words etc)
- additional not customizable hotkey Ctrl+Down: when input field (find-what or replace-with) is focused, hotkey copies the "find-what" text to "replace-with".

![](/_files/Cudatext-find-dlg.png)

Toggle-buttons have hotkeys too. Hover mouse over them to see floating tooltips about button functions.

Toggle-buttons, ie options, are:

- Toggle-button ".*": Use "regular expressions" engine.
- Toggle-button "aA": Case sensitive search: "a" will be different from "A".
- Toggle-button "w": Search for whole words only, ie both sides of found match must be "word boundaries".
- Toggle-button "O": Wrapped search: search from beginning after reaching the end (with forward search), and search from end after reaching the beginning (with backward search).
- Toggle-button "[..]": Search in selection only.
- Toggle-button "+": Toggle multi-line mode for both dialog input fields. To add a newline in multi-line fields, press Ctrl+Enter.
- Toggle-button "*": Choose allowed syntax elements: Any / Only comments / Only strings / Only comments+strings / etc. This feature must be supported by lexer (and some lexers are limited, support only "comments" or only "strings" syntax elements). Syntax element is detected from left edge position of a found match.
- Toggle-button "Hi": Highlight all matches for the current search options. Matches are highlighted in the current editor, with the rounded borders, using the color of "SeparLine" syntax theme item. Editor auto-scrolls to the first found match (pretty much like ST3 editor). The limitation of this feature: a highlighted match has the single font color for the entire match, so if a match lays over several syntax tokens (e.g. number, dot, normal word), the entire match will have the single font color anyway.
- Toggle-button "Im": Immediate search, ie find-as-you-type. When checked, each typing in the "Find what" field finds next match in the editor (or the first match, if input was empty before typing).

Toggle-buttons for "replace" mode:

- Toggle-button "?!": Show confirmation on each replace.
- Toggle-button "$0": "RegEx substitute for 'Replace with'". Activates "substitute" for replace-action. When option is off, the replate-with field is taken literally, without interpreting special constructs. When option is on, the replace-with field is processed for special constructs:
  - $0: Text of the whole found match
  - $1 ... $9: Text of the found RegEx group with the index 1...9
  - \n: NL char
  - \r: CR char
  - \t: TAB char
  - \f: FF char
  - \a: BEL char
  - \e: ESC char
  - \xNN, \x{NNNN}: hex code of char
  - \l: lower case of one char
  - \L: lower case of all text
  - \u: upper case of one char
  - \U: upper case of all text

- Toggle-button "AB": Preserve case on replacement. Mimics logic in VS Code program:
  - If the original string contains only upper-case or only lower-case characters, the result will be either all upper-case or all lower-case characters:
    - "ABCDE" -> replace with "xyz" -> "XYZ" (preserving all upper-case);
    - "abcde" -> replace with "xYz" -> "xyz" (preserving all lower-case).
  - The case of the first character in the original string is always preserved:
    - if it is upper-case, the first character in the result will be upper-case;
    - if it is lower-case, the first character in the result will be lower-case.
    - "Abcde" -> replace with "xyz" -> "Xyz" (preserving the first upper-case);
    - "abcde" -> replace with "Xyz" -> "xyz" (preserving the first lower-case).
  - In case of a mixed-case original string, the result follows the case of characters in the replacing string, excluding the very first character of the original string that always preserves its original case.
    - "ABcde" -> replace with "xyZ" -> "XyZ" (preserving the first upper-case);
    - "abCDE" -> replace with "XYz" -> "xYz" (preserving the first lower-case).

Action buttons in dialog:

- Button "|<": Starts the search from document beginning, ignoring the caret position.

- Button ">": Finds next match, ie continues search forward.

- Button "<": Finds previous match, ie continues search backward.

- Button "...": Shows menu with additional actions:
  - "Count all": Count all matches and show the number in the statusbar.
  - "Extract RegEx matches": It's enabled only with RegEx option. Finds all matches, all found matches are put to an internal  list, list is sorted, duplicates are discarded, and list is put to a new document. Plugin "Extract Strings" does the same task but using the Python RegEx engine.
  - "Select all": Finds all matches in a document and places multi-seletions on them.
  - "Mark all": Finds all matches in a document and places [#Markers](#Markers) on them.

- Button "Replace": If some fragment was found/selected already, it replaces this fragment (by contents of "Replace with" field). If not, it finds next fragment and selects it. If replacement was performed, it finds/selects the next fragment.

- Button "Rep all": Performs replacement of all matches in the current document.

- Button "Rep global": Performs replacement of all matches in all opened documents in all editor groups. After showing the additional confirmation.

The state of dialog search options is saved to the history file (settings/history.json), and is restored after app restart.

Button "..." is enabled in "editor mode", so if button is disabled for you, it means CudaText was opened in [#Text/Hex viewer](#Text/Hex_viewer) mode. "Viewer mode" is activated when you pass the name of huge file with size>500 Mbytes (this is controlled by option `"ui_max_size_open"`).

## Text searcher features

1) Search engine supports actions with multi-selections. This makes sense mainly for mass-search actions (Find all, Select all, Mark all, Replace all).

2) Search engine has the feature, which is rarely implemented in text editors. When invoked on text selection(s) with the option "Search in selection only", engine doesn't place caret+selection on found match, instead it places marker ([#Markers](#Markers)). The marker is placed with the underline (triangle with a line to the left), which shows the length of the found match. Actions "Find next"/"Find previuos"/"Replace" support "in selection only" too, they move that mentioned marker. Note that this feature checks the presence of a single marker in text, it may not work OK if you have some markers already placed.

![](/_files/Cudatext-find-markers.png)

3) Second click on the "Search" sidebar button toggles dialog between Find and Replace modes.

4) The "Replace all" action has one important feature: when find/replace options

- regex
- whole words only
- in selection only
- allowed syntax elements
- confirm replaces
- preserve case on replacement

are all Off - app uses big optimization, making it a lot faster on huge lines. For example, replace of "\r\n" with linebreak char in huge line of length 20M with 900K occurrences: time without optimization in older CudaText versions: 15 mins --> now with optimization: 7 seconds.

# "Go to line" and other "Go to" dialogs

**Dialog "Go to line"** (item in the "Search" menu) allows to enter text in formats:

- 10 (decimal number): Jump to given line number (to line start).
- 10:10 (two decimal numbers): Jump to given line and column numbers.
- 10% (decimal with trailing "%"): Jump to percents of total line count (to line start).
- d100 (decimal with leading "d"): Jump to absolute decimal offset.
- xFF00 (hex number with leading "x"): Jump to absolute hex offset.
- value with leading/trailing "+": Extend selection to this position. For example: if caret is at the 2:2 and you enter "4:10+", editor makes selection from 2:2 to 4:10. Entering "4+" makes selection until start of line 4.

Also it is possible to call "Go to line" dialog by clicking the statusbar's "caret information" cell (it is the first cell by default).

**Other "Go to" dialogs.**

1) Menu item "Search / Go to bookmark". Shows list of all bookmarks, in all opened documents, allows to jump to chosen bookmark.

2) Project Manager plugin. Menu item "Plugins / Project Manager / Go to file". Shows list of all files in the current project, allows to jump to chosen file in the Project treeview. If option is enabled in the Project Manager, command will also open the chosen file in the editor.

3) In the "Command Palette" dialog, enter #-char, and tooltip will appear in the Command Palette lower part. It tells how to call via Command Palette:

- List of all opened documents with filenames.
- List of recently opened filenames.

4) Plugin CudaExt. Gives the command "Code Tree: Symbols list". It shows dialog with list of all symbols from the code-tree for the current document. Note: option `"lexer_folding_max_lines"` limits the count of document lines, for which code-tree is created. Plugin CudaExt gives 2 additional commands for symbols list: "... (only 1 up level)", "... (only 2 up level)" - they only show symbols from 1-2 top levels of the code-tree.

# Sessions

"Session" is a set of opened documents, with properties of each document.
CudaText sessions are stored in JSON files with ".cuda-session" extension.
Default session file name is "default(OS_SUFFIX).cuda-session" in the "settings" folder, where (OS_SUFFIX) is documented in the default config "settings\_default/default.json".

CudaText shows name of the current session in its window title like this:

```
filename.ext {session_name} - CudaText
```

CudaText has options:

- `"ui_reopen_session"`: Save last session on closing, and restore it on start.
- `"ui_reopen_session_cmdline"`: Allow to restore last session even if some file/folder was passed in the command line (or from the Windows Shell Extension). Note, this gives weird behaviour: N program instances will reopen the same last session + passed command-line file. So this option is mainly for the single instance mode.
- `"ui_auto_save_session"`: On program closing, save current session without asking.

If some session is opened, program stores document states, on program closing, to session file.
If no session is opened, program stores document states to "files(OS_SUFFIX).json" in the "settings" folder.

Session file contains data:

- List of named documents (file names), and unnamed documents
- For each document:
  - kind of the document: text editor / picture viewer / text viewer (and viewer mode: text/binary/hex/unicode)
  - 'document is modified' flag
  - undo/redo data, if document is modified
  - read-only state
  - kind of line-endings: LF/CRLF/CR
  - first caret position
  - encoding
  - word-wrap mode
  - lexer
  - index of top visible line
  - tab size and "tab as spaces" state
  - minimap and micromap visible state
  - ruler visible state
  - non-printable characters visible state
  - gutter columns: "line numbers" visible state
  - gutter columns: "line states" visible state
  - gutter columns: "folding" visible state + list of currently folded blocks
  - scale factor, ie zoom
  - color of ui-tab, background and font
  - title of ui-tab
  - reason of ui-tab's title: unsaved / unsaved special / from filename / from plugin
  - code-tree filter string and history of last filters
  - splitting to 2 editors: on/off, vertical/horizontal, percents of size
  - column of vertical "margin" line, if it's not default
  - "pinned" state of the ui-tab
  - "unique" 64-bit integer id of the ui-tab, which is inited on ui-tab creation
- For each modified document: date of modification, full document text
- Last input of "Go to" dialog for each ui-tab
- Layout:
  - Layout/sizes of side panel and bottom panel
  - Grouping mode and sizes of all groups
  - Index of active group (if more than 1 group is shown) and active ui-tab in each group
  - If ui-tab is splitted for 2 independent files (e.g. via command "Options > Settings - default/user"): properties of the paired editor-control

Plugin "Session Manager" is present in Addons Manager, it gives commands to control sessions:
open session file, save session, show list of recent sessions, etc.
Session Manager also supports files from SynWrite, with .synw-session extension.

# Char map

Dialog "Char map" can be called from the "Edit" top menu. It has 2 modes:

- ANSI: Shows ANSI char codes from 0 to 255 (codes 128..255 map to different Unicode codes, this depends on active OS locale).
- Unicode: Shows almost all Unicode code points, they are divided to groups. Change active group using combobox at the bottom.

Click any cell in the grid to insert this char at caret position. Or select a cell with arrow keys and press Enter.

![](/_files/Cudatext-charmap.png)

# Tab switcher

CudaText has option `"ui_tab_switcher_dialog"`, which activates modern tab switcher for Ctrl+Tab hotkey. This is dialog which allows to switch tab using visit history. For example: press Ctrl, Tab, Tab, Tab, release Ctrl: this goes 3 steps back in the visit history. Visit history is updated on tabs activation (activated tab moves to the top of history).

Dialog lists documents from all tab-groups, with prefixes: "[3-1] /home/user/filename.cpp" for 1st tab in 3rd group.

![](/_files/Cudatext-tab-switcher.png)

Alternative way is plugin CudaExt. Plugin gives the command "Choose tab to switch to". You need to assign hotkey Ctrl+Tab to this command (hotkey will be removed from built-in tab switcher). Plugin's dialog is richer than CudaText's dialog: it allows to switch to Console/Output/Validate panels, it allows to cancel the operation.

- When plugin's switcher is called with pressed Ctrl-key, it shows the dialog.
- When plugin's switcher is called without Ctrl-key pressed, it immediately switches to previous tab.

![](/_files/Cudatext-tab-switcher-cudaext.png)

Command Palette has several commands to switch current ui-tab:

- "ui: switch tab, to next": If option `"ui_tab_switcher_dialog":true`, command shows menu-like dialog with suggestion to activate recent tab (using visit history). If option is off, command just activates the next ui-tab ignoring the visit history.
- "ui: switch tab, to previous": If option `"ui_tab_switcher_dialog":true`, the same as above. If option is off, command just activates the previous ui-tab ignoring the visit history.
- "ui: switch tab, simply to next": Activates the next ui-tab, ignoring the visit history. (It considers only visual order of ui-tabs).
- "ui: switch tab, simply to previous": Like above but in reverse order.
- "ui: switch tab, to recent": Activates the ui-tab previously activated in visit history.

# Minimap

Minimap is wide vertical bar near editor's right side (it can be shown on the left side too, by option). To show it:

- Set the option `"minimap_show"` (show permamently)
- Use menu item "View / Toggle minimap" (show temporary, for the current document only)

If you drag mouse over minimap, editor will scroll entirely from top to bottom, even for huge documents (mimics Sublime Text behaviour).
Text in minimap is painted by pixels, not by font rendering. Minimap is scaled according to CudaText UI, but can be scaled separately too (option `"minimap_scale"`). Screenshot shows 2 windows with different minimap scale.

![](/_files/Cudatext-minimap.png)

CudaText UI-theme doesn't have separate color for minimap slider. CudaText calculates the color of slider (when slider is hovered by mouse): if text background color is light - slider color is darker by 5-10% (there is no option); if text background color is dark - slider color is lighter by 5-10%.

Feature: for document line(s) affected by selection(s), minimap lines have additional full-width background coloring. This feature cannot be turned off yet.

Feature: minimap rendering time is limited by 40 msec (no option for this yet). For rather slow CPU and maximized app window, the entire minimap rendering can take more time, so bottom minimap lines won't be colored at all.

# Micromap

Micromap is thin vertical bar near editor's right side. It is not scrollable, it shows overview of entire document from top to bottom. To show it:

- set option `"micromap_show"`: to show micromap permanently for all documents.
- use menu item "View / Toggle micromap": to show micromap for the current document only.

Micromap has several thin columns (from column 1 to column 3, but this can be changed by plugins) for different categories of marks. It shows:

- full-width single mark: 'thumb', ie current visible area of editor.
- on column 1 (leftmost): [#Line_states](#Line_states) marks.
- on column 2:
  - marks from plugin Spell Checker (default color: reddish);
  - marks from plugin Highlight Occurrences (default color: blue); mark with UI-theme color "editor, line states, changed" means that it is "Highlight Occurrences" mark which corresponds to the current caret position (only for the first caret);
  - marks for bookmarks; these marks re-use UI-theme color "editor, line states, added".
- on column 3: marks for selection(s), useful for example when command "Find / Select all" makes many selections.

![](/_files/Cudatext-micromap_.png)

Plugins can place marks on micromap, e.g. plugin "Highlight Occurrences" places marks for highlighted fragments, plugin "Spell Checker" places marks for misspelled words.

Micromap can be rendered directly on the vertical scrollbar (when scrollbar is application-painted). To use that, you need 2 options:

- `"scrollbar_themed"`: true
- `"micromap_on_scrollbar"`: true

Picture shows micromap on the scrollbar:

![](/_files/Cudatext-micromap-on-scrollbar.png)

Micromap visible state is not restored from history for files, which have line count bigger than value of option `"wrap_enabled_max_lines"` (default is 60K lines).

In rather big documents (e.g. 2000+ lines), micromap renders the horizontal line near the bottom. What is this line? This line denotes the maximal position which you can click. Space below that line is 'reserved' for the micromap 'thumb'. 'Thumb' height is limited by 16 pixels, so last 16 pixels are reserved to render the 'thumb' nicely, when you scroll to the very bottom.

# Paste with middle-button-click

To paste like in Linux/Unix, with middle-click, you need:

- Set option `"mouse_middle_click"` to value 2 (in the user.json).
- Set option `"auto_copy_clp"`. Option supports pasting to usual editors (inside UI-tabs) and also to one-line input fields (Find/Replace, Console, Code-Tree filter).

# Full-screen mode

There are two menu items in the View menu:

- Toggle **Full-screen**. This maximizes app window (in a special way, OS-dependent, even OS taskbar hides), and also, optionally, turns off some UI elements: toolbar, statusbar, sidebar, side panels (Tree, Project, FTP), bottom panels (Console) etc. Option `"ui_fullscreen"` has set of chars, each char for one UI element to hide. E.g. option value "tp" hides 2 UI elements ("t" for toolbar, "p" for side panels).
- Toggle **Distraction-free**. Like full-screen, but also all UI elements hide (gutter, statusbar, toolbar, sidebar, side panels). No option currently to configure which elements hide.

Notes:

- In the Distraction-free mode, app uses option `"centering_for_distraction_free"` to center the text visually. If you want this centering w/o Distraction-free mode, use the option `"centering_width"`.
- On macOS full-screen modes hide the top menu bar. To show it w/o returning back, just move the mouse cursor to the top of the screen and hold there for few seconds.

# Python integration

## Python on Windows

On Windows, Python engine (2022/10: currently it is 3.8) is preinstalled. CudaText finds files "python3\*.dll" in its folder, and uses file with the latest version number. No options exist to change this.

You can use different Python version. From CudaText's Addons Manager, install appropriate package, e.g. `"Windows_Python37_64bit"`, and restart the program.

Python engine requires Visual C++ Redistributable for Visual Studio 2015 (32-bit or 64-bit, same as CudaText). Download it from Microsoft site.

So, files needed for Python 3.8 are:

- "python38.zip"
- "python3.dll"
- "python38.dll"
- "python38dlls" - folder with about 18 \*.pyd files
- "vcruntime140\*.dll" - Microsoft runtime

File "python3.dll" without exact version: this file is sometimes needed for Python plugins to work property. For example, file is needed for plugin FTP with SFTP support (plugin crashes and shows errors in the Console if "python3.dll" is absent). Almost each package `"Windows_Python3x_xxxx"` contains this file.

Note for Windows 7. You also need the Update for Universal C Runtime in Windows (KB2999226). Download it from the Microsoft site.

## Python on Windows XP

Install the package "Windows Python34 32bit". Download it from [SourceForce folder addons/packages](https://sourceforge.net/projects/cudatext/files/addons/packages/), and unzip to CudaText folder.

No options are needed to configure this older Python, but you need to delete all newer Pythons from CudaText folder:

- "python\*.dll": must be deleted
- "python\*.zip": can be left as is
- files "\*.pyd": can be left as is

Proper old version of "requests" is now included in the "Windows Python34 32bit". But if you miss it somehow, do additional steps:

- New versions of "requests" lib don't work, ie Addons Manager crashes. So you need to downgrade the "requests" lib. Get old version 2.5.x from https://pypi.org/project/requests/#history and update the folder "py/sys/requests".
- After you downgrade the "requests", you may get Addons Manager errors about HTTPS certificate. To fix that, replace outdated file "py\sys\requests\cacert.pem" with the new one from "py\sys\certifi\cacert.pem".

## Python on Linux, BSD, Solaris

Linux/*BSD/Solaris version uses Python library from OS. Install Python 3.x (usually already installed). Instruction, if Python library was not automatically used:

- Open file manager, go to /usr
- Search for "libpython3.*so*"

Or use the terminal command:

```
$ find /usr -name 'libpython3.*so*' 2>/dev/null
```

- If not found, install Python 3.x, and search again.
- Set option `"pylib__linux"` (`"pylib__freebsd"`, `"pylib__solaris"`) in the "user.json" config, to one of the found filenames. Write option to the "user.json" or course, not "default.json".

Typical value for Ubuntu:

    "pylib__linux" : "/usr/lib/x86_64-linux-gnu/libpython3.8.so.1.0",

Typical value for Solaris 11.4 x86:

    "pylib__solaris" : "/usr/lib/amd64/libpython3.5m.so",

## Python on macOS

On macOS you must install Python 3, from official site python.org. Versions 3.6...3.12 are OK. CudaText will detect this Python. CudaText has option `"pylib__mac"` with such default value (actual version number is auto-detected):

    "pylib__mac": "/Library/Frameworks/Python.framework/Versions/3.5/lib/libpython3.5.dylib",

macOS 15 and newer: some users report that the above path was changed to:

    "pylib__mac": "/Library/Developer/CommandLineTools/Library/Frameworks/Python3.framework/Versions/3.9/lib/libpython3.9.dylib",

If you use Homebrew to install Python on MacOS, CudaText cannot detect it,
so you need to write to the "user.json" option `"pylib__mac"` by hands. Example:

    "pylib__mac": "/usr/local/Cellar/python@3.9/3.9.1_3/Frameworks/Python.framework/Versions/3.9/lib/libpython3.9.dylib",

If you use "virtualenv" from Anaconda with isolated Python, CudaText cannot detect it, so you need to write to the "user.json" option `"pylib__mac"` by hands. Example:

    "pylib__mac": "/miniconda2/envs/py3/lib/libpython3.7m.dylib",

Note: Please remember to change your version in the variable string to match the version you have installed.

# Line states

In the gutter bar, you can see colored thin bars next to line numbers: greenish, yellowish. It is line states. They show state of lines:

- normal: they have no special color on gutter
- changed: edited since last saving
- added: newly inserted lines
- saved: previously changed/added but saved on last saving

![](/_files/Cudatext-line-states_.png)

Line states help to see which lines were edited since the last opening of a file / last saving of a file. CudaExt plugin gives few commands for line states:

- "Jump: to next/previous changed lines"
- "Jump: to next/previous working lines"
- "Jump: to next/previous saved lines"

# How to change icons

Screenshot shows 3 icon sets at once:

- on the main toolbar (horizontal)
- on the sidebar (vertical)
- on the Project Manager toolbar (horizontal, below "Project" text)

![](/_files/Cudatext_all_icons.png)

**Icons on the main toolbar**

To change them:

- (Optional) Install add-on(s) of kind "toolbar theme" (each add-on gives additional icon set or several sets).
- Change option `"ui_toolbar_theme"` in user.json. Option value is some subfolder in data/toolbaricons.
- Restart CudaText.

Note that plugin "Options Editor Lite" makes it easy - for options `"ui_toolbar_theme"`/`"ui_sidebar_theme"`/`"ui_tree_theme"` it shows the combobox dropdown, which is easy to change.

**Icons on the sidebar**

To change them:

- (Optional) Install add-on(s) of kind "sidebar theme".
- Change option `"ui_sidebar_theme"` in user.json. Option value is some subfolder in data/sideicons.
- Restart CudaText.

**Icons on the Project Manager toolbar**

To change them:

- (Optional) Install add-on(s) of kind "proj toolbar theme".
- Change option in the dialog: "Options / Settings-plugins / Project Manager / Config".
- Restart CudaText.

**Icons in the Project Manager file list**

![](/_files/Cudatext-project-icons.png)

To change them:

- Install add-on(s) of kind "file type icons".
- Change option in the dialog: "Options / Settings-plugins / Project Manager / Config".
- Restart CudaText.

**Icons on UI-tab titles**

![](/_files/Cudatext-tab-icons.png)

You must install plugin "Tab Icons" from Addons Manager. It will show icons on UI-tabs (only for known file types). Plugin also allows to set custom icons for UI-tabs. Use right-click menu over UI-tab, and menu item "Set tab icon...". This shows menu with predefined custom icons, shipped with "Tab Icons" plugin. You can add \*.png 16x16 icons there too, folder is "(CudaText)/data/tabsicons" (create folder if needed).

**Icons in the Code-Tree panel**

![](/_files/Atsynedit_tree.png)

To change them:

- Install add-on(s) of kind "codetreeicons" (each add-on gives additional icon set).
- Change option `"ui_tree_theme"` in user.json. Option value is some subfolder in data/codetreeicons.
- Restart CudaText.

# Toolbar

CudaText has toolbar on the top, which can be shown by menu item "View / Toggle toolbar".

![](/_files/Cudatext-toolbar.png)

To customize it, install plugin "Config Toolbar" from Addons Manager. Plugin gives command (menu "Plugins / Config Toolbar / Customize buttons") to customize toolbar contents: simple buttons, buttons with dropdown menus, separators,  icons for buttons.

Plugin also gives command "Hide standard buttons" which allows to hide default CudaText buttons from toolbar. This command shows input box for space-separated indexes of buttons. What are these indexes? Indexes are 0-based numbers of all toolbar items: first button (New File) is index 0, next item (dropdown near New File) is index 1, next item (Open File) is index 2, etc (all separators also have index). So for example, to hide 3rd + 10th items, enter "2 9" into that input box.

# Configurable statusbar

Statusbar is fully configurable: you can change order/visibility of cells, width and alignment of cells. Option `"ui_statusbar_panels"` configures set of cells. Predefined cells are:

- **Carets info**. Click on it shows Go To dialog.
- **Encoding name**. Click on it shows menu to change encoding of document.
- **Line-ends characters**. Click on it shows menu to change line-ends in entire document.
- **Lexer name**. Click on it shows lexers menu.
- **Tab-char size**. Shows "Tab: 4" if Tabulation-key inserts tab-char, or "Spaces: 4" if Tabulation-key inserts spaces. Click on it shows menu:
  - To change tabulation size (for the active document).
  - To change mode "Tabulation-key inserts spaces".
  - 2 items for actions "Convert indentation to spaces", "Convert indentation to tabs" like in Sublime Text.
- **Text insert/overwrite mode**, toggled by Ins-key. Shows "Ins" or "Ovr".
- **Message** from program or plugins (usually it's last auto-sized cell).
- **Word-wrapping mode**. Cell is hidden by default. Shows one of 3 possible modes:
  - No wrapping.
  - Wrapping at window edge.
  - Wrapping at fixed margin (set it by "margin" option).
- **Zoom value**. Font zooming in percents. Cell is hidden by default.
- **Read-only**. Shows "RO" when editor has read-only mode, otherwise "-". Cell is hidden by default.
- **Selection mode**: Cell is hidden by default. Possible strings:
  - "-" for normal selection mode.
  - "MouseCol" for mouse column selection mode (mouse dragging makes column selection even without Alt-key). This mode can be toggled using Command Palette commands: "mouse column selection ....."
  - "KeybdCol" for keyboard column selection mode (Shift+arrows make column selection even without Alt-key). This mode can be toggled using Command Palette commands: "keyboard column selection ....."

The cell "carets info" shows value of one of options:

- `"ui_statusbar_no_sel"`: Used when there is no selection
- `"ui_statusbar_small_sel"`: Used when there is single-line selection
- `"ui_statusbar_str_sel"`: Used when selection is multi-line
- `"ui_statusbar_col_sel"`: Used for column-selection mode
- `"ui_statusbar_carets"`: Used when 2 or more carets are placed

In the above `"ui_statusbar_"` options, macros are supported:

- {y}: line index of first caret
- {y2}: line index of last caret
- {yb}: line index of first selection beginning
- {ye}: line index of first selection ending
- {x}: column index of first caret, tab-chars counted as 1
- {xx}: column index of last caret, tab-chars expanded
- {count}: total number of lines
- {carets}: total number of carets
- {sel}: number of lines affected by selection(s)
- {selchars}: number of selected characters, for all kinds of selections
- {cols}: number of columns in column selection
- {char}: character at first caret (empty if no char)
- {char_dec}: character at first caret - decimal code (empty if no char)
- {char_hex}: character at first caret - 2...4-digit hex code (empty if no char)
- {char_hex4}: character at first caret - 4-digit hex code (empty if no char)
- {_ln}: localized string "Ln"
- {_col}: localized string "Col"
- {_sel}: localized string "sel"
- {_linesel}: localized string "lines sel"
- {_carets}: localized string "carets"

An option exists to change the delay of messages in the statusbar.

This is not used in the main statusbar, but plugin API allows to colorize statusbar cells (used by Vim Mode plugin), and to show icons there.

# Text/Hex viewer

CudaText has internal file viewer, for files on unlimited size. Viewer is based on different component: not ATSynEdit but ATBinHex. Viewer loads into memory only visible portion of file, so viewer is fast for files of any size. To activate the viewer for normal small text files, use these Command Palette commands:

- file: open file, in text viewer
- file: open file, in hex viewer
- file: open file, in unicode viewer
- plugin: Cuda-Ext: File: Show in hex viewer (this command is from CudaExt plugin)

Viewer component supports several modes:

- Text mode: 1-byte encoding, variable line length
- Binary mode: 1-byte encoding, fixed width (line breaks are ignored)
- Hex mode: 1-byte encoding, fixed width
- Unicode mode: like Text, but in UTF-16 encoding
- Unicode/Hex mode: like Hex, but in UTF-16 encoding

Combined screenshot shows the different modes in action: Text, Binary, Hex, Unicode.

![](/_files/Cudatext-viewer-modes.png)

CudaText suggests to use viewer for files of too big size (bigger than option `"ui_max_size_open"`). And for files with binary contents.

![](/_files/Cudatext-viewer-asking.png)

Viewer has only limited search support, ie not all Find-dialog options are enabled, when file viewer is active.
Viewer allows to use "Go to" dialog. In the "Go to" dialog, you can enter "2000" to jump to hex offset 0x2000 (in hex mode, rounded to 16 bytes). If you enter "50%", viewer will jump to the middle. Viewer supports selection of block by mouse, and hotkeys Ctrl+A (Select all), Ctrl+C (Copy to clipboard). Viewer supports double-click to select whole word.

In viewer mode, you can click statusbar fields:

- Encoding field. You can change viewer encoding only in non-Unicode modes.
- Mode field, to change view mode: Text, Binary, Hex, Unciode, Unicode/Hex.

## How to open file in viewer

A1: If file is too big, CudaText suggests to use viewer automatically - see screenshot of the helper dialog above. If file is not too big, you can switch from the editor to viewer. You need the plugin CudaExt which gives the Command Palette command: "Cuda-Ext: File: Show in hex viewer". After that, you can change viewer-mode via statusbar click: Text / Binary / Hex / etc. To switch back to the editor, use Command Palette command: "Cuda-Ext: File: Show in text editor".

A2: Start CudaText without any files, and call Command Palette item "file: open file, in text viewer". It shows the Open File dialog and then loads file directly into viewer. Again, you can change viewer-mode via statusbar click: Text / Binary / Hex / etc.

A3: Start CudaText from Terminal (console) like this:

```
cudatext -z=text FileName
cudatext -z=binary FileName
cudatext -z=hex FileName
```

## How to open big files in viewer, without confirmation dialog

Q: I want to open too big files (e.g. size bigger than 10Mb) using internal text viewer, without asking each time about it.

A: Here is primitive plugin. Adjust the size limit in the Python code.

File "py/cuda_big_to_viewer/install.inf":

```ini
[info]
title=Big Files to Viewer
desc=(Fill the description)
type=cudatext-plugin
subdir=cuda_big_to_viewer
homepage=(Fill the GitHub repo URL)

[item1]
section=events
events=on_open_pre
```

File "py/cuda_big_to_viewer/__init__.py":

```python
import os
from cudatext import *

BIG_SIZE_IN_MB = 10

class Command:

    def on_open_pre(self, ed_self, filename):
        nsize = os.path.getsize(filename)
        if nsize>=BIG_SIZE_IN_MB*1024*1024:
            file_open(filename, options='/view-text')
            print('Forced viewer for file: '+filename)
            return False
```

## How to open all picture-files in hex mode

Here is primitive plugin.

File "py/cuda_open_images_as_hex/install.inf":

```ini
[info]
title=Open images in hex mode
desc=(Fill the description)
type=cudatext-plugin
subdir=cuda_open_images_as_hex
homepage=(Fill the GitHub repo URL)

[item1]
section=events
events=on_open_pre
```

File "py/cuda_open_images_as_hex/__init__.py":

```python
import os
from cudatext import *

IMG_TYPES = 'bmp,png,gif,jpg,jpeg,ico,tga,cur,psd,webp'.split(',')

class Command:

    def on_open_pre(self, ed_self, filename):
        fn = os.path.basename(filename).lower()
        for ext in IMG_TYPES:
            if fn.endswith('.'+ext):
                file_open(filename, options='/view-hex')
                print('Forced hex for file: '+filename)
                return False
```

# Picture file viewer

CudaText has the emdedded picture file viewer. Picture mode is activated for files with several known extensions:

- BMP
- PNG
- JPEG, JPG
- GIF
- ICO (Windows icon)
- WEBP, it requires libwebp library: on Windows it is file libwebp32.dll / libwebp64.dll in the CudaText folder; on Linux/Unix it is file libwebp.so.6 in system folder
- PSD (Photoshop image)
- TGA (Targa)
- CUR (Windows cursor)

Viewer supports zooming of an image:

- use Ctrl + mouse wheel
- click the statusbar cell with the zoom value, and choose one of predefined zoom values: 33%, 50%, 100%, 150%, 200%, 500%, 1000%, 1500%.

While picture is zoomed so that it's bigger than the current window, you can drag the picture by mouse.

While picture viewer is active, Find/Replace dialog is disabled.

# Pair brackets

CudaText has built-in pair bracket finder. Bracket finder can highlight pair brackets, when there is only single caret, and no selection is placed. It finds symbols "()[]{}<>" (configurable per lexer via lexer-specific configs). Bracket finder respects lexer context: it skips symbols inside syntax "comments" and syntax "strings". If caret is placed not directly on/after a bracket, program will find nearest surrounding brackets.

(Long time ago, plugin "Bracket Helper" was needed for this feature, later it was removed from add-ons.)

There are several options:

- `"bracket_highlight"`
- `"bracket_symbols"`
- `"bracket_distance"`
- `"auto_close_brackets"`

There are several commands in the Command Palette:

- brackets: pair highlight: on
- brackets: pair highlight: off
- brackets: pair highlight: toggle
- brackets: jump to pair
- brackets: select to pair
- brackets: select to pair, inside (it makes selection smaller by 2 characters)

## Brackets auto-pairing logic

Auto-pairing of brackets is controlled by the option `"auto_close_brackets"`.
Option supports auto-pairing of brackets and some other chars (quotes, tilde etc).

**For single caret**

- If selection is present, and opening bracket is typed, CudaText encloses the selection into 2 paired chars, like "(selection)".
- If there is no selection, and char is typed (not only bracket-char, but any char from the option), CudaText inserts 2 paired chars like "()", moving the caret inside that pair. Incorrect contexts for the pairing are:
  - Context "\|" - caret is after backslash.
  - Context "|w" - char after caret is not one of :;.,=>.
  - Context "w|" - quote-char (single quote, double quote, backtick) is typed after a word-char.
- If there is no selection, and closing bracket is typed, CudaText may ignore this char or not, it depends on context:
  - Context "f(|)" - app ignores closing bracket and only moves caret righter.
  - Context "f(text|)" - new closing bracket is added.

**For multi-carets**

CudaText first looks at contexts of all carets. If at least one caret has "not suitable" context, app does not do the pairing, for all carets. So pairing is performed for all or nothing.

For caret with selection, context is considered as OK. And typed char will enclose the selection for that caret.

## Auto-deletion of pair brackets

BackSpace key supports deletion of both brackets at once. Only for bracket chars listed in the `"bracket_symbols"` option. It is supported when all carets have the 'good situation', ie this (caret is shown by "|"):

```
 (|)
 [|]
 {|}
```

or this, with additional spaces:

```
 (|    )
 [|     ]
 {|      }
```

When all carets have this 'good situation', BackSpace deletes both brackets at once. When at least one caret does not have the 'good situation', BackSpace performs usual deletion of single character on the left.

# Word jump commands

CudaText provides several word-jump commands, see them in the Command Palette by entering "go to word":

- go to word next
- go to word next + select
- go to word next, simple
- go to word next, simple + select
- go to word previous
- go to word previous + select
- go to word previous, simple
- go to word previous, simple + select
- go to word end
- go to word end + select

"Go to word next" vs "Go to word end"?

- "...next" - jumps to the next word start (left word boundary).
- "...end" - jumps to the end of the current word (right word boundary), and after that it jumps to the next word end too.

For example, Windows 7 Notepad performs "...next" on pressing Ctrl+Right, while Sublime Text 3 performs "...end" on pressing Ctrl+Right. To configure Ctrl+Right (and Shift+Ctrl+Right) behaviour, re-assign this hotkey from one command to another - to reassign it, press F9 in the Command Palette dialog.

"Go to word next" vs "Go to word next, simple"?

- "..., simple" command performs simplified jump, it treats all alpha-numerical characters and symbols (#$%^&@ etc) as one group, so it makes single jump over "test@#some!" string.
- "Go to word next" treats alpha-numericals and symbols as different char groups, and stops at the beginning of each group.

Plugin CudaExt provides such related commands:

- Cuda-Ext: Jump: Left into CamelCase/snake_case
- Cuda-Ext: Jump: Right into CamelCase/snake_case

# Sorting and finding duplicate lines

CudaText has two sorting methods.

**Method 1: Plugin "Sort".** It supports Undo for its commands. It works not fast and takes lot of memory on sorting. It cannot sort some huge files, because it reads document contents from Pascal memory buffer to Python memory buffers.

Commands in the menu "Plugins / Sort" and in the Command Palette:

- Sort ascending
- Sort descending
- Sort ascending, ignore case
- Sort descending, ignore case
- Sort dialog... (shows all sorting options in dialog)
- Reverse lines
- Shuffle lines
- Remove duplicate lines
- Remove duplicate lines, but keep blanks
- Remove duplicate lines + origins
- Remove adjacent duplicate lines (ie nearest repeated lines)
- Extract duplicate lines (put duplicate lines to a new document)
- Extract duplicate lines, ignore case
- Extract unique lines
- Remove blank lines
- Remove adjacent blank lines
- Ini file: sort sections and keys
- Ini file: sort sections, but not keys
- Sort e-mail list by domain (lines should be valid email addresses to sort them by domain)

The advantage of "Sort" plugin is that is has additional commands (for duplicate lines, for ini files, for e-mails).

Plugin has config file, you can edit it via menu item "Options / Settings-plugins / Sort". In the section [sort] you can change option `"allow_sort_all_when_none_selected"` to 0 or 1 to disable/enable sorting of entire document, if nothing is selected. If selection exists (single selection), plugin handles only selected lines.

**Method 2: Pascal-based sorting commands**, which are named in the Command Palette like "(without undo) sort...". They clear current Undo (ie user cannot undo sorting operation), but they are optimized for speed and memory. Commands don't read document contents into additional buffers, they sort lines in-place (changing pointers only). So these commands work with any files which CudaText can load.

Commands in the Command Palette are:

- (without undo) sort ascending
- (without undo) sort ascending, ignore case
- (without undo) sort descending
- (without undo) sort descending, ignore case
- (without undo) delete all blank lines
- (without undo) delete adjacent blank lines
- (without undo) delete all duplicate lines
- (without undo) delete all duplicate lines, keep blanks
- (without undo) delete adjacent duplicate lines
- (without undo) reverse lines
- (without undo) shuffle lines

These built-in commands handle only the range of selected lines, if selection exists (only first selection is handled).

# Markers

"Markers" are text positions which are shown with red (color in default theme) triangles below them.
CudaText gives such commands in the Command Palette:

- "markers: drop marker at caret": Adds a marker on current caret position.
- "markers: go to last marker (don't delete)": Moves caret to the last placed marker without deleting it.
- "markers: collect last marker (delete)": Moves caret to the last placed marker and deletes it.
- "markers: remove all": Removes all markers in the current document.
- "markers: swap caret and last marker": Moves caret to the last placed marker, deletes this marker, and adds marker on the previous caret position. Command is to jump to the last marker, second command call jumps back, 3rd command call jumps back, etc.
- "markers: select to last marker": Makes text selection from caret position to the position of last placed marker.
- "markers: delete to last marker": Deletes text from caret position to the position of last placed marker.

Markers are utilized by the Snippets plugin.

![](/_files/Cudatext-markers-html.png)

Snippets plugin finds tab-stops in the inserting snippet text, and places markers for them.
After markers are placed by Snippets plugin, Tab-key works in special way - it runs command "collect last marker", ie it jumps to the next marker ("next" by the order of tab-stop: 1, 2, 3... tab-stop 0 is the last). When user collects all markers by Tab-key, this special mode deactivates and Tab-key works as usual again. Command "markers: remove all" also deactivates that mode.

Note about command "Add next occurrence of selected word". This command finds next occurrence, and adds marker (with underline) for the last added selection. This marker is special: it's intended only for this command, and it's auto-removed on a) "Cancel carets" command, b) any text changing, c) mouse click. The reason for this marker is to support "wrapped" search: command runs "wrapped" search when it reaches the document end.

# Dialog "Save tabs"

Dialog "Save tabs?" shows on CudaText closing, if at least one document is modified and not saved to disk.
Dialog lists all modified file-tabs (usually one file per one file-tab, but it's allowed to have 2 files in a single file-tab). Checkmarks (all checked by default) are used to check/uncheck file-tabs which will be saved on pressing "Save" button. For untitled documents to be saved, program will show "Save as" prompts.
Button "Don't save" closes dialog and program, losing modifications.
Button "Cancel" closes the dialog, but not the program.

CudaText has the option `"ui_reopen_session"`. When it is true, dialog "Save tabs?" shows additional button: "Don't save / Keep in session", which doesn't save disk files, but stores modified documents to active "session" file. Program will read it on start.

Also CudaText gives the command "dialog: save tabs" in the Command Palette. It shows the same dialog, the difference is that buttons do not close the program.

# Hex display of special chars

Editor shows some characters in a "hex form", like "x2000" for character U+2000. For codes below 0x100, hex form is shorter, like "x01" for character U+0001. If single-byte encoding is used (e.g. cp437), then only the short hex form is used. Hex form is rendered with different font color.

![](/_files/Cudatext-hex-chars.png)

Special characters which are always rendered in the hex form (this is not configurable):

- U+0000...U+001F, except Tab-char U+0009
- U+2000...U+200F: white spaces + specials
- U+2028...U+202F: white spaces + specials
- U+2066...U+2069
- U+0085
- U+061C
- U+FEFF

# Tabs features

Control of UI tabs is named ATTabs, and has many features:

- Pseudo-tab "+" at the end. Option `"ui_tab_show_plus"`.
- Scrolling arrows (on the left by default), to scroll tabs when there are lot of them and they don't fit. Thin scrolling indicator auto-appears on the top (default color is red).
- Drop-down arrow (on the right by default), to show menu of all tabs in the current group.
- Tabs can be placed on all 4 sides: top, bottom, left, right. Option `"ui_tab_position"`.

![](/_files/Cudatext-tabs-left_.png)

- Layout of "arrows" is customizable. Option `"ui_tab_button_layout"`. Button "+" is available, to replace "+" pseudo-tab, this button is always visible (pseudo-tab can be scrolled away). Button "x" is available, to close the current tab. Screenshot shows the layout with all possible buttons placed on the left.

![](/_files/Cudatext-tabs-layout.png)

- Tabs can be multi-line. In multi-line mode, tabs-control changes its own height. But this height is limited by 2/3 of the window height. Option `"ui_tab_multiline"`.

![](/_files/Cudatext-tabs-multiline.png)

- Tabs can have fixed or variable width. "Variable width" means that tabs are auto-stretched to fit the longer title. Option `"ui_tab_variable_width"`. Minimal/maximal width of fixed tabs is customizable.

- Tabs can be shaped/bordered, or can be flat. Option `"ui_tab_flat"`. Flat tabs are painted with additional colored underline for the active document.

![](/_files/Cudatext-tabs-flat.png)

- Tabs can be dragged by mouse: inside original group or to another groups (to show another groups use "Split" top menu item). And can be moved to specified group index using tab context menu items "Move tab to group n".
- Program can be used without tabs at all. Options `"ui_tab_show"` and `"ui_tab_disabled"`.

- Tabs can be colored, by calling tab's context menu, and "Set tab color..." menu item. Internally, it calls plugin cuda_palette to choose the color, then color is applied. Plugin dialog has several modes (even simplest mode named "60 colors" is enough). By default, only thin line at the edge of tabs is colored, but you can colorize the entire tab using CudaText option `"ui_tab_fullcolor"`. Coloring is saved to session (tab color is usual property of editor).

![](/_files/Cudatext-tab-colors.png)

- Tabs can have file-type icons, if plugin "Tab Icons" is installed (icons are preinstalled already, they are used by Project Manager). Plugin also allows to assign icons from additional set of 16x16 PNG files.

![](/_files/Cudatext-tab-icons.png)

- Tabs can show "path suffix" when there are several tabs for the same base filename. In the example picture, we have opened files "t.txt" from 3 different folders, and tabs show that folders after a bullet-char. Feature can show "path suffix" for up to 4 folder levels.

![](/_files/Cudatext-tabs-path-suffix.png)

- When too many tabs are opened, so that they don't fit by width/height:
  - the left/right "arrow" icons become working, they scroll the tabs-control;
  - the reddish "scroll marker" appears at the edge of the tab-control. Picture shows 2 windows with the scroll marker: one with single-line tabs, another is with multi-line tabs.

![](/_files/Cudatext-tabs-red-marker.png)

- Tabs can be made "pinned" using tab's context menu item "Pinned". Pinned tab caption renders with a "!" prefix char. Commands "Close all tabs" and "Close other tabs" skip pinned tabs. Closing of a pinned tab shows additional confirmation like "Tab is pinned... Are you sure you want to close it?".

# Activating internet links

CudaText allows to activate internet links (URLs) and e-mails (e-mail can be with the 'mailto:' and without it).
This feature needs that links are automatically underlined in the editor.
After the double-click on an underlined link, editor shows small button over the link
(button with caption "Open link" or "Send e-mail"), and clicking on this temporary button activates the link.

![](/_files/Cudatext-click-link.png)

This works with the default values of 2 options:

- `"links_regex"`: it must include RegEx, which detects and underlines links
- `"mouse_click_links"`: it gives choices:
  - don't activate links by clicks
  - activate by single click
  - activate by double click

# HTML color codes underlining

CudaText can colorize HTML color codes, which have these forms:

- #abc
- #abc0
- #aabbcc
- #aabbcc00
- rgb(100, 200, 100)
- rgba(100, 200, 100, 0.5)
- hsl(0, 100%, 50%)
- hsla(0, 100%, 50%, 0.5)

Two options configure this feature:

- `"underline_color"`: Boolean option to activate the feature. It should be activated only in lexer-specific configs, not in the "user.json" (to avoid additional parsing of text lines in unrelated lexers).
- `"underline_color_size"`: Specifies the size of colored block in the editor area. It can be simple underline below the color code, or a background highlighting. Background highlighting can be in 2 variants: for entire text, for the fragment inside brackets.

Screenshot shows all 3 variants in different CudaText windows:

![](/_files/Cudatext-color-underline.png)

# UI scaling

UI can be scaled by these options:

- `"ui_scale"` (needs suffix for OS): it scales the sizes of UI controls only.
- `"ui_scale_font"` (needs suffix for OS): it scales fonts sizes only (both editor text font and UI font).

Auto-detection of current OS scale is implemented for Windows only.
And you can ignore the Windows scale auto-detection, by setting the above options.

Additional options are:

- `"ui_tab_scale"`: it scales UI-tabs font, independent from other options.
- `"minimap_scale"`: it scales minimap only, independant from other options.
- `"unprinted_symbols_scale"`: it scales graphics rendered for non-printable stuff: spaces, tabs, EOL text markers.

If you scale UI, you may want to scale the icons as well.
But icons are PNG images and cannot be resized, so the solution here is additional icon sets.
In the menu "Plugins / Addons Manager / Install" you will find several categories of icon sets:

- category "sidebartheme" - configured by option `"ui_sidebar_theme"`
- category "toolbartheme" - configured by option `"ui_toolbar_theme"`
- category "codetreeicons" - configured by option `"ui_tree_theme"`
- category "projtoolbaricons" - configured by dialog of Project Manager
- category "filetypeicons" - configured by dialog of Project Manager

# Themed top menu

Top menu (together with some context menus and menu from the "hamburger" icon) can be themed. Only on Windows. This needs the option `"ui_menu_themed":true` (it's `true` by default). When option is on, menu font/background/selection/checkmarks become colored from other CudaText UI theme colors. Also, option `"ui_menu_themed_font_size"` allows to change the font size.

You can also set colors of menu elements directly; dialog "Options / Themes / Settings - theme - ui" provides theme items for this. For example, to set the font-color of the top menu, change the color of element "top menu, font" in the dialog.

![](/_files/Cudatext-menu-colorsetup.png)

By default, elements "top menu, ...." in the dialog have the "none" color (crossed rectangles), it means that actual colors are taken from other UI-theme elements:

- "top menu, font" - falls back to element "tabs, font"
- "top menu, font, hotkey" - falls back to element "top menu, font" and then to element "tabs, font, modified tab"
- "top menu, font, disabled state" - falls back to element "tabs, passive tab border"
- "top menu, BG" - falls back to element "tabs, active tab BG"
- "top menu, BG, selected" - falls back to element "tabs, mouse-over tab BG"

# Margins

CudaText gives 2 options to render vertical lines in specified columns:

- `"margin"`: Integer value, column of "normal margin" vertical line. This margin is used also by the word-wrapping, then `"wrap_mode"` option is 2 or 3. It is also used by CudaExt plugin's action(s) ("Re-wrap lines by margin").
- `"margin_string"`: String of space-separated numbers, it makes vertical lines appear at additional columns.

The plugin "Column Marks" adds more features:

- Commands to set the "normal margin" and/or "additional margins" via prompt dialog. Plugin can save entered value to the user.json config.
- Commands to move the caret though all margin columns (normal + additional), to the left/right.

# Add-ons

## How to disable plugins

If file `"plugin_disabled"` (contents is ignored) exists in the plugin's folder (near install.inf), then plugin will be ignored.

## Entire plugins list

See the [GitHub repository](https://github.com/halfbrained/cudatext_plugins_list)
with the readme and links about almost all published plugins.
You can make Pull-Request there, if needed.

## Kinds of add-ons

- plugins: Extensions with Python code. They add events and/or commands. Commands can be called then via "Plugins" top menu, but only if plugin's install.inf file doesn't hide menu items in "Plugins". In any case, all commands can be called via Command Palette dialog.

- lexers: Syntax highlighting files. For ex, Arduino lexer adds item "Arduino" to the lexer menu. Some addons can add 2 or more lexers, for ex "HTML nnnnnn" addons often add 2 lexers: one is visible in the lexer menu, another one is hidden (it supports embedded blocks).

- linters: Sub-plugins for CudaLint plugin. Each supports some lexer (or several similar lexers). To use them, install CudaLint plugin, open your work file, and call CudaLint commands: it calls appropriate linter and shows colored bookmarks on error/warning lines.

- formatters: Sub-plugins for CudaFormatter plugin. Each supports one or several lexers and can reformat source code for these lexers. Examples: Python ReIndent, JS Sort Imports, AStyle Format.

- tree helpers: Plugins which show Code-Tree structure and/or folding, for some lexers. For the following lexers tree-helpers are built-in (ie written in Pascal): Ini (lite lexer "Ini files ^"), Markdown, MediaWiki, reStructuredText, WikidPad, Textile.

- snippets_ct: Collections of text fragments, for "Snippets" plugin (which is required to use snippets). See details in the [CudaText_plugins#Snippets](CudaText_plugins#Snippets).

- translations: CudaText UI translations. For ex, JP translation changes all menuitems + dialogs to JP language. Dialogs of plugins are not affected.

- plugintranslation: Translation of plugin strings to different languages. This includes translation of strings from Python code, and strings from "install.inf" files.

- themes: UI/syntax themes for the "Options / Themes / Choose theme..." dialog. "UI" themes change colors of CudaText interface. "Syntax" themes change colors of text in syntax highlighted files.

- icons:
  - sidebar themes: Icon sets for the sidebar (vertical row of buttons on the left side).
  - toolbar themes: Icon sets for the main toolbar (horizontal row of buttons on the top).
  - toolbar x icons: Icon sets for plugin "Config Toolbar", for user-added buttons.
  - file type icons: Icon sets for the file list of "Project Manager" plugin. Usually these are repackaged icons for VS Code editor.
  - proj toolbar icons: Icon sets for the toolbar of "Project Manager" plugin.
  - code-tree icons: Icon sets for the Code-Tree (icons are visible in the Code-Tree with some lexers, e.g. C#).

- build systems: Configuration files for different external tools, for the Runner plugin. Runner plugin supports build-systems for Sublime Text 3 (only JSON configs, without support for additional Python codes).

- packages: Packages with possible binary files, which will be unpacked to the CudaText installation folder. For the date 2021.08, these are only Python engines, for CudaText Windows build.

## How to install add-ons offline

Usually users install add-ons online, using "Plugins / Addons Manager / Install" command. But for some users online method is not available. How to install add-ons offline:

- Download all add-ons in one zip file from this SourceForge page: https://sourceforge.net/projects/cudatext/files/addons_all/ . Unpack this zip file to some folder.
- You will find there individual add-ons, like "plugin.xxxx.zip", "lexer.yyyy.zip", "linter.zzzz.zip" etc.
- To install individual add-on, just open its zip file in CudaText "File / Open file" dialog. CudaText will handle zip archive and suggest to install add-on from it.

# Color themes

## Color themes introduction

There are two kinds of themes:

- UI themes, file extension .cuda-theme-ui
- Syntax themes, file extension .cuda-theme-syntax

2 dialogs allow to customize these 2 kinds of themes:

- "Options / Themes / Settings - theme - ui..."
- "Options / Themes / Settings - theme - syntax..."

And 3rd dialog allows to switch the currently active theme:

- "Options / Themes / Choose theme..."

How to use customization dialogs, steps:

- Call dialog: "Options / Themes / Settings - theme - xxxx..."
- For UI themes: customize colors in dialog
- For syntax themes: customize lexer-styles in dialog
- For syntax themes: test theme at least on JavaScript/HTML/CSS/C/Pascal/Ini/Markdown lexers. On what files to test:
  - You can use sample codes in the "Options / Lexers / Lexer properties" dialog.
  - You can use sample files from https://github.com/Alexey-T/lexer_tests/tree/master/test_CudaText_color_themes
- New theme files are saved in the subfolder "data/themes"

Don't configure custom lexer styles in the "Options / Lexers / Lexer properties" dialog, if option `"ui_lexer_themes"` is on (usually it's on), because syntax-theme will override all your colors from that dialog. You can configure colors there, if option is off.

## UI theme items with none-values

The following UI theme items allow "none" values, it means that JSON theme-file stores the empty string for them, and plugin API returns COLOR_NONE value for them.

- EdCarets / 'editor, caret': when "none", caret color is the same as text font color; if not "none", it sets the final caret color
- EdCurLineBg2 / 'editor, current line BG': when "none", it falls back to EdCurLineBg
- EdBlockStapleActive / 'editor, block staples, for caret': when "none", it falls back to EdBlockStaple
- OtherTextFont / 'single-line inputs, font': when "none", it falls back to EdTextFont
- OtherTextBg / 'single-line inputs, BG': when "none", it falls back to EdTextBg
- TabFontActive / 'tabs, font, active tab': when "none", it falls back to TabFont
- TabCloseBg / 'tabs, close button BG': when "none", X-icon background is not painted
- StatusFont / 'statusbar, font': when "none", it falls back to ButtonFont
- StatusBg / 'statusbar, BG': when "none", it falls back to TabBg

And the following items, which colorize the main menu - they are used only on Windows:

- MenuFont / 'top menu, font': when "none", it falls back to TabFont
- MenuFontHotkey / 'top menu, font, hotkey': when "none", it falls back to MenuFont, then to TabFontMod
- MenuFontDisabled / 'top menu, font, disabled state': when "none", it falls back to TabBorderPassive
- MenuBg / 'top menu, BG': when "none", it falls back to TabBg
- MenuSelBg / 'top menu, BG, selected': when "none", it falls back to TabOver

## How to create theme package

- If your theme files need some sort of 'suffix' (e.g. "dark", "light", "alternative"), put these suffixes into round brackets, after space-char, in the filename. For example, name the file "brackets (dark).cuda-theme-ui" instead of "brackets-dark.cuda-theme-ui". This is required by Addons Manager plugin, which will need to find the add-on package for your theme.

- Create such file "install.inf" in UTF-8 encoding (without BOM):

```ini
[info]
title=MyName UI theme (by AuthorName)
type=cudatext-data
subdir=themes
homepage=https://github.com/nnnn/pppp
```

- Make zip file "theme.MyName.zip" with files "MyTheme.cuda-theme-nnnnn" and "install.inf".
- Test zip file: open zip file in CudaText, confirm installation.
- Publish file at forum or https://github.com/Alexey-T/CudaText/issues

## Meaning of UI-theme elements

- "editor, font" - Color of editor font, when no lexer is active. To deactivate lexer in current editor ui-tab: click statusbar cell with lexer name, call item "(none)" in the menu.

- "editor, disabled state, font/BG" - Editor is shown as disabled when Replace dialog runs 'Replace all' action, with option "Confirm on replace" (when the confirmation message is shown, editor is disabled). Too see the "..., font" color applied, deactivate the editor lexer.

- "editor, current line BG, other wrapped parts" - Color is used for long wrapped lines, when options `"show_cur_line":true` and `"show_cur_line_minimal":false`. Color is used for background of non-current wrapped line parts, belonging to the caret's line. By default color is 'none', so program falls back to "current line BG" for other wrapped parts.

- "editor, horizontal folding line" - This line is painted below the folded block, when option `"fold_style":4`, and you fold (collapse) some folding-range (with some lexer active).

- "editor, marked range BG" - Color is shown for marked range. To set marked range e.g. from line 5 to 10, enter in the Console: ```python
ed.set_prop(PROP_MARKED_RANGE, '5,10')
```.

- "editor, markers" - Color of "markers" feature. To see markers, call Command Palette's command "drop marker at caret".

- "editor, minimap, tooltip border" - Border rectangle, painted over a) tooltip which is shown for mouse-over-folded-block with option `"fold_tooltip_show":true`, b) tooltip which is shown for mouse-over-minimap with option `"minimap_tooltip_show":true`.

- "editor, wrapped line indent vert-lines" - Vertical line is painted on the left side of the wrapped part, if you have long wrapped line, and this line begins with e.g. 10 spaces.

- "statusbar alt" - Color is used on alternative statusbar. Too see this statusbar, enter in the Console input field: ```python
msg_status_alt('d'*100, 8)
```.

- "search progressbar" - To see it, call Replace dialog, with RegEx option on, with Confirmation option on (2 options in the Replace dialog), and do the mass replacement of RegEx "." with "www".

- "side-toolbar, button badges font/BG" - Color of text badges. To see a badge on sidebar, write to Console input field: ```python
print("ERROR: aaa")
```. The line "ERROR: aaa" will appear in the Console log, and sidebar will show badge "1", meaning you have 1 error line.

- "listbox, ..." - Colors of Command Palette dialog, Go To dialog, and similar menu-like dialogs.

- "listbox, ..., auto-complete..." - Colors of auto-completion listbox. To see the auto-completion listbox, activate e.g. Pascal lexer, write the incomplete word "Wr" and press Ctrl+Space to call auto-completion. Listbox has 3 columns, 3rd column is shown not for all items.

- "splitters, main" - Color is shown on (vertical) splitter near sidebar and above (horizontal) splitter near bottom panel.

- "splitters, groups" - Color is shown on splitters between groups (vertical and horizontal). To see these splitters, activate e.g. 2 or 3 groups using "Split" top menu item.

## Meaning of syntax-theme elements

- Id: Normal id (identifier) or text.
- Id1: Used for various id kinds, e.g. when id has mixed-casing like "SomeClassName".
- Id2: Used for standard type names like "int"/"bool"/"float" and sometimes for constants like "true"/"false"/"null".
- Id3: Used for CSS measurement units like "px" and class/function modifiers like "public"/"private".
- Id4: Used not often, for some special kinds of identifiers.
- IdKeyword: Used for syntax keywords like "for"/"if"/"class".
- IdVar: Variables, e.g. "$name" in PHP and Bash.
- IdBad: Incorrect/misslepped id.
- String: String literals.
- String2: String literals, used e.g. for RegEx constants.
- String3: String literals, one more kind, rarely used.
- Symbol: Non-word symbols, ie brackets/punctuation/operators.
- Symbol2: Non-word symbols, used when syntax needs another style for e.g. assignment/math operators.
- SymbolBad: Incorrect non-word symbols.
- Comment: Comments.
- Comment2: Comments, used when syntax needs another style of comments, e.g. shebang in Bash.
- CommentDoc: Documentation comments, ie comments which are parsed by special tools.
- Number: Numbers: decimal, hex, octal, binary, floating point.
- Label: Used e.g. in Python for function/class names after "def"/"class". Used for "GoTo labels" if a language supports such a thing.
- Color: Color constants, like #RRGGBB in HTML/CSS.
- IncludeBG#, SectionBG#: Styles which have background color set, and foreground color unset (none). Used to highlight function blocks, sub-lexer blocks, parts of a file, etc.
- BracketBG: Style with background+foreground colors. Used to highlight paired brackets, begin/end keywords, repeat/until keywords (when "dynamic highlighting" option is on) etc.
- CurBlockBG: Style with background color set, foreground color unset. Used to highlight block under caret, when "dynamic highlighting" option is on.
- SeparLine: Frame color for Find/Replace dialog's "Highlight all" ("Hi") results.
- TagBound: HTML tags: angled brackets.
- TagId: HTML tags: tag names.
- TagIdBad: HTML tags: incorrect tag names.
- TagProp: HTML tags: properties/attributes of tags, before "=" char.
- TagPropBad: HTML tags: incorrect props/attributes of tags.
- TagInclude: Tags used for inclusion of sub-lexer blocks. Used e.g. in PHP, "<? ?>".
- LightBG#: Styles with bright background color, and normal foreground. Used e.g. in Diff to highlight deleted (LightBG1) / changed (LightBG2) / added (LightBG3) text blocks. Also used by Git_Status plugin to mark "Git changed" lines on the editor gutter.

# Tech topics

## Encoding detection

Encoding detection works by this pseudo-code:

```
  // Corresponding source code is in repository ATSynEdit, file atstrings_load.inc,
  // procedure DoDetectStreamEncoding and
  // procedure TATStrings.DoLoadFromStream

  if file_has_signature(UTF8) then
    return(UTF8)

  if file_has_signature(UTF32_LE) then
    return(UTF32_LE)

  if file_has_signature(UTF32_BE) then
    return(UTF32_BE)

  if file_has_signature(UTF16_LE) then
    return(UTF16_LE)

  if file_has_signature(UTF16_BE) then
    return(UTF16_BE)

  if file_size > 50M then
    return(UTF8)

  if encoding_saved_to_history_file(enc) then
    // function changes the "enc" param
    return(enc)

  enc = UTF8

  detect = file_detect_utf8_content
  // it can get 3 values:
  //     UTF8_ASCII: only ASCII chars present
  //     UTF8_OK: correct UTF8, non-ASCII, chars present
  //     UTF8_BROKEN: broken UTF8 chars present
  if detect == UTF8_OK then
    return(UTF8)
  if detect == UTF8_BROKEN then
    enc = fallback_encoding // from option "fallback_encoding"

  if file_detect_by_python_standard(detect) then
  // it returns detected encoding in "detect" param
    return(detect)

  if file_detect_by_xml_signature(detect) then
  // it returns detected encoding in "detect" param
    return(detect)

  if file_detect_utf16_content(detect) then
  // it returns detected encoding in "detect" param
    return(detect)

  return(enc)
```

UTF-8 content detection works by first 8K of file.
UTF-16 content detection works by first 5K of file.
If encoding was detected as UTF8, the file loader checks the content again (the entire file size now) for UTF8 chars correctness, and if it finds "not correct UTF8 chars", encoding will be changed to ANSI.

ANSI maps to one of real codepages, it depends on current Windows locale. On non-Windows OS, ANSI maps to cp1252.

What is `"file_detect_by_python_standard"`? It is detection [by this standard](https://docs.python.org/3/reference/lexical_analysis.html#encoding-declarations). Encoding name is searched by RegEx in the first 1-2 lines of file, if they are comment lines. Comments of these kinds are supported: // # ; --. For simplicity, comment chars are skipped, ignoring current lexer, so it works for all files and all lexers.

What is `"file_detect_by_xml_signature"`? It is detection by signature, in the first file line, like this:

```
<?xml version="1.0" encoding="ISO-8859-9"?>
```

## Reduced functionality for big files

CudaText has the following optimizations for big files and huge lines:

- CudaText refuses to load files >500Mb. See the option `"ui_max_size_open":500` (in Mbytes). Program allows to open such files in built-in viewer (without editing).

- Word-wrap mode is automatically turned off, when total lines count in document is huge. See the option `"wrap_enabled_max_lines":60000`. When word-wrap mode is off, editor's work is much faster.

- Program refuses to activate "normal" lexer for big files >2Mb. See the option `"ui_max_size_lexer":2` (in Mbytes). Note that "lite" lexers with suffix "^" are still enabled for big files.

- If file is loaded in "normal" lexer, but count of lines is big, program disables finding of fold-ranges. Syntax coloring works, but folding doesn't work. See the option `"lexer_folding_max_lines"`.

- If file is loaded in "normal" lexer, dynamic highlightings are disabled in big files. See the option `"dynamic_highlight"`.

- For any files, when too many multi-carets are placed, program disables/clears the Undo-information for editing. See the option `"undo_max_carets"`.

## CJK text is rendered bad on huge lines

![](/_files/Cudatext-cjk-len1024.png)

On lines longer than 4K chars, CJK text is rendered not nicely - full-width chars are rendered as half-width chars, so they overlap. This is internal limitation of CudaText. There is no option for this. This is limitation for non-wrapped lines. When you turn word-wrap on, all wrapped parts will be rendered correctly.

Maximal length of this limit can be changed in the source code. Find this line in the file "atsynedit/atsynedit/atstringproc.pas":

  ATEditorMaxFixedArray = 4*1024;

## How to open files in a new window instead of a new tab

Option `"ui_one_instance"` controls it, so change it to 'false' (without quotes, in "user.json").
This option is here for several years already, but people are asking this question again and again (forum, GitHub, Linux sites).
Seems the term "instance" is not known very good, people cannot find this option easily.

## How to compile CudaText

First, install FPC and Lazarus:

- [download FpcUpDeluxe](https://github.com/newpascal/fpcupdeluxe/releases). On Windows, you must unlock .exe file in the Windows Explorer dialog.
- in FpcUpDeluxe, choose FPC last release, install it first.
- in FpcUpDeluxe, choose Lazarus (last release or Git 'main'), install it next.

**Classic way to compile**

- download GitHub repos:
  - https://github.com/bgrabitmap/bgrabitmap (install first)
  - https://github.com/Alexey-T/Python-for-Lazarus
  - https://github.com/Alexey-T/ATFlatControls
  - https://github.com/Alexey-T/EncConv
  - https://github.com/Alexey-T/ATSynEdit (install after ATFlatControls and EncConv)
  - https://github.com/Alexey-T/EControl (install after ATSynEdit)
  - https://github.com/Alexey-T/ATSynEdit_Ex (install after EControl)
  - https://github.com/Alexey-T/ATSynEdit_Cmp
  - https://github.com/Alexey-T/ATBinHex-Lazarus
  - https://github.com/Alexey-T/Emmet-Pascal
  - https://github.com/Alexey-T/CudaText (no package here, only project)

- install .lpk packages into Lazarus (find all .lpk files, open them in IDE, install from Packages dialog)
- in the Lazarus component palette, you should see:
  - "AT Controls" tab: TATButton, TATButtonsToolbar, TATListbox, TATScroll, TATSynEdit, TATLabelLink, TATGauge
  - "Python" tab: several items
- in Lazarus, open "cudatext.lpi" project, compile it

**CudaText_up way to compile**

There is [Linux script CudaText_up](https://github.com/Alexey-T/CudaText_up) - it downloads sources to ~/cudatext_up, then calls Lazarus to compile them. You can use it with FPC cross-compilers, installed from FpcUpDeluxe, script will compile CudaText for any of available platforms. Without cross-compilers, script makes CudaText only for the current platform. It puts result to ~/cudatext_up/bin.

### Linux error on ATSynEdit compiling

You may get this error:

```
atsynedit_adapter_gtk2ime.pas(131,5) Error: (5000) Identifier not found "IM_Context_Set_Cursor_Pos"
```

To avoid this error, open IDE dialog "Tools / Configure 'Build Lazarus'", and there enable the define:

```
WITH_GTK2_IM
```

To enable the define, press the "Edit Defines" button in the dialog, small memo-dialog will open. Write there `"WITH_GTK2_IM"`, press OK, word will appear in the "Configure 'Build Lazarus'" dialog. Place the checkmark near this word. After enabling the define, recompile the IDE: "Tools / Build Lazarus with profile".

![Enable these IDE defines](/_files/Atsynedit_ide_defines.png)

### CudaText_up on Windows

Few tricks are required to build CudaText via CudaText_up. Retrieve https://github.com/Alexey-T/CudaText_up using "git clone". Use Git Bash to run the cudaup.sh:

```
cd /C/Prj/Pas/CudaText_up
./cudaup.sh
```

The command "./cudaup.sh --get" did not succeed from the first attempt, because Git under Windows downloads text files with CRLF line endings, whereas the cudaup.sh expects the files "cudaup.packets" and "cudaup.repos" to have LF line endings. So open these two files in text editor and change the line endings to LF. After that, "./cudaup.sh --get" succeded. Then run

```
./cudaup.sh --lazdir /C/fpcupdeluxe/lazarus --packs
```

specifying the path where FpcUpDeluxe was previously installed.
Finally run

```
./cudaup.sh --lazdir /C/fpcupdeluxe/lazarus --make --os win64
```

where the part "--os win64" was absolutely essential because without it the project tried to be compiled under Linux (that obviously failed on a Windows machine).

## How to install plugins from GitHub

First, you need to know GitHub repository (repo) URL of plugin. For example, https://github.com/kvichans/cuda_find_in_files . If you have plugin already, then you can see this URL in the plugin's install.inf (line "homepage=").

Next, call CudaText menu item "Plugins / Addons Manager / Install from GitHub". Enter URL in the suggested dialog. Addons Manager will install latest version from GitHub. Addons Manager supports all branch names ("master", "main" and others), it will show menu of branch names if there are several branches in the repo. The repo must have correct file "install.inf" in the root, otherwise Addons Manager may not detect the plugin in the repo.

After you entered the URL, Addons Manager shows messagebox:

```
GitHub repository can be cloned (using "git clone") or can be downloaded as zip file.  If you clone, Addons Manager's Update dialog will update add-on using "git pull", which is recommended.
Buttons: Cancel / Download as zip / Clone repo.
```

Better to choose "Clone repo" here, this will allow to update plugin directly from GitHub. Choosing the "Download as zip" is ok, but you cannot update plugin from GitHub, you can update plugin only from the released versions from SF.net.

## How to simply install many add-ons

- In the dialog "File / Open file", you can multi-select files in list - with Ctrl+click (on Windows) or Shift+arrows.
- Use command "Plugins / Addons Manager / Download all", which saves all addons zip files to some folder. When done, install many addons from this folder using "File / Open file" multi-selection.
- There is [this page](https://sourceforge.net/projects/cudatext/files/addons_all/) with zipped collection of all addons, but it is updated not often.

## How to make translation

Translation template file is in the folder "data/lang".
The template file cannot be activated from "Options / Translations".
How to prepare the translation zip package:

- make the file "nn_NN.ini" (UTF-8 with BOM)
- use standard locale names in filename, e.g. ru_RU pt_PT ja_JP (this is needed for plugins which use Python translation API)
- write your contacts in the first commented lines. Comments must begin with ";" at line start. Also you can add other comments.
- to set accelerator-chars for menus/dialogs, use "&" char (e.g. "Open &file"). If needed "&" char as is, duplicate it as "&&".
- note: Linux Ubuntu font is about 1.3 times wider, than on Windows

- make the file "install.inf" with such text:

```ini
[info]
title=LangName translation (by AuthorName)
type=cudatext-data
subdir=lang
```

- make the zip file "translation.nn_NN.zip", it must contain files nn_NN.ini, install.inf
- test this zip file: open it in CudaText via "File / Open", and check it's installed
- publish this zip file on CudaText forum or GitHub issues https://github.com/Alexey-T/CudaText/issues ; or you can make pull request to https://github.com/CudaText-addons/CudaText-translations
- if package is OK, it will be at SourceForge downloads, and in Addons Manager

## How to make translation of Plugins menu

CudaText supports translation of Plugins menu items. For example, you have plugin with module cuda_nnn, which has "install.inf" with such menu items:

```ini
[item1]
...
caption=MyPlugin\ItemOne
...
[item2]
...
caption=MyPlugin\SubMenu\ItemTwo
...
```

Then you need to create files like "ru_RU.ini" in the folder "data/langmenu/cuda_nnn". Create folder "langmenu" inside "data" if it's absent. Files must be in UTF-8 no BOM encoding. They must have section "menu". All items in the ini-file are optional.

```ini
[menu]
MyPlugin=local name
ItemOne=local name of item
ItemTwo=local name of item
SubMenu=local name of menu
```

To distribute those translation(s), make zip file like "langmenu.MyPlugin.zip", which must have "install.inf" and folder `"cuda_nnn"` (you can put more folders, for several plugins, if you want so). "install.inf" contents:

```ini
[info]
title=Translation of menu items of MyPlugin
type=cudatext-data
subdir=langmenu
```

Look at example ZIP packages [at SourceForge page](https://sourceforge.net/projects/cudatext/files/addons/plugintranslation/).

## How to copy word under caret to clipboard

A1: Install "Macros" plugin. In its dialog start recording a macro, and call these commands using "Command Palette":

- command "selection: select words at carets"
- command "clipboard: copy"
- command "selection: cancel selection"

Then assign a hotkey to this macro (in the "Command Palette", find your new macro and press F9).

A2: Plugin "CudaExt" has commands:

- plugin: CudaExt: Copy word or [expression] or 'expression' without selection
- plugin: CudaExt: Replace word or [expression] or 'expression' with clip

It's good to use these commands with hotkeys Alt+Left and Alt+Right (assign it in the "Command Palette").

## Linux: In Qt5 version, text is shifting on selection

Q1: After some typing, the caret get unaligned with the text. It sort of creeps into the text, making it both tricky to read and tricky to edit.

Q2: When I select text that is inside a string literal (for example), the beginning of the selection gets a space before it, shifting the selected text to the right. As I select more the text continues to squish around.

A: That's the issue specific to (Linux) Qt5 version. It's fixable by the option `"renderer_tweaks__linux"`, its default value is:

    "renderer_tweaks__linux": "ws",

Description of this option in the default config:

    //Value is a string of several chars:
    //  if 'w' in value: Use simplified calculation of average character width.
    //                   On Windows, 'w' is good.
    //                   On macOS, 'w' is bad.
    //                   On GTK2, 'w' is not needed.
    //                   On Qt5, 'w' gives various results, it depends on Desktop Environment.
    //  if 'o' in value: Calculate 'offsets' for individual characters, ie use slower API to render.
    //                   On Windows, 'offsets' don't decrease rendering speed.
    //                   On macOS, 'offsets' decrease (2x) rendering speed.
    //                   On GTK2 and Qt5, 'offsets' decrease rendering speed.

Try this:

- Remove "w" char from this option, ie

    "renderer_tweaks__linux" : "s",

- Add "o" char to this option, ie

    "renderer_tweaks__linux" : "wso",

Do it in the user.json config, of course.
Then restart the editor.

On macOS, changing the option `"renderer_tweaks__mac"` is usually not needed - default value works good. But in Qt5 version, CudaText cannot detect Desktop Environment settings, so default value is wrong sometimes.

## Linux: How to reinstall missed files

Sometimes it's needed to reinstall missed files, e.g. when you have deleted some lexers from "Lexer library" dialog.
Simple re-run of .deb installer works, but it will not reinstall deleted data-files. Why? App has copy of its data-files in ~/.config/cudatext (see the topic about location of data+settings dirs). Binary (not deb installer!) makes this copy - only when binary version is not equal to the version stored to settings/packages.ini, "app" section. After you delete that "app" section, and run the binary (not deb installer), binary will refresh files from /usr/share/... to ~/.config/cudatext/...

## Linux: Difference between gtk2/qt5 versions

Versions for gtk2/qt5/etc are compiled for different widget-sets, all functions are the same.

- Different widget-sets make different look of native UI controls (e.g. buttons - but only native buttons, note that Find/Replace dialog has not native buttons), native scrollbars, native File-Open/Save dialogs.
- Different widget-sets need different value of "ui_buffered*" option. So one value of `"ui_buffered__linux"` is OK for gtk2, while may be worse for qt5.

So far, different widget-sets are supported for Linux only.

## Linux: Keyboard input problems

1) Keyboard input is duplicated.

This is known problem, related to some Input Methods (IM) in Linux.
To see what is your active IM, open Terminal and enter:

```
echo $GTK_IM_MODULE
```

Known IMs with problems: scim, xim.
To fix: change IM from e.g. "XIM" to "none" in the Language Support settings, then chars should not duplicate.

2) Keyboard input misses accent chars.

On some systems, national keyboards (e.g. French) may miss entering of accent chars.
This can be solved by changing the Input Method (IM) in the system.
[See here](https://forum.endeavouros.com/t/ibus-and-qt-applications/15125) for example.

In short:

- Install "ibus" package
- In the OS environment file, set 2 variables (for 2 builds of CudaText, gtk2 and qt5):
  - GTK_IM_MODULE=ibus
  - QT_IM_MODULE=ibus

## Unix: Program takes 25 seconds to start

Q1: CudaText takes exactly 25 seconds to start-up. (In fact a few ms more than that).
I am sure the problem is at my end, but cannot place it. It is waiting for something and is timing out.

Q2: On Debian 12 with Mate desktop I got an empty window and it would have content only after I moved the mouse: even if I waited more then 3 minutes without moving the mouse or pressing a key, the content would appear just after moving the mouse.

A: Setting the following environment variable solves the issue:

```
IBUS_USE_PORTAL="1"
```

## Unix: Program takes 60 seconds to start

Q: When I open any Lazarus/GTK2 application, I get a blank window that will timeout after 60 sec and the application will appear then. If I kill this blank window, the application lauches directly and the CRITICAL output resulting from my kill is always the same:

    (app_name:1299276): Gtk-CRITICAL **: 19:03:24.607: IA__gtk_widget_hide: assertion 'GTK_IS_WIDGET (widget)' failed
    (app_name:1299276): Gtk-CRITICAL **: 19:03:24.607: IA__gtk_widget_destroy: assertion 'GTK_IS_WIDGET (widget)' failed

If I wait for the timeout there is no output and everything works fine.
This issue appeared to me when I tried to use CudaText.

A: Start the application with "-disableaccurateframe" parameter.

## Linux: Installation

**deb package.** To support .deb package installation, program performs copying of its files, from .deb installation folder to the settings folder. Ie, when binary "cudatext" (it can be in any folder, e.g. in /usr/bin) starts, it checks, if "data/lexlib" exists near the binary, and if not, it copies folders "py", "data", "settings\_default" from .deb installation folder to "~/.config/cudatext" (default location of settings, it can be changed by command line option). Program does this not always, it reads the "settings/packages.ini", and checks there [app] "ver" value. If value not equals to the binary's hardcoded version, program does that copying. So copying occurs once, after .deb package was upgraded.

**xz package.** It is intended that user just unpacks this archive, to subdirectory of home-directory, and then runs binary "cudatext" from there.
This is simpler way. But additional way is also possible - you can "install" the program, so that "cudatext" will be runnable from Terminal. The "installation" is:

- unpack CudaText .xz archive to some temp folder
- copy file "cudatext" to /usr/bin
- copy folders "py", "data", "settings\_default" to "~/.config/cudatext"
- delete mentioned temp folder

When you run "cudatext" (from /usr/bin), settings folder "~/.config/cudatext/settings" will be created automatically.

Note, that you must download proper package for the proper architecture (x64, ARM, AArch64) and proper OS. Sometimes users download Solaris package on Linux, so "cudatext" file cannot be run.

## Linux: Arch Linux packages

The GTK2 and Qt5 binaries can also be installed via the AUR if you are on an Arch Linux based system:

- https://aur.archlinux.org/packages/cudatext-gtk2-bin/
- https://aur.archlinux.org/packages/cudatext-qt5-bin/

## Linux: Qt5 and Qt6 builds

**Qt5**

For Linux Qt5 version, library libQt5Pas is required, release 1.2.15 or newer.
Get it from [releases on this page](https://github.com/davidbannon/libqt5pas/releases).

Page contains 2 packages: libqt5pas and libqt5pas-dev, you only need first of them (2nd one is required if you want to compile the app).

In the GutHub page, press the link like "Show all 22 asserts" and there you will see files:

- libqt5pas1_2.15-1_amd64.deb - deb package.
- libqt5pas_1_2_15-1_amd64.tar.gz - compressed .so files. You can put .so files near the binary "cudatext" and run the editor with such command:

```
LD_LIBRARY_PATH=. ./cudatext
```

Some package managers have Qt5Pas package. On Ubuntu: "libqt5pas-dev", on Manjaro: "qt5pas". At the end of 2023 year, these packages are outdated. CudaText crashes with them on closing file-save dialog, with error in Terminal:

```
symbol lookup error: /home/user/cudatext/cudatext: undefined symbol: QTimer_singleShot3
```

**Qt6**

For Linux Qt6 version, library libQt6Pas is required, release 6.2.2 or newer.
Get it from [releases on this page](https://github.com/davidbannon/libqt6pas/releases).

Page contains 2 packages: libqt6pas6 and libqt6pas6-dev, you only need first of them (2nd one is required if you want to compile the app).

## Linux: Fedora packages

To install CudaText on Fedora Linux, make sure you have the DNF core plugins installed on your system.
Then, run this command:

```
dnf copr enable -y zliced13/YACR
```

Afterwards, you can finally install CudaText with this command:

```
dnf install -y cudatext
```

In this command, replace package name "cudatext" with one of available names:

- cudatext-gtk2
- cudatext-gtk2-aarch64
- cudatext-qt5
- cudatext-qt5-aarch64
- cudatext-qt6
- cudatext (copy of cudatext-qt6)
- cudatext-aarch64 (copy of cudatext-qt5-aarch64)

The \*.spec files for all of these packages:
https://github.com/kris3713/YACR/tree/master/packages/cudatext

## Linux: App cannot run with GLIBC error

Some Linux distros may show such error:

```
./cudatext: /lib64/libc.so.6: version `GLIBC_2.34' not found (required by ./cudatext)
```

This is reported for CudaText builds made by author on 2nd PC with newer GLIBC version. If app was compiled with newer GLIBC, OS with older GLIBC cannot run the app.

To 'fix' this, install FreePascal/Lazarus and compile CudaText from sources on your PC. Better use fpcUpDeluxe tool, which allows 2-clicks installation of FreePascal with Lazarus.

## FreeBSD: App cannot run

If you run app in Terminal, you'll see an error about missing .so file. Reason of this error: FreeBSD version was compiled on Linux with different .so files. To fix error, run command in Terminal:

```
$ sudo ln -s /usr/local/lib/libiconv.so.2 /usr/local/lib/libiconv.so.3
```

## macOS: App cannot run

There is known issue, when macOS AArch64 version (ie ARM 64-bit version) cannot be run.
The following command clears the extended attributes from the bundle, and it can be run:

```
xattr -cr /Applications/CudaText.app/
```

(Adjust the file path, if you put the application bundle to a different place.)

Also note, that our application bundle is not digitally signed.
So to run it (the first time you do it), you should right-click the application bundle, and choose "Open" menu item, and confirm that you trust the vendor.

## Can app save files to system directories

Under Windows OS, app runs XCOPY command to save files to write-protected folders. XCOPY runs with elevated priviledges. Note: to save for example 'hosts' file on Windows 64-bit, you must use 64-bit version of CudaText.

Under Linux OS (but not under *BSD/Solaris), CudaText can save files even to system write-protected folders. It runs "pkexec" program for this purpose, and "pkexec" shows GUI confirmation to get admin rights. "pkexec" runs "/bin/cp" to copy file from temp folder to the write-protected folder.

For example, open some file from write-protected folder on Linux. CudaText detects file permissions, so it should open file in read-only mode. Then, from "Command Palette", call "toggle read-only mode". Then you can edit the file. Edit it and save it - CudaText will try to save it via "pkexec".

## How to select extra symbols by double-click

Some languages consider special symbols as word-chars. For example, in PHP, "$" symbol is part of a variable name, so double-click should select "$" together with other word-chars. Follow these steps to add extra symbols (e.g. "$") to word-chars.

- Open new file-tab, activate your lexer (click the lexer cell in the statusbar).
- Call menu item "Plugins / Options Editor Lite".
- In the "Options Editor Lite" dialog:
  - Focus listbox item of the option `"nonword_chars"`, read description about this option in the bottom.
  - Click the combobox field near "Scope", and choose dropdown item "Lexer: LexerName". It is needed for option to go to the lexer-specific config.
  - Edit the value of the option `"nonword_chars"`.
  - Press Enter-key in the input field, to apply the option (lexer-specific option).
- Close "Options Editor Lite" by "OK" button.

What does this procedure do? It creates/modifies file "settings/lexer LexerName.json" to be like this:

```json
{
  "nonword_chars": "-+*=/\\()[]{}<>\"'.,:;~?!@#%^&|`"
}
```

## How to upgrade but keep all the settings

- Q: CudaText for Windows. How can I upgrade but keep all the settings the way I have configured them - including themes, icon sets, etc (basic settings I could just copy the settings file over - but I'm not sure what to do for the icons and the rest...)

- A: Copy all files from the zip package, overwriting old files. All user settings are located in "settings" (which is absent in the zip package) and "data" (in different files). If you did not modify CudaText preinstalled files, you will not loose any settings.

## How to customize top menu and context menu

See the page [CudaText_plugins#Configure_Menu](CudaText_plugins#Configure_Menu).

## How to help the author to reproduce a bug

Bugs are often cannot be reproduced on author's PC because of different "user config", "lexer-specific configs", plugins configs.
To help the author, make the ZIP file with CudaText folder, add your test file(s) there too, and send this ZIP to e-mail support(@)uvviewsoft.com .

What CudaText folder to pack?

- On Windows: the folder where you copied the program. Exclude files EXE DLL PYD ZIP from ZIP.
- On macOS: ~/Library/Application Support/CudaText.
- On Linux, other Unixes: ~/.config/cudatext, or $XDG_CONFIG_HOME/cudatext if this OS variable is set.

Make the bug reproducible on your CudaText folder on your test file(s). Put your test file(s) in ZIP too. If needed to reproduce the bug, create the [session](#Sessions) using Session Manager plugin (bug may be visible only with some session). Put session file in ZIP too (usually it's already in the "settings" subfolder).

## Behaviour of column selection

CudaText gives two modes of column selection, which have differences when you select over wrapped lines, or lines with full-width characters. This is controlled by the option `"carets_primitive_column_sel"`.

- Value "true": "pritimive mode" which behaves much like Sublime Text. In this mode editor places multi-selections over visual rectangle of characters. In this mode, one line can have 6 chars selected, and another line can have 8 chars selected. This depends on visual positions of chars in those lines.

- Value "false": in this mode, all affected lines have the same number of selected chars. But when full-width chars (e.g. CJK) are present in text, selection may look weird. Here is an example picture where starting lines are ASCII and ending lines have full-width chars.

![](/_files/Cudatext-column-sel-cjk.png)

It is not a bug. In this example, user selected column block from column 7 (at line 1) until column 20 (at line 6), so column block takes columns 7...20 from all lines. On first ASCII lines, columns 7...20 take different visual area, than columns on last lines. When you copy/paste that block to another program, block may look differently. But that block contains equal number of chars on each line.

Even more weird look happens when user selects column block over word-wrapped lines.

![](/_files/Cudatext-column-sel-weird.png)

Here is the program's logic in all these cases (with full-width characters and with word-wrapped lines). Program calculates (line1, column1) text position of column block left-top edge. Then program calculates (line2, column2) text position of column block right-bottom edge. Then program selects characters in range column1...column2 in all those affected lines line1...line2. And this program logic produces so weird look in word-wrapped mode.

## How to replace from/to text containing line-breaks

There are several ways to perform it:

1. The simplest way: set multi-line mode in the Find/Replace dialog, using "+" button. Input fields will become tall and multi-line. To enter line-breaks there, press Ctrl+Enter.

2. Use plugin CudaExt:

- Select fragment in editor (can contain line-breaks), "what to replace" .
- Copy to clipboard the fragment (can contain line-breaks), which will be "replacement".
- Call command in CudaExt plugin: "Replace all occurrences of selected string with clipbrd".

3. Search for selected editor text (can contain line-breaks) using command "find current selection, next".

4. Copy fragment (can contain line-breaks) which you need to find, to clipboard. Call command in CudaExt plugin: "Find clipbrd: next".

## How to create macros and call them via toolbar

Q: I've used Boxer Editor for over a decade. Its strength is you can create macros that can be assigned to buttons that you can place onto the toolbar. I don’t know of any other text editors that can do that. ?

This can be done in CudaText like this:

- Install plugin "Macros". Restart CudaText.
- Use new menu "Macros" in the top menu, to record some macro(s). This will create command(s) "plugin: Macros: ..." in the Command Palette.
- Install plugin "Config Toolbar".
- Call config dialog via "Plugins / Config Toolbar / Configure buttons". In that dialog, add a button. In the button properties, choose your recorded macro command ("Choose command" button). This will add toolbar button for your macro. Customize this button as you wish (any icon, caption, tooltip).

## How command "Paste and indent" works

Command "Edit / Paste and indent" should mimic the Sublime Text command with the same name. How it works? For single line clipboard text, it does the same as usual "Paste".
For multi-line clipboard text (let's name it "block"), it aligns all lines of the "block", so that lines 2,3,4,... of the "block" will have the same indentation as the first "block" line. If lines had different indents in the clipboard, **relative indents** will be kept.

Example: clipboard "block" is:

```
aaaaaaaaaaaaaaaa
aaaaaaaaaaaaaaaa
  bbbbbbbbbbbbbb
  bbbbbbbbbbbbbb
    cccccccccccc
    cccccccccccc
dddddddddddddddd
```

And caret ("|" symbol) is located here:

          some file text
          some file text
          |

"Paste and indent" with such caret position will give this:

          some file text
          some file text
          aaaaaaaaaaaaaaaa
          aaaaaaaaaaaaaaaa
            bbbbbbbbbbbbbb
            bbbbbbbbbbbbbb
              cccccccccccc
              cccccccccccc
          dddddddddddddddd

## Why XML document is not fully highlighted by XML lexer

Sometimes, you can see the poor syntax highlighting in XML documents.
It is poorer than the "normal" highlighting in the "Lexer properties" dialog.

What is the reason? The reason is the blocking option

```json
"lexer_folding_max_lines": 10000
```

You load the big XML document, with line count > 10k, and option blocks the "folding" in this document. It causes the lexer to miss folding ranges, and part of the syntax highlight depends on that (the angled brackets are still highlighted). You need to adjust that option to a bigger value.

Also note that CudaText has the "lite" lexer "XML ^", which is activated for too big XML files. The blocking option is:

```json
"ui_max_size_lexer": 2
```

With the active "lite" lexer (when statusbar shows "XML ^"), syntax highlight is also not very rich, and there is no folding.

## How to check the rendering speed

There is hidden option in user.json:

```json
"log_timing": true
```

It shows the additional label in the editor corner, with red font. Label shows the time of the last rendered frame in milliseconds. Label also shows the counter of rendered frames, so developers can check if editor does redundant repaints. Label also shows 3 moving graphs:

- red color: total time of rendering
- blue color: time spent on TextOut/ExtTextOut Lazarus API
- green color: time spent on minimap rendering

For text editing commands (e.g. typing of text), counter may increase by 3 on each command. Why? 3rd repaint is from `"bracket_highlight":true` (occurs in IdleTimer after a small delay), 2nd repaint is from lexer parser - parser makes the repaint when full document is parsed or the current screen is parsed. 1st repaint is the main immediate repaint.

For caret moving commands, counter may increase by 2 on each command. 2nd repaint is from `"bracket_highlight":true`. 2nd repaint may occur also from the auto-showing of the horizontal scrollbar.

## How to force file saving to append extension .cfg to filename

Q:  I'm looking for a way for newly created files to be auto-saved with a predefined extension. In my case, it is ".cfg". When I open a new blank tab and then "Save As", I want my file to be saved with a specific extension type, if I write it out in the textbox. As an example, I could write out "Test-File-001.json" and the file would be named like this. If I DON'T specify an extension type I want the file extension to automatically be ".cfg". In this second use-case, I would simply write out "Test-File-001" (without an extension type) and CudaText would save my file as "Test-File-001.cfg".

A: This can be solved with an fake lexer. Create file "Cfg.lcf" in the folder "data/lexlib" with such contents:

```
object SyntAnal21: TLibSyntAnalyzer
  Extentions = 'cfg'
  LexerName = 'Cfg'
end
```

Then set the option in user.json:
```json
   "newdoc_lexer": "Cfg",
```

## Windows: Auto-completion doesn't work on Chinese system

Some users have a problem activating auto-completion by Ctrl+Space (default hotkey) on CJK systems.

Grok AI knows the reason: The reason Ctrl+Space doesn't trigger auto-completion in CudaText (when editing an HTML file) while Microsoft Pinyin IME is active is a classic and very annoying conflict that's existed in Windows for many years.
When the Microsoft Pinyin IME (the default Chinese input method for Simplified Chinese) is active (i.e. the input mode shows Chinese/中), Windows steals the Ctrl+Space keystroke at a very low system level and uses it as the default hotkey to toggle between Chinese and English input modes (中 ↔ 英 / A).
This happens before the keystroke ever reaches CudaText → CudaText never sees Ctrl+Space → auto-completion (which uses Ctrl+Space by default) doesn't open.

**Quick summary — why this happens especially often with Chinese users**

- Many editors/IDEs use Ctrl+Space for completion (VS Code, IntelliJ, Eclipse, CudaText, etc.)
- Microsoft kept Ctrl+Space as default toggle for Chinese IME for historical compatibility.
- Even if you disable or change the hotkey in Language Settings → Advanced keyboard settings, it often silently reverts or doesn't fully apply (very well-known Windows bug).

**How to solve it (most reliable methods in 2025–2026)**

Pick one (usually the first or second works best):

1. **Best quick fix** — just switch IME to English mode before using completion

While Microsoft Pinyin is active, press Shift (single press) or Ctrl+Shift
→ IME switches to English (shows A/英)
→ Ctrl+Space in CudaText starts working normally again.

2. **Disable "old version" compatibility mode** (surprisingly fixes it for many people in recent Windows versions)

Settings → Time & Language → Language & region → Chinese → Options → Microsoft Pinyin → General
→ Turn OFF the option "Use previous version of Microsoft Pinyin".

Many users report that this alone makes Ctrl+Space stop being stolen.

3. **Change or disable the toggle hotkey** (the official way, but often unreliable)

Settings → Time & Language → Typing → Advanced keyboard settings → Input language hot keys
→ Change "Between input languages" or "Chinese (Simplified, China) - Microsoft Pinyin" toggle
→ Set it to something else (e.g. Ctrl+Shift+Z or none)
→ Log out and log back in (very important — changes usually don't apply immediately).

## Windows: Substitute another font for missing font characters

In many fonts, many Unicode characters are missing. This gives problem on Windows 10/11: these characters will be omitted in the rendered result, because CudaText uses GDI rendering system.

But solution for Windows 10/11 exists. User can specify "fallback" fonts. Run "regedit.exe", navigate to the registry folder:

```
HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows NT\CurrentVersion\FontLink\SystemLink
```

and modify the key there. For example, if you miss CJK chars, and you use font "Consolas", create registry key "Consolas", and set fallback for it:

```
msyh.ttc,Microsoft YaHei UI
```

This way, when font "Consolas" renders missing words, it fallbacks to "Microsoft Yahei" font.

Full info about this registry feature:
https://learn.microsoft.com/en-us/globalization/fonts-layout/fonts

# Troubleshooting the Windows shell extension for CudaText

There may be rare cases where CudaText's menu item shows up in Windows Explorer context menu but the entry's icon is missing and an error message states that the provided file name was not found.

## File sets information

If you download a 32 bit version of CudaText, you will notice that there are two sets of files belonging to the shell extension.

Set 1 consists of these files:

- CudaText_shell32.dll
- install_shell32.cmd
- uninstall_shell32.cmd

Set 2 consists of these files:

- CudaText_shell64.dll
- install_shell64.cmd
- uninstall_shell64.cmd

Since 32 bit versions of CudaText can be run on both 32 bit and 64 bit versions of Windows, two sets of files are needed. Use set 1 if you run CudaText on a 32 bit version and set 2 if you run it on a 64 bit version of Windows.

The download package of CudaText 64 bit contains only set 2 since this version can only be run on a 64 bit version of Windows.

**Please note:** It is *not* possible to install the 32 bit version of the shell extension on 64 bit Windows or vice versa.

## Common information

The context menu item works for all types of files, folders, disk drives, desktop links to these items, the desktop background and the background of an Explorer window showing a folder's content. Other kinds of right-clicked items don't show the context menu item.

The context menu entry's icon is extracted from the file "cudatext.exe", the absence of the icon indicates that "cudatext.exe" wasn't found by the shell extension. That's also the reason for the error message mentioned above.

## Fixing installation error

**Please note:** In the following only the 64 bit version of the shell extension running on 64 bit Windows is dealt with. If you want to install the 32 bit shell extension on 32 bit Windows you have to select the appropriate file names.

In case a suitable item has been right-clicked and the icon is missing from the context menu item, it is possible to install the shell extension manually. To do that please follow the steps below.

At first ensure that all the files

- cudatext.exe
- CudaText_shell64.dll
- install_shell64.cmd
- uninstall_shell64.cmd

are stored in the same folder.

Start a Windows console with administrative permissions. If you don't know how to do that search the internet to learn it.

Use the "CD" command to navigate to the folder where the above files are stored (it should be your CudaText folder). You should end up with a command prompt that looks for example like this:

```
C:\cudatext>
```

Type the following command into your console window and hit Enter:

```
regsvr32 /u "<Path-to-CudaText-folder>\cudatext_shell64.dll"
```

This uninstalls the failing shell extension. You should see a confirmation message that indicates a successful deregistration of the DLL.

Close all programs and log off or restart Windows. Login in again and ensure that the CudaText context menu item has disappeared.

Start a Windows console with administrative permissions again and use the "CD" command to navigate to your CudaText folder (the folder where the above files are stored).

Type the following command into your console window and hit Enter:

```
regsvr32 "<Path-to-CudaText-folder>\cudatext_shell64.dll"
```

You should see a confirmation message that indicates a successful registration of the DLL. Check the Explorer context menu to see if there is a CudaText menu item that has an icon. Right click for example a \*.txt file and select "Open with CudaText" from the context menu.

# Windows: Crash and hang backup

CudaText automatically creates a backup copy of the file you are currently editing if the program crashes or hangs on Windows. The backup contains every keystroke up to the moment of the crash — nothing is lost.

**Where backups are saved:**

- For files that have a name on disk: next to the original file, with a timestamp appended. Example: "myfile.txt.20260719_130455.bak".
- For untitled tabs (File → New): inside the `"crash_backup"` subfolder of CudaText's settings directory, named like "untitled3_tab_recovered_20260719_130455.bak". If the settings folder is not writable, the backup falls back to the system temp folder.

**When a backup is created:**

- On any unhandled exception (access violation, stack overflow, illegal instruction, divide by zero, etc.) on any thread — main thread, parser thread, or plugin thread.
- When the main thread hangs for more than 7 seconds.

**Hang recovery:** If CudaText recovers from a hang on its own (the main thread unblocks), the hang backup is automatically deleted because you didn't actually lose any data. Only crashes leave a permanent backup.

**Diagnostic log:** A log of crash/hang events is written to "crash_backup\cudatext_crash_backup.log" in the settings directory. Each line is timestamped. This is useful for diagnosing recurring crashes — open it after a crash to see the exception code and the backup file path.
