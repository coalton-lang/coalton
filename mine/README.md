# mine: a Coalton and Common Lisp IDE

`mine` is a full-featured, TUI-based IDE for Coalton and Common Lisp. Inspired by QBASIC and Borland's Turbo products, it provides an all-in-one compiler/editor/debugger experience that is suitable for beginners and experts alike.

> [!CAUTION]
> `mine` is alpha-quality software. It has not been extensively tested by real users doing real work. Your data may get lost or corrupted. Please make sure to save often and make backups. `mine` has only been tested on relatively modern terminals with true color support, Unicode fonts, etc. Make sure your terminal is configured to accept `Alt` as a modifier key.

## Features

- "Just Works" application based on a single core binary that just depends on `libc` & co.
- Cross-platform on Windows, Mac, and Linux
- Common Lisp (via Miser) and Coalton built-in
- Interactive 2D graphics in both languages
- Syntax highlighting and tab completion
- Support for interactive development with a REPL
- Structural editing and canonical indentation
- Native support for projects via ASDF
- Native interactive Lisp debugger
- Jump-to-definition (also known as "`M-.`")
- Function type and parameter list hints
- Build-executable feature with automatic tree-shaking
- Driven by either a mouse or keyboard or both with standard keybindings like Ctrl+c and Ctrl+v
- Written entirely in Coalton and Lisp!

There are also anti-features:

- No ads, no telemetry
- No plugins, themes, extensions
- No support for other languages
- No Git integration, no AI
- Not Emacs

## Downloading, installing, and running mine

`mine` can be downloaded from the [GitHub releases page](https://github.com/coalton-lang/coalton/releases).

**Windows**: Download the `mine-app` installer and run it. This will install the `mine` application onto your computer.

**Mac**: Download the `mine-app` dmg file, open it, and install `mine` into your Applications folder.

**Linux**: Download `mine-core`, unzip it, and put `mine` somewhere your PATH can see.

> [!NOTE]
> `mine-app` bundles raylib. If you prefer your own terminal or use SSH, `mine-core` is available on all three platforms. Keep its raylib library beside `mine` for graphics. The editor, REPL, and non-graphics builds work without raylib or a display.

Once installed, open `mine` and proceed to **F6:Site > Setup Wizard** to get setup!

> [!IMPORTANT]
> We really recommend running F6:Site > Setup Wizard before proceeding!

Quit `mine` with **F1:mine > Quit** menu or press **Ctrl+q**.
Open **F1:mine > About** to see the Mine and Miser versions.

## Layout of `mine`

`mine` has a fixed layout:

- The **Open Files** pane: lists the current open files. It automatically collapses when editing. Switch to it with Ctrl+t; the status bar shows its shortcuts while the list is focused. Press Ctrl+w to close the current file directly.
- The **Project Tree**: lists your project's `.asd` file and all of the files it names. You can open files from this tree.
- The **Editor** pane: where you do all your editing. Switch to it with Ctrl+e. Enter uses the file's first line ending (LF or CRLF), or LF if there isn't one yet.
- The **REPL** pane: where you interact with your program. Switch to it with Ctrl+r.
- The **Status Line**: shows recent actions, as well as context-sensitive information about your program.

With the runtime connected, place the cursor inside a call in the editor or REPL to see its Coalton type or Common Lisp parameter list. Long signatures scroll back and forth while the operator name stays put. Common Lisp hints omit defaults and supplied-p variables and show the keyword you pass, without the colon: `((:size n) 10 size-p)` appears as `size` after `&key`.

Everything is clickable with your mouse, or accessible with keyboard shortcuts.

On macOS, **Command+X/C/V** work like **Ctrl+X/C/V** in `mine-app`. In another terminal, Command shortcuts work if the terminal forwards them via the Kitty keyboard protocol; otherwise, use Ctrl.

## Workflows

> [!TIP]
> Since `mine` is a relatively simple program, there aren't a lot of things to know about it operating it. Look at F1:mine > Help for a list of all of the keybindings.

The biggest difference between `mine` and conventional IDEs is an idea we call "beaming". Your program, whether your whole project or just an individual function, can be beamed to the REPL. That means making that component available to the REPL for immediate testing and use. This gives an entirely new *interactive* and *incremental* development workflow that looks something like:

1. Open files of interest. Or make a new one. Write some code.
2. Open a REPL with F4:REPL > Show/Maximize, or Ctrl+r. Flip between the REPL and editor with Ctrl+r and Ctrl+e.
3. Beam the code you want:
    - Your project with F5:Project > Beam Project, or `(asdf:load-system "your-project")`
    - A whole file with F3:Editor > Beam File, or Alt+k in the editor.
    - An individual toplevel form under the cursor with F3:Editor > Beam Toplevel Form, or Alt+c.
4. Go to the REPL and try it out. Edit code. Beam. Iterate.
5. Define a `main` function, and build an executable with F5:Project > Build Executable.

Use Ctrl+s in the editor to save the current file, or F2:File > Save All to save all modified files. If parent folders are missing, choose **Create Folders and Save** to create them and save the file. If another program changed, created, or deleted a file, `mine` asks before overwriting or recreating it. Cancel keeps your edits in memory. To use the disk version instead, press `r` in Open Files.

Beam Project and Build Executable offer to save modified files in the project directory. For a build, that's the directory of the `.asd` file you confirm in the form. **Save All**, **Save and Beam**, and **Save and Build** stop at the first cancellation or error; files already saved stay saved. The build dialog shows the latest output; the build log contains the full output.

### Choosing files and folders

New/Open File, Open Project, New Project, Build Executable, and the Setup Wizard all ask for paths the same way. Type a path, or choose a name from the list below it with ↑/↓ and Enter or a double-click. Choosing a folder lists what's inside it, and `../` goes up. Typing narrows the list, and Tab completes a name as far as the matches agree. Names that start with a dot stay hidden until you type the dot, and `~/` is your home directory.

Unless a name is highlighted, Enter uses exactly what you typed, so New/Open File can also start a new file. In New Project and Build Executable, open the list with Tab or the `▾` beside a path. Enter and Esc then close the list before the form.

### Coalton compiler modes

The REPL starts in **Dev mode** so you can redefine code as you work. **Release mode** enables optimizations that assume definitions won't change. Previously compiled callers may not see a new definition. When you open or restart the REPL, its status line shows the selected mode and **Starting** while the runtime connects. Beam, Quick Result, and editor services use that same mode. `,lisp` and `,coalton` change the input language, not the compiler mode.

**F4:REPL > Restart**, `,restart`, and `,rs` keep the current mode. Use **Restart in Release mode...** or **Restart in Dev mode...** on the same menu, or type `,restart release` or `,restart development`, to choose a mode. Switching a live REPL asks for confirmation. Restarting discards the REPL's definitions and running work, keeps open buffers and unsaved edits, then registers `:project-roots` and runs `:repl-init` again.

**F5:Project > Build Executable** starts in **Release mode** at **Strip level 3** each time. Click either selector or use ←, →, or Space to change it for this build. Both compiler modes build from saved project files in a fresh process without restarting the REPL or using its definitions.

**Strip level** controls what Miser removes from the executable, independently of the **Compiler** setting. Level **0** keeps everything. Level **1** removes documentation and source locations. Level **2** also removes the compilers, debugger, and debug information. Level **3** adds tree shaking to remove unused code. Level **4** is experimental and currently behaves like level 3.

### Projects

A project is a group of related files defined by an `.asd` file. To show the project tree, `mine` asks a separate process to load the system definitions with ASDF. To suggest an entry point, Build Executable asks that process for just the first system's source directory. Neither operation starts the REPL, runs `:repl-init`, or changes an existing REPL. The process reuses definition dependencies on refresh and exits when you close the project or quit.

The project reader knows how to locate `:ct-file` (`.ct`) and `:coalton-file` (`.coal`) components without compiling them. It runs Common Lisp without Coalton or the `:coalton-release` feature. Keep system definitions independent of the Coalton compiler; use `:depends-on ("coalton")` for the project's code and `:defsystem-depends-on ("coalton-asdf")` for its file types.

**Open only projects you trust.** An `.asd` file is Lisp code. ASDF can execute it and load `:defsystem-depends-on` dependencies even before you beam or build the project. The separate process isn't a sandbox.

Create a new project with F5:Project > New Project. The template uses the project name for both the ASDF system and the Lisp package. Start with a letter and use only letters, digits, `-`, `_`, `+`, and `.`. The name cannot end in a period.

`mine` automatically beams the new project to the REPL, so finish or cancel any running REPL request first. If a project is already open, `mine` asks before saving and closing its files. Cancelling the form leaves your edits untouched. Choosing **Create** saves changes under the current project's directory and leaves unrelated files open. If a save fails or you cancel it, the switch stops.

When you make new files, you can always add them to the project by going to F5:Project > Edit Project, adding the `:file` (for Lisp) or `:ct-file` (for Coalton) entries, adding new dependencies in `:depends-on`, and saving.

### Graphics

In **F5:Project > New Project**, set **Graphics** to **Yes**. For a project named `paint`, run `(paint::main)` in the REPL. A yellow circle follows the mouse. In **Dev mode**, change its color in `draw` and press **Alt+c** to update the animation.

For an existing project, add `"coalton/graphics"` to its ASDF `:depends-on` list. **Build Executable** copies raylib beside your program. Distribute both files together.

See the [`coalton/graphics` guide](https://github.com/coalton-lang/coalton/blob/main/graphics/README.md) for REPL examples, drawing, and animation.

## Configuration

Run `mine --setup` or choose **F6:Site > Setup Wizard**. The wizard edits the first project root (choose **Skip** to leave all roots unchanged) and keeps other roots, custom packages, custom `:repl-init` forms, and options it doesn't ask about.

You can also edit `.mine` in your home directory. The file contains one UTF-8 Lisp property list:

```lisp
(
  :<option> <value>
  :<option> <value>
  ...
)
```
Use each keyword at most once. `mine` reads the file without reader evaluation and uses the same settings for the editor and every REPL restart. Restart `mine` to pick up manual edits. If the configuration is invalid, `mine` reports the error and uses defaults without overwriting the file.

- `:structural-editing` [`t`, `nil`]: Enable or disable structural editing by default. Values are `t` (enable, default) or `nil` (disable).
- `:auto-hide-tree-pane` [`t`, `nil`]: Auto-hide the tree pane when it loses focus. Values are `t` (auto-hide, default) or `nil` (freeze).
- `:repl-language` [`"coalton"`, `"lisp"`]: The default language to boot the REPL as. The REPL language determines how forms are sent and interpreted by the REPL.
- `:default-package` `<string>`: The nonempty name of a package available at startup, usually `"COALTON-USER"` (default) or `"CL-USER"`. This is the default package for the REPL and for beaming code from files.
- `:repl-init` `<lisp-form>`: An arbitrary Lisp form to run in the REPL each time it starts up.
    - Examples: `(defvar *repl-started* t)` 
- `:project-roots` [`<string>`, `(<string> ...)`]: A directory or a proper list of directories, each a nonempty string. `mine` expands `~/` to your home directory and resolves relative paths against the working directory before registering them with ASDF and running `:repl-init`. Setup saves the directory you choose as an absolute path.
    - Examples: `"c:/projects/"`, `("/projects/" "/my/other-projects/")`
- `:check-for-updates` [`t`, `nil`]: Best-effort check of the Coalton GitHub releases for newer `mine` releases on startup. Values are `t` (check, requires `curl`) or `nil` (do not check, default).
- `:app-font-family` `<string>`: A nonempty, single-line font family name for the desktop app. Defaults to `"Iosevka Fixed Slab Extended"` which comes pre-installed with the app.
- `:app-font-size` `<integer>`: The font size in pixels, from 1 to 65535. Defaults to `14`.

Miser's heap grows dynamically, so no fixed heap size option is needed (legacy `:repl-heap-size-megabytes` entries in existing `.mine` files are ignored and preserved).

`mine-core --print-font-config` prints two UTF-8 lines without opening the editor: the size in pixels, then the unquoted font family. A missing file gives the defaults; invalid settings produce a diagnostic on standard error and a nonzero exit status.

## Building from source

Download the archive for your platform from [Miser releases](https://github.com/coalton-lang/miser/releases) using the version in `mine/ci/miser-version.txt`. If the file specifies a commit instead of a release tag, use the [Build workflow](https://github.com/coalton-lang/miser/actions/workflows/build.yml) archive for that commit. Unpack the archive with its `modules/` directory intact and put the `miser` directory on `PATH`. Then, from `mine/`:

```sh
make deps      # fetch and patch pinned Common Lisp dependencies into mine/.deps/
make test      # run the mine test suite in Dev mode
COALTON_ENV=release make test  # exercise the editor's delivery mode
make mine      # build mine and stage the raylib shared library beside it
COALTON_ENV=release miser tests/image-smoke.lisp ./mine  # exercise its embedded worlds
make mine-app  # build the desktop application (requires Node.js and Rust)
```

Use a Miser build with shared library and libffi support (glibc on Linux). `make mine` downloads and verifies raylib using `curl`, `tar`, and the system SHA-256 utility.

For `tests/image-smoke.lisp`, set `MINE_TEST_GRAPHICS=image` to check graphics delivery or `MINE_TEST_GRAPHICS=window` to include live drawing. To test graphics without the editor, run `miser tests/graphics-smoke.lisp` or `sbcl --script tests/graphics-smoke.lisp` on a desktop.

The editor built in Release mode embeds three compressed worlds: a `mine/runtime` for each compiler mode and a smaller `mine-worker/project-reader`. Each is built in a fresh Miser process and has its own tape cache.

The editor omits both compilers. The project reader retains only the Lisp compiler and the file classes from `coalton-asdf/classes`. Neither needs Miser's cold section. Both compiler worlds serve interactive REPLs, so they keep documentation, source locations for jump-to-definition, and debug information for argument hints. Build Executable strips this metadata from the delivered program by default.

REPLs, project readers, and builds run without the editor or its protocol client. Each world is stored as a single raw DEFLATE stream. A fresh worker inflates just the selected world directly into an anonymous temporary file on its main thread, then runs it from the open file. This needs temporary space for one uncompressed world per worker, but no persistent copy. The OS reclaims the file when the worker exits.

## License

MIT
