### To Release

- f2 renames inline, instead of c+r: a field opens right below the identifier, every occurrence is dimmed,
  enter applies (one undo reverts all), escape or a click elsewhere cancels
  - falls back to DrRacket's dialog when check syntax has no information about the identifier
- typing `\` opens a list of math symbols below the cursor, typing on narrows it;
  enter, tab or a click inserts the selected one; space no longer converts a typed name
  - every Greek letter by name (`\alpha`, `\Alpha`), composed symbols (`\->`, `\=>`, `\|->`, `\:=`, `\_1`),
    descriptive names (`\therefore`, `\compose`) and DrRacket's TeX names
- the autocompletion menu follows the color scheme, its text no longer takes the color of nearby code
- version control in the side panel, next to the files, drawn by [Skia](https://github.com/soegaard/skia-for-racket) on the GPU
  - the changed files with the kind of their change; the diff of the chosen one is shown in place of the code,
    escape, the cross or a click on a tab brings the code back;
    a checkbox stages and unstages, a dash means partly staged
  - a click on the branch shows a menu of the branches to switch to; "New Branch…" opens a field for its name,
    right above the branch
  - ↓ and ↑ next to the branch count the commits to pull and to push, a click lists them, a button above the list goes ahead;
    new commits on the remote are looked for every few minutes
  - a project that is not a git repository says so, a button initializes one
  - ↑ also publishes a branch that was never pushed
  - up and down choose a file, space stages it, enter or a double click opens it, c+enter commits
  - "Discard all…" replaces "clean up", a right click discards one file; both ask first and name the files,
    ignored files stay even when the change to `.gitignore` is discarded
  - git runs in the background; when it fails, its reason is shown in place of the code and the commit message is kept
  - follows the color scheme, light and dark
  - the mouse resting on a button tells what it does and its shortcut
  - Skia is only loaded once the side panel or a window is shown; it runs on macOS, Linux and Windows
- version control: commit messages are passed to git as typed, quotes and shell syntax in them no longer break
  the commit or run as a command; files with quotes or non-ASCII characters in their names can be selected,
  renamed, copied and conflicted files are listed
- git commands with a lot of output no longer freeze DrRacket
- the project chosen with c+m is still the current project after a restart
- c+m opens the new project window, to switch, open and create projects; pressing it again closes it
  - type to filter by name or folder, enter opens; the previous project is selected, so c+m and enter go back to it
  - c+backspace removes a project from the list, its folder is kept; a project whose folder is missing is marked
  - c+o opens a folder, c+n creates a project from a template: it is cloned in the background,
    a failure shows git's reason and leaves nothing behind, the template's git history is not kept
  - f2 renames a project in the list
- a new file tree on the left of DrRacket, it replaces files-viewer;
  c+b (it was c+y) or the buttons at the bottom left of the window show and hide it, one for files and one for version control
  - if files-viewer is still installed, remove it with `raco pkg remove files-viewer`, or there will be two trees
  - it always shows the current project, and follows changes made by other programs
  - it selects the file of the current tab
  - compiled code and files ignored by git are dimmed
  - type to search the files of the whole project, enter or a double click opens
  - a right click creates, renames and deletes files and folders, names are typed inside the tree;
    c+n creates a file next to the selected file or inside the selected folder, f2 renames, backspace deletes after asking
  - no longer available: `git pull` and `git push` (use the side panel), "Open terminal here" and the workspace manager
- renaming a file updates the requires of files that were not analyzed yet, renaming a folder updates the requires
  of the files in it; open files keep their unsaved changes, and the tab of a renamed file follows it
- starting DrRacket no longer downloads the list of project templates
- dependency: `raco-new`, `raco-invoke` and `curly-fn-lib` are no longer needed
- jump to definition and references moved to c+click, c+b shows and hides the side panel instead
- c+s+b goes back also when the tab was closed, also after opening a file from the file tree or the references window,
  c+s+j goes forward again; two arrows above the code, left of the tabs, do the same, and the View menu shows these keys;
  the name you return to is selected, so it is easy to spot
- View, Debugger shows a panel below the code for DrRacket's debugger: the calls, the variables of the chosen call
  and the breakpoints, with buttons to start, pause, step and stop;
  DrRacket's Debug button opens it too
- a search bar right above the code replaces DrRacket's bar at the bottom of the window;
  c+f or the magnifier at the right end of the tabs opens and closes it
  - marks every match, the current one stronger, and counts them; enter goes to the next one, shift+enter to the previous,
    escape returns to the code
  - searches while typing, also in large files; selected words are searched for when the bar opens
  - buttons, with their keys in a tip, to match case, whole words (a whole Racket name) and regular expressions,
    a bad regular expression is told in the bar
  - a second field replaces the current match with enter, all of them with c+enter, one undo reverts all;
    with a regular expression, `\1` and the like put in the parts of the match
  - a button limits searching and replacing to the lines that were selected, they are marked
  - DrRacket's menu items and keys to find and replace work with it, c+s+h shows the second field instead of c+s+r
- the button with a prompt, at the right end of the tabs, shows a terminal below the code, in the folder of the project
  - when Rex runs, it is a terminal of Rex, in a session named after the project: it goes on when DrRacket is closed,
    is shown again as it was, and can be used from the Rex app at the same time
  - without Rex it is your login shell, closing the window ends it and the programs started in it
  - full-screen programs like vim, less and top, 256 and true colors, Chinese and other wide characters
  - the wheel scrolls back through 10000 lines; dragging selects, a double click selects a word,
    c+c copies and c+v pastes (c+s+c and c+s+v on Linux)
  - the same button hides it and keeps the shell; another project has its own
  - a right click on the button opens the folder in a terminal program outside DrRacket instead, "Other…" takes any command;
    on Windows that is the only way
- the current project is analyzed when DrRacket starts, instead of only after switching to another project,
  references no longer say that files are not analyzed
- definitions made by macros in other files are no longer taken for definitions of the file that uses them
- c+click on a definition opens the references window: references grouped by file, each with its line,
  next to a preview; up and down preview, enter or a double click jumps and leaves the window open, escape closes it
  - the window is reused for the next name, it remembers its position, size and divider
  - references in files with unsaved changes, or changed after they were analyzed, are found where their line is now,
    or said to have changed
  - says when there are no references, or when the file has not been analyzed yet
- references: line numbers come from the file of each reference, instead of the file being edited
- references of a global name no longer include local variables of the same name
- jump to definition, documentation and references find the right place after non-ASCII text

### v1.6.1

- collectors no longer run one actor (and one OS thread) per file: a pool of at most 4 parallel
  workers drains a deduplicated queue, files the editor asks about jump the queue,
  and jump-to-definition/documentation never wait for collection
  (154-file project: 45s → 18s to collect everything, peak memory 1.9GB → 0.66GB)
- show references no longer keeps references from deleted or re-collected files
- files of a [raco mod](https://github.com/dannypsnl/raco-mod) project (a directory with `info.sum`)
  are collected with the project's dependencies (`.rkt/addon`) and compiled code (`.rkt/compiled`),
  so jump to definition, documentation and references work without installing them globally
- space, o+backspace, c+enter and saving no longer raise `colorer is stopped` errors
  when DrRacket has no language chosen

### v1.6.0

- new color schemes **Alabaster** and **Alabaster Dark** (Preferences | Colors | Color Schemes),
  following [tonsky's syntax highlighting advice](https://tonsky.me/blog/syntax-highlighting/):
  only strings, constants, comments and names bound in the file are highlighted; keywords and library functions stay plain, parentheses are dimmed
- the project files viewer is now provided by [files-viewer](https://github.com/Syntacticlosure/files-viewer)
  - c+y shows/hides it, c+m also moves it to the selected project
  - its right-click menu gains "Rename (update requires)" and "Set as current project"
  - moving it into another project (a directory with `info.rkt` or `.git`) makes that the current project
  - the project manager (c+m) and files-viewer's Workspaces share one list: projects are workspaces,
    the old `~/.sauron/projects` list is no longer used
- keybindings that need the code editor are ignored when focus is elsewhere (e.g. the files viewer),
  instead of raising errors
- project viewer and version control panel now follow DrRacket's color scheme
  (Preferences | Colors | Color Schemes) instead of always being white (see #192)
- rewrite collectors based on [erl](https://docs.racket-lang.org/erl/index.html)
- c+b/click now
  1. jumps to definintion if cursor is on a reference/binding
  2. toggle a list-box to pick references of the definition if cursor is on a definition

Toggle list-box to pick a references

<img width="1517" height="874" alt="Image" src="https://github.com/user-attachments/assets/86e451d6-641a-4c5e-8fff-1177ef71b261" />

Choose a reference at another file and jump

<img width="1559" height="733" alt="Image" src="https://github.com/user-attachments/assets/c6a5f521-7caa-4d20-8309-3e508b313606" />

### v1.5.1

- [editor:fix] c+enter in REPL won't crash now

### v1.5.0

- c+enter execute selection, enclosed, or nearest expression
- dependency: `from-template` -> `raco-new`
- cache namespace in record maintainer (see #225)
- stop ensure BC will work

### v1.4.1

- [editor] fix a linux/windows binding bug that all alt/meta are actually wrong

### v1.4.0

- [editor] c+s fix **save file**
- [editor] c+b for untitled tab
- [editor] c+s+t reopen recently closed tab
- [project] remove all unnecessary refreshing
- [project:fix] double click the empty space of project manager makes a contract violation
- [project] huge speedup
  - [internal] file indexing maintaining system
- [editor] `>>` produces `≫`

### v1.3.1

- [editor:fix] c+d open document
- [editor:fix] `space` will work for `text-field%` now
- [editor:fix] `alt+backspace` will work for `text-field%` now

### v1.3.0

- [shortcut:fix] `o+backspace` and `space` on improper editor
- [preferences:fix] click "Undo Changes and Close" won't get crashed now
- [project:fix] sauron now can work without network by using hard-coded list when no networking
- [project] save file to current project by default
- [project] rename file will update files imported it
- [misc] bundle [drcomplete](https://github.com/yjqww6/drcomplete)
- [preferences] expose `'current-project` in preferences, one can use `(preferences:get 'current-project)` for co-work plugin
- [editor:fix] fix remove trailing whitespace problem in auto formatter

### v1.2.0

- [editor:fix] type space in search bar won't crash now
- [project] rename file/directory
- [editor:fix] disable auto wrap line to avoid auto formatter break the line
- [editor] auto formatting file
- [editor] cross file jump to definition
- [editor] c+s+b jump back to previous position
- [editor] close untitled tab automatically when open new file

### v1.1.1

- [fix] memory leak bug caused by unclosed thread

### v1.1.0

- [editor] c+d open document
- [project] detect external file changes
- [search] toggle focus
- [project] hide file or dir selection pane after selected
- [project] create new project
- [shortcut] open project viewer with c+s+y on Windows(remain c+y on Linux and MacOS)
- [project] only show project name
- [project] keep project-files state after refreshing

### v1.0.4

- [project:fix] add existed project won't work
- [project] remove non-existed project automatically

### v1.0.3

- [editor:improve] all kinds editor now support LaTeX input
- [project:fix] add project on cancel

### v1.0.2

- [project:fix] open file

### v1.0.1

- [project:fix] close add choices board after selected

### v1.0.0

- [project] add/remove directory
- [project] add/remove file
- [vc] c+k will push commit editor to front
- [project] ignore some useless files/directories
- [vc:fix] handle AM/UU/MM prefix as changes
- [project] refresh project files viewer when select a new project

### v0.5.0

- [vc:fix] c+k can trigger repeated commit editor
- [fix] press space in search bar won't get exception now
- [shortcut] c+f search by selection automatically(if any)
- [editor] fix "tab space when no backward sexp throws unexpected exception"
- [vc] c+s+p commits pull
- [vc] c+s+k commits push
- [repl:migrate] cursor would be fixed to prompt start position
- [repl:migrate] select executed history via up/down key

> **Note** only work at prompt start position to prevent affect editing expression

- [repl] support special symbol input in repl

### v0.4.0

- [editor:migrate] special symbol input like: `\all`, `\->`
- [vc] buttons to quick modify
- select all
- unselect all
- clean up
- [project] open file on editing in existed tab, else in new tab
- [project] remove project button
- [shortcut] c+y show/hide project files viewer
- [editor] auto wrap the text over view range
- [shortcut] c+m invoke project manager
- [project] manager
- when no project selected, ask to choose one to open project files viewer
- by default hiding project files viewer
- c+x cut line if no selection, else cut selection
- [migrate] c+b/click jump to definition
- [migrate] c+r rename refactoring

> **Note** haven't support cross-file refactoring since this simply rebind "Rename Identifier" action in DrRacket

- [migrate] c+e run REPL
- [vc:migrate] c+k show commit editor
- [migrate] the following pairs would complete and wrap selected text automatically
- `()`
- `[]`
- `{}`
- `""`
- [migrate] c+; comment selected text(or that line if no selected text) if uncommented, uncomment if commented
- o+backspace delete previous sexp
- c+backspace delete whole line from current position

### v0.3.0

- [editor] autocomplete invoke smart insertion
- [vc] let changed files clickable, when clicked means ready to commit, else is not
- [vc] remove ready/changes zone concept
- [starter:fix] non-existed project would popup warning message and won't open IDE
- [repl] switching expression from evaluated history
- up select previous
- down select next
- enter evaluate, record history and reset selection status
- smart insertion
- prepare for advanced auto complete
- c+enter complete the insertion
- customizable tab action

### v0.2.1

- c+w close last tab correctly
- c+e improve eval module behavior
- would run submodule test and main
- work with project path, not path where user run executable **sauron**
- allow GUI
- change error output way

### v0.2.0

- Editor Buffer
- c+w would close current buffer
- c+[0..9] would select tab
- Project Files Panel
- interactive with files
- open file via double click
- Version Control Panel
- ready/changes zone
- c+enter commit in commit message editor
- c+k open version control panel
- REPL switch on/off button
- fix c+r, renaming broken in somewhere
- fix c+e, now program evaluation result has output to REPL

### v0.1.0

- c+o open file
- c+s save file(would auto indent code)
- c+e run REPL
- c+a select all
- c+c copy
- c+v paste
- c+z undo
- c+x cut
- c+up/down/left/right move to most up/down/left/right
- o+left move left by a token/s-exp
- o+right move right by a token/s-exp
- c+b/click jump to definition(notice that only identifier is clickable to trigger this)
- c+d open document
- c+r rename all bound
- c+; comment selected text or line if uncommented, uncomment if commented
- c+f open text searcher
- `(`/`[`/`{`/`"` when has selected text, wrap selected text automatically
- Auto complete
