#lang scribble/manual

@title[#:tag "user-guide"]{User Guide: As DrRacket Plugin}

In sauron, all @litchar{cmd}/@litchar{ctrl} would be called @litchar{c}, @litchar{alt}/@litchar{option} called @litchar{o}.

@itemlist[
 @item{@litchar{c+e} run whole file and show result in REPL panel}
 @item{@litchar{c+enter} run selection, wrapper, next, or previous expression in REPL}
 ;;; project management
 @item{@litchar{c+m} open the project window to switch, open, or create projects}
 @item{@litchar{c+b} show/hide the side panel, a click on its lit button at the bottom left of the window hides it too}
 ;;; refactor
 @item{@litchar{f2} rename all bound inline, @litchar{enter} to apply and @litchar{esc} to cancel}
 ;;; jump to definition
 @item{@litchar{c+<click>} on a reference/binding jump to definition; on a definition open the @secref["references"] window}
 @item{@litchar{c+s+b} go back to the previous position, @litchar{c+s+j} go forward again; the arrows above the code, left of the tabs, do the same; the name you return to is selected}
 ;;; open document
 @item{@litchar{c+d} open documentation}
 ;;; edit
 @item{@litchar{c+backspace} delete whole line from current position}
 @item{@litchar{o+backspace} delete previous sexp}
 @item{@litchar{c+x} cut line if no selection, else cut selection}
 ; comment/uncomment
 @item{@litchar{c+;} comment selected text or line if uncommented, uncomment if commented}
 ; auto complete pair
 @item{@litchar["("]/@litchar["["]/@litchar["{"]/@litchar{"} when has selected text, wrap selected text automatically}
 ]

@section{Editor}

Editor can auto formatting your racket file.

@section[#:tag "references"]{References}

@litchar{c+<click>} on a definition opens a window with the references to it. The left side lists them by file with their line numbers, the right side shows the code around the selected one. The window needs a GPU; when it cannot be used, the window tells why.

@itemlist[
 @item{@litchar{<up>}/@litchar{<down>} select a reference and preview it}
 @item{@litchar{<enter>} or double click jump to it, the window stays open}
 @item{@litchar{<esc>} close the window}
 ]

@litchar{c+<click>} on another definition refills the same window. The definition itself is not listed.

References come from the last analysis of the saved files. If a file has changed since, a reference is shown where its line is now; when the line itself has changed, its text is dimmed and the preview says so. While the project is still being analyzed, the line above the list tells how many files are left.

@section{Panel: REPL}

REPL panel helps users quickly testing their ideas, it has a few key bindings can work on it:

@itemlist[
 @item{@litchar{<enter>} evaluate and save expression into evaluated history(also reset selected status to no selection)}
 @item{@litchar{<up>} switch to previous expression in history}
 @item{@litchar{<down>} switch to next expression in history}
 ]

@section{Version Control}

The branch at the bottom left of the window opens version control in the side panel. It lists the changed files of the current project. Choosing a file shows its diff in place of the code; @litchar{<esc>}, the cross above the diff or a click on a tab brings the code back. A project that is not a git repository says so: the button below creates one, nothing happens without it. The panel needs a GPU; when it cannot be used, the panel tells why. The View menu has these commands too.

@subsection{Changed files}

The letter behind a file tells what happened to it: @litchar{M} modified, @litchar{A} added, @litchar{D} deleted, @litchar{R} renamed, with the old name below, and @litchar{U} in conflict. The checkbox stages and unstages the file, a dash means that only a part of it is staged. The checkbox at the top is for all files.

@itemlist[
 @item{@litchar{<up>} and @litchar{<down>} choose a file}
 @item{@litchar{<space>} stages or unstages it}
 @item{@litchar{<enter>} or a double click opens it in DrRacket}
 @item{@litchar{<tab>} switches between the files and the commit message}
 @item{@litchar{<esc>} goes back to the code, the commit message is kept}
 ]

A right click on a file offers to discard its changes, @emph{Discard all…} discards the changes of all files and deletes the new ones. Both ask for confirmation first.

@subsection{Commit}

Write the commit message below the files, and use @litchar{c+enter} or the button to commit what is staged. If the commit fails, git's reason is shown and the message is kept.

@subsection{Push/Pull}

The branch is below the changed files, above the commit message. A click on it lists the branches, choose one to switch to it. @bold{New Branch…} opens a field for the name of a new one, @litchar{enter} creates it, @litchar{esc} closes the field. Next to it, ↓ and ↑ count the commits to pull and to push; a click lists them in place of the code. Nothing is pulled or pushed before you click the button above that list. An arrow is grey when there is nothing to do. New commits on the remote are looked for every few minutes while Changes is shown. For a branch that was never pushed, ↑ creates it on the remote and tracks it.

@section{Project Management}

@subsection{Project window}

@litchar{c+m} opens a list of your projects, the last used ones first; @litchar{c+m} or @litchar{esc} closes it. The previous project is already selected, so @litchar{c+m} @litchar{enter} goes back to it.

@itemlist[
 @item{type to filter by name or folder}
 @item{@litchar{up} and @litchar{down} select, @litchar{enter} or a click opens}
 @item{@litchar{c+backspace} removes the selected project from the list, its folder is kept}
 @item{@litchar{f2} renames the selected project in the list, its folder keeps its name}
 @item{@litchar{c+o} opens a folder and adds it to the list}
 @item{@litchar{c+n} creates a project}
 ]

A new project needs a name, a location, and a template from @hyperlink["https://github.com/racket-templates/racket-templates"]{racket-templates}. @litchar{tab} moves between the name and the location, @litchar{up} and @litchar{down} select a template, @litchar{c+enter} or @litchar{enter} creates the project and opens it. @litchar{esc} goes back to the list, and stops a creation that is still running. Creating needs @exec{git}.

@subsection{File tree}

The side panel on the left of DrRacket shows the files of the current project, @litchar{c+b} shows and hides it. The two buttons at the bottom left of the window switch between the files and version control, a click on the lit one hides the panel. It selects the file of the current tab. Changes made by other programs appear by themselves. Compiled code and files ignored by git are dimmed, and left out of the search. The tree needs a GPU; when it cannot be used, the tree tells why.

@itemlist[
 @item{type to search the files of the whole project by name or folder, @litchar{esc} clears the search, and goes back to the editor when there is none}
 @item{@litchar{up} and @litchar{down} select, @litchar{right} and @litchar{left} open and close a folder}
 @item{@litchar{enter} or a double click opens a file}
 @item{@litchar{c+n} creates a file next to the selected file, or inside the selected folder; its name is typed in the tree}
 @item{@litchar{f2} renames the selected file or folder}
 @item{@litchar{backspace} deletes the selected file or folder after asking, when no search is typed}
 ]

A right click offers:

@itemlist[
 @item{@bold{New File…} and @bold{New Folder…}, in the selected folder}
 @item{@bold{Rename…}: the files that require the renamed file, or a file in the renamed folder, are updated. Open files keep their unsaved changes. Requires that cannot be updated, e.g. in @racket[submod], are listed}
 @item{@bold{Delete…}, which cannot be undone}
 @item{@bold{Set as Current Project}, for a folder}
 @item{@bold{Switch Project…}, for the project itself, the same as @litchar{c+m}}
 ]

@subsection{raco mod}

For a file under a directory containing @litchar{info.sum}, i.e. a @hyperlink["https://github.com/dannypsnl/raco-mod"]{raco mod} project, jump to definition, documentation and references resolve the project's dependencies (@litchar{.rkt/addon}) and reuse its compiled code (@litchar{.rkt/compiled}), the same as @exec{raco mod exec}. Run @exec{raco mod sync} first; before that, the project is treated as a plain one.

@section{Special symbol(LaTeX/Agda like) support}

Typing @litchar{\} opens a list of symbols below the cursor, and typing on narrows it: @litchar{\gam} finds γ and Γ, @litchar{\arrow} finds names containing it, e.g. @litchar{\rightarrow}. The up and down keys select, enter, tab or a click inserts, escape closes the list. The list does not open in strings and characters.

This should be helpful for PLT/Math researchers.

@(require "symbol-list.rkt")
@(symbol-lists)
