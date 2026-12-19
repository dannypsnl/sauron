#lang scribble/manual

@title[#:tag "user-guide"]{User Guide: As DrRacket Plugin}

In sauron, all @litchar{cmd}/@litchar{ctrl} would be called @litchar{c}, @litchar{alt}/@litchar{option} called @litchar{o}.

@itemlist[
 @item{@litchar{c+e} run whole file and show result in REPL panel}
 @item{@litchar{c+enter} run selection, wrapper, next, or previous expression in REPL}
 ;;; project management
 @item{@litchar{c+m} open project manager, its projects are the workspaces of the files viewer}
 @item{@litchar{c+y} show/hide files viewer (Linux, MacOS only)}
 @item{@litchar{c+s+y} show/hide files viewer (Windows only)}
 ;;; version control
 @item{@litchar{c+k} version control, open commit editor}
 @item{@litchar{c+s+k} commits push}
 @item{@litchar{c+s+p} commits pull}
 ;;; refactor
 @item{@litchar{c+r} rename all bound inline, @litchar{enter} to apply and @litchar{esc} to cancel}
 ;;; jump to definition
 @item{@litchar{c+b} or @litchar{<click>} jump to definition if cursor is on a reference/binding; open a list-box to let you pick a reference if cursor is on a definition}
 @item{@litchar{c+s+b} jump back to previous position}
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

@section{Panel: REPL}

REPL panel helps users quickly testing their ideas, it has a few key bindings can work on it:

@itemlist[
 @item{@litchar{<enter>} evaluate and save expression into evaluated history(also reset selected status to no selection)}
 @item{@litchar{<up>} switch to previous expression in history}
 @item{@litchar{<down>} switch to next expression in history}
 ]

@section{Version Control}

You can use @litchar{c+k} open version control panel, once open the panel, it has two part:

@subsection{commit message editor}

You can type commit message in this editor, use c+<enter> to commit all ready files. If the commit fails, git's reason is shown and the message is kept.

@subsection{Changed files}

Changed files would show below of the commit editor, they were clickable. Clicked means ready to commit, else is not.

It has three buttons for quick modify as the following list.

@itemlist[
 @item{select all}
 @item{unselect all}
 @item{clean up: revert all changes and delete new files, after listing them and asking for confirmation}
 ]

@subsection{Push/Pull}

@itemlist[
 @item{@litchar{c+s+k} commits push, after showing the commits the remote does not have; a branch without upstream is created on the remote and tracked}
 @item{@litchar{c+s+p} commits pull, after showing the commits the remote has and you do not}
 ]

@section{Project Management}

@subsection{Manager}

@itemlist[
 @item{add project(existed)}
 @item{create project(new one)}
 @item{remove project}
 @item{open project}
 ]

@subsection{Viewer}

The file tree is provided by @hyperlink["https://docs.racket-lang.org/files-viewer/"]{files-viewer}, see its documentation for the full feature list. Sauron adds the following to its right-click menu:

@itemlist[
 @item{@litchar{Rename (update requires)}: rename file/directory, those files imported it will get update}
 @item{@litchar{Set as current project}: use the selected directory as current project}
 ]

Opening a project via @litchar{c+m} moves the viewer to it; moving the viewer into another project (a directory contains @litchar{info.rkt} or @litchar{.git}) makes it the current project.

@subsection{raco mod}

For a file under a directory containing @litchar{info.sum}, i.e. a @hyperlink["https://github.com/dannypsnl/raco-mod"]{raco mod} project, jump to definition, documentation and references resolve the project's dependencies (@litchar{.rkt/addon}) and reuse its compiled code (@litchar{.rkt/compiled}), the same as @exec{raco mod exec}. Run @exec{raco mod sync} first; before that, the project is treated as a plain one.

@section{Special symbol(LaTeX/Agda like) support}

Typing @litchar{\} opens a list of symbols below the cursor, and typing on narrows it: @litchar{\gam} finds γ and Γ, @litchar{\arrow} finds names containing it, e.g. @litchar{\rightarrow}. The up and down keys select, enter, tab or a click inserts, escape closes the list. The list does not open in strings and characters.

The space key converts a completely typed name, this should be helpful for PLT/Math researchers.

@(require racket/list "../meta.rkt")
@(apply itemlist
        (for/list ([entries (in-list (sort (group-by cdr (hash->list latex-complete))
                                           string<? #:key cdar))])
          (define names (sort (map car entries) string<?))
          (apply item (litchar (cdar entries)) " "
                 (add-between (for/list ([name (in-list names)]) (litchar (format "\\~a" name)))
                              ", "))))
