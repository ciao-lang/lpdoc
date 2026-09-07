:- use_package([assertions]).

:- doc(filetype, documentation).

:- doc(title, "An example - Side-by-side columns").

:- doc(author, "The Ciao Development Team").

:- doc(module, "

Examples of the column markup, for setting two or more things next to
each other so that they can be compared. These use markup syntax, which
also works inside a markdown document, written there as
@tt{\\\\begin@{columns@}} ... @tt{\\\\column} ... @tt{\\\\end@{columns@}}.

Columns are written as @tt{@@begin@{columns@}} ... @tt{@@end@{columns@}},
with each column opened by @tt{@@column}. A column runs to the next
@tt{@@column}, or to the end of the environment.

@section{Columns of equal width}

Written without any widths, the columns share the space equally.

@begin{columns}
@column
The first column. Nothing has to be said about how wide it should be,
which is what you want most of the time.
@column
The second column, which gets exactly as much room as the first one.
@end{columns}

@section{Columns of a given width}

@tt{@@column@{70@}} asks for seventy percent of the width. Only the
proportions matter: the space between the columns is added by the
back-end, so there is no need to leave room for it here (in LaTeX one
writes two @tt{minipage}s of @tt{0.45} to mean ``one half each'').

@begin{columns}
@column{70}
This column asked for seventy percent, and it is the one carrying the
explanation, so it is the one that needs the room.
@column{30}
And this one takes the remaining thirty.
@end{columns}

A column written without a width takes an equal share of whatever the
others leave, so widths can be given for some columns only.

@section{More than two columns}

@begin{columns}
@column
one
@column
two
@column
three
@end{columns}

@section{Code side by side}

The case columns exist for: two versions of the same predicate, read
against each other. Note that a column can hold a code block, and that
this survives into the printed and info output as well.

@begin{columns}
@column
@begin{verbatim}
nrev([]) :- [].
nrev([H|T], R) :-
    nrev(T, RT),
    append(RT, [H], R).
@end{verbatim}
@column
@begin{verbatim}
rev(Xs, Ys) :- rev_(Xs, [], Ys).

rev_([], A, A).
rev_([X|Xs], A, Ys) :-
    rev_(Xs, [X|A], Ys).
@end{verbatim}
@end{columns}

@section{How the back-ends differ}

The html back-end sets the columns side by side and stacks them when
the page is too narrow to hold them. Texinfo sets them side by side
too, using @tt{@@multitable}, in both the printed and the info output.
The man back-end has no way of placing text side by side, and stacks
the columns one after another.

").
