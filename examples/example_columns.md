\title An example - Columns in markdown

This is the markdown counterpart of `example_columns.pl`, which shows
the same columns written in markup.

Markdown has no syntax of its own for this: columns are written with
the markup commands, which a markdown document can use directly,
writing `\\begin@{columns@}` and `\\column` with a backslash instead of
an at-sign.

# Columns of equal width

Written without any widths, the columns share the space equally.

\begin{columns}
\column
The first column. Nothing has to be said about how wide it should be,
which is what you want most of the time.
\column
The second column, which gets exactly as much room as the first one.
\end{columns}

# Columns of a given width

`\\column@{70@}` asks for seventy percent of the width. Only the
proportions matter: the space between the columns is added by the
back-end, so there is no need to leave room for it here.

\begin{columns}
\column{70}
This column asked for seventy percent, and it is the one carrying the
explanation, so it is the one that needs the room.
\column{30}
And this one takes the remaining thirty.
\end{columns}

A column written without a width takes an equal share of whatever the
others leave, so widths can be given for some columns only.

# More than two columns

\begin{columns}
\column
one
\column
two
\column
three
\end{columns}

# Code side by side

The case columns exist for: two versions of the same predicate, read
against each other.

\begin{columns}
\column
```ciao
nrev([]) :- [].
nrev([H|T], R) :-
    nrev(T, RT),
    append(RT, [H], R).
```
\column
```ciao
rev(Xs, Ys) :- rev_(Xs, [], Ys).

rev_([], A, A).
rev_([X|Xs], A, Ys) :-
    rev_(Xs, [X|A], Ys).
```
\end{columns}

# How the back-ends differ

The html back-end sets the columns side by side and stacks them when
the page is too narrow to hold them. Texinfo sets them side by side
too, using `@@multitable`, in both the printed and the info output. The
man back-end has no way of placing text side by side, and stacks the
columns one after another.
