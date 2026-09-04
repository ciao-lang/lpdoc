:- use_package([assertions]).

:- doc(filetype, documentation).

:- doc(title, "An example - Tables and line breaks").

:- doc(author, "The Ciao Development Team").

:- doc(module, "

Examples of the table markup and of the general @tt{@@br} line break.
These use markup syntax; the markdown pipe-table syntax
(@tt{| a | b |}) is not implemented.

A table is written as @tt{@@begin@{table@}} ... @tt{@@end@{table@}}.
Inside it, cells are separated by @tt{@@&} and each row is ended by
@tt{@@br}; a row that starts with @tt{@@hrow} is a header row. All
three are written bare, without braces.

@section{A table with a header row}

@begin{table}
@hrow Name @& Age @& Score @br
Alice @& 30 @& 95 @br
Bob @& 25 @& 88 @br
Carol @& 41 @& 72
@end{table}

@section{Alignment}

Cell text defaults to @tt{@@cell} (or @tt{@@hcell} in a header row).
To override the alignment of one cell, write it explicitly with
@tt{@@cellc@{...@}} / @tt{@@cellr@{...@}} (centered/right), or
@tt{@@hcellc@{...@}} / @tt{@@hcellr@{...@}} in a header row. Alignment
is only rendered by the html backend; texinfo and man have no column
alignment concept and fall back to plain cells.

@begin{table}
@hrow Name @& @hcellr{Score} @br
Alice @& @cellr{95} @br
Bob @& @cellr{8} @br
Carol @& @cellr{100}
@end{table}

@section{Rows without a header}

@tt{@@hrow} is optional: a row with no marker at all is a plain row.
The trailing @tt{@@br} on the last row is optional too.

@begin{table}
one @& two @& three @br
four @& five @& six
@end{table}

@section{Empty cells, and markup inside cells}

A cell can be left empty, and cell text is parsed as normal markup, so
it may contain other commands.

@begin{table}
@hrow Name @& Note @br
Alice @& @bf{Winner} @br
Bob @& @br
Carol @& see @em{the text} below
@end{table}

@section{Line breaks outside tables}

@tt{@@br} on its own forces a line break without starting a new
paragraph:

First line.@br
Second line, directly below it.

A blank line instead starts a real new paragraph, as here.

").
