:- module(autodoc_runnable, [], [assertions, regtypes]).

:- doc(title, "Runnable code blocks outside html").
:- doc(author, "Manuel Hermenegildo").

:- doc(module, "In html, a runnable code block (one with language
   @tt{ciao @{runnable@}}) becomes a playground cell, and the
   playground decides from the focus, hint, solution, etc. markers in
   its text which part of it the reader sees and which code its
   @em{Load in playground} button loads. This module makes the same
   decisions for the backends that can only print the code, so that
   they print that same part, with a link that loads that same code.

   It follows @tt{scan_dyncell} and @tt{complete_code} in
   @tt{ciao_playground.js}, and has to be kept in step with them. The
   one intended difference is that a query cell is recognized, as
   documented, only when the text starts with @tt{?-}.").

:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------

:- export(runnable_codeblock/2).
:- pred runnable_codeblock(Lang, Attr) : (string(Lang), string(Attr))
   # "A code block with language @var{Lang} and attributes @var{Attr}
   is runnable.".

runnable_codeblock(_, "runnable") :- !.
runnable_codeblock("ciao_runnable", _). % (deprecated)

:- export(runnable_cell/3).
:- pred runnable_cell(Text, Shown, Load) : string(Text)
   => (string(Shown), runnable_load(Load))
   # "@var{Shown} is the part of the text @var{Text} of a runnable code
   block that its playground cell shows, and @var{Load} what the cell
   loads into the playground.".

:- export(runnable_load/1).
:- regtype runnable_load(Load) # "@var{Load} is @tt{code(Code)}, where
   @tt{Code} is the program that a cell loads into the playground, or
   @tt{none} for a cell with nothing to load (a query, or a dynamic
   preview).".

runnable_load(code(Code)) :- string(Code).
runnable_load(none).

runnable_cell(Text, Shown, Load) :-
    text_lines(Text, Lines),
    cell(Lines, ShownLs0, Load0),
    trim_blank_lines(ShownLs0, ShownLs),
    lines_text(ShownLs, Shown),
    ( Load0 = code(Pre, Focus, Post) ->
        complete_code(Pre, Focus, Post, Code),
        Load = code(Code)
    ; Load = none
    ).

% Lines are either text(Line) or, for a "%! \begin{Name}" or
% "%! \end{Name}" line, mark(begin, Name, Line) or mark(end, Name, Line).
% The first clause that applies decides, in the order of scan_dyncell.
cell(Ls, Ls, none) :-
    block(Ls, dynpreview, _, _, _),
    !.
cell(Ls, Hint, code(Pre, Hint, Post)) :-
    block(Ls, hint, Pre, Hint, After),
    next_block(After, solution, _, Post),
    !.
cell(Ls, Code, code(Pre, Code, Post)) :-
    block(Ls, code, Pre, Code, After),
    next_block(After, opts, _, AfterOpts),
    !,
    ( next_block(AfterOpts, solution, _, Post0) -> Post = Post0
    ; Post = AfterOpts
    ).
cell(Ls, Focus, code(Pre, Focus, Post)) :-
    ( block(Ls, focus, Pre, Focus, Post)
    ; block(Ls, miniplayground, Pre, Focus, Post)
    ),
    !.
cell(Ls, Ls, none) :-
    query(Ls),
    !.
cell(Ls, Ls, code([], Ls, [])).

% Ls is Pre, then the lines of block Name, then After.
block(Ls, Name, Pre, Body, After) :-
    append(Pre, [mark(begin, Name, _)|Ls1], Ls),
    append(Body, [mark(end, Name, _)|After], Ls1),
    !.

% Block Name comes next in Ls, after blank lines only.
next_block(Ls, Name, Body, After) :-
    skip_blank_lines(Ls, [mark(begin, Name, _)|Ls1]),
    append(Body, [mark(end, Name, _)|After], Ls1),
    !.

query(Ls) :-
    skip_blank_lines(Ls, [text(L)|_]),
    skip_blanks(L, "?-"||_).

% The program in the playground: the focused code, and around it the
% rest of the cell, set apart by comments.
complete_code(Pre0, Focus0, Post0, Code) :-
    trim_blank_lines(Pre0, Pre),
    trim_blank_lines(Focus0, Focus),
    trim_blank_lines(Post0, Post),
    ( Pre = [] -> Ls1 = Ls2
    ; append(Pre, [text(""), text("% << end of preamble, next is focused code >>"), text("")|Ls2], Ls1)
    ),
    ( Post = [] -> Ls3 = []
    ; Ls3 = [text(""), text("% << end of focused code, next is postamble >>"), text("")|Post]
    ),
    append(Focus, Ls3, Ls2),
    lines_text(Ls1, Code0),
    append(Code0, "\n", Code).

% ---------------------------------------------------------------------------

text_lines(Text, [Line|Lines]) :-
    append(Cs, [0'\n|Rest], Text),
    !,
    line(Cs, Line),
    text_lines(Rest, Lines).
text_lines(Text, [Line]) :-
    line(Text, Line).

line(Cs, Line) :-
    ( marker(Cs, Dir, Name) -> Line = mark(Dir, Name, Cs)
    ; Line = text(Cs)
    ).

marker("%!"||Cs0, Dir, Name) :-
    skip_blanks(Cs0, Cs1),
    ( append("\\begin{", Cs2, Cs1) -> Dir = begin
    ; append("\\end{", Cs2, Cs1) -> Dir = end
    ),
    append(NameS, "}"||_, Cs2),
    !,
    atom_codes(Name, NameS).

lines_text([], "").
lines_text([L|Ls], Text) :-
    line_codes(L, Cs),
    ( Ls = [] -> Text = Cs
    ; lines_text(Ls, Text0),
      append(Cs, "\n"||Text0, Text)
    ).

line_codes(text(Cs), Cs).
line_codes(mark(_, _, Cs), Cs).

trim_blank_lines(Ls0, Ls) :-
    skip_blank_lines(Ls0, Ls1),
    reverse_skip_blank_lines(Ls1, Ls).

skip_blank_lines([text(L)|Ls0], Ls) :-
    skip_blanks(L, ""),
    !,
    skip_blank_lines(Ls0, Ls).
skip_blank_lines(Ls, Ls).

reverse_skip_blank_lines(Ls0, Ls) :-
    append(Ls1, [text(L)], Ls0),
    skip_blanks(L, ""),
    !,
    reverse_skip_blank_lines(Ls1, Ls).
reverse_skip_blank_lines(Ls, Ls).

skip_blanks([C|Cs0], Cs) :-
    blank(C),
    !,
    skip_blanks(Cs0, Cs).
skip_blanks(Cs, Cs).

blank(0' ).
blank(0'\t).
blank(0'\r).
