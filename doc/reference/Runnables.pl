:- use_package([assertions]).

:- doc(filetype, documentation).
% :- doc(filetype, part).

:- doc(title, "Including Editable and Runnable Examples").

:- doc(author,"The Ciao Development Team").

:- doc(module,"

This section describes how to include editable and runnable code
blocks inside @apl{LPdoc} documents, to create interactive @em{Active
Logic Documents} (@apl{ALD}s). These code blocks can either run
embedded in the document or be loaded into the Prolog playground.

@section{Runnable Code Blocks}

A @em{runnable} code block is a special documentation code block where
the language is marked as @tt{ciao @{runnable@}}, as follows:

~~~
```ciao {runnable}
<<code>>
```
~~~

Or, in @apl{LPdoc} markup, the same block is written with the
@tt{@@codeblock} command, or included from a file with
@tt{@@includecode}:

~~~
@codeblock{ciao}{runnable}{
<<code>>
}

@includecode{ciao}{runnable}{<<file>>}
~~~

The code in @tt{@@codeblock} is taken literally, i.e., it is written
exactly as in a markdown code block, except that braces that are not
balanced have to be written @tt{@@@{} and @tt{@@@}} (and an @tt{@@}
before an @tt{@@} or a brace as @tt{@@@@}). The code can also be
included from a file.

These code fragments are automatically rendered as editable cells that
can be run, in place, embedded in the document, for
formats/backends that support this (typically @tt{html}), or which can
be loaded into a separate playground for other output formats.
Additional commands can be included within
the code which allow marking code areas specially to provide different
behaviors and functionality.  Below, we provide an overview of the
available commands along with a brief explanation for each:

@begin{itemize}

@item @bf{Focus}: The @tt{%! \\\\begin\\{focus\\}} and
  @tt{%! \\\\end\\{focus\\}} directives are used to selectively show
  certain sections of the code, while hiding the rest (typically
  module declarations, imports, or auxiliary code, tests, etc.).

  Example:
~~~
```ciao {runnable}
:- module(_, [qsort/2], []).
%! \\begin{focus}
qsort(Data, Out) :-
    qsort_(Data, Out, []).

qsort_([], R, R).
qsort_([X|L], R, R0) :-
    partition(L, X, L1, L2),
    qsort_(L2, R1, R0),
    qsort_(L1, R, [X|R1]).
%! \\end{focus}

partition([],_,[],[]).
partition([X|L],Y,[X|L1],L2) :-
    X =< Y, !,
    partition(L,Y,L1,L2).
partition([X|L],Y,L1,[X|L2]) :-
    partition(L,Y,L1,L2).
```
~~~

  Which produces the following cell:

```ciao {runnable}
:- module(_, [qsort/2], []).
%! \\begin{focus}
qsort(Data, Out) :-
    qsort_(Data, Out, []).

qsort_([], R, R).
qsort_([X|L], R, R0) :-
    partition(L, X, L1, L2),
    qsort_(L2, R1, R0),
    qsort_(L1, R, [X|R1]).
%! \\end{focus}

partition([],_,[],[]).
partition([X|L],Y,[X|L1],L2) :-
    X =< Y, !,
    partition(L,Y,L1,L2).
partition([X|L],Y,L1,[X|L2]) :-
    partition(L,Y,L1,L2).
```

  To reload or reset the code in this cell, simply @bf{click on the
  green tick mark or arrow} located in the top right corner of the
  pane. This functionality enables you to reload the code at any time.

  A cell has one focus block: if it has more, only the first one is
  used, and the others are loaded with the rest of the code (lpdoc
  warns about them). The same goes for the blocks of the exercises
  described below.

@item @bf{Hide}: The @tt{%! \\\\begin\\{hide\\}} and
  @tt{%! \\\\end\\{hide\\}} directives do the opposite: they mark the
  code that is loaded but not shown, which is simpler when that code
  is only at the start of the cell (e.g., the module declaration)
  and/or at its end (e.g., auxiliary predicates). There can be any
  number of hide blocks at the start, with only blank lines between
  them, and at the end; everything else is shown. For example, this
  cell shows and loads the same code as the one above:
~~~
```ciao {runnable}
%! \\begin{hide}
:- module(_, [qsort/2], []).
%! \\end{hide}
qsort(Data, Out) :-
    qsort_(Data, Out, []).

qsort_([], R, R).
qsort_([X|L], R, R0) :-
    partition(L, X, L1, L2),
    qsort_(L2, R1, R0),
    qsort_(L1, R, [X|R1]).

%! \\begin{hide}
partition([],_,[],[]).
partition([X|L],Y,[X|L1],L2) :-
    X =< Y, !,
    partition(L,Y,L1,L2).
partition([X|L],Y,L1,[X|L2]) :-
    partition(L,Y,L1,L2).
%! \\end{hide}
```
~~~

  Hiding code between code that is shown is not supported: such a
  cell is shown whole, markers included, and lpdoc warns about it.
  Hide blocks are for plain code cells: in a cell with a focus block,
  or in an exercise, those blocks decide what is shown.

  A code cell with nothing to show, because all its code is hidden or
  its focus block is empty, is not shown at all, not even as an empty
  editor, and since it has no button its code is loaded with the page,
  as with @tt{autoload} (see below). This is for code that only other
  cells use, such as the queries on a slide that shows just an
  explanation and a query. If the code does not load, its messages are
  shown in the place of the cell. The other output formats print
  nothing for it, not even its link. A cell with no code at all is
  still an empty editor, and so is an exercise with an empty hint,
  where the student writes.



@item @bf{Queries}: A query cell is specified by a runnable code block
  where the code begins with `?-`. Example:

~~~
```ciao {runnable}
?- qsort([1,5,4,2,3],X).
```
~~~

  Which produces: 

```ciao {runnable}
?- qsort([1,5,4,2,3],X).
```

  There is essentially one toplevel per page (only mini playgrounds,
  described below, have their own); all programs in a given
  @apl{ALD} page are loaded into this toplevel and all queries in the
  page are executed in that toplevel, against all the code (possibly
  separate modules) that has been loaded into the toplevel at that
  point. Where two cells define the same predicate, a query uses that
  of the nearest one above it, as the page is read, even if the other
  was loaded later. A cell that declares the same module as one above
  it is a new version of that module: the queries below it use it, and
  those above it the earlier one. When code above a query is loaded
  after the query ran (e.g., after the code was changed), the answers
  of the query are dimmed, since running the query again may give
  other answers; they are shown again as usual if the query is run
  again, or when the code is loaded unchanged.

@item Interactive @bf{exercises}: Interactive cells can be easily
  configured to serve as exercises, where the reader can
  provide or edit the code, which can then be played with or checked
  automaticaly against expectations. Instructions can be added 
  either in the text surrounding the ecxecutable cell(s),  or as
  comments in the code itself in the cells. The code can also contain
  hints to the solution, such as partially completed predicates,
  predicates that need fixing, etc. The behavior of the code can be
  checked for example by including test assertions (unit tests)
  in the code. Clicking on the @bf{yellow face} icon executes the code,
  including the execution of hidden unit tests, which then provide
  feedback to the reader.


@comment{If the reader wishes to give up and view the solution, they can
  request it, and the proposed solution will be displayed.}

  Segments enclosed within hint directives function similarly to focus
  segments, and are used typically to offer the hints or instructions
  mentioned above. However, the reader can also ask to see the
  solution, marked by solution directives: it is then shown below the
  cell, and can be copied into it. As with focus segments, the rest of
  the code, before the hint, after the solution, or between them (such
  as unit tests), is not shown, but is loaded with the code in the
  cell.

  Example:
~~~
```ciao {runnable}
%! \\begin{hint}
Proposed exercise
%! \\end{hint}

(Optional) Unit tests

%! \\begin{solution}
Solution
%! \\end{solution}
```
~~~

@item @bf{Mini playgrounds}: The @tt{%! \\\\begin\\{miniplayground\\}}
  and @tt{%! \\\\end\\{miniplayground\\}} directives make the cell a
  small playground: an editor and a toplevel side by side, where the
  code is loaded again as it is edited and queries are typed in the
  toplevel. Unlike the other cells, each mini playground has a
  toplevel of its own: the queries of the page do not see its code,
  its queries do not see the code of the page, and debugging it or
  aborting one of its queries does not affect the other cells. As
  with focus, the code before and after the directives is loaded but
  not shown.

  A toplevel takes memory and time to start, so a mini playground
  starts its toplevel when the page loads only if it is in view, and
  otherwise when it is first used. At most three run at once in a
  page: when another one starts, the toplevel of the one used least
  recently is stopped (unless it is running a query, showing
  solutions, or debugging), and it starts again when that one is
  used.

  Two words after @tt{runnable} add buttons of the playground above
  the editor. @tt{debug} adds the debug button, which turns source
  debugging of the code on and off: the goal being run is then marked
  in the editor, and the toplevel has buttons to creep, leap, skip,
  retry or fail. @tt{examples} adds the menu of examples, which
  replace the code. For example:
~~~
```ciao {runnable debug}
:- module(_, [len/2], []).
%! \\begin{miniplayground}
len([], 0).
len([_|Xs], N) :-
    len(Xs, N0),
    N is N0+1.
%! \\end{miniplayground}
```
~~~

  Which produces the cell below. Press the debug button and type a
  query such as `len([a,b], N).` in the toplevel to follow it step by
  step:

```ciao {runnable debug}
:- module(_, [len/2], []).
%! \\begin{miniplayground}
len([], 0).
len([_|Xs], N) :-
    len(Xs, N0),
    N is N0+1.
%! \\end{miniplayground}
```

@end{itemize}

In @tt{html}, the up and down arrows (also @key{C-p} and @key{C-n}
with the Emacs keys) go on from the first line of a cell to the last
line of the cell above, and from its last line to the first line of
the cell below, skipping the text in between and the cells that are
not shown (e.g., in slide mode, those of other slides). A query cell
is gone through in the same way, its answers included, and the
queries run there before are recalled with @key{M-p} and @key{M-n}
(@key{Meta} is @key{Alt}, or @key{Option} on a Mac).

Also in @tt{html}, each cell has a button at its top right, next to
its other buttons, that copies its code to the clipboard: the code
shown in its editor, with the changes made by the reader (so, of a
cell with a focus block, only that part, and of an exercise, only
its hint), or, in a query cell, the query, without the @tt{?-}
prompt, ready to be pasted in a toplevel. A mini playground has it
at the top right of its editor, and another one at the top right of
its toplevel, which copies the queries and answers shown there. The
option @tt{copy=no}, as in `ciao @{runnable copy=no@}`, leaves these
buttons out of a cell, and the command @tt{@@cellopts@{copy=no@}},
anywhere in the document, out of all its cells, except those marked
@tt{copy=yes}.

A document with runnable cells also has in @tt{html} a settings menu,
the gear button after the theme button of its navigation bar, with the
settings of the playground (see its manual): the key bindings of the
cells (the @em{Emacs} ones, or those of the system) and the time limit
of queries. The browser remembers them, for all the documents of the
same site and its playground.

In the output formats in which code cannot run, such as @tt{pdf} or
@tt{info}, a runnable code block shows the same code as its cell
(e.g., only the focused part, or the hint of an exercise, but not
its solution), under a @em{Load in playground} link. The link opens
the Ciao playground with the complete code of the cell, as the button
of the same name does in @tt{html}. In @tt{pdf} the link is the text
itself, while in @tt{info} its URL is given in a footnote. A query
cell shows just the query, with no link.

The link can also carry the name of the file the code comes from, and
the mode in which the playground opens it, given as options after
@tt{runnable}, as in `ciao @{runnable filename=append.pl@}` or
`ciao @{runnable ext=.md@}`. A block included with @tt{@@includecode}
takes the name, as written, from the file it includes, and by default
the mode is given by the extension of that name. A file that is not a
program, such as an @apl{ALD} in a @tt{.md} file, is then shown and
loaded whole.

Other options say how the playground opened by the link (and by the
button in @tt{html}) is shown: @tt{layout=} gives the panes, using the
keys of its layout menu (@tt{E} for the editor, @tt{T} for the
toplevel, and @tt{P}, @tt{Pt} or @tt{Pw} for the preview, normal, tall
or wide), @tt{presentation=yes} or @tt{no} says whether it opens in
presentation mode (done by default for a document), @tt{menus=hidden}
hides the header and the menus above the editor, @tt{slides=yes}
with @tt{page=}@em{N} opens the preview of a document in slide mode,
at slide @em{N}, and @tt{theme=light}, @tt{dark} or @tt{system} gives
the theme it is shown in. Without @tt{theme=}, the button in
@tt{html} opens the playground in the theme chosen for the document
by the reader, if any (see the theme button and @tt{?theme=} in
@ref{Accessing manuals}). It also gives the playground the key
bindings and the time limit of queries chosen in the settings menu of
the document, if any (the time limit given with @tt{timeout=} instead,
if the block has one), which the playground uses in that tab without
changing the choices saved in it. For example, the playground opened
from `ciao @{runnable layout=E,T menus=hidden@}` shows only the editor
and the toplevel.

Finally, cells can be loaded, or run, with the page. In @tt{html}, the
code of a block marked @tt{autoload}, as in `ciao @{runnable
autoload@}`, is loaded when the page is loaded, doing what its button
does (load the code, or run its tests and load it), as is that of a
cell with nothing to show (see @bf{Hide} above), and a query marked
@tt{autorun} is run then. This is done in the order of the page, each
cell waiting for the one before, so that a cell can use what the cells
above it define, and a query can be run against them without having
to load them first by hand. The parts of a file (cells with the same
@tt{filename=}) are loaded together, once. The output of a load is
only shown if there are errors, so that the page does not move as the
cells load. A query left waiting for more solutions is accepted when a
later cell needs the toplevel, as when they are run by hand, and the
last one is left open, so that its other solutions can be asked for.
@tt{autoload} applies only to code (not to exercises, nor to queries),
and @tt{autorun} only to queries; elsewhere they are ignored, with a
warning in the browser console. In the preview of a document in the
playground these cells are also loaded, but without holding up the
next preview. The other output formats ignore both options.

A query that takes too long is aborted, by default after 200 seconds
(or after the time limit chosen in the settings menu, see above).
@tt{timeout=}@em{S} gives the queries of a cell, including those run
to load its code, a time limit of @em{S} seconds of their own, 0 for
none, as in `ciao @{runnable timeout=600@}`. While a cell runs, a
spinner replaces the mark of its button. If it takes a while, a line
over the bottom of a code cell says what it is doing (e.g., running
its tests), with a button to abort it; the output of an aborted cell
is shown, with the reason. Aborting restarts the process, so nothing
is loaded anymore: the marks of the code cells are reset, and what the
page loads and runs by itself (@tt{autoload} and @tt{autorun}) is
done again, except the aborted cell, until it is edited or run to the
end (so that it cannot abort the page in a loop).

@section{Other Dynamic Blocks}

Language tags allow the following additional annotations to interact
with the browser using Javascript and/or Prolog code running through
WebAssembly.

@begin{alert}
The following are experimental features whose API may change in future
versions. Usage requires knowledge of HTML, Javascript (and some
internals of `ciao_playground.js`).
@end{alert}

@begin{itemize}

@item @bf{js @{exec@}}: Escape mechanism to allow execution of
  arbitrary Javascript code. The text within code block is executed at
  document initialization (following the sequential order of
  playground cells) as a Javascript asynchronous function with
  implicit argument @tt{pg} to access the parent playground cell.
  Typically this is done as:
~~~
```js {exec}
<<JSCODE>>
```
~~~

Example (when included, the HTML document will turn upside-down):
~~~
```js {exec}
document.body.style.transform = \"rotate(180deg);\";
```
~~~

@item @bf{dynpreview}:
  Allow dynamically generated HTML fragments. See for example
  `catalog_ui/bundles_dyn.pl` in the website bundle. It requires a
  JSON structure that is passed to `setup_dynpreview` (see
  `ciao_playground.js`). For example:

~~~
```ciao {runnable}
%! \\begin{dynpreview}
{
  \"render_pred\": \"bundles_dyn:render\",
  \"state_hash\": true,
  \"depends\": [\"ciaowasm\", \"website\", \"lpdoc\"],
  \"on_init\": [\"use_module(catalog_ui(bundles_dyn))\"]
}
%! \\end{dynpreview}
```
~~~

The `render_pred` field specifies the predicate that will generate the
HTML contents (as a string, e.g., using @lib{pillow}). The
`state_hash` field specifies if the URL hash is passed as parameter
(e.g., to maintain a state). The rest of fields indicate the bundle
dependencies and initialization goals.

@end{itemize}

@section{Examples}

The following example shows a programming task with some initial
hints, a valid solution (there may be others), and some tests
to validate the user code:

~~~
```ciao {runnable}
:- module(_, _, [assertions]).

:- test factorial(A, B) : (A = 0) => (B = 1) + (not_fails, is_det).
:- test factorial(A, B) : (A = 1) => (B = 1) + (not_fails, is_det).
:- test factorial(A, B) : (A = 2) => (B = 2) + (not_fails, is_det).
:- test factorial(A, B) : (A = 3) => (B = 6) + (not_fails, is_det).
:- test factorial(A, B) : (A = 4) => (B = 24) + (not_fails, is_det).
:- test factorial(A, B) : (A = 5) => (B = 120) + (not_fails, is_det).
:- test factorial(A, B) : (A = 0, B = 0) + (fails, is_det).
:- test factorial(A, B) : (A = 5, B = 125) + (fails, is_det).
:- test factorial(A, B) : (A = -1) + (fails, is_det).

%! \\begin{hint}
% TASK 1 - Rewrite with Prolog arithmetic 
factorial(0,s(0)).    % TODO: Replace s(0) by 1
factorial(M,F) :-     % TODO: Make sure that M > 0
    M = s(N),         % TODO: Compute N from M using is/2 (note that N is 
    factorial(N,F1),  %       unbound, so you need to compute N from M!)
    times(M,F1,F).    % TODO: Replace times/3 by a call to is/2 (using *)
% When you are done, press the circle (\"Run tests\") or the arrow 
% (\"Load into playground\").
%! \\end{hint}

%! \\begin{solution}
factorial(0,1). 
factorial(N,F) :-
    N > 0,
    N1 is N-1,
    factorial(N1,F1),
    F is F1*N.
%! \\end{solution}
```
~~~

This produces the following cell:

```ciao {runnable}
:- module(_, _, [assertions]).

:- test factorial(A, B) : (A = 0) => (B = 1) + (not_fails, is_det).
:- test factorial(A, B) : (A = 1) => (B = 1) + (not_fails, is_det).
:- test factorial(A, B) : (A = 2) => (B = 2) + (not_fails, is_det).
:- test factorial(A, B) : (A = 3) => (B = 6) + (not_fails, is_det).
:- test factorial(A, B) : (A = 4) => (B = 24) + (not_fails, is_det).
:- test factorial(A, B) : (A = 5) => (B = 120) + (not_fails, is_det).
:- test factorial(A, B) : (A = 0, B = 0) + (fails, is_det).
:- test factorial(A, B) : (A = 5, B = 125) + (fails, is_det).
:- test factorial(A, B) : (A = -1) + (fails, is_det).

%! \\begin{hint}
% TASK 1 - Rewrite with Prolog arithmetic 
factorial(0,s(0)).    % TODO: Replace s(0) by 1
factorial(M,F) :-     % TODO: Make sure that M > 0
    M = s(N),         % TODO: Compute N from M using is/2 (note that N is 
    factorial(N,F1),  %       unbound, so you need to compute N from M!)
    times(M,F1,F).    % TODO: Replace times/3 by a call to is/2 (using *)
% When you are done, press the circle (\"Run tests\") or the arrow
% (\"Load into playground\").
%! \\end{hint}

%! \\begin{solution}
factorial(0,1). 
factorial(N,F) :-
    N > 0,
    N1 is N-1,
    factorial(N1,F1),
    F is F1*N.
%! \\end{solution}
```

Note that the example also shows how tests can be included, hints and
solutions provided, etc. The following example further illustrates the
use of @tt{%! \\\\begin\\{focus\\}} and @tt{%! \\\\end\\{focus\\}} directives
to show only some parts of the code:

~~~
```ciao {runnable}
:- module(_, _, [assertions,sr/bfall]).
%! \\begin{focus}
factorial(0,s(0)).
factorial(s(N),F) :-
    factorial(N,F1),
    times(s(N),F1,F).
%! \\end{focus}

nat_num(0).
nat_num(s(X)) :- nat_num(X).

times(0,Y,0) :- nat_num(Y).
times(s(X),Y,Z) :- plus(W,Y,Z), times(X,Y,W).

plus(0,Y,Y) :- nat_num(Y).
plus(s(X),Y,s(Z)) :- plus(X,Y,Z).
```
~~~

results in:

```ciao {runnable}
:- module(_, _, [assertions,sr/bfall]).
%! \\begin{focus}
factorial(0,s(0)).
factorial(s(N),F) :-
    factorial(N,F1),
    times(s(N),F1,F).
%! \\end{focus}

nat_num(0).
nat_num(s(X)) :- nat_num(X).

times(0,Y,0) :- nat_num(Y).
times(s(X),Y,Z) :- plus(W,Y,Z), times(X,Y,W).

plus(0,Y,Y) :- nat_num(Y).
plus(s(X),Y,s(Z)) :- plus(X,Y,Z).
```

Programs can be modules or 'user' (i.e., non-modular) code. The focus
facility can be used as shown above to select whether boilerplate
lines (such as, e.g., module declarations, imports, auxiliary code,
etc.) are shown in the output or not.

Finally, the following are examples of runnable and editable queries:

~~~
```ciao {runnable}
?- factorial(X,s(s(s(s(s(s(0))))))).
```
~~~

resulting in: 

```ciao {runnable}
?- factorial(X,s(s(s(s(s(s(0))))))).
``` 

As mentioned before, there is essentially one toplevel per page; all
programs in a given @apl{ALD} are loaded into this toplevel and all
queries in the page are executed in that toplevel, against all the
code (possibly separate modules) that has been loaded into the
toplevel at that point.

You can consult the subparts below to view a complete example,
including the full source code and generated output.
").


% @section{Full page example}
% 
% The following pointers provide a complete example of a class exercise
% that uses embedded code, showing the full source and the full output:
% 
% @begin{itemize}
% @item This is the [source of the page (written in this case in markdown)](/ciao/build/doc/lpdoc.html/factorial_peano_iso_source.html)
% @item and this is the [ALD produced by LPdoc](/ciao/build/doc/lpdoc.html/factorial_peano_iso.html).
% @end{itemize}

