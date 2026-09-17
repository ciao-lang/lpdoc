:- module('autodoc_runnable.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for runnable code blocks").

:- doc(module, "Tests for @pred{runnable_cell/3}: the part of a runnable
   code block that is shown, and the code that is loaded into the
   playground, which have to be those of the playground cell.").

:- use_module(lpdoc(autodoc_runnable), [runnable_codeblock/2, runnable_cell/3]).
runnable_codeblock(Lang, Attr) :- autodoc_runnable:runnable_codeblock(Lang, Attr).
runnable_cell(Text, Shown, Load) :- autodoc_runnable:runnable_cell(Text, Shown, Load).

% ---------------------------------------------------------------------------
:- doc(section, "Runnable code blocks").

:- test runnable_codeblock(L, A) : (L = "ciao", A = "runnable")
   # "The runnable attribute makes a block runnable.".

:- test runnable_codeblock(L, A) : (L = "ciao_runnable", A = "")
   # "So does the deprecated ciao_runnable language.".

:- test runnable_codeblock(L, A) : (L = "ciao", A = "") + fails
   # "A plain code block is not runnable.".

:- test runnable_codeblock(L, A) : (L = "js", A = "exec") + fails
   # "Nor is a block with other attributes.".

% ---------------------------------------------------------------------------
:- doc(section, "Cells").

:- test runnable_cell(T, S, L) : (T = "\napp([],L,L).\n\n")
   => (S = "app([],L,L).", L = code("app([],L,L).\n")) + not_fails
   # "Without markers, the whole text is shown and loaded, without the
   blank lines around it.".

:- test runnable_cell(T, S, L)
   : (T = ":- module(_, [p/1], []).\n%! \\begin{focus}\np(X) :- q(X).\n%! \\end{focus}\n\nq(a).\n")
   => (S = "p(X) :- q(X).",
       L = code(":- module(_, [p/1], []).\n\n% << end of preamble, next is focused code >>\n\np(X) :- q(X).\n\n% << end of focused code, next is postamble >>\n\nq(a).\n"))
   + not_fails
   # "Only the focused code is shown; the rest is loaded around it.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{focus}\np(a).\n%! \\end{focus}\nq(b).\n")
   => (S = "p(a).",
       L = code("p(a).\n\n% << end of focused code, next is postamble >>\n\nq(b).\n"))
   + not_fails
   # "Nothing before the focused code, no separator for it.".

:- test runnable_cell(T, S, L)
   : (T = "a.\n%!   \\begin{focus}\nb.\n%!\t\\end{focus}\n")
   => (S = "b.",
       L = code("a.\n\n% << end of preamble, next is focused code >>\n\nb.\n"))
   + not_fails
   # "Blanks may follow the %! of a marker.".

:- test runnable_cell(T, S, L)
   : (T = " %! \\begin{focus}\nb.\n %! \\end{focus}")
   => (S = " %! \\begin{focus}\nb.\n %! \\end{focus}",
       L = code(" %! \\begin{focus}\nb.\n %! \\end{focus}\n"))
   + not_fails
   # "A marker has to start its line.".

:- test runnable_cell(T, S, L)
   : (T = ":- test p(X) => (X = 1).\n%! \\begin{hint}\np(0).\n%! \\end{hint}\n\n%! \\begin{solution}\np(1).\n%! \\end{solution}\n")
   => (S = "p(0).",
       L = code(":- test p(X) => (X = 1).\n\n% << end of preamble, next is focused code >>\n\np(0).\n"))
   + not_fails
   # "An exercise shows its hint and loads it, never its solution.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{hint}\np(0).\n%! \\end{hint}\nr.\n%! \\begin{solution}\np(1).\n%! \\end{solution}")
   => (S = "%! \\begin{hint}\np(0).\n%! \\end{hint}\nr.\n%! \\begin{solution}\np(1).\n%! \\end{solution}",
       L = code("%! \\begin{hint}\np(0).\n%! \\end{hint}\nr.\n%! \\begin{solution}\np(1).\n%! \\end{solution}\n"))
   + not_fails
   # "A hint and a solution with code in between are not an exercise.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{code}\np(a).\n%! \\end{code}\n%! \\begin{opts}\nV = shfr\n%! \\end{opts}\n%! \\begin{solution}\np(b).\n%! \\end{solution}\nq.\n")
   => (S = "p(a).",
       L = code("p(a).\n\n% << end of focused code, next is postamble >>\n\nq.\n"))
   + not_fails
   # "An analysis exercise shows and loads its code, without the
   options or the solution.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{code}\np(a).\n%! \\end{code}\n\n%! \\begin{opts}\nV = shfr\n%! \\end{opts}\nq.\n")
   => (S = "p(a).",
       L = code("p(a).\n\n% << end of focused code, next is postamble >>\n\nq.\n"))
   + not_fails
   # "Likewise an analysis cell, without a solution.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{dynpreview}\n{}\n%! \\end{dynpreview}\n")
   => (S = "%! \\begin{dynpreview}\n{}\n%! \\end{dynpreview}", L = none)
   + not_fails
   # "A dynamic preview has nothing to load.".

:- test runnable_cell(T, S, L) : (T = "\n  ?- p(X).\n")
   => (S = "  ?- p(X).", L = none) + not_fails
   # "Neither has a query.".

:- test runnable_cell(T, S, L) : (T = "p(a). % ?- p(X).\n")
   => (S = "p(a). % ?- p(X).", L = code("p(a). % ?- p(X).\n")) + not_fails
   # "A query that does not start the text is part of the program.".
