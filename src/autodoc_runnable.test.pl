:- module('autodoc_runnable.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for runnable code blocks").

:- doc(module, "Tests for @pred{runnable_cell/3}: the part of a runnable
   code block that is shown, and the code that is loaded into the
   playground, which have to be those of the playground cell. Also for
   the options that the attributes of a block give to the link.").

:- use_module(lpdoc(autodoc_runnable), [runnable_codeblock/2, runnable_url_opts/2,
    runnable_include_attr/4, runnable_cell/3, runnable_block/4]).
runnable_codeblock(Lang, Attr) :- autodoc_runnable:runnable_codeblock(Lang, Attr).
runnable_url_opts(Attr, Opts) :- autodoc_runnable:runnable_url_opts(Attr, Opts).
runnable_include_attr(Lang, Attr0, File, Attr) :-
    autodoc_runnable:runnable_include_attr(Lang, Attr0, File, Attr).
runnable_cell(Text, Shown, Load) :- autodoc_runnable:runnable_cell(Text, Shown, Load).
runnable_block(Text, Opts, Shown, Load) :-
    autodoc_runnable:runnable_block(Text, Opts, Shown, Load).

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

:- test runnable_codeblock(L, A) : (L = "ciao", A = "runnable filename=app.pl")
   # "Options may follow the runnable attribute.".

:- test runnable_codeblock(L, A) : (L = "ciao", A = "filename=app.pl") + fails
   # "Options alone do not make a block runnable.".

% ---------------------------------------------------------------------------
:- doc(section, "Options for the link").

:- test runnable_url_opts(A, O) : (A = "runnable") => (O = []) + not_fails
   # "No options in the attributes, none for the link.".

:- test runnable_url_opts(A, O) : (A = "runnable filename=ex/app.pl")
   => (O = [filename("ex/app.pl"), ext('.pl')]) + not_fails
   # "The extension is that of the file name.".

:- test runnable_url_opts(A, O) : (A = " runnable  filename=nb.md ext=pl ")
   => (O = [filename("nb.md"), ext('.pl')]) + not_fails
   # "A given extension takes precedence, written with or without its dot.".

:- test runnable_url_opts(A, O) : (A = "runnable filename=v1.2/plain")
   => (O = [filename("v1.2/plain")]) + not_fails
   # "A dot in a directory name does not start an extension.".

:- test runnable_url_opts(A, O) : (A = "runnable ext=.md")
   => (O = [ext('.md')]) + not_fails
   # "An extension can be given without a name.".

:- test runnable_url_opts(A, O)
   : (A = "runnable menus=hidden filename=nb.md autoload layout=E,Pw")
   => (O = [filename("nb.md"), ext('.md'), layout("E,Pw"), menus("hidden")]) + not_fails
   # "So can how the playground is shown, in the order of its URL.".

:- test runnable_url_opts(A, O)
   : (A = "runnable presentation=no slides=yes page=2 colour=red")
   => (O = [presentation("no"), slides("yes"), page("2")]) + not_fails
   # "Other options are left out.".

:- test runnable_include_attr(L, A0, F, A)
   : (L = "ciao", A0 = "runnable", F = "ex/app.pl")
   => (A = "runnable filename=ex/app.pl") + not_fails
   # "A runnable block included from a file records the name as written.".

:- test runnable_include_attr(L, A0, F, A)
   : (L = "ciao_runnable", A0 = "", F = "app.pl")
   => (A = "filename=app.pl") + not_fails
   # "Also with the deprecated language.".

:- test runnable_include_attr(L, A0, F, A)
   : (L = "ciao", A0 = "runnable filename=other.pl", F = "app.pl")
   => (A = "runnable filename=other.pl") + not_fails
   # "A name given in the attributes is kept.".

:- test runnable_include_attr(L, A0, F, A) : (L = "ciao", A0 = "", F = "app.pl")
   => (A = "") + not_fails
   # "A block that is not runnable is left alone.".

:- test runnable_include_attr(L, A0, F, A)
   : (L = "ciao", A0 = "runnable", F = "my app.pl")
   => (A = "runnable") + not_fails
   # "A name with blanks, which would not be one attribute, is left out.".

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
   => (S = "p(0).", L = code("p(0).\n\n% << end of focused code, next is postamble >>\n\nr.\n"))
   + not_fails
   # "Code between the hint and the solution (e.g., tests) is loaded after
   the hint, with the rest of the cell.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{hint}\np(0).\n%! \\end{hint}\n\n:- test p(X) => (X = 1).\n\n%! \\begin{solution}\np(1).\n%! \\end{solution}\n\nq.\n")
   => (S = "p(0).",
       L = code("p(0).\n\n% << end of focused code, next is postamble >>\n\n:- test p(X) => (X = 1).\n\nq.\n"))
   + not_fails
   # "The code after the solution follows it, after a blank line (as in
   the schematic example of the manual).".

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
   : (T = "%! \\begin{code}\np(a).\n%! \\end{code}\n%! \\begin{opts}\nV = shfr\n%! \\end{opts}\nr.\n%! \\begin{solution}\np(b).\n%! \\end{solution}\nq.\n")
   => (S = "p(a).",
       L = code("p(a).\n\n% << end of focused code, next is postamble >>\n\nr.\n\nq.\n"))
   + not_fails
   # "In an analysis exercise, the solution may also come after other code.".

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

:- test runnable_block(T, O, S, L)
   : (T = "# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```\n",
      O = [filename("nb.md"), ext('.md')])
   => (S = "# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```",
       L = code("# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```\n"))
   + not_fails
   # "A document is shown and loaded whole, with the markers of its own
   blocks.".

:- test runnable_block(T, O, S, L)
   : (T = "a.\n%! \\begin{focus}\nb.\n%! \\end{focus}\n",
      O = [filename("app.pl"), ext('.pl')])
   => (S = "b.", L = code("a.\n\n% << end of preamble, next is focused code >>\n\nb.\n"))
   + not_fails
   # "A program is a cell as usual.".
