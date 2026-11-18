:- module('autodoc_runnable.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for runnable code blocks").

:- doc(module, "Tests for @pred{runnable_cell/3}: the part of a runnable
   code block that is shown, and the code that is loaded into the
   playground, which have to be those of the playground cell. Also for
   the options that the attributes of a block give to the link.").

:- use_module(lpdoc(autodoc_runnable), [runnable_codeblock/2, runnable_url_opts/2,
    runnable_include_attr/4, runnable_cell/3, runnable_cell/4, runnable_block/4]).
runnable_codeblock(Lang, Attr) :- autodoc_runnable:runnable_codeblock(Lang, Attr).
runnable_url_opts(Attr, Opts) :- autodoc_runnable:runnable_url_opts(Attr, Opts).
runnable_include_attr(Lang, Attr0, File, Attr) :-
    autodoc_runnable:runnable_include_attr(Lang, Attr0, File, Attr).
:- set_prolog_flag(multi_arity_warnings, off).
runnable_cell(Text, Shown, Load) :- autodoc_runnable:runnable_cell(Text, Shown, Load).
runnable_cell(Text, Shown, Load, Ws) :- autodoc_runnable:runnable_cell(Text, Shown, Load, Ws).
:- set_prolog_flag(multi_arity_warnings, on).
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

:- test runnable_url_opts(A, O) : (A = "runnable theme=dark layout=E")
   => (O = [layout("E"), theme("dark")]) + not_fails
   # "And the theme, last.".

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

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\n:- module(_, _).\n%! \\end{hide}\n\np(a).\n")
   => (S = "p(a).",
       L = code(":- module(_, _).\n\n% << end of preamble, next is focused code >>\n\np(a).\n"),
       W = [])
   + not_fails
   # "Hidden code at the start is loaded before the code shown.".

:- test runnable_cell(T, S, L, W)
   : (T = "p(X) :- q(X).\n\n%! \\begin{hide}\nq(a).\n%! \\end{hide}\n")
   => (S = "p(X) :- q(X).",
       L = code("p(X) :- q(X).\n\n% << end of focused code, next is postamble >>\n\nq(a).\n"),
       W = [])
   + not_fails
   # "Hidden code at the end is loaded after it.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\n:- module(_, [p/1]).\n%! \\end{hide}\np(X) :- q(X).\n%! \\begin{hide}\nq(a).\n%! \\end{hide}\n")
   => (S = "p(X) :- q(X).",
       L = code(":- module(_, [p/1]).\n\n% << end of preamble, next is focused code >>\n\np(X) :- q(X).\n\n% << end of focused code, next is postamble >>\n\nq(a).\n"),
       W = [])
   + not_fails
   # "Code can be hidden at both ends.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\n:- module(_, _).\n%! \\end{hide}\n\n%! \\begin{hide}\n% Title\n%! \\end{hide}\np.\n")
   => (S = "p.",
       L = code(":- module(_, _).\n\n% Title\n\n% << end of preamble, next is focused code >>\n\np.\n"),
       W = [])
   + not_fails
   # "Several hide blocks with only blank lines between them are hidden
   together, a blank line apart.".

:- test runnable_cell(T, S, L, W)
   : (T = "a.\n%! \\begin{hide}\nb.\n%! \\end{hide}\nc.\n")
   => (S = "a.\n%! \\begin{hide}\nb.\n%! \\end{hide}\nc.",
       L = code("a.\n%! \\begin{hide}\nb.\n%! \\end{hide}\nc.\n"),
       W = [shown_hide])
   + not_fails
   # "A hide block between code that is shown is not supported: the cell
   is shown whole, with a warning.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\na.\n%! \\end{hide}\nb.\n%! \\begin{hide}\nc.\n%! \\end{hide}\nd.\n")
   => (S = "%! \\begin{hide}\na.\n%! \\end{hide}\nb.\n%! \\begin{hide}\nc.\n%! \\end{hide}\nd.",
       L = code("%! \\begin{hide}\na.\n%! \\end{hide}\nb.\n%! \\begin{hide}\nc.\n%! \\end{hide}\nd.\n"),
       W = [shown_hide])
   + not_fails
   # "Also when another one is at the start.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\n:- module(_, _).\n%! \\end{hide}\n%! \\begin{focus}\np.\n%! \\end{focus}\n")
   => (S = "p.",
       L = code("%! \\begin{hide}\n:- module(_, _).\n%! \\end{hide}\n\n% << end of preamble, next is focused code >>\n\np.\n"),
       W = [])
   + not_fails
   # "A focus block decides the cell: hide blocks outside it are hidden
   with the rest.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{focus}\np.\n%! \\begin{hide}\nq.\n%! \\end{hide}\n%! \\end{focus}\n")
   => (S = "p.\n%! \\begin{hide}\nq.\n%! \\end{hide}",
       L = code("p.\n%! \\begin{hide}\nq.\n%! \\end{hide}\n"),
       W = [shown_hide])
   + not_fails
   # "But one inside it is shown, with a warning.".

:- test runnable_cell(T, S, L, W)
   : (T = "a.\n%! \\begin{focus}\nb.\n%! \\end{focus}\nc.\n%! \\begin{focus}\nd.\n%! \\end{focus}\ne.\n")
   => (S = "b.",
       L = code("a.\n\n% << end of preamble, next is focused code >>\n\nb.\n\n% << end of focused code, next is postamble >>\n\nc.\n%! \\begin{focus}\nd.\n%! \\end{focus}\ne.\n"),
       W = [repeated(focus)])
   + not_fails
   # "Only the first focus block is used, with a warning about the others,
   which are loaded with the rest.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hint}\np(0).\n%! \\end{hint}\n%! \\begin{hint}\np(2).\n%! \\end{hint}\n%! \\begin{solution}\np(1).\n%! \\end{solution}\n")
   => (S = "p(0).",
       L = code("p(0).\n\n% << end of focused code, next is postamble >>\n\n%! \\begin{hint}\np(2).\n%! \\end{hint}\n"),
       W = [repeated(hint)])
   + not_fails
   # "Likewise the first hint of an exercise.".

:- test runnable_cell(T, S, L, W)
   : (T = "%! \\begin{hide}\n:- module(_, _).\nq(a).\n%! \\end{hide}\n")
   => (S = none,
       L = code(":- module(_, _).\nq(a).\n\n% << end of preamble, next is focused code >>\n\n"),
       W = [])
   + not_fails
   # "A cell with all its code hidden shows nothing, not even an empty
   editor.".

:- test runnable_cell(T, S, L, W)
   : (T = "a.\n%! \\begin{focus}\n%! \\end{focus}\n")
   => (S = none,
       L = code("a.\n\n% << end of preamble, next is focused code >>\n\n"),
       W = [])
   + not_fails
   # "Nor does one whose focus block is empty.".

:- test runnable_cell(T, S, L) : (T = "\n\n")
   => (S = "", L = code("\n")) + not_fails
   # "A cell with nothing to load either is an empty editor.".

:- test runnable_cell(T, S, L)
   : (T = "%! \\begin{hint}\n%! \\end{hint}\nr.\n%! \\begin{solution}\np(1).\n%! \\end{solution}\n")
   => (S = "") + not_fails
   # "So is an exercise with an empty hint, where the student writes.".

:- test runnable_block(T, O, S, L)
   : (T = "# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```\n",
      O = [filename("nb.md"), ext('.md')])
   => (S = "# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```",
       L = code("# Notebook\n\n```ciao {runnable}\n%! \\begin{focus}\np.\n%! \\end{focus}\n```\n"))
   + not_fails
   # "A document is shown and loaded whole, with the markers of its own
   blocks.".

:- test runnable_block(T, O, S, L)
   : (T = "%! \\begin{hide}\na.\n%! \\end{hide}\n", O = [ext('.md')])
   => (S = "%! \\begin{hide}\na.\n%! \\end{hide}", L = code(T))
   + not_fails
   # "Also when it has only hide markers.".

:- test runnable_block(T, O, S, L)
   : (T = "a.\n%! \\begin{focus}\nb.\n%! \\end{focus}\n",
      O = [filename("app.pl"), ext('.pl')])
   => (S = "b.", L = code("a.\n\n% << end of preamble, next is focused code >>\n\nb.\n"))
   + not_fails
   # "A program is a cell as usual.".
