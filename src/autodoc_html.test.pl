:- module('autodoc_html.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the HTML backend").

:- doc(module, "These tests run the @tt{lpdoc} command on a small
   module in a temporary directory, and check the @tt{index.json} that
   it writes in the directory of the HTML manual, for the tools that
   complete names or show help from the manuals (see
   @tt{write_json_index/1}): the entries for what the module defines,
   with their kind, module, link, head (with the names of the
   arguments), and the module they are reexported from, if they are.
   Others check the HTML of some of the markup.").

:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3, member/2]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).
:- use_module(library(system), [copy_file/2]).
:- use_module(library(pillow/json), [string_to_json/2]).

% ---------------------------------------------------------------------------
:- doc(section, "The entries of the index").

:- test index_has(E)
   : (E = [string("app"), 3, string("pred"), string("mylib"), string("mylib.html#app/3"),
           string("app(Xs,Ys,Zs)"), null])
   + not_fails
   # "A predicate, with the head of its usage.".

:- test index_has(E)
   : (E = [string("natural"), 1, string("regtype"), string("mylib"), string("mylib.html#natural/1"),
           string("natural(N)"), null])
   + not_fails
   # "A regular type.".

:- test index_has(E)
   : (E = [string("append"), 3, string("pred"), string("mylib"), string("mylib.html#append/3"),
           _, string("lists")])
   + not_fails
   # "A reexported predicate, with the module it comes from.".

:- test index_fields(Fs)
   : (Fs = [string("name"), string("arity"), string("kind"), string("module"),
            string("url"), string("head"), string("from")])
   + not_fails
   # "The names of the fields of the entries come with them.".

index_has(E) :-
    index(Index),
    member(entries = Es, Index),
    member(E, Es),
    !.

index_fields(Fs) :-
    index(Index),
    member(fields = Fs, Index).

% ---------------------------------------------------------------------------
:- doc(section, "The module").

test_module([
    ":- module(mylib, [app/3, natural/1], [assertions, regtypes]).",
    ":- doc(title, \"A small library\").",
    ":- reexport(library(lists), [append/3]).",
    "",
    ":- pred app(Xs, Ys, Zs) # \"@var{Zs} is @var{Ys} appended to @var{Xs}.\".",
    "app([], Y, Y).",
    "app([X|Xs], Y, [X|Zs]) :- app(Xs, Y, Zs).",
    "",
    ":- regtype natural(N) # \"@var{N} is a natural number.\".",
    "natural(0).",
    "natural(N) :- int(N), N > 0."]).

% The index of the manual of the module, as written by lpdoc (generated
% in a new temporary directory, removed afterwards)
index(Index) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(index_in(Dir, Index), Port),
    rmtempdir(Dir),
    port_call(Port).

index_in(Dir, Index) :-
    test_module(Lines),
    lines_text(Lines, Text),
    path_concat(Dir, 'mylib.pl', File),
    string_to_file(Text, File),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'html', 'mylib.pl'],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    path_concat(Dir, 'mylib.html/index.json', IndexFile),
    file_to_string(IndexFile, JSON),
    string_to_json(JSON, json(Index)).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).

% ---------------------------------------------------------------------------
:- doc(section, "The HTML of some of the markup").

:- test html_has(Lines, Str)
   : (Lines = ["Before.", "", "\\begin{center}", "Centered line.", "\\end{center}", "",
               "After."],
      Str = "<div class=\"lpdoc-center\"> Centered line. </div>")
   + not_fails
   # "A centered block (whose lines are centered by @tt{lpdoc.css}).".

:- test html_has(Lines, Str)
   : (Lines = ["- first", "- [x] second"],
      Str = "<li class=\"lpdoc-labeled\"><span class=\"lpdoc-itemlabel\">x</span>")
   + not_fails
   # "An item with a label of its own (set in place of the bullet by
      @tt{lpdoc.css}).".

:- test html_has(Lines, Str)
   : (Lines = ["\\title \\span{course}{Computational Logic} @br A course", "",
               "Text."],
      Str = "<title>Computational Logic")
   + not_fails
   # "A title with markup, which the page title has without it.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title Notes", "\\subtitle Lecture version", "", "Text."],
      Str = "<title>Notes &mdash; Lecture version</title>")
   + not_fails
   # "The page title has the subtitle, so that documents that differ
      only in it can be told apart.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title Notes", "\\subtitle First part", "\\subtitle (draft)", "", "Text."],
      Str = "<title>Notes &mdash; First part (draft)</title>")
   + not_fails
   # "All the subtitles.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title Notes", "", "Text."], Str = "<title>Notes</title>")
   + not_fails
   # "Just the title if there is no subtitle.".

:- test html_has(Lines, Str)
   : (Lines = ["left \\hfill right"],
      Str = "left <span class=\"lpdoc-hfill\"></span>right")
   + not_fails
   # "@@hfill is an empty span, which @tt{lpdoc.js} makes a spacer that
      fills its line.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "\\slides{4:3}", "", "Text."],
      Str = "<style>:root{--lpdoc-slide-ratio:4/3}@page landscape-page{size:297mm 222.75mm}</style>")
   + not_fails
   # "@@slides with a ratio gives the shape of the slides, to
      @tt{lpdoc.css} and to the page they are printed on, ...".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "\\slides{4:3}", "", "Text."], Str = "{slides:true}")
   + not_fails
   # "... and the document still opens in slide mode, ...".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "\\slides", "", "Text."], Str = "--lpdoc-slide-ratio")
   + fails
   # "... while without one the slides keep the shape of @tt{lpdoc.css}.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "See @ref{Before -- after}.", "",
               "# Before -- after", "", "Text."],
      Str = "See <a href=\"#Before – after\">Before – after</a>")
   + not_fails
   # "A reference finds a title whose @tt{--} markdown turned into a
      dash, written with the @tt{--} as in the title.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "\\cellopts{copy=no}", "", "Text."],
      Str = "<span class=\"lpdoc-cellopts\" data-opts=\"copy=no\" hidden=\"hidden\"></span>")
   + not_fails
   # "@@cellopts gives the options for all the runnable cells of the
      page to the playground, in an element that is not shown.".

:- test html_has(Lines, Str)
   : (Lines = ["A formula: @math{x^2}."],
      Str = "output: {font: 'mathjax-fira'}")
   + not_fails
   # "By default, MathJax 4 is configured with Fira Math ...".

:- test html_has(Lines, Str)
   : (Lines = ["A formula: @math{x^2}."],
      Str = "<script type=\"text/javascript\" src=\"https://cdn.jsdelivr.net/npm/mathjax@4.1.3/tex-chtml-nofont.js\">")
   + not_fails
   # "... and loaded from the CDN, ...".

:- test html_has(Lines, Str)
   : (Lines = ["A formula: @math{x^2}."],
      Str = "<script type=\"math/tex\">x^2</script>")
   + not_fails
   # "... while the formulas are written as before (the configuration
      makes MathJax 4 read them).".

:- test html_has_opts(Opts, Lines, Str)
   : (Opts = ['--mathjax_font=newcm'], Lines = ["A formula: @math{x^2}."],
      Str = "output: {font: 'mathjax-newcm'}")
   + not_fails
   # "@tt{mathjax_font} chooses another font ...".

:- test html_has_opts(Opts, Lines, Str)
   : (Opts = ['--mathjax_font=mathjax2'], Lines = ["A formula: @math{x^2}."],
      Str = "<script type=\"text/javascript\" src=\"https://cdn.jsdelivr.net/npm/mathjax@2.7.9/MathJax.js\">")
   + not_fails
   # "... or MathJax 2 as before.".

:- test html_has(Lines, Str)
   : (Lines = ["@image{logo}{}{}{lpdoc-lineart}"],
      Str = "<img src=\"logo_autofig.png\" class=\"lpdoc-lineart\">")
   + not_fails
   # "An image with a class (line art, inverted in the dark theme by
      @tt{lpdoc.css}).".

:- test html_has(Lines, Str)
   : (Lines = ["@image{logo}{50%}{}{a b}"],
      Str = "<img src=\"logo_autofig.png\" width=\"50%\" class=\"a b\">")
   + not_fails
   # "With a size, and several classes.".

:- test html_has(Lines, Str)
   : (Lines = ["@image{logo}{}{}{a<b}"], Str = "<img src=\"logo_autofig.png\">")
   + not_fails
   # "A class that is not one is left out (with a warning).".

:- test html_has(Lines, Str)
   : (Lines = ["\\begin{html}", "<style>", "/* one", "   two */ .a { color: red; } /* x */",
               "@media print { div > b { color: black; } }", "</style>", "\\end{html}"],
      Str = "<style>\n/* one\n   two */ .a { color: red; } /* x */\n@media print { div > b { color: black; } }\n</style>")
   + not_fails
   # "A raw html block in markdown is written as it is: e.g., CSS with
      comments, braces, and @tt{@@media} rules.".

:- test html_has(Lines, Str)
   : (Lines = ["@begin{html}", "<script>", "// *a* @b", "var r = /\\d\\\\/; f(\"\\n\");", "</script>", "@end{html}"],
      Str = "<script>\n// *a* @b\nvar r = /\\d\\\\/; f(\"\\n\");\n</script>")
   + not_fails
   # "Or JavaScript, with comments and backslashes (also with @tt{@@begin}).".

:- test html_has(Lines, Str)
   : (Lines = ["# S", "", "\\only{2-}{a} \\uncover{1}{b}"],
      Str = "<span class=\"lpdoc-only\" data-steps=\"2-\">a</span> <span class=\"lpdoc-uncover\" data-steps=\"1\">b</span>")
   + not_fails
   # "Overlays, with their reveal steps for @tt{lpdoc.js}.".

:- test html_has(Lines, Str)
   : (Lines = ["# S", "", "\\alt{3}{a}{b}"],
      Str = "<span class=\"lpdoc-alt\" data-steps=\"3\"><span>a</span><span>b</span></span>")
   + not_fails
   # "An alternative.".

% ---------------------------------------------------------------------------
:- doc(section, "The sections listed in the sidebar").

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "# One", "", "a.", "", "## Two", "", "b.", "",
               "# Three", "", "c."],
      Str = "</ul><hr></hr><ul class=\"lpdoc-itemize-localtoc\"><li><a href=\"#One\">One</a></li><ul><li><a href=\"#Two\">Two</a></li></ul><li><a href=\"#Three\">Three</a></li></ul></div>")
   + not_fails
   # "The cover lists its own sections, which in a one-page document are
      all there is, and with no title, which would say
      nothing there.".

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'doc.md', Page = 'docfulltoc.html',
      Lines = ["\\title T", "", "# One", "", "a."], Str = "ON THIS PAGE")
   + fails
   # "The page of the table of contents does not list the sections of the
      cover, which come after it in the list of sections (it did).".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "Text."], Str = "<hr></hr><ul></ul>")
   + fails
   # "A cover with no sections, nor changelog, references, etc., ends its
      sidebar with no empty list.".

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'm.pl', Page = 'm.html', summary_module(Lines),
      Str = "<hr></hr><ul class=\"lpdoc-itemize-localtoc\"><li><a href=\"#Usage and interface\">")
   + not_fails
   # "The cover of a module lists the sections lpdoc writes in it.".

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'm.pl', Page = 'm.html', summary_module(Lines), Str = "#Summary")
   + fails
   # "But not its summary, which is shown under the title, with no
      heading.".

:- pred summary_module(Lines) # "@var{Lines} are those of a module with
   a summary.".

summary_module([
    ":- module(m, [p/0], [assertions]).",
    ":- doc(title, \"M\").",
    ":- doc(summary, \"A summary.\").",
    ":- doc(module, \"Text.\").",
    ":- pred p # \"P.\".",
    "p."]).

:- test manual_page_has(Page, Str)
   : (Page = 'main.html',
      Str = "<em>ON THIS PAGE</em><ul class=\"lpdoc-itemize-localtoc\"><li><a href=\"#One\">One</a></li></ul>")
   + not_fails
   # "A cover that lists other pages too gives its own sections a title.".

:- pred manual_page_has(Page, Str) # "The page @var{Page} of the HTML
   of a manual of two pages, a @tt{.md} cover with a section and a
   module, contains @var{Str}.".

manual_page_has(Page, Str) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(manual_in(Dir, Page, HTML), Port),
    rmtempdir(Dir),
    port_call(Port),
    append(_, Rest, HTML),
    append(Str, _, Rest),
    !.

manual_in(Dir, Page, HTML) :-
    atom_codes(Dir, DirCs),
    append("filepath := '", DirCs, Filepath0),
    append(Filepath0, "'.", Filepath),
    write_lines(Dir, 'SETTINGS.pl',
                [":- module(_, [], [doccfg]).",
                 "output_name := 'man'.",
                 Filepath,
                 "doc_structure := 'main'-['comp']."]),
    write_lines(Dir, 'main.md', ["\\title T", "", "# One", "", "a."]),
    write_lines(Dir, 'comp.pl',
                [":- module(comp, [p/0], [assertions]).",
                 ":- doc(title, \"Comp\").",
                 ":- pred p # \"P.\".",
                 "p."]),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'html', 'SETTINGS.pl'],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    path_concat(Dir, 'man.html', OutPath),
    path_concat(OutPath, Page, HTMLFile),
    file_to_string(HTMLFile, HTML).

write_lines(Dir, Name, Lines) :-
    lines_text(Lines, Text),
    path_concat(Dir, Name, File),
    string_to_file(Text, File).

% ---------------------------------------------------------------------------
:- doc(section, "The page of the table of contents").

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'doc.md', Page = 'docfulltoc.html',
      Lines = ["\\title T", "", "# One", "", "a.", "", "## Two", "", "b.", "",
               "# Three", "", "c."],
      Str = "<h1>Table of Contents</h1><ul><li><a href=\"doc.html#One\">One</a></li><ul><li><a href=\"doc.html#Two\">Two</a></li></ul><li><a href=\"doc.html#Three\">Three</a></li></ul>")
   + not_fails
   # "In a document of one page, it lists the sections of that page (it
      was empty).".

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'm.pl', Page = 'mfulltoc.html', summary_module(Lines), Str = "#Summary")
   + fails
   # "But not the summary of a module, which has no heading.".

:- test manual_page_has(Page, Str)
   : (Page = 'mainfulltoc.html', Str = "<ul><li><a href=\"comp.html\">Comp</a></li></ul>")
   + not_fails
   # "That of a manual lists its pages ...".

:- test manual_page_has(Page, Str)
   : (Page = 'mainfulltoc.html', Str = "#One")
   + fails
   # "... and not the sections of the cover.".

% ---------------------------------------------------------------------------
:- doc(section, "The navigation bar").

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "Text."],
      Str = "<a title=\"Search\" class=\"lpdoc-navbutton\" href=\"docsearch.html\">")
   + not_fails
   # "The buttons of the navigation bar have tooltips.".

:- test manual_page_has(Page, Str)
   : (Page = 'comp.html',
      Str = "<a title=\"Up: T\" class=\"lpdoc-navbutton\" href=\"main.html\">&#x2191;</a>")
   + not_fails
   # "Those of the arrows name the page they lead to.".

:- test html_page_has(Src, Page, Lines, Str)
   : (Src = 'doc.md', Page = 'docfulltoc.html',
      Lines = ["\\title A @br \\tt{B}", "", "Text."], Str = "title=\"Up: A B\"")
   + not_fails
   # "As text on one line, with single blanks.".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "# One", "", "a.", "", "# Two", "", "b."],
      Str = "<span class=\"lpdoc-navbutton-disabled lpdoc-nav-sections\">&#x2190;</span><a title=\"Next: One\" class=\"lpdoc-navbutton lpdoc-nav-sections\" href=\"#One\">&#x2192;</a>")
   + not_fails
   # "In a document of one page, the arrows of the cover lead to its
      sections, and are
      marked for @tt{lpdoc.js}, which moves them as the page scrolls
      ...".

:- test html_has(Lines, Str)
   : (Lines = ["\\title T", "", "Text."],
      Str = "<span class=\"lpdoc-navbutton-disabled lpdoc-nav-sections\">&#x2192;</span>")
   + not_fails
   # "... (with no sections, there is no next one) ...".

:- test manual_page_has(Page, Str)
   : (Page = 'main.html', Str = "lpdoc-nav-sections")
   + fails
   # "... but not in a manual, where they lead to its pages.".

% ---------------------------------------------------------------------------

:- pred html_has(Lines, Str) # "The HTML that @tt{lpdoc} generates for
   a @tt{.md} document with the lines @var{Lines} contains @var{Str}.".

html_has(Lines, Str) :-
    html_has_opts([], Lines, Str).

% (the same, giving lpdoc the options Opts, e.g., ['--mathjax_font=newcm'])
html_has_opts(Opts, Lines, Str) :-
    html_has_(Opts, 'doc.md', 'doc.html', Lines, Str).

:- pred html_page_has(Src, Page, Lines, Str) # "The page @var{Page} of
   the HTML that @tt{lpdoc} generates for the file @var{Src} with the
   lines @var{Lines} contains @var{Str}.".

html_page_has(Src, Page, Lines, Str) :-
    html_has_([], Src, Page, Lines, Str).

html_has_(Opts, Src, Page, Lines, Str) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(html_in(Dir, Opts, Src, Page, Lines, HTML), Port),
    rmtempdir(Dir),
    port_call(Port),
    append(_, Rest, HTML),
    append(Str, _, Rest),
    !.

% (with an image, logo.png, beside the document)
html_in(Dir, Opts, Src, Page, Lines, HTML) :-
    lines_text(Lines, Text),
    path_concat(Dir, Src, File),
    string_to_file(Text, File),
    bundle_path(lpdoc, 'src/lpdoc-logo-128.png', Logo),
    path_concat(Dir, 'logo.png', LogoCopy),
    copy_file(Logo, LogoCopy),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    append(Opts, ['-t', 'html', Src], Args),
    process_call(Lpdoc, Args,
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    ( atom_concat(Base, '.md', Src) -> true ; atom_concat(Base, '.pl', Src) ),
    atom_concat(Base, '.html', OutDir),
    path_concat(Dir, OutDir, OutPath),
    path_concat(OutPath, Page, HTMLFile),
    file_to_string(HTMLFile, HTML).
