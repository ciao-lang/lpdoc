:- module('autodoc.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the documentation of assertions").

:- doc(module, "These tests run the @tt{lpdoc} command on small
   modules in a temporary directory, and check the text of the html
   output. They cover how the fields of an assertion are described:
   those of a @tt{prop} assertion, and so those of a @tt{regtype}, read
   as those of a @tt{pred} assertion, each in an item of its own, while
   the calls field of a @tt{success} assertion is a condition for its
   success field.").

:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3, path_splitext/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).

% ---------------------------------------------------------------------------
:- doc(section, "Properties and regular types").

:- test documented(Mod, In, Out)
   : (Mod = 'pcalls.pl',
      In = ["<li><em>The following properties should hold at call time:</em>"],
      Out = ["If the following properties"])
   + not_fails
   # "A property with a calls field only.".

:- test documented(Mod, In, Out)
   : (Mod = 'pboth.pl',
      In = ["<li><em>The following properties should hold at call time:</em>",
            "<li><em>The following properties should hold upon exit:</em>"],
      Out = ["If the following properties", "then the following properties"])
   + not_fails
   # "A property with calls and success fields.".

:- test documented(Mod, In, Out)
   : (Mod = 'rcalls.pl',
      In = ["<span class=\"lpdoc-predtag\">REGTYPE</span>",
            "A regular type with a calls field.",
            "<li><em>The following properties should hold at call time:</em>"],
      Out = ["If the following properties"])
   + not_fails
   # "A regular type with a calls field and a comment.".

% ---------------------------------------------------------------------------
:- doc(section, "Success assertions").

:- test documented(Mod, In, Out)
   : (Mod = 'sboth.pl',
      In = ["<li><em>If the following properties hold at call time:</em>",
            "<em>then the following properties should hold upon exit:</em>"],
      Out = [])
   + not_fails
   # "Calls and success fields.".

% ---------------------------------------------------------------------------
:- doc(section, "The modules").

test_file('pcalls.pl', [
    ":- module(pcalls, [p/1], [assertions]).",
    "",
    ":- prop p(X) : atom(X).",
    "p(_)."]).
test_file('pboth.pl', [
    ":- module(pboth, [p/1], [assertions]).",
    "",
    ":- prop p(X) : atom(X) => ground(X).",
    "p(_)."]).
test_file('rcalls.pl', [
    ":- module(rcalls, [r/1], [assertions, regtypes]).",
    "",
    ":- regtype r(X) : atom(X) # \"A regular type with a calls field.\".",
    "r(a)."]).
test_file('sboth.pl', [
    ":- module(sboth, [s/1], [assertions]).",
    "",
    ":- success s(X) : atom(X) => ground(X).",
    "s(_)."]).

:- pred documented(Mod, In, Out) # "The html documentation of module
   @var{Mod}, made by the @tt{lpdoc} command, contains each of the
   strings in @var{In} and none of those in @var{Out}.".

% (in a new temporary directory, removed afterwards)
documented(Mod, In, Out) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(documented_in(Dir, Mod, In, Out), Port),
    rmtempdir(Dir),
    port_call(Port).

documented_in(Dir, Mod, In, Out) :-
    test_file(Mod, Lines),
    lines_text(Lines, Src),
    path_concat(Dir, Mod, File),
    string_to_file(Src, File),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'html', Mod],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    path_splitext(Mod, Base, _),
    atom_concat(Base, '.html', Html),
    path_concat(Dir, Html, HtmlDir),
    path_concat(HtmlDir, Html, HtmlFile),
    file_to_string(HtmlFile, Text),
    contains_all(In, Text),
    contains_none(Out, Text).

contains(S, Sub) :-
    append(_, Rest, S),
    append(Sub, _, Rest),
    !.

contains_all([], _).
contains_all([Sub|Subs], S) :-
    contains(S, Sub),
    contains_all(Subs, S).

contains_none([], _).
contains_none([Sub|Subs], S) :-
    \+ contains(S, Sub),
    contains_none(Subs, S).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).
