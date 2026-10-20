:- module('docmaker.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the incremental builds of lpdoc").

:- doc(module, "These tests run the @tt{lpdoc} command on small
   documents in a temporary directory, change a file that one of them
   includes, run it again, and check that the change reached the
   output. They cover the dependencies that @tt{docmaker} keeps: the
   files a module includes with @tt{:- include}, and those that the
   text includes with @tt{@@include}, @tt{@@includecode} and
   @tt{@@includeverbatim}, in a module and in a @tt{.md} document.
   Since a version that rebuilt everything every time would pass
   them, others check that what was computed before is reused when
   nothing changed.

   File times are compared to the second, so the tests pause for a
   second where needed, and take a few seconds each.

   The last ones check that an exception in @pred{doc_cmd/3} is
   reported as an error (counted, and printed with any strings in it
   as text) instead of reaching the caller, which in the playground is
   the top level.").

:- use_module(library(system), [pause/1, modif_time/2]).
:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3, path_splitext/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).
:- use_module(library(io_port_reify), [io_once_port_reify/4]).
:- use_module(lpdoc(docmaker), [doc_cmd/3]).
:- use_module(lpdoc(autodoc_messages), [reset_error_count/0, error_count/1]).

% ---------------------------------------------------------------------------
:- doc(section, "A change in an included file rebuilds the document").

:- test rebuilds_on_change(Doc, File) : (Doc = 'mainmod.pl', File = 'inc_part.pl') + not_fails
   # "A file that a module includes with :- include.".

:- test rebuilds_on_change(Doc, File) : (Doc = 'mainmod.pl', File = 'extra_text.lpdoc') + not_fails
   # "A file that the text of a module includes with @include.".

:- test rebuilds_on_change(Doc, File) : (Doc = 'mainmod.pl', File = 'code_ex.pl') + not_fails
   # "One included with @includecode.".

:- test rebuilds_on_change(Doc, File) : (Doc = 'mainmod.pl', File = 'verb.txt') + not_fails
   # "One included with @includeverbatim.".

:- test rebuilds_on_change(Doc, File) : (Doc = 'maindoc.md', File = 'md_part.lpdoc') + not_fails
   # "A file that a .md document includes with @include.".

:- test rebuilds_on_change(Doc, File) : (Doc = 'maindoc.md', File = 'md_code.pl') + not_fails
   # "One that it includes with @includecode.".

rebuilds_on_change(Doc, File) :-
    with_test_docs(Dir, (
        lpdoc_html(Dir, Doc),
        pause(1), % (so that the change is newer than what was built)
        change_marker(Dir, File),
        lpdoc_html(Dir, Doc),
        output_has(Dir, Doc, "_V2")
    )).

% ---------------------------------------------------------------------------
:- doc(section, "What was computed is reused when nothing changed").

:- test reuses_when_unchanged(Doc) : (Doc = 'mainmod.pl') + not_fails
   # "A module that includes files is not rebuilt when none changed.".

:- test reuses_when_unchanged(Doc) : (Doc = 'maindoc.md') + not_fails
   # "Nor is a .md document.".

reuses_when_unchanged(Doc) :-
    with_test_docs(Dir, (
        lpdoc_html(Dir, Doc),
        doctree_time(Dir, Doc, T0),
        pause(1),
        lpdoc_html(Dir, Doc),
        doctree_time(Dir, Doc, T1),
        T0 == T1
    )).

% ---------------------------------------------------------------------------
:- doc(section, "Exceptions are reported as errors").

:- test reported(Doc, Opts, Text)
   : (Doc = 'no_such_file.md', Opts = [], Text = "Input file not found: ")
   + not_fails
   # "An input file that does not exist.".

:- test reported(Doc, Opts, Text)
   : (Doc = 'maindoc.md', Opts = [name_value(output_dir, "a string")],
      Text = "LPdoc internal error (please report it): error(type_error(atom,\"a string\")")
   + not_fails
   # "Any other exception (here, from an output directory given as a
      string, not an atom) is an internal error.".

:- pred reported(Doc, Opts, Text) # "@pred{doc_cmd/3}, run on the
   document @var{Doc} with the options @var{Opts}, reports one error,
   whose message contains @var{Text}.".

reported(Doc, Opts, Text) :-
    with_test_docs(Dir, (
        path_concat(Dir, Doc, File),
        reset_error_count,
        io_once_port_reify(doc_cmd(File, Opts, gen(html)), Port, _, Err),
        error_count(N),
        reset_error_count,
        port_call(Port),
        N = 1,
        contains(Err, Text)
    )).

contains(S, Sub) :-
    append(_, Rest, S),
    append(Sub, _, Rest),
    !.

% ---------------------------------------------------------------------------
:- doc(section, "The documents").

% Each included file has a marker ending in _V1, which change_marker/2
% turns into _V2.

test_file('mainmod.pl', [
    ":- module(mainmod, [p/1], [assertions]).",
    "",
    ":- doc(title, \"Include test\").",
    "",
    ":- doc(module, \"Text of the module.",
    "",
    "@include{extra_text.lpdoc}",
    "",
    "@includecode{code_ex.pl}",
    "",
    "@includeverbatim{verb.txt}",
    "\").",
    "",
    ":- include(inc_part).",
    "",
    ":- pred p(X) # \"The p predicate.\".",
    "p(a)."]).
test_file('inc_part.pl', [
    ":- export(q/1).",
    ":- pred q(X) # \"MARK_INCLUDE_V1\".",
    "q(b)."]).
test_file('extra_text.lpdoc', ["MARK_EXTRA_V1 in the text."]).
test_file('code_ex.pl', ["r('MARK_CODE_V1')."]).
test_file('verb.txt', ["MARK_VERB_V1"]).
test_file('maindoc.md', [
    "\\title Markdown include test",
    "",
    "@include{md_part.lpdoc}",
    "",
    "@includecode{md_code.pl}"]).
test_file('md_part.lpdoc', ["MARK_MDPART_V1 in the text."]).
test_file('md_code.pl', ["s('MARK_MDCODE_V1')."]).

% Run Goal in a new temporary directory Dir holding the documents, and
% remove it afterwards.
:- meta_predicate with_test_docs(?, goal).
with_test_docs(Dir, Goal) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify((write_test_files(Dir), pause(1), Goal), Port),
    rmtempdir(Dir),
    port_call(Port).

% (the pause after writing them makes them older than what is built)
write_test_files(Dir) :-
    ( test_file(Name, Lines),
      lines_text(Lines, Text),
      path_concat(Dir, Name, File),
      string_to_file(Text, File),
      fail
    ; true
    ).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).

change_marker(Dir, Name) :-
    path_concat(Dir, Name, File),
    file_to_string(File, Text0),
    replace(Text0, "_V1", "_V2", Text),
    string_to_file(Text, File).

replace(S0, From, To, S) :-
    append(Pre, Rest0, S0),
    append(From, Post, Rest0),
    !,
    append(To, Post, Rest),
    append(Pre, Rest, S).

% The lpdoc command of this build
lpdoc_html(Dir, Doc) :-
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'html', Doc],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]).

output_has(Dir, Doc, Str) :-
    path_splitext(Doc, Base, _),
    atom_concat(Base, '.html', Out),
    path_concat(Dir, Out, OutDir),
    path_concat(OutDir, Out, File),
    file_to_string(File, Text),
    append(_, Rest, Text),
    append(Str, _, Rest),
    !.

% When the doctree of Doc was last computed
doctree_time(Dir, Doc, Time) :-
    path_splitext(Doc, Base, _),
    atom_concat(Base, '.cachedoc/html/', CacheDir),
    atom_concat(Base, '.html_dr', Name),
    path_concat(Dir, CacheDir, D),
    path_concat(D, Name, File),
    modif_time(File, Time).
