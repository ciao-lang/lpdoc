:- module('autodoc_parse.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the parsing of documentation text").

:- doc(module, "These tests run the @tt{lpdoc} command on small
   documents in a temporary directory, and check its exit status, its
   messages, and the text of the output. They cover text that used to
   abort the run, leaving no document: a paragraph that begins with
   something like a predicate head and a colon, which only documents a
   predicate in a doc comment and is ordinary text anywhere else, an
   accent command that has no single character to go on, such as a
   backslash followed by @tt{=} in prose (read as the macron accent
   with an empty argument), an environment with an unknown name, and a
   table in a list item. The accent and the environment are now
   warnings. Others check code blocks whose braces are not balanced.").

:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3, path_splitext/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).

% ---------------------------------------------------------------------------
:- doc(section, "A predicate head and a colon outside a doc comment").

:- test built(Doc, Text, Msgs)
   : (Doc = 'head.md', Text = "foo(X): looks like a head.", Msgs = [])
   + not_fails
   # "In a @tt{.md} document.".

:- test built(Doc, Text, Msgs)
   : (Doc = 'head.pl', Text = "foo(X): looks like a head.", Msgs = [])
   + not_fails
   # "In a docstring of a module.".

% ---------------------------------------------------------------------------
:- doc(section, "An accent command with no single character").

:- test built(Doc, Text, Msgs)
   : (Doc = 'accent.md', Text = "After.",
      Msgs = ["Accent command \\= with no character to go on (ignored); a backslash is written \\\\",
              "Accent command @= needs a single character as its argument (ignored): @={ab}"])
   + not_fails
   # "An empty argument, and one with more than one character.".

:- test built(Doc, Text, Msgs)
   : (Doc = 'accentb.md', Text = "After.",
      Msgs = ["Accent command \\b with no character to go on (ignored); a backslash is written \\\\"])
   + not_fails
   # "Also for the accents of letters (here the underbar of
      @tt{@@b}), e.g., in @tt{a\\\\b} in code, which aborted the run.".

% ---------------------------------------------------------------------------
:- doc(section, "A command that is not known, or not rendered").

:- test built(Doc, Text, Msgs)
   : (Doc = 'unknown.md', Text = "After.",
      Msgs = ["Unrecognized command \\+ (ignored); a backslash is written \\\\",
              "in: @tt{\\+ p} and @foo{x} here.",
              "Unrecognized command @foo{x} (ignored); an @ is written @@",
              "in: @foo{x} here."])
   + not_fails
   # "It is shown as written, with how to write the character that
      starts it, and the text from where it is found (here in a code
      span, of a markdown document already translated to markup).".

:- test built(Doc, Text, Msgs)
   : (Doc = 'located.pl', Text = "After.",
      Msgs = ["(lns 2-7) Unrecognized command \\+ (ignored)"])
   + not_fails
   # "In a docstring of a module, with the lines of its declaration,
      also when found in the argument of a command.".

:- test built(Doc, Text, Msgs)
   : (Doc = 'tie.md', Text = "After.",
      Msgs = ["Command @t is not supported in the html output (left out)"])
   + not_fails
   # "A command that the back end does not render is left out, with a
      warning, and the run goes on.".

% ---------------------------------------------------------------------------
:- doc(section, "An environment with an unknown name").

:- test built(Doc, Text, Msgs)
   : (Doc = 'env.md', Text = "Before.<p> Kept text.  <p>After.",
      Msgs = ["Unrecognized environment @begin{centre} (ignored, its text is kept)"])
   + not_fails
   # "Its text is kept, without the environment.".

% ---------------------------------------------------------------------------
:- doc(section, "Code whose braces are not balanced").

:- test built(Doc, Text, Msgs)
   : (Doc = 'fence.md', Text = "p{0.4\\textwidth}}\nC:\\</pre>After.", Msgs = [])
   + not_fails
   # "In a markdown code block (here also ending with a backslash).".

:- test built(Doc, Text, Msgs)
   : (Doc = 'codeblock.pl', Text = "if (x) { y = @a; }}</pre>", Msgs = [])
   + not_fails
   # "In @tt{@@codeblock}, written with @tt{@@@{}, @tt{@@@}} and
      @tt{@@@@}.".

:- test built(Doc, Text, Msgs)
   : (Doc = 'cbenv.md', Text = "# not a section\n- {not an item</pre>After.", Msgs = [])
   + not_fails
   # "In a markdown @tt{codeblock} environment, where the code is not
      markdown either.".

% ---------------------------------------------------------------------------
:- doc(section, "A table in a list item").

:- test built(Doc, Text, Msgs)
   : (Doc = 'tableitem.md',
      Text = "<li>item:<p> <table class=\"lpdoc-table\"><tr><th>a </th>", Msgs = [])
   + not_fails
   # "A table at the indentation of the text of an item belongs to it.".

% ---------------------------------------------------------------------------
:- doc(section, "The documents").

test_file('head.md', [
    "Before.",
    "",
    "foo(X): looks like a head.",
    "",
    "After."]).
test_file('head.pl', [
    ":- module(head, [], [assertions]).",
    "",
    ":- doc(module, \"Before.",
    "",
    "foo(X): looks like a head.\")."]).
test_file('env.md', [
    "Before.",
    "",
    "\\begin{centre}",
    "Kept text.",
    "\\end{centre}",
    "",
    "After."]).
test_file('fence.md', [
    "Before.",
    "",
    "```text",
    "p{0.4\\textwidth}}",
    "C:\\",
    "```",
    "",
    "After."]).
test_file('codeblock.pl', [
    ":- module(codeblock, [], [assertions]).",
    "",
    ":- doc(module, \"Before.",
    "",
    "@codeblock{text}{}{if (x) @{ y = @@a; @}@}}",
    "",
    "After.\")."]).
test_file('cbenv.md', [
    "Before.",
    "",
    "\\begin{codeblock}",
    "# not a section",
    "- {not an item",
    "\\end{codeblock}",
    "",
    "After."]).
test_file('tableitem.md', [
    "Before.",
    "",
    "- item:",
    "",
    "  | a | b |",
    "  |---|---|",
    "  | 1 | 2 |",
    "",
    "After."]).
test_file('unknown.md', [
    "Before.",
    "",
    "A `\\+ p` and @foo{x} here.",
    "",
    "After."]).
test_file('located.pl', [
    ":- module(located, [], [assertions]).",
    "",
    ":- doc(module, \"Before.",
    "",
    "A `\\\\+ p` here.",
    "",
    "After.\")."]).
test_file('tie.md', [
    "Before.",
    "",
    "A tie on one letter: @t{o}.",
    "",
    "After."]).
test_file('accentb.md', [
    "Before.",
    "",
    "- `a\\b` (letter), and @b{x} still has one.",
    "",
    "After."]).
test_file('accent.md', [
    "Before.",
    "",
    "X \\= Y in prose, and @={ab} too.",
    "",
    "After."]).

:- pred built(Doc, Text, Msgs) # "The @tt{lpdoc} command, run on
   @var{Doc}, exits with status 0, its output contains @var{Text}, and
   what it prints contains each of @var{Msgs}.".

% (in a new temporary directory, removed afterwards)
built(Doc, Text, Msgs) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(built_in(Dir, Doc, Text, Msgs), Port),
    rmtempdir(Dir),
    port_call(Port).

built_in(Dir, Doc, Text, Msgs) :-
    test_file(Doc, Lines),
    lines_text(Lines, Src),
    path_concat(Dir, Doc, File),
    string_to_file(Src, File),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'html', Doc],
                 [cwd(Dir), stdout(null), stderr(string(Err)), status(0)]),
    path_splitext(Doc, Base, _),
    atom_concat(Base, '.html', Out),
    path_concat(Dir, Out, OutDir),
    path_concat(OutDir, Out, OutFile),
    file_to_string(OutFile, OutText),
    contains(OutText, Text),
    contains_all(Msgs, Err).

contains(S, Sub) :-
    append(_, Rest, S),
    append(Sub, _, Rest),
    !.

contains_all([], _).
contains_all([Sub|Subs], S) :-
    contains(S, Sub),
    contains_all(Subs, S).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).
