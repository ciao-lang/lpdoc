:- module('autodoc_texinfo.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the texinfo backend").

:- doc(module, "These tests run the @tt{lpdoc} command on a small
   @tt{.md} document in a temporary directory, and check the texinfo
   that it generates for it.").

:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3, length/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).

% ---------------------------------------------------------------------------
:- doc(section, "Overlays").

:- test texinfo_has(Lines, Str)
   : (Lines = ["# S", "", "\\only{1}{OLD} \\only{2-}{NEW} \\uncover{3-}{MORE}", "", "@pause", "",
               "\\alt{2}{ALT}{OTHER}"],
      Str = "NEW MORE")
   + not_fails
   # "Print and info show what the last step of the section shows (here
      the third, the last one an overlay mentions)...".

:- test texinfo_lacks(Lines, Str)
   : (Lines = ["# S", "", "\\only{1}{OLD} \\only{2-}{NEW} \\uncover{3-}{MORE}", "", "@pause", "",
               "\\alt{2}{ALT}{OTHER}"],
      Str = "OLD")
   + not_fails
   # "... and not the rest.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["# S", "", "\\only{1}{OLD} \\only{2-}{NEW} \\uncover{3-}{MORE}", "", "@pause", "",
               "\\alt{2}{ALT}{OTHER}"],
      Str = "OTHER")
   + not_fails
   # "The other alternative of an @tt{@@alt} that is off at that step.".

:- pred texinfo_lacks(Lines, Str) # "The texinfo that @tt{lpdoc} generates
   for the text of a @tt{.md} document with the lines @var{Lines} does
   not contain @var{Str}.".

texinfo_lacks(Lines, Str) :-
    \+ texinfo_has(Lines, Str).

% ---------------------------------------------------------------------------
:- doc(section, "Items with a label of their own").

:- test texinfo_has(Lines, Str)
   : (Lines = ["- first", "- [x] second"],
      Str = "@itemize @value{lpdocmark}")
   + not_fails
   # "In TeX the mark of a list with labels is the value of
      @tt{lpdocmark}, which is set before each of its items.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["- first", "- [x] second"],
      Str = "@set lpdocmark @bullet{}\n@item first")
   + not_fails
   # "To the bullet, for an ordinary item.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["- first", "- [x] second"],
      Str = "@set lpdocmark x\n@item @inlinefmt{info,x }second")
   + not_fails
   # "To the label, for an item with a label, which info shows after
      the bullet.".

% ---------------------------------------------------------------------------
:- doc(section, "References to sections").

:- test texinfo_has(Lines, Str)
   : (Lines = ["# One, two: three", "", "Text."],
      Str = "@section One, two: three\n@anchor{One two- three (docintro)}")
   + not_fails
   # "A section, which has no node of its own, has an anchor, named
      after its title (as nodes are, without @tt{,} and with @tt{-} for
      @tt{:}) and its file, since titles repeat across files.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["See @ref{One, two: three}.", "", "# One, two: three", "", "Text."],
      Str = "@ref{One two- three (docintro),One two- three,One@comma{} two: three}")
   + not_fails
   # "A reference to it goes to the anchor, giving the title as a node
      name for info, and as it is for print.".

:- test texinfo_count(Lines, Str, N)
   : (Lines = ["## Again", "", "First.", "", "## Again", "", "Second."],
      Str = "@anchor{Again (docintro)}")
   => (N = 1)
   + not_fails
   # "Of the sections of a file with the same title, only the first one
      has the anchor, which is the one a reference to the title finds.".

:- pred texinfo_count(Lines, Str, N) # "@var{Str} occurs @var{N} times
   in the texinfo that @tt{lpdoc} generates for the text of a @tt{.md}
   document with the lines @var{Lines}.".

texinfo_count(Lines, Str, N) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(texinfo_in(Dir, Lines, Texinfo), Port),
    rmtempdir(Dir),
    port_call(Port),
    findall(x, (append(_, Rest, Texinfo), append(Str, _, Rest)), Xs),
    length(Xs, N).

:- pred texinfo_has(Lines, Str) # "The texinfo that @tt{lpdoc} generates
   for the text of a @tt{.md} document with the lines @var{Lines}
   contains @var{Str}.".

texinfo_has(Lines, Str) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(texinfo_in(Dir, Lines, Texinfo), Port),
    rmtempdir(Dir),
    port_call(Port),
    append(_, Rest, Texinfo),
    append(Str, _, Rest),
    !.

% (the text of the document is in docintro.texic, which the .texi of
% the manual includes)
texinfo_in(Dir, Lines, Texinfo) :-
    lines_text(Lines, Text),
    path_concat(Dir, 'doc.md', File),
    string_to_file(Text, File),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'texi', 'doc.md'],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    path_concat(Dir, 'doc.cachedoc/texinfo/docintro.texic', TexinfoFile),
    file_to_string(TexinfoFile, Texinfo).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).
