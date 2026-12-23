:- module('autodoc_texinfo.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the texinfo backend").

:- doc(module, "These tests run the @tt{lpdoc} command on a small
   @tt{.md} document, or on a small manual, in a temporary directory,
   and check the texinfo that it generates for it.").

:- use_module(library(system), [copy_file/2, file_exists/1, find_executable/2]).
:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3, length/2, list_concat/2, member/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).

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

% ---------------------------------------------------------------------------
:- doc(section, "The parts of a manual").

% (in all of them, the manual of manual_texinfo_has/2)
:- test manual_texinfo_has(Name, Str)
   : (Name = 'main', Str = "* A::\n* B::\n* References::\n\nIndexes\n")
   + not_fails
   # "The main menu has the direct parts of the manual and the
      references, as the nodes that are right below it.".

:- test manual_texinfo_has(Name, Str)
   : (Name = 'main',
      Str = "@include a.texic\n@ifinfo\n@lowersections\n@end ifinfo\n@include a1.texic\n@ifinfo\n@raisesections\n@end ifinfo\n")
   + not_fails
   # "In info a part of a part is one level below it.".

:- test manual_texinfo_has(Name, Str)
   : (Name = 'main',
      Str = "@ifinfo\n@lowersections\n@lowersections\n@end ifinfo\n@include a11.texic\n@ifinfo\n@raisesections\n@raisesections\n@end ifinfo\n@include b.texic\n")
   + not_fails
   # "And a part of that one, two levels; the next part is again at the
      level of the first.".

:- test manual_texinfo_has(Name, Str)
   : (Name = 'a11', Str = "@node A11\n@chapter A11\n")
   + not_fails
   # "Every part is written as a chapter, as it is in pdf, with no
      pointers in its node: makeinfo works them out.".

:- pred manual_texinfo_has(Name, Str) # "The texinfo of the part
   @var{Name} of a manual with the parts @tt{a} (with @tt{a1} below it,
   and @tt{a11} below that one) and @tt{b} contains @var{Str}.".

manual_texinfo_has(Name, Str) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(manual_texinfo_in(Dir, Name, Texinfo), Port),
    rmtempdir(Dir),
    port_call(Port),
    append(_, Rest, Texinfo),
    append(Str, _, Rest),
    !.

manual_texinfo_in(Dir, Name, Texinfo) :-
    atom_codes(Dir, DirCs),
    list_concat(["filepath := '", DirCs, "'."], Filepath),
    write_lines(Dir, 'SETTINGS.pl',
                [":- module(_, [], [doccfg]).",
                 "output_name := 'man'.",
                 Filepath,
                 "doc_structure := 'main'-['a'-['a1'-['a11']], 'b']."]),
    write_lines(Dir, 'main.md', ["\\title T", "", "Text."]),
    write_lines(Dir, 'a.md', ["\\title A", "", "Text."]),
    write_lines(Dir, 'a1.md', ["\\title A1", "", "Text."]),
    write_lines(Dir, 'a11.md', ["\\title A11", "", "Text."]),
    write_lines(Dir, 'b.md', ["\\title B", "", "Text."]),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'texi', 'SETTINGS.pl'],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    atom_concat(Name, '.texic', Base),
    path_concat(Dir, 'man.cachedoc/texinfo', TexinfoDir),
    path_concat(TexinfoDir, Base, File),
    file_to_string(File, Texinfo).

write_lines(Dir, Name, Lines) :-
    lines_text(Lines, Text),
    path_concat(Dir, Name, File),
    string_to_file(Text, File).

% ---------------------------------------------------------------------------
:- doc(section, "Formulas and filling space").

:- test texinfo_has(Lines, Str)
   : (Lines = ["with $\\bigwedge_j x_j$ in it"],
      Str = "with @math{\\bigwedge_j x_j} in it")
   + not_fails
   # "A formula stays in its line, as TeX, which info shows.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["- $x^2$ :: some math"],
      Str = "@item @math{x^2} \nsome math")
   + not_fails
   # "Also when it is the label of an item.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["the set $\\{a\\}$"],
      Str = "@math{\\{a\\}}")
   + not_fails
   # "Braces that match need nothing...".

:- test texinfo_has(Lines, Str)
   : (Lines = ["$\\left\\{ x \\right.$"],
      Str = "@math{\\left\\lbrace  x \\right.}")
   + not_fails
   # "... and the others are named, since @tt{@@math} ends at the
      brace that closes it.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["$a @@ b$"],
      Str = "@math{a @@ b}")
   + not_fails
   # "An @tt{@@} is escaped.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["@begin{displaymath}", "x^2", "@end{displaymath}"],
      Str = "@ifinfo\n@display\n@math{")
   + not_fails
   # "A long formula is in a display of its own in info...".

:- test texinfo_has(Lines, Str)
   : (Lines = ["@begin{displaymath}", "x^2", "@end{displaymath}"],
      Str = "@tex\n$$")
   + not_fails
   # "... and is TeX's in pdf.".

:- test texinfo_has(Lines, Str)
   : (Lines = ["left @hfill right"],
      Str = "left @inlinefmt{tex,@hfill}right")
   + not_fails
   # "Only TeX gets the filling space: makeinfo does not know
      @tt{@@hfill}.".

% ---------------------------------------------------------------------------

:- doc(section, "Characters in TeX").

:- test tex_shows(Chars, N)
   : (Chars = "⁰⁹⁺ⁿ₀₉₋〈〉⟩⟦⟧⟪⟫《》「」①⑩❶❿▭⛶", N = 0)
   + not_fails
   # "The characters that @tt{lpdocboxchars.tex} adds to those of
      @tt{texinfo.tex}.".

:- test tex_shows(Chars, N)
   : (Chars = "Жア⚡🐞", N = 4)
   + not_fails
   # "Any other character is a box with its code, and is still reported
      in the log.".

:- test tex_shows(Chars, N)
   : (Chars = "aé→─✓", N = 0)
   + not_fails
   # "Those with a definition already keep it.".

:- pred tex_shows(Chars, N) # "@tt{pdftex}, with the definitions of
   @tt{lpdoc}, typesets each of the characters in the string @var{Chars}
   as something that is not empty, with no errors, and reports @var{N} of
   them as not defined. It is not checked if there is no @tt{pdftex}.".

tex_shows(Chars, N) :-
    ( find_executable(pdftex, _) ->
        mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
        once_port_reify(tex_undefined(Dir, Chars, N0), Port),
        rmtempdir(Dir),
        port_call(Port),
        N0 = N
    ; true
    ).

:- pred tex_undefined(+Dir, +(string, Chars), -(int, N)) # "As
   @pred{tex_shows/2}, in the directory @var{Dir}. An error makes it
   fail, since then the status of @tt{pdftex} is not 0.".

tex_undefined(Dir, Chars, N) :-
    copy_tex_file('texinfo.tex', Dir),
    copy_tex_file('lpdocboxchars.tex', Dir),
    findall(L, (member(C, Chars), tex_nonempty(C, L)), Ls),
    append(Ls, ["@end tex", "@bye"], Ls1),
    lines_text(["\\input texinfo", "@tex", "\\input lpdocboxchars"|Ls1], Text),
    path_concat(Dir, 'chars.tex', TexFile),
    string_to_file(Text, TexFile),
    process_call(path(pdftex), ['-interaction=nonstopmode', 'chars.tex'],
                 [cwd(Dir), stdin(null), stdout(string(Out)), stderr(null),
                  env(['max_print_line'='1000']), status(0)]),
    findall(x, (append(_, Rest, Out), append("not defined for", _, Rest)), Xs),
    length(Xs, N).

:- pred copy_tex_file(+File, +Dir) # "Copies @var{File}, one of the TeX
   files of @tt{lpdoc}, to @var{Dir}.".

copy_tex_file(File, Dir) :-
    path_concat('etc', File, Path),
    bundle_path(lpdoc, Path, From),
    path_concat(Dir, File, To),
    copy_file(From, To).

:- pred tex_nonempty(+(character_code, C), -(string, L)) # "@var{L} is a
   line of TeX that gives an error if @var{C} is typeset as nothing.".

tex_nonempty(C, L) :-
    list_concat(["\\setbox0=\\hbox{", [C],
                 "}\\ifdim\\wd0=0pt \\errmessage{Empty}\\fi"], L).

% ---------------------------------------------------------------------------

:- doc(section, "Dvi and ps").

:- test outputs_kept(Formats, Files)
   : (Formats = [info, ps, dvi], Files = ['doc.info', 'doc.ps', 'doc.dvi'])
   + not_fails
   # "A document asked for in @tt{dvi} or @tt{ps} is left next to its
      source, and its other outputs are not deleted.".

:- test outputs_kept(Formats, Files)
   : (Formats = [texi, dvi], Files = ['doc.dvi', 'doc-figs/fig_autofig.eps'])
   + not_fails
   # "The figures of a @tt{.dvi} are next to it, also when what was
      generated before did not need them as @tt{.eps}.".

:- pred outputs_kept(Formats, Files) # "After running @tt{lpdoc} for each
   of the @var{Formats}, in that order, on a document with a figure, all
   the @var{Files} exist. It is not checked if a tool that is needed is
   not installed.".

outputs_kept(Formats, Files) :-
    ( member(Tool, [tex, dvips, makeinfo]), \+ find_executable(Tool, _) ->
        true
    ; mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
      once_port_reify(outputs_in(Dir, Formats, Files), Port),
      rmtempdir(Dir),
      port_call(Port)
    ).

outputs_in(Dir, Formats, Files) :-
    write_lines(Dir, 'fig.eps',
                ["%!PS-Adobe-3.0 EPSF-3.0", "%%BoundingBox: 0 0 40 30",
                 "0 0 40 30 rectfill", "showpage", "%%EOF"]),
    write_lines(Dir, 'doc.md', ["\\title Doc", "", "A figure:", "", "@image{fig}"]),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    ( member(Format, Formats),
        % (the status is not 0 if there is no converter for the images)
        process_call(Lpdoc, ['-t', Format, 'doc.md'],
                     [cwd(Dir), stdout(null), stderr(null), status(_)]),
        fail
    ; true
    ),
    \+ ( member(File, Files),
         path_concat(Dir, File, Path),
         \+ file_exists(Path) ).

% ---------------------------------------------------------------------------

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
