:- module('autodoc_man.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the man backend").

:- doc(module, "These tests run the @tt{lpdoc} command on a small
   manual in a temporary directory, and check the man page that it
   writes. The manual's output name (@tt{mytool}) differs from its main
   module (@tt{main}), as that of lpdoc itself does (@tt{lpdoc},
   @tt{lpdoc_ref_man}).").

:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).

% ---------------------------------------------------------------------------
:- doc(section, "The name of the page").

:- test man_has(Str) : (Str = ".TH mytool l ") + not_fails
   # "The header names the page as its file, which is what @apl{man}
      is given, ...".

:- test man_has(Str) : (Str = ".SH NAME\nmytool \\- A tool.\n") + not_fails
   # "... and so does its NAME section (plain, as @apl{whatis} reads
      it), ...".

:- test man_has(Str) : (Str = "The mytool reference manual") + not_fails
   # "... and the pointer to the manual at its end, ...".

:- test man_has(Str) : (Str = ".TH main") + fails
   # "... rather than as the main module of the manual.".

% ---------------------------------------------------------------------------
:- doc(section, "The layout of the page").

:- test man_has(Str) : (Str = "Someone") + fails
   # "The copyright of the manual is left out (too long for a man page).".

:- test man_has(Str) : (Str = "\n\n.") + fails
   # "No blank line comes before a request, which either makes the
      space before it (e.g., a section or a list item) or needs none.".

:- test man_has(Str) : (Str = "(with \\fBcode\\fR).") + not_fails
   # "A font is changed within the line, so that the text stays next
      to the punctuation around it.".

:- test man_has(Str) : (Str = ".RS 2\n.IP 1. 4\nFirst") + not_fails
   # "The items of a list are indented paragraphs, ...".

:- test man_has(Str) : (Str = ".IP 2. 4\nSecond") + not_fails
   # "... numbered in an enumeration, ...".

:- test man_has(Str) : (Str = ".(l") + fails
   # "... with requests that man knows.".

:- test man_has(Str) : (Str = "\\e+ bar") + not_fails
   # "A backslash in the text is escaped, ...".

:- test man_has(Str) : (Str = "\n\\&.dotted") + not_fails
   # "... and so is a period at the start of a line (it would be read
      as a request, and the line lost).".

% ---------------------------------------------------------------------------
:- doc(section, "The characters of the page").

:- test man_has(Str) : (Str = "\\fBmytool \\-\\-help\\fR") + not_fails
   # "A hyphen is written as such (groff would show a plain @tt{-} as
      a typographic hyphen, which would not do in an option), ...".

:- test man_has(Str) :
   (Str = "Y = \\(aqq\\(aq, Z = \\(gab\\(ga, W = X\\(haY, V = \\(ti/f")
   + not_fails
   # "... and so are quotes, carets and tildes, ...".

:- test man_has(Str) : (Str = "https://\\:ciao\\-lang.org/\\:a\\-b/\\:c")
   + not_fails
   # "... also in a URL, which may then break after a slash.".

:- test man_has(Str) : (Str = "Jos\\('e M\\(:uller") + not_fails
   # "An accented letter is a glyph of man, ...".

:- test man_has(Str) : (Str = "Dvor\\[u030C]ak") + not_fails
   # "... or the letter and the combining accent, if groff or mandoc
      have no glyph for it, ...".

:- test man_has(Str) : (Str = "\\[u00E9]t\\[u00E9]") + not_fails
   # "... and a character that is not ASCII is written with its code,
      so that the page is ASCII.".

:- test man_has(Str) : (Str = "\\*") + fails
   # "No strings of the ms macros are used (man has none).".

% ---------------------------------------------------------------------------

:- pred man_has(Str) # "The man page that @tt{lpdoc} generates for the
   manual @tt{mytool}, of main module @tt{main}, contains @var{Str}.".

man_has(Str) :-
    mktempdir_in_tmp('lpdoc_test_XXXXXX', Dir),
    once_port_reify(man_in(Dir, Man), Port),
    rmtempdir(Dir),
    port_call(Port),
    append(_, Rest, Man),
    append(Str, _, Rest),
    !.

man_in(Dir, Man) :-
    atom_codes(Dir, DirCs),
    append("filepath := '", DirCs, Filepath0),
    append(Filepath0, "'.", Filepath),
    write_lines(Dir, 'SETTINGS.pl',
                [":- module(_, [], [doccfg]).",
                 "output_name := 'mytool'.",
                 Filepath,
                 "doc_structure := 'main'."]),
    write_lines(Dir, 'main.pl',
                [":- module(main, [], [assertions]).",
                 ":- doc(title, \"A tool\").",
                 ":- doc(copyright, \"Copyright (c) Someone.\").",
                 ":- doc(author, \"Jos@'{e} M@..{u}ller, Dvo@v{r}ak, \xE9\t\xE9\.\").",
                 ":- doc(summary, \"A summary (with @tt{code}).",
                 "Run @tt{mytool --help}, see @href{https://ciao-lang.org/a-b/c}.",
                 "",
                 "@begin{enumerate}",
                 "@item First.",
                 "",
                 "@item Second.",
                 "@end{enumerate}",
                 "",
                 "@begin{verbatim}",
                 "foo(X) :- \\\\+ bar(X).",
                 "Y = 'q', Z = `b`, W = X^Y, V = ~/f",
                 ".dotted line",
                 "@end{verbatim}\").",
                 ":- doc(module, \"Text.\")."]),
    bundle_path(lpdoc, builddir, 'bin/lpdoc', Lpdoc),
    process_call(Lpdoc, ['-t', 'manl', 'SETTINGS.pl'],
                 [cwd(Dir), stdout(null), stderr(null), status(0)]),
    path_concat(Dir, 'mytool.manl', File),
    file_to_string(File, Man).

write_lines(Dir, Name, Lines) :-
    lines_text(Lines, Text),
    path_concat(Dir, Name, File),
    string_to_file(Text, File).

lines_text([], []).
lines_text([L|Ls], Text) :-
    append(L, [0'\n|Text0], Text),
    lines_text(Ls, Text0).
