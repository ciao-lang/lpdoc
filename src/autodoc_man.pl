:- module(autodoc_man, [], [assertions, regtypes, fsyntax]).
% (Nothing is exported, because everything works using hooks)

:- doc(title,"Man Pages (man) backend").
:- doc(author,"Jose F. Morales").
:- doc(author,"Manuel Hermenegildo").

:- doc(module, "This module implements some limited support for direct
   output in unix @tt{man} format.").

:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_doctree)).
:- use_module(lpdoc(autodoc_images)).
:- use_module(lpdoc(autodoc_filesystem), [main_output_name/2]).
:- use_module(lpdoc(autodoc_aux), [ascii_blank_lines/2, ascii_hrule/1]).
:- use_module(lpdoc(comments), [stringcommand/1]).
%:- use_module(lpdoc(autodoc), 
%     [version_date/2, version_numstr/2]).

:- use_module(library(lists), [list_concat/2, append/3]).
:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(library(stream_utils), [file_to_string/2]).

% ======================================================================

:- multifile autodoc_rw_command_hook/4.

:- pred autodoc_rw_command_hook(Backend, DocSt, Command, NewCommand)
    : backend_id * docstate * doctree * doctree.

autodoc_rw_command_hook(man, DocSt, Command, NewCommand) :- !,
    rw_command(Command, DocSt, NewCommand).

:- multifile autodoc_escape_string_hook/5.

autodoc_escape_string_hook(man, _InputType, NS, _DocSt, VS) :- !,
    man_escape(NS, start, VS).

:- multifile autodoc_tokens_hook/3.

autodoc_tokens_hook(man, X, Ts) :- !,
    doctree_flat(X, Ts0, []),
    man_tokens(Ts0, Ts).

:- pred man_tokens(Ts0, Ts) # "@var{Ts} are the tokens @var{Ts0}
   without what roff would show as extra space or breaks: the blank
   lines and blanks before a request (on a line of its own), which
   either makes the space before it or needs none, a paragraph break
   or blanks before a paragraph break, the blanks at the start of a
   line, and a
   @tt{.sp} after a request that already leaves space (e.g.,
   @tt{.SH}).".

man_tokens(Ts0, Ts) :- man_line(Ts0, text, Ts).

:- pred man_tokens_(Ts0, St, Ts) # "@var{Ts} is @var{Ts0} as in
   @pred{man_tokens/2}, @var{St} being @tt{spaced} right after a
   request that leaves space (see @pred{spacing_request/1}), and
   @tt{text} otherwise.".

man_tokens_([], _, []).
man_tokens_([T|Ts0], St, Ts) :-
    ( T == raw_nleb ; blank_token(T) ),
    ( St = spaced -> true
    ; request_next(Ts0) -> true
    ; break_next(Ts0) % (a paragraph break follows)
    ), !,
    man_tokens_(Ts0, St, Ts).
man_tokens_([T|Ts0], St, [T|Ts]) :-
    ( T == raw_fc ; T == raw_nl ), !,
    drop_blank_tokens(Ts0, Ts1),
    man_line(Ts1, St, Ts).
man_tokens_([T|Ts0], St, [T|Ts]) :-
    T == raw_nleb, !, % (the text after it starts a line)
    drop_blank_tokens(Ts0, Ts1),
    man_tokens_(Ts1, St, Ts).
man_tokens_([T|Ts0], St0, [T|Ts]) :-
    ( ( T == raw_nleb ; blank_token(T) ) -> St = St0 ; St = text ),
    man_tokens_(Ts0, St, Ts).

:- pred man_line(Ts0, St, Ts) # "As @pred{man_tokens_/3}, for the
   tokens @var{Ts0} at the start of a line.".

man_line([T, N|Ts0], spaced, Ts) :-
    T == raw(".sp"), N == raw_nl, !,
    man_tokens_(Ts0, spaced, Ts).
man_line([T|Ts0], _, [T|Ts]) :-
    nonvar(T), T = raw([0'.|R]), !,
    ( spacing_request(R) -> St = spaced ; St = text ),
    request_rest(Ts0, Line, Ts1),
    append(Line, Ts2, Ts),
    man_tokens_(Ts1, St, Ts2).
man_line(Ts0, St, Ts) :-
    man_tokens_(Ts0, St, Ts).

:- pred request_rest(Ts, Line, Rest) # "@var{Line} are the tokens
   of @var{Ts} up to the end of the line, and @var{Rest} the others.".

request_rest([], [], []).
request_rest([T|Ts], Line, Rest) :-
    ( ( T == raw_nl ; T == raw_fc ) -> Line = [], Rest = [T|Ts]
    ; Line = [T|Line0], request_rest(Ts, Line0, Rest)
    ).

:- pred spacing_request(R) # "The request @var{R} (without its
   period) leaves space before what follows it.".

spacing_request(R) :-
    ( R = "SH"||_ ; R = "SS"||_ ; R = "IP"||_ ; R = "TP"||_
    ; R = "PP"||_ ; R = "sp"||_
    ), !.

:- pred request_next(Ts) # "The tokens @var{Ts} are blanks, then
   the start of a line with a request.".

request_next([T|Ts]) :-
    ( T == raw_nleb ; blank_token(T) ), !,
    request_next(Ts).
request_next([T|Ts]) :- T == raw_fc, request_after_fc(Ts).

:- pred break_next(Ts) # "The tokens @var{Ts} are blanks, then a
   paragraph break.".

break_next([T|Ts]) :- ( blank_token(T) ; T == raw_fc ), !, break_next(Ts).
break_next([T|_]) :- T == raw_nleb.

:- pred request_after_fc(Ts) # "The tokens @var{Ts}, at the start
   of a line, start a request.".

request_after_fc([T|Ts]) :- ( T == raw_fc ; T == nop ), !, request_after_fc(Ts).
request_after_fc([T|_]) :- nonvar(T), T = raw([0'.|_]).

:- pred drop_blank_tokens(Ts0, Ts) # "@var{Ts} is @var{Ts0} without
   the blank tokens it starts with.".

drop_blank_tokens([T|Ts0], Ts) :- blank_token(T), !, drop_blank_tokens(Ts0, Ts).
drop_blank_tokens(Ts, Ts).

:- pred blank_token(T) # "The token @var{T} writes nothing, or only
   blanks.".

blank_token(T) :- var(T), !.
blank_token(nop).
blank_token(raw_string(Cs)) :- blank_text(Cs).
blank_token(raw(Cs)) :- blank_text(Cs).

:- pred blank_text(Cs) # "@var{Cs} is a text of only blanks.".

blank_text([]).
blank_text([C|Cs]) :- integer(C), C =< 0' , blank_text(Cs).

:- pred man_escape(Cs, Pos, Es) # "@var{Es} is the text @var{Cs}
   escaped for roff, @var{Pos} being @tt{start} if it is at the start
   of a line (as the text may be). A backslash would start an escape,
   and a line that starts with a period or an apostrophe would be a
   request: @tt{\\&} (an empty character) goes before them.".

man_escape([], _, []).
man_escape([C|Cs], Pos, Es) :-
    ( C = 0'\\ -> Es = "\\e"||Es0
    ; Pos = start, ( C = 0'. ; C = 0'' ) -> Es = "\\&"||[C|Es0]
    ; Es = [C|Es0]
    ),
    ( C = 0'\n -> Pos1 = start ; Pos1 = inline ),
    man_escape(Cs, Pos1, Es0).

% ......................................................................

rw_command(sp(NS), _, NewAll) :- !,
    number_codes(N, NS),
    N1 is N+1,
    ascii_blank_lines(N1, NewCommand),
    NewAll = raw(NewCommand).
% roff collapses runs of spaces, so an unpaddable "\ " is used for each
rw_command(hsp(NS), _, R) :- !,
    ( catch(number_codes(N, NS), _, fail) -> true ; N = 1 ),
    roff_spaces(N, R0),
    R = raw(R0).
% A man page has no lengths. The vertical one is left out (see
% @hfill); the horizontal one becomes a single space, so that the words
% on either side do not run together.
rw_command(hspace(_), _, R) :- !, R = raw("\ ").
rw_command(vspace(_), _, R) :- !, R = raw("").

rw_command(linebreak,              _, [raw_fc, raw_nleb]) :- !.
% roff's .br request must sit alone on its own line.
rw_command(br(_),                  _, [raw_fc, raw(".br"), raw_nl]) :- !.
rw_command(p(""),                  _, [raw_fc, raw_nleb]) :- !.
rw_command(noindent(""),           _, []) :- !.
rw_command(mathenv(S),             _, [raw(S)]) :- !. % TODO: not supported
rw_command(mathenv(_,S),           _, [raw(S)]) :- !. % TODO: not supported
rw_command(defmathcmd_(_,_,_),     _,    []) :- !. % TODO: Not supported
rw_command(newblock(""),           _, [raw_nl]) :- !. % TODO: remove? just for bibrefs
% A list is indented (.RS, which also indents a list in an item further)
% and each item is a paragraph of its own (.IP or .TP, see the items
% below). Its body comes without the breaks around its items, and an
% enumeration with its items numbered (see rewrite_command_/3 for
% env_/2 in autodoc_doctree.pl).
rw_command(env_('itemize', X),     _, R) :- !, man_block(".RS 2", X, ".RE", R).
rw_command(env_('enumerate', X),   _, R) :- !, man_block(".RS 2", X, ".RE", R).
rw_command(env_('description', X), _, R) :- !, man_block(".RS 2", X, ".RE", R).
rw_command(env_('cartouche', X),   _, [raw_fc, raw_nleb, X, raw_fc, raw_nleb]) :- !.
rw_command(env_('note', X),        _, [raw_fc, raw_nleb, X, raw_fc, raw_nleb]) :- !.
rw_command(env_('alert', X),       _, [raw_fc, raw_nleb, X, raw_fc, raw_nleb]) :- !.
rw_command(env_('quotation', X),   _, quotation(X)) :- !.
rw_command(env_('center', X),      _, [raw_fc, raw_nleb, X, raw_fc, raw_nleb]) :- !. % (not centered)
% (man has no quotation; indent the block, as the other environments
% do, after a blank line, which .RS does not leave)
rw_command(quotation(X),           _, R) :- !,
    man_block(".RS 4", X, ".RE", R0),
    R = [raw_fc, raw(".sp"), raw_nl, R0].
% (as a quotation, and without filling)
rw_command(env_('verbatim', X),    _, R) :- !,
    man_block(".RS 4\n.nf", X, ".fi\n.RE", R0),
    R = [raw_fc, raw(".sp"), raw_nl, R0].
% Raw html means nothing in a man page; drop it.
rw_command(html_raw(_),            _, nop) :- !.
% In man pages we also playground links with URLs carrying programs.
rw_command(playground_link(_),     _, nop) :- !.
% (an item of a description, or with a label instead of the bullet,
% has it on a line of its own, the text going on indented below)
rw_command(item(S), _, NBody) :- !,
    ( doctree_is_empty(S) ->
        NBody = [raw_fc, raw(".IP \\(bu 2"), raw_nl]
    ; NBody = [raw_fc, raw(".TP 4"), raw_nl, S, raw_fc]
    ).
rw_command(itemlabel(L), _, [raw_fc, raw(".TP 4"), raw_nl, L, raw_fc]) :- !.
rw_command(item_env(_Style, X), _, NBody) :- !,
    NBody = [raw_fc, raw(".IP \\(bu 2"), raw_nl, X].
rw_command(item_num(S), _, NBody) :- !,
    ( S = "" ->
        NBody = [raw_fc, raw(".IP \\(bu 2"), raw_nl]
    ; NBody = [raw_fc, raw(".IP "), raw(S), raw(". 4"), raw_nl]
    ).
rw_command(footnote(Text), _DocSt, NBody) :- !,
    NBody = [raw_fc, raw(".B Note: "), raw_nl, Text, raw_nl, raw_nleb].
rw_command('}',                    _, raw("}")) :- !.
rw_command('{',                    _, raw("{")) :- !.
rw_command('@',                    _, raw("@")) :- !.
rw_command('\\',                   _, raw("\\e")) :- !.
rw_command(today(""),              _, raw("\*(td")) :- !.
rw_command(hfill(""),              _, []) :- !.
% Slide reveal boundaries do nothing in man; drop them so a
% deck still builds and man target shows every step at once.
rw_command(pause(_), _, nop) :- !.
% (overlays outside a section, see static_overlays/3)
rw_command(only(_, X), _, X) :- !.
rw_command(uncover(_, X), _, X) :- !.
rw_command(alt(_, X, _), _, X) :- !.
rw_command(slides(_), _, nop) :- !.
% No classes outside html: keep the text, drop the class.
rw_command(span(_, X), _, X) :- !.
% A man page has a single font size: keep the text
rw_command(fontsize(_, block, X), _, [raw_fc, raw_nleb, X, raw_fc, raw_nleb]) :- !.
rw_command(fontsize(_, inline, X), _, X) :- !.
rw_command(hrule(_), _, [raw_fc, raw(Rule), raw_nl]) :- !,
    ascii_hrule(Rule).
% Plain, unaligned text: there is no column width to compute here
% (same reason texinfo cannot either. Because of texinfo the
% header/body row choice has to be made at the row level rather than
% per cell.
rw_command(table_grouped(X), _, [raw_fc, X, raw_nl]) :- !.
% No side-by-side layout in a man page: the columns are stacked, each
% starting a new paragraph.
rw_command(columns_grouped(_Ws, Cols), _, R) :- !, man_col_join(Cols, R).
rw_command(col(_W, X),  _, R) :- !, R = X.
rw_command(row(X0),    _, R) :- !, man_sep_join(X0, X), R = [raw_fc, X, raw_nl].
rw_command(hrow(X0), _, R) :- !, man_sep_join(X0, X), R = [raw_fc, X, raw_nl].
rw_command(cell(X),   _, X) :- !.
rw_command(cellc(X),  _, X) :- !.
rw_command(cellr(X),  _, X) :- !.
rw_command(hcell(X),  _, X) :- !.
rw_command(hcellc(X), _, X) :- !.
rw_command(hcellr(X), _, X) :- !.
rw_command('`'([X]),               _, raw([X, 0'\\, 0'*, 0'`])) :- !.
rw_command(''''([X]),              _, raw([X, 0'\\, 0'*, 0''])) :- !.
 % NOTE: Escaped ^ due to fsyntax!
rw_command(^'^'([X]),               _, raw([X, 0'\\, 0'*, 0'^])) :- !.
rw_command('..'([X]),              _, raw([X])) :- !.
rw_command('"'([X]),               _, raw([X])) :- !.
 % NOTE: Escaped ~ due to fsyntax!
rw_command(^'~'([X]),               _, raw([X, 0'\\, 0'*, 0'~])) :- !.
rw_command('='([X]),               _, raw([X])) :- !.
rw_command('.'([X]),               _, raw([X])) :- !.
rw_command('u'([X]),               _, raw([X, 0'\\, 0'*, 0':])) :- !.
rw_command('v'([X]),               _, raw([X, 0'\\, 0'*, 0'v])) :- !.
rw_command('H'([X]),               _, raw([X])) :- !.
rw_command('t'([X, Y]),            _, raw([X, Y])) :- !.
rw_command('c'([X]),               _, raw([X, 0'\\, 0'*, 0',])) :- !.
rw_command('d'([X]),               _, raw([X])) :- !.
rw_command('b'([X]),               _, raw([X])) :- !.
rw_command('oe'(""),               _, raw("oe")) :- !.
rw_command('OE'(""),               _, raw("OE")) :- !.
rw_command('ae'(""),               _, raw("ae")) :- !.
rw_command('AE'(""),               _, raw("AE")) :- !.
rw_command('aa'(""),               _, raw("aa")) :- !.
rw_command('AA'(""),               _, raw("AA")) :- !.
rw_command('o'(""),                _, raw("o")) :- !.
rw_command('O'(""),                _, raw("O")) :- !.
rw_command('l'(""),                _, raw("l")) :- !.
rw_command('L'(""),                _, raw("L")) :- !.
rw_command('ss'(""),               _, raw("ss")) :- !.
rw_command('?'(""),                _, raw("?")) :- !.
rw_command('!'(""),                _, raw("!")) :- !.
rw_command('i'(""),                _, raw("i")) :- !.
rw_command('j'(""),                _, raw("j")) :- !.
rw_command(copyright(""),          _, raw("(c)")) :- !.
rw_command(iso(""),                _, raw("[*ISO*]")) :- !.
rw_command(bullet(""),             _, [raw_fc, raw("* ")]) :- !.
rw_command(result(""),             _, raw("=>")) :- !.
rw_command(href(URL),              _, raw(URL)) :- !.
rw_command(href(URL, Text), _DocSt, NBody) :- !,
    NBody = [Text, raw(" ("), raw(URL), raw(")")].
rw_command(email(Address), _DocSt, Address) :- !.
rw_command(email(Text, Address), _DocSt, NBody) :- !,
    NBody = [Text, raw(" ("), Address, raw(")")].
% A man page is plain roff text, which cannot show an image. If a .txt
% rendering has been provided (e.g., a diagram in ascii or utf8), that
% is the best the man page represent and the file is inserted as is;
% otherwise we just provide the name rather than convert it.
rw_command(image_auto(IFile, _), _DocSt, NBody) :- !,
    ( find_image_file(IFile, ['.txt'], TxtFile) ->
        file_to_string(TxtFile, Text),
        NBody = [raw(Text)]
    ; image_alt(IFile, Alt),
      NBody = [raw("[Image: "), raw(Alt), raw("]")]
    ).
%% Commands with a more or less direct translation to a man font
% (changed within the line, rather than with a request such as .B on a
% line of its own, which would separate the text from the punctuation
% around it; back to roman at the end, so that a font inside another
% one does not leave the text after them in the wrong font)
rw_command(Command, _DocSt, NewAll) :-
    rw_command_body(Command, Font, RBody),
    !,
    NewAll = [raw("\\f"), raw(Font), RBody, raw("\\fR")].
% .......... (icmd) ..........
rw_command(section_env(SecProps, _SectLabel, TitleR, Body), _DocSt, R) :- !,
    fmt_structuring(SecProps, TitleR, SectR),
    R = [SectR, Body].
rw_command(note(X), _DocSt, R) :- !,
    R = X.
rw_command(alert(X), _DocSt, R) :- !,
    R = X.
rw_command(bibitem(Label,_Ref), _DocSt, R) :- !,
    R = [item(bf([string_esc("["), string_esc(Label), string_esc("]")]))]. % TODO: use item_env
rw_command(idx_anchor(_, _, _, _, _, R0), _, R) :- !, R = R0.
rw_command(simple_link(_,_,_,_), _, nop) :- !.
rw_command(tip_link(_,_,_,_), _, nop) :- !.
rw_command(man_page(TitleR, Version, AuthorRs, AddressRs, StabilityR, SummaryR, UsageR), DocSt, R) :- !,
    fmt_man(TitleR, Version, AuthorRs, AddressRs, StabilityR, SummaryR, UsageR, DocSt, R).
rw_command(X, _DocSt, R) :- unrendered_cmd(X, man), !,
    R = [].
rw_command(X, _DocSt, _R) :- !,
    throw(error(domain_error, rw_command/3-env(['X'=X]))).

rw_command_body(bf(Body),    "B", Body) :- !.
rw_command_body(em(Body),    "I", Body) :- !.
rw_command_body(tt(Body),    "B", Body) :- !.
%% rw_command_body(tt(Body),"r",Body) :- !.
rw_command_body(key(Body), "B",          Body) :- !.
rw_command_body(var(Body), "I",          Body) :- !.
rw_command_body(missing_link(Text), "I", R) :- !, R = raw(Text).
rw_command_body(ref_link(_Link, Text), "I", R) :- !, R = raw(Text).
rw_command_body(ext_ref_link(_Manual, _Link, Text), "I", R) :- !, R = raw(Text).

% Join a row's already-rewritten cell results with two spaces between
% them (not before the first or after the last).
man_col_join([], []).
man_col_join([X], [X]) :- !.
man_col_join([X|Xs], [X, raw_fc, raw(".PP"), raw_nl|Ys]) :- man_col_join(Xs, Ys).

man_sep_join([], []).
man_sep_join([X], [X]) :- !.
man_sep_join([X|Xs], [X, raw("  ")|Ys]) :- man_sep_join(Xs, Ys).

fmt_man(TitleR, Version, AuthorRs, AddressRs, StabilityR, SummaryR, UsageR, _DocSt, R) :-
    % (the date in the header is only a release date)
    ( version_date(Version, Date), Date = _/_/_ ->
        true
    ; Date = ' '
    ),
    format_to_string("~w", [Date], DateStr),
    %       
    ( doctree_is_empty(TitleR) ->
        TitleR2 = [raw_nl]
    ; TitleR2 = [raw("\\- "), TitleR, raw("."), raw_nl]
    ),
    % (a section starts on the line after the text before it: a blank
    % line would add to the space that man already puts before it)
    ( Version = [] ->
        VersionR = []
    ; VersionR = [raw(".SH VERSION"), raw_nl,
                  raw("This man page corresponds to version "),
                  raw(~version_string(Version)), raw("."),
                  raw_nl]
    ),
    ( StabilityR = [] ->
        StabilityR2 = StabilityR
    ; StabilityR2 = [raw(".SH STABILITY"), raw_nl,
                     ~stability_note(StabilityR), raw_fc]
    ),
    ( UsageR = [] ->
        UsageR2 = UsageR
    ; UsageR2 = [raw(".SH SYNOPSIS"), raw_nl,
                 UsageR, raw_fc]
    ),
    man_lines(AuthorRs, AuthorRs2),
    ( AddressRs = [] ->
        AddressRs2 = []
    ; AddressRs2 = [raw_fc, raw(".sp"), raw_nl, ~man_lines(AddressRs)]
    ),
    % (named as its file, which is what man is given, rather than as
    % the main module, e.g., lpdoc_ref_man for lpdoc.manl)
    main_output_name(man, Name),
    atom_codes(Name, NameS),
    R = [raw(".TH "), raw(NameS),
         raw(" l """), raw(DateStr), raw(""""), raw_nl,
         raw(".SH NAME"), raw_nl,
         % (plain, as whatis and apropos read it)
         raw(NameS), raw(" "),
         TitleR2,
         raw(".IX "), raw(NameS), raw_nl,
         StabilityR2,
         raw(".SH DESCRIPTION"), raw_nl,
         SummaryR,
         raw_fc,
         VersionR,
         UsageR2,
         raw(".SH MORE INFO"), raw_nl,
         raw("This man page has been generated"), raw_nl,
         raw("automatically by the lpdoc autodocumenter."), raw_nl,
         raw("The "), raw(NameS), raw(" reference manual"), raw_nl,
         raw("provides further information. Versions of the"), raw_nl,
         raw("manual are available on-line and in printable form"), raw_nl,
         raw("(info/html/dvi/ps/...) - see the source or your"), raw_nl,
         raw("local installation information."), raw_nl,
         raw(".SH AUTHOR"), raw_nl,
         AuthorRs2,
         AddressRs2,
         raw_fc].

:- pred stability_note(R0, R) # "@var{R} is the stability note
   @var{R0} without the space around it, meant for the body of a
   manual (see @pred{stability_text_wrapper/4} in @tt{autodoc.pl}).".

stability_note([raw_nl|R0], R) :- append(R, [p("")], R0), !.
stability_note(R, R).

:- pred man_lines(Xs, R) # "@var{R} has each of @var{Xs} on a line
   of its own.".

man_lines([], []).
man_lines([X|Xs], [X|Rs]) :- man_lines_(Xs, Rs).

man_lines_([], []).
man_lines_([X|Xs], [raw_fc, raw(".br"), raw_nl, X|Rs]) :- man_lines_(Xs, Rs).

fmt_structuring(SecProps, TitleR, R) :-
    ( section_prop(level(Level), SecProps) ->
        % (subsections: they are in the DESCRIPTION section)
        ( Level >= 2, Level =< 4 -> R = [raw_fc, raw(".SS "), TitleR, raw_nl]
        ; throw(error(bad_level(Level), fmt_structuring/3))
        )
    ; throw(error(missing_level_prop(SecProps), fmt_structuring/3))
    ).

% ===========================================================================

:- multifile autodoc_is_operational_hook/2.
autodoc_is_operational_hook(man, _).

:- multifile autodoc_finish_hook/1.
autodoc_finish_hook(man) :- true.

:- multifile autodoc_gen_alternative_hook/2.
% note: no alternative formats here
autodoc_gen_alternative_hook(man, _) :- fail.

% roff collapses runs of spaces, so an unpaddable one is used for each
% (see rw_command(hsp(_),...))
roff_spaces(N, R) :- roff_spaces_(N, "", R).

roff_spaces_(N, A, A) :- N =< 0, !.
roff_spaces_(N, A, R) :- N1 is N-1, roff_spaces_(N1, "\\ "||A, R).

:- pred man_block(Begin, X, End, R) # "@var{R} is the block @var{X}
   between the requests @var{Begin} and @var{End}, each on lines of
   their own.".

man_block(Begin, X, End, R) :-
    R = [raw_fc, raw(Begin), raw_nl, X, raw_fc, raw(End), raw_nl].
