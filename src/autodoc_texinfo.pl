:- module(autodoc_texinfo, [], [assertions, regtypes, fsyntax, datafacts]).
% (Nothing is exported, because everything works using hooks)

:- doc(title,"Texinfo backend").
:- doc(author,"Manuel Hermenegildo").
:- doc(author,"Jose F. Morales").

:- doc(module, "This module implements the output format backend for
   @tt{texinfo} (see The GNU Texinfo Documentation System manual for
   more info). This backend is is used to generate both ps/pdf and
   info manuals.

   In this backend the documentation for a module is a texinfo
   chapter, suitable for inclusion in a wrapper ``main'' document
   file.").

:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_index)).
:- use_module(lpdoc(autodoc_doctree)).
:- use_module(lpdoc(autodoc_images)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_aux), [autodoc_process_call/3, cmd_logbase/3, ascii_hrule/1]).
:- use_module(library(lists),      [list_concat/2, append/3]).
:- use_module(library(terms),      [atom_concat/2]).
:- use_module(library(format),     [format/3]).
:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(lpdoc(comments), [stringcommand/1, version_descriptor/1]).
:- use_module(lpdoc(autodoc_messages)).

% ======================================================================

:- multifile autodoc_escape_string_hook/5.

autodoc_escape_string_hook(texinfo, InputType, NS, _DocSt, VS) :- !,
    ( InputType = normal ->
        texinfo_escape(NS, VS)
    ; InputType = verb ->
        texinfo_escape_verb(NS, VS)
    ; NS = VS
    ).

% ======================================================================

% Tips for info files (excerpt from info's info):
%
%  * Write the indexing commands that refer to a whole section
%    immediately after the section command, and write the indexing
%    commands that refer to a paragraph before that paragraph.
%
%  * Insert blank like between a sectioning command and the first
%    following sentence or paragraph, or between the indexing commands
%    associated with the sectioning command and the first following
%    sentence or paragraph, as shown in the tip on indexing.
%    Otherwise, a formatter may fold title and paragraph together.
%  
%  * Always insert a blank line before an `@table' command and after
%    an `@end table' command; but never insert a blank line after an
%    `@table' command or before an `@end table' command.
%  
%  * Insert blank lines before and after `@itemize' ... `@end itemize'
%    and `@enumerate' ... `@end enumerate' in the same way.

% Other tips from previous versions of LPdoc:
%
%    "In texinfo, it is important to eliminates any blanks or tabs
%    that appear at the beginning of a line. Although leading blanks
%    are OK for the printed manuals, they produce weird info files."

% ======================================================================

:- multifile autodoc_rw_command_hook/4.

:- pred autodoc_rw_command_hook(Backend, DocSt, Command, NewCommand)
    : backend_id * docstate * doctree * doctree.

autodoc_rw_command_hook(texinfo, DocSt, Command, NewCommand) :- !,
    rw_command(Command, DocSt, NewCommand).

%% Refs to nodes / sections / chapter --some chars not allowed.
rw_command(missing_link(Text), _DocSt, R) :- !,
    % TODO: leave as @ref or as normal text?
    SectLabel = Text, % just in case the reference was not found
    R = [raw("@ref"), raw("{"), raw(SectLabel), raw("}")].
% texinfo's own way of pointing into another manual: the fourth
% argument of @ref names the info file, and info turns it into "*note
% (manual)node::", which the reader resolves when the document is
% read. Nothing here has to have seen that manual: without its index
% the node is the label as written, which is exactly what the node is
% named after anyway. In print it comes out simply as a mention of the
% section and the manual.
rw_command(ext_ref_link(Manual, Link, Text), _DocSt, R) :- !,
    atom_codes(Manual, ManualS),
    ( Link = link_to(Base, local_label(Title)) ->
        section_ref_args(Base, Title, Args),
        R = [raw("@ref{"), raw(Args), raw(","), raw(ManualS), raw("}")]
    ; ( Link = link_to(_, SectLabel0) ->
          get_nodename(SectLabel0, SectLabel)
      ; fix_nodename(Text, SectLabel)
      ),
      R = [raw("@ref"), raw("{"), raw(SectLabel), raw(",,,"), raw(ManualS), raw("}")]
    ).
rw_command(ref_link(Link, Text), _DocSt, R) :- !,
    ( Link = link_to(Base, local_label(Title)) ->
        section_ref_args(Base, Title, Args),
        R = [raw("@ref{"), raw(Args), raw("}")]
    ; ( Link = link_to(_, SectLabel0) ->
          get_nodename(SectLabel0, SectLabel)
      ; SectLabel = Text % just in case the reference was not found
      ),
      R = [raw("@ref"), raw("{"), raw(SectLabel), raw("}")]
    ).
rw_command(sp(NS), _, NewCommand) :- !,
    NewCommand = infocmd("sp", raw(NS)).
% "@ " is an interword space texinfo will not collapse, so N of them
% are N spaces in the printed output and in info alike.
rw_command(hsp(NS), _, R) :- !,
    ( catch(number_codes(N, NS), _, fail) -> true ; N = 1 ),
    tex_spaces(N, R).
% A vertical length is sayable in print, through @tex, which has to be
% on lines of its own -- makeinfo passes over the block, so info simply
% does not get the space.
rw_command(vspace(Len), _, R) :- !,
    R = [raw_nl, raw("@tex"), raw_nl, raw("\\vskip "), raw(Len), raw_nl,
         raw("@end tex"), raw_nl].
% A horizontal one is not: @tex cannot appear in the middle of a line
% ("@tex should only appear at the beginning of a line"), and texinfo
% has no length command of its own. One space then, rather than none:
% the amount is lost either way, but leaving it out altogether runs the
% words on either side together, which is worse than approximating.
rw_command(hspace(_), _, R) :- !, R = raw("@ ").

rw_command(p(""),        _, [raw_fc, raw_nleb]) :- !.
rw_command(noindent(""), _, infocmd("noindent")) :- !.
% Info shows the source of the formulas.
rw_command(mathenv(S),          _, R) :- !,
    texinfo_math(S, S1),
    R = [raw("@math{"), raw(S1), raw("}")].
% (no @displaymath: makeinfo has it only since texinfo 6.8)
rw_command(mathenv(display,S),  _, R) :- !,
    R = [infoenv("tex", [raw("$$"), raw(S), raw("$$"), raw_nl]),
         if(info, infoenv("display", mathenv(S)))].
rw_command(defmathcmd_(Cmd,NS,Def), _, R) :- number_codes(N, 10, NS), !,
    % new math command (MathJax)
    def_cmd_args(1, N, Args),
    R = infoenv("tex", [
          % I must use \gdef (not \def) because @tex regions are
          % processed in a TeX group.
          raw("\\gdef"), Args, raw(Cmd), raw("{"), raw(Def), raw("}")
%              raw("\\newcommand{"), raw(Cmd), raw("}["), raw(N), raw("]{"), raw(Def), raw("}")
        ]).
rw_command(newblock(""), _, [infocmd("*")]) :- !. % TODO: remove? just for bibrefs
rw_command(env_('itemize', X),     _, [infocmd("itemize", raw("@bullet{}")), X, infocmd("end", raw("itemize"))]) :- !.
rw_command(env_('enumerate', X),   _, [infocmd("enumerate", []), X, infocmd("end", raw("enumerate"))]) :- !.
rw_command(env_('description', X), _, [infocmd("table", raw("@asis")), X, infocmd("end", raw("table"))]) :- !.
rw_command(env_('cartouche', X),   _, [infocmd("cartouche", []), X, infocmd("end", raw("cartouche"))]) :- !.
rw_command(env_('note', X),        _, [infocmd("cartouche", []), X, infocmd("end", raw("cartouche"))]) :- !.
rw_command(env_('alert', X),       _, [infocmd("cartouche", []), X, infocmd("end", raw("cartouche"))]) :- !.
rw_command(env_('quotation', X),   _, quotation(X)) :- !.
% Centering exists only in TeX (see etc/lpdoccenter.tex); info keeps
% the text as it is. As for font sizes (see fontsize/3 below), the TeX
% is in @tex blocks, with blank lines around them.
rw_command(env_('center', X),      _, R) :- !,
    R = [raw_fc, raw_nl, raw("@tex"), raw_nl,
         raw("\\par\\lpdoccenterbegin"), raw_nl,
         raw("@end tex"), raw_nl, raw_nl,
         X,
         raw_fc, raw_nl, raw("@tex"), raw_nl,
         raw("\\par\\lpdoccenterend"), raw_nl,
         raw("@end tex"), raw_nl, raw_nl].
rw_command(env_('verbatim', X),    _, [infocmd("smallexample", []), X, infocmd("end", raw("smallexample"))]) :- !.
% Raw html. Nothing comes of it in the pdf or info that lpdoc actually
% produces, but texinfo has its own @html block, so pass it through as
% one: it then survives if html is ever generated from the texinfo.
rw_command(html_raw(X),            _, R) :- !,
    R = [infocmd("html"), X, infocmd("end", raw("html"))].
% Side-by-side columns: uses texinfo's @multitable, which seems the
% most appropriate for this: a one-row multitable is exactly a set of
% columns, and it lays them out side by side both in tex/pdf and in
% info, including code blocks.
rw_command(columns_grouped(Ws, Cols), _, R) :- !,
    texinfo_colfracs(Ws, Fracs),
    texinfo_tab_join(Cols, X),
    R = infoenv("multitable", raw(Fracs), infocmd("item", X)).
rw_command(col(_W, X),             _, R) :- !, R = X.
rw_command(item(S), _, R) :- !, % (for lists and descriptions)
    % TODO: use item_env
    ( doctree_is_empty(S) ->
        % TODO: in order to use infocmd properly in this case,
        % item_env/2 should be defined (equivalent to the section
        % problem) -- JF
        R = [raw_fc, raw("@item ")]
    ; R = infocmd("item", S)
    ).
% (outside an itemized list, see env_('itemize', _) in autodoc_doctree.pl)
rw_command(itemlabel(L), _, R) :- !,
    R = [raw_fc, raw("@item "), L, raw(" ")].
rw_command(item_env(_Style, X), _, R) :- !, % (items for lists)
    % TODO: in order to use infocmd properly in this case,
    % item_env/2 should be defined (equivalent to the section
    % problem) -- JF
    R = [raw_fc, raw("@item "), X].
rw_command(item_num(S), _, R) :- !, % (for enumerations)
    ( S = "" ->
        % (see comment above about item/1)
        R = [raw_fc, raw("@item ")]
    ; % TODO: This is really a hack
      % texinfo does not support explicit values, so we emulate them
      %% % (in this case, we use itemize_none instead of enumerate)
      %% R = infocmd("item", [raw(S), raw(". ")])
      % (in this case, we use description_env instead of enumerate)
       R = [raw_fc, raw("@item @ @ "), raw(S), raw(".")]
    ).
% TODO: is @today here a tex command? 'infocmd' broke pdf alignment
rw_command(today(""),       _, [raw("@today"), raw_nl]) :- !.
%rw_command(today(""),       _, infocmd("today", [])) :- !.
% Slide reveal boundaries do nothing in texinfo; drop them so a
% deck still builds and texinfo target shows every step at once.
rw_command(pause(_), _, nop) :- !.
% (overlays outside a section, see static_overlays/3)
rw_command(only(_, X), _, X) :- !.
rw_command(uncover(_, X), _, X) :- !.
rw_command(alt(_, X, _), _, X) :- !.
rw_command(slides(_), _, nop) :- !.
rw_command(cellopts(_), _, nop) :- !.
% No classes outside html: keep the text, drop the class.
rw_command(span(_, X), _, X) :- !.
% Font sizes exist only in TeX (see etc/lpdocfontsizes.tex); info keeps
% the text. A block puts its TeX in @tex, which has to be on lines of
% its own, and has blank lines around it so that info does not run the
% paragraphs on either side together. Inline, it has to be @inlineraw.
rw_command(fontsize(Size, block, X), _, R) :- !,
    atom_codes(Size, SizeS),
    R = [raw_fc, raw_nl, raw("@tex"), raw_nl,
         raw("\\par\\lpdocsizebegin{"), raw(SizeS), raw("}"), raw_nl,
         raw("@end tex"), raw_nl, raw_nl,
         X,
         raw_fc, raw_nl, raw("@tex"), raw_nl,
         raw("\\par\\lpdocsizeend"), raw_nl,
         raw("@end tex"), raw_nl, raw_nl].
rw_command(fontsize(Size, inline, X), _, R) :- !,
    atom_codes(Size, SizeS),
    R = [raw("@inlineraw{tex,@lpdocsizebegin{"), raw(SizeS), raw("}}"),
         X,
         raw("@inlineraw{tex,@lpdocsizeend}")].
rw_command(hrule(_), _, [raw_fc, raw(Rule), raw_nl]) :- !,
    % Texinfo has no rule primitive; a dashed line reads as one both
    % in info (plain text) and in the tex/pdf path.
    ascii_hrule(Rule).
% A fixed, 10-column width template (exact content-measured template
% not available here (would have to measure cell widths in
% autodoc_doctree.pl). Verified with makeinfo that unused trailing
% template columns are harmless for a narrower table.
rw_command(table_grouped(X), _, R) :- !,
    R = infoenv("multitable", raw("{aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa} {aaaaaaaaaaaaaaaaaaaa}"), X).
% infocmd(Cmd, X) (not the bare, argument-less form) puts X -- the
% row's cells, @tab-joined below -- directly after "@item " on the same
% line. The header/body choice has to be made here, at the row level:
% by the time this clause runs the cells (X0) are already rewritten
% into plain texinfo text, one list element per original cell/hcell
% (see rewrite_cmd_args/4), so there is no cell/hcell structure left to
% inspect (see table_group_rows/2's own comment, in autodoc_doctree.pl)
% -- hence @item/@headitem is picked from how the row itself was
% written (plain vs @hrow), not from its cells.
rw_command(row(X0),    _, R) :- !, texinfo_tab_join(X0, X), R = infocmd("item", X).
rw_command(hrow(X0), _, R) :- !, texinfo_tab_join(X0, X), R = infocmd("headitem", X).
% Alignment has no @multitable equivalent; cellc/cellr/hcellc/hcellr
% fall back to plain cells here (html is where alignment shows).
rw_command(cell(X),   _, R) :- !, R = X.
rw_command(cellc(X),  _, R) :- !, R = X.
rw_command(cellr(X),  _, R) :- !, R = X.
rw_command(hcell(X),  _, R) :- !, R = X.
rw_command(hcellc(X), _, R) :- !, R = X.
rw_command(hcellr(X), _, R) :- !, R = X.
% (makeinfo does not know @hfill; info just does not get the space)
rw_command(hfill(""), _, raw("@inlinefmt{tex,@hfill}")) :- !.
rw_command(iso(""),   _, raw("@key{ @bullet{} ISO @bullet{} }")) :- !.
rw_command(href(URL), _, NBody) :- !,
    NBody = [raw("@uref{"), raw(URL), raw("}")].
rw_command(href(URL, Text), _DocSt, NBody) :- !,
    NBody = [raw("@uref{"), raw(URL), raw(","), Text, raw("}")].
% The URL with the (whole) program is a clickable link with Label and
% an arrow, hiding the link, and in info, where the link must be
% written out, the URL is placed in a footnote. The conditionals go
% outside @flushright, which prints every input line, even theirs.
rw_command(playground_link(URL), _DocSt, R) :- !,
    Label = "Load in playground",
    R = [if(tex, infoenv("flushright",
                   [raw("@uref{"), raw(URL), raw(",,@sansserif{"), raw(Label),
                    raw("} @math{@nearrow}}")])),
         if(info, infoenv("flushright",
                    [raw(Label), raw(" "), footnote(href(URL))]))
        ].
rw_command(email(Address), _, NBody) :- !,
    NBody = [raw("@email{"), Address, raw("}")].
rw_command(email(Text, Address), _DocSt, NBody) :- !,
    NBody = [raw("@email{"), Address, raw(","), Text, raw("}")].
% A single @image command serves every alternative of this backend,
% because each backend looks for its own extension: 
%
%   pdf pdftex tries .pdf before .png (texinfo.tex states "PDF first
%            since if someone has a scalable image, presumably better
%            to use that than a bitmap"), so an eps source is turned
%            into a pdf and stays vectorial
%   info     makeinfo requires a raster, and writes an image reference
%            that Emacs renders
%   dvi, ps  plain tex, uses \epsfbox{name.eps}
%
% They coexist in one directory, named relative to the .texi (see
% info_img_dir/1), from which the rasters alone are copied next to the
% .info (see copy_info_images/0). The eps is produced only when
% something actually asks for dvi or ps as a document target.
%
% Note that a missing image is not an error for makeinfo: it falls back
% to the alt text, which is why one is always passed.
rw_command(image_auto(IFile0, Opts0), DocSt, NBody) :- !,
    ( Opts0 = [W, H, _Class] -> Opts = [W, H] ; Opts = Opts0 ), % (no classes)
    all_setting_values(docformat, Formats),
    info_img_dir(ImgDir),
    image_alt(IFile0, Alt),
    ( member(pdf, Formats) ->
        % An eps is vectorial and pdftex reads a pdf directly, so it is
        % converted rather than rasterized (see convert_image_from/6 for
        % why the pdf is not merely looked up). Anything else keeps the
        % raster path.
        ( convert_image_from(ImgDir, IFile0, ['.eps'], '.pdf', DocSt, IFileP0) ->
            IFileP = IFileP0
        ; img_locate(ImgDir, IFile0, ['.png', '.jpg'], DocSt, IFileP)
        )
    ; IFileP = none
    ),
    ( member(info, Formats) ->
        img_locate(ImgDir, IFile0, ['.png', '.jpg'], DocSt, IFileR),
        % A hand-written .txt rendering of the image, if the author
        % supplied one, goes beside it: makeinfo picks it up on its own
        % and puts its contents in the image reference as text=, which
        % is what a reader that cannot show the picture is given. 
        ( find_image_file(IFile0, ['.txt'], _) ->
            img_locate(ImgDir, IFile0, ['.txt'], DocSt, _)
        ; true
        )
    ; IFileR = none
    ),
    ( ( member(dvi, Formats) ; member(ps, Formats) ) ->
        img_locate(ImgDir, IFile0, ['.eps'], DocSt, IFileE)
    ; IFileE = none
    ),
    ( IFileP = none, IFileR = none, IFileE = none ->
        % Nothing was requested that needs an image (generating just the
        % .texi, say), but the name still has to be written
        img_locate(ImgDir, IFile0, ['.png', '.jpg'], DocSt, IFileAny)
    ; IFileAny = none
    ),
    % The name in @image carries no extension, each back end appends its
    % own, so any of the conversions tells us what to write
    ( image_ref_name([IFileP, IFileR, IFileE, IFileAny], IFile2) ->
        % The image that ends up in print is the one to measure, and it
        % is needed with its extension, unlike the name is fully written
        % in the command
        first_img_file([IFileP, IFileR, IFileAny], PrintFile),
        img_size_opts(Opts, PrintFile, Opts1),
        build_texinfo_image_command(IFile2,Opts1,Alt,NBody)
    ; autodoc_message(error, "-> Adding dummy text for missing image ~w", [IFile0]),
      NBody = [raw("[ Image: "),raw(IFile0),raw(" ]")]
    ).
rw_command('}',                _, raw("@}")) :- !.
rw_command('{',                _, raw("@{")) :- !.
rw_command('@',                _, raw("@@")) :- !.
rw_command('\\',               _, raw("\\")) :- !.
rw_command('`'([X]), _, raw("@`"||[X])) :- !.
rw_command(''''("i"), _, raw("@\'{@dotless{i}}")) :- !. %% Special case for i
rw_command(''''([X]), _, raw("@\'"||[X])) :- !.
% NOTE: Escaped ^ due to fsyntax!
rw_command(^'^'([X]),  _, raw("@^"||[X])) :- !.
rw_command('..'("i"), _, raw("@\"{@dotless{i}}")) :- !. %% Special case for i
rw_command('..'([X]), _, raw("@\""||[X])) :- !.
rw_command('"'("i"),  _, raw("@\"{@dotless{i}}")) :- !. %% Special case for i
rw_command('"'([X]),  _, raw("@\""||[X])) :- !.
% NOTE: Escaped ~ due to fsyntax!
rw_command(^'~'([X]),  _, raw("@~"||[X])) :- !.
rw_command('='([X]),  _, raw("@="||[X])) :- !.
%% Commands with a more or less direct translation to a texinfo command
rw_command(Command, _DocSt, NewAll) :-
    rw_command_body(Command, NewCommand, Body),
    !,
    NewAll = [raw("@"), raw(NewCommand), raw("{"), Body, raw("}")].
% .......... (icmd) ..........
rw_command(infocmd(Cmd), _, NewCommand) :- !,
    % TODO: This one does not add trailing blank, this is why it
    %       is not equivalent to infocmd(Cmd, []). Is that
    %       necessary for 'info'? --JF
    NewCommand = [raw_fc, raw("@"), raw(Cmd), raw_nleb].
rw_command(infocmd(Cmd, Rest), _, NewCommand) :- !,
    NewCommand = [raw_fc, raw("@"), raw(Cmd), raw(" "), Rest, raw_nleb].
rw_command(infoenv(Cmd, Body), _DocSt, R) :- !,
    R = [infocmd(Cmd),
         Body,
         infocmd("end", raw(Cmd))].
rw_command(infoenv(Cmd, Param, Body), _DocSt, R) :- !,
    R = [infocmd(Cmd, Param),
         Body,
         infocmd("end", raw(Cmd))].
% an environment that only shows in tex (without text duplication)
% TODO: a direct tex backend would deprecate hacks like this one
rw_command(infoenv_onlytex(Cmd, Body), _DocSt, R) :- !,
    R = [if(tex, infocmd(Cmd)),
         Body,
         if(tex, infocmd("end", raw(Cmd)))].
%
rw_command(section_env(SecProps, SectLabel, TitleR, BodyR), DocSt, R) :- !,
    fmt_section_env(SecProps, SectLabel, TitleR, BodyR, DocSt, R).
% Each component is written as a chapter. In info, where the menus follow
% the structure of the manual, its sections go as deep as its menu entry
% (pdf keeps a chapter for each component).
rw_command(backend_include_component(Name, Depth), _DocSt, R) :- !,
    atom_codes(Name, NameS),
    IncludeR = infocmd("include", raw(NameS)),
    ( Depth = 0 -> R = IncludeR
    ; repeat_infocmd(Depth, "lowersections", LowerR),
      repeat_infocmd(Depth, "raisesections", RaiseR),
      R = [if(info, LowerR), IncludeR, if(info, RaiseR)]
    ).
rw_command(hfill, _DocSt, R) :- !, % vertical space
    %% some versions of makeinfo do not seem to like @hfill... 
    R = if(tex, infocmd("hfill")).
% @* is texinfo's own forced-line-break-without-new-paragraph command;
% a plain newline in the generated .texi would not do (texinfo fills
% and reflows ordinary prose regardless of source line breaks).
rw_command(linebreak,        _, [raw_fc, raw_nleb]) :- !.
% @* is texinfo's forced line break within a paragraph (a plain newline
% in the .texi would be reflowed away). Note it is only valid in
% horizontal mode, which is why the linebreak icmd above does not use
% it: that one is also emitted after block environments, i.e. in
% vertical mode, where @* raises "You can't use @unskip in vertical
% mode".
rw_command(br(_),            _, [raw("@*"), raw_nl]) :- !.
rw_command(subsection_title(Xs), _DocSt, R) :- !,
    R = infoenv("strong", Xs).
rw_command(twocolumns(X), _DocSt, R) :- !, R = X. % ignore
rw_command(itemize_env(none, Xs), _DocSt, R) :- !,
    R = infoenv("itemize", raw("@w"), Xs).
rw_command(itemize_env(plain, Xs), _DocSt, R) :- !,
    R = infoenv("itemize", raw("@w"), Xs).
rw_command(itemize_env(minus, Xs), _DocSt, R) :- !,
    R = infoenv("itemize", raw("@minus"), Xs).
rw_command(itemize_env(_, Xs), _DocSt, R) :- !,
    R = infoenv("itemize", raw("@bullet"), Xs).
rw_command(description_env(Xs), _DocSt, R) :- !,
    % TODO: strong moved to itemize
    R = infoenv("table", raw("@asis"), Xs).
%       R = infoenv("table", Xs).
rw_command(cartouche(X), _DocSt, R) :- !,
    R = infoenv("cartouche", X).
rw_command(optional_cartouche(X), _DocSt, R) :- !,
    % (a cartouche only in tex, with some internal padding)
    R = [if(tex, infocmd("vfill")),
         infoenv_onlytex("cartouche", [
           if(tex, sp("1")),
           X,
           if(tex, sp("1"))
         ]),
         if(tex, infocmd("vfill"))
         ].
rw_command(note(X), _DocSt, R) :- !,
    R = infoenv("cartouche", X).
rw_command(alert(X), _DocSt, R) :- !,
    R = infoenv("cartouche", X).
rw_command(bibitem(Label,_Ref), _DocSt, R) :- !,
    R = [item(bf([string_esc("["), string_esc(Label), string_esc("]")]))]. % TODO: use item_env
rw_command(idx_anchor(Mode, Type, _Label, Key, _OutLink, Text), DocSt, R) :- !,
    Indices = ~idx_get_indices(Mode, Type),
    IdxR = ~fmt_backend_idx(Indices, Key, DocSt),
    ( doctree_is_empty(IdxR) -> R = Text
    ; % Index entries take lines of their own, so the text before them
      % has to end in a comment: otherwise its line break is read as a
      % space, as in "(@pred{foo/1}" -> "( foo/1".
      R = [raw_fc_end("@c"), IdxR, Text]
    ).
rw_command(copyright_page(CopyrightR), _DocSt, R) :-
    R = [backend_comment("Copyright page"),
         infocmd("page"),
         infocmd("vskip", raw("0pt plus 1filll")),
         CopyrightR,
         raw_nl].
rw_command(cover_title(TitleR, SubtitleR), _DocSt, R) :- !,
    ( doctree_is_empty(TitleR) -> % no title: no heading, not an empty one
        TitleR2 = []
    ; TitleR2 = infocmd("title", TitleR)
    ),
    R = [TitleR2,
         backend_comment("@font@authorrm=cmbx10 scaled @magstep2"),
         SubtitleR2],
    fmt_cover_subtitle(SubtitleR, SubtitleR2).
rw_command(cover_subtitle_extra(Rs), _DocSt, R) :- !,
    % Use @subtitle info commands to write the extra subtitle lines
    % TODO: right place to put it?
    fmt_cover_subtitle_extra(Rs, R).
rw_command(authors(AuthorRs), _DocSt, R) :- !,
    fmt_authors(AuthorRs, R).
rw_command(backend_comment(String), _DocSt, R) :- !,
    R = infocmd("comment", raw(String)).
rw_command(quotation(X), _DocSt, R) :- !,
    R = infoenv("quotation", X).
rw_command(setpagenumber(N), _DocSt, R) :- !,
    format_to_string("~d", [N], Codes),
    R = infocmd("pageno", raw(Codes)).
rw_command(backend_printindex(IdxName), _DocSt, R) :- !,
    ( typeindex(IdxName, IndexId, _, _, _) ->
        true
    ; throw(error(wrong_idxname(IdxName), rw_command/3))
    ),
    atom_codes(IndexId, IndexIdS),
    R = infocmd("printindex", raw(IndexIdS)).
rw_command(pred_in_toc(PN, Type), _DocSt, R) :-
    % Put the predicate in the table of contents
    % (only in the tex version)
    PN = F/A,
    format_to_string("~w (~w)", [F/A, Type], S),
    % Reaches into texinfo.tex internals: @writetocentry{Type}{Title}{Number}
    % writes a @<Type>entry into the .toc itself (it does its own @edef/@write,
    % so no @noexpand/@realbackslash dance is needed here). Both the entry name
    % and this arity are tied to the texinfo.tex shipped in ../etc: before
    % 2025-01-31 it was @writetocentry{@realbackslash unnumbsubsubsecentry{...}},
    % taking a single argument.
    R = if(tex, [
          raw_fc, raw("@writetocentry{unnsubsubsec}{"),
          string_esc(S), raw("}{}"), raw_nleb]).
rw_command(left_and_right(Left, Right), _DocSt, R) :- !,
    R = [Left, hfill, Right].
rw_command(navigation_env(_, _), _DocSt, R) :- !, R = [].
rw_command(defpred(_IdxLabel, Type, Text, PN, HeadR, Body), DocSt, R) :- !,
    ( docst_opt(shorttoc, DocSt) ->
        % Do not put the predicates in the table of contents
        R1 = []
    ; R1 = pred_in_toc(PN, Type)
    ),
    PN = F/A, format_to_string("~w/~w", [F, A], S),
    Indices = ~idx_get_indices(def, Type),
    R = [R1,
         ~fmt_backend_idx(Indices, string_esc(S), DocSt),
         infoenv("deffn", [raw(Text), raw(" "), string_esc(S), raw(":")], [HeadR, Body])].
rw_command(defassrt(_Status, StatusStr, UsageStr, HeadR, DescR, UsageProps), _DocSt, R) :- !,
    join_status_and_usage(StatusStr, UsageStr, HeaderStr),
    ( HeaderStr = "" -> HeaderR = []
    ; HeaderR = [p(""), bf(string_esc(HeaderStr)), string_esc(" ")]
    ),
    R = [HeaderR,
         HeadR,
         p(""), DescR,
         UsageProps].
rw_command(assrtprops(DPR, CPR, APR, NGPR), _DocSt, R) :- !,
    % A usage with no properties at all (a reexported predicate shown
    % without them, see fmt_reexported/5 in autodoc.pl, or an assertion
    % that simply has none) must not leave an empty list behind.
    ( doctree_is_empty(DPR), doctree_is_empty(CPR),
      doctree_is_empty(APR), doctree_is_empty(NGPR) ->
        R = []
    ; R = itemize_env(minus, [DPR, CPR, APR, NGPR])
    ).
rw_command(if(Cond, X), _DocSt, R) :- !,
    % TODO: with a real .tex backend some conditional environments could disappear
    ( Cond = tex ->
        R = infoenv("iftex", X)
    ; Cond = info ->
        R = infoenv("ifinfo", X)
    ; Cond = notinfo ->
        R = infoenv("ifnotinfo", X)
    ; throw(error(not_in_domain_if(Cond, X), rw_command/3))
    ).
rw_command(end_document, _DocSt, R) :- !,
    R = infocmd("bye").
rw_command(simple_link(_,_,_,_), _, nop) :- !.
rw_command(tip_link(_,_,_,_), _, nop) :- !.
rw_command(menu_link(Link,_), _, R) :- !,
    Link = link_to(_, Label),
    get_nodename(Label, Label2),
    R = [raw("* "), raw(Label2), raw("::"), raw_nl].
rw_command(X, _DocSt, R) :- unrendered_cmd(X, texinfo), !,
    R = [].
rw_command(X, DocSt, _R) :- !,
    docst_currmod(DocSt, Name),
    throw(error(not_in_domain_rw_command(texinfo, Name, X), rw_command/3)).

rw_command_body(footnote(Body), "footnote", Body) :- !.
% @b is ignored in info (use @strong if you want *this output*)
rw_command_body(bf(Body),       "b",   Body) :- !.
% @i is ignored in info (use @emph if you want _this output_)
rw_command_body(em(Body),       "i",     Body) :- !.
rw_command_body(tt(Body),       "code",     Body) :- !.
rw_command_body(key(Body),      "key",      Body) :- !.
% A variable in a program
rw_command_body(var(Body), "code", Body) :- !.
% Accents, etc.
rw_command_body('.'([X]),      "dotaccent",    raw([X])) :- !.
rw_command_body('u'([X]),      "u",            raw([X])) :- !.
rw_command_body('v'([X]),      "v",            raw([X])) :- !.
rw_command_body('H'([X]),      "H",            raw([X])) :- !.
rw_command_body('t'([X, Y]),   "tieaccent",    raw([X, Y])) :- !.
rw_command_body('c'([X]),      ",",            raw([X])) :- !.
rw_command_body('d'([X]),      "udotaccent",   raw([X])) :- !.
rw_command_body('b'([X]),      "ubaraccent",   raw([X])) :- !.
rw_command_body('oe'(""),      "oe",           raw("")) :- !.
rw_command_body('OE'(""),      "OE",           raw("")) :- !.
rw_command_body('ae'(""),      "ae",           raw("")) :- !.
rw_command_body('AE'(""),      "AE",           raw("")) :- !.
rw_command_body('aa'(""),      "aa",           raw("")) :- !.
rw_command_body('AA'(""),      "AA",           raw("")) :- !.
rw_command_body('o'(""),       "o",            raw("")) :- !.
rw_command_body('O'(""),       "O",            raw("")) :- !.
rw_command_body('l'(""),       "l",            raw("")) :- !.
rw_command_body('L'(""),       "L",            raw("")) :- !.
rw_command_body('ss'(""),      "ss",           raw("")) :- !.
rw_command_body('?'(""),       "questiondown", raw("")) :- !.
rw_command_body('!'(""),       "exclamdown",   raw("")) :- !.
rw_command_body('i'(""),       "dotless",      raw("i")) :- !.
rw_command_body('j'(""),       "dotless",      raw("j")) :- !.
rw_command_body(copyright(""), "copyright",    raw("")) :- !.
rw_command_body(bullet(""),    "bullet",       raw("")) :- !.
rw_command_body(result(""),    "result",       raw("")) :- !.

:- pred texinfo_math(+(string, S0), -(string, S)) # "@var{S} is the formula @var{S0} as the
   argument of @tt{@@math}. That argument ends at the brace that closes
   it, and @tt{\\\\@{} and @tt{\\\\@}} count as braces there, so they
   are written as @tt{\\\\lbrace} and @tt{\\\\rbrace} when they do not
   match (as in @tt{\\\\left\\\\@{ ... \\\\right.}).".

texinfo_math(S0, S) :-
    math_escape_at(S0, S1),
    ( balanced_braces(S1, 0) -> S = S1
    ; math_name_braces(S1, S)
    ).

:- pred math_escape_at(+(string, S0), -(string, S)) # "@var{S} is
   @var{S0} with each @tt{@@} escaped for texinfo.".

math_escape_at([], []).
math_escape_at("\\@"||Xs, "@@"||Ys) :- !,
    math_escape_at(Xs, Ys).
math_escape_at("@"||Xs, "@@"||Ys) :- !,
    math_escape_at(Xs, Ys).
math_escape_at([X|Xs], [X|Ys]) :-
    math_escape_at(Xs, Ys).

:- pred balanced_braces(+(string, S), +(int, N)) # "The braces of
   @var{S} match, with @var{N} of them open before it.".

balanced_braces([], 0).
balanced_braces([X|Xs], N) :-
    ( X = 0'{ -> N1 is N + 1
    ; X = 0'} -> N > 0, N1 is N - 1
    ; N1 = N
    ),
    balanced_braces(Xs, N1).

:- pred math_name_braces(+(string, S0), -(string, S)) # "@var{S} is
   @var{S0} with @tt{\\\\lbrace} for @tt{\\\\@{} and @tt{\\\\rbrace}
   for @tt{\\\\@}}.".

math_name_braces([], []).
math_name_braces("\\\\"||Xs, "\\\\"||Ys) :- !,
    math_name_braces(Xs, Ys).
math_name_braces("\\{"||Xs, "\\lbrace "||Ys) :- !,
    math_name_braces(Xs, Ys).
math_name_braces("\\}"||Xs, "\\rbrace "||Ys) :- !,
    math_name_braces(Xs, Ys).
math_name_braces([X|Xs], [X|Ys]) :-
    math_name_braces(Xs, Ys).

% Join a row's already-rewritten cell results with " @tab " between
% them (not before the first or after the last).
% "@columnfractions .47 .47" for [50,50]. The fractions are shrunk by a
% twentieth so that they leave room between the columns: texinfo puts
% no gutter of its own, and columns that add up to the full width run
% into each other.
texinfo_colfracs(Ws, Fracs) :-
    texinfo_colfracs_(Ws, Fs),
    append("@columnfractions"||[], Fs, Fracs).

texinfo_colfracs_([], []).
texinfo_colfracs_([W|Ws], Fs) :-
    F is (W * 95) // 100,
    C1 is 0'0 + F // 10,
    C2 is 0'0 + F mod 10,
    Fs = [0' , 0'., C1, C2|Fs0],
    texinfo_colfracs_(Ws, Fs0).

texinfo_tab_join([], []).
texinfo_tab_join([X], [X]) :- !.
texinfo_tab_join([X|Xs], [X, raw(" @tab ")|Ys]) :- texinfo_tab_join(Xs, Ys).

% Locate and convert, without failing: a missing image is reported once,
% where the name is decided, and not per requested format.
img_locate(ImgDir, IFile0, Exts, DocSt, IFile) :-
    ( locate_and_convert_image_in(ImgDir, IFile0, Exts, DocSt, IFile1) ->
        IFile = IFile1
    ; IFile = none
    ).

first_img_file([], none).
first_img_file([IFile|IFiles], File) :-
    ( IFile = none -> first_img_file(IFiles, File) ; File = IFile ).

image_ref_name([IFile|IFiles], Name) :-
    ( IFile = none -> image_ref_name(IFiles, Name)
    ; strip_img_ext(IFile, Name)
    ).

strip_img_ext(IFile, Name) :-
    ( append(Name0, ".png", IFile) -> Name = Name0
    ; append(Name0, ".jpg", IFile) -> Name = Name0
    ; append(Name0, ".pdf", IFile) -> Name = Name0
    ; append(Name0, ".eps", IFile) -> Name = Name0 % required by texinfo.tex
    ; Name = IFile
    ).

% Alt is the image as it was written in the source. It becomes the
% fourth argument of @image, which makeinfo puts in place of an image it
% cannot find, and Emacs offers as the help echo of one it can.
build_texinfo_image_command(IFile,Opts,Alt,NBody) :-
    ( Opts = [] ->
        NBody = [raw("@image{"), raw(IFile), raw(",,,"), raw(Alt), raw("}")]
    ; Opts = [Width, Height] ->
        texinfo_img_size(Width, WidthR),
        texinfo_img_size(Height, HeightR),
        NBody = [raw("@image{"), raw(IFile), raw(","), WidthR,
                 raw(","), HeightR, raw(","), raw(Alt), raw("}")]
    ).

% Work out the size to write, from the size given in the document (if
% any) and the image itself.
%
% A size written in a document is in points, unless a percentage is
% given, which is of the text width. The percentage is the recommended
% form to use since it is the only one that survives a change of page
% size, and html takes it directly, which is what a browser wants. 
%
% Nothing is ever emitted wider than max_image_width/1. 
%
% Whenever a width is computed here, or reduced, the height is dropped
% rather than scaled: given a width alone, both texinfo.tex and
% makeinfo keep the aspect ratio on their own, which reduces errors. A
% width that already fits is passed through exactly as written.
img_size_opts([], PrintFile, Opts) :- !,
    ( auto_img_width(PrintFile, W) ->
        number_codes(W, WS),
        Opts = [WS, ""]
    ; Opts = [] % vector, or a raster whose size could not be read
    ).
img_size_opts([Width0, Height0], _PrintFile, Opts) :- !,
    ( img_width_pt(Width0, W0, Proportional) ->
        max_img_width_pt(MaxW),
        ( W0 > MaxW -> W = MaxW, Height = ""
        ; W = W0,
          ( Proportional = yes -> Height = "" ; Height = Height0 )
        ),
        number_codes(W, Width),
        Opts = [Width, Height]
    ; Opts = [Width0, Height0] % not a size we can read: leave it alone
    ).
img_size_opts(Opts, _, Opts).

% "50%" is a percentage of the text width, a bare number is points
img_width_pt(Width0, W, yes) :-
    append(Pct, "%", Width0),
    Pct = [_|_],
    catch(number_codes(P, Pct), _, fail),
    !,
    text_width_pt(TW),
    W is integer(P * TW / 100).
img_width_pt(Width0, W, no) :-
    catch(number_codes(W, Width0), _, fail).

% Width of the text, in points, for the paper size in use. These are the
% widths texinfo.tex itself sets -- the second argument of its
% \internalpagesizes -- at 72.27pt to the inch, which is the point
% @image is measured in (a width of 430 came out as 5.95in, not 5.97).
text_width_pt(Pt) :-
    ( setting_value_or_default(papertype, PaperType),
      paper_text_width(PaperType, Pt0) ->
        Pt = Pt0
    ; paper_text_width(letterpaper, Pt) % texinfo's own default
    ).

paper_text_width(letterpaper, 433). % 6in
paper_text_width(smallbook,   361). % 5in
paper_text_width(afourpaper,  455). % 160mm
paper_text_width(afourlatex,  426). % 150mm
paper_text_width(afourwide,   469). % 165mm

% How wide a figure may be, from the two of them
max_img_width_pt(Max) :-
    text_width_pt(TW),
    Pct = ~max_image_width,
    Max is integer(Pct * TW / 100).

% A raster with no size of its own: its pixels at image_target_dpi/1,
% capped. A vector image is left alone, since it size is meaningful.
auto_img_width(PrintFile, W) :-
    \+ PrintFile = none,
    raster_img_file(PrintFile),
    atom_codes(File, PrintFile),
    absfile_for_aux(File, texinfo, AbsFile),
    image_pixel_size(AbsFile, PxW, _PxH),
    Dpi = ~image_target_dpi,
    W0 is integer(PxW * 72 / Dpi),
    max_img_width_pt(MaxW),
    ( W0 > MaxW -> W = MaxW ; W = W0 ).

raster_img_file(F) :- append(_, ".png", F), !.
raster_img_file(F) :- append(_, ".jpg", F).

% An empty width or height is passed on empty (without the unit), which
% is how texinfo is told to derive it from the other one and keep the
% aspect ratio.
texinfo_img_size("", R) :- !, R = raw("").
texinfo_img_size(Value, R) :- R = [raw(Value), raw("pt")].


def_cmd_args(I, N, []) :- I >= N, !.
def_cmd_args(I, N, [X|Xs]) :-
    number_codes(I, IS),
    X = raw("#"||IS),
    I1 is I + 1,
    def_cmd_args(I1, N, Xs).

join_status_and_usage(StatusStr, UsageStr, HeaderStr) :-
    ( StatusStr = "" ->
        HeaderStr = UsageStr
    ; append("["||StatusStr, "]"||HeaderStr0, HeaderStr),
      ( UsageStr = "" ->
          HeaderStr0 = UsageStr
      ; HeaderStr0 = " "||UsageStr
      )
    ).

% TODO: add a table with the list of info commands types, and use that
%       to choose to insert a new line or not. See "@-Command Syntax"
%       section in "Info"'s info.

fmt_section_env(SecProps, TopSectLabel0, TitleR2, RestR, DocSt, ModR) :-
    section_prop(file_top_section, SecProps),
    section_prop(coversec(SubtitleRs,
                          SubtitleExtraRs,
                          AuthorRs,
                          AddressRs,
                          GVersShortR,
                          GVersR,
                          CopyrightR), SecProps),
    !,
    ( section_prop(paper_opts(StartPage, PaperType), SecProps) -> true ; fail ),
    get_nodename(TopSectLabel0, TopSectLabel),
    %
    % Version (if available)
    ( doctree_is_empty(GVersShortR) ->
        GVersShortRs = []
    ; GVersShortRs = [GVersShortR]
    ),
    % Address
    ( AddressRs = [] ->
        AddressRs2 = []
    ; % reuse the info @author command for this
      AddressRs2 = authors([string_esc("")|AddressRs])
    ),
    % Document skeleton
    fmt_header_and_cover(TitleR2, PaperType, DocSt, HeaderR),
    ModR = [
      HeaderR,
      raw_nl,
      if(tex, [
        raw_nl,
        infoenv("titlepage", [
          cover_title(TitleR2, SubtitleRs),
          cover_subtitle_extra(SubtitleExtraRs), % TODO: format in other way?
          cover_subtitle_extra(GVersShortRs), % TODO: format in other way?
          authors(AuthorRs),
          AddressRs2,
          copyright_page(CopyrightR)
        ]),
        raw_nl,
        setpagenumber(StartPage),
        % This unfortunately must be before the Summary.
        % TODO: can I fix this with a direct tex backend?
        %backend_comment("Contents:"),
        %backend_comment("@summarycontents"),
        % This is the table of contents (for tex)
        infocmd("contents")
      ]),
      if(info, [
        % These are the SummaryR and CopyrightR which appear as headers
        % in the info file, but are not seen otherwise.
        % It actually gives problems because it generates index entries
        % that are outside any node --summary commented out.
        GVersR,
        %SummaryR, raw_nl,
        raw_nl,
        CopyrightR,
        raw_nl,
        % The top node
        infocmd("node", raw("Top")),
        infocmd("top", raw(TopSectLabel))
      ]),
      RestR,
      end_document
    ].
fmt_section_env(SecProps, SectLabel, TitleR, BodyR, DocSt, R) :-
    fmt_section(SecProps, SectLabel, TitleR, BodyR, DocSt, R).

% ---------------------------------------------------------------------------

% Translate to info commands to insert index entries
fmt_backend_idx([], _, _, []).
fmt_backend_idx([IdxName|Ids], KeyR, DocSt, Rs) :-
    ( docst_has_index(IdxName, DocSt),
      typeindex(IdxName, IndexId, _, _, _) ->
        atom_codes(IndexId, IndexIdS),
        append(IndexIdS, "index", IdxCmd),
        Rs = [infocmd(IdxCmd, KeyR)|Rs0]
    ; Rs = Rs0
    ),
    fmt_backend_idx(Ids, KeyR, DocSt, Rs0).

% Note each author is written on its own line, and that an author's
% own line breaks have already been turned into separate authors
% upstream (see cover_author_lines/2 in autodoc.pl): @author is a line
% command and would otherwise end at the break.
fmt_authors(AuthorRs, R) :-
    ( AuthorRs = [] ->
        R = infocmd("author") % Nicer front pg than if no auth command
    ; map_infocmd(AuthorRs, "author", R)
    ).

fmt_cover_subtitle(Rs, Rs2) :-
    apply_emph(Rs, Rs1),
    map_infocmd(Rs1, "subtitle", Rs2).

apply_emph([], []).
apply_emph([R|Rs0], [em(R)|Rs]) :- apply_emph(Rs0, Rs).

fmt_cover_subtitle_extra(Rs, Rs2) :-
    map_infocmd(Rs, "subtitle", Rs2).

:- pred repeat_infocmd(+(int, N), +(string, Command), -(doctree, R))
   # "@var{R} is the info command @var{Command}, @var{N} times.".
repeat_infocmd(0, _Command, []) :- !.
repeat_infocmd(N, Command, [infocmd(Command)|Rs]) :-
    N1 is N-1,
    repeat_infocmd(N1, Command, Rs).

% apply info Command to each R
map_infocmd([],     _Command, []).
map_infocmd([R|Rs], Command,  [R2|Rs2]) :-
    R2 = infocmd(Command, R),
    map_infocmd(Rs, Command, Rs2).

fmt_header_and_cover(TitleR, PaperType, DocSt, R) :-
    docst_currmod(DocSt, Name),
    atom_codes(Name, NameS),
    %
    atom_codes(PaperType, PaperTypeS),
    ( docst_opt(onesided, DocSt) ->
        NewPage = "on"
    ; NewPage = "odd"
    ),
    all_indices(DocSt, Indices),
    define_indices(Indices, DocSt, InR),
    % @settitle takes the rest of the line, so the title cannot keep its
    % markup here (@br does work on the cover page, where it becomes @*).
    doctree_to_rawtext(TitleR, DocSt, TitleS),
    R = [
      raw("\\raggedbottom"), raw_nl,
      raw("\\input texinfo @c -*- texinfo -*-"), raw_nl,
      % Box-drawing and other characters that texinfo.tex does not define
      % (see etc/lpdocboxchars.tex), the font sizes (see
      % etc/lpdocfontsizes.tex), centering (see etc/lpdoccenter.tex),
      % and formulas in arguments (see etc/lpdocmath.tex). Only the TeX
      % output needs them, hence the @tex: info and html keep the
      % characters as they are, and info has a single font size, does
      % not center, and shows the source of the formulas.
      raw("@tex"), raw_nl,
      raw("\\input lpdocboxchars"), raw_nl,
      raw("\\input lpdocfontsizes"), raw_nl,
      raw("\\input lpdoccenter"), raw_nl,
      raw("\\input lpdocmath"), raw_nl,
      raw("@end tex"), raw_nl,
      backend_comment("%**start of header"),
      infocmd("setfilename", string_esc(NameS)),
      infocmd("settitle", raw(TitleS)),
      backend_comment("@paragraphindent 0"),
      % Depends on TeXinfo version, current one supports utf8 without
      % requiring this:
      % infocmd("documentencoding", raw("UTF-8")),
      infocmd("setchapternewpage", raw(NewPage)),
      backend_comment("@footnotestyle separate"),
      %
      InR,
      %
      if(tex, [
        backend_comment("@smallbook"),
        infocmd(PaperTypeS),
        infocmd("tolerance", raw("10000")),
        infocmd("hbadness", raw("10000"))
      ]),
      %
%%% **** Newer texinfos do not like it...
%%       infoenv("macro", raw("hfill"), [
%%         infoenv("tex", [
%%           % note: this is plain tex
%%           raw_fc, raw("@hfill"), raw_nleb
%%         ])
%%       ]),
%% Not necessary if defined in texinfo.tex
%%      format(OS, "@macro dotlessi\n", []),
%%      format(OS, "@tex\n", []),
%%      format(OS, "@ptexi\n", []),
%%      format(OS, "@end tex\n", []),
%%      format(OS, "@end macro\n", []),
%%      format(OS, "@macro dotlessj\n", []),
%%      format(OS, "@tex\n", []),
%%      format(OS, "@j\n", []),
%%      format(OS, "@end tex\n", []),
%%      format(OS, "@end macro\n", []),
      backend_comment("%**end of header")
    ].

define_indices([], _DocSt, []).
define_indices([IdxName|Is], DocSt, [IR|IRs]) :-
    typeindex(IdxName, IndexId, IType, _ITitle, _IComment),
    list_concat(["def", IType, "index"], DefCmd),
    % TODO: How many of those commands may appear?
    %       This may rule out the possibility of defining a list of
    %       info commands here. That would be the case, a special case
    %       may be a workaround.
    atom_codes(IndexId, IndexIdS),
    IR = infocmd(DefCmd, raw(IndexIdS)),
    define_indices(Is, DocSt, IRs).

% The anchors written in the file being written (see fmt_section/6)
:- data anchored/2.

fmt_section(SecProps, SectLabel0, TitleR, BodyR, DocSt, R) :-
    docst_currmod(DocSt, Base),
    ( SectLabel0 = local_label(Title) ->
        % do not separate in different nodes, but give it an anchor
        % for the references to it, if no section above in the file
        % has the same title (references find the first one)
        section_anchor(Base, Title, Anchor),
        ( current_fact(anchored(Base, Anchor)) ->
            AnchorR = []
        ; assertz_fact(anchored(Base, Anchor)),
          AnchorR = [raw("@anchor{"), raw(Anchor), raw("}"), raw_nl]
        ),
        ( section_prop(summary_section, SecProps) ->
            SectR = [if(info, []), % do not use any structuring in info
                     if(notinfo, [SR]),
                     AnchorR]
        ; SectR = [SR, AnchorR]
        )
    ; retractall_fact(anchored(Base, _)), % (a file starts with its node)
      get_nodename(SectLabel0, SectLabel2), % TODO: missing escape of SectLabel0?
      % (makeinfo works out the next, previous and up nodes)
      SectR = [infocmd("node", raw(SectLabel2)), SR]
    ),
    fmt_structuring(SecProps, TitleR, SR),
    R = [SectR, BodyR].

:- pred section_anchor(+(atm, Base), +(string, Title), -(string, Anchor))
   # "@var{Anchor} is the name of the anchor of the section @var{Title}
      of the file @var{Base}, which has no node of its own: the title
      with the file, as in @tt{Accessing manuals (Generating)}, since
      titles repeat across files (e.g., @em{Usage and interface}).".
section_anchor(Base, Title, Anchor) :-
    atom_codes(Base, BaseS),
    append(Title, " ("||BaseS, Name0),
    append(Name0, ")", Name),
    fix_nodename(Name, Anchor).

:- pred section_ref_args(+(atm, Base), +(string, Title), -(string, Args))
   # "@var{Args} are the arguments of the @tt{@@ref} to the section
      @var{Title} of the file @var{Base}: its anchor, the title as a
      node name for info, and the title for print.".
section_ref_args(Base, Title, Args) :-
    section_anchor(Base, Title, Anchor),
    fix_nodename(Title, Entry),
    texinfo_escape(Title, Title1),
    comma_escape(Title1, Title2),
    list_concat([Anchor, ",", Entry, ",", Title2], Args).

:- pred comma_escape(+(string, Cs), -(string, Ds))
   # "@var{Ds} is @var{Cs} with each comma as @tt{@@comma@{@}}, which
      an argument of a command such as @tt{@@ref} needs.".
comma_escape([], []).
comma_escape([0',|Cs], Ds) :- !,
    append("@comma{}", Ds1, Ds),
    comma_escape(Cs, Ds1).
comma_escape([C|Cs], [C|Ds]) :-
    comma_escape(Cs, Ds).

:- pred get_nodename(SectLabel, L) :: doclabel * string # "Obtain the node name".
get_nodename(global_label(SectLabel0), SectLabel) :- !,
    fix_nodename(SectLabel0, SectLabel).
get_nodename(local_label(SectLabel0), SectLabel) :- !,
    % TODO: sure?
    fix_nodename(SectLabel0, SectLabel).
get_nodename(localnum_label(SectLabel0), SectLabel) :- !,
    % TODO: sure?
    fix_nodename(SectLabel0, SectLabel).

% TODO: there are many other commands in info
fmt_structuring(SecProps, TitleR, R) :-
    ( section_prop(heading_only, SecProps) ->
        % A plain heading: no number, and no .toc entry. The texinfo
        % numbered @...secentry macros track section-number widths for
        % the table of contents, and they assume no level is skipped,
        % so a numbered heading nested under a skipped level (as the
        % ones inside a changelog entry are) breaks that measuring pass.
        ( section_prop(level(HLevel), SecProps) -> true
        ; throw(error(no_level_prop(SecProps), fmt_structuring/3))
        ),
        ( HLevel = 1 -> Cmd = "chapheading"
        ; HLevel = 2 -> Cmd = "heading"
        ; HLevel = 3 -> Cmd = "subheading"
        ; HLevel = 4 -> Cmd = "subsubheading"
        ; throw(error(bad_level(HLevel), fmt_structuring/3))
        )
    ; section_prop(unnumbered, SecProps) -> Cmd = "unnumbered"
    ; section_prop(level(Level), SecProps) ->
        ( Level = 1 -> Cmd = "chapter"
        ; Level = 2 -> Cmd = "section"
        ; Level = 3 -> Cmd = "subsection"
        ; Level = 4 -> Cmd = "subsubsection"
        ; throw(error(bad_level(Level), fmt_structuring/3))
        )
    ; throw(error(no_level_prop(SecProps), fmt_structuring/3))
    ),
    % A title is also written to the table of contents and the page
    % headings, where @inlineraw breaks TeX: no font sizes in it.
    R = infocmd(Cmd, ~doctree_no_font_sizes(TitleR)).

:- doc(fix_nodename/2, "Normalize node names for info (eliminating
   illegal characters and collapsing multiple and trailing blanks").

% NOTE: Since this is so specific to info, no warning any more (simply
% fix by eliminating the char(s), and that is all).

fix_nodename([], []).
fix_nodename([C0|Cs0], Cs) :-
    fix_nodename_char(C0, C1),
    ( C1 = 0'  -> % skip blanks at the beginning
        fix_nodename(Cs0, Cs)
    ; fix_nodename_2(C1, Cs0, Cs)
    ).

fix_nodename_2(0' , [],  []) :- !. % remove trailing ' '
fix_nodename_2(C,   [],  [C]) :- !.
fix_nodename_2(C,   Cs0, Cs) :-
    % Get next C1 char, fixed in C2
    Cs0 = [C1|Cs1],
    fix_nodename_char(C1, C2),
    % Add C only if not repeated in C2
    ( illegal_nodename_repeated_char(C), C == C2 ->
        Cs = Cs2
    ; Cs = [C|Cs2]
    ),
    fix_nodename_2(C2, Cs1, Cs2).

% Fix one char
fix_nodename_char(C, NC) :-
    ( illegal_nodename_char(C, NC0) -> NC = NC0
    ; NC = C
    ).

:- pred illegal_nodename_char/2.
% illegal_nodename_char(0'. ,0'  ). % Can actually be used?
illegal_nodename_char(0',, 0' ).
illegal_nodename_char(0':, 0'-).
illegal_nodename_char(0''', 0' ).
illegal_nodename_char(0'@, 0' ). % No commands recommended

:- regtype illegal_nodename_repeated_char/1.
illegal_nodename_repeated_char(0'-).
illegal_nodename_repeated_char(0' ).

%:- doc(fix_nodename/2, "Issue an error message
%   if the section name contains characters that info will not like
%   and try to fix it within what is allowed by texinfo.").
%
%%      autodoc_message(warning, 
%% """~s"": info format does not support char ""~c"" in section names; replaced with ""~c""",
%%          [Section, H, NH]),
%
%%      autodoc_message(warning, 
%% """~s"": info format does not support chars ""~c~c"" in section names; character ""~c"" deleted",
%%          [Section, H, H, H]),

%% ---------------------------------------------------------------------------
:- pred texinfo_escape/2 : string * term => string * string

# "Escape @@, @{, and @} in strings. Also, converts tabs to 8 spaces:
   not ideal, but sufficient in many cases. There is an additional
   complication with &, which has to be treated differently in index
   entries (!).".
%% ---------------------------------------------------------------------------

texinfo_escape([],      []).
texinfo_escape([0'@|S], [0'@, 0'@|ES]) :- !,
    texinfo_escape(S, ES).
texinfo_escape([0'{|S], [0'@, 0'{|ES]) :- !,
    texinfo_escape(S, ES).
texinfo_escape([0'}|S], [0'@, 0'}|ES]) :- !,
    texinfo_escape(S, ES).
%% Escape not needed any more? -MH
%% texinfo_escape([0'&|S], [0'@, 0'&|ES]) :-
%%      !,
%%      texinfo_escape(S, ES).
texinfo_escape([0'\t|S], [0' , 0' , 0' , 0' , 0' , 0' , 0' , 0' |ES]) :- !,
    texinfo_escape(S, ES).
texinfo_escape([C|S], [C|ES]) :-
    !,
    texinfo_escape(S, ES).

% like texinfo_escape but do not expand tabs
% TODO: I am not sure about this --JF
texinfo_escape_verb([],      []).
texinfo_escape_verb([0'@|S], [0'@, 0'@|ES]) :- !,
    texinfo_escape_verb(S, ES).
texinfo_escape_verb([0'{|S], [0'@, 0'{|ES]) :- !,
    texinfo_escape_verb(S, ES).
texinfo_escape_verb([0'}|S], [0'@, 0'}|ES]) :- !,
    texinfo_escape_verb(S, ES).
texinfo_escape_verb([C|S], [C|ES]) :-
    !,
    texinfo_escape_verb(S, ES).

% %% Terrible kludge because of texinfo's very weird treatment of '&': has 
% %% to be escaped in, e.g., deffn, but not in index entries!
% unescape_ampersands_str([],           []).
% unescape_ampersands_str([0'@, 0'&|R], [0'&|NR]) :- !,
%       unescape_ampersands_str(R, NR).
% unescape_ampersands_str([X|R], [X|NR]) :-
%       unescape_ampersands_str(R, NR).

% ===========================================================================

:- use_module(library(system), [find_executable/2]).

:- multifile autodoc_is_operational_hook/2.
autodoc_is_operational_hook(texinfo, Alt) :-
    find_all_execs(~alt_requires_cmd(Alt)).

find_all_execs([]).
find_all_execs([X|Xs]) :- find_executable(X,_), find_all_execs(Xs).

texindex_or_awk := ~texindex.
texindex_or_awk := ~awk.

alt_requires_cmd('') := [].
alt_requires_cmd(dvi) := [~tex, ~texindex_or_awk].
alt_requires_cmd(ps) := [~tex, ~texindex_or_awk, ~dvips].
alt_requires_cmd(pdf) := [~pdftex, ~texindex_or_awk].
alt_requires_cmd(info) := [~makeinfo].
alt_requires_cmd(ascii) := [~makeinfo].

:- multifile autodoc_finish_hook/1.
autodoc_finish_hook(texinfo) :- finish_texinfo.

% Obtain the .texi file for mainmod and its base name (useful to compose
% the name of some outputs or auxiliary files, e.g., logs).
texi_file_and_base(In, File, Base) :-
    Mod = ~get_mainmod,
    % @var{In} is the .texic file, @var{Out} the .texi file
    absfile_for_subtarget(Mod, texinfo, cr, In),
    format_get_file(texi, Mod, File),
    atom_concat(Base, '.texi', File).

:- use_module(library(system), [working_directory/2, cd/1]).

% Copy .infoindex and .texi file (from .texic)
% TODO: the .texi file is now useless, except for timestamps 
finish_texinfo :-
    texi_file_and_base(In, Out, _FileBase),
    copy_file(In, Out, [overwrite]),
    %
    % TODO: Move next to autodoc:fmt_infodir_entry2. Put call there?
    % TODO: Is .infoindex extension really necessary? Can it be something else?
    Mod = ~get_mainmod,
    infodir_base(Mod, ModInfodir),
    absfile_for_subtarget(ModInfodir, texinfo, cr, InInfodir),
    %
    format_get_file(infoindex, Mod, OutInfodir),
    %
    warn_on_nosuccess(copy_file(InInfodir, OutInfodir, [overwrite])).

% ---------------------------------------------------------------------------

:- export(infodir_base/2). % TODO: Temporally exported for lpdoc.pl
infodir_base(Mod, ModInfodir) :-
    atom_concat(Mod, 'dir', ModInfodir).

% ---------------------------------------------------------------------------

:- multifile autodoc_gen_alternative_hook/2.
autodoc_gen_alternative_hook(texinfo, Alt) :-
    texi_file_and_base(TexiFile, _, FileBase),
    texinfo_gen_alternative(Alt, TexiFile, FileBase).
    

% TODO: Fix run_* so that logs are written in separate directories
% TODO: Computations are repeated! (not a problem if only PDF is generated)
texinfo_gen_alternative(dvi, TexiFile, FileBase) :- !,
    DVIFile = ~atom_concat(FileBase, '.dvi'),
    do_texi_to_dvi(TexiFile, DVIFile, FileBase),
    clean_tex_intermediate(TexiFile).
%
texinfo_gen_alternative(ps, TexiFile, FileBase) :- !,
    DVIFile = ~atom_concat(FileBase, '.dvi'),
    PSFile = ~atom_concat(FileBase, '.ps'),
    do_texi_to_dvi(TexiFile, DVIFile, FileBase),
    do_dvi_to_ps(TexiFile, DVIFile, PSFile),
    clean_tex_intermediate(TexiFile).
%
texinfo_gen_alternative(pdf, TexiFile, FileBase) :- !,
    PDFFile = ~atom_concat(FileBase, '.pdf'),
    do_texi_to_pdf(TexiFile, PDFFile, FileBase),
    clean_tex_intermediate(TexiFile).
%
texinfo_gen_alternative(info, TexiFile, FileBase) :- !,
    InfoFile = ~atom_concat(FileBase, '.info'),
    InfoindexFile = ~atom_concat(FileBase, '.infoindex'),
    do_texi_to_info(TexiFile, InfoFile, InfoindexFile, FileBase),
    copy_info_images.

%
texinfo_gen_alternative(ascii, TexiFile, FileBase) :- !,
    AsciiFile = ~atom_concat(FileBase, '.ascii'),
    do_texi_to_ascii(TexiFile, AsciiFile, FileBase).

% An info file refers to its images by a path relative to itself (Emacs
% resolves it against the directory it found the info file in), so the
% directory the converted images went to, which is inside the cache
% because that is where tex and makeinfo run, has to be left next to the
% generated .info as well. From there the builder installs it beside the
% info file, see install_doc/3.
copy_info_images :-
    info_img_dir(ImgDir),
    get_cache_dir(texinfo, CacheDir),
    path_concat(CacheDir, ImgDir, From),
    ( file_exists(From) ->
        get_output_dir(texinfo, OutDir),
        path_concat(OutDir, ImgDir, To),
        mkpath(To),
        copy_dir_images(From, To)
    ; true % (this manual has no images)
    ).

% Only what the info output can show: the .eps sitting in the same
% directory is for tex alone, and is megabytes per figure.
info_imgext('.png').
info_imgext('.jpg').

copy_dir_images(From, To) :-
    directory_files(From, Fs),
    copy_dir_images_(Fs, From, To).

copy_dir_images_([], _, _).
copy_dir_images_([F|Fs], From, To) :-
    ( path_splitext(F, _, Ext),
      info_imgext(Ext),
      path_concat(From, F, FromF),
      file_property(FromF, type(regular)) ->
        path_concat(To, F, ToF),
        warn_on_nosuccess(copy_file(FromF, ToF, [overwrite, timestamp]))
    ; true
    ),
    copy_dir_images_(Fs, From, To).

:- use_module(library(pathnames), [path_split/3, path_concat/3, path_splitext/3, path_basename/2]).
:- use_module(library(glob), [glob/3]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(system), [mkpath/1]).
:- use_module(library(system), [file_exists/1, rename_file/2]).
:- use_module(library(system), [directory_files/2, file_property/2]).

%% This depends on how smart your ~tex and ~texindex are...
% TODO: We allow errors in ~tex (can it be fixed?)
do_texi_to_dvi(TexiFile, DVIFile, FileBase) :-
    autodoc_message(verbose, "Generating .dvi using ~w", [~tex]),
    run_tex_passes(~tex, TexiFile, FileBase),
    collect_tex_output(TexiFile, '.dvi', DVIFile).

% Straight to pdf, without dvi and postscript in between. texinfo.tex
% notices it is running under pdftex (\ifpdf) and takes its other
% branch throughout, which is where images are read as .png or .pdf
% rather than .eps, and where the pdf outlines come from.
do_texi_to_pdf(TexiFile, PDFFile, FileBase) :-
    autodoc_message(verbose, "Generating .pdf using ~w", [~pdftex]),
    run_tex_passes(~pdftex, TexiFile, FileBase),
    collect_tex_output(TexiFile, '.pdf', PDFFile).

% Two passes with texindex in between: the first writes the raw index
% files, texindex sorts them, and the second typesets the result.
run_tex_passes(Cmd, TexiFile, FileBase) :-
    texipaths(TexiFile, TexiDir, TexiName, FileBase, _AbsFileBase),
    copy_texinfo_style_if_needed(TexiDir),
    TexArgs = ['-file-line-error-style',
               ~atom_concat(['\\nonstopmode\\input ', TexiName])],
    cmd_logbase(texinfo, 'run_tex1', LogBase1),
    autodoc_process_call(path(Cmd), TexArgs,
                         [logbase(LogBase1), cwd(TexiDir), status(_)]),
    path_splitext(TexiFile, TexiNoext, _),
    texindex_indices(TexiNoext, Indices),
    ( Indices = [] ->
        true
    ; % No indices, do not call texindex
      cmd_logbase(texinfo, 'run_texindex', LogBaseIdx),
      run_texindex(Indices, LogBaseIdx, TexiDir)
    ),
    cmd_logbase(texinfo, 'run_tex2', LogBase2),
    autodoc_process_call(path(Cmd), TexArgs,
                         [logbase(LogBase2), cwd(TexiDir), status(_)]).

collect_tex_output(TexiFile, Ext, File) :-
    path_splitext(TexiFile, TexiNoext, _),
    atom_concat(TexiNoext, Ext, File0),
    file_exists(File0),
    del_file_nofail(File),
    copy_file(File0, File, [overwrite]).
    % rename_file(File0, File).

run_texindex(Indices, LogBaseIdx, TexiDir) :-
    ( find_executable(~awk,_) ->
        autodoc_message(progress, "Using awk texindex version"),
        setting_value(lpdoc_etc, EtcDir),
        TexIndexAwk = ~path_concat(EtcDir, 'texindex.awk'),
        autodoc_process_call(path(~awk), ['-f', TexIndexAwk|Indices],
                             [logbase(LogBaseIdx), cwd(TexiDir)])
    ; autodoc_process_call(path(~texindex), Indices,
                           [logbase(LogBaseIdx), cwd(TexiDir)])
    ).

% Get all indices for texindex associated to FileBase pathname (no extension)
% TODO: replace .?? by the real suffixes: .li, .pd, .pr, .te, .de, .co, .gl, .au, etc.
% TODO: escape FileName
texindex_indices(FileBase, Indices) :-
    path_split(FileBase, FileDir0, FileName),
    ( FileDir0 = '' -> FileDir = '.'
    ; FileDir = FileDir0
    ),
    Indices = ~glob(FileDir, ~atom_concat(FileName, '.??')).

copy_texinfo_style_if_needed(TexiDir) :-
    % lpdoc's own TeX definitions go in whether or not the bundled
    % texinfo.tex is used: an external one does not have them either.
    copy_lpdoc_tex_styles(TexiDir),
    ( setting_value(libtexinfo, no) ->
        % TODO: the default texinfo.tex is NOT able to process our
        % .texi output!
        autodoc_message(note, "Using external texinfo.tex style")
    ; setting_value(lpdoc_etc, EtcDir),
      In = ~path_concat(EtcDir, 'texinfo.tex'),
      Out = ~path_concat(TexiDir, 'texinfo.tex'),
      warn_on_nosuccess(copy_file(In, Out, [overwrite])),
      autodoc_message(note, "Using internal texinfo.tex style", [])
    ).

copy_lpdoc_tex_styles(TexiDir) :-
    ( setting_value(lpdoc_etc, EtcDir) ->
        ( lpdoc_tex_style(File),
            In = ~path_concat(EtcDir, File),
            Out = ~path_concat(TexiDir, File),
            warn_on_nosuccess(copy_file(In, Out, [overwrite])),
            fail
        ; true
        )
    ; true
    ).

% The files input by the header of the .texi (see fmt_header_and_cover/4)
lpdoc_tex_style('lpdocboxchars.tex').
lpdoc_tex_style('lpdocfontsizes.tex').
lpdoc_tex_style('lpdoccenter.tex').
lpdoc_tex_style('lpdocmath.tex').

%% Make sure it generates postscript fonts, not bitmaps (selecting
%% -Ppdf often does the trick). -z preserves hypertext links.
do_dvi_to_ps(TexiFile, _DVIFile, PSFile) :-
    autodoc_message(verbose, "Generating .ps using ~w", [~dvips]),
    cmd_logbase(texinfo, 'run_dvips', LogBase),
    path_split(TexiFile, TexiDir, TexiName),
    atom_concat(TexiNoext,'.texic',TexiName),
    atom_concat(TexiNoext,'.dvi',CDVIFile),
    autodoc_process_call(path(~dvips), ['-z', '-Ppdf', CDVIFile, '-o', PSFile],
                         [cwd(TexiDir), logbase(LogBase), status(_)]),
    % This, really to fix a bug in some versions of dvips:
    warn_on_nosuccess(del_files_nofail(['head.tmp', 'body.tmp'])),
    path_concat(TexiDir,PSFile,CPSFile),
    rename_file(CPSFile, PSFile).



% (Using ps2pdf)
% Good for ps figures, but must make sure that no bitmap fonts are
% generated (at least -Ppdf in dvips MUST be set)
% TODO: Use pdftex instead?
do_ps_to_pdf(PSFile, PDFFile) :-
    autodoc_message(verbose, "Generating .pdf using ~w", [~ps2pdf]),
    setting_value_or_default(papertype, PaperType),
    ghostscript_papertype(PaperType, GSPaperType),
    Env = ['GS_OPTIONS' = ~atom_concat('-sPAPERSIZE=', GSPaperType)],
    cmd_logbase(texinfo, 'run_ps2pdf', LogBase),
    autodoc_process_call(path(~ps2pdf), [PSFile, PDFFile],
                         [env(Env), logbase(LogBase)]).


ghostscript_papertype(letterpaper, letter).
ghostscript_papertype(smallbook,   isob5). % This is an approximation
ghostscript_papertype(afourpaper,  a4).
ghostscript_papertype(afourlatex,  a4).
ghostscript_papertype(afourwide,   a4).
ghostscript_papertype(afourthesis, a4).

texipaths(TexiFile, TexiDir, TexiName, FileBase0, FileBase) :-
    path_split(TexiFile, TexiDir, TexiName),
    working_directory(D,D),
    path_concat(D, FileBase0, FileBase).

% TODO: We allow errors in ~makeinfo (can it be fixed?)
% TODO: move to autodoc_texinfo
%% Not in all distributions: --force (only in newer versions of texinfo), 
%% but needed: otherwise incomplete info file generated if there are any errors
%% As an alternative, set error limit very high... --error-limit 100000
do_texi_to_info(TexiFile, InfoFile, InfoindexFile, FileBase) :-
    autodoc_message(verbose, "Generating info file and index for ~w using ~w",[FileBase, ~makeinfo]),
    texipaths(TexiFile, TexiDir, TexiName, FileBase, AbsFileBase),
    atom_concat(AbsFileBase, '.info.tmp', TmpFile2),
    %
    cmd_logbase(texinfo, 'run_makeinfo', LogBase),
    autodoc_process_call(path(~makeinfo),
           ['--error-limit', '100000', '--force',
            '--no-split', '--verbose',
            '--no-number-sections', '--paragraph-indent=none',
            %'--fill-column=70', 
            '--output', TmpFile2, TexiName],
           [logbase(LogBase),
            cwd(TexiDir),
            status(_)]),
    file_to_string(InfoindexFile, InfoIndex),
    % TODO: info-dir-section name ("Ciao System Manuals", "Ciao", etc. should be configurable)
    % TODO: needs to be synchronized with builder/src/infodir (for installation)
    string_to_file(
            ~append("INFO-DIR-SECTION Ciao\n"|| % System Manuals
                    "START-INFO-DIR-ENTRY\n" || InfoIndex,
                    "END-INFO-DIR-ENTRY\n"), InfoFile),
    copy_file(TmpFile2, InfoFile, [append]),
    delete_file(TmpFile2).

do_texi_to_ascii(TexiFile, AsciiFile, FileBase) :-
    autodoc_message(verbose, "Generating .txt using ~w", [~makeinfo]),
    texipaths(TexiFile, TexiDir, TexiName, FileBase, AbsFileBase),
    atom_concat(AbsFileBase, '.ascii.tmp', TmpFile2),
    cmd_logbase(texinfo, 'run_makeinfo_ascii', LogBase),
    autodoc_process_call(path(~makeinfo),
           ['--no-validate', '--error-limit', '100000', '--force',
            '--no-number-sections', '--paragraph-indent=none',
            '--no-split', '--verbose',
            % '--fill-column=70',
            '--no-headers', % (plain text)
            '--output', TmpFile2, TexiName],
           [logbase(LogBase),
            cwd(TexiDir)]),
    %
    ( setting_value(autogen_warning, yes) ->
        autogen_warning(Autogen)
    ; Autogen = ""
    ),
    string_to_file(Autogen, AsciiFile),
    copy_file(TmpFile2, AsciiFile, [append]),
    delete_file(TmpFile2).

%               ...........................................................................
autogen_warning("[This file was autogenerated by LPdoc, please do not edit.]\n\n").

:- use_module(library(stream_utils), [file_to_string/2, string_to_file/2]).
:- use_module(library(system), [copy_file/3, delete_file/1]).
:- use_module(library(system_extra), [warn_on_nosuccess/1]).
:- use_module(library(system_extra), [del_files_nofail/1]).

% ---------------------------------------------------------------------------

% Clean the temporary files created by TeX
clean_tex_intermediate(TexiFile) :-
    texi_file_and_base(TexiFile, _, FileBase),
    all_setting_values(docformat, Formats),
    ( \+ member(dvi,Formats) -> 
        del_file_nofail(~atom_concat(FileBase, '.dvi'))
    ;  true), 
    ( \+ member(ps,Formats) -> 
        del_file_nofail(~atom_concat(FileBase, '.ps'))
    ;  true), 
    ( \+ member(info,Formats) -> 
        del_file_nofail(~atom_concat(FileBase, '.info'))
    ;  true), 
%% infoindex needed
%%     ( \+ member(texi,Formats) -> 
%%         del_file_nofail(~atom_concat(FileBase, '.infoindex'))
%%     ;  true), 
%% texi needed for dependencies?
%%     ( \+ member(texi,Formats) -> 
%%         del_file_nofail(~atom_concat(FileBase, '.texi'))
%%     ;  true), 
    % (Rest of intermediate files stored in <main>.cachedoc/texinfo/ dir)
    true.

% % Clean the temporary files created by TeX
% clean_tex_intermediate(TexiFile) :-
%       ( % Trick to obtain the base for .texi file
%         main_absfile_in_format('texi', File),
%         atom_concat(OutputBase, '.texi', File) ->
%             delete_single__texitmp(OutputBase)
%       ; true
%       ).
% % (note needed now that texinfo.tex is placed inside texitmp)
% %     ( setting_value(libtexinfo, no) -> true
% %     ; del_file_nofail('texinfo.tex')
% %     ).
% 
% single_texitmp_pattern(Pattern, Name) :-
%       texitmp_ext(Ext),
%       atom_concat([Name, '.', Ext], Pattern).
% 
% delete_single__texitmp(OutputBase) :-
%       path_split(OutputBase, Dir0, Name),
%       ( Dir0 = '' -> Dir = '.' ; Dir = Dir0 ),
%       ( Dir = '.' -> true ; throw(base_not_dot_dir_bug) ),
%       pred_to_glob_pattern(single_texitmp_pattern(Name), Pattern),
%       -delete_glob('.', Pattern).
% 
% % File extensions for temporary files generated during .texi processing
% texitmp_ext('aux').
% texitmp_ext('cp').
% texitmp_ext('cps').
% texitmp_ext('fn').
% texitmp_ext('fns').
% texitmp_ext('ky').
% texitmp_ext('kys').
% texitmp_ext('log').
% texitmp_ext('tp').
% texitmp_ext('tps').
% texitmp_ext('op').
% texitmp_ext('ops').
% texitmp_ext('fi').
% texitmp_ext('fis').
% texitmp_ext('pd').
% texitmp_ext('pds').
% texitmp_ext('pr').
% texitmp_ext('prs').
% texitmp_ext('ug').
% texitmp_ext('ugs').
% texitmp_ext('co').
% texitmp_ext('cos').
% texitmp_ext('fu').
% texitmp_ext('fus').
% texitmp_ext('li').
% texitmp_ext('lis').
% texitmp_ext('pg').
% texitmp_ext('pgs').
% texitmp_ext('ap').
% texitmp_ext('aps').
% texitmp_ext('mo').
% texitmp_ext('mos').
% texitmp_ext('au').
% texitmp_ext('aus').
% texitmp_ext('gl').
% texitmp_ext('gls').
% texitmp_ext('te').
% texitmp_ext('tes').
% texitmp_ext('vr').
% texitmp_ext('vrs').
% texitmp_ext('de').
% texitmp_ext('des').
% texitmp_ext('toc').
% texitmp_ext('bbl').
% texitmp_ext('blg').

% N interword spaces texinfo will not collapse (see rw_command(hsp(_),...))
tex_spaces(N, R) :- N =< 0, !, R = [].
tex_spaces(N, [raw("@ ")|Rs]) :- N1 is N-1, tex_spaces(N1, Rs).
