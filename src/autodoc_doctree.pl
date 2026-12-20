:- module(autodoc_doctree, [], [dcg, assertions, regtypes, basicmodes, fsyntax]). 

:- doc(author,"Manuel Hermenegildo (original version)").
:- doc(author,"Jose F. Morales").

:- doc(title,"Documentation abstract syntax tree").

:- doc(module, "This module defines the intermediate tree
   representation @regtype{doctree/1} for documentation and its
   related operations.").

% TODO: improve the documentation

:- use_module(engine(stream_basic)).
:- use_module(library(iso_misc), [compound/1]).
:- use_module(library(write), [write/2, writeq/2, write_term/3]).
:- use_module(library(operators)).
:- use_module(library(format)).
:- use_module(library(pathnames), [path_basename/2]).
:- use_module(library(lists), [member/2, append/3, reverse/2]).

% Local libraries
:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_parse), [spaces_or_tabs/2]).
:- use_module(lpdoc(autodoc_refsdb)).
:- use_module(lpdoc(autodoc_index)).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(comments), [version_descriptor/1, docstring/1,
    stringcommand/1]).
:- use_module(lpdoc(autodoc_messages)).
:- use_module(lpdoc(autodoc_runnable), [runnable_codeblock/2, runnable_url_opts/2,
    runnable_block/5]).
:- use_module(library(openpg), [pg_code_url/4]).

% The backends
:- use_module(lpdoc(autodoc_texinfo), []).
:- use_module(lpdoc(autodoc_man),     []).
:- use_module(lpdoc(autodoc_html),    []).
:- use_module(lpdoc(autodoc_nil),     []).

% ---------------------------------------------------------------------------
% TODO: collect all interfaces

% (interface for doc_module)
:- multifile doc_cmd_type/1.
:- multifile doc_cmd_rw/2.

% ===========================================================================

:- doc(section, "Definition of LPdoc Commands").

% We provide types for each lpdoc command argument, as follows:
%
%    +------+--------------------+-------------------------------------+
%    | Name | Parsed (ciao) type | Notes                               |
%    +------+--------------------+-------------------------------------+ 
%    | d    | doctree            | Parsable, recursively rewritable    |
%    | s    | string             | Parsable                            |
%    | p    | term/term          | Parsable                            |
%    | t    | term               | Not parsable, for internal commands |
%    | td   | term               | A doctree for internal commands     |
%    +------+--------------------+-------------------------------------+
%
% This type information is used to parse a docstring into a doctree
% and to do recursive rewriting of commands.

% A command of the text that back end `Backend` does not render (e.g.,
% the tie accent @t in html) is left out, with a warning, so that the
% run goes on. Anything else that a back end does not render is not
% from the text, and is an internal error.
:- export(unrendered_cmd/2).
unrendered_cmd(X, Backend) :-
    functor(X, Name, A),
    functor(T, Name, A),
    cmd_type(T),
    !,
    autodoc_message(warning, "Command @~w is not supported in the ~w output (left out)", [Name, Backend]).

% Valid lpdoc user commands 
:- export(cmd_type/1).
cmd_type(comment(s)) :- !.
cmd_type(include(s)) :- !.
cmd_type(includeverbatim(s)) :- !. % TODO: deprecate (at least direct use)
cmd_type(includecode(s)) :- !.
cmd_type(includecode(s,s)) :- !.
cmd_type(includecode(s,s,s)) :- !.
cmd_type(includefact(p)) :- !.
cmd_type(includedef(p)) :- !.
cmd_type(codeblock(s,s,s)) :- !. % also, what markdown code blocks translate to
cmd_type(cite(s)) :- !.
% the following are translated during parsing to idx_env
cmd_type(index(d)) :- !.
cmd_type(cindex(d)) :- !.
cmd_type(concept(d)) :- !.
cmd_type(file(d)) :- !.
cmd_type(Command) :-
    Command =.. [Type, X], codetype(Type), !,
    X = d.
% translated during parsing to section_env
cmd_type(section(d)) :- !.
cmd_type(subsection(d)) :- !.
cmd_type(subsubsection(d)) :- !.
%
cmd_type(sp(s)) :- !.
% Horizontal counterpart of sp: N spaces. A count, like sp, so it
% means the same thing in every back end.
cmd_type(hsp(s)) :- !.
% Space given as a length ("2em", "10pt") rather than a count. Only a
% format with lengths can honour it: fully in html, only vertically in
% texinf, and in info and man ignored (as @hfill).
cmd_type(vspace(s)) :- !.
cmd_type(hspace(s)) :- !.
cmd_type(p(s)) :- !.
cmd_type(noindent(s)) :- !.
cmd_type(math(s)) :- !. % TODO: Allow $...$, \(...\) notation too?
% cmd_type(displaymath(t)) :- !. (done in a 'env') % TODO: Allow $$...$$, \[...\] notation too?
cmd_type(defmathcmd(s,s)) :- !.
cmd_type(defmathcmd(s,s,s)) :- !.
cmd_type(begin(s)) :- !.
cmd_type(end(s)) :- !.
% TODO: use item_env/2 or desc_env/2 (like item_env/2, but for descriptions)
cmd_type(item(d)) :- !.
cmd_type(itemlabel(d)) :- !.
cmd_type('}') :- !.
cmd_type('{') :- !.
cmd_type('@') :- !.
cmd_type('\\') :- !.
cmd_type(today(s)) :- !.
cmd_type(version(s)) :- !.
cmd_type(hfill(s)) :- !.
cmd_type(hrule(s)) :- !.
% A reveal step boundary in slide mode (no argument just @pause). It
% has to come out as a block-level node, a sibling of the slide's other
% blocks, because the reveal code in lpdoc.js splits a slide by walking
% its children. Only html does anything with it; the other back-ends
% drop it, so a deck still builds (and, e.g., -t pdf gives the flattened,
% everything-visible version of the same source).
cmd_type(pause(s)) :- !.
% Overlays, as those of beamer: their text shows only at some reveal
% steps of the slide (see overlay_steps/2), in html in slide mode (see
% lpdoc.js). Elsewhere, they show what the last step shows (see
% static_overlays/3).
cmd_type(only(s,d)) :- !.
cmd_type(uncover(s,d)) :- !.
cmd_type(alt(s,d,d)) :- !.
% Marks the document as a slide deck: the html back-end then starts it
% in slide mode instead of leaving the reader to press the slide button
% (written @slides, conventionally right after the title, or with the
% shape of the slides, @slides{4:3}; see slide_ratio/3). Like @pause it
% means nothing outside html, and is dropped there.
cmd_type(slides(s)) :- !.
% Options for all the runnable cells of the document, written as after
% `runnable` (e.g., @cellopts{copy=no}); a cell's own options win. For
% the page's playground, so dropped outside html.
cmd_type(cellopts(s)) :- !.
% Ends the parse at the current point: whatever follows in the file is
% not read, as after LaTeX's \\end{document}.  Useful while a document
% is being developed, to keep material in the file without rendering it
cmd_type(stop(s)) :- !.
cmd_type(iso(s)) :- !.
cmd_type('`'(s)) :- !.
cmd_type(''''(s)) :- !.
cmd_type(^'^'(s)) :- !. % NOTE: Escaped ^ due to fsyntax!
cmd_type('..'(s)) :- !.
cmd_type('"'(s)) :- !.
cmd_type(^'~'(s)) :- !. % NOTE: Escaped ~ due to fsyntax!
cmd_type('='(s)) :- !.
cmd_type(href(s)) :- !.
cmd_type(href(s, d)) :- !.
cmd_type(email(d)) :- !.
cmd_type(email(d, d)) :- !.
cmd_type(author(d)) :- !.
cmd_type(image(s)) :- !.
cmd_type(image(s, s, s)) :- !.
cmd_type(image(s, s, s, s)) :- !.
%
cmd_type(footnote(d)) :- !.
cmd_type(bf(d)) :- !.
cmd_type(em(d)) :- !.
cmd_type(tt(d)) :- !.
% A font size (see font_size/1), as in @Large{Text}. It can also be
% an environment, @begin{Large} ... @end{Large}.
cmd_type(Command) :-
    functor(Command, Size, 1), font_size(Size), !,
    arg(1, Command, d).
% Puts text in a named class, so that a document can give it a
% keyword (object in @span{object}{aristotle}) and style it from 
% CSS. Only for html; other back-ends just keep the text.
% TODO: we should perhaps have macros instead
cmd_type(span(s,d)) :- !.
cmd_type(key(d)) :- !.
cmd_type(var(d)) :- !.
% Tables (@begin{table} ... @end{table}): cells separated by @&, rows
% ended by @br, a header row started by @hrow, bare cell text taken as
% @cell (or @hcell in a header row), @cellr and @hcellr right-justified.
% table_group_rows/2, called from rewrite_command_/3, turns the flat
% body into hrow(Cells)/row(Cells) and consumes @br and @& before
% bottom-up rewriting sees the cells.
cmd_type(hrow(d)) :- !.
cmd_type(cell(d)) :- !.
cmd_type(cellc(d)) :- !.
cmd_type(cellr(d)) :- !.
cmd_type(hcell(d)) :- !.
cmd_type(hcellc(d)) :- !.
cmd_type(hcellr(d)) :- !.
% Side-by-side columns (@begin{columns} ... @column ... @end{columns}).
% @column takes an optional share of the width as a percentage
% (@column{30}); the columns without one divide up what the rest leave,
% so plain @column throughout gives equal columns. columns_group/3,
% called from rewrite_command_/3, resolves the widths into
% col(Width, Contents) before bottom-up rewriting sees the contents.
% Not the twocolumns/1 icmd, where text flows from one column into the
% next (used for the indices).
cmd_type(column(s)) :- !.
% These can be used to place manually in the document the different
% blocks that lpdoc generates by itself.  Those not mentioned are
% palced in the default locations.  place_blocks/4 (in autodoc.pl)
% inserts the blocks (see rewrite_cmd/3 below).
cmd_type(interface(s)) :- !.
cmd_type(imports(s)) :- !.
cmd_type(toc(s)) :- !.
cmd_type(appendix(s)) :- !.
cmd_type(ack(s)) :- !.
cmd_type(bugs(s)) :- !.
cmd_type(changelog(s)) :- !.
% Row terminator, also usable on its own as a general forced line break
% (-> linebreak icmd). A stray @& outside a table just prints as "&".
cmd_type(br(s)) :- !.
cmd_type('&'(s)) :- !.
%% Refs to nodes / sections / chapter --some chars not allowed.
cmd_type(ref(d)) :- !.
%% Accents, etc.
cmd_type('.'(s)) :- !.
cmd_type('u'(s)) :- !.
cmd_type('v'(s)) :- !.
cmd_type('H'(s)) :- !.
cmd_type('t'(s)) :- !.
cmd_type('c'(s)) :- !.
cmd_type('d'(s)) :- !.
cmd_type('b'(s)) :- !.
cmd_type('oe'(s)) :- !.
cmd_type('OE'(s)) :- !.
cmd_type('ae'(s)) :- !.
cmd_type('AE'(s)) :- !.
cmd_type('aa'(s)) :- !.
cmd_type('AA'(s)) :- !.
cmd_type('o'(s)) :- !.
cmd_type('O'(s)) :- !.
cmd_type('l'(s)) :- !.
cmd_type('L'(s)) :- !.
cmd_type('ss'(s)) :- !.
cmd_type('?'(s)) :- !.
cmd_type('!'(s)) :- !.
cmd_type('i'(s)) :- !.
cmd_type('j'(s)) :- !.
cmd_type(copyright(s)) :- !.
cmd_type(bullet(s)) :- !.
cmd_type(result(s)) :- !.
cmd_type(html_template(s)) :- !. % TODO: move to doc_module?
cmd_type(tmplvar(s)) :- !. % TODO: move to doc_module?
% (for plain .md .lpdoc filetype, see plain_doc_cmd/4)
cmd_type(title(d)) :- !.
cmd_type(subtitle(d)) :- !.
cmd_type(subtitle_extra(d)) :- !.
% Document author from \author in markdown (rather than @author mention)
cmd_type(docauthor(d)) :- !.
%
% ** Semi-private commamnds **
%  Those are required just parsing bibrefs resolved with
%  docstring.bst, but should not be written by the user.
cmd_type(bibitem(s,s)) :- !.
cmd_type(newblock(s)) :- !.
%
% ** Extensible commands ** (from doc_module)
cmd_type(Cmd) :- doc_cmd_type(Cmd).

:- export(plain_doc_cmd/4).
% Cmd stands for :- doc(Id, R) in the text of a plain file, where it is
% written as Name (see preproc_doctree/2 in autodoc.pl)
plain_doc_cmd(title(R), title, R, '@title').
plain_doc_cmd(subtitle(R), subtitle, R, '@subtitle').
plain_doc_cmd(subtitle_extra(R), subtitle_extra, R, '@subtitle_extra').
plain_doc_cmd(docauthor(R), author, R, '\\author').

:- export(font_size/1).

:- regtype font_size(S) # "@var{S} is a valid (LaTeX-style) font
   size. From the smallest to the largest @includedef{font_size/1}.".
font_size(tiny).
font_size(scriptsize).
font_size(footnotesize).
font_size(small).
font_size(normalsize).
font_size(large).
font_size('Large').
font_size('LARGE').
font_size(huge).
font_size('Huge').

:- export(known_env/1).
:- regtype known_env(Env) # "@var{Env} is the name of an environment
   that can be written as @tt{@@begin@{}@var{Env}@tt{@}} ...
   @tt{@@end@{}@var{Env}@tt{@}}. @includedef{known_env/1}".

known_env(itemize).
known_env(enumerate).
known_env(description).
known_env(verbatim).
known_env(cartouche).
known_env(note).
known_env(alert).
known_env(quotation).
known_env(center).
known_env(table).
known_env(columns).
known_env(html).
known_env(displaymath).
known_env(Env) :- font_size(Env).

% TODO: Refine those commands 
% Internal commands (cannot be parsed from any docstring, may depend
% on the backend)

% ** Some internal commands **
icmd_type(if(t, d)). % Conditional environments
icmd_type(env_(t, d)). % Environments (from parsing)
% ** Some universal raw commands **
icmd_type(nop). % nothing
icmd_type(string_esc(t)). % a normal string (to be escaped)
icmd_type(string_verb(t)). % a verbatim string (to be escaped)
icmd_type(raw(t)). % raw text (no processing at all)
icmd_type(raw_string(t)). % raw string (already escaped)
icmd_type(raw_nl). % a raw new line
icmd_type(raw_fc). % ensure that text is written at the column 0
% like raw_fc, but when a line break is needed it is preceded by the
% given text (a comment mark, so that the break is not read as a space)
icmd_type(raw_fc_end(t)).
% a new line that eats the blanks following in the next line
%   e.g. "foo\n  bar" ==> "foo  \nbar"
icmd_type(raw_nleb).
% ** Commands for 'texinfo' **
icmd_type(infocmd(t)). % one-liner info command (no arguments)
icmd_type(infocmd(t,d)). % one-liner info command
icmd_type(infoenv(t,d)). % info enviroment (no arguments)
icmd_type(infoenv(t,d,d)). % info environment
% like infoenv/2, but only shows ups in the tex output of texinfo
% (equivalent to [d] in the info output)
icmd_type(infoenv_onlytex(t,d)).
% ** Commands for maths **
icmd_type(mathenv(t)).
icmd_type(mathenv(t,t)).
icmd_type(defmathcmd_(s,s,s)).
% ** Commands for 'html' **
icmd_type(htmlenv(t,d)). % html environment
icmd_type(htmlenv(t,t,d)). % html environment
icmd_type(htmlenv1(t)). % html environment
icmd_type(htmlenv1(t,t)). % html environment
icmd_type(htmlenv0(t,t)). % html environment
icmd_type(htmldecl(t)). % html decl
icmd_type(htmlcomment(t)). % html comment
% ** Commands for 'manl' **
icmd_type(man_page(td,t,t,t,td,td,td)). % html environment
% ** Shared internal commands **
icmd_type(section_env(t,t,td,td)).
% a link to a component (makes module-scope references available in
% the references closure)
% TODO: we are more specific than just 'references'
icmd_type(component_link(t)).
icmd_type(idx_env(t,t,t,d,d)). % index command
icmd_type(idx_cite(t)). % indexed citations (list of cite_item/2 inside, each with one label)
% dependency with a separated section (depending on the backend, it may include
% or not the contents of the separated section)
icmd_type(backend_include_component(t,t)).
icmd_type(hfill).
icmd_type(linebreak). % break the current line (should it be like "@p @noindent"?)
icmd_type(row(d)). % a table body row; only built by table_group_rows/2, never parsed directly
icmd_type(table_grouped(d)). % a table body after table_group_rows/2 has split it into hrow(_)/row(_)
% Side-by-side columns, after columns_group/3. The resolved widths (a
% list of integer percentages) are kept both on the group, where
% texinfo needs them all at once for @columnfractions, and on each
% column, where html needs it to set flexible growth.
icmd_type(col(t,d)).
icmd_type(columns_grouped(t,d)).
icmd_type(html_raw(d)). % raw html, already past escaping (see env_('html', _) below)
icmd_type(playground_link(t)). % link that loads a runnable code block into the playground (a URL string)
% Text in a font size (see font_size/1), written as a command (inline)
% or as an environment (block): only a block can hold paragraphs or code.
icmd_type(fontsize(t,t,d)).
% a line formatted like subsection titles (bigger/stronger fonts)
% TODO: good idea? use real sections instead?
icmd_type(subsection_title(d)).
icmd_type(twocolumns(d)).
icmd_type(itemize_env(t,d)). % style can be 'none' (no mark), 'plain' (no mark, no left margin), 'minus' (-), 'bullet' (*), etc.
icmd_type(description_env(d)).
icmd_type(item_env(t,d)). % TODO: extract from item?
%icmd_type(desc_env(d,d)). % TODO: extract from item?
icmd_type(item_num(s)). % TODO: for enumerations (avoid, use context info)
icmd_type(cartouche(d)).
icmd_type(optional_cartouche(d)).
icmd_type(note(d)).
icmd_type(alert(d)).
icmd_type(idx_anchor(t,t,t,t,t,t)). % an anchor for entries in the index
icmd_type(end_document).
icmd_type(copyright_page(d)).
icmd_type(cover_title(d,t)). % the title and optional subtitle (second argument is list(d))
icmd_type(cover_subtitle_extra(d)).
icmd_type(authors(d)).
icmd_type(backend_comment(t)).
icmd_type(quotation(d)).
icmd_type(setpagenumber(t)).
icmd_type(show_index(t)).
icmd_type(backend_printindex(t)).
icmd_type(show_toc(t)). % show the table of contents (or part of it)
icmd_type(show_biblio).
icmd_type(simple_link(t,t,t,s)).
% A link with a tooltip, for the buttons of the navigation bar (html):
% style, link, tooltip, text
icmd_type(tip_link(t,t,s,s)).
icmd_type(menu_link(t,s)). % (for texinfo)
icmd_type(ref_link(t,s)).
% A reference resolved in *another* manual: manual's name, the link
% inside it, and the text as written (see ext_ref_lookup/3)
icmd_type(ext_ref_link(t,t,s)).
icmd_type(missing_link(s)).
icmd_type(pred_in_toc(t,t)).
% Write text aligned to the left and aligned to the right, in the same
% line. E.g. 
%  | foo/1          PREDICATE |
icmd_type(left_and_right(d,d)).
icmd_type(defpred(t,t,t,t,d,d)).
icmd_type(defassrt(t,s,s,d,d,d)).
icmd_type(assrtprops(d,d,d,d)).
icmd_type(defauthor(t,t,t)).
icmd_type(navigation_env(d,d)).
icmd_type(image_auto(s,t)).
%
% this one is internal -- params cannot still be read
icmd_type(html_template_internal(t,t)) :- !.

% Some icmd that cannot be further reduced by definition
% TODO: is this equal to doctokens?
primitive_icmd(nop).
primitive_icmd(raw(_)).
primitive_icmd(raw_nl).
primitive_icmd(raw_fc).
primitive_icmd(raw_fc_end(_)).
primitive_icmd(raw_nleb).
primitive_icmd(raw_string(_)).

% ===========================================================================

:- doc(section, "Doctree Definition and Basic Operations").

:- export(doctree/1).
:- regtype doctree/1 # "Intermediate tree representation for documentation".
% TODO: define based on cmd_type and icmd_type; it could be a kind of
%       'enriched' regular type.
doctree(_).

:- export(doctree_is_empty/1).
:- pred doctree_is_empty(+R) : doctree(R) # "Emptiness test".
doctree_is_empty(A) :- var(A), !, fail.
doctree_is_empty(nop).
doctree_is_empty([]).
doctree_is_empty([A|B]) :- doctree_is_empty(A), doctree_is_empty(B).
doctree_is_empty(raw([])).
doctree_is_empty(raw_string([])).
doctree_is_empty(string_esc([])).
doctree_is_empty(string_verb([])).

:- export(is_nonempty_doctree/1).
:- pred is_nonempty_doctree(+R) : doctree(R) # "Not empty test".
is_nonempty_doctree(X) :- \+ doctree_is_empty(X).

:- export(empty_doctree/1).
:- pred empty_doctree(-R) : doctree(R) # "Empty".
empty_doctree([]).

% ---------------------------------------------------------------------------

% TODO: There could be many more operations on doctree...

:- export(doctree_insert_end/3).
:- pred doctree_insert_end(A0, Elem, A) ::
   doctree * doctree * doctree 
# "Insert @var{Elem} in @var{A0} at the end, obtaining
   @var{A}".
doctree_insert_end(A0, Elem, A) :-
    doctree_simplify([A0, Elem], A).

:- export(doctree_insert_before_subfile_section/3).
:- pred doctree_insert_before_subfile_section(A0, Elem, A) :: 
   doctree * doctree * doctree 
# "Insert @var{Elem} in @var{A0} before the first section, obtaining
   @var{A}. Keep @var{A0} if @var{Elem} is already present.".

doctree_insert_before_subfile_section(A0, Elem, A) :-
    ensure_list(A0, A1),
    doctree_insert_before_subfile_section_(A1, no, Elem, A).

% If @var{Elem} is inserted at the end, @tt{More=no} must hold
% (otherwise the predicate fails).
doctree_insert_before_subfile_section_([], no, Elem, [Elem]) :- !.
doctree_insert_before_subfile_section_([A|As], _, Elem, [B|As]) :-
    doctree_insert_before_subfile_section_(A, yes, Elem, B), !.
doctree_insert_before_subfile_section_([A|As], _, Elem, [A|As]) :-
    Elem == A, !.
doctree_insert_before_subfile_section_([A|As], _, Elem, [Elem,A|As]) :-
    is_subfile_section_cmd(A), !.
doctree_insert_before_subfile_section_([A|As], More, Elem, [A|Bs]) :-
    doctree_insert_before_subfile_section_(As, More, Elem, Bs).

is_subfile_section_cmd(section_env(SecProps,_,_,_)) :-
    section_prop(subfile(_), SecProps).

ensure_list(A0, A) :-
    ( A0 = [] -> A = A0
    ; A0 = [_|_] -> A = A0
    ; A = [A0]
    ).

% ---------------------------------------------------------------------------

:- export(doctree_concat/3).
% TODO: improve
doctree_concat(A, B, C) :- is_list(A), is_list(B), !,
    append(A, B, C).
doctree_concat(A, B, [A,B]).

is_list([]).
is_list([_|_]).

% ---------------------------------------------------------------------------

:- doc(subsection, "Documentation Links").

% TODO: current definition of the doctree regular type is incomplete

:- export(doclink/1).
:- regtype doclink/1 # "A link to a document label".
doclink(link_to(Base, Label)) :- term(Base), doclabel(Label).
doclink(no_link). % link to nowhere

:- export(doclabel/1).
:- regtype doclabel/1 # "An internal label".
% Note: global_label is useful for naming nodes in the 'info' backend
doclabel(no_label). % no label
doclabel(global_label(_)). % unique label for the document Base (mimic content's title)
doclabel(local_label(_)). % local labels to the document Base (mimic content's title)
doclabel(localnum_label(_)). % local labels to the document Base (unique numbering)

:- export(doclink_at/2).
doclink_at(link_to(Curr, _), Curr).

:- export(doclink_is_local/1).
% Links to local sections
doclink_is_local(link_to(_, local_label(_))).

% ---------------------------------------------------------------------------

:- export(doctokens/1).  
:- regtype doctokens/1 # "Primitive doctree subset (ready for output,
not further reducible)".
doctokens(_). % TODO: define

% ---------------------------------------------------------------------------

:- doc(subsection, "Section Properties").

% Properties of section_env:
%   level(L): section at level L
%   with_parent: section label appended with parent base
%   unnumbered: special unnumbered section
%   heading_only: a heading at level(L), with no section number and no
%     entry in the table of contents (unlike unnumbered, which is still
%     listed there)
%   file_top_section: first section in the file (may require special translation)
% TODO: finish

:- use_module(library(lists), [select/3]).

:- export(section_prop/2).
section_prop(P, SecProps) :-
    member(P, SecProps), !.

:- export(section_select_prop/3).
section_select_prop(P, SecProps0, SecProps) :-
    select(P, SecProps0, SecProps), !.

% ---------------------------------------------------------------------------

:- doc(subsection, "Saving/Restoring a doctree to disk").

% TODO: I got a segmentation fault with fastrw! Do not work with single big terms

:- use_module(engine(runtime_control), [push_prolog_flag/2, pop_prolog_flag/1]). % TODO: find a better solution?

:- export(doctree_save/2).
:- pred doctree_save(+atm, +doctree).
doctree_save(RFile, R) :-
    push_prolog_flag(write_strings, on),
    open(RFile, write, ROS),
% TODO: faster, but breaks at some point
%       fast_write(ROS, R),
% TODO: use displayq/2?
    writeq(ROS, R), write(ROS, '.'),
    close(ROS),
    pop_prolog_flag(write_strings).

:- export(doctree_restore/2).
:- pred doctree_restore(+atm, ?doctree).
doctree_restore(RFile, R) :-
    open(RFile, read, ROS),
% TODO: faster, but breaks at some point
%       fast_read(ROS, R),
    read(ROS, R),
    close(ROS).

:- use_module(library(write), [writeq/2,write/2]).
:- use_module(library(read), [read/2]).
%:- use_module(library(fastrw), [fast_write/2, fast_read/2]).

% ---------------------------------------------------------------------------

:- doc(subsection, "Other Operations").

:- export(doctree_simplify/2).
% TODO: when should I call this? early? or lazily? Indeed, I just want 
%   a simple way to work with sequences.
doctree_simplify([X|Xs], Ys) :- doctree_is_empty(X), !,
    doctree_simplify(Xs, Ys).
doctree_simplify([X|Xs], [X|Ys]) :- !,
    doctree_simplify(Xs, Ys).
doctree_simplify(X, X).

:- export(doctree_no_font_sizes/2).
% R is R0 with the text of each font size (see font_size/1) in its place
doctree_no_font_sizes(R0, R) :- ( var(R0) ; primitive_icmd(R0) ), !,
    R = R0.
doctree_no_font_sizes([], R) :- !, R = [].
doctree_no_font_sizes([X|Xs], R) :- !,
    R = [Y|Ys],
    doctree_no_font_sizes(X, Y),
    doctree_no_font_sizes(Xs, Ys).
doctree_no_font_sizes(X, R) :-
    functor(X, Size, 1), font_size(Size), !,
    arg(1, X, X1),
    doctree_no_font_sizes(X1, R).
doctree_no_font_sizes(X, R) :-
    functor(X, Cmd, A),
    functor(BT, Cmd, A),
    ( cmd_type(BT) -> true ; icmd_type(BT) ),
    !,
    X =.. [_|Xs],
    BT =.. [_|Ts],
    no_font_sizes_args(Ts, Xs, Ys),
    R =.. [Cmd|Ys].
doctree_no_font_sizes(X, X).

no_font_sizes_args([], [], []).
no_font_sizes_args([T|Ts], [X|Xs], [Y|Ys]) :-
    ( T = d -> doctree_no_font_sizes(X, Y) ; Y = X ),
    no_font_sizes_args(Ts, Xs, Ys).

% TODO: improve documentation, generalize to replace other environments?
:- export(doctree_putvars/5).
:- pred doctree_putvars(R0, DocSt, PDict, VarDict, R)
    : ( doctree(R0), docstate(DocSt) ) => doctree(R) #
   "Traverse @var{R0} and replace each @tt{var(Name)} doctree item
    with a fresh variable @var{B}. For each replacement, the term
    @tt{B=Var} is introduced in @var{VarDict}, where @var{Var} is the
    associated value to @var{Name} in the dictionary @var{PDict}.".

doctree_putvars(R0, DocSt, PDict, VarDict, R) :-
    catch(doctree_putvars_(R0, DocSt, PDict, VarDict, [], R),
      E,
      throw(error(exception_error(E), doctree_putvars/5))).

doctree_putvars_(A, _DocSt, _PDict, Vs, Vs, A) :- ( var(A) ; primitive_icmd(A) ), !.
doctree_putvars_(A, DocSt, PDict, Vs, Vs0, B) :- ( A = [] ; A = [_|_] ), !,
    doctree_putvars_list(A, DocSt, PDict, Vs, Vs0, B).
doctree_putvars_(var([string_esc(VarName)]), _DocSt, PDict, Vs, Vs0, B) :- !,
    atom_codes(VarNameA, VarName),
    ( member(VarNameA=Var, PDict) -> true
    ; throw(error(domain_error,
                  doctree_putvars_/6-env(['VarNameA'=VarNameA,
                                          'PDict'=PDict])))
    ),
    % B is left uninstantiated
    Vs = [B=Var|Vs0].
doctree_putvars_(Command, DocSt, PDict, Vs, Vs0, NewCommand) :-
    functor(Command, Cmd, A),
    functor(BT, Cmd, A),
    ( cmd_type(BT) -> true
    ; icmd_type(BT) -> true
    ; throw(error(domain_error,
                  doctree_putvars_/6-env(['Command'=Command])))
    ),
    Command =.. [_|Xs],
    BT =.. [_|Ts],
    doctree_putvars_args(Ts, Xs, DocSt, PDict, Vs, Vs0, Ys),
    NewCommand =.. [Cmd|Ys].

doctree_putvars_args([], [], _DocSt, _PDict, Vs, Vs, []).
doctree_putvars_args([T|Ts], [X|Xs], DocSt, PDict, Vs, Vs0, [Y|Ys]) :-
    ( T = d -> doctree_putvars_(X, DocSt, PDict, Vs, Vs1, Y)
    ; Y = X, Vs = Vs1
    ),
    doctree_putvars_args(Ts, Xs, DocSt, PDict, Vs1, Vs0, Ys).

doctree_putvars_list([], _DocSt, _PDict, Vs, Vs, []).
doctree_putvars_list([X|Xs], DocSt, PDict, Vs, Vs0, [Y|Ys]) :-
    doctree_putvars_(X, DocSt, PDict, Vs, Vs1, Y),
    doctree_putvars_list(Xs, DocSt, PDict, Vs1, Vs0, Ys).

% ===========================================================================

:- doc(section, "Treatment and Translation of doctree").

% ---------------------------------------------------------------------------

:- doc(subsection, "Scanning (1st pass)").

:- export(doctree_scan_and_save_refs/2).
:- pred doctree_scan_and_save_refs(R, DocSt) : doctree * docstate
   # "Scan and save the references of the doctree".
doctree_scan_and_save_refs(R, DocSt) :-
    labgen_init(DocSt),
    doctree_scan_refs(R, DocSt),
    labgen_clean(DocSt),
    docst_mdata_save(DocSt),
    docst_mdata_clean(DocSt).

:- pred doctree_scan_refs(R, DocSt) : ( doctree(R), docstate(DocSt) ).
doctree_scan_refs(A, _DocSt) :-
    ( var(A) ; primitive_icmd(A) ), !.
doctree_scan_refs(A, DocSt) :- ( A = [] ; A = [_|_] ), !,
    doctree_scan_refs_list(A, DocSt).
doctree_scan_refs(L0, DocSt) :-
    % TODO: duplicated in rewrite_cmd
    L0 = section_env(SecProps, SectLabel, TitleR, Body),
    section_select_prop(subfile(SubName), SecProps, PrevSecProps),
    !,
    DocR = section_env([file_top_section|PrevSecProps], SectLabel, TitleR, Body),
    scan_subfile(SubName, DocR, DocSt, SubBase),
    doctree_scan_refs(component_link(SubBase), DocSt).
doctree_scan_refs(A, _DocSt) :-
    A = section_env(SecProps, _SectLabel, _Title, _Body),
    member(pragmas(Pragmas), SecProps),
    member(is_html_template, Pragmas),
    !,
    % Do not scan further, this is a template that should not appear
    % in the indices
    true.
doctree_scan_refs(A, DocSt) :-
    A = section_env(SecProps, SectLabel, Title, Body),
    !,
    ensure_fill_label(Title, DocSt, SectLabel),
    project_section_props(SecProps, SecProps2),
    docst_mdata_assertz(sect(SecProps2, SectLabel, Title), DocSt),
    doctree_scan_refs(Body, DocSt).
doctree_scan_refs(component_link(Base), DocSt) :-
    !,
    docst_mdata_assertz(refs_link(Base), DocSt).
doctree_scan_refs(idx_env(Mode, Type, IdxLabel, Ref, _Body), DocSt) :-
    !,
    add_idx_entry(Mode, Type, IdxLabel, Ref, DocSt).
doctree_scan_refs(idx_cite(Cs), DocSt) :- !,
    add_idx_cite(Cs, DocSt).
doctree_scan_refs(defpred(IdxLabel, Type, _, PN, HeadR, Body), DocSt) :-
    !,
    % TODO: This logic is repeated in each backend
    PN = F/A, format_to_string("~w/~w", [F, A], S0),
    S = string_esc(S0),
    add_idx_entry(def, Type, IdxLabel, S, DocSt),
    % (the head, with the names of the arguments, for the index of the
    % manual that tools read, see write_json_index/1 in autodoc_html.pl;
    % that of the first usage if the definition shows none)
    % TODO: Better way to decide or indicate best short description?
    ( ( doctree_first_tt(HeadR, HeadTT)
      ; doctree_first_usage(Body, UsageHeadR),
        doctree_first_tt(UsageHeadR, HeadTT)
      ) ->
        doctree_to_rawtext(HeadTT, DocSt, Head),
        docst_mdata_assertz(idx_head(IdxLabel, Head), DocSt)
    ; true
    ),
    %
    doctree_scan_refs(Body, DocSt).
doctree_scan_refs(defauthor(IdxLabel, Name, _Text), DocSt) :-
    !,
    add_idx_entry(def, author, IdxLabel, Name, DocSt).
doctree_scan_refs(Command, DocSt) :-
    functor(Command, Cmd, A),
    functor(BT, Cmd, A),
    ( cmd_type(BT) -> true
    ; icmd_type(BT) -> true
    ; throw(error(bad_arg(1, Command), doctree_scan_refs/2))
    ),
    Command =.. [_|Xs],
    BT =.. [_|Ts],
    doctree_scan_refs_args(Ts, Xs, DocSt).

% The argument of the first tt/1 in a doctree (e.g., the head of a
% defpred, see fmt_head_descriptor/4)
doctree_first_tt(tt(X), X) :- !.
doctree_first_tt([R|Rs], X) :- !,
    ( doctree_first_tt(R, X) -> true ; doctree_first_tt(Rs, X) ).
doctree_first_tt(left_and_right(L, _), X) :-
    doctree_first_tt(L, X).

% The head of the first usage in the body of a defpred (see doc_usages/5)
doctree_first_usage(defassrt(_, _, _, HeadR, _, _), HeadR) :- !.
doctree_first_usage([R|Rs], HeadR) :-
    ( doctree_first_usage(R, HeadR) -> true ; doctree_first_usage(Rs, HeadR) ).

% The section props that are globally visible in references
project_section_props([], []).
project_section_props([P|Ps0], Ps) :-
    ( projected_prop(P) -> Ps = [P|Ps1] ; Ps = Ps1 ),
    project_section_props(Ps0, Ps1).

projected_prop(level(_)).
projected_prop(is_special(_)).
% Headings lpdoc writes itself around a module's contents (e.g.,
% "Usage and interface"). They travel with the section so that the
% index of labels a manual offers to the others can leave them out, to
% avoid creating too many clashes.
projected_prop(autogen).
% The summary of the cover, which has no heading in html.
projected_prop(summary_section).

doctree_scan_refs_args([], [], _DocSt).
doctree_scan_refs_args([T|Ts], [X|Xs], DocSt) :-
    ( T = d -> doctree_scan_refs(X, DocSt)
    ; true
    ),
    doctree_scan_refs_args(Ts, Xs, DocSt).

doctree_scan_refs_list([], _DocSt).
doctree_scan_refs_list([X|Xs], DocSt) :-
    doctree_scan_refs(X, DocSt),
    doctree_scan_refs_list(Xs, DocSt).

% Ensure that a label is filled
ensure_fill_label(Title, DocSt, SectLabel) :-
    ( SectLabel = global_label(Label0),
      var(Label0) ->
        doctree_to_rawtext(Title, DocSt, Label0)
    ; SectLabel = local_label(Label0),
      var(Label0) ->
        % TODO: useful to obtain a permalink? make it dependant to the backend?
        doctree_to_rawtext(Title, DocSt, Label0)
    ; SectLabel = localnum_label(Label0),
      var(Label0) ->
        labgen_get(DocSt, Label0)
    ; true
    ).

add_idx_entry(Mode, Type, IdxLabel, Key, DocSt) :-
    ensure_fill_label(Key, DocSt, IdxLabel),
    ( Mode = use_noidx ->
        % do not index this use
        % TODO: better index representation (e.g., trigram) could make this irrelevant
        true
    ; % TODO: Accents are lost here; use something richer than 'plaintext'? (e.g. unicode)
      doctree_to_rawtext(Key, DocSt, Key2),
      docst_mdata_assertz(idx(Mode, Type, IdxLabel, Key2), DocSt)
    ).

add_idx_cite([], _DocSt).
add_idx_cite([cite_item(IdxLabel,Ref)|Cs], DocSt) :-
    add_idx_entry(use, cite, IdxLabel, raw_string(Ref), DocSt),
    docst_mdata_assertz(citation(Ref), DocSt),
    add_idx_cite(Cs, DocSt).

% (first pass)
% TODO: See write_as_subfile
% Scan a part that will be rendered as a subfile
scan_subfile(SubSuffix, X, DocSt, SubName) :-
    docst_new_sub(DocSt, SubSuffix, DocSt1),        
    docst_currmod(DocSt1, SubName),
    doctree_scan_and_save_refs(X, DocSt1).

% ---------------------------------------------------------------------------

:- doc(subsection, "Translation of doctree to Text (2nd pass)").
% (using each backend)
% (requires doctree whose references has been scaned and saved)

% ---------------------------------------------------------------------------

:- use_module(lpdoc(autodoc_timing), [timed_sub/3]).

:- export(doctree_prepare_docst_translate_and_write/3).
doctree_prepare_docst_translate_and_write(ModR, DocSt, OS) :-
    docst_currmod(DocSt, Name),
    timed_sub(prep_refs, Name, prepare_current_refs(DocSt)),
    timed_sub(xlate, Name, doctree_translate_and_write(ModR, DocSt, OS)),
    !.
doctree_prepare_docst_translate_and_write(_ModR, _DocSt, _OS) :-
    throw(error(unknown, doctree_prepare_docst_translate_and_write/3)).

% ---------------------------------------------------------------------------

:- export(doctree_to_rawtext/3).
:- pred doctree_to_rawtext(X, DocSt, Y) :: doctree * docstate * string
   # "@var{Y} is a simplified raw text representation of the @var{X}".

%   # "A reduced version of @pred{doctree_to_string_slow/3}".
% TODO: It can be implemented more easily with string output of streams.
% TODO: This is required for @section{}, unless the command argument
%       is limited to something simpler than a doc_string
% TODO: I would like to get rid of this and rely only on fmt_out
doctree_to_rawtext(X, DocSt, Ys) :-
    catch(doctree_to_rawtext_(X, DocSt, Ys, []),
          E,
          throw(error(exception_error(E), doctree_to_rawtext/3))).

doctree_to_rawtext_(X, _DocSt, "<var>"||Ys, Ys) :- var(X), !.
doctree_to_rawtext_([], _DocSt, Xs, Xs) :- !.
doctree_to_rawtext_([X|Xs], DocSt, Ys, Zs) :- !,
    doctree_to_rawtext_(X, DocSt, Ys, Ys1),
    doctree_to_rawtext_(Xs, DocSt, Ys1, Zs).
doctree_to_rawtext_(raw(Xs), _DocSt, Ys, Zs) :- !,
    append(Xs, Zs, Ys).
doctree_to_rawtext_(raw_string(Xs), _DocSt, Ys, Zs) :- !,
    append(Xs, Zs, Ys).
doctree_to_rawtext_(X, _DocSt, Ys, Zs) :- plaintext_ignore(X), !,
    arg(1, X, Arg),
    doctree_to_rawtext_(Arg, _DocSt, Ys, Zs).
% TODO: incomplete
doctree_to_rawtext_(X, DocSt, Ys, Zs) :- simple_escaped_command(X), !,
    atom_codes(X, C),
    doctree_to_rawtext_(string_esc(C), DocSt, Ys, Zs).
doctree_to_rawtext_(href(Xs), DocSt, Ys, Zs) :- !,
    doctree_to_rawtext_(raw(Xs), DocSt, Ys, Zs).
doctree_to_rawtext_(string_esc(Xs), DocSt, Ys, Zs) :- !,
    % TODO: Do not escape here
    escape_string(normal, Xs, DocSt, Xs2),
    append(Xs2, Zs, Ys).
doctree_to_rawtext_(string_verb(Xs), DocSt, Ys, Zs) :- !,
    % TODO: Do not escape here
    escape_string(verb, Xs, DocSt, Xs2),
    append(Xs2, Zs, Ys).
doctree_to_rawtext_(p(""), _DocSt, Ys, Zs) :- !, Ys = " "||Zs.
doctree_to_rawtext_(raw_nl, _DocSt, Ys, Zs) :- !,
    Ys = "\n"||Zs.
doctree_to_rawtext_(raw_fc, _DocSt, Ys, Zs) :- !,
    Ys = "\n"||Zs.
doctree_to_rawtext_(raw_fc_end(_), _DocSt, Ys, Zs) :- !,
    Ys = "\n"||Zs.
doctree_to_rawtext_(raw_nleb, _DocSt, Ys, Zs) :- !,
    Ys = "\n"||Zs.
% Raw text is used where a single line is expected (page titles, section
% labels, index entries, ...), so an explicit break becomes just a space.
doctree_to_rawtext_(br(_), _DocSt, Ys, Zs) :- !,
    Ys = " "||Zs.
doctree_to_rawtext_(X, _DocSt, Ys, Zs) :- accent_cmd(X), !,
    % Accented characters are ignored in 'rawtext'
    % TODO: This should be optional...
    arg(1, X, Y),
    append(Y, Zs, Ys).
% Use raw text so the ordinary markup (@pred, @cindex, @concept,
% @file, @apl, @lib, ...) be also be used in a section title.
doctree_to_rawtext_(idx_env(_Mode, _Type, _IdxLabel, _Ref, Body), DocSt, Ys, Zs) :- !,
    doctree_to_rawtext_(Body, DocSt, Ys, Zs).
% A citation contributes its keys, as they are written.
doctree_to_rawtext_(idx_cite(Cs), DocSt, Ys, Zs) :- !,
    Ys = "["||Ys1,
    cite_items_rawtext(Cs, DocSt, Ys1, "]"||Zs).
% Mathematics contributes its source: a label cannot be typeset.
doctree_to_rawtext_(math(X), _DocSt, Ys, Zs) :- !,
    append(X, Zs, Ys).
doctree_to_rawtext_(mathenv(X), _DocSt, Ys, Zs) :- !,
    append(X, Zs, Ys).
doctree_to_rawtext_(mathenv(_, X), _DocSt, Ys, Zs) :- !,
    append(X, Zs, Ys).
doctree_to_rawtext_(email(Text, _Address), DocSt, Ys, Zs) :- !,
    doctree_to_rawtext_(Text, DocSt, Ys, Zs).
% Any other command contributes the text of its doctree arguments, and
% its markup is dropped: e.g., @span{Class}{Text} and @href{URL}{Text}
% give Text, and @image{File} nothing.
doctree_to_rawtext_(X, DocSt, Ys, Zs) :-
    functor(X, F, A),
    functor(T, F, A),
    ( cmd_type(T) -> true ; icmd_type(T) ),
    !,
    X =.. [_|Args],
    T =.. [_|Types],
    doctree_args_rawtext(Types, Args, DocSt, Ys, Zs).
doctree_to_rawtext_(X, _, _, _) :-
    throw(error(domain_error(X), doctree_to_rawtext_/4-1)).

doctree_args_rawtext([], [], _DocSt, Ys, Ys).
doctree_args_rawtext([T|Ts], [X|Xs], DocSt, Ys, Zs) :-
    ( T = d -> doctree_to_rawtext_(X, DocSt, Ys, Ys1)
    ; Ys = Ys1
    ),
    doctree_args_rawtext(Ts, Xs, DocSt, Ys1, Zs).

cite_items_rawtext([], _DocSt, Ys, Ys).
cite_items_rawtext([cite_item(_IdxLabel, Ref)|Cs], DocSt, Ys, Zs) :-
    append(Ref, Ys1, Ys),
    ( Cs = [] ->
        Ys1 = Zs
    ; Ys1 = ","||Ys2,
      cite_items_rawtext(Cs, DocSt, Ys2, Zs)
    ).

:- export(accent_cmd/1).
:- pred accent_cmd(Cmd) # "@var{Cmd} is an accent command, whose
   argument is the character that it goes on.".

accent_cmd('`'(_)).
accent_cmd(''''(_)).
accent_cmd(^'^'(_)). % NOTE: Escaped ^ due to fsyntax!
accent_cmd('..'(_)).
accent_cmd('"'(_)).
accent_cmd(^'~'(_)). % NOTE: Escaped ~ due to fsyntax!
accent_cmd('='(_)).
accent_cmd('.'(_)).
accent_cmd('u'(_)).
accent_cmd('v'(_)).
accent_cmd('H'(_)).
accent_cmd('c'(_)).
accent_cmd('d'(_)).
accent_cmd('b'(_)).

% TODO: generalize for all backends?
simple_escaped_command('@').
simple_escaped_command('\\').
simple_escaped_command('{').
simple_escaped_command('}').

plaintext_ignore(var(_)).
plaintext_ignore(bf(_)).
plaintext_ignore(tt(_)).
plaintext_ignore(em(_)).
plaintext_ignore(email(_)).
plaintext_ignore(key(_)).
plaintext_ignore(footnote(_)).
plaintext_ignore(X) :- functor(X, Size, 1), font_size(Size).

:- use_module(library(lists), [list_concat/2, append/3]).

% TODO: in 'doctree_to_rawtext' we omit some characters! (it is mandatory,
% e.g., to obtain names for indices, etc.).
%
%% % (complete but slower and badly implemented version)
%% :- export(doctree_to_string_slow/3).
%% doctree_to_string_slow(X, DocSt, String) :-
%%      telling(Old),
%%      mktemp(autodocXXXXXX, Tmp),
%%      tell(Tmp),
%%      ( doctree_translate_and_write(X, DocSt, user_output) ->
%%          Ok = yes
%%      ; Ok = no
%%      ),
%%      told,
%%      tell(Old),
%%      read_file(Tmp, String),
%%      delete_file(Tmp),
%%      Ok = yes.
%% 
%% :- use_module(library(system), [delete_file/1, mktemp/2]).
%% :- use_module(lpdoc(autodoc_aux), [read_file/2]).
%% :- use_module(library(dec10_io)).

% ---------------------------------------------------------------------------

:- use_module(library(terms), [atom_concat/2]).

% TODO: @pred{doctree_translate_and_write/3} is exported for trivial
%       infoindex generation

:- export(doctree_translate_and_write/3).
doctree_translate_and_write(X0, DocSt, OS) :-
    % rewrite all commands until we get a tree of tokens
    % output the tree of tokens
    rewrite_command(X0, DocSt, X1),
    ( docst_backend(DocSt, Backend),
      autodoc_tokens_hook(Backend, X1, X2) -> true
    ; X2 = X1
    ),
    ( doctokens_write(X2, DocSt, OS) ->
        true
    ; throw(error(wrong_arg(1,X2), doctokens_write/3))
    ).

:- multifile autodoc_tokens_hook/3.

:- pred autodoc_tokens_hook(Backend, Tokens0, Tokens) # "The backend
   @var{Backend} writes the tree of tokens @var{Tokens0} as
   @var{Tokens} (e.g., to take out what the commands next to each other
   would repeat).".

% ---------------------------------------------------------------------------

rewrite_command(X0, DocSt, X2) :-
    ( rewrite_command_(X0, DocSt, X2) ->
        true
    ; throw(error(wrong_arg(1,X0), rewrite_command/3))
    ).
    
rewrite_command_(L, _DocSt, L) :- ( var(L) ; primitive_icmd(L) ), !.
rewrite_command_(A, DocSt, B) :- ( A = [] ; A = [_|_] ), !,
    rewrite_commands(A, DocSt, B).
% In backends that cannot run code a runnable code block shows the
% part of the code that would be visible initially in a playground
% cell, with a link above that loads the full cell contents into the
% playground. A cell that shows nothing (see runnable_shown/1) gives
% nothing, not even the link. In html the playground cell does that
% itself, and the block is only checked here.
rewrite_command_(codeblock(Lang,Attr,Content), DocSt, R) :-
    runnable_codeblock(Lang, Attr),
    !,
    runnable_url_opts(Attr, Opts),
    runnable_block(Content, Opts, Shown, Load, Warnings),
    runnable_warnings(Warnings, Content),
    docst_backend(DocSt, Backend),
    % (the code shown is not runnable again, also in the deprecated language)
    ( Lang = "ciao_runnable" -> ShownLang = "ciao" ; ShownLang = Lang ),
    ( Backend = html ->
        rewrite_cmd(codeblock(Lang,Attr,Content), DocSt, R0)
    ; Shown = none ->
        R0 = []
    ; Load = code(Code) ->
        pg_code_url(ciaolang, Code, Opts, URL),
        R0 = [playground_link(URL), codeblock(ShownLang, "", Shown)]
    ; R0 = codeblock(ShownLang, "", Shown)
    ),
    rewrite_command_(R0, DocSt, R).
% Rewrite a codeblock if not supported by the backend
rewrite_command_(codeblock(_Lang,_Attr,Content), DocSt, R) :-
    docst_backend(DocSt, Backend),
    \+ Backend = html,
    !,
    % TODO: here type is not 'normal' but 'verb' (<- sure?)
    escape_string(normal, Content, DocSt, NContent0),
    ( remove_first_nl_str(NContent0, NContent1) -> NContent = NContent1
    ; NContent = NContent0
    ),
    rewrite_command_(env_('verbatim', [raw_string(NContent)]), DocSt, R).
% TODO: Hack to fix unwanted blanks after "@begin{verbatim}", solve it in a better way
rewrite_command_(env_('verbatim', Body0), DocSt, R) :-
    remove_first_nl(Body0, Body),
    !,
    rewrite_command_(env_('verbatim', Body), DocSt, R).
% In man, each item of a list is a paragraph of its own (see
% autodoc_man.pl), so the paragraph breaks and blanks around the items
% are dropped, and the items of an enumeration are numbered here, as
% man cannot do it.
rewrite_command_(env_(Env, Body0), DocSt, R) :-
    docst_backend(DocSt, man),
    man_list_body(Env, Body0, DocSt, Body),
    \+ Body == Body0,
    !,
    rewrite_command_(env_(Env, Body), DocSt, R).
% TODO: Hack to switch item into item_num for enumerations, solve it
%       by introducing context.
rewrite_command_(env_('enumerate', Body0), DocSt, R) :-
    member(item(_), Body0),
    !,
    % Use internal item_num for enumerate
    item_to_item_num(Body0, DocSt, Body),
    docst_backend(DocSt, Backend),
    ( % A hack, explicit values in items is not supported by
      % texinfo, so we fake it.
      Backend = texinfo, 
      member(item_num(N), Body), \+ N = "" ->
        R2 = description_env(Body)
    ; R2 = env_('enumerate', Body)
    ),
    rewrite_command_(R2, DocSt, R).
% Items with a label of their own (@itemlabel) in an itemized list, in
% texinfo. TeX makes the mark of an item when the item begins, from the
% mark of the list, which here is the value of lpdocmark, set before
% each item to its label or to the bullet. In info the mark is fixed
% for the whole list, so the label goes after it. (This has to be done
% before the items are rewritten.)
rewrite_command_(env_('itemize', Body0), DocSt, R) :-
    docst_backend(DocSt, texinfo),
    has_itemlabel(Body0),
    !,
    texinfo_labeled_items(Body0, Body),
    R2 = [infocmd("set", raw("lpdocmark @bullet{}")),
          infocmd("iftex"), infocmd("itemize", raw("@value{lpdocmark}")),
          infocmd("end", raw("iftex")),
          infocmd("ifnottex"), infocmd("itemize", raw("@bullet{}")),
          infocmd("end", raw("ifnottex")),
          Body,
          infocmd("end", raw("itemize"))],
    rewrite_command_(R2, DocSt, R).
% A texinfo item label is the rest of the @item line, which the line
% command of an index entry would cut short: entries in a label go
% after that line instead.
rewrite_command_(item(Label0), DocSt, R) :-
    docst_backend(DocSt, texinfo),
    item_label_idx(Label0, Label, Idx),
    \+ Idx = [],
    !,
    rewrite_command_([item(Label)|Idx], DocSt, R).
% Group a table's raw body into hrow(_)/row(_): split on @br into
% rows, a leading @hrow marking a header row, split each row on @&
% into cells, and wrap a bare cell in @cell/@hcell (an explicit
% @cellr and the like is left alone). @br, @hrow and @& are consumed
% here and never reach rewriting.
rewrite_command_(env_('table', Body0), DocSt, R) :- !,
    table_group_rows(Body0, Rows),
    rewrite_command_(table_grouped(Rows), DocSt, R).
% Group a columns body into col(Width, Contents) terms: split on
% @column, and share out the width among the columns that did not ask
% for one. @column is consumed here and does not reach the rewriting.
rewrite_command_(env_('columns', Body0), DocSt, R) :- !,
    columns_group(Body0, Widths, Cols),
    rewrite_command_(columns_grouped(Widths, Cols), DocSt, R).
% Raw html. The body was read in verbatim mode, so it arrives as
% string_verb/1, which the generic rewriting would escape; it becomes
% raw_string/1 here, before that happens.
% Where there are no reveal steps (a back-end other than html, or the
% no_pauses option), the overlays of a section show what its last step
% shows, as html does outside slide mode.
rewrite_command_(section_env(Props, Label, Title, Body0), DocSt, R) :-
    ( docst_backend(DocSt, html) -> docst_opt(no_pauses, DocSt) ; true ),
    has_overlays(Body0),
    !,
    last_step(Body0, Last),
    static_overlays(Body0, Last, Body),
    rewrite_command_(section_env(Props, Label, Title, Body), DocSt, R).
rewrite_command_(env_('html', Body0), DocSt, R) :- !,
    raw_html_body(Body0, Body),
    rewrite_command_(html_raw(Body), DocSt, R).
rewrite_command_(Command, DocSt, NewCommand2) :-
    functor(Command, Cmd, A),
    functor(BT, Cmd, A),
    Command =.. [_|Xs],
    ( cmd_type(BT) -> Kind = cmd % TODO: Kind unused
    ; icmd_type(BT) -> Kind = icmd % TODO: Kind unused
    ; throw(error(wrong_arg(1,Command), rewrite_command/3))
    ),
    BT =.. [_|Ts],
    rewrite_cmd_args(Ts, Xs, DocSt, Ys),
    B1 =.. [Cmd|Ys],
    rewrite_cmd(B1, DocSt, NewCommand),
    rewrite_command_(NewCommand, DocSt, NewCommand2).

% The warnings about the markers of a runnable code block (with its
% first line, to find it)
runnable_warnings([], _).
runnable_warnings([W|Ws], Content) :-
    runnable_warning_text(W, Format, Args),
    first_code_line(Content, Line),
    append(Args, [Line], Args1),
    autodoc_message(warning, Format, Args1),
    runnable_warnings(Ws, Content).

runnable_warning_text(repeated(Name),
    "Runnable code block with more than one ~w block (only the first one is used): ~s",
    [Name]).
runnable_warning_text(shown_hide,
    "Runnable code block whose hide markers are shown (hidden code goes only at the start and at the end of a cell without focus, hint, etc.): ~s",
    []).

% The first line of Text that is not blank, or so many characters of it
first_code_line(Text, Line) :-
    ( append(L, "\n"||Rest, Text) -> true
    ; L = Text, Rest = []
    ),
    ( \+ Rest = [], \+ ( member(C, L), C > 0' ) ->
        first_code_line(Rest, Line)
    ; line_start(L, 70, Line)
    ).

line_start([], _, []) :- !.
line_start(_, 0, "...") :- !.
line_start([C|Cs], N, [C|Ds]) :-
    N1 is N-1,
    line_start(Cs, N1, Ds).

% Each index entry in Label0 stays in Label as text only, and an
% entry-only copy of it goes to Idx.
item_label_idx(Label0, Label, Idx) :-
    item_label_idx_(Label0, Label, Idx, []).

item_label_idx_([], [], Idx, Idx) :- !.
item_label_idx_([X|Xs], [Y|Ys], Idx, Idx0) :- !,
    item_label_idx_(X, Y, Idx, Idx1),
    item_label_idx_(Xs, Ys, Idx1, Idx0).
item_label_idx_(idx_env(Mode, Type, IdxLabel, Ref, Body), Y, Idx, Idx0) :-
    \+ Mode = use_noidx,
    !,
    Y = idx_env(use_noidx, Type, IdxLabel, Ref, Body),
    Idx = [idx_env(Mode, Type, IdxLabel, Ref, [])|Idx0].
item_label_idx_(X, X, Idx, Idx).

rewrite_cmd(L0, DocSt, R) :-
    L0 = section_env(SecProps, SectLabel, TitleR, Body),
    section_select_prop(subfile(SubName), SecProps, PrevSecProps),
    !,
    DocR = section_env([file_top_section|PrevSecProps], SectLabel, TitleR, Body),
    write_as_subfile(SubName, DocR, DocSt, SubBase),
    R = component_link(SubBase).
rewrite_cmd(component_link(Base), DocSt, L) :- !,
    % Note: this translation is just for the texinfo backend
    % (for the other backends, doctree_scan_refs has already made its work)
    docst_backend(DocSt, Backend),
    absfile_for_subtarget(Base, Backend, cr, F),
    % TODO: hack, remove the path since we live in the same directory
    path_basename(F, FName),
    component_depth(Base, Depth),
    L = backend_include_component(FName, Depth).
% ... (shared commands) ...
rewrite_cmd(version(""), DocSt,  R) :- !,
    % TODO: Allow different views of the version
    ( docst_gdata_query(DocSt, main_globalvers(GlobalVers)) ->
        version_numstr(GlobalVers, Str),
        R = string_esc(Str)
    ; R = string_esc("<version>")
    ).
rewrite_cmd(math(X), _DocSt,  R) :- !,
    fmt_to_latex(X, X1),
    R = mathenv(X1).
rewrite_cmd(env_('displaymath', X), DocSt,  R) :- !,
    doctree_to_rawtext(X, DocSt, X1),
    fmt_to_latex(X1, X2),
    R = mathenv(display, X2).
rewrite_cmd(defmathcmd(Cmd,N,Def), _DocSt,  R) :- !,
    fmt_to_latex(Cmd, Cmd1),
    fmt_to_latex(N, N1),
    fmt_to_latex(Def, Def1),
    R = defmathcmd_(Cmd1, N1, Def1).
rewrite_cmd(defmathcmd(Cmd,Def), _DocSt,  R) :- !,
    R = defmathcmd(Cmd, "0", Def).
rewrite_cmd(image(F), _DocSt, R) :- !, R = image_auto(F, []).
rewrite_cmd(image(F,X,Y), _DocSt, R) :- !, R = image_auto(F, [X,Y]).
rewrite_cmd(image(F,X,Y,C), _DocSt, R) :- !, R = image_auto(F, [X,Y,C]).
rewrite_cmd(idx_env(Mode, Type, IdxLabel, Ref, Body), DocSt, R) :-
    !,
    fmt_idx_env(Mode, Type, IdxLabel, Ref, Body, DocSt, R).
rewrite_cmd(defauthor(IdxLabel, Name, Text), DocSt, R) :- !,
    % TODO: merge with idx_env or defpred?
    Mode = def, Type = author, Ref = Name, Body = Text,
    fmt_idx_env(Mode, Type, IdxLabel, Ref, Body, DocSt, R).
rewrite_cmd(show_toc(TOCKind), DocSt, R) :- !,
    R = ~fmt_toc(TOCKind, DocSt).
rewrite_cmd(show_biblio, DocSt, R) :- !,
    ( docst_mvar_get(DocSt, biblio_doctree, RefsR0) ->
        ( RefsR0 = [] ->
            % TODO: Generalize for other sections?
            R = string_esc("(this section is empty)")
        ; R = env_('description', RefsR0)
        )
    ; % No bibliography yet. This happens when a doctree is
      % written before the bibliography is resolved.
      R = string_esc("[ERROR - NO BIBLIOGRAPHY]")
    ).
rewrite_cmd(show_index(IdxName), DocSt, R) :- !,
    docst_backend(DocSt, Backend),
    ( Backend = html ->
        % format the index ourselves
        fmt_index(IdxName, DocSt, R)
    ; % let the backend print the index
      R = backend_printindex(IdxName)
    ).
rewrite_cmd(idx_cite(Cs), DocSt, R) :- !,
    fmt_idx_cite(Cs, DocSt, R).
rewrite_cmd(ref(Ref), DocSt, R) :- !,
    fmt_ref(Ref, DocSt, R).
% TODO: include here general shared internal commands
% (@br is rendered per backend; a table row's own @br never gets this
% far, it is consumed earlier by table_group_rows/2. It is deliberately
% not mapped to the linebreak icmd: linebreak is also emitted
% internally in places that are in vertical mode, where texinfo's @*
% would be an error.)
rewrite_cmd('&'(_), _DocSt, R) :- !, R = raw("&"). % stray @& outside a table
% A block-placing command that place_blocks/4 did not fill in: either
% this document has no such block, or it asked for it more than once.
rewrite_cmd(X, _DocSt, R) :- placing_cmd(X, _), !, R = [].
% A stray @column has no columns to open (columns_group/3 consumes the
% ones that do), so it can only be a mistake.
rewrite_cmd(column(_), _DocSt, R) :- !,
    autodoc_message(warning,
      "Ignoring @column outside @begin{columns}", []),
    R = [].
% Not in the text of a plain file, where preproc_doctree/2 (in
% autodoc.pl) takes these out
rewrite_cmd(Cmd, _DocSt, R) :- plain_doc_cmd(Cmd, Id, _, Name), !,
    autodoc_message(warning,
      "Ignoring ~w, which declares the ~w only in a .md or .lpdoc file",
      [Name, Id]),
    R = [].
rewrite_cmd(env_(Size, X), _DocSt, R) :- font_size(Size), !,
    R = fontsize(Size, block, X).
rewrite_cmd(Command, _DocSt, R) :-
    functor(Command, Size, 1), font_size(Size), !,
    arg(1, Command, X),
    R = fontsize(Size, inline, X).
rewrite_cmd(string_esc(X), DocSt, R) :- !,
    R = raw_string(X2),
    escape_string(normal, X, DocSt, X2).
rewrite_cmd(string_verb(X), DocSt, R) :- !,
    R = raw_string(X2),
    escape_string(verb, X, DocSt, X2).
% .......... (commands defined in a doc_module) ..........
rewrite_cmd(Cmd, _DocSt, R) :-
    functor(Cmd, F, A),
    functor(Cmd2, F, A),
    doc_cmd_type(Cmd2), % (defined externally?)
    !,
    doc_cmd_rw(Cmd, R).
% .......... (backend definition of commands) ..........
rewrite_cmd(X, DocSt, L) :-
    docst_backend(DocSt, Backend),
    autodoc_rw_command_hook(Backend, DocSt, X, L).

rewrite_cmd_args([], [], _, []).
rewrite_cmd_args([T|Ts], [X|Xs], DocSt, [Y|Ys]) :-
    ( T = d -> rewrite_command(X, DocSt, Y)
    ; Y = X
    ),
    rewrite_cmd_args(Ts, Xs, DocSt, Ys).

rewrite_commands([], _DocSt, []).
rewrite_commands([X|Xs], DocSt, [Y|Ys]) :-
    rewrite_command(X, DocSt, Y),
    rewrite_commands(Xs, DocSt, Ys).

:- multifile autodoc_rw_command_hook/4. 

write_as_subfile(SubSuffix, DocR0, DocSt, SubName) :-
    docst_new_sub(DocSt, SubSuffix, DocSt1),
    ( insert_show_toc(DocR0, DocSt1, DocR) -> % TODO: move to doctree_prepare_...?
        true
    ; throw(error(wrong_arg(1,DocR0), insert_show_toc/3))
    ),
    %
    docst_backend(DocSt1, Backend),
    docst_currmod(DocSt1, SubName),
    absfile_for_subtarget(SubName, Backend, cr, SubFile),
    note_written_subfile(SubFile),
    % TODO: close file on exception
    open(SubFile, write, SubOS),
    doctree_prepare_docst_translate_and_write(DocR, DocSt1, SubOS),
    close(SubOS).

% ---------------------------------------------------------------------------

% An itemized list with items with labels, and its items in texinfo (see
% env_('itemize', _) above), looked for in its doctree but not in the
% commands in it (e.g., the lists nested in it)
has_itemlabel(itemlabel(_)) :- !.
has_itemlabel([X|Xs]) :-
    ( has_itemlabel(X) -> true ; has_itemlabel(Xs) ).

% (the blank after the label of an item is dropped, as it is after @item)
texinfo_labeled_items([], []) :- !.
texinfo_labeled_items([X|Xs0], [Y|Ys]) :- !,
    ( X = itemlabel(_), Xs0 = [string_esc(B)|Xs], blank_codes(B) -> true
    ; Xs = Xs0
    ),
    texinfo_labeled_items(X, Y),
    texinfo_labeled_items(Xs, Ys).
texinfo_labeled_items(item(S), R) :- !,
    R = [infocmd("set", raw("lpdocmark @bullet{}")), item(S)].
texinfo_labeled_items(itemlabel(L), R) :- !,
    ( doctree_is_empty(L) -> Info = []
    ; Info = [raw("@inlinefmt{info,"), L, raw(" }")]
    ),
    R = [infocmd("set", [raw("lpdocmark "), L]),
         raw_fc, raw("@item "), Info].
texinfo_labeled_items(X, X).

blank_codes(Cs) :- Cs = [_|_], \+ ( member(C, Cs), C > 0' ).

% Replace all 'item' by 'item_num' (for use in enumerations)
% TODO: This should not be necessary if we had some context information
item_to_item_num([], _, []).
item_to_item_num([A|As], DocSt, [B|Bs]) :-
    item_to_item_num(A, DocSt, B),
    item_to_item_num(As, DocSt, Bs).
item_to_item_num(item(S0), DocSt, B) :- !,
    B = item_num(S),
    doctree_to_rawtext(S0, DocSt, S).
item_to_item_num(A, _, A).

:- pred man_list_body(Env, Body0, DocSt, Body) # "@var{Body} is the
   body @var{Body0} of the list environment @var{Env} as the man
   backend writes it: flat, without the paragraph breaks and blanks
   before its items, after their marks and at its end, and, in an
   enumeration, with its items numbered.".

man_list_body(enumerate, Body0, DocSt, Body) :- !,
    man_list_items(Body0, Body1),
    item_to_item_num(Body1, DocSt, Body2),
    man_number_items(Body2, 1, Body).
man_list_body(Env, Body0, _DocSt, Body) :-
    ( Env = itemize ; Env = description ), !,
    man_list_items(Body0, Body).

:- pred man_list_items(Body0, Body) # "@var{Body} is the body of a
   list @var{Body0}, flat and without the breaks around its items (see
   @pred{man_drop_breaks/2}).".

man_list_items(Body0, Body) :-
    doctree_flat(Body0, Body1, []),
    man_drop_breaks(Body1, Body).

:- export(doctree_flat/3).
:- pred doctree_flat(X, Ys, Zs) # "@var{Ys} (ending in @var{Zs}) is
   the sequence of the doctrees in the (nested) lists @var{X}.".

doctree_flat(X, Ys, Zs) :- var(X), !, Ys = [X|Zs].
doctree_flat([], Ys, Ys) :- !.
doctree_flat([X|Xs], Ys, Zs) :- !,
    doctree_flat(X, Ys, Ys1),
    doctree_flat(Xs, Ys1, Zs).
doctree_flat(X, [X|Zs], Zs).

:- pred man_drop_breaks(Xs0, Xs) # "@var{Xs} is @var{Xs0} without
   the breaks (see @pred{man_break/1}) before an item or at its end,
   nor the blanks after the mark of an item.".

man_drop_breaks([], []).
man_drop_breaks([X|Xs0], Ys) :-
    man_item_mark(X), !,
    man_drop_lead_blanks(Xs0, Xs1),
    Ys = [X|Ys0],
    man_drop_breaks(Xs1, Ys0).
man_drop_breaks([X|Xs0], Ys) :-
    man_break(X),
    man_breaks_then_item(Xs0), !,
    man_drop_breaks(Xs0, Ys).
man_drop_breaks([X|Xs0], [X|Ys]) :-
    man_drop_breaks(Xs0, Ys).

:- pred man_breaks_then_item(Xs) # "@var{Xs} has only breaks before
   its first item, or before its end.".

man_breaks_then_item([]).
man_breaks_then_item([X|Xs]) :-
    ( man_item_mark(X) -> true
    ; man_break(X), man_breaks_then_item(Xs)
    ).

:- pred man_item_mark(X) # "@var{X} starts an item.".

man_item_mark(item(_)).
man_item_mark(item_num(_)).
man_item_mark(itemlabel(_)).

:- pred man_break(X) # "@var{X} is a paragraph break or blank text.".

man_break(X) :- X == p("").
man_break(string_esc(Cs)) :- ( Cs = [] ; blank_codes(Cs) ), !.

:- pred man_drop_lead_blanks(Xs0, Xs) # "@var{Xs} is @var{Xs0}
   without the blanks it starts with.".

man_drop_lead_blanks([string_esc(Cs0)|Xs0], Xs) :- !,
    drop_lead_blanks(Cs0, Cs),
    ( Cs = [] -> man_drop_lead_blanks(Xs0, Xs)
    ; Xs = [string_esc(Cs)|Xs0]
    ).
man_drop_lead_blanks(Xs, Xs).

:- pred drop_lead_blanks(Cs0, Cs) # "@var{Cs} is the text @var{Cs0}
   without the blanks it starts with.".

drop_lead_blanks([C|Cs0], Cs) :- C =< 0' , !, drop_lead_blanks(Cs0, Cs).
drop_lead_blanks(Cs, Cs).

:- pred man_number_items(Xs0, N, Xs) # "@var{Xs} is @var{Xs0} with
   its items without a number numbered from @var{N}.".

man_number_items([], _, []).
man_number_items([item_num(S0)|Xs0], N, [item_num(S)|Xs]) :- !,
    ( S0 = "" -> number_codes(N, S) ; S = S0 ),
    N1 is N+1,
    man_number_items(Xs0, N1, Xs).
man_number_items([X|Xs0], N, [X|Xs]) :-
    man_number_items(Xs0, N, Xs).

% ---------------------------------------------------------------------------
% Table row/cell grouping (see rewrite_command_/3 for env_('table', _)).

table_group_rows(Body0, Rows) :-
    table_drop_pbreaks(Body0, Body1),
    table_split_on(Body1, br([]), Segments0),
    table_drop_trailing_empty(Segments0, Segments1),
    table_drop_empty_segs(Segments1, Segments),
    table_classify_rows(Segments, Rows).

table_drop_pbreaks([], []).
table_drop_pbreaks([X|Xs], Ys) :- X == p(""), !, table_drop_pbreaks(Xs, Ys).
table_drop_pbreaks([X|Xs], [X|Ys]) :- table_drop_pbreaks(Xs, Ys).

% Drop one legitimate trailing empty segment (a proper "... @br" right
% before @end{table}); a forgotten trailing @br is fine (the last
% segment is then the last row's content, and is kept as-is).
table_drop_trailing_empty(Segments0, Segments) :-
    append(Init, [Last], Segments0), Last == [], !,
    Segments = Init.
table_drop_trailing_empty(Segments, Segments).

% Ignore any other empty segment (e.g. a stray doubled @br).
table_drop_empty_segs([], []).
table_drop_empty_segs([Seg|Segs], Segs2) :- Seg == [], !, table_drop_empty_segs(Segs, Segs2).
table_drop_empty_segs([Seg|Segs], [Seg|Segs2]) :- table_drop_empty_segs(Segs, Segs2).

% Split Xs into segments separated by (and not containing) Marker.
table_split_on(Xs, Marker, Segments) :-
    table_split_on_(Xs, Marker, [], Segments).

table_split_on_([], _Marker, Acc, [Seg]) :- reverse(Acc, Seg).
table_split_on_([X|Xs], Marker, Acc, Segments) :-
    ( X == Marker ->
        reverse(Acc, Seg),
        Segments = [Seg|Segments1],
        table_split_on_(Xs, Marker, [], Segments1)
    ; table_split_on_(Xs, Marker, [X|Acc], Segments)
    ).

table_classify_rows([], []).
table_classify_rows([Seg0|Segs], [Row|Rows]) :-
    table_trim(Seg0, Seg), % e.g. the newline after "@begin{table}", before @hrow
    table_classify_row(Seg, Row),
    table_classify_rows(Segs, Rows).

table_classify_row([hrow([])|Rest], hrow(Cells)) :- !,
    table_split_on(Rest, '&'([]), CellSegs0),
    table_trim_each(CellSegs0, CellSegs),
    table_wrap_cells(CellSegs, hcell, Cells).
table_classify_row(Segment, row(Cells)) :-
    table_split_on(Segment, '&'([]), CellSegs0),
    table_trim_each(CellSegs0, CellSegs),
    table_wrap_cells(CellSegs, cell, Cells).

% A cell segment already headed by an explicit cell-family command (an
% alignment override, e.g. @cellr{...}) is left as-is; a bare segment
% gets the row's default (cell, or hcell inside a header row).
table_wrap_cells([], _DefCmd, []).
table_wrap_cells([[X]|Segs], DefCmd, [X|Cells]) :- table_explicit_cell(X), !,
    table_wrap_cells(Segs, DefCmd, Cells).
table_wrap_cells([Seg|Segs], DefCmd, [Cell|Cells]) :-
    Cell =.. [DefCmd, Seg],
    table_wrap_cells(Segs, DefCmd, Cells).

table_explicit_cell(cell(_)).
table_explicit_cell(hcell(_)).
table_explicit_cell(cellc(_)).
table_explicit_cell(cellr(_)).
table_explicit_cell(hcellc(_)).
table_explicit_cell(hcellr(_)).

% ---------------------------------------------------------------------------
% Grouping the body of a @begin{columns} environment.

columns_group(Body0, Widths, Cols) :-
    table_drop_pbreaks(Body0, Body1),
    columns_split(Body1, Segs),
    columns_widths(Segs, Widths),
    columns_wrap(Segs, Widths, Cols).

% Split the body into seg(Width, Contents) at each @column. Anything
% before the first one is taken as a column that was written without a
% width, so that @column also works as a separator between two columns
% (as @& does in tables) and not only as an opener; blank space there
% -- the newline after "@begin{columns}" -- is not a column.
columns_split(Xs, Segs) :- columns_split_(Xs, none, [], Segs).

columns_split_([], W0, Acc, Segs) :-
    columns_seg(W0, Acc, Segs, []).
columns_split_([X|Xs], W0, Acc, Segs) :-
    ( X = column(W1) ->
        columns_seg(W0, Acc, Segs, Segs1),
        columns_split_(Xs, W1, [], Segs1)
    ; columns_split_(Xs, W0, [X|Acc], Segs)
    ).

columns_seg(W0, Acc, Segs, Segs0) :-
    reverse(Acc, Seg0),
    table_trim(Seg0, Seg),
    ( W0 == none, Seg == [] -> % only blanks ahead of the first @column
        Segs = Segs0
    ; Segs = [seg(W0, Seg)|Segs0]
    ).

% Resolve the width of every column, as an integer percentage. Those
% written @column{N} take their N; the rest share out what is left, so
% that the usual case -- no widths at all -- gives equal columns.
columns_widths(Segs, Widths) :-
    columns_asked(Segs, Asked),
    columns_tally(Asked, Sum, Free),
    ( Sum > 100 ->
        autodoc_message(warning,
          "@column widths in this @begin{columns} add up to ~w%", [Sum])
    ; true
    ),
    ( Free =:= 0 -> Share = 0
    ; Left is 100 - Sum,
      ( Left =< 0 -> Share = 0 % nothing left for the columns without a width
      ; Share is Left // Free
      )
    ),
    columns_fill(Asked, Share, Widths).

columns_asked([], []).
columns_asked([seg(W0, _)|Segs], [W|Ws]) :-
    columns_percent(W0, W),
    columns_asked(Segs, Ws).

% "30", " 30 " and "30%" all mean 30; anything else is not a width.
columns_percent(none, none) :- !.
columns_percent(W0, W) :-
    table_trim_codes(W0, W1),
    ( append(W2, "%", W1) -> W3 = W2 ; W3 = W1 ),
    table_trim_codes(W3, W4),
    ( W4 == [] -> W = none
    ; catch(number_codes(N, W4), _, fail), number(N), N >= 0, N =< 100 ->
        W is integer(N)
    ; autodoc_message(warning,
        "Ignoring @column width ~s (expected a percentage, e.g. @column{30})",
        [W0]),
      W = none
    ).

columns_tally([], 0, 0).
columns_tally([W|Ws], Sum, Free) :-
    columns_tally(Ws, Sum0, Free0),
    ( W == none -> Sum = Sum0, Free is Free0 + 1
    ; Sum is Sum0 + W, Free = Free0
    ).

columns_fill([], _Share, []).
columns_fill([W0|Ws0], Share, [W|Ws]) :-
    ( W0 == none -> W = Share ; W = W0 ),
    columns_fill(Ws0, Share, Ws).

columns_wrap([], [], []).
columns_wrap([seg(_, Seg)|Segs], [W|Ws], [col(W, Seg)|Cols]) :-
    columns_wrap(Segs, Ws, Cols).

% Trim blanks off both ends of a plain code list (table_trim/2 works on
% doctree tokens, this one on the raw string of a command argument).
table_trim_codes(Cs0, Cs) :-
    table_trim_codes_(Cs0, Cs1),
    reverse(Cs1, Rs1),
    table_trim_codes_(Rs1, Rs),
    reverse(Rs, Cs).

table_trim_codes_([C|Cs], Ds) :- table_blank_code(C), !, table_trim_codes_(Cs, Ds).
table_trim_codes_(Cs, Cs).

% The blocks of a module's documentation that lpdoc generates, and the
% command that places each one.
:- export(placing_cmd/2).
placing_cmd(interface(_), interface).
placing_cmd(imports(_),   imports).
placing_cmd(toc(_),       toc).
placing_cmd(appendix(_),  appendix).
placing_cmd(ack(_),       ack).
placing_cmd(bugs(_),      bugs).
placing_cmd(changelog(_), changelog).

% ---------------------------------------------------------------------------
% Overlays (@only, @uncover, @alt)

:- export(overlay_steps/2).
:- pred overlay_steps(Spec, Ranges) # "@var{Ranges} are the reveal
   steps of the overlay specification @var{Spec}, written as in
   beamer: e.g., @tt{2}, @tt{2-}, @tt{-3}, @tt{2-4}, or @tt{1,3-4}
   (step 1 is what a slide shows first). Each range is
   @tt{r(}@var{Lo}@tt{,}@var{Hi}@tt{)}, where @var{Hi} is @tt{inf} if
   it is open. Fails if @var{Spec} is not one.".

overlay_steps(Spec, Ranges) :-
    ov_ranges(Ranges, Spec, []),
    !.

ov_ranges([R|Rs]) -->
    ov_blanks, ov_range(R), ov_blanks,
    ( "," -> ov_ranges(Rs) ; { Rs = [] } ).

ov_range(r(Lo, Hi)) --> ov_num(Lo), ov_blanks, "-", !, ov_blanks,
    ( ov_num(Hi0) -> { Hi = Hi0 } ; { Hi = inf } ).
ov_range(r(1, Hi)) --> "-", !, ov_blanks, ov_num(Hi).
ov_range(r(N, N)) --> ov_num(N).

ov_num(N) --> ov_digits(Ds), { Ds = [_|_], number_codes(N, Ds) }.

ov_digits([D|Ds]) --> [D], { D >= 0'0, D =< 0'9 }, !, ov_digits(Ds).
ov_digits([]) --> [].

ov_blanks --> " ", !, ov_blanks.
ov_blanks --> [].

ov_visible(Ranges, N) :-
    member(r(Lo, Hi), Ranges),
    N >= Lo,
    ( Hi = inf -> true ; N =< Hi ),
    !.

% The last step that Ranges mention
ov_last([], 1).
ov_last([r(Lo, Hi)|Rs], Last) :-
    ov_last(Rs, Last0),
    ( Hi = inf -> M = Lo ; M = Hi ),
    Last is max(M, Last0).

% A section has overlays in its own text (not in its subsections)
has_overlays(X) :- var(X), !, fail.
has_overlays([X|Xs]) :- !, ( has_overlays(X) -> true ; has_overlays(Xs) ).
has_overlays(section_env(_, _, _, _)) :- !, fail.
has_overlays(only(_, _)) :- !.
has_overlays(uncover(_, _)) :- !.
has_overlays(alt(_, _, _)) :- !.
has_overlays(X) :- compound(X), X =.. [_|As], has_overlays(As).

% The last reveal step of the text of a section: one more than its
% @pause commands, or the last one that its overlays mention, if later
last_step(X, Last) :-
    steps_info(X, 0, NPauses, 1, Last0),
    Last is max(NPauses + 1, Last0).

steps_info(X, P, P, L, L) :- var(X), !.
steps_info([X|Xs], P0, P, L0, L) :- !,
    steps_info(X, P0, P1, L0, L1),
    steps_info(Xs, P1, P, L1, L).
steps_info(section_env(_, _, _, _), P, P, L, L) :- !.
steps_info(pause(_), P0, P, L, L) :- !, P is P0 + 1.
steps_info(X, P0, P, L0, L) :-
    overlay_cmd(X, Spec, Args), !,
    ( overlay_steps(Spec, Ranges) ->
        ov_last(Ranges, M), L1 is max(L0, M)
    ; L1 = L0
    ),
    steps_info(Args, P0, P, L1, L).
steps_info(X, P0, P, L0, L) :- compound(X), !,
    X =.. [_|As],
    steps_info(As, P0, P, L0, L).
steps_info(_, P, P, L, L).

overlay_cmd(only(Spec, X), Spec, [X]).
overlay_cmd(uncover(Spec, X), Spec, [X]).
overlay_cmd(alt(Spec, X, Y), Spec, [X, Y]).

% Each overlay of a section replaced by what it shows at step Last (all
% of it if its specification is not one, with a warning)
static_overlays(X, _, X) :- var(X), !.
static_overlays([X|Xs], Last, [Y|Ys]) :- !,
    static_overlays(X, Last, Y),
    static_overlays(Xs, Last, Ys).
static_overlays(section_env(P, Lb, T, B), _, section_env(P, Lb, T, B)) :- !.
static_overlays(X, Last, Y) :-
    overlay_cmd(X, Spec, _), !,
    ( overlay_steps(Spec, Ranges) -> true
    ; overlay_spec_warning(Spec), Ranges = [r(1, inf)]
    ),
    ( ov_visible(Ranges, Last) -> Shown = yes ; Shown = no ),
    static_overlay(X, Shown, Y0),
    static_overlays(Y0, Last, Y).
static_overlays(X, Last, Y) :- compound(X), !,
    X =.. [F|As],
    static_overlays(As, Last, Bs),
    Y =.. [F|Bs].
static_overlays(X, _, X).

static_overlay(only(_, X), yes, X).
static_overlay(only(_, _), no, []).
static_overlay(uncover(_, X), yes, X).
static_overlay(uncover(_, _), no, []).
static_overlay(alt(_, X, _), yes, X).
static_overlay(alt(_, _, Y), no, Y).

:- export(overlay_spec_warning/1).
overlay_spec_warning(Spec) :-
    autodoc_message(warning,
      "Ignoring invalid overlay specification ~s (e.g., 2, 2-, -3, 2-4, or "||
      "1,3-4); the text is always shown", [Spec]).

% ---------------------------------------------------------------------------
% The shape of slides (@slides{W:H})

:- export(slide_ratio/3).
:- pred slide_ratio(Spec, W, H) # "@var{W}:@var{H} is the ratio of
   width to height @var{Spec}, the argument of @tt{@@slides}: e.g.,
   @tt{4:3}, @tt{16:9}, or @tt{16:10}, with numbers greater than zero,
   which may have decimals. Fails if @var{Spec} is not one.".

slide_ratio(Spec, W, H) :-
    sr_ratio(W, H, Spec, []),
    !.

sr_ratio(W, H) -->
    ov_blanks, sr_num(W), ov_blanks, ":", ov_blanks, sr_num(H), ov_blanks.

sr_num(N) --> ov_digits(Is), { Is = [_|_] }, sr_decimals(Ds),
    { append(Is, Ds, Cs), number_codes(N, Cs), N > 0 }.

sr_decimals([0'.|Ds]) --> ".", ov_digits(Ds), { Ds = [_|_] }, !.
sr_decimals([]) --> [].

:- export(slide_ratio_warning/1).
slide_ratio_warning(Spec) :-
    autodoc_message(warning,
      "Ignoring invalid slide ratio ~s (e.g., 4:3, 16:9, or 16:10); "||
      "the slides keep their usual shape", [Spec]).

% Verbatim body of an @begin{html} environment, kept unescaped.
raw_html_body(X, R) :- ( X = [] ; X = [_|_] ), !, raw_html_body_(X, R).
raw_html_body(string_verb(S), R) :- !, R = raw_string(S).
raw_html_body(X, X).

raw_html_body_([], []).
raw_html_body_([X|Xs], [Y|Ys]) :-
    raw_html_body(X, Y),
    raw_html_body_(Xs, Ys).

% Drop leading/trailing whitespace-only text tokens (e.g. the newline
% that naturally falls between "@begin{table}" and "@hrow", or between
% "@br" and the next row/cell) -- without this, such a token would
% throw off the [hrow([])|Rest] header check above, or an explicit
% cell-family command's single-element check.
table_trim_each([], []).
table_trim_each([Seg0|Segs0], [Seg|Segs]) :-
    table_trim(Seg0, Seg),
    table_trim_each(Segs0, Segs).

table_trim(Xs0, Xs) :-
    table_trim_leading(Xs0, Xs1),
    reverse(Xs1, Rs1),
    table_trim_leading(Rs1, Rs),
    reverse(Rs, Xs).

table_trim_leading([X|Xs], Ys) :- table_ws_token(X), !, table_trim_leading(Xs, Ys).
table_trim_leading(Xs, Xs).

table_ws_token(string_esc(Codes)) :- table_all_blank(Codes).
table_ws_token(string_verb(Codes)) :- table_all_blank(Codes).

table_all_blank([]).
table_all_blank([C|Cs]) :- table_blank_code(C), table_all_blank(Cs).

table_blank_code(0' ).
table_blank_code(0'\t).
table_blank_code(0'\n).

% ---------------------------------------------------------------------------

:- export(escape_string/4).
:- pred escape_string/4 => atom * string * docstate * string

   # "Escapes needed characters in input string as needed for the
      target format.".

% Modes for escaping: 
%   normal: a normal string
%   verb: a verbatim string 

escape_string(InputType, NS, DocSt, VS) :-
    docst_backend(DocSt, Backend),
    ( autodoc_escape_string_hook(Backend, InputType, NS, DocSt, VS) ->
        true
    ; VS = NS % TODO: wrong! define escape_string for all backends
    ).

:- multifile autodoc_escape_string_hook/5.

% ---------------------------------------------------------------------------

:- doc(subsection, "_Writing doctokens").

:- pred doctokens_write(X, DocSt, OS) : doctokens * docstate * stream
    # "Write doctokens to the @var{OS} stream".

% Internal state of the algorithm:
%
%   NL=nl:   The previous character was a new line
%   NL=nonl: The previous character was not a new line
%   NL=nl_eat_blank: 
%          The previous character was a new line but was not
%          written. Space after it are moved before the new line.
%          (useful for writing 'info' files)

% TODO: Refine usage of special raw_nleb, raw_fc commands
%       (e.g. not necessary for all backend)

doctokens_write(X2, DocSt, OS) :-
    doctokens_write_(X2, nonl, NL, DocSt, OS),
    ( NL = nl_eat_blank ->
        format(OS, "\n", [])
    ; true
    ).

doctokens_write_(A, NL, NL, _DocSt, _OS) :- var(A), !.
doctokens_write_(A, NL, NNL, DocSt, OS) :- ( A = [] ; A = [_|_] ), !,
    doctokens_write_list(A, NL, NNL, DocSt, OS). 
doctokens_write_(nop, NL, NL, _DocSt, _OS) :- !.
% (In nl_eat_blank state)
doctokens_write_(raw_string(" "), nl_eat_blank, nl_eat_blank, _DocSt, OS) :- !,
    format(OS, " ", []).
% (eating more than one blank was worse than expected --JF)
%doctokens_write_(raw_string(""), NL, NL, _DocSt, _OS) :- !.
%doctokens_write_(raw_string(" "||Rest), nl_eat_blank, NNL, DocSt, OS) :- !,
%       format(OS, " ", []),
%       doctokens_write_(raw_string(Rest), nonl, NNL, DocSt, OS).
doctokens_write_(A, nl_eat_blank, NL, DocSt, OS) :- !,
    format(OS, "~n", []),
    doctokens_write_(A, nl, NL, DocSt, OS).
% (Not in nl_eat_blank state)
%doctokens_write_(raw(String), _NL, nonl, _DocSt, _OS) :- var(String), !,
%       % TODO: Why? only in XML backend
%       true.
doctokens_write_(raw(String), _NL, nonl, _DocSt, OS) :- nonvar(String), !,
    format(OS, "~s", [String]).
doctokens_write_(raw_fc, nl, nl, _DocSt, _OS) :- !.
doctokens_write_(raw_fc, nonl, nl, _DocSt, OS) :- !,
    format(OS, "~n", []).
doctokens_write_(raw_fc_end(_), nl, nl, _DocSt, _OS) :- !.
doctokens_write_(raw_fc_end(S), nonl, nl, _DocSt, OS) :- !,
    format(OS, "~s~n", [S]).
doctokens_write_(raw_nl, _, nl, _DocSt, OS) :- !,
    format(OS, "~n", []).
doctokens_write_(raw_nleb, _, nl_eat_blank, _DocSt, _OS) :- !.
doctokens_write_(raw_string(String), _NL, NL, _DocSt, OS) :- !,
    % detect if there was a newline
    ( append(_, "\n", String) ->
        NL = nl
    ; NL = nonl
    ),
    format(OS, "~s", [String]).
doctokens_write_(A, NL, _, _, _) :-
    throw(error(domain_error, doctokens_write_/5-env(['A'=A, 'NL'=NL]))).

doctokens_write_list([], NL, NL, _DocSt, _OS) :- !.
doctokens_write_list([R|Rs], NL0, NL, DocSt, OS) :-
    doctokens_write_(R, NL0, NL1, DocSt, OS),
    doctokens_write_list(Rs, NL1, NL, DocSt, OS).

%% ---------------------------------------------------------------------------

% TODO: this contains some hardwired cases, can it be improved? --JF
remove_first_nl([string_esc(" ")|Xs0], Xs) :- !,
    remove_first_nl(Xs0, Xs).
remove_first_nl([string_verb(S0)|Xs], [string_verb(S)|Xs]) :- !,
    remove_first_nl_str(S0, S).

remove_first_nl_str(" "||S0, S) :- !, remove_first_nl_str(S0, S).
remove_first_nl_str("\n"||S0, S) :- !, S = S0.

% ===========================================================================

:- doc(section, "Versions and Operations on Versions").

:- export(is_version/1).
is_version(Version) :- nonvar(Version), Version \== [].

% A version is version(Major*Minor+Patch, Date) or
% version(Major*Minor+Patch, Date, Time), where Date is Year/Month/Day,
% unreleased(Desc) (a version not released yet, Desc the description
% of its source commit, if known) or commit(Desc) (a version without
% release date, built from the commit Desc), and Time is [] or
% Hour:Minute*Second+Zone.

:- export(version_patch/2).
version_patch(Version, Patch) :-
    ( Version = version(_*_+Patch0, _)
    ; Version = version(_*_+Patch0, _, _)
    ),
    !,
    Patch = Patch0.

:- export(version_date/2).
version_date(Version, Date) :-
    ( Version = version(_, Date0)
    ; Version = version(_, Date0, _)
    ),
    !,
    Date = Date0.

:- export(version_numstr/2).
:- pred version_numstr(Version, Str) # "Obtain the string @var{Str}
   representation of version @var{Version} (except date)".

version_numstr(Version, Str) :-
    ( Version = version(Ver*Sub+Patch, _)
    ; Version = version(Ver*Sub+Patch, _, _)
    ),
    !,
    ( Patch = 0 ->
        format_to_string("~w.~w", [Ver, Sub], Str)
    ; format_to_string("~w.~w#~w", [Ver, Sub, Patch], Str)
    ).

:- export(version_string/2).  
:- pred version_string(Version, Str) # "Obtain the string @var{Str}
   representation of version @var{Version} (including date)".

version_string(Version, Str) :-
    ( Version = version(_, Date), Time = []
    ; Version = version(_, Date, Time)
    ),
    !,
    % Format version number
    version_numstr(Version, Sv),
    % Format date/time
    ( Date = unreleased(Desc) ->
        ( var(Desc) -> Sd = "(unreleased)"
        ; format_to_string("(unreleased, ~w)", [Desc], Sd)
        )
    ; Date = commit(Desc) ->
        format_to_string("(~w)", [Desc], Sd)
    ; Time = [] ->
        format_to_string("(~w)", [Date], Sd)
    ; Time = H:M*S+Z ->
        format_to_string("(~w, ~w:~w:~w ~w)", [Date, H, M, S, Z], Sd)
    ; throw(error(unknown_time(Time), version_string/2))
    ),
    list_concat([Sv, " ", Sd], Str).
version_string(Version, Str) :-
    autodoc_message(warning, "Unrecognized version format '~w'", [Version]),
    Str = "".

:- export(parse_changelog_version/3).
% "[Version] - Date" for changelog entries
parse_changelog_version(Vers) -->
    "[", parse_nat(Major), ".", parse_nat(Minor), ".", parse_nat(Patch), "]",
    spaces_or_tabs,
    "-",
    spaces_or_tabs,
    parse_changelog_date(Date),
    spaces_or_tabs,
    !,
    { Vers = version(Major*Minor+Patch,Date,[]) }.

% "Unreleased" is the date of the section of the next version (filled
% with the commit description, if known, by the caller)
parse_changelog_date(Date) -->
    parse_nat(Year), "-", parse_nat(Month), "-", parse_nat(Day), !,
    { Date = Year/Month/Day }.
parse_changelog_date(Date) -->
    "Unreleased",
    { Date = unreleased(_) }.

parse_nat(Num) -->
    digits(Ds),
    { number_codes(Num, 10, Ds) }.

digits([C|Cs]) --> digit(C), !, digits(Cs).
digits([]) --> [].

digit(C) --> [C], { digit_p(C) }.

digit_p(C) :- C >= 0'0, C =< 0'9.

% ===========================================================================

:- doc(section, "Common Formatting Operations").

% ---------------------------------------------------------------------------

:- doc(subsection, "_Formatting Cites and References").

% TODO: it may be different for other backends that resolve cites
%   themselves (e.g., latex)

:- pred fmt_idx_cite(Cs, DocSt, R) 
# "Add @tt{idx_env/5} for each bibliographical citation in @var{Cs}".
fmt_idx_cite(Cs, DocSt, R) :-
    R1 = ~cite_idxs(Cs, DocSt),
    R = [string_esc("["), R1, string_esc("]")].

cite_idxs([], _, []).
cite_idxs([C|Cs], DocSt, [R|Rs0]) :-
    cite_idx(C, DocSt, R),
    ( Cs = [] ->
        Rs0 = []
    ; Rs0 = [string_esc(",")|Rs1],
      cite_idxs(Cs, DocSt, Rs1)
    ).

cite_idx(cite_item(IdxLabel, Ref), DocSt, R) :-
    Text = ~pretty_cite(Ref, DocSt),
    RefR = raw_string(Ref),
    TextR = string_esc(Text),
    R = idx_env(use, cite, IdxLabel, RefR, TextR).

% ---------------------------------------------------------------------------

:- pred fmt_ref(Ref, DocSt, R) # "Process a section reference".
% (note: currently sections can only be referenced by its name)
fmt_ref(Ref0, DocSt, R) :-
    ( docst_mvar_get(DocSt, full_toc_tree, FullTree) ->
        doctree_to_rawtext(Ref0, DocSt, Ref1),
        resolve_ref(Ref1, FullTree, R)
    ; throw(error(no_full_toc_tree, fmt_ref/3))
    ).

% References are first looked for in the current manual with the whole
% string, and, if that fails and the argument names a manual (as in
% @ref{ciaopp:Available abstract domains}) in the named manual.  This
% allows having and preserving section names with ':' in (e.g,,
% "Chapter 3: other commands").
resolve_ref(Ref, FullTree, R) :-
    ( ref_title(Ref, Title), secttree_resolve(Title, FullTree, Link) ->
        R = ref_link(Link, Title)
    ; qualified_ref(Ref, Manual, Name) ->
        ( own_manual(Manual) ->
            % The manual named is the one being built. A module
            % documented in more than one manual reaches this: the
            % same source says @ref{mymanual:...}, and inside the
            % mymanual manual, so link directly. If not found now is a
            % really a dangling reference.
            ( ref_title(Name, Title), secttree_resolve(Title, FullTree, Link) ->
                R = ref_link(Link, Title)
            ; R = missing_link(Name),
              autodoc_message(warning, "Could not resolve @ref{~s}~n", [Ref])
            )
        ; % Another manual was named, so that is where this points. If
          % a section of ours happens to have the same title, it is
          % not the right target, since another manual is explicitly
          % mentioned.
          %
          % With that manual's index we can say which page the section
          % is on, without it we point at the manual. Either way there
          % is nothing really dangling.
          ( ref_title(Name, Title), ext_ref_in(Manual, Title, ExtLink0) ->
              ExtLink = ExtLink0, Name1 = Title
          ; ExtLink = no_link, Name1 = Name
          ),
          R = ext_ref_link(Manual, ExtLink, Name1)
        )
    ; R = missing_link(Ref),
      autodoc_message(warning, "Could not resolve @ref{~s}~n", [Ref])
    ).

:- pred ref_title(+(string, Ref), -(string, Title))
   # "@var{Title} is a title that the reference @var{Ref} can name:
      @var{Ref} as written, or else with its @tt{--} and @tt{---} as
      the dashes they become in a title written in markdown.".
ref_title(Ref, Ref).
ref_title(Ref, Title) :-
    markdown_dashes(Ref, Title),
    Title \== Ref.

:- pred markdown_dashes(+(string, Cs), -(string, Ds))
   # "@var{Ds} is @var{Cs} with each @tt{--} an en dash, and each run
      of three or more dashes an em dash, as in markdown text (see
      @tt{parse_text_/5} in @lib{markdown_parser}).".
markdown_dashes([], []).
markdown_dashes([0'-, 0'-, 0'-|Cs], [0x2014|Ds]) :- !,
    skip_dashes(Cs, Cs1),
    markdown_dashes(Cs1, Ds).
markdown_dashes([0'-, 0'-|Cs], [0x2013|Ds]) :- !,
    markdown_dashes(Cs, Ds).
markdown_dashes([C|Cs], [C|Ds]) :-
    markdown_dashes(Cs, Ds).

:- pred skip_dashes(+(string, Cs), -(string, Rest))
   # "@var{Rest} is @var{Cs} without the dashes it starts with.".
skip_dashes([0'-|Cs], Rest) :- !,
    skip_dashes(Cs, Rest).
skip_dashes(Cs, Cs).

% "manual:Name". The manual is a *name* of a manual; it may not
% contain blanks; this keeps an ordinary title with a colon in it from
% being read as one.
qualified_ref(Ref, Manual, Name) :-
    split_at_colon(Ref, ManualS, Rest),
    ManualS = [_|_],
    manual_name(ManualS),
    skip_blanks(Rest, Name),
    Name = [_|_],
    atom_codes(Manual, ManualS).

split_at_colon([0': |Cs], [], Cs) :- !.
split_at_colon([C|Cs], [C|Ms], Rest) :- split_at_colon(Cs, Ms, Rest).

manual_name([]).
manual_name([C|Cs]) :- manual_name_char(C), manual_name(Cs).

manual_name_char(C) :- C >= 0'a, C =< 0'z, !.
manual_name_char(C) :- C >= 0'A, C =< 0'Z, !.
manual_name_char(C) :- C >= 0'0, C =< 0'9, !.
manual_name_char(0'_).
manual_name_char(0'-).
manual_name_char(0'.).

skip_blanks([0' |Cs], Name) :- !, skip_blanks(Cs, Name).
skip_blanks(Cs, Cs).


% ---------------------------------------------------------------------------

:- doc(subsection, "_Formatting the Table of Contents").
% (with references to sections/subsections)
% 
% We allow different views of the full table of contents. The
% @pred{toc_kind/1} specifies the available views. The same page may
% include more than one view.

% NOTE: See texinfo documentation for menu entries (info backend)
% https://www.gnu.org/software/texinfo/manual/texinfo/texinfo.html#Writing-a-Menu
% https://www.gnu.org/software/texinfo/manual/texinfo/texinfo.html#Master-Menu-Parts

% TODO: change names
:- regtype toc_kind/1.
toc_kind := subparts      % First level of TOC subtree
      | sidebar       % Sidebar navigation
      | single(_)     % Special, single section (e.g. toc, copyright, etc.)
      | full          % Global (all except local contents)
      | onepage       % The sections of the only page of a document
      | navmenu(_)    % Navigation menu (for web pages)
      | global        % Global (all except local contents, hide children)
      | local         % Local contents (current page)
      | references    % The references (bibliography)
      | indices.      % Indices

% TODO: include the navigation buttons as views here?
fmt_toc(sidebar, DocSt, R) :- !, % (only for HTML)
    % Seach input, navigation for global, local, and special sections
    % Rs = ~fmt_search_input(DocSt),
    Rn = ~fmt_sectnav(DocSt),
    Rl = ~fmt_localsect(DocSt),
    Rc = ~fmt_customsect(DocSt),
    % (All)
    doctree_simplify([
        /*Rs,*/ Rn, Rl, Rc], R).
fmt_toc(subparts, DocSt, R) :- !,
    docst_backend(DocSt, Backend),
    show_subparts(DocSt, SubpartsInText),
    ( Backend = texinfo ->
        ( docst_currmod_is_main(DocSt) ->
            Rg = ~fmt_toc(global_and_indices, DocSt)
        ; Rg = ~fmt_toc(global, DocSt)
        ),
        doctree_simplify([Rg], R)
    ; ( SubpartsInText = yes ->
          Rg = ~fmt_toc(global, DocSt)
      ; Rg = []
      ),
      doctree_simplify([Rg], R)
    ).
fmt_toc(single(Kind), DocSt, R) :- !,
    % TODO: This is a ugly and slow hack; copy nav implementation
    ( docst_mvar_lookup(DocSt, full_toc_tree, Tree0) ->
        true
    ; throw(error(menu_not_computed, fmt_toc/3))
    ),
    % Remove the root node
    Tree0 = [toc_node(_,_,_,Tree)],
    %
    ( member(toc_node(Link,T,Props,_Subs), Tree),
      section_prop(is_special(Kind), Props) ->
        R = simple_link(default, no_label, Link, T)
    ; R = []
    ).
fmt_toc(navmenu(MenuStyle), DocSt, R) :- !,
    Tree = ~get_menu_tree(DocSt, MenuStyle),
    docst_currmod(DocSt, Name),
    R0 = ~fmt_navmenu(Tree, Name, 0, MenuStyle),
    ( MenuStyle = horizontal -> % TODO: flag to add search box
        % horizontal menu, add search link
        SLink = link_to(url('/ciao/build/doc/ciao.html/ciaosearch.html'), no_label),
        SearchR = item_env(unselmenu, simple_link('lpdoc-searchmenu', no_label, SLink, raw("&#x1F50D;"))),
        R1 = ~append(R0, [SearchR])
    ; R1 = R0
    ),
    ( \+ doctree_is_empty(R1) ->
        ( MenuStyle = horizontal ->
            R = [itemize_env(horizontal_menu, R1)]
        ; % MenuStyle = vertical
          R = [itemize_env(menu, R1)]
        )
    ; R = []
    ).
fmt_toc(global_and_indices, DocSt, R) :- !,
    % TODO: ad-hoc for texinfo backend (simplify)
    Rg = ~fmt_toc_tree(global, DocSt),
    Rr = ~fmt_toc_tree(references, DocSt),
    Ri = ~fmt_toc_tree(indices, DocSt),
    ( \+ doctree_is_empty(Ri) ->
        doctree_simplify([Rg, Rr, raw_nl, raw("Indexes"), raw_nl, raw_nl, Ri], R0)
    ; doctree_simplify([Rg, Rr], R0)
    ),
    ( \+ doctree_is_empty(R0) ->
        R = [infoenv("menu", R0)]
    ; R = []
    ).
fmt_toc(full, DocSt, R) :- !,
    R0 = ~fmt_toc_tree(full, DocSt),
    ( doctree_is_empty(R0) -> % (no other pages)
        R1 = ~fmt_toc_tree(onepage, DocSt)
    ; R1 = R0
    ),
    R = ~fmt_toc_env(R1, DocSt, full).
fmt_toc(TOCKind, DocSt, R) :-
    R0 = ~fmt_toc_tree(TOCKind, DocSt),
    R = ~fmt_toc_env(R0, DocSt, TOCKind).

get_menu_tree(DocSt, MenuStyle) := Tree :-
    ( docst_mvar_lookup(DocSt, full_toc_tree, Tree0) ->
        true
    ; throw(error(menu_not_computed, fmt_toc/3))
    ),
    % Remove the root node
    Tree0 = [toc_node(_,_,_,Tree1)],
    ( custom_html_layout, MenuStyle = vertical -> % TODO: ad-hoc, fix
        % vertical menu, put root node as a separate link
        Tree0 = [toc_node(TLink,_,TProps,_)],
        Tree = [toc_node(TLink,string_esc("Home"),TProps,[])|Tree1]
    ; Tree = Tree1
    ).

show_subparts(DocSt, InText) :-
    docst_filetype(DocSt, FileType),
    ( subparts_in_text(FileType) ->
        InText = yes
    ; InText = no
    ).

% TODO: show always in text?
subparts_in_text(application).
% subparts_in_text(documentation). % No, these files are bigger!
subparts_in_text(part).

% Enclose the result of fmt_toc_tree in a proper environment
% (this separation is useful for texinfo menus)
fmt_toc_env(R0, _DocSt, _TOCKind, R) :-
    doctree_is_empty(R0),
    !,
    R = [].
fmt_toc_env(R0, DocSt, _TOCKind, R) :-
    docst_backend(DocSt, texinfo),
    !,
    R = [infoenv("menu", R0)].
fmt_toc_env(R0, DocSt, TOCKind, R) :-
    docst_filetype(DocSt, FileType),
    toc_title(TOCKind, FileType, Title),
    ( doctree_is_empty(Title) -> R = R1 % no title
    ; R = [subsection_title(Title)|R1]
    ),
    R1 = [itemize_env(bullet, R0)].

% ---------------------------------------------------------------------------
% Format as a tree the table of contents given by @var{TOCKind}.

fmt_toc_tree(TOCKind, DocSt) := R :-
    docst_backend(DocSt, Backend),
    R = ~fmt_toc_tree_(~get_toc_tree(TOCKind, DocSt), Backend, TOCKind).

get_toc_tree(TOCKind, DocSt, Tree) :-
    toc_source(TOCKind, Source),
    ( docst_mvar_lookup(DocSt, Source, Tree0) ->
        true
    ; throw(error(menu_not_computed, fmt_toc/3))
    ),
    ( Source = full_toc_tree -> 
        % Remove the root node
        Tree0 = [toc_node(_,_,_,Tree)]
    ; Tree = Tree0
    ).

% Format the node tree.
fmt_toc_tree_([], _Backend, _) := [].
fmt_toc_tree_([toc_node(Link,T,Props,Subs)|Ss], Backend, TOCKind) := Rs :-
    % TODO: Use Props to implement views for indices, etc.
    ( toc_link_filter(TOCKind, Props, Link, Recursive) ->
        Rs = [R|Rs0],
        ( Recursive = yes ->
            SubRs = ~fmt_toc_tree_(Subs, Backend, TOCKind)
        ; SubRs = []
        ),
        R = ~fmt_toc_link(Backend, default, Link, T, SubRs)
    ; Rs = Rs0
    ),
    % Continue with the rest of nodes
    Rs0 = ~fmt_toc_tree_(Ss, Backend, TOCKind).

fmt_toc_link(texinfo, _Style, Link, Title, SubRs) := R :- !,
    R = [menu_link(Link, Title)|R0],
    ( SubRs = [] ->
        R0 = []
    ; throw(nested_texinfo_toc_not_implemented) % (not allowed, need flatten)
    ).
fmt_toc_link(_, Style, Link, Title, SubRs) := R :- !,
    html_menustyle(Style, HtmlStyle), % TODO: ugly (should not be here)
    R = [item_env(Style, simple_link(HtmlStyle, no_label, Link, Title))|R0], % TODO: to item_env?
    ( SubRs = [] ->
        R0 = []
    ; menustyle(Style) ->
        R0 = [itemize_env(menu, SubRs)]
    ; R0 = [itemize_env(bullet, SubRs)]
    ).

html_menustyle(default, default). % (no style)
html_menustyle(selmenu, 'lpdoc-selmenu').
html_menustyle(unselmenu, 'lpdoc-unselmenu').
html_menustyle(phonymenu, 'lpdoc-phonymenu').

menustyle(selmenu).
menustyle(unselmenu).
menustyle(phonymenu).

% ---------------------------------------------------------------------------
% Format search input box/link (for HTML)

% TODO: right now it is just a magnifying glass; no input box yet

% fmt_search_input(_DocSt) := Rs :-
%       Rs = [simple_link(default, no_label, ~search_link, string_esc("Search...")),
%             linebreak].

% Link to the search
search_link(R) :-
    % TODO: 'no_label' is wrong (it works because it is ignored in HTML backend)
    R = link_to(~get_subbase(~get_mainmod, 'search'), no_label).

% ---------------------------------------------------------------------------
% Format section navigation (arrows, path, children) for sidebar (only HTML)

fmt_sectnav(DocSt) := R :-
    % TOC and navigation arrows
    Rt = tip_link(default, ~fulltoc_link, string_esc("Table of contents"),
                  string_esc("TOC")),
    UpPrevNextR = ~fmt_navlinks(DocSt),
    % Children items
    RnItems = ~fmt_toc_tree(global, DocSt), % TODO: rename 'global' by children?
    ( doctree_is_empty(RnItems) -> Rn = []
    ; Rn = [raw(" &#9662;"), itemize_env(bullet, RnItems)]
    ),
    % Section navigation (path and children)
    SectPathR = ~fmt_navpath(Rn, DocSt),
    R = [navigation_env(Rt, UpPrevNextR),
         htmlenv(hr, []),
         itemize_env(sectpath, SectPathR)].

% Link to the fulltoc
fulltoc_link(R) :-
    % TODO: 'no_label' is wrong (it works because it is ignored in HTML backend)
    R = link_to(~get_subbase(~get_mainmod, 'fulltoc'), no_label).

% Format the navigation path
% (links to the parent, the previous and the next nodes)
fmt_navpath(Rn, DocSt) := PathR :-
    ( docst_mvar_get(DocSt, nav, Nav) ->
        true
    ; throw(error(no_navigation, fmt_nav/3))
    ),
    Nav = nav(Path, _Top, _Up, _Prev, _Next),
    navpath_links(Path, Path2),
    nav_items(Path2, raw(" &raquo;<br/> "), Rn, PathR0),
    ( PathR0 = [] -> PathR = raw("&nbsp;") 
    ; PathR = PathR0
    ).

% :- regtype step := step(..., ...).
% :- regtype path := ~list(step).
% :- pred pathlink/2 :: path * list(doctree).
navpath_links([], []).
navpath_links([step(Link, Title)], [R]) :- !,
    % (last in bold)
    R = [simple_link(default, no_label, Link, bf(Title))].
navpath_links([step(Link, Title)|Path], [R|Rs]) :-
    R = [simple_link(default, no_label, Link, Title)],
    navpath_links(Path, Rs).

% nav_items(As, Suff, SuffLast, Bs): Add items for each element in As,
%   adding Suff for all the items except the last one, and SuffLast
%   for the last one.
nav_items([], _, _, []) :- !.
nav_items([A], _, SuffLast, [item_env(default, [A,SuffLast])]) :- !.
nav_items([A|As], Suff, SuffLast, [item_env(default, [A,Suff])|Bs]) :-
    nav_items(As, Suff, SuffLast, Bs).

% ---------------------------------------------------------------------------
% Format the navigation links (for HTML)
% (links to the parent, the previous and the next nodes)

fmt_navlinks(DocSt) := UpPrevNextR :-
    ( docst_mvar_get(DocSt, nav, Nav) ->
        true
    ; throw(error(no_navigation, fmt_nav/3))
    ),
    Nav = nav(_Path, _Top, Up, Prev0, Next0),
    ( one_page_doc(DocSt) ->
        % (lpdoc.js makes them move through the sections of the page)
        Prev = no_link,
        Next = ~first_section_link(DocSt),
        Arrows = sections
    ; Prev = Prev0,
      Next = Next0,
      Arrows = pages
    ),
    % % Triangles as arrows (it does not look nice in some devices)
    % UpUnicode = raw("&#x25B2;"),
    % LeftUnicode = raw("&#x25C4;"),
    % RightUnicode = raw("&#x25BA;"),
    %
    % Magnifying glass (for search)
    MagUnicode = raw("&#x1F50D;"), % TODO: replace by a proper search input box?
    navlink(~search_link, string_esc("Search"), MagUnicode, pages, SearchR),
    % Arrows (it looks nicer in most devices)
    LeftUnicode = raw("&#x2190;"),
    RightUnicode = raw("&#x2192;"),
    ( Up = no_link ->
        UpUnicode = raw("&#x2302;"), % home unicode
        Up2 = link_to(url('/'), no_label), % Link to dir % TODO: make it optional?
        UpTip = string_esc("Home")
    ; UpUnicode = raw("&#x2191;"),
      Up2 = Up,
      UpTip = ~nav_tip("Up", Up, DocSt)
    ),
    navlink(Up2, UpTip, UpUnicode, pages, UpR),
    navlink(Prev, ~nav_tip("Previous", Prev, DocSt), LeftUnicode, Arrows, PrevR),
    navlink(Next, ~nav_tip("Next", Next, DocSt), RightUnicode, Arrows, NextR),
    UpPrevNextR = [UpR, PrevR, NextR, SearchR].

:- pred navlink(+(doclink, Link), +(doctree, Tip), +(doctree, Text), +(atm, Moves), -(doctree, R))
   # "@var{R} is the button of the navigation bar that leads to
      @var{Link}, shows @var{Text}, and has the tooltip @var{Tip}
      (disabled, with no tooltip, if @var{Link} is @tt{no_link}).
      @var{Moves} is @tt{sections} for an arrow that @tt{lpdoc.js}
      moves through the sections of the page, and @tt{pages}
      otherwise.".

navlink(no_link, _Tip, Text, Moves, R) :- !,
    R = simple_link(~navlink_style(Moves, off), no_label, no_link, Text).
navlink(Link, Tip, Text, Moves, R) :-
    R = tip_link(~navlink_style(Moves, on), Link, Tip, Text).

:- pred navlink_style(+(atm, Moves), +(atm, State), -(atm, Style))
   # "@var{Style} is the class of a button of the navigation bar that
      moves through @var{Moves} and is @var{State} (@tt{on} or
      @tt{off}, disabled).".

navlink_style(pages, on) := 'lpdoc-navbutton'.
navlink_style(pages, off) := 'lpdoc-navbutton-disabled'.
navlink_style(sections, on) := 'lpdoc-navbutton lpdoc-nav-sections'.
navlink_style(sections, off) := 'lpdoc-navbutton-disabled lpdoc-nav-sections'.

:- pred first_section_link(+(docstate, DocSt), -(doclink, Link))
   # "@var{Link} leads to the first section of the current page, or is
      @tt{no_link} if it has none.".

first_section_link(DocSt) := Link :-
    ( get_toc_tree(local, DocSt, Tree),
      member(toc_node(Link0, _, Props, _), Tree),
      toc_link_filter(local, Props, Link0, _) ->
        Link = Link0
    ; Link = no_link
    ).

:- pred nav_tip(+(string, What), +(doclink, Link), +(docstate, DocSt), -(doctree, Tip))
   # "@var{Tip} is the tooltip of the button @var{What} of the
      navigation bar, which leads to @var{Link}: e.g., @tt{Next: } and
      the title of that page.".

nav_tip(What, Link, DocSt) := Tip :-
    ( docst_mvar_get(DocSt, full_toc_tree, Tree),
      toc_link_title(Tree, Link, Title) ->
        Tip = [string_esc(What), string_esc(": "), Title]
    ; Tip = string_esc(What)
    ).

:- pred toc_link_title(+(list, Tree), +(doclink, Link), -(doctree, Title))
   # "@var{Title} is the title of the node of the table of contents
      @var{Tree} that leads to @var{Link}.".

toc_link_title([toc_node(L, T, _, Subs)|Ns], Link, Title) :-
    ( L == Link -> Title = T
    ; toc_link_title(Subs, Link, Title) -> true
    ; toc_link_title(Ns, Link, Title)
    ).

% ---------------------------------------------------------------------------
% Format the node tree as a navigation menu (for web pages, only HTML)

fmt_navmenu([], _, _Depth, _) := [].
fmt_navmenu([toc_node(Link,T,Props,Subs)|Ss], Name, Depth, MenuStyle) := Rs :-
    ( % TODO: same condition than in 'full' toc?
      \+ doclink_is_local(Link),
      \+ section_prop(is_special(_), Props) ->
        Rs = [R|Rs0],
        Depth1 is Depth + 1,
        SubRs = ~fmt_navmenu(Subs, Name, Depth1, MenuStyle),
        ( Link = link_to(Name, _) -> Style = 'selmenu'
        ; Link = no_link -> Style = 'phonymenu'
        ; Style = 'unselmenu'
        ),
        ( MenuStyle = vertical, Depth = 0 -> T2 = bf(T) ; T = T2 ), % use bold for first level in vertical menu
        R = ~fmt_toc_link(html, Style, Link, T2, SubRs)
    ; Rs = Rs0
    ),
    % Continue with the rest of nodes
    Rs0 = ~fmt_navmenu(Ss, Name, Depth, MenuStyle).

% ---------------------------------------------------------------------------
% Local sections (on this page)

% (also in the cover, which is all there is of a one-page document,
% where they need no title)
fmt_localsect(DocSt) := Rl :-
    RlItems = ~fmt_toc_tree(local, DocSt),
    ( doctree_is_empty(RlItems) -> Rl = []
    ; ( one_page_doc(DocSt) -> TitleR = []
      ; TitleR = em(string_esc("ON THIS PAGE"))
      ),
      Rl = [htmlenv(hr, []),
            TitleR,
            itemize_env(localtoc, RlItems)] % (see lpdoc.js)
    ).

% The cover of a document with no other pages (except the special ones)
one_page_doc(DocSt) :-
    docst_currmod_is_main(DocSt),
    doctree_is_empty(~fmt_toc_tree(global, DocSt)).

% ---------------------------------------------------------------------------
% Special sections

fmt_customsect(DocSt) := Rc :-
    ( docst_currmod_is_main(DocSt), % Only in cover
      Items = ~fmt_toc_custom([changelog,
                               bugs,
                               references,
                               copyright], DocSt),
      Items = [_|_] ->
        Rc = [htmlenv(hr, []), itemize_env(bullet, Items)]
    ; Rc = []
    ).

fmt_toc_custom([], _, []).
fmt_toc_custom([N|Ns], DocSt, Rs) :-
    R = ~fmt_toc(single(N), DocSt),
    ( doctree_is_empty(R) ->
        Rs = Rs0
    ; Rs = [item_env(default, R)|Rs0] % TODO: to item_env?
    ),
    fmt_toc_custom(Ns, DocSt, Rs0).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Views of Table of Contents").
% This defines properties of different views of the table of contents (TOC)

% Title
:- discontiguous(toc_title/3).
% What kind of links are displayed in this toc
:- discontiguous(toc_link_filter/4).
% State variable containing the toc source
:- discontiguous(toc_source/2).

% Full TOC (title is in the section name)
toc_title(full, _, []). % (no title)
toc_source(full, full_toc_tree).
toc_link_filter(full, Props, Link, yes) :-
    \+ doclink_is_local(Link),
    \+ section_prop(is_special(_), Props).

% The sections of the cover, for the full TOC of a document of one page
toc_title(onepage, _, []).
toc_source(onepage, full_toc_tree).
toc_link_filter(onepage, Props, _Link, yes) :-
    \+ section_prop(is_special(_), Props),
    \+ section_prop(summary_section, Props).

% TOC for global links (to other pages)
% TODO: use different names depending on filetype
toc_title(global, application, string_esc("Parts of this manual")) :- !.
toc_title(global, part, string_esc("Subparts")) :- !.
toc_title(global, documentation, string_esc("Subparts")) :- !.
toc_title(global, module, string_esc("Submodules")) :- !.
toc_title(global, package, string_esc("Submodules")) :- !. % TODO: really?
toc_title(global, _, string_esc("Parts")) :- !. % include and package
toc_source(global, curr_toc_tree).
toc_link_filter(global, Props, Link, no) :-
    \+ doclink_is_local(Link),
    \+ section_prop(is_special(_), Props).

% TOC for local links (same page)
%toc_title(local, module, string_esc("Module Sections")) :- !.
%toc_title(local, package, string_esc("Package Sections")) :- !.
%toc_title(local, _, string_esc("Sections")) :- !.
toc_title(local, _, string_esc("ON THIS PAGE")) :- !.
toc_source(local, curr_toc_tree).
toc_link_filter(local, Props, Link, yes) :-
    doclink_is_local(Link),
    \+ section_prop(summary_section, Props).

% The references (for the menu of texinfo)
toc_title(references, _, string_esc("References")).
toc_source(references, full_toc_tree).
toc_link_filter(references, Props, _Link, yes) :-
    section_prop(is_special(references), Props).

% TOC for indices
toc_title(indices, _, string_esc("Indices")).
toc_source(indices, full_toc_tree).
toc_link_filter(indices, Props, _Link, yes) :-
    section_prop(is_special(index), Props).

% ---------------------------------------------------------------------------

:- doc(subsection, "Insertion of Command to show the Table of Contents").

% TODO: I am unsure about this part.

:- export(insert_show_toc/3).
:- pred insert_show_toc(R0, DocSt, R) # "Insert the command to show
   the table of contents in a given @pred{doctree/1}. The right place may be
   different depending on the chosen backend.".
insert_show_toc(R0, _DocSt, R) :-
    ( \+ custom_html_layout ->
        % TODO: @bug{menutexi} Not yet working, still needs external '.el'
        insert_show_toc_(R0, R)
    ; R = R0
    ).

% Insert 'show_toc' in the right place
insert_show_toc_(R0, R) :-
    R0 = section_env(PrevSecProps, SectLabel, TitleR, Body0),
    Toc = show_toc(subparts),
    doctree_insert_before_subfile_section(Body0, Toc, Body),
%       doctree_insert_end(Body0, Toc, Body),
    R = section_env(PrevSecProps, SectLabel, TitleR, Body).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Auxiliary for Mathematical Notation").
% TODO: Include in the parser?

%:- export(fmt_to_latex/2).
% Using '\' in lpdoc may be tedious when appearing in strings ("...").
% We allow '@' as control character for formulas. This predicate translates '@'
% to '\' (except '@@' and '\@').
fmt_to_latex([], []).
fmt_to_latex("\\@"||Xs, "\\@"||Ys) :- !, % avoid translation of @
    fmt_to_latex(Xs, Ys).
fmt_to_latex("@@"||Xs, "@"||Ys) :- !, % avoid translation of second @
    fmt_to_latex(Xs, Ys).
fmt_to_latex("@"||Xs, "\\"||Ys) :- !, % translate @ to \
    fmt_to_latex(Xs, Ys).
fmt_to_latex([X|Xs], [X|Ys]) :- !,
    fmt_to_latex(Xs, Ys).

% ===========================================================================

% TODO: This code is not complete (it has problems with atoms, does not
%       write lists correctly, etc.)

% :- pred sp_write/2 : stream * term 
% 
%    # "Same as @pred{write/2}, but puts space around operators and
%       between functor arguments. This makes them easier to read in
%       documents.".
% 
% sp_write(OS,T) :-
%         nonvar(T),
%         functor(T, F, A),
%         sp_write_(OS,A, F, T), !.
% sp_write(OS,T) :- write(OS,T).
% 
% sp_write_(OS,1, F, T) :-
%         current_postfixop(F, P, _), !,
%         arg(1, T, A),
%         write_term(OS, A, [priority(P), numbervars(true)]),
%         put_code(OS,0' ),
%         display(OS,F).
% sp_write_(OS,1, F, T) :-
%         current_prefixop(F, _, P), !,
%         display(OS,F),
%         put_code(OS,0' ),
%         arg(1, T, A),
%         write_term(OS, A, [priority(P), numbervars(true)]).
% sp_write_(OS,2, F, T) :-
%         current_infixop(F, P, _, Q), !,
%         arg(1, T, A),
%         write_term(OS, A, [priority(P), numbervars(true)]),
%         put_code(OS,0' ),
%         display(OS,F),
%         put_code(OS,0' ),
%         arg(2, T, B),
%         write_term(OS, B, [priority(Q), numbervars(true)]).
% sp_write_(OS,A, F, T) :-
%         display(OS, F),
%         put_code(OS,0'(),
%         sp_write_args(1,A,OS,T),
%         put_code(OS,0')).
% 
% sp_write_args(A,A,OS,T) :- !,
%         arg(A,T,Ta),
%         write(OS,Ta).
% sp_write_args(E,A,OS,T) :-
%         arg(E,T,Te),
%         write(OS,Te),
%         display(OS,', '),
%         E1 is E+1,
%         sp_write_args(E1,A,OS,T).

% ===========================================================================

:- doc(bug, "@tt{biblio_pairs} should be a dictionary, not a plain list").
