:- module(autodoc_refsdb, [], [dcg, assertions, regtypes, fsyntax, datafacts]). 

:- doc(title,"Database of documentation references").
:- doc(author,"Jose F. Morales").
% TODO: I am not happy with the name of this module

:- doc(module, "This module stores and manages all the documentation
   references (indices, sections, bibliography, etc.). It includes the
   generation of the table of contents.").

:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_doctree)).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_messages)).

% ---------------------------------------------------------------------------

:- doc(section, "Resolving Bibliography").

:- use_module(lpdoc(autodoc_bibrefs), [resolve_bibliography/1]).

% (execute between scanning and final translation)
:- export(compute_refs_and_biblio/1).
compute_refs_and_biblio(DocSt) :-
    docst_gdata_restore(DocSt),
    ( \+ docst_opt(no_biblio, DocSt) ->
        % Keep the doctree for the bibliography in the state
        % so that it can be used anywhere.
        resolve_bibliography(DocSt)
    ; true
    ),
    ( \+ docst_opt(no_biblio, DocSt) ->
        % Save the bibliography
        MVars = [biblio_pairs, biblio_doctree]
    ; MVars = []
    ),
    docst_gvar_save(DocSt, MVars).

% ---------------------------------------------------------------------------

:- export(prepare_current_refs/1).
:- pred prepare_current_refs/1 :: docstate
   # "Prepare references for the translation of the current file.".
% Restore biblio if necessary and compute navigation and contents
:- use_module(lpdoc(autodoc_timing), [timed_sub/3]).

prepare_current_refs(DocSt) :-
    docst_currmod(DocSt, CurrName),
    timed_sub(gdata_restore, CurrName, docst_gdata_restore(DocSt)),
    ( % docst_currmod_is_main(DocSt),
      % TODO: optimize, keep in memory for several passes...
      % TODO: do not load all biblio (just biblio_pairs?)
      docst_backend(DocSt, Backend),
      ( Backend = html ; Backend = texinfo ) -> % TODO: formats hardwired
        % TODO: it should be more automatic
        ( \+ docst_opt(no_biblio, DocSt) ->
            % Load the bibliography
            MVars = [biblio_pairs, biblio_doctree]
        ; MVars = []
        ),
        timed_sub(biblio_restore, CurrName, docst_gvar_restore(DocSt, MVars)),
        ( \+ docst_opt(no_biblio, DocSt) ->
            true
        ; % Fill bibliography with empty data
          docst_mvar_lookup(DocSt, biblio_pairs, []),
          docst_mvar_lookup(DocSt, biblio_doctree, [])
        ),
        % Compute navigation links and table of contents for the current file
        timed_sub(nav, CurrName, prepare_nav(DocSt))
    ; true
    ).

% Compute navigation links and table of contents for the current file
prepare_nav(DocSt) :-
    docst_currmod(DocSt, Name),
    get_secttree(DocSt, SectTree),
    get_nav(SectTree, Name, Nav, CurrTree),
    docst_mvar_lookup(DocSt, full_toc_tree, SectTree),
    docst_mvar_lookup(DocSt, curr_toc_tree, CurrTree),
    docst_mvar_lookup(DocSt, nav, Nav).

% ---------------------------------------------------------------------------

:- export(pretty_cite/3).
:- pred pretty_cite(Ref, DocSt, Text)
   # "Obtain citation text @var{Text} for @var{Ref} using the default
     bibliography style".

pretty_cite(Ref, DocSt, Text) :-
    ( docst_mvar_get(DocSt, biblio_pairs, RefPairs) ->
        true
    ; throw(error(no_biblio_pairs, cite_idx/4))
    ),
    % TODO: make RefPairs a dictionary so that this can be faster
    % note: Label is the textual representation for the cite (e.g. [JS99])
    ( member((Label0,Ref), RefPairs) ->
        Text = Label0
    ; Text = "?", % Unknown cite
      % TODO: Improve warning message
      atom_codes(RefAtom, Ref),
      autodoc_message(error, "Unresolved bibliographical reference '~w'", [RefAtom])
    ).

% ---------------------------------------------------------------------------

:- doc(section, "Section Trees (Table of Contents)").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [member/2, append/3]).

:- export(secttree/1).
:- regtype secttree/1 # "A tree of sections".
secttree(_). % TODO: Define

:- export(get_secttree/2).
:- pred get_secttree/2 :: docstate * secttree # "Obtain the complete tree of sections".
get_secttree(DocSt, SectTree) :-
    findall(sect(Props, link_to(Base,SectLabel), T),
            docst_gdata_query(DocSt, Base, sect(Props, SectLabel, T)),
            Sects),
    get_secttree_(Sects, _, -1, '__root__', SectTree).

% get_secttree_(+Xs, ?Ys, +BaseLevel, +BaseName, -Nodes):
%
%   Rebuild a tree from a flat representation @var{Xs} of sections.
%   Sections are either level or parent-annotated. @var{Ys} contain
%   the list of pending sections that are not descendants.
get_secttree_([], [], _BaseLevel, _BaseName, []).
get_secttree_([sect(Props,Link,T)|Ss], Ss0, BaseLevel, BaseName, Rs) :-
    Link = link_to(N, _),
    % Determine if it is a subsection based on level or parent relationship
    section_prop(level(L), Props),
    % \+ section_prop(is_special(search), Props), % TODO: ad-hoc, better way?
    ( \+ doclink_is_local(Link), docstr_node(N, _, Parent, Mode) ->
        Parent = BaseName, NextN = N
    ; L > BaseLevel, NextN = '__local__', Mode = normal
    ),
    !,
    % Get the subsections
%       display(user_error, foundsub(L, N, Parent, BaseName)), nl(user_error),
    get_secttree_(Ss, Ss1, L, NextN, SubRs),
    ( Mode = normal -> Link2 = Link 
    ; Mode = phony_link(PhonyBase) -> Link2 = link_to(PhonyBase, no_label)
    ; % Mode = phony
      Link2 = no_link
    ),
    R = toc_node(Link2,T,Props,SubRs),
    Rs = [R|Rs1],
    % Continue with the sibling sections
    get_secttree_(Ss1, Ss0, BaseLevel, BaseName, Rs1).
get_secttree_(Ss, Ss, _BaseLevel, _BaseName, []).

:- use_module(lpdoc(autodoc_structure), [docstr_node/4]).

% TODO: CurrPath in nav(_,_,_,_,_) would not be needed if
%   we just traverse Up links; Top link may be global too.
:- export(get_nav/4).
:- pred get_nav/4 :: secttree * atm * term * secttree
   # "Obtain some navigation links and the tree for the current section from a global tree".
get_nav(Tree, Curr, Nav, CurrTree) :-
    ( tree_df(Tree, [], Nodes, []),
      % Find @var{Curr} (alongside previous and next nodes) in the
      % list of nodes @var{Nodes}
      doclink_at(CurrLink, Curr),
      Curr0 = df_item(CurrLink, CurrTitle, CurrTree0, RootPath),
      member123(Prev0, Curr0, Next0, Nodes) ->
        % (Include current)
        CurrPath = ~reverse([step(CurrLink,CurrTitle)|RootPath]),
        CurrTree = CurrTree0,
        first_link(CurrPath, Top),
        first_link(RootPath, Up),
        df_link(Prev0, Prev),
        df_link(Next0, Next)
    ; % TODO: README*.lpdoc files fail here... find a better way to catch this
      fail %throw(error(arg(1,Curr), get_nav/1)) % not found!
    ),
    !,
    Nav = nav(CurrPath, Top, Up, Prev, Next).
get_nav(_Tree, _Curr, Nav, CurrTree) :-
    Nav = nav([], no_link, no_link, no_link, no_link),
    CurrTree = [].

df_link(X, Link) :-
    ( X = [df_item(Link0, _, _, _)] -> Link = Link0 ; Link = no_link ).

first_link(Path, Link) :-
    ( Path = [step(Link0,_)|_] -> Link = Link0 ; Link = no_link ).

:- use_module(library(lists), [reverse/2]).

% Obtain the list of df_item(Link,Title,Sub,Path), using a depth-first traversal, where
% Path is the path from the tree root to Node, Link is the link in the node, and
% Sub is the subtree of the node.
% 
% Note: links to local sections are not included.
tree_df([], _, Xs, Xs).
tree_df([toc_node(Link,T,_Props,Sub)|Ts], RootPath0, Xs, Xs0) :-
    ( doclink_is_local(Link) ->
        Xs = Xs2
    ; Xs = [df_item(Link,T,Sub,RootPath0)|Xs2]
    ),
    RootPath = [step(Link,T)|RootPath0],
    tree_df(Sub, RootPath, Xs2, Xs1),
    tree_df(Ts, RootPath0, Xs1, Xs0).

% Prev+[Curr]+Next is a sublist of List.
%   where both Prev and Next are either singleton elements or the
%   empty list
% (nondet)
member123(Prev, Curr, Next, List) :-
    prefix01(Prev, Ns, Ns2), Ns2 = [Curr|Ns1], prefix01(Next, Ns1, _),
    append(_, Ns, List).

% (nondet)
prefix01(Sub, Ns, Ns0) :-
    ( Ns = [N|Ns0], Sub = [N] % take one element
    ; Ns = Ns0, Sub = [] % do not take anything
    ).

% ---------------------------------------------------------------------------

% ---------------------------------------------------------------------------

:- doc(section, "The index of labels that a manual offers to the others").

% A reference to a section of another manual cannot be resolved from
% the section tree, which only has this manual's sections in it. So
% each manual writes down the labels it defines, in an
% <output_name>.refs file beside its output, and a manual that cannot
% resolve a reference itself looks there (see load_ext_refs/0 in
% autodoc_doctree).
%
% What is written is deliberately backend-neutral -- the file that
% defines the label and the label itself, nothing rendered -- because
% one file has to serve every backend: texinfo turns it into
% @ref{node,,,manual}, which info follows across manuals, and html into
% a relative link to the other manual's directory.

:- use_module(library(stream_utils), [string_to_file/2]).
:- use_module(library(format_to_string), [format_to_string/3]).

:- export(write_refs_index/1).
:- pred write_refs_index(DocSt) # "Write the index of labels defined by
   this manual, for other manuals to resolve references against.".

write_refs_index(DocSt) :-
    get_secttree(DocSt, SectTree),
    secttree_labels(SectTree, Refs, []),
    main_output_name(texinfo, OutName), % (the name is backend-neutral)
    refs_index_text(OutName, Refs, Text),
    refs_index_file(OutName, File),
    string_to_file(Text, File).

refs_index_file(OutName, File) :-
    atom_concat(OutName, '.refs', Name),
    % Beside the manual, which is the directory lpdoc has been told to
    % write to and therefore where the other manuals are as well
    File = Name.

refs_index_text(OutName, Refs, Text) :-
    format_to_string("% Labels defined by this manual (generated).~n"||
                     "refs_manual(~q).~n", [OutName], Head),
    refs_entries(Refs, EntriesS),
    append(Head, EntriesS, Text).

% The name is written as an atom.
refs_entries([], []).
refs_entries([ref(Name, Base, Kind)|Rs], Text) :-
    atom_codes(NameA, Name),
    format_to_string("refs_entry(~q, ~q, ~q).~n", [NameA, Base, Kind], S),
    refs_entries(Rs, Ss),
    append(S, Ss, Text).

% Every label of the tree that another manual could sensibly refer to,
% with the file it is defined in. The automatic sections lpdoc writes
% (e.g., "Usage and interface") are left out: they are many, repeated,
% and not very useful targets. The titles and sections written by the
% user are kept.
secttree_labels([], Ls, Ls).
secttree_labels([toc_node(Link, _, Props, Subs)|Ns], Ls, Ls0) :-
    ( Link = link_to(Base, Label),
      doclabel_name(Label, Name, Kind),
      \+ generated_section(Props) ->
        Ls = [ref(Name, Base, Kind)|Ls1]
    ; Ls = Ls1
    ),
    secttree_labels(Subs, Ls1, Ls2),
    secttree_labels(Ns, Ls2, Ls0).

generated_section(Props) :- member(autogen, Props), !.
generated_section(Props) :- member(is_special(_), Props).

doclabel_name(global_label(N), N, global).
doclabel_name(local_label(N), N, local).

% ---------------------------------------------------------------------------

:- export(secttree_resolve/3).
:- pred secttree_resolve(LabelName, Tree, Link) :: string * doctree * doclink
   # "Locate in the section tree @var{Tree} the section with label name
      @var{LabelName} and return the @var{Link} to the section.".

secttree_resolve(LabelName, Tree, Link) :-
    member(toc_node(Link0, _, _, Subs), Tree),
    ( Link0 = link_to(_, Label),
      ( Label = global_label(LabelName)
      ; Label = local_label(LabelName)
      ) ->
        Link = Link0
    ; secttree_resolve(LabelName, Subs, Link)
    ).

% ---------------------------------------------------------------------------
% Labels defined by another manual
%
% Each manual writes the labels it defines to <output_name>.refs beside
% its output (see write_refs_index/1). A reference that names a manual
% -- @ref{ciaopp:Available abstract domains} -- is looked up in that
% manual's index.
%
% The index is a convenience, not a requirement. It is what lets html
% link to the exact page the label is on; without it the references
% still work, but pointing at the other manual rather than into it,
% and info does not need it at all, since "*note (ciaopp)Node::" is
% resolved by the reader when the document is read. Thus, a manual
% that has not been built yet costs some precision, but not
% correctness, and it saves warnings and dependencies.

:- use_module(library(read), [read/2]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(library(system), [file_exists/1]).

:- data ext_refs_loaded/1. % manual whose index has been read (or looked for)
:- data ext_ref/3.         % manual, label name (atom), link into it

:- export(clean_ext_refs/0).
clean_ext_refs :-
    retractall_fact(ext_refs_loaded(_)),
    retractall_fact(ext_ref(_,_,_)).

% Is this the manual being built? A reference naming it is not a
% reference to somewhere else.
:- export(own_manual/1).
own_manual(Manual) :-
    main_output_name(texinfo, Own), % (the name is backend-neutral)
    Own == Manual.

:- export(ext_ref_in/3).
:- pred ext_ref_in(Manual, Ref, Link) # "@var{Link} points at label
   @var{Ref} of @var{Manual}. Fails when that manual's index is not
   beside ours, or does not have the label; the caller then still has a
   reference, just a less precise one.".

ext_ref_in(Manual, Ref, Link) :-
    ensure_ext_refs(Manual),
    atom_codes(Name, Ref),
    ext_ref(Manual, Name, Link),
    !.

ensure_ext_refs(Manual) :-
    ( ext_refs_loaded(Manual) -> true
    ; assertz_fact(ext_refs_loaded(Manual)),
      atom_concat(Manual, '.refs', File),
      ( file_exists(File) ->
          ( catch(load_refs_file(File, Manual), _, true) -> true ; true )
      ; true
      )
    ).

load_refs_file(File, Manual) :-
    open(File, read, S),
    read(S, T),
    read_refs_terms(T, S, Manual),
    close(S).

read_refs_terms(end_of_file, _S, _Manual) :- !.
read_refs_terms(refs_entry(Name, Base, Kind), S, Manual) :- !,
    ( ext_label(Kind, Name, Label) ->
        assertz_fact(ext_ref(Manual, Name, link_to(Base, Label)))
    ; true
    ),
    read(S, T),
    read_refs_terms(T, S, Manual).
read_refs_terms(_, S, Manual) :- % refs_manual/1, comments, anything else
    read(S, T),
    read_refs_terms(T, S, Manual).

ext_label(global, Name, global_label(S)) :- atom_codes(Name, S).
ext_label(local,  Name, local_label(S)) :- atom_codes(Name, S).
