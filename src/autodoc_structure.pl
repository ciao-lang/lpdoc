:- module(autodoc_structure, [], [dcg, assertions, regtypes, basicmodes, fsyntax, datafacts]).

:- doc(title,"Handling the Document Structure").
:- doc(author,"Jose F. Morales").

%:- use_module(lpdoc(autodoc)).
:- use_module(library(pathnames), [path_splitext/3, path_basename/2]).
:- use_module(lpdoc(autodoc_filesystem), [srcext/1]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(terms), [atom_concat/2]).

:- use_module(lpdoc(autodoc_settings)).

% ---------------------------------------------------------------------------
% Parse the whole document structure (a tree)

% TODO: Add a regular type for doc_structure/1 (see @lib{doccfg})

% docstr_node(Mod, Base, ParentComponent, Mode)
%
% E.g. docstr_node('toplevel_doc', 'toplevel/toplevel_doc', ..., ...)
:- export(docstr_node/4).
:- data docstr_node/4.
% The source extension a node was written with. Before the extension
% was dropped here and the source was looked for again later by trying
% different extensions one by one. This loaded the wrong file if,
% e.g., doc_structure said 'foo.md', and 'foo.pl' existed next to it
% (see query_source/2 in docmaker).
:- data docstr_srcext/2.

:- export(docstr_srcext/2).

:- export(clean_docstr/0).
clean_docstr :-
    retractall_fact(docstr_node(_,_,_,_)),
    retractall_fact(docstr_srcext(_,_)).

:- export(parse_structure/0).
parse_structure :-
    clean_docstr,
    ( setting_value(doc_structure, S) ->
        parse_structure_(S, '__root__')
    ; true
    ).

:- export(standalone_docstr/1).
% docstr for a standalone target (passed with '-c' option to LPdoc)
standalone_docstr(Base) :-
    clean_docstr,
    parse_structure_(Base, '__root__').

parse_structure_(S, Parent) :- is_list(S), !,
    parse_structure_list(S, Parent).
parse_structure_(S0, Parent) :-
    ( S0 = S1-Ss ->
        true
    ; S1 = S0,
      Ss = [] % no descendants
    ),
    ( S1 = phony(S) -> Mode = phony
    ; S1 = phony_link(S, PhonyBase) -> Mode = phony_link(PhonyBase)
    ; S = S1, Mode = normal
    ),
    % Remove extension (if present), but remember it when it says which
    % of several sources of the same name was meant
    ( path_splitext(S, Base, Ext) ->
        ( srcext(Ext) -> assertz_fact(docstr_srcext(Base, Ext)) ; true )
    ; Base = S
    ),
    % TODO: This could be simplified (I have repeated that code in some places)
    path_basename(Base, Mod), % just the name (i.e., ../<name>)
%       display(user_error, docstr_node(Mod, Base, Parent, Mode)), nl(user_error),
    add_docstr_node(Mod, Base, Parent, Mode),
    parse_structure_(Ss, Mod).

add_docstr_node(Mod, Base, Parent, Mode) :-
    ( current_fact(docstr_node(Mod, Base, _, _)) ->
        % TODO: This condition should change if a hierarchical module system is implemented
        % TODO: Fix error reporting (this code is tried several times before exiting lpdoc)
        throw(autodoc_error("Duplicated ~w module in the doc_structure/1 definition.", [Base]))
    ; assertz_fact(docstr_node(Mod, Base, Parent, Mode))
    ).

parse_structure_list([], _) :- !.
parse_structure_list([S|Ss], Parent) :- !,
    parse_structure_(S, Parent),
    parse_structure_list(Ss, Parent).

is_list([]).    
is_list([_|_]). 

% ---------------------------------------------------------------------------
% Query mainmod and components.

:- export(get_mainmod/1).
get_mainmod := R :-
    docstr_node(R0, _, '__root__', _), !,
    R = R0.

:- export(get_mainmod_spec/1).
get_mainmod_spec := R :-
    docstr_node(_, R0, '__root__', _), !,
    R = R0.

:- export(all_component_specs/1).
% TODO: Change name? secondary_bases?
all_component_specs := Cs :-
    findall(C, component_spec(C), Cs0),
    Cs = Cs0.

component_spec(C) :- docstr_node(_, C, P, _), \+ P = '__root__'.

:- export(component_depth/2).
:- pred component_depth(+(atm, Mod), -(int, Depth))
   # "@var{Depth} is the number of components above @var{Mod} in
      @tt{doc_structure/1}, not counting the main one: 0 for its direct
      components (and for anything that is not a component).".
component_depth(Mod, Depth) :-
    ( docstr_node(Mod, _, Parent, _),
      docstr_node(Parent, _, ParentOfParent, _),
      \+ ParentOfParent = '__root__' ->
        component_depth(Parent, Depth0),
        Depth is Depth0+1
    ; Depth = 0
    ).


