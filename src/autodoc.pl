:- module(autodoc, [], [assertions, regtypes, dcg, basicmodes, fsyntax, datafacts]).

:- doc(title, "Documentation generation library").
:- doc(author, "Manuel Hermenegildo").
:- doc(author, "Jose F. Morales").

:- doc(module, "
   @cindex{automatic documentation library}

   This library provides some predicates which generate documentation
   automatically for a given documenation component (module, package,
   application, etc.), using the declarations and assertions used in
   the source itself as input (see the @lib{assertions} library).

   The output format @cindex{documentation format} in which the
   documentation is generated is defined by the backend modules
   (@lib{autodoc_texinfo}, @lib{autodoc_html}, @lib{autodoc_man},
   etc.).
").

% ---------------------------------------------------------------------------

:- use_module(library(format), [format_to_string/3]).
:- use_module(library(sort), [sort/2, keysort/2]).
:- use_module(engine(stream_basic)).
:- use_module(library(read), [read/2]).
:- use_module(library(aggregates), [findall/3]).

% Ciao libraries
:- use_module(library(compiler), [use_module/1]).
:- use_module(library(assertions/assrt_lib), [
    clause_read/7,
    assertion_read/9,
    assertion_body/7,
    use_pkg/2
]).
:- use_module(library(compiler/c_itf)).
:- use_module(lpdoc(autodoc_timing), [timed_sub/3]).
:- use_module(library(pathnames),
    [path_basename/2, path_dirname/2, path_splitext/3, path_concat/3]).
:- use_module(library(lists),
    [member/2, append/3, reverse/2, length/2, list_concat/2, select/3]).
:- use_module(library(terms), [atom_concat/2]).

% ---------------------------------------------------------------------------

% TODO: rename predicates in assertions_props
:- use_module(library(assertions/assertions_props),
        [predfunctor/1, propfunctor/1]).

% @var{X} is a definition for predicates
defkind_pred(X) :- predfunctor(X).
% @var{X} is a definition for properties
defkind_prop(X) :- propfunctor(X).

% ---------------------------------------------------------------------------

% Local libraries
:- use_module(library(doccfg/doccfg_props), [supported_option/1]).
:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_doctree)).
:- use_module(lpdoc(autodoc_refsdb)).
:- use_module(lpdoc(autodoc_parse)).
:- use_module(lpdoc(autodoc_index)).
:- use_module(lpdoc(comments), [version_descriptor/1, docstring/1,
    stringcommand/1, doc_id_type/3]).
:- use_module(lpdoc(autodoc_messages)).

% ===========================================================================

:- doc(section, "Output Directory Preparation").
% Make sure that the output directory for this target has been prepared
% TODO: move customization or options to each backend?

:- data output_dir_prepared/1.

:- export(reset_output_dir_db/0).
reset_output_dir_db :-
    retractall_fact(output_dir_prepared(_)).

:- export(ensure_output_dir_prepared/2).
:- pred ensure_output_dir_prepared(Backend, Opts) # "Ensure that the
   output directories for backend @var{Backend} are prepared.".
% Prepare the output directory (computes the output directory, makes
% sure it exists, and calls @pred{prepare_assets/2}).
ensure_output_dir_prepared(Backend, _) :-
    current_fact(output_dir_prepared(Backend)),
    !.
ensure_output_dir_prepared(Backend, Opts) :-
    assertz_fact(output_dir_prepared(Backend)),
    % Make sure that the output directory exists
    ensure_output_dir(Backend),
    %
    prepare_assets(Backend, Opts).

% TODO: Add multifile for prepare_assets?
:- use_module(lpdoc(autodoc_html_assets), [prepare_html_assets/2]).

% Copy the assets required for this output. This is specific to each
% backend (e.g. HTML assets)
%
prepare_assets(Backend, Opts) :- Backend = html, !,
    prepare_html_assets(Backend, Opts).
prepare_assets(_, _) :- !.

% ===========================================================================

% TODO: Add type to Opts (indices, lib-opts and paper-opts are missing!)
:- export(get_autodoc_opts/3).
:- pred get_autodoc_opts(Backend, Mod, Opts) : atm * atm * term
    => atm * atm * list(supported_option)
    #"Get the list of documentation options @var{Opts} for the
    @var{FileBase} file.".

get_autodoc_opts(_Backend, Mod, Opts) :-
    StartPage = ~setting_value_or_default(startpage),
    PaperType = ~setting_value_or_default(papertype),
    Indices = ~all_setting_values(index),
    %
    ( Mod = ~get_mainmod ->
        Opts0 = ~all_setting_values(doc_mainopts),
        % TODO: Should this be here? 
        % MH: agreed, not the right place; also, should be a NOTE
        % Complain about not defined values (only when documenting mainmod)
        warn_if_empty(Indices,
                  "No value specifed for 'index' setting, using defaults")
    ; Opts0 = ~all_setting_values(doc_compopts)
    ),
    Opts = [indices(Indices),
            paper_opts(StartPage, PaperType)|Opts0].

warn_if_empty(X, Msg) :-
    ( X == [] ->
        autodoc_message(note,"~s", [Msg])
    ; true
    ).

% ===========================================================================

:- doc(section, "Generate and Save the doctree for a Module").

:- export(autodoc_gen_doctree/5).
:- pred autodoc_gen_doctree(Backend, FileBase, FileExt, Opts, Mod)
    :: backend_id * filename_noext * atm * list(supported_option) * atm

# "@var{FileBase} is the module specifier of the source file being
   documented (without extension, @var{FileExt} is the source extension).
   The output is a file whose contents document the main
   file, based on any assertions present in that file.  The
   documentation is produced in the format given by @var{Backend} (the
   name of the output file also depends on @var{Backend}). The formats
   supported are given by @pred{backend_id/1}. @cindex{supported
   documentation formats}".

% indices(Indices)
% paper_opts(StartPage, PaperType)
%
%      @var{Indices} is a list of index names (the @concept{indices
%      generated automatically}). @var{StartPage} is the page number
%      of the first page of the manual. This can be useful if the
%      manual is to be included in a larger document or set of
%      manuals.

% Note on performance:
%   For the average module, doctree scan and write is fast. The
%   slowest part is reading the source file.
%
% TODO: Profile the source reader; time may be wasted looking at
%       dependencies, whose cached information is possibly discarded
%       from one execution to the other. --JF

autodoc_gen_doctree(Backend, FileBase, FileExt, Opts, Mod) :-
    autodoc_message(progress,"Generating ~w documentation for ~w", [Backend, FileBase]),
    timed_sub(read_src, FileBase,
              docst_new_with_src(Backend, FileBase, FileExt, Opts, DocSt)),
    %
    docst_filetype(DocSt, FileType),
    autodoc_message(verbose, "File being documented as '~w'", [FileType]),
    get_mod_comment(DocSt, ModCommentR, Changes),
    get_last_version(Changes, Version, GlobalVers, DocSt),
    %
    timed_sub(fmt_module, FileBase,
              fmt_module(DocSt, ModCommentR, Changes, Version, GlobalVers, ModuleR)),
    % Register document info
    register_main_logo(DocSt),
    register_main_title(Version, DocSt),
    register_main_version(GlobalVers, DocSt),
    register_main_source(DocSt),
    %
    timed_sub(save_dr, FileBase, doctree_scan_and_save(ModuleR, Mod, DocSt)),
    % TODO: This generates the infoindex if necessary; generalize for other formats
    ( % FileExt = '.pl',
      docst_currmod_is_main(DocSt),
      Backend = texinfo ->
        fmt_infodir_entry(DocSt, GlobalVers, Mod)
    ; true
    ),
    %
    autodoc_message(verbose,"Done generating ~w documentation for ~w", 
                    [Backend, FileBase]),
    flush_output(user),
    !.
autodoc_gen_doctree(_, FileBase, _, _, _) :-
    autodoc_message(error,"Formatting ~w could not be completed", [FileBase]).

% Scan the references, save them, and save the doctree.
doctree_scan_and_save(_, _, DocSt) :-
    docst_backend(DocSt, nil), % Do nothing for 'nil' backend
    !.
doctree_scan_and_save(R, Mod, DocSt) :-
    doctree_scan_and_save_refs(R, DocSt),
    docst_backend(DocSt, Backend),
    absfile_for_subtarget(Mod, Backend, dr, RFile),
    doctree_save(RFile, R).

register_main_logo(DocSt) :-
    ( docst_currmod_is_main(DocSt),
      Logo = ~get_doc(logo, dofail, DocSt) ->
        docst_mdata_assertz(main_logo(Logo), DocSt)
    ; true
    ).

register_main_version(GlobalVers, DocSt) :-
    ( docst_currmod_is_main(DocSt),
      is_version(GlobalVers) ->
        docst_mdata_assertz(main_globalvers(GlobalVers), DocSt)
    ; true
    ).

% The source of the manual (if it is in a bundle): its bundle, version
% and commit, for the html metadata
register_main_source(DocSt) :-
    ( docst_currmod_is_main(DocSt),
      main_bundle_source(Bundle, Vers, Id, Desc, Date) ->
        docst_mdata_assertz(main_source(Bundle, Vers, Id, Desc, Date), DocSt)
    ; true
    ).

main_bundle_source(Bundle, Vers, Id, Desc, Date) :-
    get_parent_bundle(Bundle),
    Vers = ~bundle_version(Bundle),
    commit_info(Bundle, id, Id),
    commit_info(Bundle, desc, Desc),
    commit_info(Bundle, date, Date).

% The commit of a bundle, for version notes: "commit <short id>, <date>"
commit_note(Bundle, Note) :-
    commit_info(Bundle, id, Id),
    commit_info(Bundle, date, Date),
    ShortId = ~atom_prefix(Id, 10),
    Day = ~atom_prefix(Date, 10), % (YYYY-MM-DD)
    Note = ~atom_concat(['commit ', ShortId, ', ', Day]).

% The first N characters of A (all, if shorter)
atom_prefix(A, N) := P :-
    atom_codes(A, Cs),
    length(Ps, N),
    ( append(Ps, _, Cs) -> atom_codes(P, Ps) ; P = A ).

% (fails if unknown)
commit_info(Bundle, Field, Value) :-
    catch(bundle_commit_info(Bundle, Field, Value0), _, fail),
    Value0 \== 'Unknown',
    Value = Value0.

:- use_module(library(bundle/bundle_info), [bundle_version/2]).
:- use_module(library(version_strings), [version_parse/4]).
:- use_module(ciaobld(bundle_hash), [bundle_commit_info/3]).

register_main_title(Version, DocSt) :-
    ( docst_currmod_is_main(DocSt) ->
        compose_main_title(Version, DocSt, MainTitleR),
        docst_mdata_assertz(main_title(MainTitleR), DocSt)
    ; true
    ).

% This is the title of the manual, including version number and
% subtitle (e.g., for the web page window title)
compose_main_title(Version, DocSt, MainTitleR) :-
    TitleR0 = ~get_doc(title, ignore, DocSt),
    ( is_nonempty_doctree(TitleR0) ->
        TitleR = TitleR0
    ; % Without a @title there is still a window to name, and the file name
      % is the only name at hand. Note that this is not used as a printed
      % title of the document itself (see title_for_module_type/3).
      docst_modname(DocSt, NDName),
      TitleR = string_esc(~atom_codes(NDName))
    ),
    MainTitleR = [TitleR|MainTitleR0],
    ( version_numstr(Version, VerStr) ->
        MainTitleR0 = [string_esc(" v"), string_esc(VerStr)|MainTitleR1]
    ; MainTitleR0 = MainTitleR1
    ),
    % (so that documents that differ only in their subtitle, e.g., two
    % versions of some notes, can be told apart)
    SubtitleRs = ~get_doc(subtitle, ignore, DocSt),
    ( SubtitleRs = [] ->
        MainTitleR1 = []
    ; MainTitleR1 = [raw(" &mdash; ")|SubtitleR],
      join_doctrees(SubtitleRs, string_esc(" "), SubtitleR)
    ).

join_doctrees([R], _Sep, [R]) :- !.
join_doctrees([R|Rs], Sep, [R, Sep|Rs1]) :-
    join_doctrees(Rs, Sep, Rs1).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Get module documentation"). % (including changelog)

% TODO: doc_interface and mod_comment should be treated *together* so that we can
%   interleave text and module comments 
% TODO: only once, may modify state
get_mod_comment(DocSt, ModCommentR, Changes) :-
    % Module contents: extract from plain_content or module doc
    ( docst_mvar_get(DocSt, plain_content, Text) ->
        parse_docstring(DocSt, Text, ContentR0),
        ContentR = ~preproc_doctree(ContentR0),
        ModCommentR0 = ContentR
    ; ModCommentR0 = ~preamble_mod_doc(DocSt)
    ),
    % Extract changelog (if available)
    get_changelog(DocSt, ModCommentR0, ModCommentR, Changes).

% The ":- doc(module, ...)" text that belongs at the top. Normally that
% is all of it; in section mode only what is written ahead of the first
% section, since the rest is placed where it was written (see
% mod_doc_items/3).
preamble_mod_doc(DocSt) := R :-
    ( section_mode ->
        preamble_mod_decls(Ms),
        findall(TextR,
                ( member(mod(Text, Loc, _Pos), Ms),
                  parse_docstring_loc(DocSt, Loc, Text, TextR)
                ),
                R)
    ; R = ~get_doc(module, note, DocSt)
    ).

% The module text written from the first section onwards, as items for
% the position-ordered stream.
mod_doc_items(DocSt, Ps, Ps0) :-
    ( section_mode ->
        sectioned_mod_decls(Ms),
        findall(Pos-Item,
                ( member(mod(Text, Loc, Pos), Ms),
                  parse_docstring_loc(DocSt, Loc, Text, TextR),
                  Item = item(text, TextR)
                ),
                Items)
    ; Items = []
    ),
    append(Items, Ps0, Ps).

% The text and the sections of the file, in the order they were read,
% which is the order in which they were written. Note that position
% (line numbers) cannot be uded to order them because everything that
% comes out of one doccomment is recorded at the same line. 
doc_text_decl(D) :-
    ( clause_read(_, 1, doc(Id, Text), _, S, LB, LE)
    ; clause_read(_, 1, comment(Id, Text), _, S, LB, LE)
    ),
    ( source_section_level(Id, _Level) ->
        D = sect
    ; Id == module ->
        doc_pos(S, LB, Pos),
        D = mod(Text, loc(S, LB, LE), Pos)
    ; fail
    ).

% The text ahead of the first section: the preamble.
preamble_mod_decls(Ms) :-
    findall(D, doc_text_decl(D), Ds),
    preamble_mod_decls_(Ds, Ms).

preamble_mod_decls_([], []).
preamble_mod_decls_([D|Ds], Ms) :-
    ( D == sect -> Ms = []
    ; Ms = [D|Ms0], preamble_mod_decls_(Ds, Ms0)
    ).

% The text from the first section onwards, which is placed where written.
sectioned_mod_decls(Ms) :-
    findall(D, doc_text_decl(D), Ds),
    sectioned_mod_decls_(Ds, no, Ms).

sectioned_mod_decls_([], _Seen, []).
sectioned_mod_decls_([D|Ds], Seen, Ms) :-
    ( D == sect -> sectioned_mod_decls_(Ds, yes, Ms)
    ; Seen == yes -> Ms = [D|Ms0], sectioned_mod_decls_(Ds, Seen, Ms0)
    ; sectioned_mod_decls_(Ds, Seen, Ms)
    ).

% Peek some special commands (e.g, title, in plain filetype)
% TODO: ad-hoc... design a better way
preproc_doctree([X|Xs]) := Ys :-
    plain_doc_cmd(X, Id, R, _), !,
    assertz_fact(custom_doc(Id, R)),
    Ys = ~preproc_doctree(Xs).
preproc_doctree([X|Xs]) := [Y|Ys] :- !,
    Y = ~preproc_doctree(X),
    Ys = ~preproc_doctree(Xs).
preproc_doctree(X) := X.

% Extract changes from both changelog section and doc(version(...),_).
% Sort in reverse order.
get_changelog(DocSt, ModCommentsR, ModCommentsR2, SChanges) :-
    extract_changelog(ModCommentsR, 1, DocSt, ModCommentsR2, Changes, Changes0),
    get_doc_changes(DocSt, Changes0),
    sort(Changes, SChanges0),
    reverse(SChanges0, SChanges).

% Extract changelog from doctree R0 the Changelog and obtain R (without that section).
% Only one changelog section is supported (any other is ignored).
extract_changelog(R0, Level, DocSt, R, Chgs, Chgs0) :- ( R0 = [] ; R0 = [_|_] ), !,
    extract_changelog_(R0, Level, DocSt, R, Chgs, Chgs0).
extract_changelog(R0, Level, DocSt, R, Chgs, Chgs0) :- 
    R0 = section_env(_SecProps, _SectLabel, TitleR, Body),
    doctree_to_rawtext(TitleR, DocSt, Title),
    parse_changelog_title(Level, Entry, Title, []),
    !,
    R = [],
    ( Entry = changelog -> % the changelog section
        extract_changelog(Body, 2, DocSt, _, Chgs, Chgs0)
    ; Chgs = [change(Entry, Body)|Chgs0] % assume version/2
    ).
extract_changelog(R, _Level, _DocSt, R, Chgs, Chgs).

extract_changelog_([], _Level, _DocSt, [], Chgs, Chgs).
extract_changelog_([X|Xs], Level, DocSt, [Y|Ys], Chgs, Chgs0) :-
    extract_changelog(X, Level, DocSt, Y, Chgs, Chgs1),
    extract_changelog_(Xs, Level, DocSt, Ys, Chgs1, Chgs0).

% Support for https://common-changelog.org/:
%   "# Changelog" (section)
%   "## [Version] - Date" (subsection)
parse_changelog_title(1, Entry) --> spaces_or_tabs, "Changelog", spaces_or_tabs, !,
    { Entry = changelog }.
parse_changelog_title(2, Entry) --> spaces_or_tabs, parse_changelog_version(Vers), spaces_or_tabs, !,
    { Entry = Vers }.

% ---------------------------------------------------------------------------

:- doc(subsection, "_Format Authors").

get_authors(DocSt) := AuthorRs :-
    ( docst_opt(no_authors, DocSt) ->
        AuthorRs=[]
    ; AuthorRs0 = ~get_doc(author, note, DocSt),
      ( docst_currmod_is_main(DocSt) ->
          % Do not add defauthor in this case
          % (this is the cover!)
          cover_author_lines(AuthorRs0, AuthorRs1)
      ; add_author_defs(AuthorRs0, DocSt, AuthorRs1)
      ),
      % TODO: good idea?
      CreditsRs = ~get_doc(credits, ignore, DocSt),
      AuthorRs = ~append(AuthorRs1, CreditsRs)
    ).

% Author may be written with line breaks in it, e.g., to put an
% affiliation under a name: 
%
%     :- doc(author, "Ada Lovelace@br Analytical Engine Dept.").
%
% On the cover each line becomes an author of its own. @author in
% texinfo is a line command and thus ends at the break. The other back
% ends put each author on its own line anyway.
%
cover_author_lines([], []).
cover_author_lines([A|As], Rs) :-
    ( A = [_|_] -> break_at_br(A, Ls) ; Ls = [A] ),
    append(Ls, Rs0, Rs),
    cover_author_lines(As, Rs0).

break_at_br([], []) :- !.
break_at_br(Xs, [Line|Ls]) :-
    take_to_br(Xs, Line, Rest),
    break_at_br(Rest, Ls).

take_to_br([], [], []).
take_to_br([X|Xs], Line, Rest) :-
    ( X = br(_) ->
        Line = [], Rest = Xs
    ; Line = [X|Line0],
      take_to_br(Xs, Line0, Rest)
    ).

add_author_defs([], _DocSt, []).
add_author_defs([A|As], DocSt, [B|Bs]) :-
    ( doctree_to_rawtext(A, DocSt, A1),
      remove_author_details(A1, Name0) ->
        % TODO: special commands (like accents) are lost here!
        Name = raw(Name0)
    ; % do nothing, no extra info
      Name = A
    ),
    B = defauthor(local_label(_), Name, A),
    add_author_defs(As, DocSt, Bs).

% ---------------------------------------------------------------------------

:- use_module(lpdoc(autodoc_texinfo), [infodir_base/2]).

:- doc(subsection, "Format infoindex").

:- export(fmt_infodir_entry/3).
% TODO: Generalize for other backends, not just info
:- pred fmt_infodir_entry(DocSt, Version, Mod)
    : docstate * term * filename_noext
# "Generates a one line description (ASCII) of the application or library
   in a file for the directory of @tt{emacs info} manuals.".

fmt_infodir_entry(DocSt, Version, Mod) :-
    % TODO: Do not generate if not necessary (e.g. readme files...)
    autodoc_message(progress, "Generating info index"),
    docst_backend(DocSt, Backend),
    main_output_name(Backend, InfoBase),
    % ( docst_opt(no_version, DocSt) ->
    %     docst_modname(DocSt, NDName),
    %     InfodirName = NDName
    % ; InfodirName = InfoBase % TODO: Not very nice...
    % ),
    % TODO: instead, get a short pretty name for the manual? (that should be used somewhere else too)
    main_output_name_novers(InfodirName),
    %
    atom_codes(InfodirName, InfodirNameS),
    atom_codes(InfoBase, InfoBaseS),
    %
    get_default_title(DocSt, TitleR),
    infodir_version(Version, VersionR),
    %
    % TODO: reuse menu_link?
    R = [raw("* "), raw(InfodirNameS), raw(": ("), raw(InfoBaseS), raw("). "),
         TitleR, VersionR, raw("."), raw_nl],
    % Write the doctree contents of what will be in the '.infoindex' file
    % (note: see @pred{fmt_infodir_entry2} for more details)
    infodir_base(Mod, ModInfodir),
    %
    docst_set_currmod(DocSt, ModInfodir, DocSt1),
    doctree_scan_and_save(R, ModInfodir, DocSt1),
    %
    autodoc_message(verbose, "Done generating info index"),
    flush_output(user).

get_default_title(DocSt, TitleR) :-
    TitleR0 = ~get_doc(title, ignore, DocSt),
    ( is_nonempty_doctree(TitleR0) ->
        TitleR = TitleR0
    ; docst_modname(DocSt, NDName),
      atom_codes(NDName, NDNameS),
      TitleR = [raw(NDNameS), raw(" Reference Manual")]
    ).

% (only version)
infodir_version(Version, VersionR) :-
    ( version_numstr(Version, VerStr) -> 
        VersionR = [raw(" ("), raw(VerStr), raw(")")]
    ; VersionR = []
    ).

% (version and date)
%% infodir_version(Version, VersionR) :-
%%      ( version_date(Version, Date),
%%        version_numstr(Version, VerStr)
%%      -> 
%%          format_to_string("~w", [Date], DateStr),
%%          VersionR = [raw(" (version "),
%%                      raw(VerStr), raw(" of "),
%%                      raw(DateStr), raw(")")]
%%      ; VersionR = []
%%      ).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Version Extraction").
% TODO: Merge with bundle/bundle_info.pl
% TODO: This could be extended to extract version info other revision
%       control system (such as SVN, GIT, Hg)

get_last_version(Changes, Version, GlobalVers, DocSt) :-
    ( docst_opt(no_version, DocSt) ->
        Version = [], GlobalVers = []
    ; docst_filetype(DocSt, FileType), FileType = part ->
        Version = [], GlobalVers = []
    ; docst_mvar_get(DocSt, dir, dir(Dir)),
      get_last_version_(Changes, Version0, GlobalVers0, Dir, DocSt),
      ( docst_currmod_is_main(DocSt) ->
          bundle_version_note(Version0, GlobalVers0, Version, GlobalVers)
      ; Version = Version0, GlobalVers = GlobalVers0
      )
    ).

% Complete the version of a manual in a bundle with its commit: the
% commit of an unreleased version, or the bundle version and commit if
% there is no version (no changelog)
bundle_version_note(Version0, GlobalVers0, Version, GlobalVers) :-
    ( is_version(GlobalVers0) ->
        ( version_date(GlobalVers0, unreleased(Desc)), var(Desc),
          get_parent_bundle(Bundle),
          commit_note(Bundle, Desc0) ->
            Desc = Desc0 % (also in Version0 and the changelog)
        ; true
        ),
        Version = Version0, GlobalVers = GlobalVers0
    ; get_parent_bundle(Bundle),
      VersAtm = ~bundle_version(Bundle),
      version_parse(VersAtm, Major, Minor, Patch),
      commit_note(Bundle, Desc) ->
        GlobalVers = version(Major*Minor+Patch, commit(Desc), []),
        ( is_version(Version0) -> Version = Version0 ; Version = GlobalVers )
    ; Version = Version0, GlobalVers = GlobalVers0
    ).

get_last_version_(Changes, Version, GlobalVers, Dir, DocSt) :-
    % TODO: Indeed, directory in 'version_maintenance' could be
    %       avoided if automatic Manifest.pl detection is
    %       implemented. The version_maintenance directory is
    %       indeed the bundle directory.
    get_doc(version_maintenance, dofail, DocSt, dir(VDir)),
    !,
    %% version maintained in dir (computed relative to .pl file Dir!)
    path_concat(Dir, VDir, DirVDir),
    path_concat(DirVDir, 'GlobalChangeLog', ChangeLogFile),
    autodoc_message(verbose, "Getting global version from ~w", [ChangeLogFile]),
    ( file_exists(ChangeLogFile) ->
        open(ChangeLogFile, read, CLFS),
        read(CLFS, (:- doc(GlobalVers, _))),
        close(CLFS)
    ; autodoc_message(warning,
            "Version file ~w not found, using version comments in file",
            [ChangeLogFile]),
      GlobalVers = Version
    ),
    get_last_local_version(Changes, Version, DocSt).
get_last_version_(Changes, Version, Version, _Dir, DocSt) :-
    %% else, component or version maintained in doc/2 decls in file
    get_last_local_version(Changes, Version, DocSt).

get_last_local_version(Changes, Version, DocSt) :-
    %% get last version in doc/2 decls in file
    autodoc_message(verbose, "Getting local version from file"),
    ( Changes = [change(LVersion, _)|_] ->
        Version = LVersion
    ; ( setting_value(comment_version, yes) ->
          docst_inputfile(DocSt, I),
          autodoc_message(note, loc(I, 1, 1),
            "No "":- doc(version(...),...)"" declaration found", [])
      ; true
      ),
      Version = []
    ).

:- use_module(library(system), [file_exists/1]).

%% ---------------------------------------------------------------------------

:- doc(subsection, "_Document Module").

:- doc(fmt_module(DocSt,ModCommentR,Changes,Version,GlobalVers,ModR),
   "This predicate defines the first part of the format of the main
   file of a manual, the introduction, and some auxiliary information.

   @var{Version} is the version of the first @pred{doc/2} entry which
   specifies a version number (which should be the current
   version). This is the version of the last local
   change. @var{GlobalVers} is the global version.
   ").

% @var{StartPage} is the page number of the first page of the manual.
%
% @var{Name} is the name of the application (taken from the name of
% the input file). @var{NDName} is the same, but without @tt{_doc},
% if applicable. 

:- pred fmt_module(DocSt,ModCommentR,Changes,Version,GlobalVers,ModR)
    : (docstate(DocSt), version_descriptor(Version),
       version_descriptor(GlobalVers), doctree(ModR)).

fmt_module(DocSt, _ModCommentR, _Changes, _Version, GlobalVers) := ModR :- docst_backend(DocSt, man), !,
    ModR = ~fmt_module_man(DocSt, GlobalVers).
fmt_module(DocSt, ModCommentR, Changes, Version, GlobalVers) := ModR :-
    fmt_module_(DocSt, ModCommentR, Changes, Version, GlobalVers, SecProps, DocR),
    ModR = ~fmt_top_section(SecProps, DocR, DocSt).

fmt_module_(DocSt, ModCommentR, Changes, Version, GlobalVers, SecProps00, DocR) :-
    docst_currmod_is_main(DocSt),
    !,
    CopyrightR = ~get_mod_doc(copyright, DocSt),
    % TODO: The right order for non-body sections may depend on
    %       the size of each part. For example, in a book the
    %       acknowledgment part may appear before the
    %       intruduction, while in a paper it can appear at the
    %       end (JFMC)
    AppendixR = ~fmt_appendix(DocSt),
    AckR = ~fmt_acknowledges(DocSt),
    ( docst_backend(DocSt, html) ->
        % TODO: Move the appendix and/or acknowledges to a separate page?
        BugsR = ~fmt_bugs(yes(bugs), DocSt),
        ChangesR = ~fmt_changes(yes(changelog), Changes, DocSt),
        IntroExtraR = [AppendixR, AckR],
        ExtraR = [BugsR, ChangesR]
    ; BugsR = ~fmt_bugs(no, DocSt),
      ChangesR = ~fmt_changes(no, Changes, DocSt),
      IntroExtraR = [AppendixR, AckR, BugsR, ChangesR],
      ExtraR = []
    ),
    %
    fmt_introduction(ModCommentR, IntroExtraR, DocSt, IntroR, AfterIntroR),
    ComponentsR = ~fmt_components(DocSt),
    BiblioR = ~fmt_biblio(DocSt),
    IndicesR = ~fmt_indices(DocSt),
    ( docst_backend(DocSt, html) ->
        SearchR = ~fmt_search(DocSt)
    ; SearchR = []
    ),
    %
    cover_prop(CopyrightR, GlobalVers, DocSt, CoverProp),
    SecProps00 = [CoverProp, level(0)],
    %
    SummaryR = ~fmt_summary(Version, DocSt), % TODO: summary should not be in the TOC
    CopyrightR2 = ~fmt_copyright(CopyrightR, DocSt),
    %
    TocR = ~fmt_full_toc(DocSt),
    %
    DocR = ~doctree_simplify([
        SummaryR, CopyrightR2,
        TocR,
        IntroR, AfterIntroR, ExtraR, ComponentsR,
        BiblioR, IndicesR, SearchR
    ]).
fmt_module_(DocSt, ModCommentR, Changes, Version, GlobalVers, SecProps00, DocR) :-
    % Contents inside the cartouche
    IdxR = ~module_idx(DocSt),
    AuthorR = ~fmt_authors(~get_authors(DocSt)),
    VerR = ~fmt_version(Version, GlobalVers),
    % 
    StabilityR = ~fmt_stability(DocSt),
    %
    CommentR2 = [AuthorR, VerR,
                 ~add_lines(StabilityR),
                 ~add_lines(ModCommentR)],
    %
    ( docst_filetype(DocSt, FileType),
      docst_backend(DocSt, texinfo),
      FileType = part ->
        ( has_section_env(CommentR2) ->
            % A texinfo sectioning command cannot appear inside an
            % environment, and the cartouche is one: boxing this
            % comment would make tex fail on its first section.
            docst_currmod(DocSt, CurrMod),
            autodoc_message(warning,
                "the comment of part ~w contains sections, so it is not "||
                "enclosed in a cartouche (a texinfo section cannot appear "||
                "inside an environment)", [CurrMod]),
            CommentR = CommentR2
        ; % TODO: Good idea?
          CommentR = optional_cartouche(CommentR2)
        )
    ; CommentR = CommentR2
    ),
    % Show subparts (first level of TOC subtree)
    ( hidden_block(toc, DocSt) -> TocR = [] ; TocR = show_toc(subparts) ),
    %
    parts(ModuleUsageR, DefsR, ModuleDepsR) = ~doc_interface(DocSt),
    AppendixR = ~fmt_appendix(DocSt),
    AckR = ~fmt_acknowledges(DocSt),
    BugsR = ~fmt_bugs(no, DocSt),
    ChangesR = ~fmt_changes(no, Changes, DocSt),
    %
    % The document may say where any of these parts should go, with
    % @interface and the rest; the ones it does not mention stay where
    % they have always been. The definitions are not among them: in
    % section mode the file already places them, and otherwise they
    % follow the interface as before.
    drop_hidden_blocks([toc-TocR, interface-ModuleUsageR,
                        imports-ModuleDepsR, appendix-AppendixR, ack-AckR,
                        bugs-BugsR, changelog-ChangesR], DocSt, Blocks),
    place_blocks([CommentR, DefsR], Blocks, [PlacedCommentR, PlacedDefsR],
                 Unplaced),
    InterfaceR = ~block_of(interface, Unplaced),
    defs_separator(InterfaceR, PlacedDefsR, SepR),
    DocR = ~doctree_simplify([
        IdxR, PlacedCommentR,
        ~block_of(toc, Unplaced),
        InterfaceR,
        SepR,
        PlacedDefsR,
        ~block_of(imports, Unplaced),
        ~block_of(appendix, Unplaced),
        ~block_of(ack, Unplaced),
        ~block_of(bugs, Unplaced),
        ~block_of(changelog, Unplaced)
    ]),
    SecProps00 = [].

fmt_top_section(SecProps0, DocR, DocSt) := ModR :-
    TitleR = ~get_doc(title, note, DocSt),
    title_for_module_type(TitleR, DocSt, TitleR2),
    %
    SectLabel = global_label(_),
    %
    ( docst_currmod_is_main(DocSt) -> % main file
        docst_opt(paper_opts(StartPage, PaperType), DocSt),
        SecProps2 = [paper_opts(StartPage, PaperType)|SecProps0]
    ; % not main file
      SecProps2 = [level(1)|SecProps0]
    ),
    Pragmas = ~get_doc(pragma, ignore, DocSt), % TODO: Do in other way?
    SecProps3 = [pragmas(Pragmas)|SecProps2],
    %
    SecProps4 = SecProps3,
    % docst_filetype(DocSt, FileType2),
    % SecProps4 = [file_type(FileType2)|SecProps3], % TODO: remove; unused
    %
    ModR0 = section_env([file_top_section|SecProps4], SectLabel, TitleR2, DocR),
    insert_show_toc(ModR0, DocSt, ModR).

cover_prop(CopyrightR, GlobalVers, DocSt, CoverProp) :-
    AuthorRs = ~get_authors(DocSt),
    %
    ( is_version(GlobalVers) ->
        gen_version_note(GlobalVers, GlobalVersR),
        gen_short_version_note(GlobalVers, GlobalVersShortR)
    ; GlobalVersR = nop,
      GlobalVersShortR = nop
    ),
    SubtitleRs = ~get_doc(subtitle, ignore, DocSt),
    SubtitleExtraRs = ~get_doc(subtitle_extra, ignore, DocSt),
    AddressRs = ~get_doc(address, ignore, DocSt),
    CoverProp = coversec(SubtitleRs,
                         SubtitleExtraRs,
                         AuthorRs,
                         AddressRs,
                         GlobalVersShortR,
                         GlobalVersR,
                         CopyrightR).

fmt_introduction(ModCommentR, IntroExtra, DocSt, IntroR, AfterIntroR) :-
    StabilityR = ~fmt_stability(DocSt),
    parts(ModuleUsageR, DefsR, ModuleDepsR) = ~doc_interface(DocSt),
    %
    % As in fmt_module_/7: let the document place the interface and the
    % imports if it says where they go.
    drop_hidden_blocks([interface-ModuleUsageR, imports-ModuleDepsR],
                       DocSt, Blocks),
    place_blocks([ModCommentR, DefsR], Blocks,
                 [PlacedCommentR, PlacedDefsR], Unplaced),
    IntroInterfaceR = ~block_of(interface, Unplaced),
    defs_separator(IntroInterfaceR, PlacedDefsR, IntroSepR),
    IntroR0 = [~add_lines(StabilityR),
               ~add_lines(PlacedCommentR),
               IntroInterfaceR,
               IntroSepR,
               PlacedDefsR,
               ~block_of(imports, Unplaced)|IntroRest],
    ( intro_in_cover(DocSt) ->
        % Do not emit a section for the introduction
        IntroRest = [],
        AfterIntroR = [IntroExtra],
        IntroR = IntroR0
    ; % Emit a section for the introduction
      IntroProps0 = [level(1),subfile('intro')],
      ( docst_no_components(DocSt)
        % \+ docst_backend(DocSt, html) -> % TODO: strange output in html
        ->
          IntroProps = [unnumbered|IntroProps0],
          docst_modname(DocSt, NDName),
          atom_codes(NDName, IntroTitle),
          OtherInIntro = no
      ; IntroProps = IntroProps0,
        IntroTitle = "Introduction",
        OtherInIntro = yes
      ),
      ( OtherInIntro = yes ->
          IntroRest = [IntroExtra], AfterIntroR = []
      ; IntroRest = [], AfterIntroR = [IntroExtra]
      ),
      IntroR = section_env(
                 IntroProps,
                 global_label(_),
                 string_esc(IntroTitle),
                 IntroR0)
    ).

% TODO: revisit rules here
intro_in_cover(DocSt) :- % avoid in texinfo (pdf looks ugly)
    docst_backend(DocSt, Backend),
    Backend = texinfo,
    !,
    fail.
intro_in_cover(_DocSt) :- custom_html_layout, !.
% TODO: MH: Testing this. Useful for html documents: have introductory text in first page if no summary.
intro_in_cover(DocSt) :- doctree_is_empty(~get_mod_doc(summary, DocSt)), !.
intro_in_cover(DocSt) :- single_file_doc(DocSt).

single_file_doc(_DocSt) :- all_component_specs([]). % no components, only one main module
    
% Leave the document untitled when it does not provide a @title, instead of
% falling back to the file name? Only for a standalone document in html,
% where the title is a cover block (a slide of its own, in slides mode) that
% can simply be left out. In texinfo the title is structural --- it names the
% top node, the running header and the table of contents entry --- so there
% the file name is still used as a last resort.
omit_missing_title(DocSt) :-
    single_file_doc(DocSt),
    docst_backend(DocSt, html).

% Use a copyright section?
use_copyright_section(DocSt) :-
    docst_backend(DocSt, html).
% Place the summary text in the cover
summary_in_cover(DocSt) :-
    docst_backend(DocSt, Backend),
    ( Backend = html -> true
    ; Backend = texinfo -> true
    ; fail
    ).
% Add the full table of contents as a section
show_full_toc(DocSt) :-
    % TODO: allow a full TOC in a website? (this is useful as a website directory)
    \+ custom_html_layout,
    docst_backend(DocSt, html).

module_idx(DocSt) := IdxR :-
    docst_filetype(DocSt, FileType),
    ( FileType \== part,
      ( FileType = application ->
          TI = apl
      ; TI = lib
      ),
      docst_has_index(TI, DocSt) ->
        docst_modname(DocSt, NDName),
        atom_codes(NDName, NDNameC),
        % note: use a global_label(_) for anchor id since we point to the module itself
        IdxR = idx_env(def, TI, global_label(_), string_esc(NDNameC), [])
    ; IdxR = nop
    ).

fmt_authors(AuthorRs) := R :-
    ( AuthorRs = [] -> R = []
    ; fmt_commas_period(AuthorRs, AuthorListR),
      R = [raw_nl,
           bf(string_esc("Author(s):")),
           string_esc(" "),
           AuthorListR, p("")]
    ).

title_for_module_type(TitleR, DocSt, TitleR2) :-
    docst_filetype(DocSt, FileType),
    ( doctree_is_empty(TitleR) ->
        docst_modname(DocSt, NDName),
        atom_codes(NDName, NTitle),
        ( omit_missing_title(DocSt) ->
            % A standalone document is not a part of anything, so there is
            % nothing here for the file name to be naming: printing it as the
            % title of the document (a title slide of its own, in slides) is
            % worse than printing no title at all. It is still used to name
            % the window, see compose_main_title/3.
            empty_doctree(TitleR2)
        ; single_file_doc(DocSt) ->
            TitleR2 = string_esc(NTitle)
        ; docst_currmod_is_main(DocSt) ->
            TitleR2 = [string_esc(NTitle), string_esc(" Reference Manual")]
        ; FileType = application ->
            TitleR2 = [string_esc(NTitle), string_esc(" (application)")]
        ; FileType = documentation ->
            TitleR2 = [string_esc(NTitle), string_esc(" (documentation)")]
        ; FileType = part ->
            TitleR2 = string_esc(NTitle)
        ; TitleR2 = [string_esc(NTitle), string_esc(" (library)")]
        )
    ; TitleR2 = TitleR
    ).

fmt_components(_DocSt, ComponentsR) :-
    all_component_specs(Components),
    gen_components_include(Components, ComponentsR).

:- use_module(library(pathnames), [path_basename/2]).

gen_components_include([],                      []).
gen_components_include([Component0|Components], [CR|CsR]) :-
    path_basename(Component0, Base),
    CR = component_link(Base),
    gen_components_include(Components, CsR).

gen_short_version_note(Version, R) :-
    version_string(Version, VersionStr),
    R = [string_esc("Version "), string_esc(VersionStr)].

gen_version_note(Version, R) :-
    version_string(Version, VersionStr),
    R = [sp("1"),
         string_esc("This documentation corresponds to version "),
         string_esc(VersionStr),
         string_esc("."),
         raw_nl].

fmt_version(Version, GlobalVers) := [Rov1, Rov2] :-
    gen_opt_version_field("Version:", GlobalVers, Rov1),
    ( Version == GlobalVers -> Rov2 = []
    ; gen_opt_version_field("Version of last change:", Version, Rov2)
    ).

gen_opt_version_field(Text, Version, R) :-
    ( is_version(Version) ->
        version_string(Version, VersionStr),
        R = [raw_nl,
             bf(string_esc(Text)),
             string_esc(" "),
             string_esc(VersionStr),
             raw_nl]
    ; R = []
    ).

% TODO: replace man_page by a more generic entry
fmt_module_man(DocSt, GlobalVers) := ModR :-
    % Generates a brief description of the application or library in
    % @concept{unix man format}.
    docst_filetype(DocSt, FileType),
    ( FileType = application ->
        % TODO: Should 'S' be 'I' here?
        % TODO: Move this to a package instead?
        ( clause_read(_, usage_message(_), true, _, S, LB, LE) ->
            Loc = loc(S, LB, LE),
            UsageString = "@includefact{usage_message/1}",
            parse_docstring_loc(DocSt, Loc, UsageString, UsageR)
        ; autodoc_message(note, 'No usage_message/1 fact found for application'),
          UsageR = []
        )
    ; UsageR = []
    ),
    TitleR = ~get_doc(title, note, DocSt),
    AuthorRs = ~get_authors(DocSt),
    AddressRs = ~get_doc(address, ignore, DocSt),
    % (no copyright, too long for a man page: the manual has it)
    SummaryR = ~get_mod_doc(summary, DocSt),
    StabilityR = ~fmt_stability(DocSt),
    ModR = man_page(TitleR,
                    GlobalVers,
                    AuthorRs,
                    AddressRs,
                    StabilityR,
                    SummaryR,
                    UsageR).

% ======================================================================

:- doc(section, "_The Front/Back Matter").

% ---------------------------------------------------------------------------

:- doc(subsection, "_References/Bibliography Section").

fmt_biblio(DocSt, BiblioR) :-
    ( docst_opt(no_biblio, DocSt) ->
        BiblioR = []
    ; gen_biblio_section(DocSt, BiblioR)  
    ).

% The section where bibliography goes.
% NOTE: indices are not generated here (see `show_biblio` command)
gen_biblio_section(_DocSt, BiblioR) :-
    Title = "References", 
    BiblioR = section_env([unnumbered,level(1),subfile('refs'),is_special(references)],
                          global_label(_), 
                          string_esc(Title),
                          [
                            show_biblio
                          ]).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Search (dynamic)").
% NOTE: only in HTML

fmt_search(DocSt, SearchR) :- docst_backend(DocSt, html), !,
    SearchR = ~gen_search_section(DocSt).
fmt_search(_DocSt, []).

% Section for search component
gen_search_section(_DocSt) := SearchR :-
    search_msg(ITitle, IComment),
    SearchR = section_env(
      [unnumbered,level(1),subfile('search'),is_special(search)],
       global_label(_), 
       string_esc(ITitle), 
       [
         ~add_lines(IComment),
         linebreak,
         htmlenv(input, [type="text", id="search-input"], []),
         htmlenv(div, [id="search-results"], []),
         htmlenv(div, [id="search-index", style="display:none"], [
           show_index(global)
         ])
       ]).

% TODO: add shortcuts to common selections
search_msg("Search this manual",
[string_esc("Type below to search for where concepts, predicates,
 modes, properties, types, applications, authors, etc., are defined or
 referred to in this manual. Use "), tt(string_esc("_")),
 string_esc(" to show all entries in the index.")]).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Index Sections (static)").
% NOTE: not in HTML (use search instead)

fmt_indices(DocSt, IndicesR) :- docst_backend(DocSt, html), !,
    IndicesR = [].
fmt_indices(DocSt, IndicesR) :-
    all_indices(DocSt, Indices),
    gen_index_sections(Indices, DocSt, IndicesR).

gen_index_sections([], _DocSt, []).
gen_index_sections([IdxName|Is], DocSt, [IndexR|IsR]) :-
    gen_index_section(IdxName, DocSt, IndexR),
    gen_index_sections(Is, DocSt, IsR).

% The sections where each index goes.
% TODO: This was said previously, but it is not longer true, fix?
%       "Each index goes in a separate file unless no components"
%       (then they go inline)
gen_index_section(IdxName, _DocSt, IndexR) :-
    get_idxsub(IdxName, SubName),
    typeindex(IdxName, _, _, ITitle, IComment),
    IndexR = section_env(
      [unnumbered,level(1),subfile(SubName),is_special(index)],
       global_label(_), 
       string_esc(ITitle), 
       [
         ~add_lines(IComment),
         show_index(IdxName)
       ]).

% Obtain the subfile name for a given index 
get_idxsub(IdxName, SubName) :-
    typeindex(IdxName, IndexId, _, _, _),
    atom_concat(IndexId, 'index', SubName).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Formatting Abstract/Summary").

fmt_summary(Version, DocSt) := SummaryR :-
    SummaryR0 = ~get_mod_doc(summary, DocSt),
    fmt_summary_(Version, DocSt, SummaryR0, SummaryR).

fmt_summary_(_Version, _DocSt, SummaryR0, SummaryR) :-
    doctree_is_empty(SummaryR0),
    !,
    SummaryR = nop.
fmt_summary_(Version, DocSt, SummaryR0, SummaryR) :-
    % Version string for summary
    ( is_version(Version) ->
        gen_version_note(Version, VersionR)
    ; VersionR = nop
    ),
    % Summary contents and version
    SummaryR2 = [~add_lines(SummaryR0), VersionR],
    % Wrap as a section if needed
    summary_sect(DocSt, SummaryR2, SummaryR).

% Summary as a section where TextR is the summary text
summary_sect(DocSt, TextR, SummaryR) :-
    % Options and label for summary (as a section)
    ( summary_in_cover(DocSt) ->
        % NOTE: 'summary_section' is treated in texinfo backend specially
        Opts = [level(1),summary_section],
        Label = local_label(_)
    ; Opts = [unnumbered,level(1),subfile('summary')],
      Label = global_label(_)
    ),
    SummaryR = section_env(Opts,
                           Label,
                           string_esc("Summary"),
                           TextR).

% TODO: in pdf/ps, summary may need to appear with a different page style?

% ---------------------------------------------------------------------------

:- doc(subsection, "_Full Table of Contents").

fmt_full_toc(DocSt) := R :-
    show_full_toc(DocSt),
    !,
    Opts = [unnumbered,level(1),subfile('fulltoc'),is_special(toc)],
    Label = global_label(_),
    R = section_env(Opts,
                    Label,
                    string_esc("Table of Contents"),
                    [show_toc(full)]).
fmt_full_toc(_) := [].

% ---------------------------------------------------------------------------

:- doc(subsection, "_Copyright").

fmt_copyright(CopyrightR, DocSt) := CopyrightR2 :-
    % TODO: Note: I cannot creat subfiles during the backend treatment (references will not work)
    %       This is why I write the copyright here and not in the HTML cover.
    ( use_copyright_section(DocSt),
      \+ doctree_is_empty(CopyrightR) ->
        CopyrightR2 = section_env([level(1), subfile('copyright'), is_special(copyright)],
                                  global_label(_),
                                  string_esc("Copyright"),
                                  CopyrightR)
    ; CopyrightR2 = nop
    ).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Appendix Section").
% TODO: Document sections could make this obsolete.

fmt_appendix(DocSt) := AppendixR :-
    ( hidden_block(appendix, DocSt) ->
        AppendixR = []
    ; get_doc(appendix, ignore, DocSt, AppendixR0),
      add_lines(AppendixR0, AppendixR1),
      nonbody_section(no, 'appdx', "Other information", AppendixR1, DocSt,
                      AppendixR)
    ).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Acknowledgments").
% TODO: Support big/small acknowledgment sections?

fmt_acknowledges(DocSt) := AckR :-
    ( hidden_block(ack, DocSt) ->
        AckR = []
    ; get_doc(ack, ignore, DocSt, AckR0),
      add_lines(AckR0, AckR1),
      nonbody_section(no, 'ack', "Acknowledgments", AckR1, DocSt, AckR)
    ).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Stability"). 

fmt_stability(DocSt) := RText :-
    ( docst_opt(no_stability, DocSt) ->
        RText = [] % Stability documentation turned off
    ; Stability = ~get_doc(stability, dofail, DocSt) -> 
        ( fmt_stability_(DocSt, Stability, RText0) ->
            RText = RText0
        ; % MH: Is there a better way? (I had to export it...)
          ( get_docdecl(stability, _, _, Loc) -> true ; fail ), % Get first
          autodoc_message(error,Loc,
            "Unrecognized stability level '~w'", [Stability]),
          RText = []
        )
    ; RText = [] % No stability assertion
    ).

fmt_stability_(_DocSt, Stability, RText) :-
    atom(Stability), Stability \== [], 
    stability_text(Stability,Level,Text),
    stability_text_wrapper(Level,Stability,string_esc(Text),RText).
fmt_stability_(DocSt, Stability, RText) :-
    functor(Stability,F,1),
    stability_text(Stability,Level,Text),
    parse_docstring0(DocSt, Text, PText),
    stability_text_wrapper(Level,F,PText,RText).

:- pred stability_text(+,-,-).

stability_text(devel(Text), warning, Text).
stability_text(devel, warning, "Currently the subject of active \ 
  development and/or research. Functionality may be limited and API \ 
  and/or functionality may change without warning or deprecation \
  period. Not recommended yet for use in production." ).

stability_text(pre_alpha(Text), W, T) :- stability_text(devel(Text), W, T).
stability_text(pre_alpha, W, T) :- stability_text(devel, W, T).

stability_text(alpha(Text), warning, Text).
stability_text(alpha, warning, "A good part of the functionality is \
  there but has not been the subject of significant testing and/or \
  verification." ).

stability_text(beta(Text), normal, Text).
stability_text(beta, normal,  "Most of the functionality is there but \
  it is still missing some testing and/or verification." ).

stability_text(prod(Text), normal, Text).
stability_text(prod, normal, "Apt for production use (but please report any bugs)." ).

:- pred stability_text_wrapper(+,+,+,-).

stability_text_wrapper(normal,Stability,Text,[raw_nl, % TODO: use note/1 block?
                      noindent(""),
                      bf(string_esc("Stability: [")),
                      bf(string_esc(StabilityS)),
                      bf(string_esc("] ")),
                      Text,
                      p("")])
                    :- atom_codes(Stability, StabilityS).
stability_text_wrapper(warning,Stability,Text,[raw_nl,
                    alert([ noindent(""),
                            bf(string_esc("Stability: [")),
                            bf(string_esc(StabilityS)),
                            bf(string_esc("] ")),
                            Text ]),
                    p("")])
                    :- atom_codes(Stability, StabilityS).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Bugs, Issues, Planned Improvements"). % wish list?
% TODO: This needs a major rework...
% TODO: Add identifiers to bugs

fmt_bugs(Special, DocSt) := BugsR :-
    ( hidden_block(bugs, DocSt) -> % the no_bugs option, or doc(hide, bugs)
        BugRs=[]
    ; BugRs = ~get_doc(bug, ignore, DocSt)
    ),
    Bugs2 = ~gen_bugs(BugRs),
    BugsR = ~nonbody_section(Special, 'bugs', "Known bugs and planned improvements", Bugs2, DocSt).

gen_bugs([], nop) :- !.
gen_bugs(Xs, R) :-
    gen_bugs_(Xs, Items),
    R = itemize_env(bullet, Items).

gen_bugs_([], []).
gen_bugs_([BugR|BugRs], [C|Cs]) :-
    C = [item(""), BugR],
    gen_bugs_(BugRs, Cs).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Format the Changelog").
% TODO: In a real book, changes w.r.t. real editions are explained in
%       the foreword (which appears just after the contents)

fmt_changes(Special, Changes, DocSt) := ChangesR :-
    ( hidden_block(changelog, DocSt) -> Changes2 = nop
    ; ( docst_opt(no_patches, DocSt) -> NoPatches = yes ; NoPatches = no ),
      gen_changes(Changes, NoPatches, Changes2)
    ),
    ChangesR = ~nonbody_section(Special, 'changes', "Changelog", Changes2, DocSt).

gen_changes(Xs0, NoPatches, R) :-
    ( NoPatches = yes -> drop_old_patches(Xs0, Xs) ; Xs = Xs0 ),
    ( Xs = [] -> R = nop
    ; gen_changes_(Xs, Items),
      R = description_env(Items)
    ).

gen_changes_([], []).
gen_changes_([change(Version, ChangeTextR0)|Changes], [C|Cs]) :-
    version_string(Version, VersionStr),
    mark_heading_only(ChangeTextR0, ChangeTextR),
    C = [item(bf(string_esc("Version "||VersionStr))), ChangeTextR],
    gen_changes_(Changes, Cs).

:- pred drop_old_patches(+(list, Cs0), -(list, Cs)) # "@var{Cs} are the
   changes in @var{Cs0}, which go from the newest to the oldest, without
   those for patch versions older than the newest version with no patch
   number (@em{X.Y.0}).".

drop_old_patches([], []).
drop_old_patches([C|Cs0], [C|Cs]) :-
    ( change_with_no_patch(C) -> drop_patches(Cs0, Cs)
    ; drop_old_patches(Cs0, Cs)
    ).

drop_patches([], []).
drop_patches([C|Cs0], Cs) :-
    ( change_with_no_patch(C) -> Cs = [C|Cs1] ; Cs = Cs1 ),
    drop_patches(Cs0, Cs1).

change_with_no_patch(change(Version, _)) :- version_patch(Version, 0).

%% Version entries are rendered as items in a description (not as a
%% section). The headings below ("### Added" etc.) are plain headings,
%% unnumbered and out of the table of contents, so that they leave no
%% hole in the section numbering (e.g. 2.2.0.1) and do not reach the
%% texinfo/pdf index.
mark_heading_only(R0, R) :- ( R0 = [] ; R0 = [_|_] ), !,
    mark_heading_only_(R0, R).
mark_heading_only(section_env(SecProps, Label, TitleR, Body0), R) :- !,
    mark_heading_only(Body0, Body),
    R = section_env([heading_only|SecProps], Label, TitleR, Body).
mark_heading_only(R, R).

mark_heading_only_([], []).
mark_heading_only_([X|Xs], [Y|Ys]) :-
    mark_heading_only(X, Y),
    mark_heading_only_(Xs, Ys).

% ---------------------------------------------------------------------------

:- doc(subsection, "_Helper Code for Non-body (Front/Back) Matter Sections").
% TODO: Rename

nonbody_section(Special, Sub, Title, BodyR, DocSt) := SectR :-
    ( doctree_is_empty(BodyR) ->
        SectR = nop
    ; nonbody_props(Special, Sub, DocSt, SecProps, SectLabel),
      % display(user_error, op(Sub, SecProps, SectLabel)), nl(user_error),
      SectR = section_env(
        SecProps,
        SectLabel,
        string_esc(Title),
        BodyR
      )
    ).

nonbody_props(Special, Sub, DocSt, SecProps, SectLabel) :-
    ( docst_currmod_is_main(DocSt) ->
        ( Special = yes(Special2) ->
            %% Detach in a subfile (and add is_special property)
            SecProps = [level(1),subfile(Sub),is_special(Special2)],
            SectLabel = global_label(_)
% TODO: This code generated a buggy doctree for 'texinfo' backend
%       when documenting single modules. Make sure that it is really
%       not useful somewhere else. Then, remove.
%%          ; docst_no_components(DocSt),
%%            \+ docst_backend(DocSt, html) -> % TODO: strange output in html
%%              %% Detach in a subfile
%%              display(nobodyhere), nl,
%%              SecProps = [level(0),subfile(Sub)],
%%              SectLabel = global_label(_)
        ; SecProps = [level(2),autogen],
          SectLabel = local_label(_)
        )
    ; SecProps = [with_parent,level(2),autogen],
      SectLabel = local_label(_)
    ).

% Add optional line break
% TODO: Wrong if we add lines and there is no following text; it could
%       be easier if we work with paragraphs (or simplify linebreaks
%       later)
add_lines(R0) := R :- doctree_is_empty(R0), !, R = R0.
add_lines(R0) := R :- R = [raw_nl, R0, linebreak].

% Does this doctree contain a section anywhere inside it? (see the use
% of optional_cartouche/1 in fmt_module_/7)
has_section_env(R) :- var(R), !, fail.
has_section_env(section_env(_,_,_,_)) :- !.
has_section_env([X|Xs]) :- !,
    ( has_section_env(X) -> true ; has_section_env(Xs) ).
has_section_env(R) :-
    functor(R, _, A), A > 0,
    R =.. [_|Args],
    has_section_env(Args).

% Remove the text detailing the author contribution
% TODO: Not documented!
remove_author_details(Text, Name) :-
    append(Name0, "("||_, Text),
    reverse(Name0, Name1),
    remove_leading_blanks(Name1, Name2),
    reverse(Name2, Name).

% TODO: useful?
remove_leading_blanks([X|Xs], Ys) :- is_blank(X), !,
    remove_leading_blanks(Xs, Ys).
remove_leading_blanks(Xs, Xs).
 
is_blank(0' ).
is_blank(0'\t).
is_blank(0'\n).

:- regtype change/1.
change(change(_Version, _Change)).
change(_).

% ======================================================================

:- doc(subsection, "_Module Inferface Formatting").

:- pred doc_interface/2 # "Document the module interface.".

doc_interface(DocSt) := R :-
    docst_filetype(DocSt, FileType),
    ( FileType = application
    ; FileType = documentation
    ; FileType = part
    ),
    !,
    R = parts([], [], []).
doc_interface(DocSt) := R :-
    docst_mvar_get(DocSt, fileinfo, FileSt),
    FileSt = fileinfo(M, Base),
    %
    autodoc_message(verbose, "Generating library header"),
    %
    docst_filetype(DocSt, FileType),
    % Exported predicates
    export_list(Base, DocSt, AllExports),
    eliminate_hidden(AllExports, Exports),
    % Multifiles
    findall(F/A, def_multifile_no_internal(Base, F, A, _), RMultifiles),
    eliminate_hidden(RMultifiles, Multifiles),
    %  - predicates for which it is explicitly requested (via a
    % @tt{:- doc(doinclude,<PredName>)} directive)
    DoInclPreds = ~get_doc(doinclude, ignore, DocSt),
    % Check if there are definitions to be documented
    check_no_definitions(FileType, Exports, Multifiles, DoInclPreds, DocSt),
    % Source files whose contents should not be documented
    NoDocS = ~get_doc(nodoc, ignore, DocSt),
    autodoc_message(verbose, "Not documenting: ~w", [NoDocS]),
    % - Operators
    get_ops(FileType, NoDocS, SOps),
    %  - The modes (only "exported" if package or include)
    get_modes(M, FileType, NoDocS, NModes),
    %  - Gather all decls to be documented.
    get_decls(Base, M, FileType, NoDocS, NDecls),
    %
    % Imports:
    %  - Imported modules (classified)
    findall(IFile, uses_file(Base, IFile), IFiles),
    classify_files(IFiles, Base, UFiles, SysFiles, EngFiles, DocSt),
    %  - Other user files loaded
    findall(IUFile, adds(Base, IUFile), IUFiles),
    %  - Packages
    get_pkgs(M, Base, DocSt, PkgFiles),
    %
    fmt_imports(DocSt, UFiles, IUFiles, SysFiles, EngFiles, PkgFiles, Rimports),
    %
    % Module usage and exported definitions:
    %
    classify_exports(Exports, M, Base, CExports),
    fmt_module_usage_and_itf(DocSt, CExports, Multifiles, SOps, NDecls, NModes, Rimports, ModuleUsageR),
    %
    % Definitions:
    %  - new declarations
    filter_out_exports(DoInclPreds, Exports, Internals),
    ( section_mode ->
        % The file says how it wants to be laid out: follow it, and drop
        % the generated per-kind headings (see fmt_sectioned_defs/3).
        fmt_sectioned_defs([g(decl, NDecls), g(modedef, NModes),
                            g(nodecl, Exports), g(nodecl, Multifiles),
                            g(_DefKind, Internals)], DocSt, DefsR)
    ; fmt_definitions_kind(decl, "new declarations", NDecls, DocSt, DeclsR),
      %  - any modes defined
      fmt_definitions_kind(modedef, "new modes", NModes, DocSt, ModesR),
      %  - exported predicates, props, etc.
      fmt_definitions_kind(nodecl, "exports", Exports, DocSt, ExportsR),
      %  - multifile predicates
      fmt_definitions_kind(nodecl, "multifiles", Multifiles, DocSt, MultifilesR),
      fmt_definitions_kind(_DefKind2, "internals", Internals, DocSt, InternalsR),
      DefsR = [DeclsR, ModesR, ExportsR, MultifilesR, InternalsR]
    ),
    %
    % Module imports (if applicable)
    ( \+ filetype_include_or_package(FileType),
      is_nonempty_doctree(Rimports) ->
        ModuleDepsR = section_env(
            [with_parent,level(2),autogen],
            local_label(_),
            string_esc("Documentation on imports"),
            [string_esc("This module has the following direct dependencies:"),
             Rimports]
          )
    ; ModuleDepsR = nop
    ),
    % Everything:
    R = parts(ModuleUsageR, DefsR, ModuleDepsR).

% (an exported multifile predicate is documented among the exports)
def_multifile_no_internal(Base,F,A,DefType) :-
    def_multifile(Base,F,A,DefType),
    \+ exports(Base,F,A,_,_),
    \+ c_itf_internal_pred(F,A).

filetype_include_or_package(include).
filetype_include_or_package(package).

% Show a warning if there are no definitions to be documented.
check_no_definitions(FileType, Exports, Multifiles, DoInclPreds, DocSt) :-
    ( ( Exports=[], Multifiles=[], DoInclPreds=[], 
        \+ filetype_include_or_package(FileType)
      ) ->
        docst_inputfile(DocSt, I),
        autodoc_message(warning, loc(I, 1, 1),
            "No exported predicates to be documented", [])
    ; true
    ).

:- pred fmt_module_usage_and_itf(DocSt, Exports, Mults,
        Ops, NDecls, NModes, Rimports, R)
    : ( docstate(DocSt), list(predname, Exports), list(predname, Mults),
        list(Ops), list(atm, NDecls), list(atm, NModes),
        doctree(Rimports) ) => doctree(R)
# "This predicate defines the format of the usage info for the
   module. @var{Exports} contains the predicates exported by the
   module (taken from the @pred{module/2} declaration). @var{Ops}
   contains any exported operator definitions. @var{NDecls} contains
   any exported new declarations. @var{NModes} contains any new mode
   definitions. @var{Rimports} contains the formatted imports
   (included in the interface for included files and packages).".

fmt_module_usage_and_itf(DocSt, CExports, Mults,
        Ops, NDecls, NModes, Rimports, R) :-
    fmt_module_usage(DocSt, UsageR),
    gen_item(bf, string_esc("Library usage"), UsageR, Pa1),
    %
    ( CExports = [] ->
        Pa2 = nop
    ; Filters = [("PREDICATE", string_esc("Predicates")),
                 ("FUNCTION", string_esc("Functions")),
                 ("PROPERTY", string_esc("Properties")),
                 ("FUNCTION", string_esc("Functions")),
                 ("REGTYPE", string_esc("Regular Types")),
                 %% (enable to document modes)
                 % ("MODE", string_esc("Modes")),
                 ("ENTRY POINT", string_esc("Entry points"))],
      gen_classified_export_cases(Filters, CExports, E1),
      gen_cases(em, string_esc("Multifiles"), Mults, E2),
      %
      gen_item(bf, string_esc("Exports"), itemize_env(minus, [E1, E2]), Pa2)
    ),
    gen_cases(bf, string_esc("New operators defined"), Ops, Ro),
    gen_cases(bf, string_esc("New modes defined"), NModes, Rm),
    gen_cases(bf, string_esc("New declarations defined"), NDecls, Rd),
    %
    docst_filetype(DocSt, FileType),
    ( filetype_include_or_package(FileType) ->
        gen_item(bf, string_esc("Implicit imports"), Rimports, Rb)
    ; Rb = nop
    ),
    %
    R = section_env(
          [with_parent,level(2),autogen],
          local_label(_),
          string_esc("Usage and interface"),
          cartouche(itemize_env(bullet, [Pa1, Pa2, Ro, Rm, Rd, Rb]))
        ).

fmt_module_usage(DocSt, UsageR) :-
    UsageR0 = ~get_doc(usage, ignore, DocSt),
    ( is_nonempty_doctree(UsageR0) ->
        % Usage comment to override automatic one
        UsageR = UsageR0
    ; docst_inputfile(DocSt, AbsFile),
      get_modspec(AbsFile, ModSpec0), % e.g., library(lists)
      modspec_nodoc(ModSpec0, ModSpec1), % omit _doc suffix, collapse '(.../)a/a' as '(.../)a'
      docst_filetype(DocSt, FileType),
      filetype_usage_command(FileType, Cmd),
      % Remove library(_) from packages 
      ( FileType = package, ModSpec1 = library(ModSpec2) ->
          ModSpec = ModSpec2
      ; ModSpec = ModSpec1
      ),
      % TODO: make sure that module spec is correct! (it is not now)
      ( FileType = package ->
          format_to_string(":- ~w(~w).", [Cmd, ModSpec], UseDeclR0),
          format_to_string(":- module(...,...,[~w]).", [ModSpec], UseDeclR1),
          % TODO: use linebreak? or p("")?
          UsageR = [tt(string_esc(UseDeclR0)), raw_nl, raw_nl, string_esc("or"), raw_nl, raw_nl, tt(string_esc(UseDeclR1))]
      ; format_to_string(":- ~w(~w).", [Cmd, ModSpec], UseDeclR0),
        UsageR = tt(string_esc(UseDeclR0))
      )
    ).

filetype_usage_command(module,  use_module).
filetype_usage_command(user,    ensure_loaded).
filetype_usage_command(include, include).
filetype_usage_command(package, use_package).

gen_classified_export_cases([], _CExports, []).
gen_classified_export_cases([(Type, LabelR)|Xs], CExports, [R|Rs]) :-
    filter_export_by_type(CExports, Type, CExports2),
    gen_cases(em, LabelR, CExports2, R),
    gen_classified_export_cases(Xs, CExports, Rs).

gen_item(bf, TextR, B, R) :-
    R = [item(""), bf([TextR, string_esc(":")]), linebreak, B].
gen_item(em, TextR, B, R) :-
    R = [item(""), em([TextR, string_esc(":")]), linebreak, B].

gen_cases(Style, LabelR, Xs, R) :-
    ( Xs = [] ->
        R = nop
    ; fmt_terms(Xs, code, Xs1), % TODO: 'code' could be made more specific (e.g. lib, op, ...)
      fmt_commas_period(Xs1, Xs2),
      gen_item(Style, LabelR, [Xs2, raw_nl], R)
    ).

:- pred fmt_imports(DocSt, UMods, IUMods, SysMods, EngMods, PkgMods,
        Rimports)
    : ( docstate(DocSt), 
        list(UMods), list(IUMods), list(SysMods), list(EngMods), list(PkgMods),
        doctree(Rimports) )
# "This predicate defines the format of the imports info. @var{UMods}
   contains the imported user modules, @var{SMods} contains the
   imported system modules, @var{EMods} contains the imported internal
   (engine) modules.".

fmt_imports(_DocSt, UMods, IUMods, SysMods, EngMods, PkgMods, Rimports) :-
    ( IUMods = [], UMods = [], SysMods = [], EngMods = [], PkgMods = [] ->
        Rimports = nop
    ; gen_cases(em, string_esc("Application modules"), UMods, L1),
      gen_cases(em, [string_esc("Files of module "), tt(string_esc("user"))], IUMods, L2),
      gen_cases(em, string_esc("System library modules"), SysMods, L3),
      gen_cases(em, string_esc("Internal (engine) modules"), EngMods, L4),
      gen_cases(em, string_esc("Packages"), PkgMods, L5),
      Rimports = itemize_env(minus, [L1, L2, L3, L4, L5])
    ).

% ----------------------------------------------------------------------

% Get the list of exports with the same assertion type
% TODO: assertion type is based on comparing the text representation
filter_export_by_type([], _TypeStr, []).
filter_export_by_type([export(F/A, Type)|CExps], TypeStr, [F/A|FExps]) :-
    assrt_type_text(Type, TypeStr, _, _),
    !,
    filter_export_by_type(CExps, TypeStr, FExps).
filter_export_by_type([_|CExps], TypeStr, FExps) :-
    !,
    filter_export_by_type(CExps, TypeStr, FExps).

%% %% Version when also documenting imports:
%% handle_export_cases([],[],_DocSt,_OS) :- !.
%% handle_export_cases([],Mods,_DocSt,OS) :- 
%%      Mods \== [], !,
%%      format(OS,"~n@item @strong{Exports:} 
%%                     see exports of imported modules.~n~n",[]).
%% handle_export_cases(Exports,[],DocSt,OS) :- 
%%      Exports \== [], !,
%%      format(OS,"~n@item @strong{Exports:}~n~n",[]),
%%      fmt_terms_commas_period(Exports,global,DocSt,OS).
%% handle_export_cases(Exports,Mods,DocSt,OS) :-
%%      Exports \== [], Mods \== [], !,
%%      format(OS,"~n@item @strong{Exports} (see also exports of imported 
%%                    modules):~n~n",[]),
%%      fmt_terms_commas_period(Exports,global,DocSt,OS).

%%%% Alternative version (using a table)
%%      format(OS,"@sp 1~n@table @strong~n",[]),
%%      format(OS,"~n@item @strong{Library usage:}~n",[]),
%%      format(OS,"@code{:- use_module(library(~w))}~n",[Name]),
%%      format(OS,"~n@item @strong{Exported predicates:}~n",[]),
%%      fmt_terms_commas_period(Exports,no_ref,OS),
%%      ( UMods = [] -> true
%%         ; 
%%        format(OS,"~n@item @strong{Other modules used:}~n",[]),
%%        fmt_terms_commas_period(UMods,no_ref,OS) ),
%%      format(OS, "@end table~n",[]).

%% fmt_terms_commas_period(Cs, Type, Rs) :-
%%      fmt_terms(Cs, Type, Rs0),
%%      fmt_commas_period(Rs0, Rs).

% ---------------------------------------------------------------------------

fmt_terms([], _Type, []) :- !.
fmt_terms([C|Cs], Type, [R|Rs]) :-
    fmt_term(C, Type, R),
    fmt_terms(Cs, Type, Rs).

% Format a term of a given 'type' (if necessary, add the commands to
% include in its corresponding index too)
fmt_term(op(Prec, Assoc, EFunctor), Type, R) :- !,
    op_arity(Assoc, Arity),
    C2 = EFunctor/Arity,
    fmt_code_spec(C2, ER),
    ( Type = no_ref ->
        RR = []
    ; RR = idx_env(use, Type, localnum_label(_), ER, ER)
    ),
    format_to_string(" [~w,~w]", [Prec, Assoc], PrecS),
    R = [RR, string_esc(PrecS)].
fmt_term(C, Type, R) :- !,
    fmt_code_spec(C, ER),
    ( Type = no_ref ->
        RR = []
    ; RR = idx_env(use, Type, localnum_label(_), ER, ER)
    ),
    R = RR.

op_arity(fy,  1).
op_arity(yf,  1).
op_arity(fx,  1).
op_arity(xf,  1).
op_arity(xfx, 2).
op_arity(xfy, 2).
op_arity(yfx, 2).

fmt_code_spec(C, S1) :-
    ( C = F/A ->
        %% This is to avoid parenthesis around operators...
        format_to_string("~w/~w", [F, A], S)
    ; format_to_string("~w", [C], S)
    ),
    S1 = string_esc(S).

%% ---------------------------------------------------------------------------
:- pred export_list/3 # "Builds the list of exported
   predicates. Handles the special case of @tt{user} files.".
% TODO: also 'include' and 'package'?

export_list(Base, DocSt, AllExports) :-
    docst_filetype(DocSt, FileType),
    ( FileType = module ->
        findall(F/A, exports(Base, F, A, _, _), AllExports)
    ; % We may need to add here the case of predicates which are not defined 
      % but for which there is an assertion?
      findall(F/A, defines(Base, F, A, _, _), DupAllExports),
      eliminate_duplicates(DupAllExports, AllExports),
      autodoc_message(verbose, "Documenting all defined predicates: ~w", [AllExports])
    ).

%% ---------------------------------------------------------------------------
:- pred eliminate_hidden/2 # "Eliminates from the export list those
   predicates affected by a comment with @tt{hide} in the second
   argument. It also eliminates by default predicates that start with
   $, which are typically internal predicates, unless they have a
   @tt{doinclude} property (treated separately). We also catch
   @pred{'\006\call_in_module'/2} (temporary artifact).".

eliminate_hidden([],           []).
eliminate_hidden([Pred|Preds], EPreds) :-
    pred_has_docprop(Pred, hide),
    !,
    eliminate_hidden(Preds, EPreds).
% Special case for preds that start with $:
% do not document unless they have a doinclude.
eliminate_hidden([F/N|Preds], EPreds) :- 
    atom_concat('$',_,F),
    \+ pred_has_docprop(F/N, doinclude),
    !,
    eliminate_hidden(Preds, EPreds).
% Special case for call_in_module/2 (temporary artifact).
eliminate_hidden(['\006\call_in_module'/2|Preds], EPreds) :-
    !,
    eliminate_hidden(Preds, EPreds).
eliminate_hidden([Pred|Preds], [Pred|EPreds]) :-
    eliminate_hidden(Preds, EPreds).

%% ---------------------------------------------------------------------------

% Get the ops defined in the module
get_ops(FileType, NoDocS, SOps) :-
    % The ops (only "exported" if package or include)
    ( filetype_include_or_package(FileType) ->
        findall(op(P, Prec, PredNames),
                get_ops_(P, Prec, PredNames, NoDocS),
                Ops),
        normalize_ops(Ops, SOps)
    ; SOps=[]
    ).

get_ops_(P, Prec, PredNames, NoDocS) :-
    clause_read(_, 1, op(P, Prec, PredNames), _, S, _, _),
    path_basename(S, FN),
    path_splitext(FN, BN, _),
    \+ member(BN, NoDocS).

:- pred normalize_ops/2 # "Flattens out the cases where several ops
   are defined in the same declaration.".

normalize_ops([],       []).
normalize_ops([Op|Ops], [Op|NOps]) :-
    Op = op(_, _, L),
    atom(L),
    !,
    normalize_ops(Ops, NOps).
normalize_ops([Op|Ops], TNOps) :-
    Op = op(Prec, Style, LPred),
    normalize_ops_list(LPred, Prec, Style, TNOps, TNOpsE),
    !,
    normalize_ops(Ops, TNOpsE).

normalize_ops_list([],           _Prec, _Style, NOpsE,
        NOpsE).
normalize_ops_list([Pred|Preds], Prec,  Style,  [op(Prec, Style, Pred)|NOps],
        NOpsE) :-
    normalize_ops_list(Preds, Prec, Style, NOps, NOpsE).

%% ---------------------------------------------------------------------------
% Get the modes defined in a module

get_modes(M, FileType, NoDocS, NModes) :-
    ( filetype_include_or_package(FileType) ->
        findall(F/A, ( assertion_read(ModeP, M, _, modedef, _, _, S, _, _),
                path_basename(S, FN),
                path_splitext(FN, BN, _),
                \+ member(BN, NoDocS),
                functor(ModeP, F, A) ),
            CModes),
        eliminate_duplicates(CModes, NModes)
    ; NModes = []
    ).

%% ---------------------------------------------------------------------------
% Gather all decls to be documented. 
% TODO: ??? Not a good idea???

get_decls(Base, M, FileType, NoDocS, NDecls) :-
    ( filetype_include_or_package(FileType) ->
        % document all having an explicit comment in the module:
        findall(F/A, 
                ( assertion_read(DeclP, M, _, decl, _, _, S, _, _),
                    path_basename(S, FN),
                    path_splitext(FN, BN, _),
                    \+ member(BN, NoDocS),
                    functor(DeclP, F, A) ),
            CDecls),
        % also those having a new_declaration in the module
        findall(NDP,
            ( clause_read(Base, 1, new_declaration(NDP), _, S, _, _),
                path_basename(S, FN),
                path_splitext(FN, BN, _),
                \+ member(BN, NoDocS)
            ),
            NDDecls),
        append(CDecls, NDDecls, PDupDecls),
        % E.g., in case of being in both cases above
        eliminate_duplicates(PDupDecls, NDecls)
    ; NDecls=[]
    ).

%% ---------------------------------------------------------------------------
:- pred classify_exports/4 # "Classifies exported predicates as
   predicates, declarations, etc. according to the declared type in
   associated assertions. Also captures the special case of regular
   types (by detecting the corresponding property in the comp part).".

classify_exports([], _M, _Base, []).
% if local, look in local assertions
classify_exports([F/A|Exps], M, Base, AllExps) :-
    functor(P, F, A),
    check_types_in_assertions(P, F, A, M, Exports),
    Exports \== [],
    !,
    append(Exports, CExps, AllExps),
    classify_exports(Exps, M, Base, CExps).
% if imported, look in assertions from that module
classify_exports([F/A|Exps], M, Base, AllExps) :-
    functor(P, F, A),
    imports_pred(Base, UM, F, A, _, _, _),
    check_types_in_assertions(P, F, A, UM, Exports),
    !,
    append(Exports, CExps, AllExps),
    classify_exports(Exps, M, Base, CExps).
% else, assume pred.
classify_exports([F/A|Exps], M, Base, [export(F/A, pred)|CExps]) :-
    classify_exports(Exps, M, Base, CExps).

%% Includes special case for regular types.
check_types_in_assertions(P, F, A, M, Exports) :-
    findall(export(F/A, PType),
        ( assertion_read(P, M, _Status, Type, NAss, _Dict, _S, _LB, _LE),
            defkind_pred(Type),
            patch_special_prop(Type, NAss, PType) ),
        DExports),
    eliminate_duplicates(DExports, Exports).

patch_special_prop(Type, NAss, NewType) :-
    Type == prop,
    assertion_body(_, _, _, _, GP, _, NAss),
    special_prop(IdentifyingProp, NewType),
    member(IdentifyingProp, GP),
    !.
patch_special_prop(Type, _NAss, Type).

%% ---------------------------------------------------------------------------
:- pred special_prop(CProp, Type) # "If a property definition has
   @var{CProp} in its comp (+) field, then it is a special property of
   type @var{Type}.".

%% Native properties should be added here also? Perhaps dynamically?

special_prop(regtype(_), regtype).

%% ---------------------------------------------------------------------------
% Get the list of imported packages

get_pkgs(M, Base, DocSt, PkgFiles) :-
    ( docst_opt(no_packages, DocSt) ->
        % do not document imported packages
        PkgFiles = []
    ; findall(PkgFile, use_pkg(Base, PkgFile), PkgFiles0),
      filter_pkgs(PkgFiles0, M, Base, PkgFiles1),
      pkgs_omit_lib(PkgFiles1, PkgFiles)
    ).

% Remove library(_) functor from libraries (implicit by default)
pkgs_omit_lib([], []).
pkgs_omit_lib([P|Ps], [Q|Qs]) :-
    ( P = library(Q) -> true ; Q = P ),
    pkgs_omit_lib(Ps, Qs).

% Remove packages that seem to be using themselves (like
% library(assertions)). That happens because the documentation code is
% separated from the package code).
filter_pkgs([], _, _, []).
filter_pkgs([P0|Ps0], M, Base, Qs) :-
    ( P0 = library(P) ->
        true
    ; P = P0
    ),
    ( same_mod(P, M, Base) ->
%           display(user_error, same_mod(P, M)), nl(user_error),
        Qs = Qs0
    ; Qs = [P0|Qs0]
    ),
    filter_pkgs(Ps0, M, Base, Qs0).

% E.g. 
%   same_mod(assertions,user(...),.../core/lib/assertions/assertions_doc)
%   same_mod(regtypes,user(...),.../core/lib/regtypes/regtypes_doc)
% (the name of a user module is not its file, see user_module_name/2)

same_mod(ModSpec, M, Base) :-
    ( M = user(_) ->
        path_basename(Base, M2)
    ; M2 = M
    ),
    modname_nodoc(M2, M_ND),
    %
    modspec_nodoc(ModSpec, ModSpec2),
    modspec_name(ModSpec2, Name_ND),
    %
    M_ND = Name_ND.

modspec_name(ModSpec, Name) :-
    ( ModSpec =.. [_Alias, Path] ->
        true
    ; Path = ModSpec
    ),
    ( Path = _/Name0 -> true ; Name0 = Path ),
    path_basename(Name0, Name1),
    path_splitext(Name1, Name, _).

%% ---------------------------------------------------------------------------
:- pred classify_files/6 # "Classifies file references, such as
   @tt{library(aggregates)}, into separate lists according to whether
   they are System, Engine, User, etc.".

:- use_module(library(bundle/bundle_paths), [reverse_bundle_path/3]).

classify_files([], _Base, [], [], [], _).
classify_files([File|Files], Base, UFiles, SFiles, EFiles, DocSt) :-
    ( path_dirname(Base, CurrDir),
      absolute_file_name(File, _, [file_type(source), opt(''), relative_to(CurrDir), base(AbsFile)]),
      reverse_bundle_path(AbsFile, Bundle, Rel) ->
        % Found in a given bundle
        path_basename(Rel, ModName)
    ; % (no bundle! perhaps a local file without any Manifest)
      Bundle = '',
      ModName = File
    ),
    ( File = engine(_) ->
        % Engine module
        ( docst_opt(no_engmods, DocSt) -> % (omit module)
            EFiles = EFiles0
        ; EFiles = [ModName|EFiles0]
        ),
        UFiles = UFiles0, SFiles = SFiles0
    ; get_parent_bundle(ThisBundle), % TODO: cache?
      \+ Bundle = ThisBundle
    ->
        % System module (from other bundle)
        ( docst_opt(no_sysmods, DocSt) -> % (omit module)
            SFiles = SFiles0
        ; SFiles = [ModName|SFiles0]
        ),
        UFiles = UFiles0, EFiles = EFiles0
    ; % Otherwise, application/user module (this bundle)
      UFiles = [ModName|UFiles0],
      SFiles = SFiles0, EFiles = EFiles0
    ),
    classify_files(Files, Base, UFiles0, SFiles0, EFiles0, DocSt).

%% ---------------------------------------------------------------------------

:- doc(subsection, "_Sections declared in the source").

% A file that includes any ":- doc(section, ...)" declaration (or
% subsection, or subsubsection) is documented in *section mode*: the
% documentation for predicates etc. is listed in the order they are
% written in the file rather than in export order, and the declared
% sections are placed among them. This is for writing the
% documentation of a file as a connected, tutorial-like text instead
% of a fixed report of its interface. Everything ahead of the first
% section is a preamble and gets no heading of its own, as text
% before the first heading does in any document.

% TODO: review indexing and complexity, here and in "Positions" below.
%   These clause_read/7 queries leave the first argument unbound, so
%   each one walks every clause of the file; doc_pos/3 walks once per
%   position and pred_pos/2 computes up to four per predicate, making
%   section mode about O(preds * clauses). Memoizing doc_pos_file/3
%   and the declared sections per file would be the fix.

% Levels match the ones the markup commands use inside a doc string. The
% "internal" ones are for parts of a file that group code rather than
% documentation --- typically internal predicates, which are not
% documented --- and so are expected to end up with nothing in them.
source_section_level(section,       2).
source_section_level(subsection,    3).
source_section_level(subsubsection, 4).

% A section declared in the source: its level, whether it is an internal
% one, its title (still the raw string as written) and where it was
% written.
source_section(Level, Internal, Title, loc(S, LB, LE), Pos) :-
    source_section_level(Id, Level),
    ( clause_read(_, 1, doc(Id, Title0), _, S, LB, LE)
    ; clause_read(_, 1, comment(Id, Title0), _, S, LB, LE)
    ),
    internal_title(Title0, Internal, Title),
    doc_pos(S, LB, Pos).

% A title starting with "_", "@section{_Internals}" and "%! #
% _Internals", marks a section that is internal, grouping code rather
% than documentation: it is dropped when there is no documentation
% (comments or exported predicates) within its scope.  In a doccomment
% the underscore is looked for past the \\dc{} mark and the mark put
% back in.
internal_title(Title0, Internal, Title) :-
    ( append(Mark, Rest0, Title0), Mark = "\\dc{}" ->
        true
    ; Mark = "", Rest0 = Title0
    ),
    ( Rest0 = [0'_|Rest] ->
        Internal = yes,
        append(Mark, Rest, Title)
    ; Internal = no,
      Title = Title0
    ).

% Is this file documented in section mode?
section_mode :- source_section(_, _, _, _, _), !.

% ---------------------------------------------------------------------------
% Positions
%
% The position of something written at line L of file S is a *path* of
% line numbers, not a single number: an item in the file being
% documented is [L]; one at line L of a file brought in by an ":-
% include(F)" written at line I is [I, L]; and nesting extends the
% path. Compared lexicographically these order everything exactly as
% if each include had been written in place, following the intuitive
% meaning of an include.

doc_pos(S, L, Pos) :-
    doc_pos_file(S, 16, Prefix),
    append(Prefix, [L], Pos).

% The path of the file itself, by walking up the includes that bring
% it in. The file that no include reaches is the one being documented,
% and it ends the walk. The depth is bounded so that a cycle cannot
% cause non-termination.
doc_pos_file(_S, 0, []) :- !.
doc_pos_file(S, Depth, Prefix) :-
    ( include_site(S, Includer, Line) ->
        Depth1 is Depth - 1,
        doc_pos_file(Includer, Depth1, P),
        append(P, [Line], Prefix)
    ; Prefix = []
    ).

% File S is brought in by an ":- include(...)" written at line Line of
% Includer. The directive keeps the spec as it was written, so it is
% matched against the file name rather than resolved.
include_site(S, Includer, Line) :-
    clause_read(_, 1, include(Spec), _, Includer, Line, _),
    spec_matches_file(Spec, S).

spec_matches_file(Spec, S) :-
    spec_name(Spec, Name),
    path_basename(S, Base),
    path_splitext(Base, BaseNoExt, _),
    Name == BaseNoExt.

spec_name(Spec, Name) :- var(Spec), !, Name = Spec.
spec_name(_/B, Name) :- !, spec_name(B, Name).
spec_name(Spec, Name) :- functor(Spec, _, 1), !, arg(1, Spec, Sub), spec_name(Sub, Name).
spec_name(Spec, Spec).

% ---------------------------------------------------------------------------
% The position of a predicate, obtained from whichever of the things
% that can put it in the documentation came
% first. get_first_loc_for_pred/3 cannot be the only source: its last
% clause leaves the location unbound, which is what happens for a
% predicate that is only declared and never defined.

% The earliest of them, not the first one that happens to succeed: a
% predicate is documented from wherever the first thing written about
% it is. For the usual layout this is a ":- pred" assertion and for
% assertions-gathered-at-the-top is still that assertion.
pred_pos(P, Pos) :-
    findall(X, pred_pos_cand(P, X), Cands),
    ( Cands = [] -> doc_pos_last(Pos)
    ; sort(Cands, [Pos|_])
    ).

pred_pos_cand(F/A, Pos) :- % a clause of it
    get_first_loc_for_pred(F, A, loc(S, LB, _)),
    nonvar(S), nonvar(LB),
    doc_pos(S, LB, Pos).
pred_pos_cand(F/A, Pos) :- % an assertion about it (":- pred", ":- decl", ...)
    functor(Head, F, A),
    assertion_read(Head, _M, _St, _Ty, _Bo, _Di, S, LB, _),
    nonvar(S), nonvar(LB),
    doc_pos(S, LB, Pos).
pred_pos_cand(P, Pos) :- % ":- doc(pred(F/A), ...)"
    ( clause_read(_, 1, doc(pred(P), _), _, S, LB, _)
    ; clause_read(_, 1, comment(pred(P), _), _, S, LB, _)
    ),
    doc_pos(S, LB, Pos).
pred_pos_cand(P, Pos) :- % pulled in by ":- doc(doinclude, F/A)"
    doinclude_pos(P, Pos).

% Where the ":- doc(doinclude, ...)" that asks for this predicate is.
doinclude_pos(P, Pos) :-
    ( clause_read(_, 1, doc(doinclude, Spec), _, S, LB, _)
    ; clause_read(_, 1, comment(doinclude, Spec), _, S, LB, _)
    ),
    ( Spec = P -> true ; list(Spec), member(P, Spec) ),
    !,
    doc_pos(S, LB, Pos).

% Sorts after everything actually written in the file.
doc_pos_last([16777216]).

%% ---------------------------------------------------------------------------

:- pred place_blocks/4 # "Put the different blocks that @apl{lpdoc}
   generates itself (i.e., @tt{@@interface} and the rest (see
   @pred{placing_cmd/2}) where the document indicates. @var{Unplaced}
   comes back with the blocks that the document did not place. These
   are then placed in the default locations.".

place_blocks(R0, Blocks, R, Unplaced) :-
    place_blocks_(R0, Blocks, R, [], Placed),
    unplaced_blocks(Blocks, Placed, Unplaced).

% Walking the whole tree so that these are usable anywhere a doc
% string is, rather tahn only in the module comment.  (A "block" here
% is one of the pieces that lpdoc generates itself.)
place_blocks_(X, _Bs, Y, P, P0) :- var(X), !, Y = X, P0 = P.
% Do not walk into the text itself: these carry a list of character
% codes, which has nothing to place in it and is the bulk of a doctree.
place_blocks_(X, _Bs, Y, P, P0) :- text_leaf(X), !, Y = X, P0 = P.
place_blocks_(X, Bs, Y, P, P0) :- ( X = [] ; X = [_|_] ), !,
    place_blocks_list(X, Bs, Y, P, P0).
place_blocks_(X, Bs, Y, P, P0) :- placing_cmd(X, Name), !,
    ( member(Name-Block, Bs), \+ member(Name, P) ->
        block_content(Block, Y), P0 = [Name|P]
    ; % no such part here, or asked for twice: nothing to put
      Y = [], P0 = P
    ).
place_blocks_(X, Bs, Y, P, P0) :- functor(X, F, A), A > 0, !,
    X =.. [F|Args],
    place_blocks_list(Args, Bs, Args2, P, P0),
    Y =.. [F|Args2].
place_blocks_(X, _Bs, X, P, P).

% Blocks placed by hand are generated without the heading that lpdoc
% would have given it normally, so that the document's own section can
% be used. Otherwise, if a block is left to be placed in its normal
% position, it keeps its heading.
block_content(section_env(_Props, _Label, _Title, Body), Body) :- !.
block_content(Block, Block).

text_leaf(string_esc(_)).
text_leaf(string_verb(_)).
text_leaf(raw(_)).
text_leaf(raw_string(_)).

% The tail may be unbound: a doctree is not always a proper list.
place_blocks_list(Xs, _Bs, Ys, P, P0) :- var(Xs), !, Ys = Xs, P0 = P.
place_blocks_list([], _Bs, Ys, P, P0) :- !, Ys = [], P0 = P.
place_blocks_list([X|Xs], Bs, Ys, P, P0) :- !,
    Ys = [Y|Ys1],
    place_blocks_(X, Bs, Y, P, P1),
    place_blocks_list(Xs, Bs, Ys1, P1, P0).
place_blocks_list(Xs, _Bs, Xs, P, P). % not a list after all: leave it

unplaced_blocks([], _Placed, []).
unplaced_blocks([Name-Block|Bs], Placed, Us) :-
    ( member(Name, Placed) -> Us = Us0
    ; Us = [Name-Block|Us0]
    ),
    unplaced_blocks(Bs, Placed, Us0).

% Some space between the usage and interface box and what comes after
% it, for when that is a definition rather than a section heading,
% which would bring its own. Only section mode gets there: otherwise
% the definitions always open with a heading generated by lpdoc.
defs_separator(InterfaceR, DefsR, SepR) :-
    ( doctree_is_empty(InterfaceR) -> SepR = []
    ; starts_with_section(DefsR) -> SepR = []
    ; SepR = p("")
    ).

starts_with_section(X) :- var(X), !, fail.
starts_with_section(section_env(_, _, _, _)) :- !.
starts_with_section([X|Xs]) :- !,
    ( doctree_is_empty(X) -> starts_with_section(Xs)
    ; starts_with_section(X)
    ).
starts_with_section(_) :- fail.

% Blocks that this document does not want at all. Two ways of saying so,
% because a manual is not always uniform: the option, which goes in
% doc_mainopts or doc_compopts and so can differ between the main file
% and the components, and ":- doc(hide, imports)", which drops it for
% the one file it is written in.
hidden_block(Name, DocSt) :-
    block_name(Name),
    ( block_option(Name, Opt), docst_opt(Opt, DocSt) -> true
    ; doc_hides_block(Name)
    ).

block_name(Name) :- placing_cmd(_, Name).

% The option that drops each block. 
block_option(interface, no_interface).
block_option(imports,   no_imports).
block_option(toc,       no_toc).
block_option(appendix,  no_appendix).
block_option(ack,       no_ack).
block_option(bugs,      no_bugs).
block_option(changelog, no_changelog).

% ":- doc(hide, Name)", or a list holding it. The usual argument of hide
% is a Name/Arity, so a bare atom can only mean a block.
doc_hides_block(Name) :-
    ( clause_read(_, 1, doc(hide, Spec), _, _, _, _)
    ; clause_read(_, 1, comment(hide, Spec), _, _, _, _)
    ),
    ( atom(Spec) -> Spec == Name
    ; list(Spec), member(N, Spec), atom(N), N == Name
    ),
    !.

drop_hidden_blocks([], _DocSt, []).
drop_hidden_blocks([Name-Block|Bs], DocSt, Cs) :-
    ( hidden_block(Name, DocSt) -> Cs = Cs0
    ; Cs = [Name-Block|Cs0]
    ),
    drop_hidden_blocks(Bs, DocSt, Cs0).

% The block named Name, out of what place_blocks/4 gave back.
block_of(Name, Unplaced, R) :-
    ( member(Name-R0, Unplaced) -> R = R0 ; R = [] ).

%% ---------------------------------------------------------------------------

:- pred fmt_sectioned_defs/3 # "Lays out all the definitions of a file
   in the order they are written, with the sections declared in the
   source placed among them (see @pred{section_mode/0}). Definitions
   ahead of the first section keep no heading of their own.".

fmt_sectioned_defs(Groups, DocSt, R) :-
    fmt_sectioned_items(Groups, DocSt, ItemPs0),
    mod_doc_items(DocSt, ItemPs, ItemPs0),
    findall(Pos-0-sect(Level, Internal, TitleS, TitleR),
            ( source_section(Level, Internal, Title, Loc, Pos),
              parse_docstring_loc(DocSt, Loc, Title, TitleR),
              % for the message below: the title as written may carry
              % markup, and from a doccomment also a \dc{} mark
              doctree_to_rawtext(TitleR, DocSt, TitleS)
            ),
            SectPs),
    add_item_tag(ItemPs, ItemPs1),
    append(SectPs, ItemPs1, All0),
    % By position, sin normall section's position comes before the
    % definitions so that it contains them. However, they do end up in
    % the same position when they come from the same doccomment (since
    % a "%!" run is a single sentence, everything the translator
    % generates from it is recorded at the same line).
    keysort(All0, All1),
    strip_tag(All1, All),
    sectioned_seq(All, 1, none, R, Rest, Empties, []),
    ( Rest = [] -> true
    ; % cannot happen: level 1 closes nothing
      throw(error(unclosed_sections(Rest), fmt_sectioned_defs/3))
    ),
    warn_empty_sections(Empties).

% If a section has nothing to document under it, it is dropped from
% the documentation rather than printed as a bare heading, but not
% silently: one warning is issued per file, naming them, since a
% section grouping only internal predicates is a normal thing to
% write. Beginning its title with "_" says it is meant this way and
% avoids the warning (see internal_title/3).
add_item_tag([], []).
add_item_tag([Pos-X|Xs], [Pos-1-X|Ys]) :- add_item_tag(Xs, Ys).

strip_tag([], []).
strip_tag([Pos-_-X|Xs], [Pos-X|Ys]) :- strip_tag(Xs, Ys).

warn_empty_sections([]) :- !.
warn_empty_sections(Empties) :-
    length(Empties, N),
    empty_section_names(Empties, Names),
    autodoc_message(warning,
      "~w section(s) had nothing documented in them and were left out: ~s. "||
      "Begin the title with \"_\" for a section that groups code rather "||
      "than documentation.", [N, Names]).

empty_section_names([T], T) :- !.
empty_section_names([T|Ts], Names) :-
    empty_section_names(Ts, Names0),
    append(T, ", "||Names0, Names).

% Render every definition, tagged with where it was written.
fmt_sectioned_items([], _DocSt, []).
fmt_sectioned_items([g(DefKind, Items)|Gs], DocSt, Ps) :-
    fmt_sectioned_items_(Items, DefKind, DocSt, Ps, Ps0),
    fmt_sectioned_items(Gs, DocSt, Ps0).

fmt_sectioned_items_([], _DefKind, _DocSt, Ps, Ps).
fmt_sectioned_items_([P|Preds], DefKind, DocSt, [Pos-item(def, R)|Ps], Ps0) :-
    docst_mvar_get(DocSt, fileinfo, FileSt),
    fmt_definition(P, DefKind, FileSt, DocSt, R),
    pred_pos(P, Pos),
    fmt_sectioned_items_(Preds, DefKind, DocSt, Ps, Ps0).

% Turn the position-ordered stream into nested sections. Level is the
% level of the section currently open (1 when none is), so a section
% deeper than it nests inside, and one at its level or above closes it
% and is handed back to the caller in Rest.
% Es/Es0 collect the titles of the sections left out for being empty.
% Prev is what was last put at this level, so that a definition coming
% after text can be given some space: a definition is followed by
% vertical space but not preceded by any, so text would otherwise run
% straight into the one below it.
sectioned_seq([], _Level, _Prev, [], [], Es, Es).
sectioned_seq([Pos-sect(L, I, Title, TitleR)|Xs], Level, _Prev, Rs, Rest, Es, Es0) :- !,
    ( L > Level ->
        sectioned_seq(Xs, L, none, Body, Xs1, Es, Es1),
        ( Body == [] ->
            % Nothing documented under it: leave the heading out, and
            % note it unless the file said it groups code (see
            % warn_empty_sections/1). Note this also empties a section
            % whose only content was itself-empty subsections.
            Rs = Rs1,
            ( I = yes -> Es1 = Es2 ; Es1 = [Title|Es2] )
        ; Rs = [section_env([with_parent,level(L)], local_label(_), TitleR, Body)|Rs1],
          Es1 = Es2
        ),
        sectioned_seq(Xs1, Level, none, Rs1, Rest, Es2, Es0)
    ; Rs = [], Rest = [Pos-sect(L, I, Title, TitleR)|Xs], Es = Es0
    ).
sectioned_seq([_Pos-item(Kind, R)|Xs], Level, Prev, Rs, Rest, Es, Es0) :-
    ( Kind == def, Prev == text -> Rs = [p(""), R|Rs1]
    ; Rs = [R|Rs1]
    ),
    sectioned_seq(Xs, Level, Kind, Rs1, Rest, Es, Es0).

%% ---------------------------------------------------------------------------

:- pred fmt_definitions_kind/5
   # "Generates documentation for definitions of predicates,
     declarations, modes, etc. of a given kind.".

fmt_definitions_kind(DefKind, Desc, Items, DocSt, R) :-
    autodoc_message(verbose, "Documenting "||Desc), 
    ( Items = [] ->
        R = []
    ; fmt_definitions(Items, DefKind, DocSt, ItemsR),
      Title = "Documentation on "||Desc,
      R = section_env([with_parent,level(2),autogen], local_label(_), string_esc(Title), ItemsR)
    ).

%% ---------------------------------------------------------------------------

:- pred filter_out_exports/3 # "Eliminates the predicates already
   documented as exports so that they are not documented twice.".

filter_out_exports([],          _Exports, []).
filter_out_exports([F/A|Preds], Exports,  FPreds) :-
    member(F/A, Exports),
    !,
    filter_out_exports(Preds, Exports, FPreds).
filter_out_exports([PredList|Preds], Exports, FPreds) :-
    %% doc/2 argument is list
    list(PredList),
    !,
    filter_out_exports(PredList, Exports, FilteredPreds),
    filter_out_exports(Preds,    Exports, OtherFilteredPreds),
    append(FilteredPreds, OtherFilteredPreds, FPreds).
filter_out_exports([Pred|Preds], Exports, [Pred|FPreds]) :-
    filter_out_exports(Preds, Exports, FPreds).

%% ---------------------------------------------------------------------------

:- doc(subsection, "_Document Definitions (predicates or declarations)").

:- pred fmt_definitions/4
   # "Generates documentation for a list of predicates.

      One issue here, given that there may be reexports, is which
      assertions and code to use in the documentation. The best thing
      seems to be to use the assertions that are either in the file
      being documented or, if none exist, in the closest file in the
      reexport chain. This is symmetric with the fact that local code
      takes precedence over imported code.

      Thus, we treat the assertions in the current module first.
      Otherwise, we follow import chain.".

fmt_definitions([],     _,    _DocSt, []).
fmt_definitions([P|Ps], DefKind, DocSt, [R|Rs]) :-
    docst_mvar_get(DocSt, fileinfo, FileSt),
    fmt_definition(P, DefKind, FileSt, DocSt, R),
    fmt_definitions(Ps, DefKind, DocSt, Rs).

%% General case:
:- pred fmt_definition/5
   # "Generates documentation for one definition (predicate or declaration).".
% TODO: FileSt is passed due to reexport chains

fmt_definition(F/A, DefKind, FileSt, DocSt, R) :-
    FileSt = fileinfo(M, Base),
    %
    autodoc_message(verbose, 
       "Generating documentation for predicate or declaration ~w:~w/~w", 
       [M, F, A]),
    functor(P, F, A),
    predicate_usages(P, DefKind, M, DocSt, Usages),
    predicate_level_comment(F/A, Base, DocSt, CommentR, CommentHead),
    other_assertions(P, DefKind, M, DocSt, OtherAssrt),
    %
    ( ( DefKind == decl
      ; DefKind == modedef
      ) ->
        PType = DefKind
    ; look_for_pred_type(Usages, F/A, PType)
    ),
    % Check that there are assertions, get assertion type
    ( ( Usages \== []
      ; OtherAssrt \== []
      ; is_nonempty_doctree(CommentR)
      ) ->
        %% If there are any assertions, then succeed and thus 
        %% definitely document with them.
        NCommentR = CommentR
    ; ( ( \+ imports_pred(Base, _, F, A, _, _, _)
        ; defines(Base, F, A, _, _)
        ) -> %% No assertions, and predicate is not imported: too bad
          NCommentR = string_esc("No further documentation available for this predicate."),
          get_first_loc_for_pred(F, A, Loc),
          autodoc_message(note,Loc,
            "No assertions or comments found for ~w ~w", [PType, F/A])
      ; %% Else, probably imported (otherwise, fail globally)
        fail
      )
    ),
    !,
    assrt_type_text(PType, PText, _, _),
    %% In case of explicit arguments, CP should also be included...
    ( member(TmpAssrt, OtherAssrt),
        TmpAssrt = assertion_read(_, _, _, _, TmpNAss, _, _, _, _),
        assertion_body(_, _, _, _, TGP, _, TmpNAss),
        member(iso(_), TGP)
    ->  Standard = iso
    ; Standard = non_iso
    ),
    ( CommentHead = _/_ -> HeadR = []
    ; fmt_head_descriptor(CommentHead, PType, Standard, HeadR)
    ),
    %% Trying to catch props that are just declared with no comment:
    ( doctree_is_empty(NCommentR),
      Usages = [assertion_read(_, _, _, _, NAss, _, _, _, _)], %% N=1,
      assertion_body(_, _, _, _, _, [], NAss), %% I.e., no comment
      assrt_is_prop(PType) ->
        assrt_type_ptext(PType, PropText),
        atom_codes(F, FS),
        number_codes(A, AS),
        list_concat(["A ", PropText,
                ", defined as follows:@includedef{",
                FS, "/", AS,
                "}\n"], TNComment), %% Added \n
        get_first_loc_for_pred(F, A, Loc),
        autodoc_message(note, Loc, "No comment text for ~s ~w, including definition", [PropText, F/A]),
        parse_docstring0(DocSt, TNComment, NNCommentR0)
    ; NNCommentR0 = NCommentR
    ),      
    ( ( CommentHead = _/_ ; doctree_is_empty(NNCommentR0) ) ->
        NNCommentR1 = NNCommentR0
    ; NNCommentR1 = [p(""), NNCommentR0]
    ),
    % The language declarations
    doc_native_declarations(F/A, M, Base, DocSt, NativeR),
    % (not 'pred' assertions')
    doc_other_assertions(Usages, OtherAssrt, F/A, PType, DocSt, OtherAssrtR),
    % ('pred' assertions')
    doc_usages(Usages, F/A, PType, DocSt, UsagesR),
    % Put all together
    ( doctree_is_empty(NativeR),
      doctree_is_empty(OtherAssrtR) ->
        PredR = [UsagesR]
    ; PredR = [UsagesR, NativeR, OtherAssrtR]
    ),
    R = [defpred(local_label(_), PType, PText, F/A, HeadR, [
           NNCommentR1, PredR
         ]),
         sp("1"), raw_nl].
fmt_definition(F/A, DefKind, FileSt, DocSt, R) :-
    FileSt = fileinfo(M, Base),
    imports_pred(Base, UFile, F, A, _DefType, _Meta, _EndFile),
    base_name(UFile, UBase),
    defines_module(UBase, UM),
    M \== UM, %% To handle engine preds: they appear as imported 
    %% in the file in which they are defined!
    !,
    ( pred_has_docprop(F/A, doinclude) ->
        autodoc_message(verbose, "Following reexport chain for ~w to ~w", [F/A, UM]),
        fmt_definition(F/A, DefKind, fileinfo(UM, UBase), DocSt, R)
    ; autodoc_message(verbose, "~w reexported from ~w", [F/A, UM]),
      fmt_reexported(F/A, DefKind, UM, UBase, DocSt, R)
    ).

fmt_definition(P, _, _FileSt, _DocSt, R) :-
    R = [],
    autodoc_message(error,_, "Could not document predicate or new declaration ~w", [P]).

% TODO: The decision of leaving out the props may be revisited
:- pred fmt_reexported/6
   # "Generates documentation for a predicate that this module
      reexports from another one.  The documentation is not fully
      repeated: we do show the head (in the same way as the module it
      comes from), the usages (the assertions, taken from the
      @tt{.asr}), and the module it is reexported from, with a link
      to access the full documentation there. I.e., the block of call
      and exit properties is not included. A @tt{:- doc(doinclude,
      }@var{PredName}@tt{)} can be used to include the whole entry
      instead (see @pred{fmt_definition/5}), which is what to use when
      the original module is not part of the document being
      generated.".

fmt_reexported(F/A, DefKind, UM, UBase, DocSt, R) :-
    functor(P, F, A),
    predicate_usages(P, DefKind, UM, DocSt, Usages0),
    % (the type and the ISO mark are read before the properties go,
    % since both come from them)
    ( ( DefKind == decl
      ; DefKind == modedef
      ) ->
        PType = DefKind
    ; look_for_pred_type(Usages0, F/A, PType)
    ),
    assrt_type_text(PType, PText, _, _),
    usages_standard(Usages0, Standard),
    usages_head_only(Usages0, Usages),
    doc_usages(Usages, F/A, PType, DocSt, UsagesR),
    reexported_from_head(F/A, UBase, PType, Standard, DocSt, HeadR),
    reexported_from(UM, DocSt, FromR),
    docst_mdata_assertz(idx_reexport(F/A, UM), DocSt), % (for index.json, see autodoc_html.pl)
    R = [defpred(local_label(_), PType, PText, F/A, HeadR, [
           UsagesR, p(""), FromR
         ]),
         sp("1"), raw_nl].

% The head, as in the original module, e.g.  "open(File, Mode,
% Stream)", with its ISO mark. Only the head is taken: the
% description stays where the predicate is documented.
reexported_from_head(F/A, UBase, PType, Standard, DocSt, HeadR) :-
    ( get_ext_doc(UBase, F/A, DocSt, Head0, _) -> Head = Head0
    ; Head = F/A
    ),
    fmt_head_descriptor(Head, PType, Standard, HeadR).

usages_standard(Usages, Standard) :-
    ( member(assertion_read(_, _, _, _, NAss, _, _, _, _), Usages),
      assertion_body(_, _, _, _, GP, _, NAss),
      member(iso(_), GP) ->
        Standard = iso
    ; Standard = non_iso
    ).

% Where it comes from. The @lib command links to the documentation of
% the module wherever it is: another chapter here, or another manual
% through the cross-manual references.
reexported_from(UM, DocSt, FromR) :-
    atom_codes(UM, UMS),
    list_concat(["Reexported from @lib{", UMS, "}."], Text),
    parse_docstring0(DocSt, Text, FromR).

% The same assertions with their property fields emptied, keeping the
% head and the comment that goes with it (see fmt_reexported/5). The
% properties are dropped here rather than after formatting them because
% formatting resolves each property name, and a module that merely
% reexports a predicate need not see the properties its assertions are
% written with: 'classic_predicates' reexports 'winpath/3' from
% 'system', whose 'winpath_option/1' is not visible there.
usages_head_only([], []).
usages_head_only([A0|As0], [A|As]) :-
    ( A0 = assertion_read(P, M, Status, Type, NAss0, Dict, S, LB, LE),
      assertion_body(PB, _DP, _CP, _AP, _GP, CO, NAss0) ->
        assertion_body(PB, [], [], [], [], CO, NAss),
        A = assertion_read(P, M, Status, Type, NAss, Dict, S, LB, LE)
    ; A = A0
    ),
    usages_head_only(As0, As).

%% ---------------------------------------------------------------------------
%% Abstracted out parts of doc_predicate:

%% Get the assertions that describe usages (defkind_pred type):
%% (do not get decl or modedef assrts; if documenting decl or modedef, 
%% then get only decl or modedef  assrts)
predicate_usages(P, DefKind, M, DocSt, Usages) :-
    findall(Assrt, enum_predicate_usages(P, DefKind, M, DocSt, Assrt), Usages).

enum_predicate_usages(P, DefKind, M, DocSt, Assrt) :-
    doc_assertion_read(P, M, Status, Type, NAss, Dict, S, LB, LE),
    ( nonvar(DefKind) ->
        ( ( DefKind = decl
          ; DefKind = modedef
          ) ->
            Type = DefKind
        ; \+ Type = decl,
          \+ Type = modedef
        )
    ; true
    ),
    defkind_pred(Type),
    % (findall does internally backtracking, which undoes variable bindings)
    bind_dict_varnames(Dict),
    Assrt = assertion_read(P, M, Status, Type, NAss, Dict, S, LB, LE),
    \+ omit_usage(Assrt, DocSt).

%% Get any comment declarations, compute CommentHead:
predicate_level_comment(F/A, Base, DocSt, CommentR, CommentHead) :-
    functor(CP, F, A),
    % TODO: cuts were missing here, remove this comment if everything is OK
    ( CommentR = ~get_doc(pred(F/A), dofail, DocSt) ->
        CommentHead = F/A
    ; CommentR = ~get_doc(pred(CP), dofail, DocSt) ->
        CommentHead = CP
    ; % Following a reexport chain, Base is the module the predicate
      % comes from, where the info is located
      get_ext_doc(Base, F/A, DocSt, CommentHead, CommentR) ->
        true
    ; CommentHead = F/A, empty_doctree(CommentR)
    ).

%% Get any other assertions:
%% (except for decls)
other_assertions(_P, DefKind, _M, _DocSt, []) :-
    DefKind == decl,
    !.
other_assertions(P, _DefKind, M, DocSt, OtherAssrt) :-
    findall(Assrt, enum_other_assertions(P, M, DocSt, Assrt), OtherAssrt).

enum_other_assertions(P, M, DocSt, Assrt) :-
    doc_assertion_read(P, M, Status, Type, NAss, Dict, S, LB, LE),
    \+ defkind_pred(Type),
    bind_dict_varnames(Dict),
    Assrt = assertion_read(P, M, Status, Type, NAss, Dict, S, LB, LE),
    \+ omit_usage(Assrt, DocSt).

% This usage should be omitted
omit_usage(Assrt, _DocSt) :-
    % If no info, then don't document!
    Assrt = assertion_read(CP, _M, _Status, _PType, NAss, _, _, _, _),
    assertion_body(_, [], [], [], [], [], NAss),
    CP =.. [_|Args],
    allvars(Args),
    !.
omit_usage(Assrt, DocSt) :-
    % Do not document 'test' assertions unless it is specified in DocSt
    PType = test,
    Assrt = assertion_read(_CP, _M, _Status, PType, NAss, _, _, _, _),
    assertion_body(_, _, _, _, GP, _, NAss),
    ( \+ docst_opt(tests, DocSt),
      \+ member(example(_), GP)
    ; 
        docst_opt(no_examples, DocSt)
    ),
    !.

%% ---------------------------------------------------------------------------
:- pred look_for_pred_type(L, P, T) ::
    (list(L), predname(P), defkind_pred_ext(T)) #
"@var{T} is the type of the predicate described by the assertions
   in @var{L} for predicate @var{P}.".

:- regtype defkind_pred_ext/1.
defkind_pred_ext(_).

%% If no explicit type found (e.g., only basic assertions) then assume pred
%% (unless explicitly declared as a new_declaration)
look_for_pred_type([], _, Type) :-
    nonvar(Type),
    !.
look_for_pred_type([], F/A, Type) :-
    var(Type),
    clause_read(_, 1, new_declaration(F/A), _, _, _, _),
    !,
    Type = decl.
look_for_pred_type([], _, Type) :-
    var(Type),
    !,
    Type = pred.
look_for_pred_type(
        [assertion_read(_P, _M, _S, RType, NAss, _Dict, S, LB, LE)|R], _,
        Type) :-
    patch_special_prop(RType, NAss, AType), %% Special case for regtypes
    handle_pred_type(AType, R, Type, loc(S, LB, LE)).

handle_pred_type(AType, R, Type, _Loc) :-
    var(Type),
    (defkind_pred(AType) ; special_prop(_, AType)),
    !,
    %% We assume that this is the type.
    Type = AType,
    look_for_pred_type(R, _, Type).
handle_pred_type(AType, R, Type, Loc) :-
    nonvar(Type),
    defkind_pred(AType),
    !,
    %% Must be identical to previously found type.
    ( Type == AType -> true
    ; autodoc_message(warning, Loc,
        "Incompatible assertion types ~w and ~w", [Type, AType]),
      fail
    ),
    look_for_pred_type(R, _, Type).
handle_pred_type(_AType, R, Type, _Loc) :-
    %% Else, we continue looking.
    look_for_pred_type(R, _, Type).

%% ---------------------------------------------------------------------------
:- pred doc_native_declarations/5 # "Generates documentation for the
   native declarations, such as @decl{dynamic/1}, @decl{multifile/1},
   etc. Implicit is a special case.".

doc_native_declarations(F/A, _M, Base, _DocSt, NativeR) :-
    ( defines(Base, F, A, Type, Meta) ->
        fmt_native_declaration(normal(Type, Meta), DefR)
    ; DefR = []
    ),
    ( def_multifile(Base, F, A, Mode) -> % (static, dynamic, concurrent)
        fmt_native_declaration(multifile(Mode), MultiR)
    ; MultiR = []
    ),
    NativeR = [DefR, MultiR].

fmt_native_declaration(normal(Type, Meta), R) :- !,
    fmt_type_info(Type, TypeR),
    fmt_meta_info(Meta, MetaR),
    R = [TypeR, MetaR].
fmt_native_declaration(multifile(Type), R) :- !,
    MultiR = [raw_nl, string_esc("The predicate is "), em(string_esc("multifile")), string_esc("."),
              linebreak],
    fmt_type_info(Type, TypeR),
    R = [MultiR, TypeR].
fmt_native_declaration(Mode, R) :-
    fmt_type_info(Mode, R).

%% Static and implicit not interesting to document.
fmt_type_info(static, R) :- !, R = [].
fmt_type_info(implicit, R) :- !, R = [].
fmt_type_info(Type, R) :-
    atom_codes(Type, TypeS),
    R = [raw_nl,
         string_esc("The predicate is of type "),
         em(string_esc(TypeS)),
         string_esc("."),
         linebreak].

fmt_meta_info(0, R) :- !, R = [].
fmt_meta_info(Meta, R) :-
    format_to_string("~w", [Meta], MetaS),
    R = [raw_nl,
         em(string_esc("Meta-predicate")),
         string_esc(" with arguments: "),
         tt(string_esc(MetaS)),
         string_esc("."),
         linebreak].

%% ---------------------------------------------------------------------------
:- pred doc_other_assertions/6 # "Generates documentation for assertions 
   other than @tt{pred} assertions.".

doc_other_assertions(Usages, OtherAssrt, P, Type, DocSt, R) :-
    ( show_other_assrt_header(Usages, OtherAssrt) ->
        gen_other_assrt_header(R0),
        R = [R0,Ra]
    ; R = [Ra]
    ),
    doc_other_assertions_(OtherAssrt, P, Type, DocSt, Ra).

doc_other_assertions_([], _P, _Type, _DocSt, []) :- !.
doc_other_assertions_([Assrt|Assrts], _P, Type, DocSt, [AssrtR|AssrtsR]) :-
    doc_usage(Assrt, _, -1, Type, DocSt, AssrtR),   
    doc_other_assertions_(Assrts, _P, Type, DocSt, AssrtsR).

% Do I need to show the 'other assertions' message?
show_other_assrt_header(Usages, OtherAssrt) :-
    Usages = [_|_], % length > 0
    OtherAssrt = [_|_]. % length > 0

gen_other_assrt_header(R) :-
    R = [raw_nl, bf(string_esc("Other properties:")), string_esc(" "), linebreak].

%% ---------------------------------------------------------------------------
:- pred doc_usages/5 # "Generates documentation for each @em{usage} of
   a predicate (as declared in a @tt{pred} assertion).".

doc_usages(Usages, F/A, PType, DocSt, UsagesR) :-
    ( Usages = [_,_|_] -> % length > 1
        Multiple = 1
    ; Multiple = 0
    ),
    doc_usages_(Usages, 1, Multiple, F/A, PType, DocSt, UsagesR).

doc_usages_([], _N, _Multiple, _P, _PType, _DocSt, []) :- !.
doc_usages_([Usage|Usages], N, Multiple, _P, PType, DocSt, [UsageR|UsagesR]) :-
    doc_usage(Usage, N, Multiple, PType, DocSt, UsageR),
    N1 is N+1,
    doc_usages_(Usages, N1, Multiple, _P, PType, DocSt, UsagesR).

doc_usage(Assrt, N, Multiple, PType, DocSt, UsageR) :-
    Assrt = assertion_read(_P, _M, Status, AType, NAss, _Dict, S, LB, LE),
    Loc = loc(S, LB, LE),
    assertion_body(P, DP, CP, AP, GP, CO, NAss),
    fix_var_arg_names(P, Loc, NP),
    ( member(iso(_), GP), Multiple \== -1 -> %% Done differently for gen props
        Standard = iso
    ; Standard = non_iso
    ),
    ( docst_opt(no_isoline, DocSt),
      select(iso(_), GP, NNNGP) ->
        true
    ; NNNGP = GP
    ),
    ( select(example(_), NNNGP, NNGP) -> % Just marks that test is an example.
        NAType = example
    ; NNGP = NNNGP,
      NAType = AType
    ),
    ( (\+ docst_opt(regtype_props, DocSt)),
      select(regtype(_), NNGP, NGP) ->
        true
    ; NNGP = NGP
    ),
    %
    ( CO=[], DP=[], CP=[], AP=[], NGP=[] ->
        UsageR = [] % No info
    ; ( docst_opt(status, DocSt) ->
          gen_status_str(Status, NAType, StatusStr)
      ; StatusStr = [] % (do not show assertion status)
      ),
      gen_usage_str(N, NAType, Multiple, UsageStr),
      % TODO: Extract a descriptive head from the normalized assertion
      % Documenting a general property or empty usage
      fmt_head_descriptor(NP, PType, Standard, HeadR),
      %
      doc_description(CO, Loc, NP, DocSt, DescR),
      %% Cond used to see whether calls and comp props are conditional
      ( CP = [] -> Cond = empty ; Cond = full ),
      %
      doc_site(compat, Loc, Cond, DP,  NP, PType,  Status, DocSt, DPR),
      %
      doc_site(call,   Loc, Cond, CP,  NP, AType, Status, DocSt, CPR),
      doc_site(answer, Loc, Cond, AP,  NP, AType, Status, DocSt, APR),
      %
      doc_site(global, Loc, Cond, NGP, NP, AType, Status, DocSt, NGPR),
      UsageR = defassrt(Status, StatusStr, UsageStr, HeadR, DescR, assrtprops(DPR, CPR, APR, NGPR))
    ).

fmt_head_descriptor(P, PType, Standard, HeadR) :-
    ( P=_F/_A ->
        % % Alternative: show F/A
        % format_to_string("~w/~w", [F, A], PS),
        % R1 = [tt(string_esc(PS))]
        % Alternative: show nothing (assumes that names are elsewhere)
        R1 = []
    ; assrt_type_text(PType, _Text, Prefix, Postfix),
      format_to_string("~w", [P], PS),
      R1 = [string_esc(Prefix), tt(string_esc(PS)), string_esc(Postfix)]
    ),
    fmt_standard(Standard, StandardR),
    ( StandardR = [] ->
        HeadR0 = R1
    ; HeadR0 = left_and_right(R1, StandardR)
    ),
    ( HeadR0 = [] ->
        HeadR = HeadR0
    ; HeadR = [HeadR0, raw_nl]
    ).

fmt_standard(iso, R) :- !,
    R = iso("").
fmt_standard(_Standard, []).

gen_status_str(_Status, test, StatusStr) :- !, StatusStr = "".
gen_status_str(_Status, entry, StatusStr) :- !, StatusStr = "".
gen_status_str(Status, _AType, StatusStr) :-
    % Name for other assertions (take from status)
    % TODO: check at compile time that we cover all cases
    %   in assertions_props:assrt_status/1
    ( Status = true ->  StatusStr = "True"
    ; Status = false -> StatusStr = "False"
    ; Status = check -> StatusStr = "Check"
    ; Status = checked -> StatusStr = "Checked"
    ; Status = trust -> StatusStr = "Trust"
    ; StatusStr = "" % throw(error(unknown_assrt_status(Status), gen_status_str/5))
    ).

gen_usage_str(_N, test, _Multiple, UsageStr) :- !,
    % TODO: Probably not right.
    UsageStr = "Test:".
gen_usage_str(_N, example, _Multiple, UsageStr) :- !,
    UsageStr = "Example:".
gen_usage_str(_N, entry, _Multiple, UsageStr) :- !,
    % TODO: check.
    UsageStr = "Module entry condition:".
gen_usage_str(N, _AType, Multiple, UsageStr) :-
    usage_str(N, Multiple, UsageStr).

usage_str(N, Multiple, Str) :-
    ( Multiple = 1 ->
        format_to_string("Usage ~w:", N, Str)
    ; Multiple = 0 ->
        Str = "Usage:"
    ; Str = "" % (not a usage)
    ).

allvars([]).
allvars([H|T]) :-
    var(H),
    allvars(T).

%% ---------------------------------------------------------------------------
:- use_module(library(assertions/assertions_props), [assrt_type/1]).

:- pred assrt_type_text(PType,Text,Prefix,Postfix) 
    : (assrt_type(PType))
       => (string(Text), string(Prefix), string(Postfix))
    # "@var{Text} is an appropriate text for the header for
       @var{PType}.  Same for @var{Prefix} and @var{Postfix}".

assrt_type_text(pred,    "PREDICATE",   "",    "") :- !.
assrt_type_text(compat,  "PREDICATE",   "",    "") :- !.
assrt_type_text(calls,   "PREDICATE",   "",    "") :- !.
assrt_type_text(success, "PREDICATE",   "",    "") :- !.
assrt_type_text(comp,    "PREDICATE",   "",    "") :- !.
%% assrt_type_text(func,    "FUNCTION",    "",    "") :- !.
assrt_type_text(prop,    "PROPERTY",    "",    "") :- !.
assrt_type_text(regtype, "REGTYPE",     "",    "") :- !.
assrt_type_text(decl,    "DECLARATION", ":- ", ".") :- !.
assrt_type_text(modedef, "MODE",        "",    "") :- !.
assrt_type_text(_,       "UNKNOWN",     "",    "") :- !.

% Text for the assertion type that can be used in paragraphs
% TODO: incomplete
assrt_type_ptext(prop, "property").
assrt_type_ptext(regtype, "regular type").

% The assertion is a property (or some kind of property).
assrt_is_prop(prop).
assrt_is_prop(regtype).

%% ---------------------------------------------------------------------------

:- pred doc_site/9 # "Generates documentation for each program point
   site (@tt{compat}, @tt{call}, @tt{answer}, @tt{global}) of a
   predicate.".

doc_site(_T, _Loc, _Cond, Props, _P, _PType, _Status, _DocSt, R) :-
    Props = [],
    !,
    R = [].
doc_site(T, Loc, Cond, Props, P, PType, Status, DocSt, R) :-
    site_text(T, Cond, PType, Status, Text, Bullet),
    !,
    fmt_site_begin(Text, Bullet, BeginR),
    doc_properties(Props, Loc, P, DocSt, PropsR),
    R = [BeginR, PropsR, raw_nl].
doc_site(T, Loc, _Cond, Props, P, _PType, _Status, _DocSt, R) :-
    R = [],
    autodoc_message(warning, Loc,
        "Problem while formatting ~w properties ~w for predicate ~w",
        [T, Props, P]).

fmt_site_begin(Text, bullet, BeginR) :-
    BeginR = [item(""), em(string_esc(Text))].
fmt_site_begin(Text, nobullet, BeginR) :-
    BeginR = [linebreak, em(string_esc(Text)), raw_nl].

site_text(compat, _Cond, pred, Status, Text, bullet) :-
    %% Special case for true/trust pred, compat properties:
    ( Status = true ; Status = trust ),
    !,
    Text = "Calls should, and exit will be compatible with:".
site_text(compat, _Cond, _PType, Status, Text, bullet) :-
    !,
    status_text_infix(Status, SText),
    list_concat(["Call and exit ", SText, " compatible with:"], Text).
site_text(T, Cond, PType, Status, Text, Bullet) :-
    status_text_prefix(PType, T, Cond, PText, Bullet),
    status_text_mode(Status, PType, T, MText),
    prog_point_text(T, PPText),
    !,
    list_concat([PText, " ", MText, " ", PPText], Text).

%:- use_module(library(format), [format/3]).

status_text_infix(trust,   "are").
status_text_infix(true,    "are").
status_text_infix(false,   "are not").
status_text_infix(check,   "should be").
status_text_infix(checked, "are").

status_text_prefix(modedef, _,      _,
               "The following properties", bullet) :- !.
status_text_prefix(pred,    _,      _,
               "The following properties", bullet) :- !.
status_text_prefix(prop,    _,      _,
               "The following properties", bullet) :- !.
status_text_prefix(calls,   _,      _,
               "The following properties", bullet) :- !.
status_text_prefix(entry,    _,      _,
               "The following properties", bullet) :- !.
status_text_prefix(decl,    _,      _,
               "The following properties", bullet) :- !.
% 'call' site
status_text_prefix(_,       call,   _,
               "If the following properties", bullet).
% 'answer' site
status_text_prefix(_,       answer, full,
               "then the following properties", nobullet).
status_text_prefix(_,       answer, empty,
               "The following properties", bullet).
% 'global' site
status_text_prefix(_,       global, full,
               "then the following properties", nobullet).
status_text_prefix(_,       global, empty,
               "The following properties", bullet).

%% Introduced special case for guard
status_text_mode(_, modedef, _,    "are added") :- !.
status_text_mode(_, success, call, "hold") :- !.
status_text_mode(_, test, call, "hold") :- !.
status_text_mode(_, comp,    call, "hold") :- !.
%% Introduced special case for true/trust pred.
status_text_mode(trust,   pred, call, "should hold") :- !.
status_text_mode(trust,   _,    _,    "hold").
status_text_mode(true,    pred, call, "should hold") :- !.
status_text_mode(true,    _,    _,    "hold").
% TODO: This 'do not hold' should not be applied in the condition (i.e. in the call?) (not (p -> q)) == (p -> not q)
%       (JFMC)
status_text_mode(false,   _,    _,    "do not hold").
status_text_mode(check,   _,    _,    "should hold").
status_text_mode(checked, _,    _,    "are proved to hold").

prog_point_text(call,   "at call time:").
prog_point_text(answer, "upon exit:").
prog_point_text(global, "globally:").

%% ---------------------------------------------------------------------------
:- pred doc_properties/5
# "Generates documentation for a conjunction (list) of properties.".

doc_properties([], _Loc, _P, _DocSt, []) :- !.
doc_properties([Prop|Props], Loc, P, DocSt, [PropR|PropsR]) :- !,
    doc_property(Prop, Loc, P, DocSt, PropR),
    doc_properties(Props, Loc, P, DocSt, PropsR).
doc_properties(Prop, Loc, P, DocSt, PropR) :-
    doc_property(Prop, Loc, P, DocSt, PropR).

doc_property(true, _Loc, _P, _DocSt, PropR) :- !,
    PropR = nop.
doc_property(Prop, Loc, P, DocSt, PropR) :-
    ( prop_format(DocSt, Prop, Loc, PM, BasicFormat, VarDict) ->
        ( docst_opt(literal_props, DocSt) ->
            empty_doctree(DocR)
        ; DocR = BasicFormat
        ),
        ( PM = user(_),
          defines_module(PBase, PM),
          path_basename(PBase, UFName) ->
            NPM = user('...'/UFName)
        ; NPM = PM
        )
    ; NPM = undefined,
      DocR = undefined,
      VarDict = [],
      autodoc_message(error, Loc, "Unknown property ~w in assertion for ~w", [Prop, P]),
      flush_output(user)
    ),
    fmt_property(DocSt, Prop, NPM, DocR, VarDict, PropR).

%% -literalprops -nopropnames -noundefined -nopropsepln

fmt_property(DocSt, Prop, PM, DocString, VarDict, PropR) :-
    ( ( docst_opt(literal_props, DocSt)
      ; doctree_is_empty(DocString)
      ; DocString == undefined
      ) ->
        fmt_propcode(PM, Prop, DocSt, PropLitR)
    ; fill_vardict(VarDict),
      PropLitR = DocString
    ),
    ( ( DocString\==undefined
      ; docst_opt(no_undefined, DocSt)
      ) ->
        UndefR = []
    ; UndefR = string_esc(" (undefined property)")
    ),
    ( ( DocString==undefined
      ; docst_opt(no_propnames, DocSt)
      ; docst_opt(literal_props, DocSt)
      ) ->
        DescR = []
    ; functor(Prop, F, A),
      Desc = F/A,
      fmt_propcode(PM, Desc, DocSt, Desc2),
      DescR = [string_esc(" ("), Desc2, string_esc(")")]
    ),
    !,
    ( docst_opt(no_propsepln, DocSt) ->
        PropR = [string_esc(" "), PropLitR, UndefR, DescR, string_esc(".")]
    ; PropR = [linebreak, left_and_right([PropLitR, raw_nl], [UndefR, DescR])]
    ).
fmt_property(_DocSt, Prop, PM, _DocString, _VarDict, PropR) :-
    PropR = [],
    autodoc_message(error,"Could not format property ~w:~w", [PM, Prop]).   

fmt_propcode(PM, Prop, DocSt, R) :-
    % TODO: the module is ignored for indexing; wrong
    format_to_string("~w", [Prop], Ref),
    ( docst_opt(propmods, DocSt) ->
        format_to_string("~w:~w", [PM, Prop], S)
    ; S = Ref
    ),
    ( docst_opt(no_propuses, DocSt) -> Mode = use_noidx
    ; Mode = use
    ),
    R = [idx_env(Mode, prop, localnum_label(_), string_esc(Ref), string_esc(S))].

fill_vardict([]).
fill_vardict([X=V|Ds]) :-
    format_to_string("~w", [V], S),
    X = var([string_esc(S)]),
    fill_vardict(Ds).

%% ---------------------------------------------------------------------------
:- pred doc_description/5
# "Generates documentation for a predicate or prop description.".

doc_description(Desc, _Loc, P, _DocSt, DescR) :-
    Desc = [],
    ( P = F/A -> true
    ; functor(P, F, A)
    ),
    !,
    DescR = [].
%%      autodoc_message(note, "No comment found for usage in ~w/~w",[F,A]).
doc_description(Desc, Loc, _P, DocSt, DescR) :-
    parse_docstring_loc(DocSt, Loc, Desc, DescR).

%% ---------------------------------------------------------------------------
:- pred prop_format(DocSt, Prop, Loc, PM, BasicFormat, VarDict)

# "Given a property @var{Prop} (which appears in an assertion), a
   string is generated which expresses in words the meaning of the
   property. In order to be able to do this, a documentation string
   must be provided (in a standard declaration) in the place where the
   property itself is defined and documented. Such property
   definitions may be in the same module or exported by any module
   visible -- through @pred{use_module/1} -- to the module being
   documented.  Some complication comes from the fact that the
   documentation should be generated in terms of the variables
   appearing in @var{Prop}, rather than the ones in the original
   definition. The output is @var{BasicFormat} (containing free
   variables in the places where the variables names should appear)
   and a list of pairs @var{VarDict} relating the free variables with
   the (possibly repeated) variable names. @var{PM} is the module in
   which the property is defined.".

prop_format(DocSt, Prop, Loc, PM, BasicFormat, VarDict) :-
    nonvar(Prop),
    % Get assertion
    doc_assertion_read(Prop, PM, _PStatus, PType, NAss, PDict, _, _, _),
    defkind_prop(PType), %% prop, ...
    %% Should add also ~imports(M,AM,F,A), but, since this is flagged 
    %% during normalization, here we use whatever we can find.
    % Get comment field
    assertion_body(Prop, _DP, _CP, _AP, _GP, Comment, NAss),
    % Rewrite the comment
    maybe_remove_full_stop(DocSt, Comment, Comment2),
    parse_docstring_loc(DocSt, Loc, Comment2, Comment3),
    doctree_putvars(Comment3, DocSt, PDict, VarDict, BasicFormat).

maybe_remove_full_stop(DocSt, DocString, DocString2) :-
    ( ( docst_opt(no_propsepln, DocSt),
        list_concat([NewDocString, "."], DocString)
      ) -> %% Just to make it nicer: get rid of final full stop.
        DocString2 = NewDocString
    ; DocString2 = DocString
    ).

%% ---------------------------------------------------------------------------

:- use_module(lpdoc(autodoc_aux), [all_vars/1]).

:- pred fix_var_arg_names(H, Loc, NH)
 # "In both @var{NH} and @var{H} the arguments of @var{H} which are
   vars are replaced with the name of their argument position, i.e.,
   @tt{fix_var_arg_names(p(X,a),p('Arg1',a)}. However, if all
   arguments of @var{H} are originally free variables, then @var{NH}
   is of the form @tt{F/A}, where @tt{F} is the principal functor of
   @var{H} and @tt{A} its arity. An exception to this occurs when
   there is a @pred{doc/2} declaration whose first argument is a
   predicate descriptor specifying argument names: these names are
   used in this case instead of 'ArgN'.".

fix_var_arg_names(H, _Loc, NH) :-
    functor(H, F, A),
    get_doc_pred_varnames(F/A, CArgs),
    H =.. [_|Args],
    ( all_vars(Args) -> NH=F/A ; NH=H ),
    fix_var_arg_names_(Args, CArgs).

fix_var_arg_names_([], []) :- !.
fix_var_arg_names_([Arg|Args], [CArg|CArgs]) :-
    ( var(Arg) ->
        Arg = CArg
    ; true
    ),
    fix_var_arg_names_(Args, CArgs).

% ---------------------------------------------------------------------------

% Format the input list of doctree as a comma-separated, dot-ended
% doctree.
fmt_commas_period([], []) :- !.
fmt_commas_period([A], [R]) :- !,
    R = [A, string_esc(".")].
fmt_commas_period([A|As], [R|Rs]) :-
    R = [A, string_esc(", ")],
    fmt_commas_period(As, Rs).

% ===========================================================================

:- doc(section, "Compute Global References for a Module").
% TODO: This could be optimized! It is the same for every module (profile it!)

:- export(autodoc_compute_grefs/3).
:- pred autodoc_compute_grefs/3 # "Compute the globally resolved
references (including bibliography)".
% (do not call for components)
autodoc_compute_grefs(Backend, Mod, Opts) :-
    autodoc_message(progress, "Resolving references globally", []),
    docst_new_no_src(Backend, Mod, Opts, DocSt),
    compute_refs_and_biblio(DocSt),
    % Say which labels this manual defines, so that the others can refer
    % to them (see write_refs_index/1)
    write_refs_index(DocSt),
    autodoc_message(verbose,"Done resolving references", []).

% ===========================================================================

:- doc(section, "doctree Translation and Output").

:- export(autodoc_translate_doctree/3).
:- pred autodoc_translate_doctree/3 # "Translate the doctree using the specific
backend".
autodoc_translate_doctree(Backend, Opts, Mod) :-
    autodoc_message(progress, "Running ~w backend for ~w", [Backend, Mod]),
    docst_new_no_src(Backend, Mod, Opts, DocSt),
    absfile_for_subtarget(Mod, Backend, cr, OutFile),
    doctree_restore_and_write(Mod, OutFile, DocSt),
    % TODO: This generates the infoindex if necessary; generalize for other formats
    ( docst_currmod_is_main(DocSt),
      Backend = texinfo ->
        fmt_infodir_entry2(DocSt, Mod)
    ; docst_currmod_is_main(DocSt),
      autodoc_main_output_hook(Backend, DocSt) ->
        true
    ; true
    ),
    autodoc_message(verbose, "Done running ~w backend for ~w", [Backend,Mod]).

% More output of a backend for the main file, once it is translated
% (when the references of all the files are known)
:- multifile autodoc_main_output_hook/2.

% ---------------------------------------------------------------------------

%:- export(fmt_infodir_entry2/2).
fmt_infodir_entry2(DocSt, Mod) :-
    % TODO: Why don't we write the file directly?
    % Write to a '*dir.info' file
    % (this is later renamed to .infoindex; cannot use infoindex
    %  here because Mod is the same as for the main file,
    %  which makes doctree_to_file overwrite some important
    %  intermediate files)
    infodir_base(Mod, ModInfodir),
    %
    docst_backend(DocSt, Backend),
    absfile_for_subtarget(ModInfodir, Backend, cr, OutFile),
    %
    docst_set_currmod(DocSt, ModInfodir, DocSt1),
    doctree_restore_and_write_norefs(ModInfodir, OutFile, DocSt1).

% ---------------------------------------------------------------------------

doctree_restore_and_write(Mod, OutFile, DocSt) :-
    % Now that (global) references are computed, restore the
    % doctree, references, and translate.
    docst_backend(DocSt, Backend),
    absfile_for_subtarget(Mod, Backend, dr, RFile),
    timed_sub(restore_dr, Mod, doctree_restore(RFile, R)),
    open(OutFile, write, OS),
    timed_sub(write_out, Mod,
              doctree_prepare_docst_translate_and_write(R, DocSt, OS)),
    close(OS).

% TODO: For infoindex generation. Is it worth a special case?
doctree_restore_and_write_norefs(Mod, OutFile, DocSt) :-
    docst_backend(DocSt, Backend),
    absfile_for_subtarget(Mod, Backend, dr, RFile),
    doctree_restore(RFile, R),
    open(OutFile, write, OS),
    doctree_translate_and_write(R, DocSt, OS),
    close(OS).

% ===========================================================================

:- doc(section, "Finish Document and Generate Alternative Output").

% Check if all third-party external tools are available
:- multifile autodoc_is_operational_hook/2.
:- export(autodoc_is_operational/2).
autodoc_is_operational(Backend, Alt) :- % (Alt='' for default)
    autodoc_is_operational_hook(Backend, Alt).

% Generate (main) output by this backend
:- multifile autodoc_finish_hook/1.
:- export(autodoc_finish/1).
autodoc_finish(Backend) :-
    autodoc_finish_hook(Backend).

% Generate alternative output by this backend
:- multifile autodoc_gen_alternative_hook/2.
:- export(autodoc_gen_alternative/2).
autodoc_gen_alternative(Backend, Alt) :-
    autodoc_gen_alternative_hook(Backend, Alt).

% ===========================================================================

:- doc(section, "_Auxiliary Definitions").

:- pred eliminate_duplicates(X,Y) # "@var{Y} is @var{X} where
   duplicated elements has been removed".

eliminate_duplicates(X, Y) :-
    eliminate_duplicates_(X, [], Y).

eliminate_duplicates_([],    _,    []).
eliminate_duplicates_([H|T], Seen, NT) :-
    member(H, Seen),
    !,
    eliminate_duplicates_(T, Seen, NT).
eliminate_duplicates_([H|T], Seen, [H|NT]) :-
    eliminate_duplicates_(T, [H|Seen], NT).

% ===========================================================================

:- doc(section, "_Tasks and Issues (private)").

:- doc(subsection, "_Future Work").

:- doc(bug, "Reexports: now included if 'doinclude'. Perhaps instead
   include by default and not do it with 'hide'?").

:- doc(bug, "We need to have a stanalone way to create a projected,
   local subset of the (clip) bibtex files within the Ciao tree in
   order to make the manuals standalone. Probably with the bibtools
   bundle. For now it is done with a script and bibtool (see the
   alldocs bundle).").

:- doc(bug, "Fix utf8, texinfo (basically done). Images?").

:- doc(bug, "Include a quick tutorial (e.g., the calculator.pl one).").

:- doc(bug, "Add a @@flag@{Flag@} command to name Prolog flags
   (interpret the @pred{define_flag/3} multifile to document flags
   defined in modules).").

:- doc(bug, "We also need to have a flags index and
   document them better. Flags like multi_arity_warnings,
   discontiguous_warnings, single_var_warnings, fileerrors, etc. are
   not well documented / undocumented. Other flags: read_hiord,
   read_curly_blocks, read_postfix_blocks, read_string_data_type,
   read_infix_dot, write_strings, rtchecks_inline, runtime_checks,
   read_assertions, keep_assertions.").

:- doc(bug, "Better documentation of exceptions.").

:- doc(bug, "LPdoc should set write_strings to on in its top level?").

:- doc(bug, "When including code LPdoc does not break lines. Perhaps
   use the CiaoPP output command code for breaking lines? Add an
   option to include source literally (using line numbers)?").

:- doc(bug, "We should complain if option does not exist, e.g., 'lpdoc
   -t html --doc_mainopts=test code.pl' --should be tests").

:- doc(bug, "Assertions should describe which database predicates are read
   and written by a given predicate.").

:- doc(bug, "Add links from types/props to their definition in all
   formats (info, pdf, etc.).  This would be a mess in info, but in
   info it is not necessary: you can go with C-c tab or search... ").

:- doc(bug, "Local options in file -- something like :-
   doc(options,...).").
:- doc(bug, "List of local opts: :- doc(localopts,[no_changelog]).").

:- doc(bug, "Add a way to disable usage section?").

:- doc(bug, "Document implementation defined?").
:- doc(bug, "How about using :- doc(+/2,""), where + is an
   operator (?) ").

:- doc(bug, "optimize assertion reading (in assrt_lib) of frequently
   used modules (engine/libraries) -- evaluate if there is a
   bottleneck here").

:- doc(bug, "In usage text, hide (optionally, perhaps per package or
   module) the modules that are implicitly imported by some package. E.g.,

   :- use_module(library(iso_misc)).
 
   (imported by default) or:

   :- use_module(library(dcg/dcg_tr)).

   imported in DCG.
").

:- doc(bug, "generalize @@iso command (for other labels other than ISO)").

:- doc(subsection, "_Known Bugs").

:- doc(bug, "Make sure that richer paths are valid in @@image
   command").

:- doc(subsection, "_Older or Unclassified Bugs (need review)").

:- doc(bug, "single-sided versus double-sided").

:- doc(bug, "Document classes: see mess from Angel").

:- doc(bug, "lpdoc should sign its manuals").

:- doc(bug, "Reexported global predicate + assertions: only the
   assertions are documented...").

:- doc(bug, "Find a way that one can specify that a given assertion
   should not appear in the documentation (nodoc/1 a global
   property?). Also, the other way around.").

:- doc(bug, "Apparently parts cannot be referenced").

% old bug? fixed?
:- doc(bug, "Make sure that comp properties (those after +) are
   correctly shown in documentation (those have an implicit
   argument)").

% old bug? fixed?
:- doc(bug, "Make that type checking do not complain about predefined
   type definitions (term, int, ...) in the engine (with a
   declaration?)").

:- doc(bug, "customization for pretty printing in lpdoc? (e.g., to
   define operators so that modes look nice) -- needed now?").

:- doc(bug, "do not capitalize index titles? (E.g., ""Library index"",
   etc.) is it possible?").

:- doc(bug, "bugs: uses without any field (with with modes) do not
   appear, e.g., in @lib{engine(atomic_basic)} or
   @lib{engine(io_basic)} do not appear (e.g., usage of
   @pred{nl/0}). (fixed?)").

:- doc(bug, "if an assertion is present for p, even if the predicate
   is reexported, it should be documented (no need for doinclude). See
   sockets.pl").

:- doc(bug, "if an imported type is redefined locally and then
   listed, all clauses appear").

:- doc(bug, "underscores in file names result in problems when
   including figures (a texinfo bug). Possible fix:
   @begin{verbatim}
   \newcommand@{\fichero@}[1]@{\catcode\`~=11%
        \catcode\`_=11%
        \emph@{#1@}@}
   @end{verbatim}
   ").

:- doc(bug, "putting props in a prop should give errors?").

:- doc(bug, "Is this a bug or a wrong assertion (system.pl)? (old problem, fixed?)

   :- pred umask(OldMask, NewMask)
    : (var(OldMask), var(NewMask), OldMask == NewMask)
       $=>$ (int(OldMask), int(NewMask))
    # ""Gets the process file creation mask without changing it."".

   @{WARNING (autodoc): unknown property int(OldMask) in assertion for 
   umask(OldMask,NewMask)@} 

   It does not work either with @tt{int * int}.

   ").

:- doc(bug, "Check that @@pred etc. state arity!").

:- doc(bug, "Warning: '@@verbatim' is deprecated, use '@@pre' instead.
   In the new latex it is 'alltt'.").

:- doc(bug, "if an imported predicate is redefined, the local
   version should always be the one documented!!!!").

:- doc(bug, "ops and decls from assertions should not be documented").

:- doc(bug, "we need macros").

:- doc(bug, "(using conditional compilation?) Conditional inclusion,
   in order to make several types of manuals from a single file, e.g.,
   :- doc(doinclude(refmanual),p/3) and 'refmanual' is an option
   passed to lpdoc (e.g., from a @lib{doccfg} file).").

:- doc(bug, "Should support texinfo @@dircategory and the
   install-info method.").

:- doc(bug, "local properties (not exported) used in a predicate
   which is exported: documented correctly, but an error message is
   issued. CHECK!").

:- doc(bug, "Documentation for main file should produce *global*
   changelog.").

:- doc(bug, "Arithmetic vs. term typing (but only if -nomodes)").

:- doc(bug, "The '@@@{' and '@@@}' characters must be eliminated from
   the files generated by bibtex. Also check out what is best:
   '@@dotless@{i@}' or '@@dotless i'.").

%%% 1. Relatively easy and nice (i.e., good for having a good time):

:- doc(bug, "when including support.pl in bibutils doc,
   line_count/2 fails instead of aborting... CHECK").

:- doc(bug, "Add commands to change chapter number?").

:- doc(bug, "'.' still appears sometimes as first character of a
   line in man format: problematic!").

:- doc(bug, "Predicate whose name is composed by symbols (e.g.,
   (=:=)/2), should appear in the index as '=:= /2' (name separted
   from '/'). If not, it is parsed in a different way in Prolog (that
   is how appears in SICStus).").

:- doc(bug, "Check out haskell_doc.el").

%%% 2. More complicated (i.e., real work):

:- doc(bug, "Almost all error messages should give line numbers...").

:- doc(bug, "Add 'INCLUDES' to settings: creates dependencies from
   included files. But complex: has to be done for each
   component... => lpdoc generates a file listing 
   the includes!...").

:- doc(bug, "Module usages should say: 'assertions/assrt_lib', but this 
   is too hard to do until we get rid of the Makefile.").

:- doc(bug, "Include a directory 'ciaolib', in which, every now and
   then (on demand?, when compiling?, when installing?) the ciao
   libraries used by lpdoc are copied (this makes it
   standalone). This can now be done quite well with the new
   distribution method. Also, do autoload depending on format?").

:- doc(bug, "Should have @@includedoc@{predname/arity@} command,
   which includes inline the documentation of a predicate. Also, a
   command to prevent the automatic generation of the standard
   sections with exported predicates, etc., so that it can all be done
   by hand.").

:- doc(bug, "Disjunctions in properties not supported yet.").

%%% 3. Not really easy to fix (e.g., it is a bug in another tool):

:- doc(bug, "in basic_props, properties appear twice -- why?
   Because it includes itself!!! Discuss with Daniel...").

:- doc(bug, "Resulting info files (on-line versions) are still not
   very good regarding references (but not so easy to fix, because of
   limitations of info).").

:- doc(bug, "@@includedef should do a real verbatim... (pity that
   texinfo is so weird with this...").

:- doc(bug, "Idea: for each <module>.pl, produce a <module>_help.pl
   which extends a multifile predicate help/2 which defined help text
   for each predicate and module. <module>_help.pl would be loaded in
   the top level, but not in the executables. BUT This is covered
   however nicely now by word-help, and would slow down loading in the
   top level.").

