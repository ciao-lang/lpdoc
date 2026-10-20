:- module(docmaker, [], [assertions, regtypes, dcg, basicmodes, fsyntax]).

:- doc(title, "Driver for documentation generation").
:- doc(author, "Manuel Hermenegildo").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module implements the main driver for
   documentation generation.").

:- use_module(library(format)).
:- use_module(library(aggregates)).
:- use_module(library(compiler), [use_module/1]).

%% Ciao packages and libraries
:- use_module(library(lists), [member/2, list_concat/2, append/3]).
:- use_module(library(stream_utils)).
:- use_module(engine(io_basic), [nl/1]).
:- use_module(library(pathnames), [path_concat/3, path_dirname/2, path_splitext/3]).

%% LPdoc libraries
:- use_module(lpdoc(autodoc)).
:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_images), [clean_image_cache/0]).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_texinfo), [infodir_base/2]).
:- use_module(lpdoc(autodoc_messages)).
:- use_module(lpdoc(autodoc_timing), [timed/3, clean_timing/0, report_timing/0]).

% Holder for doc_module
:- use_module(lpdoc(docmod_holder)).

:- use_package(fsmemo). % (for 'fsmemo.*') 

% ===========================================================================
:- doc(section, "Commands on Documentation").

:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(system), [working_directory/2, cd/1, file_exists/1]).
:- use_module(library(system_extra), [del_file_nofail/1]).

% TODO: document Opts better, change format (e.g., N(V) instead of get_value(N,V))
:- export(doc_cmd/3).
:- pred doc_cmd(InFile, Opts, Cmd) # "Treat according to @var{Cmd}
   @var{InFile} (which can be a @lib{doccfg}-file or standalone file).
   @var{Opts} is the list of options (see @pred{autodoc_option/1}).
   An exception (e.g., for an input file that does not exist, or from
   a bug in LPdoc) is reported as an error, which ends the command.".

doc_cmd(InFile0, Opts, Cmd) :-
    catch(doc_cmd_0(InFile0, Opts, Cmd), E, report_exception(E)).

% (strings in E are printed as text, see autodoc_messages)
report_exception(autodoc_error(Format, Args)) :- !,
    autodoc_message(error, Format, Args).
report_exception(E) :-
    autodoc_message(error, "LPdoc internal error (please report it): ~w", [E]).

doc_cmd_0(InFile0, Opts, Cmd) :-
    % Prepare settings
    doc_input(InFile0, InFile, InKind),
    load_settings(InFile, InKind, Opts),
    % Call
    working_directory(WD, WD),
    once_port_reify(doc_cmd_(InFile, Cmd), Port),
    cd(WD), % move to original directory
    % Cleanup
    clean_docstr,
    clean_tmp_db,
    clean_autodoc_settings,
    port_call(Port).

doc_cmd_(InFile, Cmd) :-
    output_dir(InFile, OutputDir),
    cd(OutputDir),
    verify_settings,
    clean_tmp_db,
    load_vpaths(InFile),
    parse_structure,
    doc_cmd__(Cmd).

:- use_module(engine(internals), [opt_suff/1]).

doc_input(InFile0, InFile, InKind) :-
    %fixed_absolute_file_name(InFile0, '.', InFile1),
    opt_suff(Opt),
    absolute_file_name(InFile0, Opt, '.pl', '.', InFile, _, _),
    ( 
      %find_pl(InFile1, InFile),
      peek_doccfg(InFile) -> % Input is a doccfg file
        InKind = doccfg
    ; file_exists(InFile) -> % Input is a standalone
       % InFile = InFile1,
        InKind = standalone
    ; throw(autodoc_error("Input file not found: ~w", [InFile0]))
    ).

output_dir(InFile, Dir) :-
    ( setting_value(output_dir, Dir0) ->
        Dir = Dir0
    ; Dir = ~path_dirname(InFile)
    ).

% `Path` is the first file that exists from `Path0` or `Path0` plus `.pl` extension

%% find_pl(Path0, Path) :-
%%     ( file_exists(Path0) -> Path = Path0
%%     ; atom_concat(Path0, '.pl', Path1),
%%       file_exists(Path1),
%%       Path = Path1
%%     ).

doc_cmd__(gen(Format)) :- gen(Format).
doc_cmd__(view(Format)) :- view(Format).
doc_cmd__(clean(Mode)) :- clean(Mode).

% TODO: Is this complete?
clean_tmp_db :-
    clean_fs_db,
    clean_image_cache,
    docst_gdata_reset,
    reset_output_dir_db.

gen(Format) :-
    load_doc_modules,
    clean_timing,
    % report_cmd('Starting', Format),
    ( Format=nil ->
        autodoc_check_doc
    ; invalidate_on_opts_change(Format),
      gen_actions(Format, Actions),
      fsmemo_call(Actions)
    ),
    report_timing.
    % report_cmd('Finished', Format).

% (disabled, too verbose)
% report_cmd(BegEnd, Ext) :-
%       file_format_name(Ext, FormatName),
%       !,
%       autodoc_message(progress, "~w manual generation in ~w (~w) format",
%           [BegEnd, Ext, FormatName]).
% report_cmd(BegEnd, Base) :-
%       autodoc_message(progress, "~w processing of '~w'", [BegEnd, Base]).

% Load doc_module (for extensions)
% TODO: unload is missing!
% TODO: make it local to each module or lpdoc file instead (allow packages in .lpdoc)
load_doc_modules :-
    ( % (failure-driven loop)
      setting_value(load_doc_module, Spec),
        docmod_holder:do_use_module(Spec),
        fail
    ; true
    ).

% Actions to generate documentation in some specific format
gen_actions(all, Actions) :- !,
    % All (operational) formats
    findall(Action,
            (setting_value(docformat, Format), % (nondet)
             supported_file_format_check(Format), % TODO: use check/1
             action_for_format(Format, Action),
             action_is_operational(Action)),
            Actions).
gen_actions(Format, Actions) :-
    supported_file_format(Format),
    !,
    action_for_format(Format, Action),
    ( action_is_operational(Action) ->
        Actions = [Action]
    ; autodoc_message(error, "Output format '~w' is not operational, please check external dependencies",[Format]),
      Actions = [] % TODO: propagate error?
    ).
gen_actions(Format, _Actions) :-
    autodoc_message(error, "Output format '~w' is not supported.",[Format]). % TODO: propagate error?

% Action that generate one file format (not necessarily requested in the doccfg file)
action_for_format(Format, Action) :-
    parent_format(Format,ParentFormat),
    format_get_subtarget(ParentFormat, Backend, Subtarget),
    ( Subtarget = fr -> Action = autodoc_finish(Backend)
    ; Subtarget = fr_alt(Alt) -> Action = autodoc_gen_alternative(Backend,Alt)
    ; Subtarget = cr -> get_mainmod_spec(Spec), Action = translate_doctree(Backend,Spec)
    ; throw(unknown_subtarget(Subtarget))
    ).

action_is_operational(Action) :-
    ( Action = autodoc_finish(Backend) -> Alt = ''
    ; Action = autodoc_gen_alternative(Backend, Alt) -> true
    ),
    !,
    autodoc_is_operational(Backend, Alt).
action_is_operational(_).


:- pred supported_file_format_check(F) # "Checks if @var{F} is a supported LPdoc target doc format.".
supported_file_format_check(F) :-
    supported_file_format(F),
    !.
supported_file_format_check(F) :-
    autodoc_message(error, "Output format '~w' is not supported.",[F]),
    fail.
    

% ===========================================================================
:- doc(section, "_Documentation Checking").
% (special case for the 'nil' backend, which produces no output)

autodoc_check_doc :-
    get_mainmod_spec(Spec),
    gen_doctree(nil, Spec).

% ===========================================================================
:- doc(section, "Documentation Generation").

:- use_module(library(pathnames), [path_basename/2]).

% Schematically, there are the rules that define how documentation is
% generated for a specific backend. Let A be a file, Main the mainmod,
% and Ci the components:
%
%   1) dr(A) <- source(A) + <DOCCFG>
%   2) gr(Main) <- [dr(Main), dr(C1),...,dr(Cn)]
%   3) cr(A) <- [gr(Main),dr(A)]
%   4) fr(Main) <- [cr(Main),cr(C1),...,cr(Cn)]
%

:- doc(bug, "Dependency to the DOCCFG file could be refined to its
   contents rather than its date.").

% ---------------------------------------------------------------------------
% 1) Doctree and references from each source

% TODO: Needed because the predicates are called as higher-order calls.
% TODO: check that ground is correct in all cases!
:- entry 'fsmemo.key'(Action, _) : ground(Action).
:- entry 'fsmemo.deps'(Action, _) : ground(Action).
:- entry 'fsmemo.run'(Action) : ground(Action).
:- entry 'fsmemo.stamp'(Action, _) : ground(Action).
:- entry 'fsmemo.reuse'(Action) : ground(Action).
:- entry 'fsmemo.extra_targets'(Action, _) : ground(Action).

% The fsmemo hooks are multifile, and each of their clauses is for a
% single action, the functor of its first argument: this keeps them
% indexed, and leaves the other actions to other fsmemo clients. So
% every action below has its own clause for each hook, which calls the
% definitions that follow.

% Where fsmemo records that a task ran and produced the same contents
% as the ones its target already had. Normally that file would go
% beside the target, but some targets are files we publish (e.g., the
% .texi of a manual sits in the manual's own directory, and the
% .htmlmeta inside the directory that gets installed), so the stamps
% would litter those and survive cleaning, which only knows the
% extensions it generates. Thus, they belong instead with the rest of
% the build state, in the cache directory.
action_stamp(Action, Stamp) :-
    action_cache_file(Action, '.fsmemo-run', Stamp).

% The errors, warnings, and notes that a task reports are kept in the
% cache, so that they can be reported again even if a result is reused
% instead of recomputed (which otherwise would be silent). The file
% exists only if the last run reported something.
:- meta_predicate msglogged_action(?, goal).
msglogged_action(Action, Goal) :-
    action_cache_file(Action, '.msgs', File),
    del_file_nofail(File),
    begin_message_log,
    once_port_reify(Goal, Port),
    end_message_log(Msgs),
    ( Msgs = [] -> true
    ; save_messages(File, Msgs)
    ),
    port_call(Port).

msglogged_reuse(Action, Text, Args) :-
    ( \+ setting_value(pending_messages, no),
      action_cache_file(Action, '.msgs', File),
      file_exists(File) ->
        restore_messages(File, Msgs),
        report_messages(Msgs, Text, Args)
    ; true
    ).

% Every task carries its backend as first argument, which is what says
% which cache directory to use; the target's name, extension included,
% distinguishes the tasks within one. The name is absolute: a task may
% leave the working directory changed (e.g., when a source cannot be
% read).
action_cache_file(Action, Ext, File) :-
    arg(1, Action, Backend),
    'fsmemo.key'(Action, Target),
    get_cache_dir(Backend, Dir),
    path_basename(Target, Base),
    atom_concat(Base, Ext, Name),
    working_directory(WD, WD),
    path_concat(Dir, Name, File0),
    path_concat(WD, File0, File).

'fsmemo.key'(gen_doctree(Backend,Spec), Target) :- !,
    path_basename(Spec,Name),
    absfile_for_subtarget(Name, Backend, dr, Target).
'fsmemo.deps'(gen_doctree(Backend, Spec),Deps) :- !,
    query_source(Spec, AbsFile),
    path_basename(Spec, Name),
    add_settings_dep(AbsFile, Deps0),
    source_deps(Backend, Name, SrcDeps),
    append(SrcDeps, Deps0, Deps).
'fsmemo.run'(A) :- A = gen_doctree(Backend, Spec), !,
    % autodoc_message(simple, "Generating doctree for ~w",[Spec]),
    msglogged_action(A, timed(doctree, Spec, gen_doctree(Backend, Spec))).
'fsmemo.reuse'(A) :- A = gen_doctree(Backend, Spec), !,
    msglogged_reuse(A, "Reusing ~w documentation for ~w", [Backend, Spec]).
'fsmemo.stamp'(A, Stamp) :- A = gen_doctree(_, _), !,
    action_stamp(A, Stamp).

gen_doctree(Backend, FileBase) :-
    query_source(FileBase, FileAbs), % TODO: only for FileExt; simplify?
    path_splitext(FileAbs, _, FileExt),
    ( Backend = nil -> true
    ; ensure_cache_dir(Backend)
    ),
    path_basename(FileBase, Name),
    get_autodoc_opts(Backend, Name, Opts),
    clean_included_files,
    autodoc_gen_doctree(Backend, FileBase, FileExt, Opts, Name),
    ( Backend = nil -> true
    ; path_splitext(FileAbs, SrcBase, _),
      save_source_deps(Backend, Name, SrcBase)
    ).

% query_source(+Spec, -Path)
% If the doc_structure names the source with its extension, make sure
% that is the file to document. Otherwise find_doc_source/2 tries the
% extensions in turn, which picks foo.pl over a foo.md sitting beside
% it.
query_source(Spec, Path) :-
    docstr_srcext(Spec, Ext),
    atom_concat(Spec, Ext, Path0),
    file_exists(Path0),
    !,
    Path = Path0.
query_source(Spec, Path) :-
    find_doc_source(Spec, Path0),
    !,
    Path = Path0.
query_source(Spec, _) :-
    throw(autodoc_error("Source file not found: ~w", [Spec])).

add_settings_dep(SpecF) := ['SOURCE'(SpecF)|Fs] :-
    ( settings_file(F) ->
        Fs = ['SOURCE'(F)]
    ; Fs = []
    ).

% ---------------------------------------------------------------------------
% Keeping dependencies on included files (:- include, @include, ...)
%
% The set of included files is only known once the source has been
% read, which is too late to be asking for it while the dependencies
% are being computed. To solve this the list is written down as the
% doctree is generated and read back on the next run.  There is
% nothing to be read until a file has been built once, which costs
% nothing, since it has to be built anyway.
%
% Besides the files read as code, the list has those that are included
% in text (@include, @includecode, @includeverbatim). For a document
% that is not code, such as a .md file, these are the only cases,

save_source_deps(Backend, Name, SrcBase) :-
    ( read_source_files(SrcBase, Own, Used0), Own = [_|_] ->
        % Of the modules this one uses, only those the document is
        % actually made of: a manual that documents the libraries has
        % them in its filepath and so follows them, and a manual about
        % something else does not. Otherwise, all file of the
        % libraried would be included here, and changes under the Ciao
        % tree would force rebuilding of every document. This is all
        % controlled by docpath.
        include_under_docpath(Used0, Used),
        append(Own, Used, Read)
    ; Read = [] % (not read as code: what was read is some other module)
    ),
    included_files(Included),
    append(Read, Included, Files),
    absfile_for_subtarget(Name, Backend, sd, File),
    format_to_string("~q.~n", [Files], Text),
    string_to_file(Text, File).

include_under_docpath([], []).
include_under_docpath([F|Fs], Ds) :-
    ( under_docpath(F) -> Ds = [F|Ds0] ; Ds = Ds0 ),
    include_under_docpath(Fs, Ds0).

source_deps(Backend, Name, Deps) :-
    ( absfile_for_subtarget(Name, Backend, sd, File),
      file_exists(File),
      read_first_term(File, Files),
      nonvar(Files), Files = [_|_] -> % read_first_term/2 leaves it
                                      % unbound when it cannot read one
        source_deps_(Files, Deps)
    ; Deps = []
    ).

% A file recorded earlier may since have been removed; naming it as a
% dependency then would abort the build, so it is left out and whatever
% still refers to it will say so.
source_deps_([], []).
source_deps_([F|Fs], Ds) :-
    ( file_exists(F) -> Ds = ['SOURCE'(F)|Ds0] ; Ds = Ds0 ),
    source_deps_(Fs, Ds0).

% ---------------------------------------------------------------------------
% Keeping a dependency on the options a file is built with
%
% The options are not in any file that fsmemo could watch: they come
% from the doccfg, from the command line, and from whether the file is
% the main one or a component. So they are written to a file that is
% named as a dependency, rewritten only when they really differ:
% rewriting it on every run would give it the same date as the targets,
% and 'newer' would then either always or never hold.
%
% It has to be a dependency of the translation as well as of the
% doctree: several options (e.g., no_pauses) are read by the back-end
% when translating and leave the doctree unchanged, so a dependency on
% the doctree alone would not detect a change.

invalidate_on_opts_change(all) :- !, % (each of the formats, see gen_actions/2)
    ( setting_value(docformat, Format),
      supported_file_format_check(Format),
      invalidate_on_opts_change(Format),
      fail
    ; true
    ).
invalidate_on_opts_change(Format) :-
    ( parent_format(Format, ParentFormat),
      format_get_subtarget(ParentFormat, Backend, _Subtarget),
      \+ Backend = nil ->
        ensure_cache_dir(Backend),
        get_mainmod_spec(MainSpec),
        all_component_specs(CompSpecs),
        invalidate_on_opts_change_([MainSpec|CompSpecs], Backend)
    ; true
    ).

invalidate_on_opts_change_([], _Backend).
invalidate_on_opts_change_([Spec|Specs], Backend) :-
    path_basename(Spec, Name),
    absfile_for_subtarget(Name, Backend, op, File),
    get_autodoc_opts(Backend, Name, Opts),
    % The source is recorded beside the options, because just the name is not enough to 
    % determine the source file: if, e.g,, foo.pl and foo.md are side by side, asking
    % for one after the other must reuse what was built for the
    % other (see query_source/2).
    % A source that cannot be found is left to the normal path to
    % report: this pass only decides what to throw away, and should
    % not be the one warning about a missing file.
    ( catch(query_source(Spec, Src0), _, fail) -> Src = Src0
    ; Src = unknown
    ),
    cached_results_version(V),
    format_to_string("~q.~n~q.~n~q.~n", [Opts, Src, results_version(V)], Text),
    ( file_exists(File),
      file_to_string(File, Text0),
      Text0 == Text ->
        true % same options as last time: nothing to do
    ; drop_cached_results(Name, Backend),
      string_to_file(Text, File)
    ),
    invalidate_on_opts_change_(Specs, Backend).

% Recorded with the options, so that changing it throws away the
% results cached by an lpdoc that kept different things with them.
% 2: the files that the text includes (@include, ...) are dependencies.
% 3: the heads of the definitions, and whether they are reexported, are in
%    the references (for index.json).
cached_results_version(3).

% What was computed for this file under the previous options.
drop_cached_results(Name, Backend) :-
    drop_subtarget(Name, Backend, dr),
    drop_subtarget(Name, Backend, cr),
    drop_subtarget(Name, Backend, rr).

drop_subtarget(Name, Backend, Subtarget) :-
    ( absfile_for_subtarget(Name, Backend, Subtarget, File),
      file_exists(File) ->
        del_file_nofail(File)
    ; true
    ).

% ---------------------------------------------------------------------------
% 2) Globally resolved references

'fsmemo.key'(compute_grefs(Backend), Target) :- !,
    get_mainmod(Mod),
    absfile_for_subtarget(Mod, Backend, gr, Target).
'fsmemo.deps'(compute_grefs(Backend),Deps) :- !,
    get_mainmod_spec(Spec),
    components_target(Backend,dr,FdrComps),
    Deps = [gen_doctree(Backend,Spec)|FdrComps].
'fsmemo.run'(A) :- A = compute_grefs(Backend), !,
    msglogged_action(A,
        ( autodoc_message(verbose, "Computing globally resolved references"),
          timed(grefs, Backend, compute_grefs(Backend)) )).
'fsmemo.reuse'(A) :- A = compute_grefs(_), !,
    msglogged_reuse(A, "Reusing globally resolved references", []).
'fsmemo.stamp'(A, Stamp) :- A = compute_grefs(_), !,
    action_stamp(A, Stamp).

compute_grefs(Backend) :-
    Mod = ~get_mainmod,
    get_autodoc_opts(Backend, Mod, Opts),
%       display(user_error, computing_grefs(Backend, Mod)), nl(user_error),
    autodoc_compute_grefs(Backend, Mod, Opts).

% ---------------------------------------------------------------------------
% 3) Backend-specific temporary result

'fsmemo.key'(translate_doctree(Backend,Spec), Target) :- !,
    path_basename(Spec,Name),
    absfile_for_subtarget(Name, Backend, cr, Target).
'fsmemo.deps'(translate_doctree(Backend,Spec),Deps) :- !,
    Deps = [gen_doctree(Backend,Spec),compute_grefs(Backend),
            compute_refs_digest(Backend)].
'fsmemo.run'(A) :- A = translate_doctree(Backend, Spec), !,
    % autodoc_message(simple, "Translating doctree for ~w",[Spec]),
    msglogged_action(A, timed(translate, Spec, translate_doctree(Backend,Spec))).
'fsmemo.reuse'(A) :- A = translate_doctree(Backend, Spec), !,
    path_basename(Spec, Name),
    msglogged_reuse(A, "Reusing ~w backend output for ~w", [Backend, Name]).
'fsmemo.stamp'(A, Stamp) :- A = translate_doctree(_, _), !,
    action_stamp(A, Stamp).

translate_doctree(Backend, FileBase) :-
    path_basename(FileBase, Base),
%       display(user_error, translating_doctree(Backend, Base)), nl(user_error),
    get_autodoc_opts(Backend, Base, Opts),
    ensure_output_dir_prepared(Backend, Opts),
    clean_written_subfiles,
    autodoc_translate_doctree(Backend, Opts, Base),
    save_subfile_targets(Backend, Base).

% A translation also writes the sections that go to a file of their
% own, and those files are part of its result: they have to be
% compared as well for changes. Their names are known only once
% written, so they are recorded and read back in the next run,
% similarly to the source dependencies.

'fsmemo.extra_targets'(translate_doctree(Backend,Spec), Files) :- !,
    path_basename(Spec, Name),
    absfile_for_subtarget(Name, Backend, sf, File),
    ( file_exists(File),
      read_first_term(File, Files0),
      nonvar(Files0), Files0 = [_|_] -> % (see source_deps/3)
        existing_files(Files0, Files)
    ; Files = []
    ).

save_subfile_targets(Backend, Name) :-
    findall(F, written_subfile(F), Files),
    absfile_for_subtarget(Name, Backend, sf, File),
    format_to_string("~q.~n", [Files], Text),
    string_to_file(Text, File).

% A file recorded earlier may not be written any more (e.g., a section
% was renamed); a missing file would make the whole result incomparable.
existing_files([], []).
existing_files([F|Fs], Gs) :-
    ( file_exists(F) -> Gs = [F|Gs0] ; Gs = Gs0 ),
    existing_files(Fs, Gs0).

% ---------------------------------------------------------------------------
% 3b) Witness of the references of all the files
%
% Translating a file uses the references (sections, labels, index
% entries) of *all* the files of the document, and not only its own:
% e.g., to compute its navigation links, or to resolve a reference to
% a section of another file. Those references are the .rr files
% written when the doctrees are generated.
%
% They are collected here into a single file so that they can be
% named as a dependency of every translation. Note that this file only
% changes when some reference changes, which is what keeps editing the
% text of a file from translating all the others again (while
% renaming a section, which does change the references, still does).

'fsmemo.key'(compute_refs_digest(Backend), Target) :- !,
    get_mainmod(Mod),
    absfile_for_subtarget(Mod, Backend, rd, Target).
'fsmemo.deps'(compute_refs_digest(Backend),Deps) :- !,
    get_mainmod_spec(Spec),
    components_target(Backend,dr,FdrComps),
    Deps = [gen_doctree(Backend,Spec)|FdrComps].
'fsmemo.run'(A) :- A = compute_refs_digest(Backend), !,
    msglogged_action(A,
        ( autodoc_message(verbose, "Collecting the references of all the files"),
          timed(refs_digest, Backend, compute_refs_digest(Backend)) )).
'fsmemo.reuse'(A) :- A = compute_refs_digest(_), !,
    msglogged_reuse(A, "Reusing the references of all the files", []).
'fsmemo.stamp'(A, Stamp) :- A = compute_refs_digest(_), !,
    action_stamp(A, Stamp).

compute_refs_digest(Backend) :-
    get_mainmod(Mod),
    absfile_for_subtarget(Mod, Backend, rd, Target),
    refs_files(Backend, Files),
    open(Target, write, OS),
    once_port_reify(write_refs_files(Files, OS), Port),
    close(OS),
    port_call(Port).

% The .rr files of the main file and of all the components
refs_files(Backend, Files) :-
    get_mainmod(Mod),
    ( backend_ignores_components(Backend) ->
        Names = [Mod]
    ; all_component_specs(Specs),
      comp_names(Specs, CompNames),
      Names = [Mod|CompNames]
    ),
    refs_files_(Names, Backend, Files).

comp_names([], []).
comp_names([Spec|Specs], [Name|Names]) :-
    path_basename(Spec, Name),
    comp_names(Specs, Names).

refs_files_([], _, []).
refs_files_([Name|Names], Backend, [File|Files]) :-
    absfile_for_subtarget(Name, Backend, rr, File),
    refs_files_(Names, Backend, Files).

write_refs_files([], _OS).
write_refs_files([File|Files], OS) :-
    % (a missing .rr is written as such, so that it is noticed if it appears)
    ( file_exists(File) -> file_to_string(File, Str) ; Str = "" ),
    write_string(OS, Str),
    nl(OS),
    write_refs_files(Files, OS).

% ---------------------------------------------------------------------------
% 4) Backend-specific final result

'fsmemo.key'(autodoc_finish(Backend), Target) :- !,
    get_mainmod(Mod),
    absfile_for_subtarget(Mod, Backend, fr, Target).
'fsmemo.deps'(autodoc_finish(Backend),Deps) :- !,
    get_mainmod_spec(Spec),
    components_target(Backend,cr,FcrComps),
    Deps = [translate_doctree(Backend,Spec)|FcrComps].
'fsmemo.run'(A) :- A = autodoc_finish(Backend), !,
    msglogged_action(A,
        ( autodoc_message(verbose, "Post-processing the document"),
          timed(finish, Backend, autodoc_finish(Backend)) )).
'fsmemo.reuse'(A) :- A = autodoc_finish(_), !,
    msglogged_reuse(A, "Reusing the post-processed document", []).
'fsmemo.stamp'(A, Stamp) :- A = autodoc_finish(_), !,
    action_stamp(A, Stamp).

% ---------------------------------------------------------------------------
% (extra) Alternative final results (e.g. PDF, PS, etc.)
% [Rules for generating DVI, PS, and PDF from texi]
'fsmemo.key'(autodoc_gen_alternative(Backend,Alt), Target) :- !,
    get_mainmod(Mod),
    absfile_for_subtarget(Mod, Backend, fr_alt(Alt), Target).
% Note: the alternative formats are produced by external tools (e.g.,
% tex, makeinfo) that read the final result *and* the files of all the
% components (the .texi file is little more than a list of @include's
% of them). They must be listed here: the final result alone does not
% change when the contents of a component do, so depending only on it
% would leave, e.g., a stale PDF.
'fsmemo.deps'(autodoc_gen_alternative(Backend,_Alt),Deps) :- !,
    get_mainmod_spec(Spec),
    components_target(Backend,cr,FcrComps),
    Deps = [autodoc_finish(Backend),translate_doctree(Backend,Spec)|FcrComps].
'fsmemo.run'(A) :- A = autodoc_gen_alternative(Backend, Alt), !,
    msglogged_action(A,
        ( autodoc_message(verbose, "Generating document in ~w format",[Alt]),
          timed(alt(Alt), Backend, autodoc_gen_alternative(Backend,Alt)) )).
'fsmemo.reuse'(A) :- A = autodoc_gen_alternative(_, Alt), !,
    msglogged_reuse(A, "Reusing document in ~w format", [Alt]).
'fsmemo.stamp'(A, Stamp) :- A = autodoc_gen_alternative(_, _), !,
    action_stamp(A, Stamp).

% ---------------------------------------------------------------------------

components_target(Backend, _Subtarget, []) :- backend_ignores_components(Backend), !.
components_target(Backend, Subtarget, CompTargets) :-
    CompTargets = ~targets(~all_component_specs, Backend, Subtarget).

targets([],           _, _) := [].
targets([FileBase|FileBases], Backend, Subtarget) := [X|Xs] :-
    ( Subtarget = dr -> X = gen_doctree(Backend,FileBase)
    ; Subtarget = cr -> X = translate_doctree(Backend,FileBase)
    ; fail
    ),
    Xs = ~targets(FileBases, Backend, Subtarget).

% ===========================================================================
:- doc(section, "_Visualization").

:- use_module(library(opendoc), [opendoc/1]).

view(Format) :-
    get_mainmod(Mod),
    format_get_file(Format, Mod, File),
    ( Format = html -> Target = ~atom_concat('file://', File) % TODO: use localhost and ciao-serve?
    ; Target = File
    ),
    opendoc(File).

% ===========================================================================
:- doc(section, "_Cleaning up").
% (after generating manuals)

clean(intermediate) :- clean_intermediate. % leaves targets and .texi
clean(docs_no_texi) :- clean_docs_no_texi. % leaves only .texi
clean(all_temporary) :- clean_all_temporary. % leaves only targets
clean(all) :- clean_all. % leaves nothing

% ===========================================================================

% Detect if file is a doccfg module based on the first term
% (see source_tree.pl)

:- use_module(engine(stream_basic)).
:- use_module(library(read), [read/2]).

peek_doccfg(FileName) :-
    % TODO: safety check (read/2 runs out of memory on wrong files)
    atom_concat(_, '.pl', FileName),
    %
    read_first_term(FileName, Term),
    ( var(Term) -> fail
    ; Term = (:- module(_, _, Ps)),
      member(doccfg, Ps) ->
        true
    ; Term = (:- doccfg(_)) -> % TODO: arity 0 or 1?
        true
    ; fail
    ).

% Read the first term (leave unbound on failure or exception)
read_first_term(File, Term) :-
    catch(open(File, read, Stream), _, fail), % (it may be a broken symlink)
    ( catch(read(Stream, Term), _, true) ->
        true
    ; true
    ),
    close(Stream).
