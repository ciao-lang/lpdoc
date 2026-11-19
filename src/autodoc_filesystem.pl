:- module(autodoc_filesystem, [], [dcg, assertions, regtypes, basicmodes, fsyntax, hiord, datafacts]).

:- doc(title, "Filesystem abstraction").

:- doc(author, "Jose F. Morales").

:- doc(module, "This module provides definitions to assign unique
   file-system paths and names for each of the intermediate and final
   results of documentation generation.").

:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_structure)).
:- use_module(lpdoc(autodoc_state), [backend_id/1]).

:- use_module(library(aggregates)).
:- use_module(library(pathnames),
    [path_split/3, path_concat/3, path_get_relative/3,
     path_is_absolute/1]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2]).

%% ---------------------------------------------------------------------------

% TODO: Should really use sourcename, but not really supported until we eliminate 
%       the makefile completely. (Check again this to-do -- JFMC)

:- export(filename/1).
:- regtype filename(X) # "@var{X} is the name of a file.".

filename(X) :- atm(X).

% TODO: Check again; we sometimes use filename_noext as module names
:- export(filename_noext/1).
:- regtype filename_noext(X) # "@var{X} is the base name of a file (without extension).".

filename_noext(X) :- atm(X).

% ---------------------------------------------------------------------------

% Search path for files
:- data vpath/1.

:- export(cleanup_vpath/0).
cleanup_vpath :-
    retractall_fact(vpath(_)),
    cleanup_docpath.

:- export(add_vpath/1).
add_vpath(Path) :-
    ( current_fact(vpath(Path)) ->
        true
    ; assertz_fact(vpath(Path))
    ).

% The directories the document is made of: where it lives and the
% filepath of its doccfg. This is narrower than vpath/1, which also
% holds every file_search_path alias so that library modules can be
% found.
:- data docpath/1.

cleanup_docpath :- retractall_fact(docpath(_)).

:- export(add_docpath/1).
add_docpath(Path) :-
    ( current_fact(docpath(Path)) -> true
    ; assertz_fact(docpath(Path))
    ).

:- export(under_docpath/1).
:- pred under_docpath(File) # "@var{File} is inside one of the
   directories the document is made of (see @pred{docpath/1}). This is
   what tells a module belonging to the document from one it merely
   uses. The idea is, e.g., that a manual that documents the libraries
   has them in its @tt{filepath}, and a manual about something else
   does not.".

under_docpath(File) :-
    docpath(Path),
    path_get_relative(Path, File, _),
    !.

:- export(vpath_indir/1).
% InDir is the first path in vpath (see load_vpaths/1)
vpath_indir(Path) :- vpath(Path0), !, Path=Path0.

:- export(find_file/2).
% Find file in any of vpath/1
% (Fail if not found)
find_file(File, PathFile) :-
    find_file(File, noext, PathFile).

noext('').

:- export(find_file/3).
:- meta_predicate find_file(?, pred(1), ?).
% find_file(File, ExtP, PathFile): find File (with optional extension
%   ExtP/1) in any of vpath/1. For each vpath/1, all extensions are
%   tried first.
% (Fail if not found)
find_file(File, ExtP, PathFile) :-
    ( path_is_absolute(File) -> PathFile0 = File
    ; vpath(Path), % (nondet)
      path_concat(Path, File, PathFile0)
    ),
    ExtP(Ext), % (nondet)
    PathFile1 = ~atom_concat(PathFile0, Ext),
    file_exists(PathFile1),
    !,
    PathFile = PathFile1.

:- export(find_doc_source/2).
% Find the first source that exists (see srcext/1). See @pred{find_file/2}
find_doc_source(Name, Path) :-
    find_file(Name, srcext, Path).

% TODO: I am not sure if here is the place to define this.
:- export(srcext/1).
srcext := '.pl' | '.lpdoc' | '.md'.

% ---------------------------------------------------------------------------

:- export(subtarget/1).
:- regtype subtarget/1 # "The kind of intermediate/final results for a
   single documentation processing unit (module).".

subtarget(fr). % final result
subtarget(fr_alt(_Alt)). % alternative format for the final results (e.g. PDF, PS, infoindex)
subtarget(cr). % intermediate results in the specified format
subtarget(dr). % doctree representation (almost format agnostic)
subtarget(rr). % local references (joint later as global refs)
subtarget(gr). % globally resolved references (including biblio)
subtarget(rd). % witness of the references of all the files (see docmaker)
subtarget(op). % the options a file was built with (see docmaker)
subtarget(sd). % the source files a file was built from (see docmaker)
subtarget(sf). % the files a translation wrote (see docmaker)

% Use the output name for this subtarget?
% TODO: Base on some backend option?
subtarget_uses_output_name(fr, _) :- !.
subtarget_uses_output_name(fr_alt(_Alt), _) :- !.
subtarget_uses_output_name(cr, man) :- !.

% Subtargets that are placed in the output dir (and not in the cache dir)
subtarget_is_final(cr, html) :- !.
subtarget_is_final(cr, man) :- !.
subtarget_is_final(fr_alt(Alt), html) :- !, \+ Alt = 'htmlmeta'.
subtarget_is_final(fr_alt(_Alt), _) :- !.
subtarget_is_final(fr, _) :- !.

% Aux placed in the output dir (and not in the cache dir)
aux_is_final(html) :- !.

:- pred target_ext/3 : atm * subtarget * term
=> atm * subtarget * atm
   # "File extension for a format and subtarget.".
% TODO: put everything in a temporary directory so that suffixes can be mixed?

target_ext(Backend, Subtarget, Ext) :-
    ( Subtarget = fr -> % final result
        backend_final_ext(Backend, Ext)
    ; Subtarget = fr_alt(Alt) ->
        alt_ext(Alt, Ext)
    ; Subtarget = cr -> % intermediate
        backend_comp_ext(Backend, Ext)
    ; Subtarget = dr -> % doctree
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_dr', Ext)
    ; Subtarget = rr -> % local references
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_rr', Ext)
    ; Subtarget = rd -> % witness of all the local references
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_rd', Ext)
    ; Subtarget = gr -> % global references
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_gr', Ext)
    ; Subtarget = op -> % the options the file was built with
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_op', Ext)
    ; Subtarget = sd -> % the source files the file was built from
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_sd', Ext)
    ; Subtarget = sf -> % the files the translation wrote
        backend_comp_ext(Backend, Ext0),
        atom_concat(Ext0, '_sf', Ext)
    ; fail
    ).

% (extension of component output)
backend_comp_ext(texinfo,'.texic').
backend_comp_ext(html,'.html').
backend_comp_ext(man,'.manl').

% (extension of main output)
backend_final_ext(texinfo, '.texi').
backend_final_ext(html, '.htmlmeta').
%backend_final_ext(man, '.manmeta').

alt_ext(dvi, '.dvi').
alt_ext(ps, '.ps').
alt_ext(pdf, '.pdf').
alt_ext(info, '.info').
alt_ext(infoindex, '.infoindex').
alt_ext(ascii, '.ascii').

% ---------------------------------------------------------------------------

% TODO: For information purposes, also for cleaning. This could be defined
%   in the backends.
:- export(file_format_name/2).
file_format_name(dvi,   'TeX device-indep').
file_format_name(ps,    'postscript').
file_format_name(pdf,   'Adobe PDF (acrobat)').
file_format_name(texi,  'GNU texinfo source').
%file_format_name('HLP', 'Windows help').
file_format_name(txt,   'plain text'). % TODO: used?
file_format_name(ascii, 'ASCII plain text').
file_format_name(html,  'HTML hypertext').
file_format_name(htmlmeta,  'HTML hypertext (metafile)').
file_format_name(info,  'GNU info hypertext').
file_format_name(infoindex, 'GNU info hypertext (directory)').
file_format_name(manl,  'Unix man').

:- export(supported_file_format/1).
:- regtype supported_file_format(F) # "@var{F} is a supported LPdoc target doc format.".
supported_file_format(texi).
supported_file_format(dvi).
supported_file_format(ps).
supported_file_format(pdf).
supported_file_format(info).
supported_file_format(infoindex).
supported_file_format(ascii).
supported_file_format(manl).
supported_file_format(html).
supported_file_format(htmlmeta).

% TODO: Store in the backends?
:- export(format_get_subtarget/3).
:- pred format_get_subtarget(Format, Backend, Subtarget) :: atm * backend_id * atm #
   "@var{Backend} and @var{Subtarget} are the backend and subtarget that generates files with format @var{Format}".
format_get_subtarget(texi, texinfo, fr).
format_get_subtarget(dvi, texinfo, fr_alt(dvi)).
format_get_subtarget(ps, texinfo, fr_alt(ps)).
format_get_subtarget(pdf, texinfo, fr_alt(pdf)).
format_get_subtarget(info, texinfo, fr_alt(info)).
format_get_subtarget(infoindex, texinfo, fr_alt(infoindex)).
format_get_subtarget(ascii, texinfo, fr_alt(ascii)).
format_get_subtarget(manl, man, cr).
format_get_subtarget(html, html, cr).
format_get_subtarget(htmlmeta, html, fr).

:- export(format_get_file/3).
:- pred format_get_file(Format, Mod, File) :: atm * atm * atm #
   "@var{File} is the principal file for @var{Mod} in format @var{Format}".
format_get_file(Format, Mod, File) :-
    format_get_subtarget(Format, Backend, Subtarget),
    absfile_for_subtarget(Mod, Backend, Subtarget, File).

% ---------------------------------------------------------------------------
% The files that a translation writes besides its target, i.e., the
% sections that go to a file of their own (see write_as_subfile/4 in
% autodoc_doctree). Their names are known only as they are written, so
% they are noted here for docmaker to record.

:- export(written_subfile/1).
:- data written_subfile/1.

:- export(note_written_subfile/1).
note_written_subfile(File) :- assertz_fact(written_subfile(File)).

:- export(clean_written_subfiles/0).
clean_written_subfiles :- retractall_fact(written_subfile(_)).

% ---------------------------------------------------------------------------

:- data computed_output_name/2. % name of main output
:- data computed_output_dir/2. % directory for output
:- data computed_cache_dir/2. % directory cached temporary results

:- export(clean_fs_db/0).
:- pred clean_fs_db # "Clean the cached information for the
   filesystem mapping of the documentaton generation.".

clean_fs_db :-
    retractall_fact(computed_output_name(_, _)),
    retractall_fact(computed_output_dir(_, _)),
    retractall_fact(computed_cache_dir(_, _)).

:- export(get_output_dir/2).
:- pred get_output_dir(Backend, Dir) # "@var{Dir} is the directory
   where the documentation files are generated. Note that this is not
   the installation directory.".

get_output_dir(Backend, Dir) :-
    computed_output_dir(Backend, Dir0), !, Dir = Dir0.
get_output_dir(Backend, Dir) :-
    Dir1 = '', % TODO: relative because doc_cmd/3 do cd/1 to the real output dir
    ( output_packed_in_dir(Backend, DirSuffix) ->
        % Pack output in a directory
        main_output_name(Backend, OutBase),
        atom_concat(OutBase, DirSuffix, OutDir),
        path_concat(Dir1, OutDir, Dir)
    ; % Store directly
      Dir = Dir1
    ),
    assertz_fact(computed_output_dir(Backend, Dir)).

:- export(get_cache_dir/2).
:- pred get_cache_dir(Backend, Dir) # "@var{Dir} is the directory
   where temporary documentation files will be stored (for the active
   backend)".
% Note: this is <main>.cachedoc/<backend>/

get_cache_dir(Backend, Dir) :-
    computed_cache_dir(Backend, Dir0), !, Dir = Dir0.
get_cache_dir(Backend, Dir) :-
    get_cache_dir0(Backend, CacheDir),
    path_concat(CacheDir, Backend, Dir),
    assertz_fact(computed_cache_dir(Backend, Dir)).

:- export(get_cache_dir0/2).
:- pred get_cache_dir0(Backend, Dir) # "@var{Dir} is the directory
   where temporary documentation files will be stored (for all
   backends)".

get_cache_dir0(Backend, CacheDir) :-
    % TODO: missing some root dir?
    main_output_name(Backend, OutBase),
    atom_concat(OutBase, '.cachedoc', CacheDir).

% ---------------------------------------------------------------------------

:- use_module(library(system_extra), [mkpath/1]).

% Make sure that the output directory exists
:- export(ensure_output_dir/1).
ensure_output_dir(Backend) :-
    get_output_dir(Backend, Dir),
    ensure_dir(Dir).

% Make sure that the cache directory exists
:- export(ensure_cache_dir/1).
ensure_cache_dir(Backend) :-
    get_cache_dir(Backend, Dir),
    ensure_dir(Dir).

ensure_dir(Dir) :-
    ( Dir = '' -> true 
    ; path_concat(Dir, '', Dir2),
      mkpath(Dir2) 
    ).

% ---------------------------------------------------------------------------
% Some special cases for @pred{absfile_for_subtarget/4}

:- export(info_img_dir/1).
:- pred info_img_dir(Dir) # "@var{Dir} is the directory, relative to
   the @tt{.info} file, that holds any images that the info output
   refers to. Emacs resolves the @tt{src} of an image against the
   directory it found the info file in, so the images have to travel
   next to it (one directory per manual, since info files of every
   bundle end up together in a single, flat @tt{infodir}).

   The texinfo backend puts the converted images here for both of its
   alternatives: a single @tt{@@image@{Dir/Name@}} makes TeX read
   @tt{Dir/Name.eps} and makeinfo refer to @tt{Dir/Name.png}.".

info_img_dir(Dir) :-
    main_output_name(texinfo, Base),
    atom_concat(Base, '-figs', Dir).

:- export(absfile_for_aux/3).
:- pred absfile_for_aux(AuxName, Backend, AbsFile) # "Absolute file
   for an auxiliary output file (e.g. CSS, images, etc.)".

absfile_for_aux(Base, Backend, AbsFile) :-
    ( aux_is_final(Backend) ->
        get_output_dir(Backend, Dir)
    ; get_cache_dir(Backend, Dir)
    ),
    path_concat(Dir, Base, AbsFile). % (note path_concat('',X,X))

% ---------------------------------------------------------------------------

:- export(absfile_for_subtarget/4).
absfile_for_subtarget(Mod, Backend, Subtarget, File) :-
    subtarget_name(Backend, Subtarget, Mod, File0),
    absfile_for_subtarget_(File0, Backend, Subtarget, File).

% Obtain the name (without extension) for the given subtarget
subtarget_name(Backend, Subtarget, Mod, NameExt) :-
    ( get_mainmod(Mod),
      subtarget_uses_output_name(Subtarget, Backend) ->
        main_output_name(Backend, Base)
    ; Base = Mod
    ),
    target_ext(Backend, Subtarget, Ext),
    atom_concat(Base, Ext, NameExt).

% The final (absolute) base
% TODO: Output and temporary file handling needs a major rework
% absfile_for_subtarget_(FinalBase, Backend, Subtarget, FinalAbsBase)
absfile_for_subtarget_(Base, Backend, Subtarget, AbsFile) :-
    ( subtarget_is_final(Subtarget, Backend) ->
        get_output_dir(Backend, Dir)
    ; get_cache_dir(Backend, Dir)
    ),
    path_concat(Dir, Base, AbsFile). % (note path_concat('',X,X))

% ---------------------------------------------------------------------------

:- use_module(library(bundle/bundle_info), [bundle_version/2]).

% Note: I cannot obtain the version from version_maintenance at this
%       point, since main_output_name needs to be calculated before
%       the mainfile is read.
% TODO: Generate documentation symlinks automatically?
% TODO: Reuse this for binaries in bundle installation (this code
%       and the links)

:- export(main_output_name/2).
% The output name of the generated manual. The version number will be
% concatenated if available.
% TODO: Make sure that this behaviour and the lpdoc documentation are
%       consistent.
% TODO: see builder bundle_manual_base/2
main_output_name(Backend, NV) :-
    computed_output_name(Backend, NV0), !, NV = NV0.
main_output_name(Backend, NV) :-
    main_output_name_novers(OutputBase1),
    % Include the version (if required)
    ( setting_value(doc_mainopts, versioned_output),
      get_parent_bundle(Bundle) ->
        % Use the bundle version (if available) for the output name
        NV = ~versioned_manual_base(Bundle, OutputBase1)
    ; % Do not use the version for the output name
      NV = OutputBase1
    ),
    assertz_fact(computed_output_name(Backend, NV)).

% TODO: duplicated
versioned_manual_base(Bundle, Base) := R :-
    ( V = ~bundle_version(Bundle) ->
        R = ~atom_concat([Base, '-', V])
    ; R = Base
    ).

:- export(main_output_name_novers/1).
main_output_name_novers(OutputBase) :-
    ( ( setting_value(output_name, OutputBase0) ->
          OutputBase = OutputBase0
      ; get_mainmod(InBase),
        modname_nodoc(InBase, OutputBase)
      )
    ).

:- use_module(library(bundle/bundle_paths),
    [reverse_ext_find_pl_filename/2, reverse_bundle_path/3]).

% Extract parent bundle from mainmod (fails if not in a bundle)
:- export(get_parent_bundle/1).
get_parent_bundle(Bundle) :-
    get_mainmod_spec(Spec),
    find_doc_source(Spec, ModPath),
    reverse_bundle_path(ModPath, Bundle, _).

% Extract a modspec from an absolute file name
% (or give back the same ModPath if not in a bundle)
:- export(get_modspec/2).
get_modspec(ModPath, ModSpec) :-
    ( reverse_ext_find_pl_filename(ModPath, ModSpec0),
      \+ ModSpec0 = at_bundle(_, _) -> % TODO: must be in a path alias?
        ModSpec = ModSpec0
    ; % TODO: emit warning?
      ModSpec = ModPath % absolute path (no better way...)
    ).

% A module name without the '_doc' suffix (if present)
:- export(modname_nodoc/2).
modname_nodoc(Base0, Base) :-
    ( atom_concat(Base1, '_doc', Base0) -> Base = Base1
    ; Base = Base0
    ).

% A modspec without '_doc' suffix in its name (.../a/a_doc path is
% collapsed as .../a if needed).
:- export(modspec_nodoc/2).
modspec_nodoc(ModSpec0, ModSpec) :-
    ModSpec0 =.. [Alias, Path0],
    !,
    modspec_nodoc_(Path0, Path),
    ModSpec =.. [Alias, Path].
modspec_nodoc(Path0, Path) :-
    modspec_nodoc_(Path0, Path).

modspec_nodoc_(Rel/Name0, Path) :- !,
    modname_nodoc(Name0, Name),
    ( ( Rel = Name ; Rel = _/Name ) -> 
        % Collapse '(.../)a/a' as '(.../)a'
        % (was '(.../)a/a_doc')
        Path = Rel
    ; Path = Rel/Name
    ).
modspec_nodoc_(Name0, Name) :-
    modname_nodoc(Name0, Name).

% ---------------------------------------------------------------------------

% TODO: use library(pathnames), it looks like path_concat
:- export(get_subbase/3).
:- pred get_subbase(Base, Sub, SubBase) =>
    filename_noext * atm * filename_noext
   # "@var{SubBase} is the name for the sub-file (@var{Sub})
     associated with @var{Base}".
% e.g., 'ciaointro' for the introduction section of 'ciao', when we
% want it to be a separate file.

get_subbase(Base, Sub, SubBase) :-
    atom_concat(Base, Sub, SubBase).

% ---------------------------------------------------------------------------

:- export(absfile_to_relfile/3).
:- pred absfile_to_relfile(A, Backend, B) # "Obtain the relative path,
   w.r.t. the output directory, of an absolute file. This is useful,
   e.g., for URLs.".

absfile_to_relfile(A, Backend, B) :-
    get_output_dir(Backend, Dir),
    ( path_get_relative(Dir, A, B0) ->
        B = B0
    ; B = A
    ).

% ---------------------------------------------------------------------------
% Cleaning final and temporary files

% TODO: merge with library(source_tree) code

:- use_module(library(source_tree), [remove_glob/2, delete_glob/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(system_extra), [warn_on_nosuccess/1]).

% A manual cleans only its own files, all named after its output name
% (Base.Ext, Base.cachedoc, Base-figs), since manuals of several bundles
% share an output directory; a custom HTML layout (a website) owns its
% output directory, whose pages are named after their modules, so its
% clean removes every generated file there.

:- export(clean_all/0).
clean_all :-
    clean_intermediate,
    clean_temp_no_texi,
    clean_texi.

:- export(clean_aux/0).
% (the auxiliary files kept for incremental builds; the final outputs stay)
clean_aux :-
    clean_intermediate,
    clean_texi.

clean_temp_no_texi :-
    ( custom_html_layout ->
        doc_output_pattern(Pattern)
    ; manual_pattern(manual_output_ext, Pattern)
    ),
    warn_on_nosuccess(remove_glob('.', Pattern)).

doc_output_pattern(Pattern) :-
    pred_to_glob_pattern(doc_output_pattern_, Pattern).

doc_output_pattern_(Pattern) :-
    output_ext(Ext),
    atom_concat('*', Ext, Pattern).

output_ext(Ext) :-
    ( backend_comp_ext(_, Ext)
    ; backend_final_ext(_, Ext)
    ; alt_ext(_, Ext)
    ),
    \+ Ext = '.texi'.

manual_output_ext(Ext) :-
    ( output_ext(Ext)
    ; Ext = '-figs' % (see info_img_dir/1)
    ).

% Pattern for the files of this manual, from the suffixes given by Pred
:- meta_predicate manual_pattern(pred(1), ?).
manual_pattern(Pred, Pattern) :-
    main_output_name(texinfo, Base),
    findall(P, (Pred(Suffix), atom_concat(Base, Suffix, P)), Ps),
    list_to_glob_pattern(Ps, Pattern).

clean_texi :-
    ( custom_html_layout ->
        Pattern = '*.texi'
    ; manual_pattern(=('.texi'), Pattern)
    ),
    warn_on_nosuccess(delete_glob('.', Pattern)).

:- export(clean_intermediate/0). % (clean cachedoc and other compilation caches)
clean_intermediate :-
    ( custom_html_layout ->
        % TODO: It should not delete *_autofig.png files, right? (indeed they are not generated here)
        % TODO: Use a directory for temporary files?
        pred_to_glob_pattern(other_pattern, Pattern),
        warn_on_nosuccess(delete_glob('.', Pattern)),
        PatternD = '*.cachedoc', % (see get_cache_dir0/2)
        warn_on_nosuccess(remove_glob('.', PatternD))
    ; manual_pattern(manual_intermediate_ext, Pattern),
      warn_on_nosuccess(remove_glob('.', Pattern))
    ).

manual_intermediate_ext('.cachedoc'). % (see get_cache_dir0/2)
manual_intermediate_ext('.refs'). % (see other_pattern/1)

% TODO: clean using ciao?
other_pattern('*.itf').
other_pattern('*.po').
other_pattern('*.asr').
other_pattern('*.docdecl').
other_pattern('*.testout').
% The index of labels this manual offers the others (see
% write_refs_index/1 in autodoc_refsdb); build state, not output
other_pattern('*.refs').

:- export(pred_to_glob_pattern/2).
:- meta_predicate pred_to_glob_pattern(pred(1), ?).
pred_to_glob_pattern(Pred, Pattern) :-
    findall(P, Pred(P), Ps),
    list_to_glob_pattern(Ps, Pattern).

:- use_module(library(terms), [atom_concat/2]).

:- doc(bug, "list_to_glob_pattern/2 does not optimize anything due
   regexp implementation").

:- pred list_to_glob_pattern(+List, -Pattern)
   # "Obtain a glob pattern from a list of glob patterns
     (concatenating atoms with @tt{'|'} as separator).".

list_to_glob_pattern([], Pattern) :- !, Pattern = ''.
list_to_glob_pattern(List, Pattern) :-
    findall(P, (member(P0, List), atom_concat('|', P0, P)), Ps),
    atom_concat(Ps, Pattern0),
    atom_concat('|', Pattern, Pattern0).

% ---------------------------------------------------------------------------

% The output (for the given format) is packed in a directory
% TODO: Move as options?
output_packed_in_dir(Backend, DirSuffix) :-
    % Only HTML, when not generating a website
    Backend = html,
    \+ custom_html_layout,
    DirSuffix = '.html'. % TODO: it may be '_files', etc.

