:- module(autodoc_images, [], [dcg, assertions, regtypes, fsyntax, datafacts]). 

:- doc(title,"Image handling").
:- doc(author,"Jose F. Morales").

:- doc(module, "
    This module defines the handling of image commands.
    It defines predicates to locate and convert images in the
    different formats required for documentation.
   ").

% TODO: improve the documentation

:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_filesystem)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_messages)).

:- use_module(library(lists), [member/2]).
:- use_module(library(system), [copy_file/3, mkpath/1]).
:- use_module(library(system_extra), [warn_on_nosuccess/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_basename/2, path_splitext/3, path_concat/3, path_dirname/2]).

% ---------------------------------------------------------------------------

:- use_module(engine(stream_basic)).
:- use_module(library(format)).

:- export(locate_and_convert_image/4).
% TODO: Allow file specs in ImageSpecS (see spec_add_suffix/3)
% TODO: [URGENT] Remember converted images! MH: Done?
:- pred locate_and_convert_image(SrcSpecS, AcceptedExts, DocSt, TargetFileS) ::
    string * list(atm) * docstate * string # 
    "The image at @var{SrcSpecS} is located (as one of the known
     image extensions @pred{imgext/1}) and converted to one of the
     @var{AcceptedExts}. The target file is called
     @var{TargetFileS}".

locate_and_convert_image(SrcSpecS, AcceptedExts, DocSt, TargetFileS) :-
    locate_and_convert_image_in('', SrcSpecS, AcceptedExts, DocSt, TargetFileS).

:- export(locate_and_convert_image_in/5).
:- pred locate_and_convert_image_in(SubDir, SrcSpecS, AcceptedExts, DocSt, TargetFileS) ::
    atm * string * list(atm) * docstate * string #
    "As @pred{locate_and_convert_image/4}, but the converted image is
     left in @var{SubDir}, relative to the directory where the images
     of this backend go, and @var{TargetFileS} carries that directory
     also. Used by the texinfo backend to keep the images of a manual
     in one directory, which is what is needed for the info output: an
     info file refers to its images by a path relative to itself.".

locate_and_convert_image_in(SubDir, SrcSpecS, AcceptedExts, DocSt, TargetFileS) :-
    atom_codes(SrcSpec, SrcSpecS),
    % TODO: Use the same rules than for modules to locate the images
    % First, see if we have directly an accepted extension
    ( ( member(SrcExt, AcceptedExts), % Nondet
        atom_concat(SrcSpec,SrcExt,SrcSpecExt),
        catch(find_file(SrcSpecExt, SrcFile),_,fail) ) -> 
        % Exact accepted image match found 
        path_splitext(SrcFile, SrcBase, SrcExt),
        TargetExt = SrcExt,
        target_base(SubDir, SrcBase, TargetBase),
        atom_concat(TargetBase, TargetExt, TargetFile),
        % When same format just copies
        cached_image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt),
        %
        atom_codes(TargetFile, TargetFileS)
    ; ( % Otherwise we look for a format for which a conversion succeeds
        ( imgext(SrcExt), % Nondet
          atom_concat(SrcSpec,SrcExt,SrcSpecExt),
          catch(find_file(SrcSpecExt, SrcFile),_,fail) ),
        path_splitext(SrcFile, SrcBase, SrcExt),
        member(TargetExt,AcceptedExts),
        target_base(SubDir, SrcBase, TargetBase),
        atom_concat(TargetBase, TargetExt, TargetFile),
        cached_image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt),
        %
        atom_codes(TargetFile, TargetFileS)
    )
    ; autodoc_message(error, "Image ~w not found", [SrcSpec]),
      fail
    ).

% Name of the converted image, under SubDir. Note path_concat('',X,X),
% so an empty SubDir leaves the name as it was.
target_base(SubDir, SrcBase, TargetBase) :-
    path_basename(SrcBase, SrcName),
    atom_concat(SrcName, '_autofig', TargetBase0),
    path_concat(SubDir, TargetBase0, TargetBase).

:- use_module(library(stream_utils), [read_bytes/3]).
:- use_module(engine(stream_basic), [open/4, close/1]).

:- export(image_pixel_size/3).
:- pred image_pixel_size(File, W, H) # "Size of raster image @var{File}
   in pixels. Only PNG is read: its dimensions sit at a fixed offset in
   the IHDR chunk, which the format requires to come first, so 24 bytes
   are enough and the file is not loaded. Fails, quietly, for anything
   else -- the caller then leaves the size to the back end.".

image_pixel_size(File, W, H) :-
    catch(read_file_head(File, 24, Bs), _, fail),
    png_size(Bs, W, H).

read_file_head(File, N, Bs) :-
    open(File, read, S, [type(binary)]),
    read_bytes(S, N, Bs),
    close(S).

png_size([0x89, 0'P, 0'N, 0'G, 0x0d, 0x0a, 0x1a, 0x0a,   % signature
          _,_,_,_, 0'I, 0'H, 0'D, 0'R,                    % length, chunk name
          W1,W2,W3,W4, H1,H2,H3,H4|_], W, H) :-
    be32(W1,W2,W3,W4, W),
    be32(H1,H2,H3,H4, H).

be32(A,B,C,D, N) :- N is (A<<24) + (B<<16) + (C<<8) + D.

:- export(convert_image_from/6).
:- pred convert_image_from(SubDir, SrcSpecS, SrcExts, TargetExt, DocSt, TargetFileS)
   # "Convert the image @var{SrcSpecS}, which must already be in one of
      @var{SrcExts}, into @var{TargetExt}, leaving it in @var{SubDir}.

      Unlike @pred{locate_and_convert_image/4} this never looks for an
      existing file in @var{TargetExt} to use as it is, which for
      @tt{.pdf} would be a trap: the manuals are themselves @tt{.pdf}
      files sitting in a directory that is on the search path, so
      @tt{@@image@{ciaopp@}} would happily find @tt{ciaopp.pdf}, the
      whole manual, and embed it in place of the figure.".

convert_image_from(SubDir, SrcSpecS, SrcExts, TargetExt, DocSt, TargetFileS) :-
    find_image_file(SrcSpecS, SrcExts, SrcFile),
    path_splitext(SrcFile, SrcBase, SrcExt),
    target_base(SubDir, SrcBase, TargetBase),
    atom_concat(TargetBase, TargetExt, TargetFile),
    cached_image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt),
    atom_codes(TargetFile, TargetFileS).

:- export(find_image_file/3).
:- pred find_image_file(SrcSpecS, AcceptedExts, SrcFile) :: string *
   list(atm) * atm # "The image @var{SrcSpecS} as it already is, when it
   is in one of @var{AcceptedExts}: @var{SrcFile} is the file found.
   Nothing is converted, and it fails silently when there is none.

   This is how the optional @tt{.txt} rendering of an image is
   searched for: a hand-written diagram in ascii or utf8, which the
   back ends that cannot show a picture use instead of one. Asking
   @pred{locate_and_convert_image/4} for a @tt{.txt} would not do,
   since it would go on to try to @em{convert} the image into one.".

find_image_file(SrcSpecS, AcceptedExts, SrcFile) :-
    atom_codes(SrcSpec, SrcSpecS),
    member(SrcExt, AcceptedExts),
    atom_concat(SrcSpec, SrcExt, SrcSpecExt),
    catch(find_file(SrcSpecExt, SrcFile), _, fail),
    !.

:- export(image_alt/2).
:- pred image_alt(IFileS, AltS) :: string * string # "The name of image
   @var{IFileS} without its directory, which is what a backend shows in
   place of an image it cannot display (i.e., @tt{Figs/foo} would be noise
   in running text, and the path is not that relevant in the text).".

image_alt(IFileS, AltS) :-
    atom_codes(IFile, IFileS),
    path_basename(IFile, Alt),
    atom_codes(Alt, AltS).

% Known image extensions
% TODO: extend?
% MH: added .txt for info. Also pdf and others can now be converted (if converter
% can do it. In any case better to move to pdf with new versions of texinfo.
imgext('.eps').
imgext('.png').
imgext('.jpg').
imgext('.txt').
imgext('.pdf').

% ---------------------------------------------------------------------------
:- doc(section, "Cached Image Copy/Conversions").
% TODO: This part is not incremental (and it should be).

% TODO: good indexing?
:- data cached_image/4.

:- export(clean_image_cache/0).
:- pred clean_image_cache/0 # "Clean the cache for image copy/conversions.".
clean_image_cache :-
    retractall_fact(cached_image(_,_,_,_)).

cached_image_convert(SrcBase, SrcExt, TargetBase, TargetExt, _DocSt) :-
    current_fact(cached_image(SrcBase, SrcExt, TargetBase, TargetExt)), !.
cached_image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt) :-
    % Convert the image
    autodoc_message(verbose, "-> Including image ~w in documentation as ~w", [SrcBase, TargetBase]),
    % autodoc_message(verbose, "Converting/Copying file from ~w to ~w", [SrcFile, TargetFile]),
    image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt),
    assertz_fact(cached_image(SrcBase, SrcExt, TargetBase, TargetExt)).

% ---------------------------------------------------------------------------
:- doc(section, "_Image Copy/Conversion").

%% Names and paths of external commands used by lpdoc and other paths
%% which get stored in the executable on installation:
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(system), [find_executable/2]).

image_convert(SrcBase, SrcExt, TargetBase, TargetExt, DocSt) :-
    atom_concat(SrcBase, SrcExt, Source),
    atom_concat(TargetBase, TargetExt, Target),
    %
    %% Deprecate use of 'pstogif' ('convert' is better)
    %%( TargetExt = 'gif' ->
    %%  process_call(path(~pstogif), [Source], []),
    %%  del_file_nofail(~atom_concat([SrcBase, '.ppm'])),
    %%  del_file_nofail(~atom_concat([SrcBase, '.ppm.tmp']))
    %%; TargetExt = 'ppm' ->
    %%    process_call0(path(~pstogif), [Source], []),
    %%    del_file_nofail(~atom_concat(SrcBase, '.gif')),
    %%    del_file_nofail(~atom_concat(SrcBase, '.ppm.tmp'))
    %%;
    docst_backend(DocSt, Backend),
    absfile_for_aux(Target, Backend, AbsFile),
    % Target may name a subdirectory (see locate_and_convert_image_in/5)
    path_dirname(AbsFile, AbsDir),
    mkpath(AbsDir),
    ( SrcExt = TargetExt ->
        % same format, just copy
        warn_on_nosuccess(copy_file(Source, AbsFile, [overwrite]))
    ; SrcExt = '.eps', TargetExt = '.pdf', find_executable(~epstopdf, EpsCmd) ->
        % An eps is vectorial and so is a pdf, and pdftex reads the
        % latter directly. Going through the generic converter here
        % would rasterize the image.
        ( catch(process_call(EpsCmd, [~atom_concat('--outfile=', AbsFile), Source],
                             [status(0)]),_,fail) ->
            true
        ; autodoc_message(error, "'~w' could not convert image ~w to ~w",
                          [~epstopdf, Source, AbsFile]),
          fail
        )
    ; find_executable(~convertc, Cmd) -> % TODO: use other commands? be able to try several commands?
        ( catch(process_call(Cmd, [Source, AbsFile], [status(0)]),_,fail) ->
            true
        ; autodoc_message(error, % TODO: documentation will be wrong, mark status somewhere
                          "'~w' could not comvert image ~w to ~w",[~convertc, Source,AbsFile]),
          fail
        )
    ; find_executable(~convertc_alt, Cmd) -> % TODO: use other commands? be able to try several commands?
        ( catch(process_call(Cmd, [Source, AbsFile], [status(0)]),_,fail) ->
            true
        ; autodoc_message(error, % TODO: documentation will be wrong, mark status somewhere
                          "'~w' could not comvert image ~w to ~w",[~convertc_alt, Source,AbsFile]),
          fail
        )
    ; autodoc_message(error, % TODO: documentation will be wrong, mark status somewhere
            "neither '~w' or '~w' commands could be found in path, skipping '~w' image conversion",
            [~convertc,~convertc_alt,Source])
%       ; throw(error(unknown_target_ext(TargetExt), image_convert/5))
    ).

%% This is a command that converts .eps files into .gif and .ppm files
%% (the -debug option of pstogif does this!)
%% 
% pstogif := 'pstogif -debug'.

% image_convert(ppm, jpg, SrcBase) :- !,
%       atom_concat([SrcBase,'.jpg'],Target),
%       atom_concat([SrcBase,'.ppm'],Src),
%       process_call(path(~ppmtojpeg), [Src], [stdout(file(Target))]),
%       -set_file_perms(Target,~get_datamode).
%
%% This is a command that converts .ppm files into .jpg files on stdout
%% 
%% ppmtojpeg := 'cjpeg -progressive'.

% ---------------------------------------------------------------------------

:- doc(bug, "Image conversion can be improved to skip .eps and
accept more sources. E.g., tikz input, etc.").
