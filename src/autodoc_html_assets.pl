:- module(_, [], [assertions, isomodes, fsyntax, datafacts]).

:- doc(title, "Assets for the HTML backend").
:- doc(author, "Jose F. Morales").

:- doc(module, "Predicates to manage asset data (file hierarchies for
   images, CSS files, JavaScript code, etc.) to be used in the output
   of the HTML backend.").

:- use_module(library(lists), [member/2]).
:- use_module(library(pathnames), [path_basename/2]).
:- use_module(library(system), [file_exists/1, copy_file/3]).

:- use_module(lpdoc(autodoc_messages), [autodoc_message/2, autodoc_message/3]).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(library(bundle/bundle_flags), [current_bundle_flag/2]).
:- use_module(lpdoc(autodoc_filesystem)).

% ---------------------------------------------------------------------------
:- doc(section, "Individual asset files (CSS and JS)").

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

:- export(prepare_html_assets/2).
prepare_html_assets(Backend, Opts) :-
    ( all_setting_values(html_asset, AssetDirs) ->
        prepare_asset_dirs(AssetDirs)
    ; true
    ),
    ( member(no_math, Opts) ->
        true
    ; prepare_mathjax
    ),
    % Copy asset files files
    ( % (failure-driven loop)
      asset_file(_, Path),
        path_basename(Path, Base),
        absfile_for_aux(Base, Backend, OutBase),
        copy_file(Path, OutBase, [overwrite]),
        fail
    ; true
    ).

:- export(asset_file/2).
% Asset files (absolute path) for the current settings
asset_file(css, Path) :-
    \+ setting_value(html_layout, tmpl_layout(_, _, _)), % TODO: better way?
    F = 'lpdoc.css',
    setting_value(lpdoc_etc, Dir),
    path_concat(Dir, F, Path).
asset_file(js, Path) :-
    F = 'lpdoc.js',
    setting_value(lpdoc_etc, Dir),
    path_concat(Dir, F, Path).

% ---------------------------------------------------------------------------
:- doc(section, "_Other custom HTML assets").
% (directories, for images, css, etc.)

prepare_asset_dirs(Dirs) :-
    ( % (failure-driven loop)
      member(D, Dirs),
        prepare_asset_dir(D),
        fail
    ; true
    ).

:- use_module(library(source_tree), [copy_file_tree/4]).

%:- export(prepare_asset_dir/1).
:- pred prepare_asset_dir(+SrcDir)
   # "Copy contents (recursively) of @var{SrcDir} into output directory.".
% TODO: Avoid copy if not necessary
prepare_asset_dir(SrcDir) :-
    get_output_dir(html, OutputDir),
    ( file_exists(SrcDir) ->
        true
    ; autodoc_message(error, "No asset found at '~w'", [SrcDir]),
      fail
    ),
    copy_file_tree(installable_precomp(full), SrcDir, OutputDir, _Perms).

% ---------------------------------------------------------------------------
:- doc(section, "Math engine (MathJax)").
% TODO: Generalize using assets, bundle externals, etc.
% TODO: Add support for much faster KaTeX?

:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(system), [get_home/1]).

%:- export(prepare_mathjax/0).
prepare_mathjax :-
    detect_mathjax,
    maybe_symlink_mathjax.

maybe_symlink_mathjax :-
    ( has_mathjax(local(JS)) ->
        % Create a symlink to MathJax (see @pred{using_mathtax}). Only
        % a local copy needs this; a URL is used as it is.
        path_split(JS, JSDir, _),
        absfile_for_aux('MathJax', html, JSLink),
        copy_file(JSDir, JSLink, [overwrite, symlink])
    ; true
    ).

:- export(using_mathjax/1).
% Path to the MathJax.js file (it may be relative to the document path).
%
% Note: the path to MathJax in the HTML file can be relative; making
% it work from the web and filesystem.
% TODO: This may not work in all cases, but avoids cumbersome
%       configurations.
using_mathjax(JS) :-
    ( has_mathjax(local(_)) ->
        % Uses the symbolic link created in @pred{prepare_mathjax}
        JS = 'MathJax/MathJax.js'
    ; has_mathjax(url(URL)) ->
        JS = URL
    ; fail
    ).

:- data has_mathjax/1.

:- export(mathjax_4_font/1).
% The font of MathJax 4 (the mathjax_font setting), unless the document
% asks for MathJax 2 instead (mathjax_font=mathjax2): see
% script_mathjax/1 in autodoc_html.pl.
mathjax_4_font(Font) :- has_mathjax_font(Font).

:- data has_mathjax_font/1.

% MathJax 4, and where its fonts are (each one is a package of its own).
% The -nofont component leaves out its default font (New Computer Modern),
% which would otherwise be loaded besides the one chosen.
mathjax_4_url('https://cdn.jsdelivr.net/npm/mathjax@4.1.3/tex-chtml-nofont.js').
:- export(mathjax_4_font_url/2).
mathjax_4_font_url(Font, URL) :-
    URL = ~atom_concat(~atom_concat('https://cdn.jsdelivr.net/npm/@mathjax/mathjax-', Font),
                       '-font@4.1.3').

% Where MathJax comes from, most specific first:
%
%   1. the `mathjax_url` doccfg setting, if present, for one document;
%   2. the `mathjax_url` bundle flag, the machine-wide default, which is
%      a CDN so that nothing has to be installed (default);
%   3. a local copy under ~/public_html/, used when the URL is set to ''
%      (allows building without network access).
%
% These are for MathJax 2, which is used only with `mathjax_font` set to
% `mathjax2`. Otherwise (and by default, with `fira`) it is MathJax 4,
% from the CDN, with the font that `mathjax_font` names.
%
% Note that lpdoc writes mathematics as <script type="math/tex">,
% which is the MathJax 2 convention: version 3 dropped script-tag
% input, so the URL has to be a 2.x one unless autodoc_html.pl also
% changes how it emits math.
detect_mathjax :-
    retractall_fact(has_mathjax(_)),
    retractall_fact(has_mathjax_font(_)),
    setting_value_or_default(mathjax_font, Font),
    ( Font \== mathjax2 ->
        % MathJax 4, from the CDN, with that font: mathjax_url, which
        % names a MathJax 2, does not apply
        mathjax_4_url(URL),
        assertz_fact(has_mathjax(url(URL))),
        assertz_fact(has_mathjax_font(Font))
    ; mathjax_url(URL) ->
        assertz_fact(has_mathjax(url(URL)))
    ; find_mathjax(JS) ->
        % A local MathJax.js was found
        assertz_fact(has_mathjax(local(JS)))
    ; no_mathjax_message
    ).

% The configured URL, if any is set and it is not empty
mathjax_url(URL) :-
    ( setting_value(mathjax_url, URL0) -> true
    ; current_bundle_flag(lpdoc:mathjax_url, URL0) -> true
    ; default_mathjax_url(URL0) % flag not configured (yet)
    ),
    \+ URL0 = '',
    URL = URL0.

% Same value as the rule_default of the mathjax_url bundle flag. It is
% repeated here because a newly declared flag only becomes queryable
% once the bundle is configured again, and until then the default would
% otherwise be "no MathJax at all" rather than the CDN.
default_mathjax_url('https://cdn.jsdelivr.net/npm/mathjax@2.7.9/MathJax.js').

% A warning, not a note: without MathJax every formula in the document
% renders as nothing at all, silently, and a note is easy to miss in a
% normal build.
no_mathjax_message :-
    autodoc_message(warning,
         "No MathJax available: formulas will not be visible in the HTML "||
         "output. Set the 'mathjax_url' setting (or the lpdoc bundle flag "||
         "of the same name) to a MathJax 2.x URL, or install a local copy "||
         "under your public_html/ directory.").

% (fails if no mathjax.js is found)
% TODO: This is ad-hoc, use a bundle flag
find_mathjax(JS) :-
    Home = ~get_home,
    path_concat(Home, 'public_html/MathJax/MathJax.js', JS0),
    file_exists(JS0),
    !,
    JS = JS0.

