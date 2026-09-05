:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title,  "Bundle Hooks for LPdoc").

% ============================================================================
:- doc(section, "Configuration").

:- bundle_flag(mathjax_url, [
    comment("URL of the MathJax script for html output"),
    details(
      % .....................................................................
      "The MathJax script used to render mathematics in html output. The\n"||
      "default is a CDN, so that nothing has to be installed; set it to the\n"||
      "empty string to use instead a local copy under ~/public_html/. This is\n"||
      "also what happens when building without network access. A single document\n"||
      "can override this with the 'mathjax_url' setting in its SETTINGS.pl.\n"||
      "\n"||
      "It has to be a MathJax 2.x: lpdoc currently writes mathematics as\n"||
      "<script type=\"math/tex\"> elements, which is the MathJax 2 convention.\n"||
      "MathJax 3 and later dropped script-tag input and will not render anything."),
    rule_default('https://cdn.jsdelivr.net/npm/mathjax@2.7.9/MathJax.js'),
    %
    interactive([advanced])
]).

% ============================================================================
:- doc(section, "Build rules").

'$builder_hook'(prepare_build_bin) :-
    generate_version_auto_lpdoc.

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(builder_aux), [generate_version_auto/2]).

generate_version_auto_lpdoc :-
    Bundle = lpdoc,
    File = ~bundle_path(Bundle, 'src/version_auto.pl'),
    generate_version_auto(Bundle, File).

% ===========================================================================
:- doc(section, "Tests and benchmarks").

%:- use_module(library(system), [working_directory/2]).
:- use_module(ciaobld(ciaoc_aux), [runtests_dir/2]).
% :- use_module(ciaobld(ciaopp_aux), [invoke_ciaopp/1, invoke_ciaopp_batch/1, invoke_ciaopp_dump/1]).

'$builder_hook'(test) :- !,
    runtests_dir(lpdoc, 'src').

% '$builder_hook'(analyze) :- !,
%     Cmd = 'lpdoccl.pl',
%     CmdDump = ~atom_concat(Cmd, '.dump'),
%     working_directory(ThisDir, ThisDir),
%     working_directory(_, ~bundle_path(lpdoc, '.')),
%     invoke_ciaopp_batch(['pdb', 'src']),
%     working_directory(_, ~bundle_path(lpdoc, 'cmds')),
%     invoke_ciaopp(['-A', Cmd, '-ftypes=none', '-fmodes=pdb', '-fintermod=on', '-fdump=incremental', '-foutput=off']),
%     invoke_ciaopp_dump([report, reach, CmdDump]),
%     working_directory(_, ThisDir).


