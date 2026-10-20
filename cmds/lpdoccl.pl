:- module(lpdoccl, [], [assertions, datafacts]).

:- doc(title,"The LPdoc top-level and command-line interface").
:- doc(author, "Manuel Hermenegildo").
:- doc(author, "Jose F. Morales").

:- doc(module, "This is the top-level and command-line interface to
   LPdoc. Please look at @lib{lpdoc} documentation for top-level usage
   information. The command-line interface allows the use of the
   system in batch mode, using arguments for specifiying documentation
   setting, targets, and actions.

@section{Usage (lpdoc)}

The following provides details on the different command line options
available when invoking @apl{lpdoc}:

@sp{2}

@includefact{usage_message/1}
").

:- use_module(library(errhandle), [default_error_message/1]).
:- use_module(library(messages), [error_message/2]).
:- use_module(library(format), [format/3]).
:- use_module(library(toplevel), [toplevel/1]). % (for built-in toplevel)
:- use_module(engine(runtime_control), [set_prolog_flag/2]).

:- use_module(lpdoc(docmaker), [doc_cmd/3]).
:- use_module(lpdoc(autodoc_messages), [reset_error_count/0, error_count/1]).

usage_message("\
lpdoc [<opts>] <input>

Generates documentation for the given input. This can be:
   A .pl, .md, or .lpdoc file, to document a single file, or
   A settings (doccfg) file, describing the structure of a multifile document

General options:

  -h | --help            Show help
  --version              Show version and exit
  -T <toplevel-opts>     Start an LPdoc toplevel (single option)
                         (using <toplevel-opts> as options for the toplevel)

  -t TARGET              Format (pdf|ps|html|info|manl|nil)

  --Name=Value           Give value Value to configuration setting Name.
                         Overrides any values in a settings (doccfg) file.
                         See list at the end of possible settings and values.

  -op SUFFIX             Use SUFFIX as the suffix for optimized (or otherwise 
                         transformed) code.

Options to view or clean the documentation output:

  --view                 Open documentation in selected format

  --clean                Clean all except .texi and targets (E.g., .pdf)"|| /*intermediate*/ "
  --docsclean            Clean all except .texi output"|| /* intermediate, temp_no_texi */ "
  --distclean            Clean all except final output (e.g., .pdf)"|| /* intermediate, texi*/ "
  --realclean            Clean all generated files"|| /* intermediate, temp_no_texi, texi*/ "

Options to control messaging during execution:

  --verbosity=<value>    Verbosity level (quiet|progress(default)|full)

  --warning=<value>      Warning level reported 
                         - none: no warnings (only errors) reported
                         - normal (default): warnings reported
                         - all: warnings and notes reported

  -q                     Synonym for --verbosity=quiet
                                 and --warning=none
  -v                     Synonym for --verbosity=full
                                 and --warning=all

  --trace-deps           Trace dependencies (for debugging)

  --timing               Report the wall time spent on each generation
                         step (for diagnosing slow manuals)

Exit status:

  0                      No errors were reported

  1                      Errors were reported or the command line 
                         was not understood. Documentation may 
                         therefore be missing or incorrect.

Errors do not stop the run: LPdoc continues so that as many problems
are reported as possible, and reflects them in the exit
status. Warnings and notes do not affect this count, whatever the
--warning level is. Errors, warnings, and notes are also kept in
cache, and reported again on later runs even if that part is up to
date and thus not regenerated (unless --pending_messages=no).

").
% TODO: MH: --trace-deps does nothing!

% Invocation from the command-line interface
:- export(main/1).
main(Args) :-
    reset_error_count,
    catch(main_(Args), E, (handle_lpdoc_error(E), halt(1))),
    exit_on_errors.

% Error-level messages do not abort the run (see autodoc_messages), so
% without this LPdoc would report them and still exit 0, leaving broken
% output that looks like a successful build.
exit_on_errors :-
    error_count(N),
    ( N > 0 ->
        error_message("~w error(s) reported; documentation may be "||
                      "incomplete or incorrect", [N]),
        halt(1)
    ; true
    ).

main_(Args) :-
    reset_opts,
    parse_opts(Args, Rest),
    select_cmd(Cmd),
    check_args(Cmd, Rest),
    !,
    lpdoc_cmd(Cmd, Rest).
main_(Args) :-
    error_bad_args(Args).

error_bad_args(Args) :-
    throw(autodoc_error("Illegal or missing arguments: ~w~n"||
                        "Use 'lpdoc --help' for help.~n", [Args])).

select_cmd(Cmd) :-
    ( opt_mode(help) -> Cmd = help
    ; opt_mode(version) -> Cmd = version
    ; opt_mode(toplevel(ToplevelOpts)) -> Cmd = toplevel(ToplevelOpts)
    ; opt_mode(clean(Mode)) -> Cmd = clean(Mode)
    ; opt_mode(view) -> view_target(Target), Cmd = view(Target)
    ; gen_target(Target), Cmd = gen(Target)
    ).

check_args(help, []).
check_args(version, []).
check_args(toplevel(_), []).
check_args(clean(_), [_]). % TODO: fixme, InFile not used?
check_args(view(_), [_]).
check_args(gen(_), [_]).

default_gen_target(all). % TODO: sure?

default_view_target(html).

gen_target(Target) :-
    ( opt_target(Target) -> true
    ; default_gen_target(Target)
    ).

view_target(Target) :-
    ( opt_target(Target) -> true
    ; default_view_target(Target)
    ).

lpdoc_cmd(help, _) :- !, usage.
lpdoc_cmd(version, _) :- !,
    version(Version),
    format(user_error, "LPdoc version ~w~n", [Version]).
lpdoc_cmd(toplevel(ToplevelOpts), _) :- !,
    lpdoc_toplevel(ToplevelOpts).
lpdoc_cmd(Cmd, [InFile]) :-
    get_opts(Opts),
    doc_cmd(InFile, Opts, Cmd).

% ---------------------------------------------------------------------------

:- use_module(engine(messages_basic), [message/2]).
:- include(lpdoc(version_auto)). % Version information

usage :-
    usage_message(Str),
    message(user, [$$(Str)]),
    settings_usage.

% ---------------------------------------------------------------------------
:- doc(section, "Help on the configuration settings").

% This part of the help is generated from the definitions in doccfg
% (see doccfg_props.pl), so that it does not diverge from what lpdoc
% actually accepts.

:- use_module(library(doccfg/doccfg_props),
    [supported_setting/1, setting_comment/2, setting_valtype/2,
     type_value/2, supported_option/1, option_comment/2]).

settings_usage :-
    format(user, "Configuration settings (see --Name=Value above):~n~n", []),
    ( % (failure-driven loop)
      setting_comment(Name, Comment),
        setting_usage(Name, Comment),
        fail
    ; true
    ),
    format(user, "~nValues for --doc_mainopts and --doc_compopts:~n~n", []),
    ( % (failure-driven loop)
      supported_option(Opt),
        option_comment(Opt, OptComment),
        atom_codes(Opt, OptS),
        help_entry(OptS, OptComment),
        fail
    ; true
    ),
    format(user, "~n", []).

setting_usage(Name, Comment) :-
    atom_codes(Name, NameS),
    append("--", NameS, Left),
    help_entry(Left, Comment),
    ( setting_alts(Name, Vs) ->
        help_alts(Vs)
    ; true
    ).

% The values of Name, for the settings that take one of a fixed set
% (all but the documentation options, which are too many and are listed
% with their own comments below)
setting_alts(Name, Vs) :-
    setting_valtype(Name, Type),
    \+ Type = supported_option,
    findall(V, type_value(Type, V), Vs),
    Vs = [_|_].

% The values Vs in one line, for an error message
alts(Vs, S) :- pack_alts(Vs, 1000000, [S]).

% ---------------------------------------------------------------------------
% Two-column layout for the help

help_col(25). % where the description begins
help_width(78).

% Left in the first column, Text wrapped in the second
help_entry(Left, Text) :-
    help_col(Col),
    length(Left, N0),
    N is N0+2,
    blanks(2, B),
    ( N < Col ->
        Pad is Col-N,
        blanks(Pad, P),
        format(user, "~s~s~s", [B, Left, P])
    ; blanks(Col, C),
      format(user, "~s~s~n~s", [B, Left, C])
    ),
    put_wrapped(Text, Col).

% The admissible values, under the description of the entry just
% written, one step in
help_alts(Vs) :-
    help_col(Col0),
    Col is Col0+2,
    help_width(W),
    Width is W-Col,
    blanks(Col, B),
    format(user, "~s", [B]),
    pack_alts(Vs, Width, Lines),
    put_lines(Lines, Col).

put_wrapped(Text, Col) :-
    help_width(W),
    Width is W-Col,
    wrap_words(Text, Width, Lines),
    put_lines(Lines, Col).

% (the first line continues what has just been written, the rest start
% at column Col)
put_lines([], _) :- !, format(user, "~n", []).
put_lines([L], _) :- !, format(user, "~s~n", [L]).
put_lines([L|Ls], Col) :-
    format(user, "~s~n", [L]),
    blanks(Col, B),
    format(user, "~s", [B]),
    put_lines(Ls, Col).

blanks(N, Bs) :- N =< 0, !, Bs = [].
blanks(N, [0' |Bs]) :- N1 is N-1, blanks(N1, Bs).

% Text as lines no wider than Width, broken at spaces
wrap_words(Text, Width, Lines) :-
    words(Text, Ws),
    pack_words(Ws, Width, Lines).

words([], []) :- !.
words([0' |Cs], Ws) :- !, words(Cs, Ws).
words(Cs, [W|Ws]) :- word(Cs, W, Cs1), words(Cs1, Ws).

word([], [], []) :- !.
word([0' |Cs], [], Cs) :- !.
word([C|Cs], [C|W], Rest) :- word(Cs, W, Rest).

% Vs as lines no wider than Width, "a | b | c", broken after a bar
pack_alts([], _, []).
pack_alts([V|Vs], Width, [Line|Lines]) :-
    atom_codes(V, VS),
    pack_alts_(Vs, Width, VS, Rest, Line),
    pack_alts(Rest, Width, Lines).

pack_alts_([], _, Line, [], Line).
pack_alts_([V|Vs], Width, Acc, Rest, Line) :-
    atom_codes(V, VS),
    append(Acc, " | ", Acc0),
    append(Acc0, VS, Acc1),
    length(Acc1, N),
    ( N =< Width ->
        pack_alts_(Vs, Width, Acc1, Rest, Line)
    ; append(Acc, " |", Line),
      Rest = [V|Vs]
    ).

pack_words([], _, []).
pack_words([W|Ws], Width, [Line|Lines]) :-
    pack_words_(Ws, Width, W, Rest, Line),
    pack_words(Rest, Width, Lines).

pack_words_([], _, Line, [], Line).
pack_words_([W|Ws], Width, Acc, Rest, Line) :-
    append(Acc, " ", Acc0),
    append(Acc0, W, Acc1),
    length(Acc1, N),
    ( N =< Width ->
        pack_words_(Ws, Width, Acc1, Rest, Line)
    ; Rest = [W|Ws], Line = Acc
    ).

% ---------------------------------------------------------------------------

:- use_module(library(hiordlib), [maplist/3]).

% Parse options and normal arguments
parse_opts([Opt|Args], Rest) :-
    is_option0(Opt),
    !,
    handle_option0(Opt),
    parse_opts(Args, Rest).
parse_opts(['-T'|ToplevelOpts], Rest) :- !,
    % TODO: make behavior consistent with other ciao tools
    assertz_fact(opt_mode(toplevel(ToplevelOpts))),
    Rest = [].
parse_opts([Opt|Args], Rest) :-
    parse_name_value(Opt, Name, Value),
    !,
    handle_name_value(Name, Value),
    parse_opts(Args, Rest).
parse_opts([Opt, Arg|Args], Rest) :-
    is_option1(Opt),
    !,
    handle_option1(Opt, Arg),
    parse_opts(Args, Rest).
parse_opts([Opt], _) :-
    is_option1(Opt),
    !,
    throw(autodoc_error("Option '~w' needs an argument.~n"||
                        "Use 'lpdoc -h' for help.~n", [Opt])).
parse_opts([Opt|_], _) :-
    looks_like_option(Opt),
    !,
    throw(autodoc_error("Unknown option '~w'.~n"||
                        "Use 'lpdoc -h' for help.~n", [Opt])).
parse_opts([Arg|Args], Rest) :- !,
    Rest = [Arg|Rest0],
    parse_opts(Args, Rest0).
parse_opts([], []).

% An argument that begins with '-' and has got this far is a
% misspelled option rather than the name of a file to document
looks_like_option(Opt) :- atom_codes(Opt, [0'-|_]).

parse_name_value(NameValue, Name, Value) :-
    parse_name_value_string(NameValue, Name, ValueS),
    atom_codes(Value, ValueS).

parse_name_value_string(NameValue, Name, ValueS) :-
    atom_codes(NameValue, NameValueS),
    list_concat(["--", NameS, "=", ValueS], NameValueS),
    !,
    norm_name(NameS, NameS2),
    atom_codes(Name, NameS2).

% Replace 0'- by 0'_ in names of flags
norm_name(Cs0, Cs) :-
    maplist(normunderscore, Cs0, Cs).

normunderscore(0'-, 0'_) :- !.
normunderscore(C,   C).

% ---------------------------------------------------------------------------

% Command line options may be handled with:
%   is_option0/1, handle_option0/1
%   is_option1/1, handle_option1/2
%   handle_name_value/2

% Options with 0 arguments
:- discontiguous(is_option0/1).
:- discontiguous(handle_option0/1).
% Options with 1 argument
:- discontiguous(is_option1/1).
:- discontiguous(handle_option1/2).
% --Name=Value
:- discontiguous(handle_name_value/2).

% ---------------------------------------------------------------------------
% Parsed options

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(compiler/c_itf), [opt_suffix/2]).

:- data opt_target/1.
:- data opt_mode/1.
:- data opt_name_value/2.
:- data opt_autodoc_option/1.

reset_opts :-
    retractall_fact(opt_target(_)),
    retractall_fact(opt_mode(_)),
    retractall_fact(opt_autodoc_option(_)),
    retractall_fact(opt_name_value(_, _)).

get_opts(Opts) :- findall(O, opt(O), Opts).

opt(autodoc_option(Opt)) :- opt_autodoc_option(Opt).
opt(name_value(Name, Value)) :- opt_name_value(Name, Value).

% ---------------------------------------------------------------------------

:- use_module(library(lists), [list_concat/2, append/3, length/2]).

is_option0('-h').
handle_option0('-h') :-
    assertz_fact(opt_mode(help)).

is_option0('--help').
handle_option0('--help') :-
    assertz_fact(opt_mode(help)).

is_option0('--version').
handle_option0('--version') :-
    assertz_fact(opt_mode(version)).

%%%% ****
is_option0('-q').
handle_option0('-q') :-
    assertz_fact(opt_name_value(verbosity, quiet)),
    assertz_fact(opt_name_value(warning_level, none)).
    % assertz_fact(opt_autodoc_option('+v')).

is_option0('-v').
handle_option0('-v') :-
    assertz_fact(opt_name_value(verbosity, full)),
    assertz_fact(opt_name_value(warning_level, all)).
    % assertz_fact(opt_autodoc_option('-v')).

is_option0('--trace-deps').
handle_option0('--trace-deps') :-
    assertz_fact(opt_autodoc_option('--trace-deps')).

is_option0('--timing').
handle_option0('--timing') :-
    assertz_fact(opt_autodoc_option('--timing')).

is_option1('-t').
handle_option1('-t', Target) :-
    retractall_fact(opt_target(_)),
    assertz_fact(opt_target(Target)).
  
is_option1('-op').
handle_option1('-op', Suffix) :-
    opt_suffix(_, Suffix).

is_option0('--view').
handle_option0('--view') :-
    assertz_fact(opt_mode(view)).

is_option0(X) :- clean_cmd(X, _).
handle_option0(X) :- clean_cmd(X, Mode), !,
    assertz_fact(opt_mode(clean(Mode))).

handle_name_value('warning', Value) :- !, % (alias)
    % TODO: use opt_autodoc_option for both verbosity and warning_level (JF)
    handle_name_value('warning_level', Value).
handle_name_value(Name, Value) :-
    check_name_value(Name, Value),
    assertz_fact(opt_name_value(Name, Value)).

% Detect a setting that does not exist, or a value that is not one of
% those admitted
check_name_value(Name, _Value) :-
    \+ supported_setting(Name),
    !,
    throw(autodoc_error("Unknown configuration setting '~w'.~n"||
                        "Use 'lpdoc -h' for the list of settings.~n",
                        [Name])).
check_name_value(Name, Value) :-
    setting_valtype(Name, Type),
    type_value(Type, _), % (the setting takes one of a fixed set)
    \+ type_value(Type, Value),
    !,
    bad_value_error(Name, Value, Type).
check_name_value(_, _).

bad_value_error(Name, Value, supported_option) :- !,
    throw(autodoc_error("Bad value '~w' for configuration setting '~w'.~n"||
                        "Use 'lpdoc -h' for the documentation options.~n",
                        [Value, Name])).
bad_value_error(Name, Value, Type) :-
    findall(V, type_value(Type, V), Vs),
    alts(Vs, Alts),
    throw(autodoc_error("Bad value '~w' for configuration setting '~w'.~n"||
                        "Admissible values: ~s~n", [Value, Name, Alts])).

clean_cmd('--clean', intermediate).
clean_cmd('--docsclean', docs_no_texi).
clean_cmd('--distclean', all_temporary).
clean_cmd('--realclean', all).

% ---------------------------------------------------------------------------

:- use_module(library(system), [file_exists/1]).

lpdoc_toplevel(Opts2) :-
    set_prolog_flag(quiet, warning),
    Opts = ['-p', 'lpdoc ?- '|Opts0], 
    CiaoRC = '~/.ciaorc',
    ( file_exists(CiaoRC) ->
        Opts0 = ['-l', '~/.ciaorc'|Opts1]
    ; Opts0 = Opts1
    ),
    Opts1 = [
               '-u', lpdoc(docmaker),
               '-u', engine(runtime_control),
               '-e', 'set_prolog_flag(quiet, off)'
           |Opts2],
    toplevel:toplevel(Opts).

% ---------------------------------------------------------------------------
:- doc(section, "Handle errors").

handle_lpdoc_error(autodoc_error(Format, Args)) :- !,
    error_message(Format, Args).
handle_lpdoc_error(E) :-
    set_prolog_flag(write_strings, on), % (we halt next)
    default_error_message(E).

