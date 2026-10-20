:- module(autodoc_messages,
    [
        autodoc_message/2,
        autodoc_message/3,
        autodoc_message/4
    ], [assertions, regtypes, fsyntax, datafacts]).

:- doc(title, "Messages library for lpdoc").
:- doc(author, "Manuel Hermenegildo").

:- doc(module, "
   @cindex{lpdoc messages}

   This library provides a message printing mechanism similar to the
   error, warning, note, etc. messages provided by the standard Ciao
   libraries, but adding the possibility of turning off messages that
   are at or below a certain level. This is useful so that warnings
   can be increased during documentation development (e.g., 'missing
   author') but can be turned off, e.g., during normal builds and
   installations. The level is controlled with the @apl{lpdoc}
   @tt{warning_level} and @tt{verbosity} settings.

").

:- doc(bug,"This functionality should perhaps be added instead to the
   message libraries, with a module-based application mechanism (as
   debug_message). In any case this module can be a stepping stone in
   that direction.").

:- set_prolog_flag(multi_arity_warnings, off).

% ---------------------------------------------------------------------------

:- use_module(library(compiler/c_itf), [location_t/1]).
:- use_module(library(format),[format_control/1]).

:- use_module(engine(stream_basic), [sourcename/1]).

:- use_module(lpdoc(autodoc_settings),[setting_value_or_default/2,autodoc_option/1]).

% Ciao libraries
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [member/2, append/3, list_concat/2]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(read), [read/2]).
:- use_module(library(write), [write_term/3]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(engine(io_basic), [display/2, nl/1]).
:- use_module(engine(runtime_control), [push_prolog_flag/2, pop_prolog_flag/1]).
:- use_module(library(messages),[
    show_message__/5, % internal
    message_t/1
    ]).
%% The verbosity of these is already controlled by other mechanisms: reexport.
%% Perhaps provide alternatives (e.g., for -v, which is somewhat ad-hoc.
%% Not really needed after using the primitives here insttead of docst_message?
%% :- reexport(library(messages),[
%%      optional_message/2,
%%      optional_message/3,
%%      debug_message/1,
%%      debug_message/2
%%         ]).

% ---------------------------------------------------------------------------
% Message levels
% ---------------------------------------------------------------------------

% TODO: MH Same as in doccfg_props.... 
:- doc(verbosity_t/1, "Defines the levels of verbosity for the
   messages produced by the message printing
   predicates. @includedef{verbosity_t/1}").
:- export(verbosity_t/1).
:- regtype verbosity_t(L) # "@var{L} is a verbosity level.".

verbosity_t := quiet|progress|full.


:- doc(warning_level_t/1, "Defines which levels of warning will be
   printed by the message printing
   predicates. @includedef{warning_level_t/1}").
:- export(warning_level_t/1).
:- regtype warning_level_t(L) # "@var{L} is a warning level.".

warning_level_t := none|normal|all.


:- doc(autodoc_message_t/1, "The types of message supported by the
   message @lib{autodoc} printing predicates. Basically: 

@begin{itemize}

@item @tt{error}: Error message, will be printed always.

@item @tt{warning}: Warning message, will be printed if the
@tt{warning} setting is @tt{normal} (default) or @tt{all} (default or
@tt{-v}).

@item @tt{note}: Note message, will be printed if @tt{warning=all}
(@tt{-v}).

@item @tt{progress}: Progress message, will be printed if
@tt{verbosity=progress} (default) or @tt{verbosity=verbose}.  These
are intended to be the minimal progress messages (e.g., one for each
source file processed) so that the system is not silent for a very
long time when processing a large document. If @tt{verboisty=silent}
(@tt{'-q'}) is defined, these messages are not printed.


@item @tt{verbose}: Progress message, will be printed only if
@tt{verbosity=verbose} (@tt{'-v'}). They are intended to be additional
progress messages that are useful during document development of
trouble shooting.


@end{itemize}


").

:- regtype autodoc_message_t(M) # "@var{M} is a type of message supported
   by the message printing predicates.".

autodoc_message_t(error).
autodoc_message_t(warning).
autodoc_message_t(note).
autodoc_message_t(progress).
autodoc_message_t(verbose).

% ---------------------------------------------------------------------------

:- pred autodoc_message(Type, Text) : autodoc_message_t * string

# "The text provided in @var{Text} is printed as a message of type
   @var{Type} (if allowed by the current error reporting level).".

:- meta_predicate autodoc_message(?, addmodule).

autodoc_message(Type, Message, Module) :-
    optional_show_message__(Type, _, Message, [], Module).


:- pred autodoc_message(Type, Text, ArgList)
    : autodoc_message_t * format_control * list

# "The text provided in @var{Text} is printed as a message of type
   @var{Type} (if allowed by the current error reporting level), using
   the arguments in @var{ArgList} to interpret any variable-related
   formatting commands embedded in @var{Text}.".

:- meta_predicate autodoc_message(?, ?, addmodule).

autodoc_message(Type, Message, A, Module) :-
    optional_show_message__(Type, _, Message, A, Module).


:- pred autodoc_message(Type, Lc, Text, ArgList)
    : autodoc_message_t * location_t * format_control * list

# "The text provided in @var{Text} is printed as a message of type
   @var{Type}, using the arguments in @var{ArgList} to interpret any
   variable-related formatting commands embedded in @var{Text}, and
   reporting error location @var{Lc} (file and line numbers).".

:- meta_predicate autodoc_message(?, ?, ?, addmodule).

autodoc_message(Type, Loc, Message, A, Module) :-
    optional_show_message__(Type, Loc, Message, A, Module).


%% ---------------------------------------------------------------------------

:- pred optional_show_message__(Type, Loc, Text, ArgList, Module)
    : autodoc_message_t * term * format_control * list * sourcename
    # "Does the work.".
 % TODO: use location_t(Loc), use loc(unknown,0,0) as unknown location?
optional_show_message__(Type, Loc, Message, A, Module) :-
    log_message(Type, Loc, Message, A, Module),
    report_message(Type, Loc, Message, A, Module).

report_message(Type, Loc, Message, A, Module) :-
    note_message(Type),
    ( message_should_show(Type,LibType) -> 
      show_message_(LibType, Loc, Message, A, Module)
    ; true ).

show_message_(LibType, Loc, Message, A, Module) :-
    % Print strings in arguments (typically text from the documents) as text
    push_prolog_flag(write_strings, on),
    once_port_reify(show_message__(LibType, Loc, Message, A, Module), Port),
    pop_prolog_flag(write_strings),
    port_call(Port).

% ---------------------------------------------------------------------------
% Counting errors (so that the exit code can reflect them)
%
% Error-level messages are reported but do not stop the run: LPdoc
% keeps going so that as many problems as possible are shown in a
% single pass. Counting them here lets the caller (e.g., the
% command-line interface) exit with a non-zero status instead of
% silently producing a broken document.

:- data error_count_/1.

note_message(error) :- !,
    ( retract_fact(error_count_(N0)) -> N is N0 + 1 ; N = 1 ),
    asserta_fact(error_count_(N)).
note_message(_).

:- export(reset_error_count/0).
:- pred reset_error_count # "Forget any errors counted so far.".
reset_error_count :-
    retractall_fact(error_count_(_)).

:- export(error_count/1).
:- pred error_count(N) => int # "@var{N} is the number of error
   messages reported since the last @pred{reset_error_count/0}.".
error_count(N) :-
    ( error_count_(N0) -> N = N0 ; N = 0 ).

% ---------------------------------------------------------------------------
% Keeping messages, to report them again
%
% A step of the generation whose result is up to date is not run again
% (see docmaker), but we keep the errors, warnings, and notes of the
% original run, for all levels, so that they can be reported again.

:- data logging_/0.
:- data logged_/1. % logged_(message(Type, Loc, Text, ArgList, Module))

:- export(begin_message_log/0).
:- pred begin_message_log # "Start keeping the errors, warnings, and
   notes reported.".
begin_message_log :-
    retractall_fact(logged_(_)),
    ( logging_ -> true ; assertz_fact(logging_) ).

:- export(end_message_log/1).
:- pred end_message_log(Msgs) # "Stop keeping messages. @var{Msgs} are
   the ones reported since @pred{begin_message_log/0}, in order.".
end_message_log(Msgs) :-
    retractall_fact(logging_),
    findall(M, retract_fact(logged_(M)), Msgs).

log_message(Type, Loc, Message, A, Module) :-
    ( logging_, kept_message_type(Type) ->
        assertz_fact(logged_(message(Type, Loc, Message, A, Module)))
    ; true
    ).

kept_message_type(error).
kept_message_type(warning).
kept_message_type(note).

:- export(report_messages/3).
:- pred report_messages(Msgs, Text, ArgList) : list * string * list
   # "Report again the messages @var{Msgs} kept by
   @pred{end_message_log/1}, as if they were new. If any of them is to
   be shown, they are preceded by the progress message @var{Text}
   followed by what is pending, e.g., @tt{; pending errors and
   warnings:}.".
report_messages(Msgs, Text, A) :-
    shown_types([error, warning, note], Msgs, Types),
    ( Types = [] -> true
    ; types_text(Types, TypesText),
      append(Text, "; pending ~s:", Text1),
      append(A, [TypesText], A1),
      report_message(progress, _, Text1, A1, autodoc_messages)
    ),
    report_messages_(Msgs).

% Of Types, those of some message in Msgs that is to be shown (in order)
shown_types([], _, []).
shown_types([Type|Types], Msgs, Shown) :-
    ( member(message(Type, _, _, _, _), Msgs),
      message_should_show(Type, _) ->
        Shown = [Type|Shown0]
    ; Shown = Shown0
    ),
    shown_types(Types, Msgs, Shown0).

types_text([T], S) :- !,
    plural(T, S).
types_text([T1, T2], S) :- !,
    plural(T1, S1), plural(T2, S2),
    list_concat([S1, " and ", S2], S).
types_text([T1, T2, T3], S) :-
    plural(T1, S1), plural(T2, S2), plural(T3, S3),
    list_concat([S1, ", ", S2, ", and ", S3], S).

plural(error, "errors").
plural(warning, "warnings").
plural(note, "notes").

report_messages_([]).
report_messages_([message(Type, Loc, Message, A, Module)|Msgs]) :-
    report_message(Type, Loc, Message, A, Module),
    report_messages_(Msgs).

:- export(save_messages/2).
:- pred save_messages(File, Msgs) # "Write the messages @var{Msgs}
   kept by @pred{end_message_log/1} to @var{File}.".
save_messages(File, Msgs) :-
    open(File, write, S),
    push_prolog_flag(write_strings, on),
    once_port_reify(write_messages(Msgs, S), Port),
    pop_prolog_flag(write_strings),
    close(S),
    port_call(Port).

% Operators are ignored: they may not be the same when read back.
write_messages([], _).
write_messages([M|Ms], S) :-
    write_term(S, M, [quoted(true), ignore_ops(ops)]),
    display(S, '.'),
    nl(S),
    write_messages(Ms, S).

:- export(restore_messages/2).
:- pred restore_messages(File, Msgs) # "@var{Msgs} are the messages
   written to @var{File} by @pred{save_messages/2}.".
restore_messages(File, Msgs) :-
    open(File, read, S),
    once_port_reify(read_messages(S, Msgs), Port),
    close(S),
    port_call(Port).

read_messages(S, Msgs) :-
    read(S, M),
    ( M == end_of_file -> Msgs = []
    ; Msgs = [M|Msgs0],
      read_messages(S, Msgs0)
    ).

% ---------------------------------------------------------------------------

:- pred message_should_show(Type,LibType)
    : autodoc_message_t(Type) => message_t(LibType).

message_should_show(error,error). % Errors should always show. 
message_should_show(warning,warning) :-
    setting_value_or_default(warning_level,L), (L=normal;L=all).
message_should_show(note,note) :- 
    setting_value_or_default(warning_level,L), L=all.
message_should_show(progress,simple) :- 
    setting_value_or_default(verbosity,L), (L=progress;L=full).
message_should_show(verbose,simple) :- 
    setting_value_or_default(verbosity,L), L=full.

%% ---------------------------------------------------------------------------

