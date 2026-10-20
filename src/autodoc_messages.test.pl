:- module('autodoc_messages.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for message cache").

:- doc(module, "Regression tests for the messages that
   @lib{autodoc_messages} keeps while a step of the generation runs,
   to report them again when its result is reused: which ones are
   kept, how they are saved in the cache, and how reporting them again
   counts errors, and how strings in messages are shown. Some of the
   tests report messages, which therefore appear in their output.").

:- use_module(lpdoc(autodoc_messages)).
:- use_module(library(terms_check), [variant/2]).
:- use_module(library(operators), [op/3, current_op/3]).
:- use_module(library(lists), [member/2]).
:- use_module(library(system), [mktemp_in_tmp/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(io_port_reify), [io_once_port_reify/4]).

% ---------------------------------------------------------------------------

:- pred read_back(Msgs) # "The messages @var{Msgs}, saved and read
   back, are a variant of @var{Msgs}. @tt{==>} is an operator only
   while saving.".

read_back(Msgs) :-
    mktemp_in_tmp('autodoc_messagesXXXXXX', File),
    % (only its infix definition is changed below)
    ( member(Type, [xfx, xfy, yfx]), current_op(Precedence, Type, ==>) ->
        true
    ; Precedence = 0,
      Type = xfx
    ),
    once_port_reify(read_back_(File, Msgs), Port),
    op(Precedence, Type, ==>), % (also when saving failed)
    del_file_nofail(File),
    port_call(Port).

read_back_(File, Msgs) :-
    op(700, xfx, ==>),
    save_messages(File, Msgs),
    op(0, xfx, ==>),
    restore_messages(File, Msgs2),
    variant(Msgs, Msgs2).

:- test read_back(Msgs) : (
       Msgs = [message(error, loc('/a b/c.pl', 3, 4), "~w: ~q ~s",
                       ['==>'(p(X), (q(X, _) :- r ; s)), 'it''s',
                        "\"q\"\\\n\tné €"],
                       autodoc_parse),
               message(warning, _, "~w", [f(Y, Y)], user('/x/y.pl'))]
   ) + not_fails
   # "Messages are read back as they were saved, with the variables
      they share, even when an operator they were written with is no
      longer defined.".

:- test read_back(Msgs) : (Msgs = []) + not_fails
   # "No messages.".

% ---------------------------------------------------------------------------

:- pred logged(Msgs) # "@var{Msgs} are the messages kept while
   reporting one of each type.".

logged(Msgs) :-
    begin_message_log,
    autodoc_message(progress, "Test progress message (not kept)"),
    autodoc_message(error, "Test error message ~w", [1]),
    autodoc_message(verbose, "Test verbose message (not kept)"),
    autodoc_message(note, "Test note message"),
    autodoc_message(warning, "Test warning message"),
    end_message_log(Msgs).

:- test logged(Msgs) => (
       Msgs = [message(error, _, "Test error message ~w", [1], _),
               message(note, _, "Test note message", [], _),
               message(warning, _, "Test warning message", [], _)]
   ) + not_fails
   # "Errors, warnings, and notes are kept, in order, whatever the
      levels; progress messages are not.".

:- pred counted(N) # "@var{N} errors are counted when reporting again
   two errors and a warning.".

counted(N) :-
    reset_error_count,
    report_messages([message(error, _, "Test error message", [], m),
                     message(warning, _, "Test warning message", [], m),
                     message(error, _, "Test error message", [], m)],
                    "Test header", []),
    error_count(N),
    reset_error_count.

:- test counted(N) => (N = 2) + not_fails
   # "Errors reported again count as errors.".

% ---------------------------------------------------------------------------

:- pred shown(Type, Shown) # "@var{Shown} is what a message of type
   @var{Type} shows for an argument with a string in it.".

shown(Type, Shown) :-
    io_once_port_reify(autodoc_message(Type, "Text: ~w", [env(text, "looks")]),
                       Port, _, Shown),
    port_call(Port).

:- test shown(Type, Shown) : (Type = progress)
   => (Shown = "{Text: env(text,\"looks\")}\n") + not_fails
   # "The string is shown as text, not as a list of codes (as error,
      warning, and note messages already did).".
