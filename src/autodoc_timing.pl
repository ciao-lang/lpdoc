:- module(autodoc_timing, [], [assertions, regtypes, datafacts, hiord]).

:- doc(title, "Timing instrumentation").
:- doc(author, "Manuel Hermenegildo").

:- doc(module, "This module measures the wall time spent by each step
   of manual generation, so that slow steps can be located. It is only
   active when the @tt{--timing} option is used; otherwise the
   instrumented goals are called directly and no time is recorded.

   Steps are recorded at two levels: @em{phases} (the steps scheduled
   by @lib{docmaker}, i.e., one per file for reading and for
   translating, plus the global ones) and @em{sub-steps} (the parts of
   a phase, which are nested inside it and therefore accounted for
   separately). The report is written to standard error so that it
   does not interfere with the generated document.").

:- doc(bug, "The instrumented goals are called deterministically when
   timing is enabled. This is fine for the current uses (all of them
   are deterministic) but it would be wrong for a nondeterministic
   goal.").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(format)).
:- use_module(library(lists), [length/2, member/2, reverse/2]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(engine(runtime_control), [statistics/2]).
:- use_module(lpdoc(autodoc_settings), [autodoc_option/1]).

% Number of slowest steps shown in the report
timing_top(20).

:- export(timing_enabled/0).
:- pred timing_enabled # "Timing instrumentation is active.".
timing_enabled :- autodoc_option('--timing').

% timing_(Level, Phase, Name, WallTime), WallTime in whole milliseconds
:- data timing_/4.

:- export(clean_timing/0).
clean_timing :- retractall_fact(timing_(_, _, _, _)).

:- export(timed/3).
:- meta_predicate timed(?, ?, goal).
:- pred timed(Phase, Name, Goal) # "Run @var{Goal}, recording the wall
   time it takes as a phase named @var{Phase} for @var{Name}.".
timed(Phase, Name, Goal) :- timed_(phase, Phase, Name, Goal).

:- export(timed_sub/3).
:- meta_predicate timed_sub(?, ?, goal).
:- pred timed_sub(Phase, Name, Goal) # "Like @pred{timed/3}, but for a
   step nested inside another one. Sub-steps are reported apart, since
   their time is already counted in the enclosing phase.".
timed_sub(Phase, Name, Goal) :- timed_(sub, Phase, Name, Goal).

:- meta_predicate timed_(?, ?, ?, goal).
timed_(Level, Phase, Name, Goal) :-
    ( timing_enabled ->
        statistics(walltime, [T0|_]),
        once_port_reify(Goal, Port),
        statistics(walltime, [T1|_]),
        T is integer(T1 - T0),
        assertz_fact(timing_(Level, Phase, Name, T)),
        port_call(Port)
    ; call(Goal)
    ).

% ---------------------------------------------------------------------------

:- export(report_timing/0).
:- pred report_timing # "Write the timing report to standard error (does
   nothing if timing is not enabled).".
report_timing :-
    ( timing_enabled -> report_timing_ ; true ).

report_timing_ :-
    findall(T, timing_(phase, _, _, T), Ts),
    ( Ts = [] ->
        true
    ; sum_times(Ts, Total),
      format(user_error, "~n{lpdoc timing: ~w ms total}~n", [Total]),
      report_level(phase, "phases"),
      report_level(sub, "sub-steps (already counted above)"),
      report_slowest
    ).

report_level(Level, Title) :-
    findall(P, timing_(Level, P, _, _), Ps0),
    ( Ps0 = [] ->
        true
    ; sort(Ps0, Ps),
      format(user_error, "  ~s:~n", [Title]),
      ( member(P, Ps),
          findall(T, timing_(Level, P, _, T), Ts),
          sum_times(Ts, PhaseTotal),
          length(Ts, N),
          format(user_error, "    ~w~t~18| ~t~w~26| ms in ~t~w~36| steps~n",
                 [P, PhaseTotal, N]),
          fail
      ; true
      )
    ).

report_slowest :-
    findall(T-Phase-Name, timing_(phase, Phase, Name, T), Ts),
    sort(Ts, Ascending),
    reverse(Ascending, Descending),
    timing_top(N),
    format(user_error, "  slowest steps:~n", []),
    report_steps(Descending, N).

report_steps([], _) :- !.
report_steps(_, 0) :- !.
report_steps([T-Phase-Name|Xs], N) :-
    format(user_error, "    ~t~w~10| ms  ~w ~w~n", [T, Phase, Name]),
    N1 is N - 1,
    report_steps(Xs, N1).

sum_times([], 0).
sum_times([T|Ts], Total) :-
    sum_times(Ts, Total0),
    Total is Total0 + T.
