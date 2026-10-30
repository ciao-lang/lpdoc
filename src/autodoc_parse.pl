:- module(autodoc_parse,
    [parse_docstring_loc/4,
     parse_docstring/3,
     parse_docstring0/3,
     %
     spaces_or_tabs/2],
    [dcg, assertions, regtypes, basicmodes]).

:- doc(module, "Parser for the lpdoc mark-up language (@regtype{docstring/1})").
:- doc(author, "Manuel Hermenegildo").
:- doc(author, "Jose F. Morales").

:- use_module(library(lists), [append/3]).
:- use_module(library(errhandle), [error_protect/2]).

:- use_module(library(markdown/markdown_translate), [translate_markdown/2]).

:- use_module(lpdoc(autodoc_state)).
:- use_module(lpdoc(autodoc_aux), [read_file/2]).
:- use_module(lpdoc(autodoc_errors)).
:- use_module(lpdoc(autodoc_index)).
:- use_module(lpdoc(autodoc_doctree)).
:- use_module(lpdoc(autodoc_settings)).
:- use_module(lpdoc(autodoc_filesystem), [find_file/2, find_doc_source/2]).
:- use_module(lpdoc(autodoc_messages)).
:- use_module(lpdoc(autodoc_runnable), [runnable_include_attr/4]).

:- use_module(lpdoc(comments), [docstring/1]).

%% ---------------------------------------------------------------------------

% (like parse_docstring/3 but with a location)
parse_docstring_loc(DocSt, Loc, S, RS) :-
    initial_verb(DocSt, S, S1, Verb),
    parse_docstring_(DocSt, Loc, Verb, S1, RS).

:- pred parse_docstring(DocSt, S, RS)
    : ( docstate(DocSt), docstring(S) )
    => doctree(RS)

# "Parses a documentation string @var{S} into @var{RS}.".

parse_docstring(DocSt, S, RS) :-
    initial_verb(DocSt, S, S1, Verb),
    parse_docstring_(DocSt, _, Verb, S1, RS).

% (like parse_docstring/3, but assumes no markdown translation is needed)
parse_docstring0(DocSt, S, RS) :-
    parse_docstring_(DocSt, _, noverb, S, RS).

parse_docstring_(DocSt, Loc, Verb, S, R) :-
    intercept(
        parse_docstring__1(DocSt, Verb, S, R),
        Signal,
        handle_parse_signal(Signal, Loc)
    ).

% A parse error may come with the text from the command where it was
% found (see get_token//3), which is shown, so that it can be found.
handle_parse_signal(parse_error(Type, Args), Loc) :- !,
    handle_parse_error(Type, Loc, Args, none).
handle_parse_signal(parse_error(Type, Args, fixed(At)), Loc) :- !,
    handle_parse_error(Type, Loc, Args, At).
handle_parse_signal(parse_error(Type, Args, At), Loc) :- !,
    handle_parse_error(Type, Loc, Args, At).
handle_parse_signal(Signal, _Loc) :-
    send_signal(Signal).

handle_parse_error(Type, Loc, Args, At) :-
    error_text(Type, MType, Format0),
    ( At = none ->
        Format = Format0, Args1 = Args
    ; append(Format0, "~n  in: ~s", Format),
      error_context(At, Context),
      append(Args, [Context], Args1)
    ),
    autodoc_message(MType, Loc, Format, Args1),
    !.

% The text from where an error was found to the end of its line (or
% so many characters of it)
error_context(At, Context) :-
    error_context_(At, 70, Context).

error_context_([], _, []) :- !.
error_context_([0'\n|_], _, []) :- !.
error_context_(_, 0, "...") :- !.
error_context_([C|Cs], N, [C|Ds]) :-
    N1 is N-1,
    error_context_(Cs, N1, Ds).

%% ---------------------------------------------------------------------------
% Different grammar variations for docstrings

% Values for `Verb`:
%   markdown: markdown text
%   noverb:   markup text
%   verb:     verbatim text
%   mathtext: math text
%   plain:    plain text

% Default Verb for docstring
%
% NOTE: See doccomments package for details about \dc{} annotation
%
initial_verb(DocSt, S, S0, Verb) :-
    ( nonvar(DocSt), allow_markdown(DocSt) ->
        ( S = "\\dc{}"||S1, % (partially parsed by doccomments)
          docst_pragma(DocSt, partially_parsed_markdown)
        ->
            Verb = noverb, S0 = S1
        ; Verb = markdown, S = S0
        )
    ; Verb = noverb, S0 = S
    ).

% Select new Verb for an include (how contents should be parsed)
incl_verb(DocSt, noverb, Verb) :-
    allow_markdown(DocSt),
    !,
    Verb = markdown.
incl_verb(_DocSt, Verb, Verb).

% TODO: Inefficient? Make it part of Verb?
allow_markdown(DocSt) :-
    ( \+ setting_value(allow_markdown, no) % (default is 'yes')
    ; docst_pragma(DocSt, partially_parsed_markdown)
    ).

%% ---------------------------------------------------------------------------
% A push down automaton that parses the docstring

parse_docstring__1(DocSt, markdown, S, RS2) :- !,
    translate_markdown(S, S2),
    parse_docstring__1(DocSt, noverb, S2, RS2).
parse_docstring__1(_DocSt, plain, S, RS2) :- !,
    % TODO: (used in includeverbatim) why not string_verb? 
    RS2 = string_esc(S).
parse_docstring__1(DocSt, Verb, S, RS2) :-
    ( transition(read, DocSt, empty, Verb, RS1, S, []) ->
        RS1 = RS2
    ; docst_backend(DocSt, Backend),
      empty_doctree(RS2),
      send_signal(parse_error(rewrite, [Backend, S]))
    ).

% TODO: move to autodoc_docstring
environment_mode('verbatim', verb).
environment_mode('displaymath', mathtext).
% Raw html: its body is not markup and must not be parsed as such. CSS
% in particular is mostly braces, which would otherwise be eaten as
% command arguments.
environment_mode('html', verb).

transition(stop, _DocSt, _Stack0, _Verb, []) --> skip_rest.
transition(State0, DocSt, Stack0, Verb0, Rs) -->
    ( { State0 = push_env(Env) } ->
        { environment_mode(Env, Verb1) -> true
        ; Verb1 = noverb
        },
        % (ContState in envstack is filled later)
        { Stack1 = envstack(Env,EnvBody,_,Stack0,Verb0,Rs) },
        transition(pickspace, DocSt, Stack1, Verb1, EnvBody)
    ; { State0 = pop_env } ->
        { Rs = [] },
        { Stack0 = envstack(Env,EnvBody,ContState,PrevStack,PrevVerb,PrevRs) },
        { build_env(Env, EnvBody, EnvR) },
        { PrevRs = [EnvR|Rs0] },
        transition(ContState, DocSt, PrevStack, PrevVerb, Rs0)
    ; { State0 = gotinput(Token) } ->
        { input_transition(Token, Stack0, State1, Rs, Rs1) },
        transition(State1, DocSt, Stack0, Verb0, Rs1)
    ; { State0 = read } ->
        get_token(DocSt, Verb0, Token),
        transition(gotinput(Token), DocSt, Stack0, Verb0, Rs)
    ; { State0 = pickspace } ->
        pick_space(Verb0, Rs, Rs1),
        transition(read, DocSt, Stack0, Verb0, Rs1)
    ; { State0 = ignoreblank } ->
        ( pick_blank(Blank), { Blank = normal } -> [] ; [] ), % ignore spaces
        transition(read, DocSt, Stack0, Verb0, Rs)
    ).

% Whatever is left of the input.  At the end of a docstring there is nothing
% left; after @stop the rest of the document is deliberately not read, and the
% parse must still consume it, since parse_docstring__1 asks for all of it.
skip_rest([], []).
skip_rest([_|Xs], Ys) :- skip_rest(Xs, Ys).

input_transition(Token, Stack, State, Rs, Rs0) :-
    ( Token = comment(_) ->
        State = ignoreblank, Rs = Rs0
    ; section_level(Token, T, Lt) ->
        ( Stack = envstack(Env,_,ContState,_,_,_),
          Env = section_(Le, _), Lt =< Le ->
            % a section of lower or equal level than the current
            % section environment starts a new section environment: put
            % token back in the queue and close the environment
            ContState = gotinput(Token),
            State = pop_env, Rs = Rs0
        ; % otherwise, begin a section
          State = push_env(section_(Lt, T)), Rs = Rs0
        )
    ; end_env(Token, EnvE) ->
        % end the environment
        ( Stack = empty ->
            send_signal(parse_error(nobegin, [EnvE]))
        ; Stack = envstack(Env,_,ContState,_,_,_),
          ( Env = EnvE ->
              true
          ; send_signal(parse_error(wrongend, [Env, EnvE]))
          ),
          ContState = pickspace
        ),
        State = pop_env, Rs = Rs0
    ; Token = end_of_input_ ->
        % end of input
        ( Stack = empty ->
            State = stop, Rs = Rs0
        ; Stack = envstack(Env,_,ContState,_,_,_),
          ( nochars_env(Env) ->
              true
          ; send_signal(parse_error(noend, [Env]))
          ),
          % (we will repeat end_of_input_ until Stack is empty)
          ContState = gotinput(Token),
          State = pop_env, Rs = Rs0
        )
    ; begin_env(Token, EnvB) -> State = push_env(EnvB), Rs = Rs0
    ; Token = stop(_) ->
        % @stop: the rest of the input is not read (see cmd_type/1).  Like
        % end_of_input_ it closes the environments that are still open, one
        % per round, but it does not report them: a document cut short at
        % @stop is cut on purpose, and what it leaves open is not an error.
        ( Stack = empty ->
            State = stop, Rs = Rs0
        ; Stack = envstack(_Env,_,ContState,_,_,_),
          ContState = gotinput(Token),
          State = pop_env, Rs = Rs0
        )
    ; Token = err(Error) -> send_signal(Error), State = read, Rs = Rs0
    ; string_token(Token) -> State = read, Rs = [Token|Rs0]
    ; % Command tokens
      State = pickspace,
      normalize_token(Token, Token2),
      Rs = [Token2|Rs0]
    ).

string_token(string_esc(_)).
string_token(string_verb(_)).

% Note: the important part here is adding a IdxLabel to the
%   token such that we can refer to it (for back-references).
%   
normalize_token(Token0, Token) :-
    Token0 =.. [Cmd, Body],
    is_index_cmd(Cmd),
    !,
    normalize_index_cmd(Cmd, Body, Token).
normalize_token(Token, Token).

% ---------------------------------------------------------------------------

begin_env(begin(EnvStr), Env) :- atom_codes(Env, EnvStr).

end_env(end(EnvStr), Env) :- atom_codes(Env, EnvStr).

% Environments that finish abruptly (with no @end)
nochars_env(section_(_, _)).

build_env(section_(Level, Title), EnvBody, EnvR) :- !,
    EnvR = section_env([level(Level)], local_label(_), Title, EnvBody).
build_env(Env, EnvBody, EnvR) :-
    ( known_env(Env) ->
        EnvR = env_(Env, EnvBody)
    ; send_signal(parse_error(unknownenv, [Env])),
      EnvR = EnvBody
    ).

% Obtain the name and level of a section command
section_level(section(T), T, 2).
section_level(subsection(T), T, 3).
section_level(subsubsection(T), T, 4).

%% ---------------------------------------------------------------------------

envmode_parse_paragraph_break(noverb).

% Recognize just a token (gives a command, string, end_of_input_, or parsing error)
get_token(_DocSt, _Verb, Token, [], []) :- !,
    Token = end_of_input_.
get_token(_DocSt, Verb, Token) --> { Verb = mathtext },
    % Parse a mathtext (until @end{...})
    pick_until_endcmd(Text),
    { \+ Text = [] },
    !,
    { Token = raw(Text) }.
get_token(DocSt, Verb, Token, S0, S) :-
    % Parse a command. What is reported while handling it, also from
    % the text of its arguments, is placed at it (the outermost one
    % wins), so that it can be found.
    S0 = [C|S1], cmdchar(C),
    command_body(Struct, S1, S),
    !,
    intercept(handle_command(Struct, C, DocSt, Verb, Token0),
              Signal, place_signal(Signal, S0)),
    ( Token0 = err(parse_error(Type, Args)) ->
        Token = err(parse_error(Type, Args, S0))
    ; Token = Token0
    ).
get_token(_DocSt, Verb, Token) -->
    % Parse a paragraph break
    { envmode_parse_paragraph_break(Verb) },
    pick_blank(Blank),
    { Blank = paragraph },
    !,
    { Token = p("") }.
get_token(_DocSt, Verb, Token) -->
    % Parse normal text
    normal_str(String, Verb), { String \== [] },
    !,
    { Verb = verb ->
        Token = string_verb(String)
    ; Token = string_esc(String)
    }.
get_token(_DocSt, _Verb, Token, S, S0) :-
    % Else error
    S = [_|S0],
    Token = err(parse_error(docstring, [S])).

normal_str([X|Xs], Verb) -->
    ( { Verb = verb } ->
        normal_char_verb(X)
    ; pick_blank(Blank) ->
        { Blank = normal },
        % only normal blanks are accepted
        { X = (0' ) }
    ; normal_char(X)
    ),
    !,
    normal_str(Xs, Verb).
normal_str([], _Verb) --> [].

% Parses a single leading space. This is useful for the raw_nleb
% command for the texinfo backend.
% TODO: Can this be avoided? --JF
pick_space(verb, R, R0) --> !,
    % In verbatim blanks are left untreated
    ( space -> { R = [string_esc(" ")|R0] }
    ; { R = R0 }
    ).
pick_space(noverb, R, R0) --> !,
    ( pick_blank(Blank) ->
        { R = [string_esc(" ")|R1] },
        { Blank = paragraph -> R1 = [p("")|R0]
        ; Blank = normal -> R1 = R0
        }
    ; { R = R0 }
    ).
pick_space(mathtext, R, R) --> !.

pick_blank(Blank) -->
    ( spaces_or_tabs, newline ->
        spaces_or_tabs,
        ( newline ->
            spaces_or_tabs,
            % Two newlines generates a paragraph break
            { Blank = paragraph }
        ; % One newline is just a blank
          { Blank = normal }
        )
    ; space_or_tab ->
        spaces_or_tabs,
        % Several blanks are just collapsed
        { Blank = normal }
    ).

pick_until_endcmd([], Ys, Ys) :- Ys = [C|Ys0], cmdchar(C), Ys0 = "end{"||_, !.
pick_until_endcmd([X|Xs]) --> [X], !, pick_until_endcmd(Xs).
pick_until_endcmd([]) --> !.

command_body('{') --> open, !.
command_body('}') --> close, !.
command_body('@') --> [0'@], !.
command_body('\\') --> [0'\\], !.
command_body(comment([])) -->
    "comment{", % a commented text in documentation (ignored)
    !,
    balanced_braces(1, _).
% In the code of @codeblock only @ escapes (see code_braces//2), so
% that a backslash is an ordinary character there (e.g., in LaTeX code,
% or at the end of the code).
command_body(codeblock(Lang, Attr, Code)) -->
    "codeblock{",
    !,
    balanced_braces(1, Lang), blanks, open,
    balanced_braces(1, Attr), blanks, open,
    code_braces(1, Code).
command_body(Struct) -->
    command_chars1(CommandS),
    { atom_codes(Command, CommandS) },
    ( blank, %space,
      % simple commands which end in space
      {BodyList = [[]]}
    ; open,
      % parse commands (with 1 or more arguments)
      command_balanced_args(BodyList)
    ; % A command written last in a docstring matches, since the
      % trailing blanks are trimmed before parsing; without this it
      % would fail to parse.
      end_of_docstring,
      {BodyList = [[]]}
    ),
    { Struct =.. [Command|BodyList] }.

end_of_docstring([], []).

place_signal(parse_error(Type, Args), At) :- !,
    send_signal(parse_error(Type, Args, At)).
place_signal(parse_error(Type, Args, fixed(At0)), _At) :- !,
    send_signal(parse_error(Type, Args, fixed(At0))).
place_signal(parse_error(Type, Args, _), At) :- !,
    send_signal(parse_error(Type, Args, At)).
place_signal(Signal, _At) :-
    send_signal(Signal).

% What is found in an included file keeps its place in it (or none),
% rather than that of the command that includes it
fix_signal(parse_error(Type, Args)) :- !,
    send_signal(parse_error(Type, Args, fixed(none))).
fix_signal(parse_error(Type, Args, fixed(At))) :- !,
    send_signal(parse_error(Type, Args, fixed(At))).
fix_signal(parse_error(Type, Args, At)) :- !,
    send_signal(parse_error(Type, Args, fixed(At))).
fix_signal(Signal) :-
    send_signal(Signal).

% (at least 1 character)
command_chars1([C|Cs]) -->
    command_char(C),
    command_chars(Cs).

command_chars([C|Cs]) -->
    command_char(C),
    command_chars(Cs).
command_chars([]) -->
    [].

%% command_args([Arg|RArgs]) -->
%%      all_chars(Arg),
%%      close,
%% %    ( spaces, open ->
%%      ( blanks, open ->
%%          command_args(RArgs)
%%      ; { RArgs = [] }
%%      ).

% like command_args, but looks for balanced text
command_balanced_args([Arg|RArgs]) -->
    balanced_braces(1, Arg),
%       ( spaces, open ->
    ( blanks, open ->
        command_balanced_args(RArgs)
    ; { RArgs = [] }
    ).

all_chars([C, 0'{|Cs]) --> { cmdchar(C) }, [C], open, !,
    all_chars(Cs).
all_chars([C, 0'}|Cs]) --> { cmdchar(C) }, [C], close, !,
    all_chars(Cs).
all_chars([C, C|Cs]) --> { cmdchar(C) }, [C, C], !,
    all_chars(Cs).
all_chars([C|Cs]) --> normal_char(C), !, all_chars(Cs).
all_chars([]) --> [].

spaces_or_tabs --> space_or_tab, spaces_or_tabs.
spaces_or_tabs --> [].

space_or_tab --> space.
space_or_tab --> tabchar.

spaces --> space, spaces.
spaces --> [].

blank --> space.
blank --> newline.
blank --> tabchar.

blanks --> blank, blanks.
blanks --> [].

normal_char(C) --> [C], { \+ cmdchar(C), \+ braces_p(C) }.
normal_char_verb(C) --> [C], { \+ cmdchar(C) }.
command_char(C) --> [C], { \+ cmdchar(C), \+ braces_p(C), \+ blank_p(C) }.

blank_p(0' ).
blank_p(0'\n).
blank_p(0'\t).

braces_p(0'{).
braces_p(0'}).

% Starting character for commands
cmdchar(0'\\).
cmdchar(0'@).

open --> [0'{].
close --> [0'}].
space --> [0' ].
tabchar --> [0'\t].
newline --> [0'\n].

parse_predname(Functor, Arity, PredNameS) :-
    predname_g(FunctorS, ArityS, PredNameS, []),
    !,
    atom_codes(Functor, FunctorS),
    number_codes(Arity, ArityS).
parse_predname(0, 0, PredNameS) :-
    autodoc_message(error, "Illegal predicate name ~s in code inclusion command",
        [PredNameS]).

% TODO: incomplete parsing
predname_g(FunctorS, ArityS) -->
    all_chars(FA),
    { append(FunctorS, "/"||ArityS, FA) -> true }.
%       all_chars(FunctorS),
%       "/",
%       all_chars(ArityS).

% Parse text with balanced brances (assumes "{" has been read)
% Braces can be escaped with cmdchar/1
balanced_braces(1, []) -->
    "}",
    !.
balanced_braces(N, [C, C|Rest]) --> { cmdchar(C) },
    [C, C],
    !,
    balanced_braces(N, Rest).
balanced_braces(N, [C, 0'{|Rest]) --> { cmdchar(C) },
    [C], "{",
    !,
    balanced_braces(N, Rest).
balanced_braces(N, [C, 0'}|Rest]) --> { cmdchar(C) },
    [C], "}",
    !,
    balanced_braces(N, Rest).
balanced_braces(N, [0'{|Rest]) -->
    "{",
    !,
    {N1 is N+1},
    balanced_braces(N1, Rest).
balanced_braces(N, [0'}|Rest]) -->
    "}",
    !,
    {N1 is N-1},
    balanced_braces(N1, Rest).
balanced_braces(N, [X|Rest]) -->
    [X],
    balanced_braces(N, Rest).

% Like balanced_braces//2, but only @ escapes: @{, @} and @@ (which
% unescape_code/2 turns into {, } and @)
code_braces(1, []) -->
    "}",
    !.
code_braces(N, [0'@, C|Rest]) -->
    "@", [C], { C = 0'@ ; C = 0'{ ; C = 0'} },
    !,
    code_braces(N, Rest).
code_braces(N, [0'{|Rest]) -->
    "{",
    !,
    { N1 is N+1 },
    code_braces(N1, Rest).
code_braces(N, [0'}|Rest]) -->
    "}",
    !,
    { N1 is N-1 },
    code_braces(N1, Rest).
code_braces(N, [X|Rest]) -->
    [X],
    code_braces(N, Rest).

%% ---------------------------------------------------------------------------

% (`C` is the character it was written with, \ or @, for the messages)
handle_command(Command, C, DocSt, Verb, NewCommand):-
    functor(Command, Cmd, A),
    functor(BT, Cmd, A),
    ( cmd_type(BT) ->
        Command =.. [_|Xs],
        BT =.. [_|Ts],
        parse_cmd_args(Ts, Xs, DocSt, Ys),
        B1 =.. [Cmd|Ys],
        ( accent_cmd(B1), \+ Ys = [[_]] ->
            written_cmd(C, Cmd, W),
            ( Ys = [[]] -> % (e.g., \= in prose, read as @={})
                cmdchar_written(C, H),
                NewCommand = err(parse_error(accent_empty, [W, H]))
            ; Ys = [Arg],
              NewCommand = err(parse_error(accent, [W, W, Arg]))
            )
        ; handle_incl_command(B1, DocSt, Verb, NewCommand)
        )
    ; Command =.. [CommandName,Body],
      written_cmd(C, CommandName, W0),
      ( Body = [] -> W = W0 ; append(W0, "{"||Body, W1), append(W1, "}", W) ),
      cmdchar_written(C, H),
      NewCommand = err(parse_error(unrecognizedcmd, [W, H]))
    ),
    !.
handle_command(Struct, C, _DocSt, _Verb, R) :-
    functor(Struct, F, _),
    written_cmd(C, F, W),
    R = err(parse_error(handle, [W])).

written_cmd(C, Cmd, [C|Cs]) :- atom_codes(Cmd, Cs).

% How the character that starts commands is written as text
cmdchar_written(0'\\, "a backslash is written \\\\").
cmdchar_written(0'@, "an @ is written @@").

unescape_code([], []).
unescape_code([0'@, C|Cs], [C|Ds]) :- ( C = 0'@ ; C = 0'{ ; C = 0'} ), !,
    unescape_code(Cs, Ds).
unescape_code([C|Cs], [C|Ds]) :-
    unescape_code(Cs, Ds).

parse_cmd_args([], [], _, []).
parse_cmd_args([T|Ts], [X|Xs], DocSt, [Y|Ys]) :-
    ( T = d -> parse_docstring__1(DocSt, noverb, X, Y) % (reported as the command, see get_token//3)
    ; T = p -> parse_predname(F, A, X), Y = F/A
    ; T = s -> Y = X
    ; fail % unknown type
    ),
    parse_cmd_args(Ts, Xs, DocSt, Ys).

% First handle commands that include more text to be parsed. Otherwise
% leave code command unchanged.
% In the code of @codeblock, @@, @{ and @} stand for @, { and } (e.g.,
% braces that are not balanced); nothing else is interpreted.
handle_incl_command(codeblock(Lang, Attr, Code0), _DocSt, _Verb, R) :- !,
    unescape_code(Code0, Code),
    R = codeblock(Lang, Attr, Code).
handle_incl_command(include(FileS), DocSt, Verb, RContent) :- !,
    atom_codes(RelFile, FileS),
    handle_incl_file(include, RelFile, DocSt, Verb, RContent).
handle_incl_command(includecode(FileS), DocSt, _Verb, RContent) :- !,
    atom_codes(RelFile, FileS),
    handle_incl_file(includeverbatim, RelFile, DocSt, plain, RContent0),
    build_env('verbatim', [RContent0], RContent).
handle_incl_command(includecode(Lang,FileS), DocSt, Verb, RContent) :- !,
    handle_incl_command(includecode(Lang,"",FileS), DocSt, Verb, RContent).
handle_incl_command(includecode(Lang,Attr,FileS), DocSt, _Verb, RContent) :- !,
    atom_codes(RelFile, FileS),
    handle_incl_file(includeverbatim, RelFile, DocSt, plain, RContent0),
    ( RContent0 = string_esc(Text) ->
        runnable_include_attr(Lang, Attr, FileS, Attr1),
        RContent = codeblock(Lang, Attr1, Text)
    ; RContent = RContent0 % err(_)
    ).
handle_incl_command(includeverbatim(FileS), DocSt, _Verb, RContent) :- !, % TODO: deprecate (at least direct usage)
    atom_codes(RelFile, FileS),
    handle_incl_file(includeverbatim, RelFile, DocSt, plain, RContent).
% TODO: Treat this command here or in autodoc? --JF
%       It adds a dependency to clause_read.
handle_incl_command(includefact(Pred), DocSt, _Verb, RContent) :-
    Pred = Functor/Arity,
    !,
    ( Functor \== 0,
      functor(Pattern, Functor, Arity),
      clause_read(_, Pattern, true, _, _, _, _) ->
        autodoc_message(verbose, "-> Including fact ~w in documentation string", [Functor]),
        ( Arity = 1 -> true
        ; send_signal(parse_error(aritynot1, []))
        ),
        arg(1, Pattern, Content),
        ( is_string(Content) -> 
            % TODO: here type is not 'normal' but 'verb'
            escape_string(normal, Content, DocSt, NContent),
            build_env('verbatim', [raw_string(NContent)], RContent)
        ; RContent = err(parse_error(notstring, []))
        )
    ; RContent = err(parse_error(tryinclude, [Pred]))
    ).
handle_incl_command(includedef(Pred), DocSt, _Verb, RContent) :-
    Pred = Functor/Arity,
    !,
    ( portray_to_string(Functor, Arity, Content) ->
        autodoc_message(verbose, "-> Including code for ~w in documentation string", 
                        [Functor/Arity]),
        % TODO: here type is not 'normal' but 'verb'
        escape_string(normal, Content, DocSt, NContent),
        build_env('verbatim', [raw_string(NContent)], RContent)
    ; RContent = err(parse_error(tryinclude, [Pred]))
    ).
%% Rest of commands
handle_incl_command(Struct, _DocSt, _Verb, XNewComm) :-
    XNewComm = Struct.

handle_incl_file(Mode, RelFile, DocSt, Verb, RContent) :-
    ( ( Mode = includeverbatim, % TODO: remove, add includecode instead?
        error_protect(find_doc_source(RelFile, File), fail)
      ; error_protect(find_file(RelFile, File), fail)
      ),
      read_file(File, Content) ->
        note_included_file(File), % (the document depends on it)
        autodoc_message(verbose, "-> Including file ~w in documentation string", [File]),
        incl_verb(DocSt, Verb, Verb2),
        intercept(parse_docstring__1(DocSt, Verb2, Content, RContent),
                  Signal, fix_signal(Signal)),
        autodoc_message(verbose, "Done including file ~w in documentation string", [File])
    ; RContent = err(parse_error(cannot_read, [RelFile]))
    ).

% TODO: See includefact above --JF
:- use_module(library(assertions/assrt_lib), [clause_read/7]).

% TODO: share
is_string([]).
is_string([X|Xs]) :- integer(X), is_string(Xs).

% ---------------------------------------------------------------------------
% Auxiliary predicate to output to string
% TODO: Find a better way to implement it

:- use_module(library(pretty_print), [pretty_print/3]).
:- use_module(library(vndict), [complete_dict/3, varnamesl2dict/2]).
:- use_module(library(io_port_reify), [io_once_port_reify/3]).
:- use_module(library(port_reify), [port_call/1]).
:- use_module(engine(runtime_control), [current_prolog_flag/2, set_prolog_flag/2]). % TODO: find a better solution?

portray_to_string(Functor, Arity, Content) :-
    Functor \== 0,
    functor(TmpPattern, Functor, Arity),
    clause_read(_, TmpPattern, _, _, _, _, _),
    !,
    io_once_port_reify(portray_to_string_(Functor, Arity), Port, Content),
    port_call(Port).

portray_to_string_(Functor, Arity) :-
    current_prolog_flag(write_strings, X),
    set_prolog_flag(write_strings, on),
    ( functor(Pattern, Functor, Arity),
      clause_read(_, Pattern, Body, Dict, _, _, _),
        Clause = clause(Pattern, Body),
        varnamesl2dict(Dict, ICiaoDict),
        complete_dict(ICiaoDict, Clause, CiaoDict),
        pretty_print(Clause, [nl(no)], CiaoDict),
        fail
    ; true
    ),
    set_prolog_flag(write_strings, X).

