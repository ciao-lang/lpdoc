:- module('autodoc_doctree.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for doctree operations").

:- doc(module, "Regression tests for @pred{doctree_to_rawtext/3}, and
   tests for @pred{doctree_no_font_sizes/2}.

   Raw text is what a doctree becomes when it has to be reduced to a
   plain string: section labels and anchors, and index keys. Commands
   with no clause there used to reach a catch-all that throws
   @tt{domain_error/1}, and since nothing catches it the whole run
   died with no document and no line number. That made most ordinary
   markup unusable in a section title.").

:- use_module(lpdoc(autodoc_doctree),
    [doctree_to_rawtext/3, doctree_no_font_sizes/2, overlay_steps/2,
     slide_ratio/3, doctree_translate_and_write/3]).
:- use_module(lpdoc(autodoc_state), [docst_new_no_src/4]).
:- use_module(engine(stream_basic), [open_buf_write/1, buf_stream_contents/2, close/1]).
:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------

:- pred rawtext(Doctree, Text) # "@var{Text} is @var{Doctree} reduced to
   raw text, as a section label would be.".

rawtext(Doctree, Text) :-
    docst_new_no_src(html, 'test', [], DocSt),
    doctree_to_rawtext(Doctree, DocSt, Text).

% ---------------------------------------------------------------------------
:- doc(section, "Commands that used to abort the run").

% @pred{f/2}, @cindex{...}, @concept{...}, @file{...}, @apl{...},
% @lib{...} and `name/arity' in markdown all become idx_env/5.
:- test rawtext(D, T) : (
       D = [string_esc("a "),
            idx_env(use, pred, localnum_label(_), [string_esc("f/2")],
                    [string_esc("f/2")]),
            string_esc(" b")]
   ) => (T = "a f/2 b") + not_fails
   # "An index entry contributes the text it displays.".

:- test rawtext(D, T) : (
       D = idx_env(use, cindex, localnum_label(_), [string_esc("k")], [])
   ) => (T = "") + not_fails
   # "An index-only entry displays nothing, and contributes nothing.".

:- test rawtext(D, T) : (
       D = [string_esc("x "), math("x^2"), string_esc(" y")]
   ) => (T = "x x^2 y") + not_fails
   # "Mathematics contributes its source, which cannot be typeset here.".

:- test rawtext(D, T) : (D = mathenv("x^2")) => (T = "x^2") + not_fails
   # "Likewise once rewritten into mathenv/1.".

:- test rawtext(D, T) : (
       D = idx_cite([cite_item(localnum_label(_), "knuth84")])
   ) => (T = "[knuth84]") + not_fails
   # "A citation contributes its key.".

:- test rawtext(D, T) : (
       D = idx_cite([cite_item(localnum_label(_), "a"),
                     cite_item(localnum_label(_), "b")])
   ) => (T = "[a,b]") + not_fails
   # "Several citations are separated by commas.".

:- test rawtext(D, T) : (D = key([string_esc("RET")])) => (T = "RET") + not_fails
   # "@key contributes its text.".

:- test rawtext(D, T) : (D = footnote([string_esc("n")])) => (T = "n") + not_fails
   # "@footnote contributes its text.".

:- test rawtext(D, T) : (
       D = [span("course", [string_esc("Computational Logic")]), br(""),
            string_esc("A course")]
   ) => (T = "Computational Logic A course") + not_fails
   # "@span contributes its text, without its class (it used to abort the
      run in a title).".

:- test rawtext(D, T) : (D = href("https://ciao-lang.org", [string_esc("Ciao")]))
   => (T = "Ciao") + not_fails
   # "A link with a text contributes the text, not the URL.".

:- test rawtext(D, T) : (D = email([string_esc("Ada")], [string_esc("ada@a.org")]))
   => (T = "Ada") + not_fails
   # "So does an email address with a text.".

:- test rawtext(D, T) : (D = [string_esc("a"), image("logo"), string_esc("b")])
   => (T = "ab") + not_fails
   # "A command with no text of its own, such as @image, contributes
      nothing.".

% ---------------------------------------------------------------------------
:- doc(section, "Commands that already worked").

:- test rawtext(D, T) : (D = string_esc("plain")) => (T = "plain") + not_fails
   # "Plain text.".

:- test rawtext(D, T) : (D = [bf([string_esc("b")]), em([string_esc("e")]),
                              tt([string_esc("t")]), var([string_esc("V")])])
   => (T = "betV") + not_fails
   # "Font commands contribute their argument.".

% ---------------------------------------------------------------------------
:- doc(section, "Font sizes").

:- pred no_font_sizes(Doctree, Doctree1) # "@var{Doctree1} is
   @var{Doctree} with the text of each font size in its place.".

no_font_sizes(Doctree, Doctree1) :-
    doctree_no_font_sizes(Doctree, Doctree1).

:- test rawtext(D, T) : (D = [string_esc("a "), 'Large'([string_esc("b")])])
   => (T = "a b") + not_fails
   # "A font size contributes its text.".

:- test no_font_sizes(D, R) : (
       D = [string_esc("a "), 'Large'([string_esc("b")]),
            bf([small([string_esc("c")])])]
   ) => (R = [string_esc("a "), [string_esc("b")], bf([[string_esc("c")]])])
   + not_fails
   # "Each font size is replaced by its text, also inside another command.".

:- test no_font_sizes(D, R) : (
       D = [string_esc("a"), br(""), raw("b")]
   ) => (R = [string_esc("a"), br(""), raw("b")]) + not_fails
   # "A doctree without font sizes is left as it is.".

% ---------------------------------------------------------------------------
:- doc(section, "Overlay specifications").

:- pred steps(Spec, Ranges) # "@var{Ranges} are the reveal steps of the
   overlay specification @var{Spec}.".

steps(Spec, Ranges) :- overlay_steps(Spec, Ranges).

:- test steps(S, R) : (S = "2") => (R = [r(2,2)]) + not_fails
   # "One step.".

:- test steps(S, R) : (S = "2-") => (R = [r(2,inf)]) + not_fails
   # "From a step on.".

:- test steps(S, R) : (S = "-3") => (R = [r(1,3)]) + not_fails
   # "Up to a step.".

:- test steps(S, R) : (S = "1, 3-4") => (R = [r(1,1), r(3,4)]) + not_fails
   # "Several (with spaces).".

:- test steps(S, R) : (S = "x2") + fails
   # "Not a specification.".

% ---------------------------------------------------------------------------
:- doc(section, "Slide ratios").

:- pred ratio(Spec, W, H) # "@var{W}:@var{H} is the slide ratio
   @var{Spec}.".

ratio(Spec, W, H) :- slide_ratio(Spec, W, H).

:- test ratio(S, W, H) : (S = "4:3") => (W = 4, H = 3) + not_fails
   # "A ratio.".

:- test ratio(S, W, H) : (S = " 16 : 9 ") => (W = 16, H = 9) + not_fails
   # "With blanks.".

:- test ratio(S, W, H) : (S = "1.85:1") => (W = 1.85, H = 1) + not_fails
   # "With decimals.".

:- test ratio(S, W, H) : (S = "4/3") + fails
   # "Not written with a colon.".

:- test ratio(S, W, H) : (S = "4:0") + fails
   # "A height of zero.".

:- test ratio(S, W, H) : (S = "xga") + fails
   # "Not a ratio.".

% ---------------------------------------------------------------------------
:- doc(section, "Runnable code blocks").

:- pred texinfo_text(Doctree, Text) # "@var{Text} is @var{Doctree}
   written in texinfo.".

texinfo_text(Doctree, Text) :-
    docst_new_no_src(texinfo, 'test', [], DocSt),
    open_buf_write(S),
    doctree_translate_and_write(Doctree, DocSt, S),
    buf_stream_contents(S, Text),
    close(S).

:- pred texinfo_has(Doctree, Str) # "@var{Doctree} written in texinfo
   contains @var{Str}.".

texinfo_has(Doctree, Str) :-
    texinfo_text(Doctree, Text),
    append(_, Rest, Text),
    append(Str, _, Rest),
    !.

:- test texinfo_has(D, S) : (
       D = codeblock("ciao", "runnable", "%! \\begin{focus}\nr(1).\n%! \\end{focus}\n"),
       S = "@smallexample \nr(1).\n@end smallexample"
   ) + (not_fails, timeout(60000))
   # "A runnable code block is written as the code it shows.".

:- test texinfo_has(D, S) : (
       D = codeblock("ciao_runnable", "", "r(1).\n"),
       S = "@smallexample \nr(1).\n@end smallexample"
   ) + (not_fails, timeout(60000))
   # "Also in the deprecated language: the rewriting ends.".

:- test texinfo_text(D, T) : (
       D = codeblock("ciao", "runnable", "%! \\begin{hide}\nr(1).\n%! \\end{hide}\n")
   ) => (T = "") + (not_fails, timeout(60000))
   # "A runnable code block that shows nothing is written as nothing, not
   even its link.".
