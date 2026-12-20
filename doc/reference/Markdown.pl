:- use_package([assertions]).

:- doc(filetype, documentation).
% :- doc(filetype, part).

:- doc(title, "Documentation markdown language").

:- doc(author,"The Ciao Development Team").

:- doc(module,"

This section describes the @em{markdown}-flavor lightweight syntax for
writing documentation. @apl{LPdoc} supports combining both markup and
markdown syntax in the same document. Internally, all markdown syntax
is translated to the equivalent markup before processing.

@section{Syntax}

@subsection{Title, subtitle, and authors}

A @tt{.md} or @tt{.lpdoc} file, which has no @tt{:- doc(...)}
declarations, gives its title, subtitle, and authors on lines of their
own, usually at the beginning:

```
\\title An Introduction to Computational Logic
\\subtitle Course notes
\\subtitle_extra Fall term
\\author Ada Lovelace
\\author Charles Babbage
```

Each line does what the declaration of the same name does in a module
(@tt{:- doc(author, ...)}, etc.), filling the cover of the document
(the first slide of a slide deck) or the heading of a chapter. Note
that @tt{@@author@{}@em{name}@tt{@}} written in the text is not a
declaration, but a mention of an author.

@subsection{Sections}

Sections are marked with one or more `#` symbols at the beginning of
a line:

```
# Sections and subsections

Text for the section.

## Subsection

Text for the subsection.

### Subsubsection

Text for the subsubsection.
```

@subsection{Styling text}

Text surrounded by @tt{_} (or @tt{*}), @tt{__} (or @tt{**}) produces emphasized or bold text:
```
  Text can be _emphasized_ (*emphasized*) or __bold__ (**bold**).
```

produces the following results:

@begin{note}
Text can be _emphasized_ (*emphasized*) or __bold__ (**bold**).
@end{note}

Emphasis can be nested, either way round:
```
  *Aristotle **likes** cookies, and* **Plato *approves*, too**.
```

@begin{note}
*Aristotle **likes** cookies, and* **Plato *approves*, too**.
@end{note}

@subsection{Code in text}

Text between backquotes, as in `append/3`, is shown as code. Unlike
in other markdown dialects, it is not taken literally: @tt{\\\\} and
@tt{@@} begin commands in it, as everywhere else in the text, so that
a backslash or an @tt{@@} in code is written @tt{\\\\\\\\} or @tt{@@@@}
(and a brace @tt{@@@{} or @tt{@@@}}):

```
`X \\\\== Y` and `user@@host`
```

produces:

@begin{note}
`X \\\\== Y` and `user@@host`
@end{note}

Otherwise LPdoc warns about the command that it reads instead, e.g.,
@tt{Unrecognized command \\\\+ (ignored); a backslash is written \\\\\\\\}.

@subsection{Paragraphs}

Paragraph breaks are introduced by blank lines, as follows:
```
Begin of
a paragraph.
This paragraph ends here.

Begin of a new paragraph.
This paragraph ends here.

The last new paragraph. This paragraph ends here.
```

which produce the following results:

@begin{note}
Begin of
a paragraph.
This paragraph ends here.

Begin of a new paragraph.
This paragraph ends here.

The last new paragraph. This paragraph ends here.
@end{note}

@subsection{Dashes and rules}

@tt{--} produces an en-dash and @tt{---} an em-dash. A sequence of
more than three @tt{-} is also treated as an em-dash.  A single
@tt{-}, as in a hyphenated word, is left as is.  Can be escaped
(@tt{@@-})

```
An en--dash, an em---dash, and a plain, hyphenated well-known word.
Escaped: @-@-@- stays three literal hyphens.
```

@begin{note}
An en--dash, an em---dash, and a plain, hyphenated well-known word.
Escaped: @-@-@- stays three literal hyphens.
@end{note}

A line on its own made up of three or more @tt{-} or @tt{*} characters
(and nothing else) is a horizontal rule:

```
Above the rule.

---

Below the rule.
```

@begin{note}
Above the rule.

---

Below the rule.
@end{note}

@subsection{Quotations}

Lines beginning with @tt{>} are set as a quotation. Consecutive lines
belong to the same quotation and flow together, as in a paragraph; a
line holding just @tt{>} separates paragraphs within it, while an
empty line ends the quotation (so that another one can follow):

```
> Aristotle likes cookies, and
> Plato is a friend of anyone who likes cookies
>
> implies that Plato is a friend of Aristotle.
```

produces the following result:

@begin{note}
> Aristotle likes cookies, and
> Plato is a friend of anyone who likes cookies
>
> implies that Plato is a friend of Aristotle.
@end{note}

A @tt{>} that is not meant to begin a quotation can be escaped as
@tt{@@>}. Lines inside code blocks are of course left alone.

@subsection{Tables}

A line beginning with @tt{|} is a table row, whose cells are separated
by @tt{|}; a trailing @tt{|} is optional. A row made up of dashes,
such as @tt{|---|---|}, is a separator row: it turns the row above it
into the header of the table, and sets the alignment of each column,
written @tt{:---} for left, @tt{:---:} for centered and @tt{---:} for
right:

```
| Name  | Age | Score |
|-------|:---:|------:|
| Alice | 30  | 95    |
| Bob   | 25  | 88    |
```

produces the following result:

@begin{note}
| Name  | Age | Score |
|-------|:---:|------:|
| Alice | 30  | 95    |
| Bob   | 25  | 88    |
@end{note}

Only the html back-end renders the alignment: texinfo and man have no
notion of column width or alignment, and set every cell flush left.

The cells hold markdown of their own. A literal @tt{|} inside a cell
is written with a backslash before it, as in the last row below:

```
| Who   | Note                |
|-------|---------------------|
| Alice | **bold** and `code` |
| Bob   | a \\| inside a cell   |
```

@begin{note}
| Who   | Note                |
|-------|---------------------|
| Alice | **bold** and `code` |
| Bob   | a \\| inside a cell   |
@end{note}

The separator row can be left out, in which case the table has no
header row and all columns are left-aligned. A row may also have more
or fewer cells than the header; the cells are used as written, and no
attempt is made to pad the row.

@subsection{Lists}

Lists are composed of lines beginning with @tt{-} items, which can be
nested:

```
  - item 1
    - subitem 1-1
    - subitem 1-2
      - subitem 1-2-1
    - subitem 1-3
  - item 2
    - subitem 2-1
  - item 3
```

produces the following result:

@begin{note}
  - item 1
    - subitem 1-1
    - subitem 1-2
      - subitem 1-2-1
    - subitem 1-3
  - item 2
    - subitem 2-1
  - item 3
@end{note}

Additionally you can write *enumerated lists*:

```
Enumerated list with automatic numbering:
  -# First
  -# Second
  -# Third

Enumerated list with explicit numbering:
  1. First
  2. Second
  3. Third

Enumerated list with non-consecutive explicit numbering:
  2. First
  4. Second
  6. Third

Enumerated list mixing all above:

 2. First
 4. Second
 -# Third
 -# Fourth
 10. Fifth
 -# Sixth
```

producing:

@begin{note}
Enumerated list with automatic numbering:
  -# First
  -# Second
  -# Third

Enumerated list with explicit numbering:
  1. First
  2. Second
  3. Third

Enumerated list with non-consecutive explicit numbering:
  2. First
  4. Second
  6. Third

Enumerated list mixing all above:

 2. First
 4. Second
 -# Third
 -# Fourth
 10. Fifth
 -# Sixth
@end{note}

Numbered items and the other kinds do not mix: where items change from
one to the other, a list ends and a new one starts, also when there is
no empty line between them.

The dot after the number must be followed by a space: a line that
starts with, e.g., `1.5` is text.

Description lists are used to describe some denoted elements:

```
  - opt :: First
  - foo :: Second
  - bar :: Third
```

which produces:

@begin{note}
  - opt :: First
  - foo :: Second
  - bar :: Third
@end{note}

Description lists may contain richer elements as items:

``` 
  - `atom` :: an atom.
  - `append/3` :: a predicate or functor name.
  - `f(X0,...,Xn)` :: some term with variables `X0`, ..., `Xn`.
  - `X` :: a variable.
  - $x^2$ :: some math.
  - $\\bigwedge_j f_j(x_0, \\ldots, x_n)$ :: some complex math.
``` 

which produces:

@begin{note}
  - `atom` :: an atom.
  - `append/3` :: a predicate or functor name.
  - `f(X0,...,Xn)` :: some term with variables `X0`, ..., `Xn`.
  - `X` :: a variable.
  - $x^2$ :: some math.
  - $\\bigwedge_j f_j(x_0, \\ldots, x_n)$ :: some complex math.
@end{note}

An item can also have a label of its own in square brackets, which
replaces its bullet, as LaTeX's `\\\\item[`@em{label}`]` does. The
label is set flush right against the text, which lines up with that
of the other items, and a long label sticks out to the left:

```
  - We know that $x > 0$,
  - [→] and therefore $x^2 > 0$.
  - [**Note:**] the label may have markup.
  - [] an empty label leaves no bullet.
```

which produces:

@begin{note}
  - We know that $x > 0$,
  - [→] and therefore $x^2 > 0$.
  - [**Note:**] the label may have markup.
  - [] an empty label leaves no bullet.
@end{note}

An item that begins with a link (@tt{- [}@em{text}@tt{](}@em{url}@tt{)
...}, see below) is an ordinary one. In the markup this is
@tt{@@itemlabel@{}@em{label}@tt{@}}.

@subsubsection{Links (markdown style)}

You can write links in markdown style:

```
A link to \\href{https://ciao-lang.org} showing its URL.

A link to [Ciao](https://ciao-lang.org) hiding its URL.

A link to [The **Ciao** System](https://ciao-lang.org) hiding its URL
with a complex string.
```

which produces:

@begin{note}
A link to \\href{https://ciao-lang.org} showing its URL.

A link to [Ciao](https://ciao-lang.org) hiding its URL.

A link to [The **Ciao** System](https://ciao-lang.org) hiding its URL
with a complex string.
@end{note}

Org-mode style links are also suppored:

```
A link to [[https://ciao-lang.org]] showing its URL.

A link to [[https://ciao-lang.org][Ciao]] hiding its URL.

A link to [[https://ciao-lang.org][The **Ciao** System]] hiding its URL
with a complex string.
```

@begin{note}
A link to [[https://ciao-lang.org]] showing its URL.

A link to [[https://ciao-lang.org][Ciao]] hiding its URL.

A link to [[https://ciao-lang.org][The **Ciao** System]] hiding its URL
with a complex string.
@end{note}

@subsubsection{Code spans and code blocks}

In addition to the @tt{\\@tt\\{\\}} markup environments, code spans
are supported, introduced with a single backtick, as follows:

```
This is a predicate name `append/3`, a variable name `X`, an
atom name `foo`, a quoted atom name `'foo'`.
```

producing:

@begin{note}
This is a predicate name `append/3`, a variable name `X`, an
atom name `foo`, a quoted atom name `'foo'`.
@end{note}

Blocks of code are marked with triple backticks (you may use `~~~` to
escape @tt{```}, if your code contains that sequence of backtick
characters):

```
Text that is 4-char indented is recognized as code:

    list([]).
    list([X|Xs]) :- list(Xs)

```

which produces:

@begin{note}
Text that is 4-char indented is recognized as code:

    list([]).
    list([X|Xs]) :- list(Xs)
@end{note}

Code blocks also support an (optional) language specifier to enable
syntax coloring and other special features, like @index{runnable} code
blocks (see @ref{Including Editable and Runnable Examples}):

~~~
```ciao
list([]).
list([X|Xs]) :- list(Xs)
```
~~~

which produces:

```ciao
list([]).
list([X|Xs]) :- list(Xs)
```

A code block can also be written as an environment, which is
convenient for pasting code into a document, since nothing in it has
to be changed:

```
\\begin{codeblock}{ciao}
list([]).
list([X|Xs]) :- list(Xs)
\\end{codeblock}
```

The language and the attributes are given, if needed, in braces on the
line of @tt{\\\\begin@{codeblock@}} (e.g.,
@tt{\\\\begin@{codeblock@}@{ciao@}@{runnable@}}), as after the
backticks of a fence. The code ends at the first line that holds
@tt{\\\\end@{codeblock@}}, so code that contains such a line has to be
in a fence instead. As for the other commands, @tt{@@} can be used
instead of @tt{\\\\}: @tt{@@begin@{codeblock@}} ...
@tt{@@end@{codeblock@}}, which avoids doubling the backslashes in a
Prolog string.
").
