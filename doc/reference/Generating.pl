
:- use_package([assertions]).

:- doc(filetype, documentation).

:- doc(title,"Generating and accessing manuals").

:- doc(author,"Manuel Hermenegildo").
:- doc(author,"Jose F. Morales").

:- doc(module,"

@cindex{generating manuals}
@cindex{manuals generating}

This section describes how to generate a manual (semi-)automatically
from a set of source files using @apl{lpdoc} and how to access it. See
@ref{Writing documentation} for details about writing proper
@apl{lpdoc} documentation.

@section{Basic usage}

@apl{lpdoc} can be used directly from the command line, the supported
IDEs (@apl{Emacs}, @apl{VSC}, the @apl{playground}, etc.), or from
@concept{bundle} manifest files.

The following describes the basic command-line usage and the main
command line options available when invoking @apl{lpdoc}. The basic
usage is:

@begin{verbatim}
lpdoc [Options] Input
@end{verbatim}

where @tt{Input} is the input file (a module or a @index{documentation
configuration} file), and (optional) options specifying the selected
target format (@tt{-t Format}, as described in @pred{docformat/1}),
generation options @tt{--Name=Value} as well as options to view or
clean the generated documentation files.

Use @tt{lpdoc --help}, @ref{Documentation configuration options} and
@ref{Admissible values for the documentation configuration options},
or @lib{doccfg} for a complete list of the available command line and
configuration file options.

@subsection{Setting options in the command line}

@cindex{command line options}
@cindex{options, in the command line}

Everything that a @index{documentation configuration} file can set (see
@ref{Documentation configuration options}) can also be given in the
command line, as @tt{--}@em{Name}@tt{=}@em{Value}. For example:

@begin{verbatim}
lpdoc -t html --allow_markdown=no --output_dir=/tmp/doc SETTINGS.pl
@end{verbatim}

A setting given in the command line replaces @em{all} the values that
the configuration file gives it; repeating the option adds another
value, which is what the settings that take more than one value
(@pred{filepath/1}, @pred{index/1}, @pred{docformat/1}, ...) need. A
@tt{-} in @em{Name} is read as an underscore, so that
@tt{--warning-level} and @tt{--warning_level} are the same option.

A name that is not a setting is reported as an error, and so is a value
that is not one of those that its setting admits.

Running @tt{lpdoc -h} lists the settings, each with the values that it
admits, together with the rest of the command line options.

@subsection{Generating manuals}

Manuals can be generated from a single module, in which case no
configuration file is needed. More complex documentation can be
generated from a collection of modules, which are then specified in a
@index{documentation configuration} file (generally @tt{SETTINGS.pl}
as described in @ref{Writing documentation}). This file defines how
the documentation is structured, as well as options for its
generation. For example, executing from the @em{command line}:

@begin{verbatim}
lpdoc file.pl
@end{verbatim}

@noindent generates the documentation for @tt{file.pl} in the default
format (@tt{HTML} for single modules or the default formats specified
in @pred{docformat/1} for complex manuals), while the command:

@begin{verbatim}
lpdoc -t pdf file.pl
@end{verbatim}

@noindent generates a PDF manual. The input file can be in several
formats including source @tt{.pl} files and files containing only
markup and/or markdown (@tt{.lpdoc} and @tt{.md} files).  The manuals
generated will generally be written in the same directory as the input
file, and they will have the same name but with the format as
extension (i.e., in the example above it would be @tt{file.pdf}). See
the @pred{output_dir/1} and @pred{output_name/1} options to change the
location or name of the output).

To enable incremental documentation generation, @apl{lpdoc} maintains
intermediate files in a directory named @tt{file.cachedoc/}. The
errors, warnings, and notes reported while generating a part of the
document are kept there too, and reported again on later runs for as
long as that part is up to date and thus not generated again (unless
the @pred{pending_messages/1} setting is @tt{no}). See
@ref{Cleaning up documentation} for cleanup commands to remove both
the intermediate and target files.

@cindex{Emacs, generating manuals from}
@cindex{manuals, generating from Emacs}
@cindex{Ciao} 
@cindex{Prolog, Ciao} 
@cindex{Emacs, LPdoc mode} 
@noindent
@comment{Generating a manual from the Ciao Emacs mode:}

@noindent If you use the @apl{Emacs} editor (highly recommended in all
circumstances), then the simplest way to quickly generate a manual is
by doing it from the @concept{Ciao Emacs mode} (this mode comes with
the Ciao distribution and is automatically installed with Ciao). The
Ciao Emacs mode provides menu- and keyboard-binding driven facilities
for generating a standalone document with the documentation
corresponding to the file in the buffer being visited by Emacs.  This
is specially useful while modifying the source of a file, in order to
check the output that will be produced when incorporating this file
into a larger document.

@cindex{VSC, generating manuals from}
@cindex{manuals, generating from VSC}
@cindex{Playground, generating manuals from}
@cindex{manuals, generating from the Playground}
@comment{Generating manuals from other IDEs and from bundles:}

@noindent As mentioned before, you can generate manuals easily also
from the other supported IDEs such as @apl{VSC}, the
@apl{playground}, etc. which all have buttons and menus for the task.
@concept{Bundle}s can also be configured through their manifest files
to generate manuals automatically from builder commands (@tt{ciao
build --docs}), see the documentation on @lib{bundles} in the Ciao
reference manual.


@subsection{Cleaning up documentation}

@apl{lpdoc} can also remove what it generated, with the following
options:

@begin{itemize}

@item @tt{--clean}: deletes everything generated for the manual: the
final outputs (the @tt{.pdf}, @tt{.info}, @tt{.html}, etc. files), the
@tt{.texi} file, and the auxiliary files.

@item @tt{--auxclean}: deletes only the auxiliary files, those kept for
incremental builds (the @tt{.cachedoc} directory, the @tt{.refs} index
and the @tt{.texi} file), and leaves the final outputs.

@end{itemize}

Both remove only the files of the manual, all named after its output
name, so each of several manuals generated in the same directory can
be cleaned separately. A website (a custom HTML layout) owns its
output directory, whose pages are named after their modules: for it
they remove every generated file there.

@section{Accessing manuals} 

Once generated, the documentation can be viewed by opening the target
output with an appriopriate viewer (e.g., Web browser for
@tt{file.html/index.html}, PDF viewer for @tt{file.pdf}, etc.). For
convenience @apl{lpdoc} provides a generic view command:

@begin{verbatim}
lpdoc -t Format --view file.pl
@end{verbatim}

which will open a default viewer application for the specified format
and file.

@begin{note}
For HTML documentation (specially when it is part of
@concept{bundle}s) we encourage the use of the @apl{ciao-serve}
command, which starts a local HTTP server and provides access to
dynamic documentation parts (such as search, and advanced index
options).
@end{note} 

The directory of an HTML manual also has an @tt{index.json} file,
which contains an index for everything the manual defines (predicates,
properties, regular types, declarations, libraries, etc.), which is
then used by some of the tools that complete names or show help, such
as the @apl{playground} (others like, e.g., Emacs use the info
indices). 

An @tt{html} page has a navigation bar at its top, with the menu
button, which hides the sidebar so that the text takes the whole width
(a choice kept for the next pages), the theme and slides buttons (see
below), and the arrows to the
previous and next pages, whose tooltips name them. In a document of
one page, such as a @tt{.md} file, the arrows move instead through its
sections. The bar stays at the top of the window as the page scrolls,
and fades away from the top of the page, coming back when the pointer
is near it or the page is scrolled up. The sidebar lists the sections
of the page and marks the one being read; when the list is too long,
it shows only the subsections of that section, and the mark before
each of the others opens or closes its own.

The theme button of the navigation bar of an @tt{html} page chooses a
light or a dark theme, or that of the system (the default), and the
choice is kept for the next pages and visits. A link can also give the
theme of the page it opens, adding @tt{?theme=light}, @tt{dark} or
@tt{system} to its address (before any @tt{#}), as in
@tt{file.html?theme=dark}: it is then used for that page and the next
ones opened in the same tab of the browser, until another one is
chosen with the button, without changing the theme the reader chose
with it. The same works for the @apl{playground}.

@subsection{Accessing info manuals} 

Generated @tt{.info} files are meant to be viewed by the @apl{Emacs}
editor or by the standalone @apl{info} application, both publicly
available from the GNU project sites. To view the a generated
@apl{info} file from @apl{Emacs} manually (i.e., before it is
installed in a common area), type @tt{C-u M-x info}. This will prompt
for an info file name. @cindex{Emacs, accessing info files} Input the
name of the info file generated by @apl{lpdoc} (@tt{main}@tt{.info})
and @apl{Emacs} will open the manual in info mode.

Automatic, direct on-line access to the information contained in the
info file (e.g., going automatically to predicate descriptions by
clicking on predicate names in programs in an @apl{Emacs} buffer) can
be easily implemented via existing @tt{.el} packages such as
@tt{info-look}, written by Ralph Schleicher
(@email{rs@@ralph-schleicher.de}). Support for this package can be
found in @file{info-look-ciao.el}

@subsection{Accessing man manuals} 

The @apl{Unix} @apl{man} format manuals generated by @apl{lpdoc}
(e.g., @tt{mymanual.manl}) can be viewed using the @apl{Unix}
@apl{man} command, giving it the file, as in @tt{man
./mymanual.manl}. In order for @apl{man} to be able to locate a
manual by its name (@tt{man mymanual}), it should be copied to the
subdirectory for section @tt{l} (@tt{manl}) of one of the main man
directories, with the section as suffix, i.e., as
@tt{/usr/local/share/man/manl/mymanual.l} (the main directory being
@tt{/usr/local/share/man} in this case). As usual, any directory can
be used as a main man directory, provided it is included in the
environment variable @tt{MANPATH}. The manuals of an installed Ciao
system are placed in this way under @tt{share/man} in the
installation prefix, and those of a Ciao system used where it was
built under its @tt{build/doc} directory, which @tt{ciao-env} adds
to @tt{MANPATH}.

@subsection{Accessing Active Logic Documents} 

@cindex{Active Logic Documents}

Active Logic Documents (ALDs) are standard @apl{lpdoc} documents that
contain runnable examples and queries within them.  These examples and
queries run directly in the browser without requiring any
installation, which greatly facilitates the sharing of ALDs without
external dependiencies.  The @tt{.html} pages for source files
containing such code are generated with @apl{lpdoc} in the standard
way, and they can be viewed in the same way, i.e.:

@begin{verbatim}
lpdoc file.pl
@end{verbatim}

or 

@begin{verbatim}
lpdoc file.md
@end{verbatim}

and 

@begin{verbatim}
lpdoc --view file.md
lpdoc --view file.pl
@end{verbatim}

The @tt{examples} directory of the @apl{lpdoc} distribution has some
to start from, also in the menu of examples of the @apl{playground}:
@tt{min_ald.md}, a minimal one, @tt{puzzle_ald.md}, an exercise, and
@tt{slides_fairsr.md}, a slide presentation. How to write their
runnable code is described in @ref{Including Editable and Runnable
Examples}. While a page with runnable code loads the playground, a
faint box at its bottom left says so if it takes a while.

@subsection{Viewing documents as slides}

@cindex{slide mode}
@cindex{slides, keys}

The @tt{html} pages of a document can also be shown as @index{slides}
(slide mode). In this mode each section is presented as a separate
slide, and the cover, with the title, is the first one. The slide
button of the navigation bar enters this @em{slide mode}, and a
document that contains an @tt{@@slides} command in it opens in slide
mode. In slide mode these keys are used:

@begin{description}

@item{@key{Right arrow}, @key{Space} or @key{N}} go forward: to the
  next step of the slide (see @tt{@@pause} and the overlay commands),
  or to the next slide once the whole of this one is shown.

@item{@key{Left arrow} or @key{P}} go back: to the previous step, or
  to the previous slide, which is then shown in full.

@item{@key{,} (or @key{<})} goes to the first slide, and @key{.} (or
  @key{>}) to the last one.

@item{@key{Esc}} leaves slide mode.

@end{description}

With @key{Alt}, @key{Ctrl} or @key{Cmd} held down the keys are left
to the browser, and while the cursor is in a runnable cell (its editor
or its toplevel) they go to the cell: click on the slide, outside the
cells, to use them for the slides again.

Each slide is scaled to fit the window, as a page in a PDF viewer,
and centered in it on black. Slides are 16:10 (width to height),
unless the document gives them another shape, as in
@tt{@@slides@{4:3@}}. A slide with more than fits in it can be
scrolled: its title stays at the top and the bottom of the slide at
the bottom, and the rest passes under them.

The number of the slide on screen and the total are shown in its
bottom corner, counting the cover as 1, so that a slide can be found
in a PDF of the same deck. The URL then ends in @tt{#page=}@em{N}: a reload
comes back to the same slide, and a link that ends in
@tt{#page=}@em{N} opens the document in slide mode at slide
@em{N}. In slide mode, a link to a section shows the slide that holds
it.
").
