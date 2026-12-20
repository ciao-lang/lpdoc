:- module(comments,
    [
        %% doc/2,
        docstring/1,stringcommand/1,version_descriptor/1,
        filetype/1,stability_level/1
    ],
    [dcg,assertions,regtypes,fsyntax]).

:- use_module(library(strings), [string/3]).

:- doc(title,"Documentation mark-up language and doc declarations").

:- doc(author,"Manuel Hermenegildo").

:- doc(module,"Two documentation aids are defined herein:

   @begin{itemize} 

   @item @decl{doc/2} declarations and their many uses.  @comment{(and
   some related properties and data types)} These declarations are one
   of the two main means of enhancing the documentation of programs
   (the other being @lib{assertions}).  @decl{doc/2} declarations
   provide @index{textual comments} which are @em{complementary} to
   the formal statements present in @index{assertions}.  See the
   documentation for @decl{doc/2} below, which also contains examples
   of use. 

   @item The @concept{formatting commands} of the @index{mark-up
   language} used in the text strings inside both @decl{doc/2}
   declarations and in the comment field of assertions.  See
   @prop{docstring/1}, @prop{stringcommand/1}, etc. below.

   @end{itemize}

   @decl{doc/2} declarations can be used to document predicates and
   other parts of the program source in place of (or in combination
   with) the normal comments that are typically inserted in the code
   (and they are ignored by the compiler in the same way as classical
   comments).  However, they are much preferred to classical comments
   because they are more structured and they are machine-readable, and
   can thus also be used to generate printed or on-line documentation
   automatically, using the @apl{lpdoc} automatic documentation
   generator.

   Note that in addition to the more structured @decl{doc/2}
   declarations and mark-up language described here, these
   declarations can also be written in a @em{wiki}
   (@index{markdown}) style -- see @lib{doccomments} for details.

   ").

:- doc(usage,"It is not necessary to use this library in user
   programs.  The recommended procedure in order to make use of the
   @decl{doc/2} declarations that this library defines is to include
   instead the @lib{assertions} package, which provides 
   support for all assertion- and comment-related declarations, using
   one of the following declarations, as appropriate:

@begin{verbatim}
   :- module(...,...,[assertions]).
   :- use_package(assertions).
@end{verbatim}
   ").

% ----------------------------------------------------------------------------
% Comment-related definitions
% ----------------------------------------------------------------------------

% A definition to provide meta-information about 'doc' declarations. 
% TODO: Ideally, this should be written in the assertions
:- doc(hide,doc_id_type/3).
:- export(doc_id_type/3).
:- discontiguous(doc_id_type/3).
% Typing for each doc directive:
%   doc_id_type(Id, Type, ValueType)
% TODO: This should be part of comments.pl

% This forces documentation (otherwise, it stays undocumented!).
:- doc(doinclude,doc/2).

:- doc(doc/2,"This declaration provides one of the main means
   for adding @index{machine readable comments} to programs (the
   other one is adding @index{documentation strings} to assertions).").
:- impl_defined(doc/2).

doc_id_type(title, single, docstr). % warning, note (manpage)
:- decl doc(CommentType,TitleText) => =(title) * docstring

   # "Provides a @index{title} for the module, library, or
     application. When generating documentation automatically, the
     text in @var{TitleText} will be used appropriately (e.g., in the
     cover page as document title or as chapter title if part of a
     larger document). This will also be used as a brief description
     of the manual in on-line indices. There should be at most one of
     these declarations per module.

     A title left out of a stand-alone document (one that is not made
     of components) is not replaced by the file name in @tt{html}: the
     document is simply shown untitled, which is normally what is
     wanted for slides. The file name is still used to name the
     browser window, and, in the other back-ends, wherever the title
     is structural (the top node, the table of contents).

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(title,""Documentation-oriented assertions"").
@end{verbatim}
     ".

doc_id_type(subtitle, multiple, docstr). % ignore
:- decl doc(CommentType,SubtitleText) => =(subtitle) * docstring

   # "Provides a @index{subtitle}, an explanatory or alternate
     @index{title}. The subtitle will be displayed under the proper
     title.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(title,""Dr. Strangelove"").
:- doc(subtitle,""How I Learned to Stop Worrying and Love the Bomb"").
@end{verbatim}
     ".

doc_id_type(subtitle_extra, multiple, docstr). % ignore
:- decl doc(CommentType,SubtitleText) => =(subtitle_extra) * docstring

   # "Provides additional @index{subtitle} lines. This can be, e.g., an
     explanation of the application to add to the title, the address
     of the author(s) of the application, etc. When generating
     documentation automatically, the text in @var{SubtitleText} will
     be used accordingly. Several of these declarations can appear per
     module, which is useful for, e.g., multiple line addresses.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(subtitle_extra,""A Reference Manual"").
:- doc(subtitle_extra,""Technical Report 1/1.0"").
@end{verbatim}
     ".

% TODO: Refine types
% TODO: This could specify the logo of manual subparts/components.
doc_id_type(logo, single, term). % ignore
:- decl doc(CommentType,LogoName) => =(logo) * term

   # "The name of the logo image for the manual.".

doc_id_type(author, multiple, docstr). % warning
:- decl doc(CommentType,AuthorText) => =(author) * docstring

   # "Provides the @index{author}(s) of the module or application. If
     present, when generating documentation for the module
     automatically, the text in @var{AuthorText} will be placed in the
     corresponding chapter or front page. There can be more than one
     of these declarations per module. In order for @concept{author
     indexing} to work properly, please use one author declaration per
     author. If more explanation is needed (who did what when, etc.)
     use an acknowledgements comment.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(author,""Alan Robinson"").
@end{verbatim}
     ".

doc_id_type(address, multiple, docstr). % ignore
:- decl doc(CommentType,Text) => =(address) * docstring

   # "Provides the physical and electronic @index{address}, or any
     other contact information for the authors of the module or
     application.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(address,""Syracuse University"").
@end{verbatim}
     ".

doc_id_type(credits, multiple, docstr). % ignore
%
% % TODO: Undocumented since I am not sure if this is the best way to
% % do it. Maybe 'editors' is better.
%
% :- decl doc(CommentType,Text) => =(credits) * docstring
% 
%     # "Additional documentation that follows to the
%       authors. Contrary the @index{author} declaration, its text is not
%       indexed nor documented as author names.
%  
%       @begin{itemize}
%       @item @em{Example:}
%       @end{itemize}
%  @begin{verbatim}
%  :- doc(credits,""@em{Edited by:}"").
%  :- doc(credits,""Someone"").
%  @end{verbatim}
%       ".

doc_id_type(ack,      single, docstr). % ignore
:- decl doc(CommentType,AckText) => =(ack) * docstring

   # "Provides @index{acknowledgements} for the module. If present,
     when generating documentation for the module automatically, the
     text in @var{AckText} will be placed in the corresponding chapter
     or section. There can be only one of these declarations per
     module.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(ack,""Module was written by Alan, but others helped."").
@end{verbatim}
     ".

doc_id_type(stability,      single, term). % ignore
:- decl doc(CommentType,StabilityText) => =(stability) * stability_level

   # "Provides a @index{stability} level for the module. If present,
     when generating documentation for the module automatically, the
     level of stability of the module will be documented. There can be
     only one of these declarations per module. The second argument
     should be an atom, out of a number of predefined stability
     levels. The text included is predefined for each level.
     Alternatively, one of the admissible atoms can be used as the
     functor with a single argument, which contains the text to be
     included.

     @begin{itemize}
     @item @em{Examples:}
     @end{itemize}
@begin{verbatim}
:- doc(stability,devel).
:- doc(stability,alpha).
:- doc(stability,beta).
:- doc(stability,prod).
:- doc(stability,alpha(""My own comment on stability."")).
@end{verbatim}
     ".

doc_id_type(copyright, single, docstr). % ignore
:- decl doc(CommentType,CopyrightText) => =(copyright) * docstring

   # "Provides a @index{copyright} text. This normally appears
     somewhere towards the beginning of a printed manual. There should
     be at most one of these declarations per module.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(copyright,""Copyright @copyright{} 2001 FSF."").
@end{verbatim}
     ".

doc_id_type(summary,   single, docstr). % ignore,note
:- decl doc(CommentType,SummaryText) => =(summary) * docstring

   # "Provides a brief global explanation of the application or
     library. The text in @var{SummaryText} will be used as the
     @index{abstract} for the whole manual. There should be at most
     one of these declarations per module.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(summary,""This is a @@bf@{very@} important library."").
@end{verbatim}
     ".

%doc_id_type(module, single, docstr). % note
doc_id_type(module, multiple, docstr). % note % TODO: This allows splitting doc(module,...) (e.g., for using condcomp). Implement properly (preserve order of decls, etc.)
:- decl doc(CommentType,CommentText) => =(module) * docstring

   # "Provides the main comment text for the module or
     application. When generating documentation automatically, the
     text in @var{CommentText} will be used as the
     @index{introduction} or @index{main body} @cindex{module comment}
     of the corresponding chapter or manual. @var{CommentText} may use
     @bf{sections} if substructure is needed.

     More than one of these declarations may appear in a module. Their
     text is normally gathered, in order, into the introduction;
     however, in section mode (see the @tt{section} declaration) each
     one is left where it is written instead. Thus, the text of a
     section is written by placing a @tt{doc(module, ...)} after it.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(module,""This module is the @@lib@{comments@} library.""). 
@end{verbatim}
     ".

doc_id_type(appendix, single, docstr). % ignore
:- decl doc(CommentType,CommentText) => =(appendix) * docstring

   # "Provides additional comments text for a module or
     application. When generating documentation automatically, the
     text in @var{CommentText} will be used in one of the last
     sections or appendices @cindex{appendix} of the corresponding
     chapter or manual. There should be at most one of these
     declarations per module. @var{CommentText} may use @bf{subsections} if
     substructure is needed.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(appendix,""Other module functionality...""). 
@end{verbatim}
     ".

doc_id_type(usage, single, docstr). % ignore
:- decl doc(CommentType,CommentText) => =(usage) * docstring

   # "Provides a description of how the library should be
     loaded. Normally, this information is gathered automatically when
     generating documentation automatically. This declaration is meant
     for use when the module needs to be treated in some special way.
     There should be at most one of these declarations per module.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(usage,""Do not use: still in development!""). 
@end{verbatim}
     ".

doc_id_type(section, multiple, docstr). % dofail
:- decl doc(CommentType,Section) => =(section) * docstring

   # "Insert a @index{program section} with name
      @var{Section}. Sectioning commands allow a structured separation
      of the program into parts. The division is only for
      documentation purposes, so visibility and scope of definitions
      is not affected by sectioning commands.

     @bf{Section mode.} A file that declares any section is documented
     differently: its definitions are laid out @bf{in the order they
     are written} rather than in the order they are exported, and the
     declared sections are placed among them, so that the file can be
     documented as a connected, tutorial-like text instead of as a
     fixed report of its interface. Sections become the top level of
     the file's documentation, replacing the generated
     @tt{Documentation on exports} heading, and subsections nest under
     them as usual. Note that writing at least one section declaration
     is what triggers this mode, so adding a section declaration to a
     file also reorders everything in its documentation.

     Everything ahead of the first section, text and definitions
     alike, is a preamble and gets no heading of its own.

     Text is written with @tt{doc(module, ...)} as usual, and a module
     may include several of these. In section mode each one is left
     where it is written instead of being gathered at the top, so that
     a @tt{doc(module, ...)} placed after a section is text for that
     section.

     A definition is placed where the first thing written about it
     appears: its assertion, its first clause, its @tt{doc(pred(...))}
     comment or the @tt{doinclude} that asks for it, whichever comes
     first. A file brought in by @tt{:- include} is documented at the
     point where it is included, as though it had been written there.

     A section that contains no documented predicates or text is left
     out rather than printed as an empty heading, and a warning is
     issued. If a section is indeed meant to group code rather than
     documentation, and so expected to end up empty, begin its title
     with an @index{underscore} @tt{_}: the warning is then not
     issued. The underscore is a mark and not part of the title, and
     does not appear in the output.

     @bf{Placing the generated blocks.} @apl{lpdoc} writes some blocks
     of a module's documentation by itself, and normally puts them in
     a fixed order. Any of these blocks can instead be placed by hand,
     by writing the corresponding command within a documentation text:
     @tt{@@interface} (the usage and interface box), @tt{@@imports},
     @tt{@@toc}, @tt{@@appendix}, @tt{@@ack}, @tt{@@bugs} and
     @tt{@@changelog}. Each of these commands takes no argument and is
     written without braces. A block that a document does not place
     keeps the default position.

     Blocks placed this way do not include the heading @apl{lpdoc}
     would have normally given them. This allows giving them another
     title and placing them within text.  Placing the same block twice
     is not possible: only the first one is filled in.

     Blocks can also be left out altogether, at any of three levels:
     the @tt{no_interface}, @tt{no_imports}, @tt{no_toc},
     @tt{no_appendix}, @tt{no_ack}, @tt{no_bugs} and @tt{no_changelog}
     options, which go in @tt{doc_mainopts} or @tt{doc_compopts} of
     the @tt{doccfg} (or as command line options) and so can differ
     between the main file and the components; and the @tt{hide}
     declaration, which drops a block for the single file it appears
     in.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(section,""Main Steps of the Algorithm"").
@end{verbatim}
     ".

doc_id_type(subsection, multiple, docstr). % dofail
:- decl doc(CommentType,SubSection) => =(subsection) * docstring

   # "Insert a @index{program subsection} with name @var{SubSection}
     (see @index{program section} command for more details).

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(subsection,""Auxiliary Definitions"").
@end{verbatim}
     ".

doc_id_type(subsubsection, multiple, docstr). % dofail
:- decl doc(CommentType,SubSubSection) => =(subsubsection) * docstring

   # "Insert a @index{program subsubsection} with name
     @var{SubSubSection} (see @index{program section} command for more
     details).

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(subsubsection,""Auxiliary Definitions"").
@end{verbatim}

     A title beginning with @tt{_} marks a section that groups code
     rather than documentation --- typically internal predicates, which
     are not documented --- and which is therefore expected to end up
     with nothing in it. Such a section behaves in every way like any
     other, except that when nothing documented falls under it, it is
     left out without being reported:

@begin{verbatim}
:- doc(section,""_Parsing helpers"").
@end{verbatim}

     The same mark works wherever a section title is written, so in a
     documentation comment it is @tt{%! # _Parsing helpers}.
     ".

doc_id_type(pred(_), single, docstr). % dofail
:- decl doc(PredName,CommentText) => predname * docstring

   # "Provides an introductory comment for a given predicate,
     function, property, type, etc., denoted by @var{PredName}. When
     generating documentation for the module automatically, the text
     in @var{Text} will be used as the introduction of the
     corresponding predicate/function/... description. There should be
     at most one of these declarations per predicate, function,
     property, or type.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(doc/2,""This declaration provides one of the main 
   means for adding @@concept@{machine readable comments@} to 
   programs.""). 
@end{verbatim}
     ".

doc_id_type(bug, multiple, docstr). % ignore
:- decl doc(CommentType,CommentText) => =(bug) * docstring

   # "Documents a known @index{bug} or @index{planned improvement}
     in the module or application. Several of these declarations can
     appear per module. When generating documentation automatically,
     the text in the @var{Text} fields will be used as items in an
     itemized list of module or application bugs.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(bug,""Comment text still has to be written by user."").
@end{verbatim}
     ".

doc_id_type(version(_,_), single, docstr).
doc_id_type(version(_,_,_), single, docstr).
:- decl doc(Version,CommentText) => version_descriptor * docstring

   # "Provides a means for keeping a @index{log of
     changes}. @var{Version} contains the @index{version number} and
     date corresponding to the change and @var{CommentText} an
     explanation of the change. Several of these declarations can
     appear per module. When generating documentation automatically,
     the texts in the different @var{CommentText} fields typically
     appear as items in an itemized list of changes. The
     @concept{emacs Ciao mode} helps tracking version numbers by
     prompting for version comments when files are saved. This mode
     requires version comments to appear in reverse chronological
     order (i.e., the topmost comment should be the most recent
     one).

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(version(1*1+21,1998/04/18,15:05*01+'EST'), ""Added some
   missing comments.  (Manuel Hermenegildo)"").
@end{verbatim}
     ".

doc_id_type(version_maintenance, single, docstr).
:- decl doc(CommentType,VersionMaintenanceType) 
   => =(version_maintenance) * version_maintenance_type

   # "Defines the type of version maintenance that should be performed
   by the @apl{emacs} Ciao mode. 

   @begin{itemize}
   @item @em{Example:}
   @end{itemize}
@begin{verbatim}
:- doc(version_maintenance,dir('../version')).
@end{verbatim}

@comment{* This lower indentation is needed when mardown enabled:}

   Version control info is kept in directory @tt{../version}. See
   the definition of @pred{version_maintenance_type/1} for more
   information on the different version maintenance modes. See the
   documentation on the @index{emacs Ciao mode} in the Ciao manual
   for information on how to automatically insert version control
   @decl{doc/2} declarations in files.

   The version maintenance mode can also be set alternatively by
   inserting a comment such as:

@begin{verbatim}
%% Local Variables: 
%% mode: CIAO
%% update-version-comments: ""off""
%% End:
@end{verbatim}

   The lines above instruct emacs to put the buffer visiting the
   file in @concept{emacs Ciao mode} and to turn version
   maintenance off.  Setting the version maintenance mode in this
   way has the disadvantage that @apl{lpdoc} will not be aware of
   the type of version maintenance being performed (the lines above
   are comments for Prolog). However, this can be useful in fact
   for setting the @index{version maintenance mode for packages}
   and other files meant for inclusion in other files, since that
   way the settings will not affect the file in which the package
   is included.

".

doc_id_type(doinclude, multiple, term). % ignore
:- decl doc(CommentType,PredName) => =(doinclude) * predname

   # "This is a special case that is used to control which predicates
     are included in the documentation. Normally, only exported
     predicates are documented. A declaration @tt{:-
     doc(doinclude,}@var{PredName}@tt{).} forces documentation for
     predicate (or type, property, function, ...)  @var{PredName} to
     be included even if @var{PredName} is not exported. Also, if
     @var{PredName} is reexported from another module, a declaration
     @tt{:- doc(doinclude,}@var{PredName}@tt{).} will force the
     documenation for @var{PredName} to appear directly in this
     module. Finally, predicates whose name starts with $ (often used
     for internal predicates) are not documented by default 
     and @tt{doinclude} should be used to force their inclusion. 

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(doinclude,p/3).
@end{verbatim}
     ".

:- decl doc(CommentType,PredName) => =(doinclude) * list(predname)

   # "A different usage which allows the second argument of @tt{:-
     doc(doinclude,...)} to be a list of predicate names.".

doc_id_type(hide, multiple, term).
:- decl doc(CommentType,PredName) => =(hide) * predname

   # "This is similar to the previous usage but has the opposite
     effect: it signals that an exported predicate should @em{not} be
     included in the documentation.

     Written with a plain name instead of a @em{Name/Arity}, it drops
     one of the blocks that @apl{lpdoc} generates by itself, for this
     file only: @tt{interface} (the usage and interface box),
     @tt{imports}, @tt{toc}, @tt{appendix}, @tt{ack}, @tt{bugs} or
     @tt{changelog}. A list may also be given. To drop a block from
     every file, or from the main file and its components separately,
     use the matching @tt{no_}@em{block} option in @tt{doc_mainopts}
     or @tt{doc_compopts} of the @tt{doccfg} instead; this declaration
     is useful when a manual has several components and different
     blocks are to be dropped in only some of them.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(hide,p/3).
:- doc(hide,imports).
@end{verbatim}
     ".

:- decl doc(CommentType,PredName) => =(hide) * list(predname)

   # "A different usage which allows the second argument of @tt{:-
     doc(hide,...)} to be a list of predicate names.".

doc_id_type(filetype, single, term). % dofail
:- decl doc(CommentType,FileType) => =(filetype) * filetype

   # "Provides a way of defining the intended use of the file. This
     use is normally easily inferred from the contents of the file
     itself, and therefore such a declaration is in general not
     needed. The exception is the special case of @concept{include
     files} and Ciao @concept{packages}, which are typically
     indistiguishable from normal @em{user} files (i.e., files which
     are not modules), but are however quite different in their form
     of use (they are loaded via @decl{include/1} or
     @decl{use_package/1} declarations instead of
     @decl{ensure_loaded/1}) and effect (since they are included, they
     'export' operators, declarations, etc.). Typically, it is assumed
     by default that files which are not modules will be used as
     include files or packages. Thus, a @decl{doc/2} declaration
     of this kind strictly only needs to be added to user-type files.

     @em{Example:}
@begin{verbatim}
:- doc(filetype,user).
@end{verbatim}

   @comment{* This lower indentation is needed when mardown enabled:}

   There is another special case: the value @tt{part}. This
   @em{filetype} is used to flag files which serve as introductions
   to boundaries between major @index{parts in large
   documents}. See @ref{Splitting large documents into parts} for
   details.

     ".

doc_id_type(nodoc, multiple, term). % ignore
:- decl doc(CommentType,FileName) => =(nodoc) * atm

   # "Do not document anything that comes from a file whose name
      (after taking away the path and the suffix) is
      @var{FileName}. This is used for example when documenting
      packages to avoid the documenter from including documentation of
      certain other packages which the package being documented uses.

     @begin{itemize}
     @item @em{Example:}
     @end{itemize}
@begin{verbatim}
:- doc(nodoc,regtypes).
@end{verbatim}
     ".

% TODO: undocumented
doc_id_type(pragma, multiple, term). % dofail
% :- decl doc(CommentType,FileName) => =(pragma) * term
% 
%    # "Internal documentation parameter for this module.
% 
%     @begin{itemize}
%     @item @em{Example:}
%     @end{itemize}
% @begin{verbatim}
% :- doc(pragma,...).
% @end{verbatim}
%      ".

% ----------------------------------------------------------------------------
% Types and properties
% ----------------------------------------------------------------------------

:- doc(version_descriptor/1,"A structure denoting a complete
   version description: @includedef{version_descriptor/1}").

:- regtype version_descriptor(Descriptor) 
   # "@var{Descriptor} is a complete version descriptor.".

version_descriptor([]). % If no version available
version_descriptor(version(Version,Date)) :-
    version_number(Version),
    ymd_date(Date).
version_descriptor(version(Version,Date,Time)) :-
    version_number(Version),
    ymd_date(Date),
    time_struct(Time).

:- doc(filetype/1,"Intended uses of a file: @includedef{filetype/1}"). 

:- regtype filetype(Type) 
   # "@var{Type} describes the intended use of a file.".

filetype(module).
filetype(user).
filetype(include).
filetype(package).
filetype(application).
filetype(part). % (introduction of a part)
filetype(documentation). % (like a part, usually not at first level)

% ----------------------------------------------------------------------------

:- doc(stability_level/1,"The defined stability levels that can be
       attached to files: @includedef{stability_level/1}").

:- regtype stability_level(Level) 
   # "@var{Level} describes a level of stability.".

stability_level(devel).
stability_level(alpha).
stability_level(beta).
stability_level(prod).
stability_level(devel(L)) :- docstring(L).
stability_level(alpha(L)) :- docstring(L).
stability_level(beta(L))  :- docstring(L).
stability_level(prod(L))  :- docstring(L).

% ----------------------------------------------------------------------------

:- doc(doinclude,version_number/1).

:- doc(version_number/1,"@var{Version} is a structure
   denoting a complete version number (major version, minor version,
   and patch number): 

   @includedef{version_number/1}

   ").

:- regtype version_number(Version) 
   # "@var{Version} is a complete version number".

version_number(Major*Minor+Patch) :-
    int(Major),
    int(Minor),
    int(Patch).

% ----------------------------------------------------------------------------

:- doc(doinclude,ymd_date/1).

:- doc(ymd_date/1,"A Year/Month/Day structure denoting a date:
      @includedef{ymd_date/1}.").

:- regtype ymd_date(Date) 
   # "@var{Date} is a Year/Month/Day structure denoting a date.".

ymd_date(Y/M/D) :-
    int(Y),
    int(M),
    int(D).

% ----------------------------------------------------------------------------

:- doc(doinclude,time_struct/1).

:- doc(time_struct/1,"A struture containing time information:
   @includedef{time_struct/1}").

:- regtype time_struct(Time) # "@var{Time} contains time information.".

time_struct(Hours:Minutes*Seconds+TimeZone) :-
    int(Hours),
    int(Minutes),
    int(Seconds),
    atm(TimeZone).

% ----------------------------------------------------------------------------

:- doc(doinclude,version_maintenance_type/1).

:- doc(version_maintenance_type/1,"Possible kinds of version
   maintenance for a file: 

   @includedef{version_maintenance_type/1}

   @begin{itemize}

   @item @tt{on}: version numbering is maintained locally in the file
   in which the declaration occurs, i.e., an independent version
   number is kept for this file and the current version is given by
   the most recent @tt{doc(version(...),...)}  declaration.

   @item @tt{off}: no version numbering maintained.

   @item @tt{dir(Path)}: version numbering is maintained (globally) in
   directory @var{Path}. This is useful for maintaining a common
   global version for an application which involves several files.

   @end{itemize}

   The automatic maintenance of version numbers is typically done by
   the Ciao @apl{emacs} mode.

  ").

:- regtype version_maintenance_type(Type) # "@var{Type} is a type of
   version maintenance for a file.".

version_maintenance_type(on).
version_maintenance_type(off).
version_maintenance_type(dir(Path)) :-
    atm(Path).

% ----------------------------------------------------------------------------

:- doc(doinclude,docstring/1).

:- doc(docstring/1,"Defines the format of the character strings
   which can be used in machine readable comments (@decl{doc/2}
   declarations) and assertions. These character strings can include
   certain @index{formatting commands}.

   @begin{itemize}

   @item All printable characters are admissible in documentation
   strings except ``@tt{@@}'', ``@tt{\\\\}'', ``@tt{@{},'' and ``@tt{@}}''. To
   produce these characters the following @index{escape sequences}
   should be used, respectively: @tt{@@@@}, @tt{\\\\\\\\}, @tt{@@@{}, and @tt{@@@}}.

   Note that in strings, each @tt{\\\\} character must be escaped
   (with @tt{\\\\}, @tt{\\\\\\\\}), so to get one backslash four
   backslashes (@tt{\\\\\\\\\\\\\\\\}) have to be used, i.e., in a
   string @tt{\\\\\\\\\\\\\\\\} is used to represent @tt{\\\\\\\\},
   and that is the command that will output a @tt{\\\\} character.

   @item In order to allow better formatting of on-line and printed
   manuals, in addition to normal text, certain formatting commands
   can be used within these strings. The syntax @cindex{syntax of
   formatting commands} of all these commands is:

   @tt{@@}@em{command} 

   (followed by either a space or @tt{@{@}}), or 

   @tt{@@}@em{command}@tt{@{}@em{body}@tt{@}} 

   where @em{command} is the command name and @em{body} is the
   (possibly empty) command body. Alternatively, @tt{\\\\} can be used
   instead of @tt{@{@}} (escaped if appears in strings).

   The set of commands currently admitted can be found in the
   documentation for the predicate @pred{stringcommand/1}.

   @end{itemize}

").

:- prop docstring(Text) # "@var{Text} is a @em{documentation string}.".

docstring(CO) :- 
    docstring(CO,[]).

:- set_prolog_flag(multi_arity_warnings, off).

docstring --> "" 
      |   normalchar, !, docstring 
      |   escapeseq, !, docstring
      |   ("@" | "\\"), string(Command), " ", 
          {atom_codes(Com, Command), C =.. [Com,""], stringcommand(C) }, !,
            docstring 
      |   ("@" | "\\"), string(Command), "{", string(Body), "}", 
          {atom_codes(Com, Command), C =.. [Com,Body], stringcommand(C) },
            docstring.

:- set_prolog_flag(multi_arity_warnings, on).

normalchar --> [X], {X \== 0'@, X \== 0'\\, X \== 0'{, X \== 0'} }.

escapeseq --> "@{" 
      |   "@}" 
      |   "@@"
      |   "\\{" 
      |   "\\}" 
      |   "\\\\".


:- doc(doinclude,stringcommand/1).

:- prop stringcommand(CO) # "@var{CO} is a structure denoting a
   command that is admissible in strings inside assertions.".

:- doc(stringcommand/1,"Defines the set of structures which can
   result from parsing a formatting command admissible in comment
   strings inside assertions.

   In order to make it possible to produce documentation in a wide
   variety of formats, the command set is kept small. The names of the
   commands are intended to be reminiscent of the commands used in the
   @concept{LaTeX} text formatting system. Both ``@tt{@@}'' and
   ``@tt{\\\\}'' are allowed in command names. Note that ``@tt{\\\\}''
   needs to be escaped in strings, which makes the source less
   readable. In such case it is recommended using ``@tt{@@}'' (and, in
   any case, many ideas in LaTeX were taken from @concept{scribe},
   where the escape character was indeed @tt{@@}!).

   The following are the currently admissible commands. 

   @begin{itemize}

   @item @bf{Formatting commands:} 

   The following commands are used to format certain words or
   sentences in a special font, build itemized lists, introduce
   sections, include examples, etc.

   @begin{description}

   @item{@tt{@@comment@{}@em{text}@tt{@}}} @cindex{@@comment command}
   @em{text} will be treated as a @index{comment} and will be ignored.

   @item{@tt{@@begin@{itemize@}}} @cindex{@@begin@{itemize@} command}
   marks the beginning of an @index{itemized list}. Each item should
   be in a separate paragraph and preceded by an @tt{@@item} command.

   @item{@tt{@@item}} @cindex{@@item command} marks the
   beginning of a new @index{item in an itemized list}.

   @item{@tt{@@itemlabel@{}@em{label}@tt{@}}} @cindex{@@itemlabel
   command} marks the beginning of an item with a @index{label of its
   own}, which replaces the bullet, as LaTeX's
   @tt{\\\\item[}@em{label}@tt{]}: e.g., @tt{@@itemlabel@{→@}}. The
   label is set flush right against the text of the item, so that the
   text lines up with that of the other items, and a long label sticks
   out to the left. An empty label gives an item with no bullet. In
   info, where an item cannot have a mark of its own, the label follows
   the bullet. In markdown, it is written @tt{- [}@em{label}@tt{]
   }@em{text} (but @tt{- [}@em{text}@tt{](}@em{url}@tt{)} is a link).

   @item{@tt{@@end@{itemize@}}} @cindex{@@end@{itemize@} command}
   marks the end of an itemized list.

   @item{@tt{@@begin@{enumerate@}}} @cindex{@@begin@{enumerate@}
   command} marks the beginning of an @index{enumerated list}. Each
   item should be in a separate paragraph and preceded by an
   @tt{@@item} command.

   @item{@tt{@@end@{enumerate@}}} @cindex{@@end@{enumerate@}
   command} marks the end of an enumerated list. 

   @item{@tt{@@begin@{description@}}} @cindex{@@begin@{description@}
   command} marks the beginning of a @index{description list}, i.e., a
   list of items and their description (this list describing the
   different allowable commads is in fact a description list). Each
   item should be in a separate paragraph and contained in an
   @tt{@@item@{}@em{itemtext}@tt{@}} command.

   @item{@tt{@@item@{}@em{itemtext}@tt{@}}} @cindex{@@item command}
   marks the beginning of a @index{new item in description list}, and
   contains the header for the item.

   @item{@tt{@@end@{description@}}} @cindex{@@end@{description@}
   command} marks the end of a description list. 

   @item{@tt{@@begin@{verbatim@}}} @cindex{@@begin@{verbatim@}
   command} marks the beginning of @index{fixed format text},
   @cindex{verbatim text} such as a program example. A fixed-width,
   typewriter-like font is used.

   @item{@tt{@@end@{verbatim@}}} @cindex{@@end@{verbatim@} command}
   marks the end of formatted text.

   @item{@tt{@@codeblock@{}@em{lang}@tt{@}@{}@em{attrs}@tt{@}@{}@em{code}@tt{@}}}
   @cindex{@@codeblock command} marks @em{code} as a @index{code
   block} in language @em{lang} (e.g., @tt{ciao}), with the attributes
   @em{attrs}, which may be empty (i.e., this is the markup equivalent
   of a markdown code block with that language and attributes): e.g.,
   @tt{@@codeblock@{ciao@}@{runnable@}@{}@em{code}@tt{@}} is a
   runnable code block (see @ref{Including Editable and Runnable
   Examples}). Unlike the argument of other commands, @em{code} is
   taken literally, i.e., no commands are interpreted in it, and the
   only escapes are @tt{@@@{}, @tt{@@@}} and @tt{@@@@}, for @tt{@{},
   @tt{@}} and @tt{@@}. They are needed only for braces that are not
   balanced (e.g., @tt{if (x) @@@{}), and for an @tt{@@} written
   before an @tt{@@} or a brace. A markdown code block can hold any
   code, since its translation to markup adds the escapes, and so can
   a markdown @tt{@@begin@{codeblock@}} environment (see
   @ref{Documentation markdown language}), where the code is pasted
   as it is. Code can also be included from a file with
   @tt{@@includecode} (see below).

   @item{@tt{@@begin@{cartouche@}}} @cindex{@@begin@{cartouche@}
   command} marks the beginning of a section of text in a
   @index{framed box}, with round corners.

   @item{@tt{@@end@{cartouche@}}} @cindex{@@end@{cartouche@} command}
   marks the end of a section of text in a @concept{framed box}.

   @item{@tt{@@begin@{note@}}} @cindex{@@begin@{note@}
   command} marks the beginning of a section of text in a
   @index{framed box}, for note messages.

   @item{@tt{@@end@{note@}}} @cindex{@@end@{note@} command}
   marks the end of the note message.

   @item{@tt{@@begin@{alert@}}} @cindex{@@begin@{alert@}
   command} marks the beginning of a section of text in a
   @index{framed box}, for alert messages.

   @item{@tt{@@end@{alert@}}} @cindex{@@end@{alert@} command}
   marks the end of the alert message.

   @item{@tt{@@begin@{quotation@}}} @cindex{@@begin@{quotation@}
   command} marks the beginning of a @index{quotation}: a passage
   quoted from elsewhere, set off from the surrounding text. Unlike a
   cartouche it is not framed, since it is part of the discourse rather
   than an aside.

   @item{@tt{@@end@{quotation@}}} @cindex{@@end@{quotation@} command}
   marks the end of the quotation.

   @item{@tt{@@begin@{center@}}} @cindex{@@begin@{center@} command}
   marks the beginning of a block of @index{centered text}, as LaTeX's
   @tt{center} environment: each of its lines is centered (also in
   lists), as are the images in it, while code blocks and tables are
   left as they are. Info and man pages are not centered.

   @item{@tt{@@end@{center@}}} @cindex{@@end@{center@} command} marks
   the end of the centered block.

   @item{@tt{@@begin@{table@}}} @cindex{@@begin@{table@} command}
   marks the beginning of a @index{table}. Rows are written one after
   another: a row that starts with @tt{@@hrow} is a @index{header row},
   any other row needs no marker of its own, and every row is ended by
   @tt{@@br}. Within a row, cells are separated by @tt{@@&}. Cell text
   needs no command either (it becomes an @tt{@@cell}, or an
   @tt{@@hcell} in a header row): write
   @tt{@@cellc@{}@em{text}@tt{@}} or @tt{@@cellr@{}@em{text}@tt{@}}
   (and @tt{@@hcellc}, @tt{@@hcellr} in a header row) only to center or
   right-align an individual cell. Alignment is honoured by the html
   back-end; texinfo and man have no notion of column alignment and set
   every cell flush left. There are worked examples in
   @tt{examples/example_tables.pl} in the @apl{lpdoc} distribution.

   @item{@tt{@@hrow}} @cindex{@@hrow command} starts a @index{header
   row} in a table. Takes no argument, and is written without braces.

   @item{@tt{@@&}} @cindex{@@& command} separates two @index{cells in a
   table row}. Takes no argument, and is written without braces.

   @item{@tt{@@end@{table@}}} @cindex{@@end@{table@} command} marks
   the end of a table.

   @item{@tt{@@begin@{columns@}}} @cindex{@@begin@{columns@} command}
   marks the beginning of a group of @index{columns} set side by side,
   for comparing two texts by putting them next to each other. Each
   column is opened by @tt{@@column} and runs to the next one (or to
   @tt{@@end@{columns@}}). A column can hold anything a document can,
   code blocks included.

   @item{@tt{@@column}} @cindex{@@column command} opens a column. Its
   argument, which is optional, is that column's share of the width as
   a percentage: @tt{@@column@{30@}}. The columns written without one
   divide up whatever the others leave, so plain @tt{@@column}
   throughout gives columns of equal width, which is the usual case.
   Only the proportions matter --- the space @em{between} the columns
   is added by the back-end, so, unlike in LaTeX @tt{minipage}s,
   there is no need to leave room for it in the widths themselves.

   Columns are set side by side by the html back-end, which also
   stacks them when the page is too narrow for them to fit, and by
   texinfo (using @tt{@@multitable}) in both its printed and its info
   output.  The man back-end has no way to place text side by side and
   stacks the columns instead. There are worked examples in
   @tt{examples/example_columns.pl} in the @apl{lpdoc} distribution.

   @item{@tt{@@begin@{html@}}} @cindex{@@begin@{html@} command} marks
   the beginning of a block of @index{raw html}. It is written through
   to html output. Also useful to introduce a @tt{<style>} block, an
   @tt{iframe}, or anything else the mark-up has no command
   for. Together with @tt{@@span} can be used to give classes a
   particular appearance in a document. In markdown, when
   @tt{@@begin@{html@}} (or @tt{\\\\begin@{html@}}) is on a line of its
   own, everything up to the first @tt{@@end@{html@}} is taken as it
   is (e.g., CSS with its comments, braces, and @tt{@@media} rules, or
   JavaScript). Otherwise its body is only read verbatim except for
   the command characters, which have to be written @tt{@@@@} and
   @tt{\\\\\\\\}. Being raw, it is also unchecked: a malformed tag
   will reach the page as written. The
   texinfo back-end emits it inside texinfo's own @tt{@@html} block,
   which survives only if html is generated from the texinfo, so
   nothing of it appears in the pdf or info output; the man back-end
   discards it.

   @item{@tt{@@end@{html@}}} @cindex{@@end@{html@} command} marks the
   end of the raw html block.

   @item{@tt{@@section@{}@em{text}@tt{@}}} @cindex{@@section command}
   starts a @index{section} whose title is @em{text}. As all titles
   (also those of chapters and of markdown headings), it can contain
   other markup, such as @tt{@@pred}, @tt{@@math} or @tt{@@cite} (or
   names in backquotes in markdown). A reference to it
   (@tt{@@ref}) gives its text without the markup, as
   @tt{@@ref@{Using append/3@}} for @tt{@@section@{Using
   @@pred@{append/3@}@}}.

   @item{@tt{@@subsection@{}@em{text}@tt{@}}} @cindex{@@subsection
   command} starts a @index{subsection} whose title is @em{text}.

   @item{@tt{@@subsubsection@{}@em{text}@tt{@}}}
   @cindex{@@subsubsection command} starts a @index{subsubsection}
   whose title is @em{text}.

   @item{@tt{@@footnote@{}@em{text}@tt{@}}} @cindex{@@footnote
   command} places @em{text} in a @index{footnote}.

   @item{@tt{@@hfill}} @cindex{@@hfill command} introduces horizontal
   filling space @cindex{space, horizontal fill}, as LaTeX's
   @tt{\\\\hfill}: it takes up the free width of its line, shared
   equally among the @tt{@@hfill}s on it, so that, e.g., @tt{left
   @@hfill right} puts @em{right} at the right edge, and
   @tt{@@hfill text} sets @em{text} flush right. In html a line ends at
   a line break (@tt{@@br}) or a block (a list, a table, code, ...).
   In print it is texinfo's own @tt{@@hfill}; info and man pages
   ignore it.

   @item{@tt{@@bf@{}@em{text}@tt{@}}} @cindex{@@bf command} @em{text}
   will be formatted in @index{bold face} or any other @index{strong
   face}.

   @item{@tt{@@em@{}@em{text}@tt{@}}} @cindex{@@em command} @em{text}
   will be formatted in @index{italics face} or any other
   @index{emphasis face}.

   @item{@tt{@@tt@{}@em{text}@tt{@}}} @cindex{@@tt command} @em{text}
   will be formatted in a @index{fixed-width font} (i.e.,
   @index{typewriter-like font}).

   @item{@tt{@@small@{}@em{text}@tt{@}}, @tt{@@Large@{}@em{text}@tt{@}},
   etc.} @cindex{@@tiny command} @cindex{@@scriptsize command}
   @cindex{@@footnotesize command} @cindex{@@small command}
   @cindex{@@normalsize command} @cindex{@@large command}
   @cindex{@@Large command} @cindex{@@LARGE command}
   @cindex{@@huge command} @cindex{@@Huge command} @em{text} will be
   set in another @index{font size}. The sizes are the same as in
   LaTeX: @tt{@@tiny}, @tt{@@scriptsize}, @tt{@@footnotesize},
   @tt{@@small}, @tt{@@normalsize},
   @tt{@@large}, @tt{@@Large}, @tt{@@LARGE}, @tt{@@huge} and
   @tt{@@Huge}. The sizes are relative to the normal
   text, not to the text around it: @tt{@@small} inside @tt{@@Large}
   is small, and @tt{@@normalsize} goes back to the normal size. The
   larger ones are basically the sizes of headings: @tt{@@large} that
   of a subsection, @tt{@@Large} that of a section.

   @item{@tt{@@begin@{Large@}} ... @tt{@@end@{Large@}}, etc.}
   @cindex{@@begin@{Large@} command} sets a whole block in one of the
   sizes above: paragraphs, lists, and code, including runnable code,
   which is scaled along with the text (useful, e.g., to make a
   program fit in a @index{slide}).

   Font sizes are exact in html and in print, except that a printed
   section title is left at its own size. Info and man pages have a
   single font size, so no sizing is done there. In html each size is
   a CSS class, @tt{lpdoc-fontsize-Large} and so on, whose
   @tt{--lpdoc-fontsize} (the factor of the normal size) a document
   can change with CSS of its own, e.g., only for slide mode.

   @item{@tt{@@span@{}@em{class}@tt{@}@{}@em{text}@tt{@}}}
   @cindex{@@span command} puts @em{text} in the named @em{class}, so
   that a document can mark it as meaning something of its own and give
   it an appearance from CSS: writing
   @tt{@@span@{object@}@{aristotle@}} and
   @tt{@@span@{relation@}@{likes@}} says which is which, and a rule for
   @tt{.object} and @tt{.relation} then decides how each looks (which
   also lets a document choose colours that work in both the light and
   the dark themes). The @em{class} may hold several names separated by
   spaces, and is restricted to letters, digits, @tt{-} and @tt{_};
   anything else is refused with a warning, and the text kept. Only the
   html back-end can do anything with the class: the others keep
   @em{text} and drop it, so a document that relies on colour alone to
   make a distinction will lose it there.

   @item{@tt{@@key@{}@em{key}@tt{@}}} @cindex{@@key command} @em{key}
   is the identifier of a @index{keyboard key} (i.e., a letter such as
   @tt{a}, or a special key identifier such as @tt{RET} or @tt{DEL})
   and will be formatted as @key{LFD} or in a fixed-width,
   typewriter-like font.

   @item{@tt{@@sp@{}@em{N}@tt{@}}} @cindex{@@sp command} generates
   @em{N} @index{blank lines} of space. @cindex{space, extra lines}
   Forces also a paragraph break.

   @item{@tt{@@hsp@{}@em{N}@tt{@}}} @cindex{@@hsp command} the
   horizontal counterpart: @em{N} @index{spaces} of space
   @cindex{space, horizontal} within a line.

   @item{@tt{@@vspace@{}@em{length}@tt{@}} and
   @tt{@@hspace@{}@em{length}@tt{@}}} @cindex{@@vspace command}
   @cindex{@@hspace command} space given as a @index{length} ---
   @tt{2em}, @tt{10pt} --- rather than as a count of lines or spaces, 
   useful, e.g., in @index{slides}.

   Only formats that has lengths can honour these, so what they do
   depends on the back end. In @tt{html} both are exact. In print
   @tt{@@vspace} is exact and @tt{@@hspace} becomes a single space
   (due to texinfo limitations). In @tt{info} and in a @tt{man} page
   @tt{@@vspace} is ignored and @tt{@@hspace} is again a single
   space. Where the exact amount does not matter, @tt{@@sp} and
   @tt{@@hsp} imply the same thing in every format and are thus
   preferred.

   @item{@tt{@@hrule@{@}}} @cindex{@@hrule command} draws a
   @index{horizontal rule} across the page, forcing a paragraph break
   on both sides. Takes no argument. In markdown, a line on its own
   made up of three or more @tt{-} or @tt{*} characters (and nothing
   else) has the same effect.

   @item{@tt{@@br}} @cindex{@@br command} forces a @index{line break}
   without starting a new paragraph: the text that follows continues on
   the next line, with none of the vertical space or indentation that a
   new paragraph would introduce. Takes no argument, and is written
   without braces. Inside a table it marks instead the end of a row
   (see @tt{@@begin@{table@}} above). It can also be used inside a
   title, which is handy for the long titles of slides; where only one
   line fits (the window title, the running head of a printed manual)
   the break is rendered as a space.

   @item{@tt{@@p}} @cindex{@@p command} forces a @index{paragraph
   break}, in the same way as leaving one or more blank lines.

   @item{@tt{@@noindent}} @cindex{@@noindent command} used at the
   beginning of a paragraph, states that the first line of the
   paragraph should not be indented. @cindex{indentation, avoiding}
   Useful, for example, for @index{avoiding indentation} on paragraphs
   that are continuations of other paragraphs, such as after a
   verbatim.

   @item{@tt{@@slides}} @cindex{@@slides command} marks the document as
   a @index{slide} presentation, so that the html back-end opens it
   already in @index{slide mode} instead of leaving the reader to press
   the slide button (see @ref{Viewing documents as slides} for the
   keys used there). It is conventionally placed right after the
   title. Written without braces, the slides have the usual shape,
   16:10 (width to height); with an argument, the shape it gives, as
   in @tt{@@slides@{4:3@}} or @tt{@@slides@{16:9@}}: that of each slide
   on screen, and of the page on which they are printed (as wide as
   an A4 page). The other back-ends ignore it.

   @item{@tt{@@cellopts@{}@em{options}@tt{@}}} @cindex{@@cellopts command}
   gives @em{options} to all the runnable code cells of the document,
   written as after @tt{runnable} in a code block (see
   @ref{Including Editable and Runnable Examples}); the options of a
   cell win over them. For now only @tt{copy=} is taken from it, so
   that @tt{@@cellopts@{copy=no@}} leaves out the copy button of the
   cells. It can be placed anywhere in the document. Only the html
   back-end uses it; the others ignore it.

   @item{@tt{@@pause}} @cindex{@@pause command} divides a slide into
   @index{reveal steps}, in the manner of the @apl{beamer} command of
   the same name:
   what precedes the first @tt{@@pause} of a slide is shown when the
   slide is reached, and each advance key then reveals up to the next
   one, moving on to the following slide once the whole of it is
   visible. Stepping back to an earlier slide shows it in full. Takes
   no argument and is written without braces, on a line of its own.
   Only the html back-end reveals anything: the others simply drop the
   command, so every step of a slide is visible at once, which is also
   what the @tt{no_pauses} option does for html.

   @item{@tt{@@only@{}@em{steps}@tt{@}@{}@em{text}@tt{@}}}
   @cindex{@@only command} @cindex{overlays} shows @em{text} only at
   the given reveal @em{steps} of the slide, and takes no room at the
   others, as the @index{overlay} commands of @apl{beamer} (here
   written with braces: @tt{@@only@{2-@}@{...@}} rather than
   @tt{\\\\only<2->@{...@}}). The steps are written as in beamer:
   @tt{2}, @tt{2-} (from 2 on), @tt{-3} (up to 3), @tt{2-4}, or
   several, as in @tt{1,3-4}. Step 1 is what the slide shows first,
   and each @tt{@@pause} advances one step, so that both can be mixed;
   a slide has as many steps as its last @tt{@@pause} or overlay
   needs. Outside slide mode, in the other back-ends, and with the
   @tt{no_pauses} option, an overlay shows what it shows at the last
   step of its slide (so that, e.g.,
   @tt{@@only@{1@}@{old@}@@only@{2@}@{new@}} reads as its final
   version).

   @item{@tt{@@uncover@{}@em{steps}@tt{@}@{}@em{text}@tt{@}}}
   @cindex{@@uncover command} as @tt{@@only}, but the text keeps its
   room at the steps where it is not shown, so that nothing moves when
   it appears.

   @item{@tt{@@alt@{}@em{steps}@tt{@}@{}@em{text}@tt{@}@{}@em{other}@tt{@}}}
   @cindex{@@alt command} shows @em{text} at the given @em{steps},
   and @em{other} at the rest.

   @item{@tt{@@stop}} @cindex{@@stop command} makes processing stop at
   the point it appears so that the rest of the document is
   ignored. Not needed in general (i.e., an @tt{@@stop} is not needed
   at the end of documents) but can be useful during develoment or to
   place unused material after this command. See also the
   @tt{@@comment} command.

   @end{description}

   @item @bf{Indexing commands:} 

   The following commands are used to
   mark certain words or sentences in the text as concepts, names of
   predicates, libraries, files, etc. The use of these commands is
   highly recommended, since it results in very useful indices with
   little effort.

   @begin{description}

   @item{@tt{@@index@{}@em{text}@tt{@}}} @cindex{@@index command}
   @em{text} will be printed in an emphasized font and will be
   included in the concept definition index (and also in the usage
   index). This command should be used for the first or
   @em{definitional} appearance(s) of a concept. The idea is that the
   concept definition index can be used to find the definition(s) of a
   concept.

   @item{@tt{@@cindex@{}@em{text}@tt{@}}} @cindex{@@cindex command}
   @em{text} will be included in the concept index (and also in the
   usage index), but it is not printed. This is used in the same way
   as above, but allows sending to the index a different text than the
   one that is printed in the text.

   @item{@tt{@@concept@{}@em{text}@tt{@}}} @cindex{@@concept command}
   @em{text} will be printed (in a normal font). This command is used
   to mark that some text is a defined concept. In on-line manuals, a
   direct access to the corresponding concept definition may also be
   generated.  A pointer to the place in which the @@concept command
   occurs will appear only in the usage index.

   @item{@tt{@@pred@{}@em{predname}@tt{@}}} @cindex{@@pred command}
   @em{predname} (which should be in functor/arity form) is the name
   of a predicate and will be printed in fixed-width, typewriter-like
   font. This command should be used when referring to a predicate (or
   a property or type) in a documentation string. A reference will be
   included in the usage index. In on-line manuals, a direct access to
   the corresponding predicate definition may also be generated.

   @item{@tt{@@op@{}@em{operatorname}@tt{@}}} @cindex{@@op command}
   @em{operatorname} (which should be in functor/arity form) is the
   name of an operator and will be printed in fixed-width,
   typewriter-like font. This command should be used when referring to
   an operator in a documentation string. A reference will be included
   in the usage index. In on-line manuals, a direct access to the
   corresponding operator definition may also be generated.

   @item{@tt{@@flag@{}@em{flagname}@tt{@}}} @cindex{@@flag command}
   @em{flagname} is the name of a flag and will be printed in
   fixed-width, typewriter-like font. This command should be used when
   referring to a flag in a documentation string. A reference will be
   included in the flag index, when the document has one (see
   @pred{index/1}), as well as in the usage index.

   @item{@tt{@@decl@{}@em{declname}@tt{@}}} @cindex{@@decl command}
   @em{declname} (which should be in functor/arity form) is the name
   of a declaration and will be printed in fixed-width,
   typewriter-like font. This command should be used when referring to
   a declaration in a documentation string. A reference will be
   included in the usage index. In on-line manuals, a direct access to
   the corresponding declaration definition may also be generated.

   @item{@tt{@@lib@{}@em{libname}@tt{@}}} @cindex{@@lib command}
   @em{libname} is the name of a library and will be printed in
   fixed-width, typewriter-like font. This command should be used when
   referring to a module or library in a documentation string. A
   reference will be included in the usage index. In on-line manuals,
   a direct access to the corresponding module definition may also be
   generated.

   @item{@tt{@@apl@{}@em{aplname}@tt{@}}} @cindex{@@apl command}
   @em{aplname} is the name of an application and will be printed in
   fixed-width, typewriter-like font. This command should be used when
   referring to an application in a documentation string. A reference
   will be included in the usage index. 

   @item{@tt{@@file@{}@em{filename}@tt{@}}} @cindex{@@file command}
   @em{filename} is the name of a file and will be printed in
   fixed-width, typewriter-like font. This command should be used when
   referring to a file in a documentation string. A reference will be
   included in the usage index.

   @item{@tt{@@var@{}@em{varname}@tt{@}}} @cindex{@@var command}
   @em{varname} is the name of a variable and will be formatted in an
   emphasized font. Note that when referring to variable names in a
   @pred{pred/1} declaration, such names should be enclosed in
   @tt{@@var} commands for the automatic documentation system to work
   correctly.

   @end{description}

   @item @bf{Referencing commands:} 

   The following commands are used to
   introduce @index{bibliographic citations} and @index{references} to
   @index{sections}, @index{urls}, @index{email addresses}, etc.

   @begin{description}

   @item{@tt{@@cite@{@em{keyword}@}}} @cindex{@@cite command}
   @em{keyword} is the identifier of a @index{bibliographic entry}.
   Such entry is assumed to reside in one of a number of @apl{bibtex}
   files (@index{.bib files}) @cindex{bibtex}. A reference in brackets
   (@bf{[ ]}) is inserted in the text an the full reference is
   included at the end, with all other references, in an appendix. For
   example, @tt{@@cite@{iso-prolog@}} will introduce a citation to a
   bibliographic entry whose keyword is @tt{iso-prolog}. The list of
   bibliography files which will be searched for a match is determined
   by @tt{bibfile/1} fact of the @lib{doccfg} file.

   @item{@tt{@@ref@{@em{section title}@}}} @cindex{@@ref command}
   introduces at point a reference to the section or node @em{section
   title}, where @em{section title} must be the exact @em{text} of the
   section title, in @em{this} manual.

   @item{@tt{@@ref@{@em{manual}@tt{:}@em{section title}@}}}
   @cindex{@@ref command} @cindex{references across manuals}
   @index{cross-manual references} a reference to a section of
   @em{another} manual, named by its @tt{output_name}, as in
   @tt{@@ref@{ciao:The interactive debugger@}}. 

   Note that the reference manual may need not have been built yet. In
   @tt{info} the reference becomes texinfo own @tt{*note
   (}@em{manual}@tt{)}@em{node}@tt{::}, which the reader follows when
   the document is read; in @tt{html} it is a relative link to the
   other manual, which sits beside this one.  When that manual
   @em{has} been built, the index of labels it leaves beside it (a
   @tt{.refs} file) is used to link to the very page the section is on
   rather than to the manual as a whole. Building the manuals in one
   order or another therefore costs precision, but not correctness,
   and never produces a complaint about a reference that is fine.

   Naming a manual always means a reference into that manual (i.e., it
   will not match a section of the current manual that happens to have
   the same title). Also, @tt{@@ref@{}@em{this
   manual}@tt{:}@em{section}@tt{@}} is the same as writing no manual
   field.

   @item{@tt{@@href@{@em{URL}@}}} @cindex{@@href command}
   introduces at point a reference to the @index{Universal Resource
   Locator} (i.e., a @index{WWW address} '@index{URL}'.

   @item{@tt{@@href@{}@em{URL}@tt{@}@{}@em{text}@tt{@}}}
   @cindex{@@href command} introduces at point a reference to the
   @concept{Universal Resource Locator} @concept{URL}, associated to
   the text @em{text}.

   @item{@tt{@@email@{}@em{address}@tt{@}}} @cindex{@@email command}
   introduces at point a reference to @index{email address}
   @em{address}.

   @item{@tt{@@email@{}@em{text}@tt{@}@{}@em{address}@tt{@}}}
   @cindex{@@email command} introduces at point a reference to the
   @concept{email address} @concept{address}, associated to the text
   @em{text}.

   @item{@tt{@@author@{}@em{text}@tt{@}}} @cindex{@@author
   command} @em{text} will be printed (in a normal font). This command
   is used to reference the name of an author (not necessarily
   establishing the module authorship).

   @end{description}

   @item @bf{Date and Version:} 

   @begin{description}

   @item{@tt{@@today}} @cindex{@@today command} prints the
   current @index{date}.

   @item{@tt{@@version}} @cindex{@@version command} prints the
   @index{version} of the current manual.

   @end{description}

   @item @bf{Mathematics:} 

   The following commands are used to format text in mathematical
   @cindex{LaTeX notation}.

   @begin{description}

   @item{@tt{@@math@{}@em{text}@tt{@}}} @cindex{@@math command}
   in-line typeset the @em{text} formula.

   @item{@tt{@@begin@{displaymath@}}} @cindex{@@begin@{displaymath@}
   command} marks the beginning of a formula (useful for long
   formulas).

   @item{@tt{@@end@{displaymath@}}} @cindex{@@end@{displaymath@}
   command} marks the end of the (long) formula.

   @item{@tt{@@defmathcmd@{}@em{cmd}@tt{@}@{}@em{n}@tt{@}@{}@em{def}@tt{@}}}
   @cindex{@@defmathcmd/3 command}
   defines the math command @em{cmd}, taking @em{n} arguments, which is expanded as @em{def}.
   Arguments are denotated as @tt{#1}, ..., @tt{#n} inside @em{def}.

   @item{@tt{@@defmathcmd@{}@em{cmd}@tt{@}@{}@em{def}@tt{@}}}
   @cindex{@@defmathcmd/2 command}
   defines the math command @em{cmd}, which is expanded as @em{def} (with no arguments).

   @end{description}

   In the html back-end these formulas are typeset by @apl{MathJax}
   4, @cindex{MathJax} which is loaded from a CDN, so that nothing has
   to be installed, in a sans-serif font, Fira Math, which goes with
   the sans-serif text of lpdoc's html. The @tt{mathjax_font} setting
   chooses another font (e.g., @tt{--mathjax_font=newcm} in the
   command line, for one like LaTeX's Computer Modern):
   @pred{mathjax_font_t/1} lists them. With @tt{mathjax_font} set to
   @tt{mathjax2}, @apl{lpdoc} uses @apl{MathJax} 2 instead, as it did
   before, with its own (serif) fonts: the @tt{mathjax_url} setting,
   for one document, and the @tt{mathjax_url} bundle flag, for the
   whole machine, then say where it is loaded from (a CDN by default),
   and setting either to the empty string uses a local copy under
   @tt{~/public_html/}, which can be used to allow building if there
   is no network access. When no @apl{MathJax} is available at all, @apl{lpdoc}
   warns and writes the source of each formula in place of the formula
   itself, so that something readable is left in the document rather
   than a blank. Info, which has no formulas, shows their source too.

   @item @bf{Inclusion commands:}
  
   @cindex{including code} @cindex{including files} @cindex{including images}

   The following commands are used to include code or strings of text
   as part of documentation. The latter may reside in external files
   or in the file being documented. The former must be part of the
   module being documented. There are also commands for inserting and
   scaling images.

   @begin{description}

   @item{@tt{@@include@{}@em{filename}@tt{@}}} @cindex{@@include
   command} the contents of @em{filename} will be included in-line, as
   if they were part of the string. This is useful for common pieces
   of documentation or storing in a separate file long explanations if
   they are perceived to clutter the source file.

   @item{@tt{@@includecode@{}@em{filename}@tt{@}}}
   @cindex{@@includecode command} the contents of @em{filename} will
   be included in-line and represented in verbatim mode (without
   @tt{@@begin@{verbatim@}} and @tt{@@end@{verbatim@}}). Commands
   within the file are not interpreted. This is useful for including
   code fragments in documentation.

   @item{@tt{@@includecode@{}@em{lang}@tt{@}@{}@em{filename}@tt{@}}}
   @cindex{@@includecode command} same as above, but the contents of
   @em{filename} will be included in-line and represented in language
   @em{lang}.

   @item{@tt{@@includecode@{}@em{lang}@tt{@}@{}@em{attrs}@tt{@}@{}@em{filename}@tt{@}}}
   @cindex{@@includecode command} same as above, as a code block with
   the attributes @em{attrs} (see @tt{@@codeblock}). E.g.,
   @tt{@@includecode@{ciao@}@{runnable@}@{}@em{filename}@tt{@}}
   includes the contents of @em{filename} as a runnable code block,
   whose link to the playground records the name of the file (see the
   @tt{filename=} option of runnable code blocks).

   @item{@tt{@@includeverbatim@{}@em{filename}@tt{@}}}
   @cindex{@@includeverbatim command} (DEPRECATED) as above, but the
   contents of the file are not necessarily represented in verbatim
   mode. Note that this only means that the file will be included as
   is. If you want the string to be represented in verbatim mode in
   the output, you must surround the
   @tt{@@includeverbatim@{}@em{filename}@tt{@}} with
   @tt{@@begin@{verbatim@}} and @tt{@@end@{verbatim@}}.

   @item{@tt{@@includefact@{}@em{factname}@tt{@}}}
   @cindex{@@includefact command} it is assumed that the file being
   documented contains a fact of the predicate @em{factname}@tt{/1},
   whose argument is a character string. The contents of that
   character string will be included in-line, in verbatim mode, as if
   they were part of the documentation string. This is useful for
   @index{sharing pieces of text} between the documentation and the
   running code. An example is the text which explains the
   @index{usage of a command} (options, etc.).

   @item{@tt{@@includedef@{}@em{predname}@tt{@}}} @cindex{@@includedef
   command} it is assumed that the file being documented contains a
   definition for the predicate @em{predname}. The clauses defining
   this predicate will be included in-line, in verbatim mode, as if
   they were part of the documentation string. @cindex{including a
   predicate definition}

   @item{@tt{@@image@{}@em{imagefile}@tt{@}}} @cindex{@@image command}
   @index{including an image} at point, @cindex{images, inserting}
   contained in file @em{imagefile}, whose name must be given
   @em{without} extension. The @index{image file} may be in @tt{.png},
   @tt{.jpg} or @tt{.eps} format, and each back-end is given what is
   most appropriate for it: @tt{.png} or @tt{.jpg} for html and info,
   and, for the printed output, an @tt{.eps} is turned into a
   @tt{.pdf} so that it stays @index{vectorial images}@em{vectorial}.
   Converting an @tt{.eps} uses by default @tt{epstopdf}, which comes
   with the TeX distribution (and thus does not add any dependencies),
   but this is configurable. Converting a raster uses by default
   @apl{ImageMagick} (command @tt{magick}, or @tt{convert} in older
   versions), also configurable.

   If a @tt{.txt} file is provided beside the image, it is used as the
   image's plain-text rendering: the man output shows it in place of
   the picture, and the info output carries it as well as the picture,
   for readers that cannot show images.

   With no size given, an image is fitted heuristically: a raster is
   placed at a fixed resolution counting its pixels, and a vectorial
   image keeps its own size. Either way it is never allowed to be wider
   than the text.

   @item{@tt{@@image@{}@em{imagefile}@tt{@}@{}@em{width}@tt{@}@{}@em{height}@tt{@}}}
   @cindex{images, scaling} @cindex{@@image command} same as above,
   but @em{width} and @em{height} give a size to which the image will
   be scaled, in points. Giving both fixes the size exactly, which may
   distort the image.

   @item{@cindex{images, percentage width}
   @tt{@@image@{}@em{imagefile}@tt{@}@{}@em{percentage}@tt{%@}@{@}}}
   @cindex{@@image command} the width may also be written as a
   percentage of the width of the text, as in
   @tt{@@image@{diagram@}@{50%@}@{@}}. This is usually preferred:
   unlike a size in points it does not have to be revisited when the
   page size changes, and it is what the html back-end uses natively.
   The height is then derived, keeping the aspect ratio.

   @item{@cindex{images, aspect ratio}
   @tt{@@image@{}@em{imagefile}@tt{@}@{}@em{width}@tt{@}@{@}} and
   @tt{@@image@{}@em{imagefile}@tt{@}@{@}@{}@em{height}@tt{@}}}
   @cindex{@@image command} either dimension may be left empty, in
   which case only the other one is imposed and the remaining one is
   derived from it, so that the @index{aspect ratio} of the image is
   preserved.

   A width larger than the text is reduced to it, whether it was
   written in the document or worked out from the image.

   @item{@tt{@@image@{}@em{imagefile}@tt{@}@{}@em{width}@tt{@}@{}@em{height}@tt{@}@{}@em{class}@tt{@}}}
   @cindex{images, class} @cindex{@@image command} same as above
   (@em{width} and @em{height} may be empty), and in html the image
   has the CSS @em{class} (as for @tt{@@span}, letters, digits,
   @tt{-}, @tt{_}, and spaces between several classes), so that CSS
   can give it an appearance. The class @tt{lpdoc-lineart} is
   predefined, useful for @index{line art}, i.e., diagrams drawn in
   dark ink for a white page, which would show up badly in the dark
   theme, so they are inverted, while keeping the hues. The other
   back-ends ignore the class.  @end{description}

   @item @bf{Accents and special characters:}

   The following commands can be used to insert @index{accents} and
   @index{special characters}.

   @begin{description}

   @item{@tt{@@`@{o@}}}    @result  @cindex{@@` command}          @`{o} 
   @item{@tt{@@'@{o@}}}    @result  @cindex{@@' command}          @'{o} 
   @item{@tt{@@^@{o@}}}    @result  @cindex{@@^ command}          @^{o} 
   @item{@tt{@@..@{o@}}}   @result  @cindex{@@.. command}         @..{o} 
   @item{@tt{@@\"@{o@}}}   @result  @cindex{@@\" command}         @\"{o} 
   @item{@tt{@@~@{o@}}}    @result  @cindex{@@~ command}          @~{o} 
   @item{@tt{@@=@{o@}}}    @result  @cindex{@@= command}          @={o} 
   @item{@tt{@@.@{o@}}}    @result  @cindex{@@. command}          @.{o} 
   @item{@tt{@@u@{o@}}}    @result  @cindex{@@u command}          @u{o} 
   @item{@tt{@@v@{o@}}}    @result  @cindex{@@v command}          @v{o} 
   @item{@tt{@@H@{o@}}}    @result  @cindex{@@H command}          @H{o} 
   @item{@tt{@@t@{oo@}}}   @result  @cindex{@@t command}          @t{oo}
   @item{@tt{@@c@{o@}}}    @result  @cindex{@@c command}          @c{o} 
   @item{@tt{@@d@{o@}}}    @result  @cindex{@@d command}          @d{o} 
   @item{@tt{@@b@{o@}}}    @result  @cindex{@@b command}          @b{o} 
   @item{@tt{@@oe}}        @result  @cindex{@@oe command}         @oe{} 
   @item{@tt{@@OE}}        @result  @cindex{@@OE command}         @OE{} 
   @item{@tt{@@ae}}        @result  @cindex{@@ae command}         @ae{} 
   @item{@tt{@@AE}}        @result  @cindex{@@AE command}         @AE{} 
   @item{@tt{@@aa}}        @result  @cindex{@@aa command}         @aa{} 
   @item{@tt{@@AA}}        @result  @cindex{@@AA command}         @AA{} 
   @item{@tt{@@o}}         @result  @cindex{@@o command}          @o{} 
   @item{@tt{@@O}}         @result  @cindex{@@O command}          @O{} 
   @item{@tt{@@l}}         @result  @cindex{@@l command}          @l{} 
   @item{@tt{@@L}}         @result  @cindex{@@L command}          @L{} 
   @item{@tt{@@ss}}        @result  @cindex{@@ss command}         @ss{} 
   @item{@tt{@@?}}         @result  @cindex{@@? command}          @?{} 
   @item{@tt{@@!}}         @result  @cindex{@@! command}          @!{} 
   @item{@tt{@@i}}         @result  @cindex{@@i command}          @i 
   @item{@tt{@@j}}         @result  @cindex{@@j command}          @j 
   @item{@tt{@@copyright}} @result  @cindex{@@copyright command}  @copyright
   @item{@tt{@@iso}}       @result  @cindex{@@iso command}        @iso
   @item{@tt{@@bullet}}    @result  @cindex{@@bullet command}     @bullet
   @item{@tt{@@result}}    @result  @cindex{@@result command}     @result

   @end{description}

   @end{itemize}

").

%% Approximate... (specially, calls to string/1)
stringcommand(concept(B)        ) :- string(B).
stringcommand(cindex(B)         ) :- string(B).
stringcommand(cite(B)           ) :- string(B).
stringcommand(pred(B)           ) :- string(B).
stringcommand(op(B)             ) :- string(B).
stringcommand(flag(B)           ) :- string(B).
stringcommand(decl(B)           ) :- string(B).
stringcommand(lib(B)            ) :- string(B).
stringcommand(apl(B)            ) :- string(B).
stringcommand(file(B)           ) :- string(B).
stringcommand(var(B)            ) :- string(B).

stringcommand(comment(B)        ) :- string(B).
stringcommand(begin("itemize")  ).
stringcommand(item("")          ).
stringcommand(item(B)           ) :- string(B).
stringcommand(itemlabel(B)      ) :- string(B).
stringcommand(end("itemize")    ).
stringcommand(begin("enumerate")).
stringcommand(end("enumerate")  ).
stringcommand(begin("description")).
stringcommand(end("description")  ).
stringcommand(begin("verbatim") ).
stringcommand(end("verbatim")   ).
stringcommand(begin("cartouche")).
stringcommand(end("cartouche")  ).
stringcommand(begin("note")).
stringcommand(end("note")  ).
stringcommand(begin("alert")).
stringcommand(end("alert")  ).
stringcommand(begin("quotation")).
stringcommand(end("quotation")  ).
stringcommand(begin("center")).
stringcommand(end("center")  ).
stringcommand(section(B)        ) :- string(B).
stringcommand(subsection(B)     ) :- string(B).
stringcommand(subsubsection(B)  ) :- string(B).
stringcommand(footnote(B)       ) :- string(B).
stringcommand(ref(B)            ) :- string(B).
stringcommand(href(B)           ) :- string(B).
stringcommand(href(A,B)         ) :- string(A),string(B).
stringcommand(email(B)          ) :- string(B).
stringcommand(email(A,B)        ) :- string(A),string(B).
stringcommand(author(B)         ) :- string(B).
stringcommand(image(B)          ) :- string(B).
stringcommand(image(A,B,C)      ) :- string(A),string(B),string(C).
stringcommand(image(A,B,C,D)    ) :- string(A),string(B),string(C),string(D).
stringcommand(only(A,B)         ) :- string(A),string(B).
stringcommand(uncover(A,B)      ) :- string(A),string(B).
stringcommand(alt(A,B,C)        ) :- string(A),string(B),string(C).
stringcommand(today("")         ).
stringcommand(hfill("")         ).
stringcommand(bf(B)             ) :- string(B).
stringcommand(em(B)             ) :- string(B).
stringcommand(tt(B)             ) :- string(B).
stringcommand(key(B)            ) :- string(B).
stringcommand(p(B)              ) :- string(B).
stringcommand(noindent(B)       ) :- string(B). % TODO: noindent("")?
stringcommand(math(B)           ) :- string(B).
stringcommand(displaymath(B)    ) :- string(B).
stringcommand('`'([_X])         ).
stringcommand(''''([_X])        ).
% NOTE: Escaped ^ due to fsyntax!
stringcommand(^'^'([_X])         ).
stringcommand('..'([_X])        ).
stringcommand('"'([_X])         ).
% NOTE: Escaped ~ due to fsyntax!
stringcommand(^'~'([_X])         ).
stringcommand('='([_X])         ).
stringcommand('.'([_X])         ).
stringcommand('u'([_X])         ).
stringcommand('v'([_X])         ).
stringcommand('H'([_X])         ).
stringcommand('t'([_X,_Y])      ).
stringcommand('c'([_X])         ).
stringcommand('d'([_X])         ).
stringcommand('b'([_X])         ).
stringcommand('oe'("")          ).
stringcommand('OE'("")          ).
stringcommand('ae'("")          ).
stringcommand('AE'("")          ).
stringcommand('aa'("")          ).
stringcommand('AA'("")          ).
stringcommand('o'("")           ).
stringcommand('O'("")           ).
stringcommand('l'("")           ).
stringcommand('L'("")           ).
stringcommand('ss'("")          ).
stringcommand('?'("")           ).
stringcommand('!'("")           ).
stringcommand('i'("")           ).
stringcommand('j'("")           ).
stringcommand(copyright("")     ).
stringcommand(iso("")           ).
stringcommand(bullet("")        ).
stringcommand(result("")        ).
stringcommand(index(B)          ) :- string(B).
stringcommand('@'               ).
stringcommand('\\'              ).
stringcommand('{'               ).
stringcommand('}'               ).

stringcommand(include(B)        ) :- string(B).
stringcommand(includecode(B)    ) :- string(B).
stringcommand(includecode(A,B)  ) :- string(A), string(B).
stringcommand(includecode(A,B,C)  ) :- string(A), string(B), string(C).
stringcommand(includeverbatim(B)) :- string(B).
stringcommand(includefact(B)    ) :- string(B).
stringcommand(includedef(B)     ) :- string(B).
stringcommand(codeblock(A,B,C)    ) :- string(A), string(B), string(C). 

% (see autodoc_doctree.pl)
stringcommand(bibitem(A,B)      ) :- string(A), string(B).
stringcommand(newblock(B)       ) :- string(B).

% (for .md .lpdoc components)
stringcommand(title(B)         ) :- string(B).

% ---------------------------------------------------------------------------

%% Actually, already in assertions
%% :- new_declaration(doc/2). 

:- doc(bug, "I think that there should be a dependency from here to
   autodoc_doctree.  This is the textual representation of a doctree
   (JFMC)").

