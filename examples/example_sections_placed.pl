:- module(example_sections_placed,
          [celsius_to_kelvin/2, kelvin_to_celsius/2, freezing/1, boiling/1],
          [assertions, isomodes]).

:- doc(title, "An example - Placing the parts lpdoc generates").

:- doc(author, "The Ciao Development Team").

:- doc(module, "

@tt{example_sections.pl} once more, but this one uses the commands to
indicate @em{where} the blocks that @apl{lpdoc} writes by itself
should go. Normally the usage and interface box comes first and the
list of imports last; here the file puts each of them in a section
with a specified title, and at the end, so that the reader sees the
predicates first and the interface afterwards.

A block is placed by writing its corresponding command in any
documentation text: @tt{@@interface}, @tt{@@imports}, @tt{@@toc},
@tt{@@appendix}, @tt{@@ack}, @tt{@@bugs} and @tt{@@changelog}. Only
two of them are placed below; the rest are not mentioned and so keep
the default position. Files only need to mention parts if they need to
be moved.

").

:- pred freezing(T) : num(T) # "@var{T} is the freezing point of water,
   in kelvin.".

freezing(273.15).

:- doc(section, "Converting between the two scales").

:- pred celsius_to_kelvin(C, K) : num(C) => num(K)
   # "@var{K} is @var{C} degrees Celsius expressed in kelvin.".

celsius_to_kelvin(C, K) :- K is C + 273.15.

:- pred kelvin_to_celsius(K, C) : num(K) => num(C)
   # "@var{C} is @var{K} kelvin expressed in degrees Celsius.".

kelvin_to_celsius(K, C) :- C is K - 273.15.

:- doc(subsection, "One more constant").

:- pred boiling(T) : num(T) # "@var{T} is the boiling point of water at
   one atmosphere, in kelvin.".

boiling(373.15).

:- doc(section, "How to use it").

:- doc(module, "

The usage and interface box, which would otherwise have opened the
chapter, is put here instead. Note that it does not include the
default`q @tt{Usage and interface} heading @apl{lpdoc} would have
given it, and instead the section is used.

@interface

").

:- doc(section, "What modules and packages it needs").

:- doc(module, "

And the list of imported modules, closes the chapter, but with a
different heading.

@imports

").
