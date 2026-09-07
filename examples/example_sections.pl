:- module(example_sections, [celsius_to_kelvin/2, kelvin_to_celsius/2,
                             freezing/1, boiling/1], [assertions, isomodes]).

:- doc(title, "An example - Documenting a file in sections").

:- doc(author, "The Ciao Development Team").

:- doc(module, "

This file is documented in @bf{section mode}: it declares sections
with @tt{:- doc(section, ...)}, and that makes @apl{lpdoc} generate
its definitions in the order they are written here rather than in the
order they are exported, placing the section headers also in the place
they appear among the definitions. Compare the order of the module
declaration above with the order the predicates appear below and in
the generated documentation.

This text, and @pred{freezing/1} just after it, come before the first
section, so they are a preamble and get no heading of their own.

").

:- pred freezing(T) : num(T) # "@var{T} is the freezing point of water,
   in kelvin.".

freezing(273.15).

:- doc(section, "Converting between the two scales").

:- doc(module, "Text written between two sections belongs to the one
   above it, so this paragraph introduces the two conversions rather
   than the whole file.").

:- pred celsius_to_kelvin(C, K) : num(C) => num(K)
   # "@var{K} is @var{C} degrees Celsius expressed in kelvin.".

celsius_to_kelvin(C, K) :- K is C + 273.15.

:- doc(module, "And this text goes between @pred{celsius_to_kelvin/2}
   and @pred{kelvin_to_celsius/2}.").

:- pred kelvin_to_celsius(K, C) : num(K) => num(C)
   # "@var{C} is @var{K} kelvin expressed in degrees Celsius.".

kelvin_to_celsius(K, C) :- C is K - 273.15.

:- doc(subsection, "A subsection nests under the section above").

:- pred boiling(T) : num(T) # "@var{T} is the boiling point of water at
   one atmosphere, in kelvin.".

boiling(373.15).

:- doc(internalsection, "Helpers").

% Nothing under this section is exported, so nothing is documented
% under it and the heading is left out. Declaring it \internalsection
% rather than \section signals that this is intended: a plain section
% would trigger a warning that the section has been left out.

near(X, Y) :- Z is X - Y, abs(Z) < 0.01.
