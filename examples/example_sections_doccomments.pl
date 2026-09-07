:- module(example_sections_doccomments,
          [celsius_to_kelvin/2, kelvin_to_celsius/2, freezing/1, boiling/1],
          [assertions, isomodes]).
:- use_package(doccomments).

%! \title An example - Documenting a file in sections, with doccomments

%! \author The Ciao Development Team

%! \module This is `example_sections.pl` written with doccomments, the
%   `%!` style: the same file, the same output, in the lightweight
%   syntax. A section is written `\\section Title`, or as the markdown
%   heading `# Title` --- they are the same declaration.
%
%   As in the other version, this text and `freezing/1` just below it
%   come before the first section, so they are a preamble and get no
%   heading of their own.

%! freezing(T): `T` is the freezing point of water, in kelvin.
freezing(273.15).

%! # Converting between the two scales

%! \module Text written between two sections belongs to the one above
%   it, so this paragraph introduces the two conversions rather than
%   the whole file.

%! celsius_to_kelvin(C, K): `K` is `C` degrees Celsius expressed in kelvin.
celsius_to_kelvin(C, K) :- K is C + 273.15.

%! \module And this text goes between @pred{celsius_to_kelvin/2}
%  @pred{kelvin_to_celsius/2}.").

%! kelvin_to_celsius(K, C): `C` is `K` kelvin expressed in degrees Celsius.
kelvin_to_celsius(K, C) :- C is K - 273.15.

%! ## A subsection nests under the section above

%! boiling(T): `T` is the boiling point of water at one atmosphere, in kelvin.
boiling(373.15).

%! \internalsection Helpers

% Nothing under this section is exported, so nothing is documented
% under it and the heading is left out. Declaring it \internalsection
% rather than \section signals that this is intended: a plain section
% would trigger a warning that the section has been left out.

near(X, Y) :- Z is X - Y, abs(Z) < 0.01.
