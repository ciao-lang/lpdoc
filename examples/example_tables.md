\title An example - Tables in markdown

This is the markdown counterpart of `example_tables.pl`, which shows
the same tables written in markup.

A line beginning with `|` is a table row, and its cells are separated
by `|`. A separator row of dashes makes the row above it the header,
and gives each column its alignment: `:---` left, `:---:` centered,
`---:` right.

# A table with a header row

| Name  | Age | Score |
|-------|-----|-------|
| Alice | 30  | 95    |
| Bob   | 25  | 88    |
| Carol | 41  | 72    |

# Alignment

Only the html back-end renders alignment; texinfo and man set every
cell flush left.

| Name  | Age | Score |
|:------|:---:|------:|
| Alice | 30  | 95    |
| Bob   | 25  | 8     |
| Carol | 41  | 100   |

# Without a separator row

The separator row can be left out; the table then has no header and
all columns are left-aligned.

| one   | two  | three |
| four  | five | six   |

# Cells with markdown in them

Cells hold markdown of their own. A literal `|` in a cell is written
with a backslash before it.

| Who   | Note                 |
|-------|----------------------|
| Alice | **bold** and `code`  |
| Bob   | see *the text* below |
| Carol | a \| inside a cell   |

# Line breaks

There is no markdown shorthand for a forced line break; write the
markup command `@@br` instead, which is accepted in markdown too:

First line.@br
Second line, directly below it.

A blank line, as here, starts a new paragraph as usual.
