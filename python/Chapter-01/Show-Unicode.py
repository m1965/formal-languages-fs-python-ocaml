# ---
# jupyter:
#   jupytext:
#     text_representation:
#       extension: .py
#       format_name: percent
#       format_version: '1.3'
#       jupytext_version: 1.19.6
#   kernelspec:
#     display_name: Python 3 (ipykernel)
#     language: python
#     name: python3
# ---

# %% [markdown]
# # Showing Unicode Characters in a Table
#
# In the lecture, we have defined the *Unicode alphabet* as the set
# $$ \Sigma_{\textrm{Unicode}} = \{ 0, 1, \cdots, 1\,114\,111 \}, $$
# i.e. every character is identified with a natural number, its *code point*.  Code points are usually
# written in hexadecimal notation using the prefix `U+`, so the largest code point is `U+10FFFF`.
#
# This notebook implements a small program that displays a range of Unicode characters in a table.  For
# every character, the table shows the *glyph*, i.e. the picture of the character, its code point, and
# optionally its official Unicode name.
#
# **Contents**
#
# 1. [Imports](#Imports)
# 2. [Printable Characters](#Printable-Characters)
# 3. [Formatting a Single Cell](#Formatting-a-Single-Cell)
#    - [The Function `cell`](#The-Function-cell)
# 4. [Building the Table](#Building-the-Table)
#    - [The Function `unicode_table`](#The-Function-unicode_table)
# 5. [Trying it Out](#Trying-it-Out)
# 6. [Cuneiform](#Cuneiform)

# %% [markdown]
# ## Imports
#
# - The module `unicodedata` gives access to the *Unicode Character Database*.  We use it to look up the
#   name and the *general category* of a character.
# - The module `html` provides the function `html.escape`, which we need since characters like `<` and `&`
#   have a special meaning in HTML.
# - The function `display` and the class `HTML` from the module `IPython.display` enable us to render an
#   HTML string as a table inside the notebook.

# %%
import unicodedata
import html
from IPython.display import display, HTML


# %% [markdown]
# ## Printable Characters
#
# Not every code point can be displayed:
# - Many code points are not yet assigned to a character.
# - Some code points are *control codes*, e.g. the code point $10$ encodes a line feed.
# - Other code points are reserved for special purposes, e.g. the *surrogates* in the range from `U+D800`
#   to `U+DFFF`, which are used by the encoding UTF-16.
#
# Every character belongs to a *general category*, which is a string consisting of two letters.  The first
# letter gives the major class of the character, e.g. `L` for letters, `N` for numbers, `P` for
# punctuation, and `C` for *other* characters.  All code points that cannot be displayed belong to one of the
# categories `Cc` (control), `Cf` (format), `Cs` (surrogate), `Co` (private use), and `Cn` (unassigned).
# Besides these, the space characters of category `Zs` are displayed as nothing.
#
# The function `is_printable(c)` checks whether the code point `c` stands for a character that has a visible
# glyph.  The function `chr(c)` converts the code point `c` into a string of length $1$, while the function
# `unicodedata.category` returns the general category of this character.

# %%
def is_printable(c):
    category = unicodedata.category(chr(c))
    return category[0] != 'C' and category != 'Zs'


# %% [markdown]
# Let's test this function with the code points of the letter `A`, the space character, and the line feed.

# %%
is_printable(65), is_printable(32), is_printable(10)


# %% [markdown]
# ## Formatting a Single Cell
#
# ### The Function `cell`
#
# The function `cell(c, names)` returns the HTML code of the two table cells that describe the code point `c`.
# `names` is a Boolean flag.  If `names` is `True`, then the name of `c` is also shown. 
# - The first cell contains the glyph, which is escaped with `html.escape`.  If the character is not
#   printable, the cell is left empty and gets a grey background instead.  We do not use a placeholder symbol
#   since every symbol we could choose is itself a Unicode character and might therefore occur in the table.
# - The second cell contains the code point in the format `U+XXXX`.  The format specification `04X` writes
#   the number `c` in hexadecimal notation with capital letters, using at least $4$ digits.
# - If the flag `names` is `True`, the second cell shows the official name of the character below the code point, using a
#   smaller font.  This name is returned by `unicodedata.name`.  The second argument of `unicodedata.name` is returned when a
#   character has no name, which is the case, e.g., for control codes.  The tag `<br>` starts a new line.

# %%
def cell(c, names):
    if is_printable(c):
        glyph, style = html.escape(chr(c)), ''
    else:
        glyph, style = '', 'background:lightgrey; '
    code = f'<code>U+{c:04X}</code>'
    if names:
        name  = unicodedata.name(chr(c), 'no name')
        code += f'<br><span style="font-size:70%">{html.escape(name)}</span>'
    return (f'<td style="{style}font-size:150%; text-align:center">{glyph}</td>'
            f'<td style="text-align:left">{code}</td>')


# %% [markdown]
# ## Building the Table
#
# ### The Function `unicode_table`
#
# The function `unicode_table(first, last, columns, names)` returns an HTML table that shows all characters with
# code points from `first` up to and including `last`.  Every row of the table shows `columns` characters.
# If `names` is `True`, the table also shows the names of the characters.  For many characters, e.g. the
# letters of the Latin alphabet, the names do not tell us anything new, so by default they are not shown.
# - `codes` is the list of all code points that are to be shown.
# - The header of the table contains the column titles `Glyph` and `Code` once for every character in a row.
# - The list comprehension that computes `rows` splits the list `codes` into slices of length `columns`.
#   Every slice is turned into one row of the table.  The last row might be shorter than the other rows.

# %%
def unicode_table(first, last, columns=8, names=False):
    codes  = list(range(first, last + 1))
    header = '<tr>' + '<th>Glyph</th><th>Code</th>' * columns + '</tr>'
    rows   = [ '<tr>' + ''.join(cell(c, names) for c in codes[i:i+columns]) + '</tr>'
               for i in range(0, len(codes), columns)
             ]
    return HTML('<table>' + header + ''.join(rows) + '</table>')


# %% [markdown]
# ## Trying it Out
#
# We start with the printable characters of the *ASCII alphabet*, which are the characters with the code
# points from $32$ up to $126$.  Compare this table with Table 1.1 of the lecture notes.

# %%
display(unicode_table(32, 127))

# %% [markdown]
# The Greek letters start at the code point `U+0391`.  Here, we also show the names of the characters.  Note that there is no character with the code point
# `U+03A2`: this code point is not assigned, so its cell is grey.  The lower case letter `ς` at `U+03C2` is the variant of `σ` that
# is used at the end of a word, so there is no need for a corresponding capital letter.

# %%
display(unicode_table(0x0391, 0x03C9, names=True))

# %% [markdown]
# Unicode also contains many mathematical symbols.  Some of the most important ones are found in the block
# *Mathematical Operators*, which starts at the code point `U+2200`.

# %%
display(unicode_table(0x2200, 0x225F, names=True))

# %% [markdown]
# The *CJK Unified Ideographs* are Chinese characters, which are also used in Japanese and Korean.  This block
# starts at `U+4E00`.  The first of these characters is `一`, the Chinese character for the number $1$.  We do
# not show the names here, since they only contain the code point, e.g. `CJK UNIFIED IDEOGRAPH-4E00`.

# %%
display(unicode_table(0x4E00, 0x4E3F))

# %% [markdown]
# Unicode also contains a large number of *emojis*.  The block *Emoticons* starts at `U+1F600`.  Note
# that these code points are bigger than $2^{16} = 65\,536$, so they need more than $4$ hexadecimal digits.

# %%
display(unicode_table(0x1F600, 0x1F64F, names=True))

# %% [markdown]
# ## Cuneiform
#
# Finally, Unicode also covers historical scripts.  *Cuneiform* is one of the oldest known writing systems.  It
# was used in Mesopotamia for more than 3000 years, starting around 3400 BC.  The characters were pressed into
# clay tablets with a reed stylus, which gives them their wedge-shaped look (Latin *cuneus* means *wedge*).  The
# block *Cuneiform* starts at `U+12000`.  The next cell shows the first $100$ characters of this block.  We do
# not show their names: names like `CUNEIFORM SIGN A` are only the labels that Assyriologists use for these
# signs, not translations.  Most signs have several readings, which depend on the language and the context.
#
# **Note:** Your browser needs a font that contains these characters, e.g. *Noto Sans Cuneiform*.  Otherwise,
# the characters are shown as empty boxes.

# %%
display(unicode_table(0x12000, 0x12063))

# %%
