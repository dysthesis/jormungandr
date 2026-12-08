= Small notebook

Keep lower and UPPER words distinct. Use *bold* for the key point and
_emphasis_ for a side comment (or a [bracketed note]).

== Entries

- One entry, already READY.
- A second entry with $x^2 + y^2$.
- A third entry with `inline()` code.

#let label(name) = [READY: #name]
#label("lower")

#table(
  columns: 2,
  [name], [status],
  [left], [READY],
)

== Unfinished edits
#let unfinished = (1, 2,
#let caption = "stray
