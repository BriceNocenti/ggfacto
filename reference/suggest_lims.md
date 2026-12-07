# Suggest the Limits of a Graph, and Say Which Points Fall Outside

A graph whose cloud is crushed at the centre by a few far points cannot
be read. Before interpreting it, check its frame: `suggest_lims()`
proposes \`xlim\` and \`ylim\` holding the active levels, and says what
each point outside is, and what to do:

- **an active level standing alone**, far from the others on its side of
  an axis, that weighs little in its variable or makes much of the axis
  by itself: the axis may be that level's (a specific axis). Review the
  active variables — merge the rare level, or make it supplementary —
  and redo the analysis before reading it;

- **an active level standing alone** that the analysis means to keep:
  frame the graph on the other levels;

- **a supplementary level, a cluster or a point of the cloud** far from
  the active levels: frame the graph on the active levels.

With \`out_lims_move = TRUE\`, the graph draws each level outside the
frame on its edge, with an arrow pointing to where it really lies; the
points of the cloud outside are not drawn.

## Usage

``` r
suggest_lims(res, ..., axes = c(1, 2), gap = 2, lang = NULL)
```

## Arguments

- res:

  An analysis, as given to
  [`ggfacto`](https://bricenocenti.github.io/ggfacto/reference/ggfacto.md).

- ...:

  The other arguments of the graph, as given to
  [`ggfacto`](https://bricenocenti.github.io/ggfacto/reference/ggfacto.md)
  (\`data\`, \`sup_vars\`, \`clust\`, \`profiles\`...), so the
  diagnostic sees the points it draws.

- axes:

  The two axes drawn.

- gap:

  How far from the centre an active level must stand to be isolated, as
  a multiple of the distance most active levels stay within (their 80th
  percentile).

- lang:

  The language of the printed diagnostic, as in
  [`ggfacto`](https://bricenocenti.github.io/ggfacto/reference/ggfacto.md).

## Value

A list of class \`ggfacto_lims\`: \`xlim\` and \`ylim\`, the frame
proposed (\`NULL\` when every point fits), and \`outside\`, a data frame
of the points outside it — variable, level, role, share of its variable,
coordinates, contributions to the two axes, and \`diagnosis\`:
\`"rare"\`, \`"axis"\` or \`"keep"\` for an isolated active level,
\`"sup"\`, \`"clust"\` or \`"profile"\`. Printed, it says what to do,
and the call to draw the frame.

## Examples

``` r
# \donttest{
data(tea, package = "FactoMineR")
res <- multiple_correspondence_analysis(tea, c(breakfast, tea.time, evening, lunch, dinner,
                                               always, Tea, How, sugar, how, where))
lims <- suggest_lims(res, data = tea, sup_vars = SPC)
lims
#> Axes 1 and 2: frame proposed, xlim = c(-1.4, 1.2), ylim = c(-0.6, 1.2).
#> - where: tea shop (-0.84 ; 2.28, 10.0 %) -- an active level standing alone, which makes much of the axis: the axis may be this level's. Review the active variables before reading it.
#> - how: unpackaged (-0.47 ; 1.98, 12.0 %) -- an active level standing alone, which makes much of the axis: the axis may be this level's. Review the active variables before reading it.
#> - 3 points of the cloud (1.00 % of its weight) fall outside: they are not drawn.
#> Draw it with xlim = c(-1.4, 1.2), ylim = c(-0.6, 1.2), out_lims_move = TRUE: each level outside sits on the edge, with an arrow pointing to where it really lies.
ggfacto(res, data = tea, sup_vars = SPC, xlim = lims$xlim, ylim = lims$ylim,
        out_lims_move = TRUE)

# }
```
