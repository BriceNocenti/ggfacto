### Phase 1 — clean start

#### Phase 1a — clean dependency tree

Installing ggfacto with its `Suggests` went from **164 packages / 243.7 MB to 133 / 203.7 MB** (-31 packages, -40.0 MB, four fewer compiled from source), `R CMD check` clean at 0/0/0. `finalfit` and `gridExtra` had no call sites left once `pers_or_plot()` went, and were the bulk of it at 27 packages. `ggforce` drew exactly one thing, the PCA correlation circle, now a `geom_path()` — which also fixed a latent waste: `geom_circle()` evaluated its aes once per row of the plot data, so that circle was drawn eleven times over. `stringr` and `stringi` went behind a vendored base-R shim in `R/utils.R`. Undeclared `grid` became `ggplot2::arrow` (a re-export of the same function); `scales`, `stats` and `grDevices` moved from `Suggests` to `Imports`, where their unguarded use always belonged; `ggplot2` rose to `>= 3.4.0`, and **R to `>= 4.1.0` — the declared floor was 4.0.1, but the package already used `|>`, so it could never have installed there.**

A shim rather than a hand conversion because ~20 of the 188 stringr sites diverge in base R, measured not assumed: `cleannames_condition()`'s lookaround makes `gsub()` *error* without `perl = TRUE`; four sites use `str_c()`'s `NA` as a guard that `paste0()`'s `"NA"` would defeat; `regmatches()` returns a vector shorter than its input on a non-match; `formatC()` errors on a vector `width` and cannot pad with anything but space or zero. The shim keeps stringr's semantics exactly, which turned all 188 sites into a namespace strip, and `tests/testthat/test-str-shim.R` pins it with 42 assertions. Padding has its own block: it aligns tooltip numbers under a monospace font.

⚠ **The `%>%` to `|>` migration was the trap, not the strings.** It left **25** magrittr `.` placeholders in `purrr::keep`/`discard`/`set_names`/`map_if`, not the three a pre-flight regex predicted, and a second parse-tree scan missed them too (sibling `~` lambdas cleared the ancestor check). They fail *quietly*: the package-level `. = NULL` binding turns a stranded placeholder into a wrong answer instead of an error. `R CMD check`'s examples caught the first, a full unfiltered parse-level scan the rest; they are now `(\(x) ...)()` mid-chain and plain lambdas as predicates. `magrittr` itself stays one deprecation cycle — every internal use is `|>`, but `%>%` is still re-exported, and it costs 0 MB.

Verification was a golden snapshot against a pristine `HEAD` extracted with `git archive`: 26 entries over `tea`, `mtcars` and `gss_cat`, deliberately including the `sup_vars` / `tooltip_vars` / `keep_levels` / `discard_levels` / `active_tables` / `cah` argument paths, since the plain calls reach none of the placeholders. **25 of 26 came back byte-identical**; the one diff, `pca_cor_circle`, is the intended ggforce change and was checked geometrically — both trace the unit circle through the same 361 unique points at radius exactly 1.0. `test-non-ascii.R`, copied from tabxplor, earned itself immediately by catching a literal U+202F typed into a test. Two pre-existing deprecations were left alone as out of scope: the `size` aesthetic for lines, and `select(cah)` on an external vector.

#### Phase 1a2 — one file per subsystem

`R/geometrical_data_analysis.R` was 7057 lines holding every user-facing function, which made a "Repository Map" of two files document nothing. It is now **eleven files plus `utils.R`**, cut along the section markers the file already carried, each with a `# PURPOSE / # ROLE / # KEY CONSTRAINTS` header. Pure code motion: signatures, defaults and bodies are untouched.

**Verification was a function-body digest, not a golden snapshot** — exhaustive where a snapshot samples. `HEAD` was extracted with `git archive`, both trees `sys.source`d into separate environments, and every object `deparse()`d and diffed. Result: **44 of 48 shared functions byte-identical**, and the four that differ differ only by the three intended edits. Upstream of that, the split itself was proved by partitioning the file into ranges that provably cover `1..7057` exactly once, then checking that every non-blank line reappears, in order, in the right destination — 5614 of 5614. A 31-call runtime sheet over `tea`/`mtcars`/`gss_cat` covered the argument paths a plain call cannot reach (`sup_vars`, `active_tables` both values, `tooltip_vars*`, `keep`/`discard_levels`, `cah`, the `xlim`/`ylim` no-repel branch, `ggmca_data()` → edit → `ggmca_plot()`), all green; `devtools::test()` 54/54; `R CMD check` 0/0/0.

⚠ **The one trap the split sprang**: `@describeIn ggmca` names the merged help topic after whichever block roxygen reads first, and roxygen reads files in C-locale order — so `mca-plot.R` sorting before `mca.R` silently renamed the topic to `ggmca_plot` and reordered its usage section. The fix is the file name: `mca.R` became **`mca-data.R`**, which is also the truer name, and `mca-plot.R`'s header states the constraint.

Carried in the same pass, all verified against the pre-existing `man/` byte-for-byte: two `\link[stringr]{}` cross-references that had shipped unresolvable since stringr left in 1a; `ggsave2()`'s `exists("plot$heigth_width_ratio")`, which tests for a variable of that literal name and is therefore always `FALSE`, so the aspect-ratio branch never fired — fixed, and the misspelt field renamed `height_width_ratio` at all six sites; `man/tabxplor-data.table.Rd`, copy-pasted from the sibling package, now `ggfacto-data.table`; and the two `"Title Scale color…"` roxygen titles left by the RStudio skeleton. `outlims()`, defined twice byte-identically inside `ggmca_plot()` and `ggca()`, is one internal in `render.R`.

**About 850 lines of dead code and dev scratch went** (`R/` is 7704 lines down to 6981, and that is with 117 lines of new file headers added), each checked for call sites first: `PCA_princ_coord_in_base()` (its Le Roux notation key survives, duplicated verbatim, in `pca-3d.R`), `fct_clean()`, and `utils.R`'s whole colour block — `material_colors_lighter()`, which only comments referenced, `rgb2hsl()`/`hsl2rgb()`, which only it called, and 185 commented-out lines of vendored `plotwidgets`. `utils.R` went 647 → 247 lines. The commented-out scratch calls between functions (`ggmca_cah()`, `theme_ac()`, the `# axes = c(1,2)` debugging preambles, chains naming datasets that no longer exist) went with them. The README stopped teaching `%>%` while NEWS deprecates it, and lost the `marical` typo. The comments/code ratio fell from **0.36 to 0.27** — still over the 0.2 target the documentation ecosystem sets, and what remains is real commented-out alternatives inside `ggpca_3d()` and `ggmca_3d()`, which need reading rather than a sweep.

**Left standing deliberately**, as design decisions rather than slips:

- ⚠ **`ggsave2()` is broken under ggplot2 4.0** — and was already broken at `HEAD`, verified by running the same sheet against the pristine tree. `append()` turns the S7 ggplot into a plain list wearing `c("gg", "ggplot")`; `print()`, `+` and `ggi()` still work on that, `grid.draw()` does not. The real fix is to stop smuggling render hints through `append()`.
- **Four exports default an argument to itself** — `res.mca = res.mca` on `ggmca_initial_dims()`, `ggmca_with_base_ref()` and `mca_interpret()`, `res.ca = res.ca` on `ggca()`. Harmless when supplied, but omitting the argument gives "promise already under evaluation" instead of "argument is missing".
- **`ggpca_3d()` is 1227 lines in one function**, and `pca-3d.R` is only that function. Splitting a function is not a file-organisation task.
- **`vignettes/` still does not exist**, though the documentation ecosystem names it as a layer.



#### Phase 1b — a real test suite

`tests/testthat/` went from 2 files / 54 assertions guarding only the string shim and the ASCII rules, to **7 files / 213 assertions** covering every exported entry point, running in about 30 s. Fixtures are memoised in `helper-fixtures.R` and built on **`tea[1:6]`, never `tea[1:18]`**: the tooltip crosstabs are quadratic in the number of active variables, measured at 1.2 s against 10.4 s, and six active variables reach every code path eighteen do.

**The roadmap's premise for this phase was half stale, and checking it first changed the work.** A full AST scan of `R/` — walking every parse tree, discounting `~` and `\(.)` scopes — found **exactly one** bare `.`, the `. = NULL` declaration itself: 1a's 25 stranded placeholders are all gone, so the argument matrix is regression prevention rather than bug-hunting. Of the three "broken call shapes", two (`ggmca_data(cah =)`, `HCPC_tab(clust =)`) already worked and had simply been called wrongly by 1a's harness; only `ggmca_with_base_ref()` failed, because its signature was `(res.mca, axes, keep)` and a sibling-shaped call bound a 300-row data frame to `axes`.

**Writing the tests turned up five defects the roadmap did not list**, each fixed rather than pinned, since a test that locks in a bug is worse than no test:

- **`ggmca_initial_dims(keep =)` was a hard error** — `keep()` unqualified at a site where `purrr` is not imported, so a documented argument died with "could not find function". Shipping since 0.3.2.
- **`ggmca_initial_dims()` could not render an all-binary MCA at all** — the `x*` columns are one per level of a variable *group*, so a battery of yes/no items (the ordinary MCA input) never yields an `x2`, and both branches plot `x2` against `x1`. The guard existed in the single-variable branch only; it is now hoisted above the branch.
- **The weighted `n` was printed even when it equalled the unweighted one.** Inside one `mutate()`, `count` had already become the string `"n: 36"` before `if_else(count == wcount, ...)` compared it to a number, so the condition was always `FALSE`. Both branches now compare the `*_base` columns, and the documented invariant — a tooltip states the weighted n only when it differs — is finally true.
- **Four exports defaulted an argument to itself** (`res.mca = res.mca` ×3, `res.ca = res.ca`), so omitting it gave "promise already under evaluation" instead of "argument is missing".
- **`cah`'s roxygen invited the wrong call.** It reads as "pass the clusters"; passing them hit `cah %in% sup_vars` and died on "the condition has length > 1". `cah` is now documented as a column *name* and guarded with a message that says so.

**The plot-object seam is fixed, not deferred.** `ggmca_plot()`/`ggca()` built their result with `append()`, which flattens the S7 ggplot into a plain list wearing `c("gg", "ggplot")`: `ggplot_build()`, `grid.draw()` and therefore `ggsave2()` stopped dispatching, and `print()` drew only as a side effect of `print.default()` recursing into the nested plot — while dumping the whole list to stdout. The three hints now ride as **attributes** (4 write sites, 4 read sites), the object stays a real ggplot, all four generics work again, `print()` is silent, and the hints survive `+`.

**One name per thing across the MCA family.** The microdata is `data` everywhere (it was already the majority: `MCA2`, `PCA2`, `HCPC_tab`, `mean_sd_tab`, `ggmca_initial_dims`) and the plot model is `plot_data`. That pairing was forced: `ggmca_plot()`'s first argument was itself called `data`, and since `ggmca()`'s signature is `ggmca_data()`'s plus `ggmca_plot()`'s with no overlap, renaming `dat` alone would have given `ggmca()` two `data` arguments. `ggmca_with_base_ref()` gained `data` in second position, where callers expect it. All four old spellings are **soft-deprecated, not removed**: routed through one shared `renamed_arg()` helper in `utils.R` that warns once per session, the way `lifecycle::deprecate_soft()` does without taking the dependency. Old names sit last in each signature so no positional call can reach them, and a bare numeric in `ggmca_with_base_ref()`'s new `data` slot is routed back to `axes` — a data frame is never an `axes` and a bare numeric is never microdata, so the two are told apart safely.

**Verification was a 41-entry behaviour digest** over `tea`/`mtcars`/`gss_cat`, captured from the pristine tree before any edit and diffed after: the argument matrix, the fitted-object slots, all five table functions, and the *built* layer data of ten graphs (built, not the object, so the comparison survives the seam change). **40 of 41 came back byte-identical**; the one change is `ggmca_initial_dims()` going from error to a working plot. Two vacuous paths were caught by the digest itself — `tooltip_vars` and `tooltip_vars_1lv` are byte-identical to a plain call without `active_tables`, which is exactly the trap the argument matrix exists to document.

**Three more defects the plot tests turned up, all fixed.** `type = "points"` sized by `wcount`, which existed only once a tooltip table had been built, so a plain call failed; `wcount` is now derived from the column margin whenever the crosstabs do not supply it — `marge.col * (n active variables) * population`, verified to reproduce the crosstab figure exactly — and the central point takes the population as its weight. `type = "numbers"` mapped `label = .data$numbers`, a column nothing in the package ever creates, and so failed in **every** configuration; it never worked, nothing can depend on it, and it is removed from the `type` vocabulary rather than left as a trap. And `.data$x` inside a tidyselect context (`select`, `pull`, `relocate`, `nest`, `unnest`, `pivot_longer`, `dplyr::vars`) is deprecated by tidyselect 1.2.0: **59 sites** across six files, found with a paren-aware scanner rather than a line grep, because many calls span lines and several wrap the selection in `c(-x, -y)`. Data-masking `.data$x` — inside `mutate()`, `filter()`, `aes()` — is correct and untouched. ⚠ The distinction that matters: `dplyr::vars()` is a selection, **`ggplot2::vars()` is data-masking**, so `facet_wrap(vars(.data$lvs))` must keep its `.data$` or it facets by a constant string. The scanner conflated the two and was caught by reading its diff, which is the only reason this note exists. The suite's warning count fell from 330 to 38, the remainder being unrelated ggplot2 scale warnings.

**Verification of those three was a tolerant object-level diff against a `git archive` of pristine `HEAD`**, not a hash: 20 cases loaded into separate sessions and compared column by column with `all.equal`. Exact hashing turned out to be the wrong instrument — the *same* pristine tree run twice in two processes differs bitwise by ~7e-15 in the MCA coordinates, which is FactoMineR/BLAS non-determinism, not a change. Under tolerance the only differences are the intended two: `vars_data$wcount` newly present or newly filled (15 cases), and the profile `interactive_text` losing its redundant weighted-n line (3 cases). All five table functions and every coordinate came back identical.

#### Phase 1c — drop kableExtra, render html tables with tabxplor

`mca_interpret(type = "html")` was the package's last kableExtra consumer and the last place "tables are tabxplor's job" was broken. The ten `kableExtra::` calls and the `new_group` / `last_row` / `totrows` / `questions` index arithmetic that fed them are gone, replaced by two internals in `R/tables.R` — `mca_interpret_tab()`, which builds a `tabxplor` table, and `mca_interpret_legend()` — plus one `tab_html()` call. **-4 packages / -5.4 MB, measured: `kableExtra`, `rstudioapi`, `svglite`, `textshaping`**, taking the tree to 129 packages / 198.3 MB. `R CMD check` 0/0/0.

⚠ **The phase's stated premise was wrong, and checking it first changed the work.** The roadmap and `dev/dependency-audit.md` both said `tab_html()` "silently degrades to an unstyled table" on anything but a pure `fmt` tibble, so the html branch would need a shape it could not keep. It does not: `tab_render_vars()` asks only for one `fmt` column and one factor column, and **character columns sitting between `fmt` columns are carried through and styled normally**. The first probe that suggested otherwise was missing a `role = "level"` index column, not tripping over the character columns. So no tabxplor patch was needed, and the level-name columns stayed exactly where they were.

**Three kableExtra hacks became native semantics.** The two-line `Axe 1: 18.4%` / `of variance` label cell is a real `rowspan` cell on a declared index column (`tabxplor::new_lvl()`); the blanked repeated `Question` and the rules around it come from the row model; and `row_spec(totrows, bold)` is `row_kind = "total"` **plus `ref = "tot"`** — `row_kind` alone draws the rules but leaves the row greyed, since the bold-black anchor is decided by `get_reference()`, which reads `ref`.

**The table was rebuilt around the axis, not around the question.** Making `Axe` the row *variable* (`role = "var"`) and the question its level buys two things at once, both from tabxplor's own rules: a row variable's name is written once per block in a column of its own, and only the innermost label column draws the thick rule — so the table has **one rule per axis instead of one per question** (4 instead of 44 on `tea`'s eighteen variables), and the heading carries the axis's raw percentage and Benzecri's modified rate (`Axe 1: 9.9% of variance (mod. 57%)`), which gives `benzecri_mrv()` its first internal caller. ⚠ That heading is **wrapped, not rotated**: `tab_vname_plan()` turns a name only when it fits the block's vertical capacity, ~1.75 characters per row less one, so a 34-character heading would need a 20-row block and never gets one. Wrapping bounds the column at 13 characters (`TX_VNAME_MAX`) anyway, which is what the width worry was about. A question's positive and negative levels now face each other on **one row**, padded to the longer side when a question keeps several levels on one: 44 rows to 28 on `tea`, axes 1:3, with nothing lost. ⚠ The packer keys on the two contribution columns, never on the level names — the `All levels` row carries both figures and no name, and keying on names emptied it.

**`pct` prints and `ctr` colours, and that separation carries two facts the old table could not state.** The colour is `color = "contrib"`, whose declaration carries `break_under` as well as `break_over` and whose own doc reads *"signed contribution to the chi-squared"* — so **negating `ctr` on the negative side puts that level on the red half of the same ×1/×2/×5/×10 ladder while the displayed percentage stays positive**. And the total row's `ctr` is the **mean** contribution, not the sum it displays: `color = "contrib"` grades every cell against the total row, so the ladder now states Le Roux and Rouanet's own threshold — the rule that decided which levels are in the table at all. A question's own contribution (and, with `spread = TRUE`, its spread) is written into every cell and shown once, through the per-cell `display` field and its `"blank"` token, so the figure is still there to sort or export. ⚠ `get_num()` follows the display, so a hidden repeat reads `NA` there; the value lives in `$pct`.

**New argument: `spread = FALSE`.** Opt-in, and it governs the html table only — the `type = "console"` tibble always carries every column, that path being unchanged by contract.

**The legend is ggfacto's own**, built by `mca_interpret_legend()` with `color_legend = FALSE`: tabxplor's generated sentence describes a crosstab's over- and under-representation *against independence*, which an axis has no notion of. The swatch classes and the break values are read from tabxplor at call time (`get_color_breaks()`), so the words cannot drift from the palette. Hover tooltips are off: every figure already has a cell of its own.

⚠ **Two tabxplor findings, neither worked around badly.** A `tab_var` column whose **name contains a space** silently loses its `rowspan` and repeats down every row, and an empty name errors inside `tab_label_runs()` — the axis column is therefore named `Axe`, not `" "` as the kableExtra table had it. And a hand-built table needs `meta = list(render_extras = list(n = "no"))`, or tabxplor materialises a synthetic empty base-count column at render time. `<ctr>` as the column's unit tag was investigated and **deliberately not implemented**: the tag follows the displayed token, so it needs `display = "ctr"`, which prints the signed value (`-20%`); `pct_type = "none"` gives `<%>` but costs the total row its colour reference.

**Verification.** The console path was proved unchanged by a six-cell digest (`tea[1:6]` and `tea[1:18]` × `axes` 1, 1:2, 1:3, 1:5) captured from a `git archive` of pristine `HEAD` and re-run after the edit. Bitwise comparison is the wrong instrument here, as Phase 1b already found: **pristine `HEAD` compared with itself across two processes is 0/6 bit-identical**, and 5/6 equal within 1e-10 — and `HEAD` vs the new tree has exactly the same profile, the one loose entry (`tea[1:18]`, axes 1:5) being unstable at `HEAD` too, at the same magnitude. The suite went from 213 to 241 assertions, the ten new ones covering the packing, the two `pct`/`ctr` invariants, the display blanking, the `spread` argument, and `tab_render_vars()` not degrading — the single predicate that decides whether the table styles at all. ⚠ The first blanking test was **vacuous**: `tea[1:6]` is a battery of binary items, so every question packs to exactly one row and nothing is ever a repeat. It needs multi-level variables and a third axis, which is what `fx_mca_multi()` is for; the binary case is now pinned as its own fact.

#### Phase 1d — a knitted widget writes itself to its own file

An interactive graph embedded inline is a raw HTML block of several megabytes **on one line**, which is what pandoc's markdown reader handles worst: a bookdown book merges every chapter into one file, and `formations_stat`'s M2 book reached 30 GB of resident memory and killed the machine. Setting `options(ggfacto.widget_dir = "auto")` now makes every widget the package returns write itself to `widget_<chunk label>.html` under the chunk's `fig.path` and put an `<iframe>` in the document instead. That book's merged markdown fell from megabyte-long lines to under 4 000 characters, and its peak memory to **4.2 GB**.

**One new file, `R/knit.R`**, holding the seam: `as_ggfacto_widget()` tags what `ggi()`, `ggmca_3d()` and `ggpca_3d()` return, and `knit_print.ggfacto_widget()` (registered in `.onLoad()`, so knitr stays a `Suggests`) writes the page. Unset, the option changes nothing and the widget is embedded as before. Interactive display is untouched.

**The geometry is resolved in R, once.** The frame gets `width:100%` and an `aspect-ratio` taken from the plot's own `height_width_ratio` — the attribute of the plot-object seam, which is what keeps an analysis' axes isotropic. Without one (the 3D plots) the chunk's `fig.width`/`fig.height` decide; `out.width` counts only as a percentage. No JavaScript negotiates anything.

⚠ **Three silent traps, all pinned by `test-knit.R`.** The tag goes **after** the widget's name class and **before** `htmlwidget`: prepending breaks `htmlwidgets`, which reads `class(x)[1]` to find the JavaScript binding, and the page comes out blank; appending lets `knit_print.htmlwidget` win the dispatch. `resolveSizing()` reads the **top level** of `sizingPolicy` for a standalone page and the `browser` scope only for the resizing script, so both must be set or the page keeps a 960×500 box. And every dependency is **renamed with a `ggfacto-` prefix**, because htmltools resolves a name clash by keeping the highest version: plotly asks for jQuery 3.5.1 while a gitbook template ships 3.6.0, and the page pointed at a directory that never existed.

**The page is assembled from htmltools primitives, not `saveWidget()`.** `saveWidget()` insists on copying the libraries into a directory *below* the page — 23 MB beside each graph, or 8.3 MB per graph self-contained, pandoc base64-encoding the fonts. Rewriting each dependency's `src` as an `href` renders the same tags with no copying; shipping the files is the document's job, done by handing them to knitr as chunk metadata. Where they land is `options(ggfacto.widget_lib_dir)`, relative to the document, default `"libs"` (bookdown). Get it wrong and the page **says so** instead of showing an empty frame.

**Removed:** `ggi(iframe = )`, `ggi(pixel_width = )` and the `widgetframe` dependency — a pym.js frame whose height was negotiated in JavaScript, on an unmaintained package, and whose own documentation warned it produced a blank graph under rmarkdown. `ggi(savewidget = TRUE)` now writes **one** standalone file instead of an inseparable pair.

---

#### Phase 1e — une famille de tableaux-résumés, lisibles par une IA

Demandé par `formations_stat` (phase 1u) : l'exploration d'enquête par IA s'arrêtait à la porte de
l'analyse géométrique, faute d'une sortie qu'une machine puisse lire — un plan factoriel se juge sur
une figure, là où `tab_md()` rend un tableau en texte. Suites vertes : `ggfacto` **333** (241 avant),
`R CMD check` 0/0/0 ; `tabxplor` **4 677**, `check` 0/0/0.

**Trois contrats pour une même famille en sont devenus un.** `mca_interpret()` était la seule fonction
qui *rendait*, avec un `type = c("html","console")` qui ne ressemblait à rien d'autre ; `pca_interpret()`
et `HCPC_tab()` rendaient un tableau et laissaient l'appelant l'imprimer. Les cinq rendent désormais
**un** tableau `tabxplor`, marqué de la sous-classe que `new_tab(class =)` prévoit, et le format est une
décision de *print* : `options(ggfacto.print = "html" | "md" | "console")`. Ce qui se pipe, se filtre et
s'exporte reste donc un tableau — les cinq `pca_interpret(acp) |> tab_html()` d'un cours continuent de
marcher — et un `.md` s'obtient par le geste habituel, `|> tab_md(css = FALSE, print = FALSE)`.

**`ca_interpret()` est neuve, et elle enseigne ce que l'AC n'enseignait pas.** Un chapitre d'AC lisait
jusqu'ici deux tableaux de contributions faits à la main, **sans cos² ni signe des coordonnées** : le
côté de l'axe se lisait sur le graphique seulement. La fonction est le miroir exact de `mca_interpret()`
et partage son constructeur, `gda_poles()`. ⚠ **Le seuil est une propriété de l'ENSEMBLE, pas du
tableau** : les lignes et les colonnes d'une AC somment chacune à 100 % de la variance de l'axe, sur un
nombre de points différent, donc une moyenne commune garderait trop de l'un et trop peu de l'autre.
Chaque marge a son seuil et sa ligne de résumé.

**`complete = TRUE` ouvre la coordonnée et le cos², une colonne par nombre.** Une cellule composée
`ctr (coord ; cos²)` a été examinée et écartée : `fmt` est un enregistrement **typé** sur un
pourcentage, une moyenne ou un effectif, et aucun de ses champs n'a pour unité une coordonnée
factorielle — chacun rendrait `0.83` en « 83 % » ou avec les décimales du contrib, et un `fmt` ne porte
qu'un `digits`. Une colonne par nombre garde à chacun son unité, ses décimales et son échelle, et
n'ajoute aucun *token* à `tabxplor`.

⚠ **Un nombre est normalisé AVANT que tabxplor le gradue.** `ctr` porte le **multiple de la contribution
moyenne** — négatif du côté négatif — et toute ligne de résumé porte exactement 1. Les couleurs sont
identiques à celles d'avant (`ctr/moyenne` dans les deux cas), mais un tableau portant **plusieurs**
lignes de résumé — une par axe, ou une par marge — ne peut plus se graduer contre la mauvaise, ce qui
était une ambiguïté silencieuse dès que deux axes étaient demandés.

⚠ **Seul ce qui a une échelle est coloré, et l'épreuve sur du vrai matériel l'a tranché.** Sur une ACM
de neuf questions binaires, la coordonnée graduée sur l'échelle de l'écart-type (0,1 / 0,2 / 0,4 / 0,8)
sortait **entièrement** au cran maximal — une coordonnée d'ACM vaut couramment 1 à 3 écarts-types — et
le cos² coloré contre les **50 %** de la règle d'ACP sortait **entièrement rouge**, les modalités
retenues allant de 10 % à 48 %. Un nuage d'ACM a des dizaines d'axes : le seuil ne s'y transporte pas.
Les deux colonnes s'impriment donc **sans couleur** en ACM et en AC, et se lisent par comparaison entre
les points affichés ; l'ACP les garde toutes les deux, parce que la coordonnée y **est** une corrélation
et que le seuil y a un sens. Le seul seuil absolu qu'ait un axe factoriel est celui de la contribution.

**Les valeurs propres voyagent sous le tableau**, en tableau subordonné (`meta$footer_tabs`, la phase 5
de `tabxplor`) : % expliqué, % cumulé, taux modifié de Benzécri et son cumul, plus la règle du choix des
axes écrite en toutes lettres. Un tableau, pas un barplot — un pourcentage cumulé ne se lit pas sur une
barre, et c'est lui que les trois règles enseignent. `benzecri_mrv(fmt = TRUE)`, exporté sans appelant
depuis toujours, en a enfin un. ⚠ `res$eig` s'arrête à `ncp` : un taux modifié calculé sur un ensemble
tronqué cumule à 100 % du mauvais total, et le pied le **dit** au lieu de le taire.

**Un défaut préexistant trouvé au passage : `pca_interpret(axes = 1)` échouait.** Un seul axe ramène une
matrice à un vecteur nommé, la colonne s'appelle alors `value`, et le remodelage qui suit ne trouve
rien — une erreur, au dernier pas, sur l'appel le plus ordinaire qui soit. Le triplet est désormais
**construit** par axe au lieu d'être remodelé : les noms ne dépendent plus des données.

**`eig = FALSE` est né du cours.** Un chapitre réimprime le même résumé dans quatre ou cinq sections
successives pour le commenter colonne par colonne : le bloc des valeurs propres serait apparu autant de
fois. L'argument est sur les trois fonctions.

**La légende perd ses pastilles de couleur, et c'est un correctif.** `mca_interpret_legend()` écrivait
`<span class="p1">×1</span>` dans `subtext` — du html brut qui fuitait tel quel dans un `.md` et dans un
`.xlsx`, `subtext` étant figé à la construction, avant que le médium soit connu. La phrase est désormais
sans balise et juste dans les trois médias ; les seuils continuent d'être lus par `get_color_breaks()`.

**`mean_sd_tab()` entre dans le dispositif.** Elle rendait un tibble de nombres bruts, sans `fmt` : elle
rend `variables | n | mean | sd | sd/mean` en colonnes `tabxplor`, **un seul enregistrement imprimé
trois fois** — l'écart-type et le coefficient de variation sont des jetons que tabxplor DÉRIVE de la même
variance, donc rien n'est stocké deux fois et les trois colonnes ne peuvent pas se contredire.

**`R/interpret.R` est neuf** (la famille et ses internes partagés) ; `R/tables.R` garde les deux tables
qui décrivent les données. `.onLoad()` cesse de faire `options("x" = NULL)`, qui *retire* une option au
lieu d'en poser une : chaque lecteur énonce son propre défaut, ce qui rend « non posée » distinguable et
permet à `ggfacto.print` d'être html sans dépendre de `tabxplor.print`.

**Ce que la phase n'a pas fait.** Pas de barplot d'éboulis, et pas d'image dans un `.xlsx` : `tab_xl()`
n'a aucune couture pour insérer un graphique et `openxlsx` n'est pas une dépendance. ⚠ Un `tab_md()`
écrit à la main a besoin de `color_legend = FALSE` — la légende engendrée par tabxplor parle de
contribution au chi², ce qu'un axe factoriel ignore ; les méthodes de ggfacto la coupent d'elles-mêmes,
et la console, elle, la garde (elle est toujours terse et n'a pas d'interrupteur).

#### Phase 1f — affiner les tableaux-résumés, et les traduire

Relecture du *maintainer* sur la famille livrée en 1e : des étiquettes de type pillar qui disaient
faux, des légendes trop bavardes, un seuil de contribution non paramétrable, des noms de colonnes
opaques, et aucune version française. Suites vertes : `ggfacto` **377** (333 avant), `R CMD check`
0/0/0 ; `tabxplor` **4 704** (4 677 avant), `check` 0/0/0.

**Chaque étiquette de type dit désormais ce que la colonne somme.** `cos2` s'écrit `<row%>`, parce
qu'un cos² somme à 100 % **sur les axes**, c'est-à-dire le long d'une ligne de `$var$cos2` ; les deux
pourcentages de l'éboulis s'écrivent `<col%>`, parce qu'ils somment sur les axes empilés ; et
`eigenvalue` s'écrit `<var>`. ⚠ Cette dernière a demandé un correctif **dans `tabxplor`** : le jeton
`var` n'avait pas `geometry = "level"`, alors que son propre `sd` l'a, donc `display = "var"` sur une
colonne `level_mean` sortait `<mean-var>` — « la variance de la moyenne ». Une variance est un niveau,
pas une comparaison.

**Le seuil de contribution est un argument, et son libellé le suit.** `min_contrib = NULL` garde la
moyenne (Le Roux et Rouanet), `0` garde tout, un nombre garde ce qui contribue au moins autant, **sur
l'échelle affichée, en pourcentages**. La ligne de résumé s'appelle alors `Above mean ctr`,
`All levels` ou `Above 5%`. ⚠ **Un libellé qui nomme un ensemble qu'il ne totalise pas est la seule
chose que ce tableau ne doit jamais faire** : les trois formes sont donc calculées à l'endroit où le
filtre est appliqué, jamais écrites à côté.

**La légende passe de deux pavés à trois lignes, une par statistique.** Chacune donne le nom complet
et rien d'autre ; celles qui sont colorées ajoutent leur échelle en forme terse. Le « comment lire » —
quel pôle, quel signe, quelle taille — disparaît : il vit dans le cours et dans la référence `agd.md`
du skill, pas sous chaque tableau. `subtext` étant un vecteur, une ligne par élément suffit.

**Le tableau des valeurs propres devient lisible d'un coup d'œil.** `% variance` et `cumul.` sous un
`col_var` `Variance`, le taux modifié et son cumul sous `Benzecri` — deux blocs encadrés là où il n'y
avait aucun `col_var`, donc aucun filet. Une ligne `Total` dit ce que les axes totalisent. `n_axes = 8`
borne l'impression **indépendamment de `axes =`**, et au-delà la **dernière** ligne est montrée quand
même, précédée d'une ligne d'ellipse (`row_kind = "blank"`, le vocabulaire que `ROW_KINDS` a déjà) : le
lecteur sait toujours combien d'axes le nuage porte. La légende de pied disparaît — la règle du choix
des axes est un enseignement, pas une note de tableau.

**Une barre de données derrière `% variance`, et c'est une vraie barre html.** `tabxplor` gagne
`set_bars()` / `get_bars()` et une classe `.tx-bar` ; ce qui est inline sur le `<td>` est une
**longueur**, jamais une couleur, donc `theme = "auto"` reste entier et la règle du header de
`tab-css.R` est réécrite pour l'énoncer au lieu d'être contredite en silence.

**`pca_interpret()` absorbe `mean_sd_tab()`, qui est dépréciée.** `mean`, `sd` et `sd/mean` sont les
premières colonnes `fmt`, sous un `col_var` commun, **sans colonne `n`** : ce qui décrit les variables
et ce qui interprète les axes se lisent dans le même tableau, ce qui était la raison d'être de la
fonction. Et le `contrib` d'une ACP n'est plus coloré — la coordonnée à côté dit déjà quelles variables
bâtissent l'axe, et graduer un même fait deux fois est deux canaux saturés pour une seule lecture.

**Une colonne s'appelle `<statistique>_<col_var>`, et l'export retire le suffixe.** `coord_Axe 1`,
`contrib_Axe 1`, `cos2_Axe 1` dans le tibble — des noms uniques qu'on peut indexer — et un `coord` nu
sous un en-tête `Axe 1` en html, en markdown et en Excel. C'est `tab_col_var_header()` qui strippe,
exactement comme pour `Other_race`. ⚠ **Un défaut y a été trouvé et corrigé dans `tabxplor`** : la
comparaison portait sur le nom **enveloppé** (espaces fines insécables, `<br>` aux coupures) face à un
`col_var` brut, donc tout `col_var` contenant une espace laissait fuiter son suffixe dans l'en-tête.

**`crosstab =` disparaît de `ca_interpret()`, et `vars =` le remplace.** Le lecteur — humain ou IA —
demande les deux tableaux séparément, et la page de manuel dit lequel : `tab(..., pct = "row",
color = "contrib")`, des pourcentages colorés par la contribution, jamais `display = "ctr"`. ⚠ **Il
fallait quand même une entrée pour les noms des deux marges** : `FactoMineR::CA()` **détruit**
`names(dimnames())` de `call$X` comme de `call$Xtot`, même quand l'entrée était une `as.table()` aux
dimnames nommés. Sans `vars =`, les deux marges s'appelleraient `Rows` et `Columns` pour toujours.

**La traduction française est le dispositif de `tabxplor`, transposé au domaine `R-ggfacto`.**
`R/i18n.R` neuf, `po/R-ggfacto.pot`, `po/R-fr.po` (17 messages, tous traduits), le `.mo` committé,
`Config/potools/style: explicit`, `dev/update_translations.R`, et un `lang =` sur les trois fonctions.
⚠ **Le vidage de cache doit re-lier NOTRE domaine** : glibc indexe sur `(domaine, msgid)`, donc celui
de `tabxplor` laisse `R-ggfacto` en cache et la seconde bascule de langue d'une session ne fait rien.
⚠ **Ce qui est traduit est de la prose, jamais un nom** : la légende, l'en-tête d'axe, le libellé de la
ligne de résumé, `Rows`/`Columns`/`Total`. Un nom de colonne qui changerait avec la langue ne pourrait
plus être indexé — c'est aussi la règle de `tabxplor` (`dev/french_glossary.md`). ⚠ Un `%` littéral
dans un `msgstr` de `gettextf()` est lu comme une spécification de conversion : les trois chaînes de
format le doublent (`%%`), les `gettext()` gardent le leur simple. `test-i18n.R` éprouve chaque trait
**deux fois** — un bloc anglais non gardé, son jumeau français gardé par `skip_if_no_gettext()` —,
parce que `R CMD check` force une locale C où gettext ne traduit pas du tout.

**Un tableau subordonné s'imprime en *pipe table* en console.** `tabxplor` exporte `tab_pipe()` et
`print.tabxplor_tab()` s'en sert pour ses `meta$footer_tabs` : l'éboulis était un second
`tabxplor_tab` avec sa propre grille pillar, il est désormais une note, comme les tables de forme et
d'hypothèses le sont déjà.

⚠ **Deux défauts silencieux trouvés en relisant la page d'exemples à l'écran, et non en lisant le code.**
(1) Les trois colonnes qui ouvrent `pca_interpret()` étaient **entièrement vides** : le nom de champ
lu était `call$ecart.red`, qui n'existe pas — celui de `FactoMineR` est `call$ecart.type` —, et le
repli sur `NA` ne dit rien. L'instantané montrait les blancs et l'assertion « une seule variance pour
les trois colonnes » passait sur `NA == NA` : **un test de forme ne remplace pas un test de valeur**,
et la garde en éprouve maintenant une. L'écart-type est désormais **calculé** depuis `call$X` et
`call$row.w` plutôt que lu : `ecart.type` est le diviseur de normalisation, il vaut 1 pour toutes les
variables sous `scale.unit = FALSE`, et une colonne d'écarts-types qui n'affiche que des 1 est pire
qu'une colonne vide. (2) La barre de données ne s'affichait **jamais** — un défaut de `tabxplor`,
corrigé là-bas : `tab_wrap_text()` renomme les colonnes avant le rendu html, et la liste `bars`
gardait les noms bruts, donc `% variance` ne correspondait plus à rien. Son test de la phase 6
employait `"Married"`, un seul mot ; le nom du seul appelant réel en contient une espace.

⚠ **La crainte du *maintainer* sur les modalités multiples d'un même côté d'axe est infondée, et c'est
mesuré.** `gda_poles()` complète le côté court de `NA` (`k = max(nrow(pos), nrow(neg), 1)`), donc rien
n'est coupé : le livre rendu porte **trois** lignes de continuation — `JV` sur l'Axe 2, `RADIO` sur
l'Axe 3, `MUSIQUE` sur l'Axe 4 —, et sur l'Axe 1 les huit contributions positives affichées somment
exactement à la ligne de résumé. Seul défaut, cosmétique : rien ne relie visuellement une ligne de
continuation à la ligne du dessus — voir la phase 1g.

**Ce que la phase n'a pas fait, et pourquoi.** Le **cadre des légendes de `tabxplor`** n'est pas
construit : le *maintainer* l'a demandé **esquissé**, et il l'est dans
`~/github/tabxplor/dev/legend_and_side_tables.md`, qui dit en tête qu'il est un brouillon. Tant qu'il
n'existe pas, `ggfacto` coupe la légende engendrée (`color_legend = FALSE`, parce qu'elle parle de
contribution au chi², ce qu'un axe factoriel ignore) et écrit la sienne en texte simple : **elle n'est
donc ni colorée, ni traduite au rendu** — elle l'est à la construction, avant que le médium et la
langue de lecture soient connus. C'est le prix à payer, et il est nommé. La barre de données en Excel
et l'étiquette `<row%-ctr>` d'une colonne de contributions partent en phase 7 de `tabxplor`.

#### Phase 1g — lier une ligne de continuation à sa question

Quand une question garde plusieurs modalités du **même** côté d'un axe, `gda_poles()` les empile sur
des lignes successives dont les cellules `Question` et `contrib` sont blanchies (le jeton `blank`).
Rien ne dit visuellement que ces lignes appartiennent à la question du dessus : ni retrait, ni
*rowspan*. Un retrait sur le libellé de modalité est la piste la moins coûteuse ; un `rowspan` sur la
cellule de question serait plus juste en html mais n'a d'équivalent ni en markdown ni en console, et
c'est `tabxplor` qui rend les trois. À éprouver sur `05-ACM.qmd`, où les trois cas du corpus vivent.

#### Phase 1h — le pied de tableau vient de tabxplor

**`ggfacto` n'écrit plus de légende : il en re-nomme une.** Suite verte : **397** (377 avant),
`R CMD check` **0/0/0**. Les mots sont dits par `set_legend_words()`, la phrase et l'échelle sont
engendrées au rendu, et `gda_poles_legend()` disparaît avec les quatre choses qu'elle coûtait —
l'échelle recopiée, un seul registre pour cinq médias, une phrase figée dans la langue de la
construction, et, en console, la ligne de tabxplor imprimée **au-dessus** de la sienne, là où
`color_legend = FALSE` ne portait pas.

**Ce que la console imprimait, et qui résume la phase :**

```text
# contribution to Chi2 (vs the mean): x10 x5 x2 x1 x1 x2 x5 x10        <- tabxplor, et faux ici
# contrib: contribution to the variance of the axis, vs the mean contribution: x1 x2 x5 x10
```

**Les mots disent maintenant ce que l'ancienne ligne taisait : le signe de l'échelle est le PÔLE de
l'axe.** `gda_poles_tab()` nie `ctr` du côté négatif, donc `.m1`-`.m4` marquent le pôle négatif et
non une sous-contribution — un lecteur ne pouvait pas le déduire de « vs la contribution moyenne ».
`lead_over` / `lead_under` le disent en toutes lettres.

**Le glossaire ne garde que ce que la couleur ne gradue pas**, et il gagne une justesse au passage :
la ligne unique d'avant portait le nom d'une colonne (`contrib`, la contribution de la question) et
l'échelle d'une autre (`ctr`, celle de la modalité). Une ligne chacune. Sous `color = FALSE`, où
aucune légende n'est engendrée, `ctr` est nommée là.

⚠ **L'ACP colore deux quantités avec UNE mesure.** `difference` sur deux échelles : `word_std` va à
`coord` (écarts-types), `word` à `cos2` (points de %). `lead_over` / `lead_under` sont **partagés**
par les deux lignes, donc neutres et vrais des deux. Et `ref` est **refusé** sur `difference` — sa
référence est une ligne du tableau, pas un concept —, si bien que la forme compacte bracketise
encore « (Total) » alors que la ligne Total de ces deux colonnes est vide ; la forme longue, celle
de tous les exports, ne la nomme pas. Assumé, pas contourné.

**Une correction dans `tabxplor` était nécessaire, et elle est petite** (sa phase 7c) :
une légende qui nomme ses colonnes imprimait le nom BRUT du tibble, `coord_Axe 1, coord_Axe 2`,
alors que l'en-tête montre `coord` sous un bandeau `Axe 1`. La convention `<statistic>_<col_var>`
d'ici rendait donc le pied illisible dès que la légende engendrée revenait. Elle nomme maintenant
ce que l'en-tête nomme.

⚠ **Un contournement périmé était devenu porteur d'autre chose.** Les dix
`mutate(across(where(is_fmt), ~ set_color(., "diff"))) # sinon bug (no color)` des cours de M2 sont
un no-op mesuré (html **identique au bit près**) — mais ils font tomber la classe `ggfacto_summary`,
donc le tableau passait par `tab_html()` et gardait ses info-bulles, que `gda_render()` coupait.
`tooltips` devient donc une option par table : aucune pour un résumé d'axes, où chaque chiffre caché
a déjà sa colonne ; **toutes** pour `HCPC_tab()`, qui est un tableau croisé de pourcentages dont
l'effectif vaut d'être survolé. Les deux chemins de rendu produisent alors le même html, et les dix
lignes partent des cours.

**`HCPC_tab()` gagne une légende là où elle n'en avait aucune.** `gda_render()` la coupait et la
fonction n'en écrivait pas : ses exports html et md montraient un tableau coloré sans un mot sur ses
couleurs. Celle de tabxplor est juste telle quelle — c'est une différence de points de pourcentage.
`mean_sd_tab()`, dépréciée, cesse d'être la seule ligne non traduite du paquet : elle partage
désormais le msgid `sd/mean` de `pca_interpret()`.

**Le catalogue passe de 17 à 27 messages**, tous traduits, `tools::checkPoFile()` propre. ⚠ Un `%`
suivi d'une lettre dans un msgid est lu comme une spécification de format : « the 50 % mark » est
refusé, « of 50 % » passe. Le signe ferme donc la phrase.

**Les tests changent d'objet.** Ils lisaient `attr(x, "subtext")`, c'est-à-dire une phrase ; ils
lisent `tab_footer_text()`, c'est-à-dire ce qui s'imprime — plus un garde qui refuse toute valeur de
`get_color_breaks()` recopiée dans le gabarit, et un autre sur les deux lignes de l'ACP.
⚠ Les quatre instantanés de console bougent aussi pour une raison **étrangère** à la phase : depuis
la phase 7 de tabxplor un tableau subordonné s'imprime **au-dessus** en console (« la dernière chose
imprimée est l'objet qu'on peut piper »), et les instantanés dataient d'avant. Vérifié sur un
`tab()` nu, hors de ggfacto.

**Ce que la phase n'a pas fait.** Aucun graphique, aucun calcul, aucune valeur : le balisage du pied
seul bouge. `mca_interpret()`, `ca_interpret()`, `pca_interpret()`, `HCPC_tab()` et `mean_sd_tab()`
gardent leurs arguments. La phase 1g reste ouverte.

#### Phase 1i — un éboulis honnête, une seule option d'impression

**Cinq retours d'usage, dont un qui était une crainte infondée et deux qui étaient des défauts de
correction.** Suite verte : **412** (397 avant), `R CMD check` **0/0/0**.

**`MCA2()` et `PCA2()` calculent tous les axes (`ncp = Inf`).** `ncp` tronque `res$eig`, et
`benzecri_mrv()` renormalise sur les axes qu'il y trouve : le **même axe** recevait donc un taux de
Benzécri différent selon `ncp` — **57,4 % contre 55,4 %** sur `tea[1:18]`, six axes au-dessus de 1/Q
manquant à l'appel. Accessoirement `n_axes = 8` était **inerte par défaut** (`gap <- k < n` est faux
quand `nrow(eig)` vaut 5), donc l'ellipse et le dernier axe que la documentation promet n'ont jamais
été rendus sur un appel ordinaire. Coût mesuré du nouveau défaut sur une ACM de 9 234 × 15 :
**+0,03 s et +5 Mo**. On abaisse `ncp` uniquement pour nourrir `HCPC()`, qui classe sur les axes
retenus, et `FactoMineR` normalise `Inf` en un entier réel, donc le `1:call$ncp` de `varsup()` reste
sûr. `mca_interpret()` reçoit au passage le garde que ses deux sœurs avaient déjà : un `axes =`
au-delà du dernier axe indexait hors des bornes en silence.

**La ligne `Total` de l'éboulis est lue, plus supposée.** Elle écrivait `pct = 1` en dur : sur un
ajustement gardant cinq axes d'un nuage qui en porte 27, elle annonçait **100 %** là où les cinq
axes font **34,1 %**. Elle dit maintenant la part réellement présente. ⚠ Sur le taux de Benzécri
elle garde 1, et c'est exact : un taux modifié est normalisé sur les axes au-dessus de 1/Q que `eig`
**contient**, donc sa colonne somme à 1 quelle que soit la troncature — ce que la troncature déplace,
c'est chaque taux, pas leur total. Un ternaire mort (`if (n < 1L) "Total" else "Total"`) part avec.

**La barre de données quitte l'éboulis.** `tabxplor` cale une barre sur le **plus grand de la
colonne**, donc l'axe 1 d'une ACM à 9,9 % de l'inertie recevait `--tx-bar:100%` — mesuré, avec l'axe
2 à 82 %. Une barre pleine sous 9,9 % se lit « cet axe, c'est tout ». Elle revient quand `set_bars()`
saura fixer son échelle : le cas d'usage et deux pistes de cadre souple sont écrits dans la feuille
de route de `tabxplor` (phase 9).

**Le cos² n'est plus coloré nulle part.** L'ACP était la dernière exception : la règle des 50 % juge
**un axe entier**, pas une case, et la graduer était le même signal plausible et faux que la phase 1f
avait retiré de l'ACM et de l'AC. Seule la **coordonnée** reste graduée en ACP, où elle EST une
corrélation. `gda_pca_words()` perd donc sa seconde échelle et le glossaire gagne `cos2`, avec le
msgid que la famille employait déjà — une seule formulation, une seule traduction.

**`options(ggfacto.print)` disparaît : une AGD obéit à `options(tabxplor.print)`.** Un résumé et le
`tab()` deux lignes au-dessus s'affichaient d'après deux options différentes, alors qu'un script n'a
aucune raison d'en poser deux. La valeur `"md"` part avec — `tabxplor.print` n'en a pas, et la
recette d'un carnet est un `|> tab_md()` explicite, qui ne passait déjà pas par `print()`.

⚠ **Ce que la suppression a fait apparaître, et qui est un défaut de `tabxplor`.** `tx_print_html()`
écrit `getOption("tabxplor.print") %in% c(...)` : sur une option **non posée** cela vaut
`logical(0)`, et `if` s'arrête. Le cas n'est pas théorique — `.onLoad()` sème l'option, mais
`ggfacto` n'atteint `tabxplor` que par `tabxplor::`, donc **`library(ggfacto)` ne charge pas son
*namespace* et laisse l'option absente** (mesuré : `loadNamespace("tabxplor")` la sème,
`library(ggfacto)` non). `gda_print_html()` lit donc par `isTRUE()`, et la branche console **énonce**
son médium pour l'appel délégué. Sans cela un `mca_interpret()` imprimé dans une session fraîche
s'arrêtait. Signalé dans la feuille de route de `tabxplor` (phase 9), où `isTRUE()` suffit.

**L'ellipse dit désormais combien d'axes le nuage porte, et n'apparaît que s'il en manque.** Trois
défauts en un. (1) `n_axes = 4` sur un ajustement à cinq axes insérait une ellipse **entre l'axe 4 et
l'axe 5**, alors qu'aucun ne manquait entre les deux. (2) Le dernier axe montré sous l'ellipse donnait
une ligne dont les nombres n'avaient rien au-dessus d'eux à quoi se comparer ; le **compte** répond à
la seule question que le lecteur se pose, et il remplace cette ligne : `... of 27`, `... sur 27` en
français. (3) Cinq axes sur 27 s'affichaient **sans aucune ellipse**, donc sans rien dire qu'il en
manquait 22. ⚠ Le compte est **passé par l'appelant**, jamais lu sur `eig` que `ncp` tronque : une ACM
a `modalités - questions` axes (les **lignes** de `$var$coord`, dont seules les colonnes sont
tronquées), une AC `min(dim) - 1`, une ACP `min(variables, individus - 1)`. Vérifié aussi sous
`excl =`, où le compte reste juste.

**Chaque ligne de résumé d'une AC nomme sa marge.** Un axe en porte deux — une pour les lignes, une
pour les colonnes — et toutes deux affichaient `Above mean ctr` : le même mot deux fois, sans rien
dire lequel des deux jeux de contributions chacune totalisait. Elles disent maintenant
`race: above mean ctr` / `marital: above mean ctr`, et `Rows` / `Columns` faute de `vars =`. Le seuil
continue de commander la formulation (`: all levels`, `: above 5%`). ⚠ L'ACM **garde le libellé nu** :
elle n'a qu'un jeu, et c'est ce libellé que les cours et le skill `exploration-donnees` citent. Trois
msgid neufs, traduits avec l'**espace fine insécable** (U+202F) devant `:` et `%` que le catalogue
emploie déjà — une espace ordinaire ne s'y voit pas et ne se cherche pas.

**La crainte du *maintainer* sur les modalités multiples est infondée, et c'est mesuré.** Rien ne
déduplique ni ne tronque : `k <- max(nrow(p), nrow(n), 1L)` rend le bloc aussi haut que son côté le
plus long et `pad()` comble l'autre. Vérifié sur `tea` (la question `How` garde `lemon` face à `milk`
**et** `other`) et sur l'ACM du M2 (`JV`, deux modalités négatives sur l'axe 2). Un test le verrouille
désormais, et il compare les contributions **affichées** (`pct`) à la ligne de résumé — pas `ctr`,
qui porte le multiple de la contribution moyenne et vaut exactement 1 sur toute ligne de résumé.

**Les fixtures exercent le défaut livré.** `fx_mca()` et `fx_mca_multi()` passaient `ncp = 5` : le
`tea[1:6]` de référence porte six axes, la suite en testait cinq. ⚠ `tea[1:6]` a exactement **trois**
axes au-dessus de 1/Q, donc `ncp = 3` n'y renormalise rien — le test de divergence coupe à 2.

**Ce que la phase n'a pas fait.** Aucun fichier de `tabxplor` touché : les barres et le `isTRUE()`
sont écrits dans sa feuille de route et attendent leur session. Les exemples roxygen posent
`options(tabxplor.print = "html")` comme un script le fait, sans le restaurer — ⚠ `options(op)`
**retire** une option qui n'était pas posée, ce qui rallumait précisément le défaut ci-dessus au
milieu de `R CMD check`.













### Phase 1 — clean start

#### Phase 1j — la barre de données revient sous l'éboulis (DONE)

**Une ligne restaurée, et l'échelle est enfin une décision plutôt qu'un défaut.** Suite verte :
**422** (416 avant), `check` 0/0/0. `% variance` porte de nouveau sa barre : la phase 1i l'avait
retirée faute de pouvoir énoncer un plafond, et `tabxplor::set_bars(x, cols, max = NULL)` (sa phase
9) le rend énonçable.

**Le plafond reste le plus grand axe, et c'est mesuré.** Un plafond à 100 % a été essayé et refusé :
les taux bruts d'une ACM sont dilués par construction (`tea` : 9,9 / 8,1 / 6,0 / 5,2 %), et tout
éboulis s'y aplatirait en moignons indiscernables. La barre porte donc la **forme de la décroissance**
— c'est `barplot(res$eig[, 2])` à l'intérieur du tableau, et le coude est ce qu'on y cherche — pendant
que les nombres à côté restent la règle du choix des axes, qu'aucune barre ne peut dire.

**`color = FALSE` n'en dessine aucune.** Une barre bleue sous un tableau demandé sans couleur serait
une surprise ; `gda_eig_tab()` reprend donc son paramètre `color`, en argument nommé — sa place
positionnelle d'avant 1i est occupée par `n_total`.

**Rien à faire pour l'aspect.** La barre est un `::before` arrondi, bordure `1px` à pleine force et
fond au mélange 30 %, encre `--tx-bar-ink` = l'`accent` du thème, c'est-à-dire le bleu `.p3` : tout
cela vit dans la feuille de style de `tabxplor`, suit l'interrupteur clair/sombre et les palettes de
publication, et Excel dessine maintenant son `dataBar` aux bornes épinglées.

⚠ **Le test est un test de VALEUR, parce qu'un test de forme a déjà laissé passer cette panne.** En
phase 1f la barre était posée, documentée et testée, et ne s'affichait **jamais** : `% variance` porte
une espace dans son nom, et tout ce qui est clé par nom de colonne se périme en silence. Le nouveau
test lit donc les `--tx-bar:…%` **dans le html rendu** : quatre barres pour quatre axes montrés, la
première à 100 %, une décroissance stricte, et aucune sur la ligne d'ellipse ni sur `Total`.

**La ligne d'ellipse imprime son ellipsis, et pas seulement dans son libellé.** Ses cinq cellules
étaient vides, ce qui se lit comme une donnée manquante là où le propos est que des **axes** manquent.
Chacune reçoit un `display` `"...{tok}"` dont le jeton vaut `NA` sur cette ligne : seul le littéral
survit, et l'étiquette d'unité ne bouge pas — `fmt_display_label()` ne fait voter que les lignes
`"data"` et `"total"`, donc `<var>` et `<col%>` tiennent et rien ne devient `mixed`. Vérifié dans les
cinq médias, Excel compris.

⚠ **Une trace périmée corrigée au passage** : `@param n_axes` annonçait encore « the last one is
always shown besides », faux depuis la phase 1i où l'ellipse a pris la place du dernier axe pour en
porter le compte. Trois blocs roxygen.

**Ce que la phase n'a pas fait.** Aucun graphique, aucun calcul, aucune valeur : seul le balisage
d'une colonne bouge, et les instantanés console ne s'en aperçoivent pas — une *pipe table* n'a nulle
part où mettre une barre. ⚠ Les 19 avertissements de `test-tables.R` et `test-plots.R` préexistent et
n'appartiennent pas à cette phase.


#### Phase 1k — une AGD suit `options(tabxplor.print = "md")` (DONE)

**Le prédicat binaire devient un choix à trois, et c'est tout.** `gda_print_html()` — « l'option
demande-t-elle du html ? » — est remplacé par `gda_medium()`, qui rend le médium au lieu d'un
booléen : `"html"` (avec `"kable"`, son synonyme d'avant 2.0.0), `"md"`, ou la console. Les deux
méthodes cessent de forcer `"console"` dans leur appel délégué et **passent le médium demandé**.
Suite : **420** passants, `FAIL 2` **inchangés avant et après** — vérifié en rejouant la suite sur
le `R/interpret.R` de `HEAD`. ⚠ Ces deux-là sont les instantanés de `test-interpret.R`, et ils
tombent à cause de **`tabxplor` 2.0.1** : une ligne `Total` de *pipe table* n'y est plus en gras
(`|**Total** | **6.875**|` devient `| Total | 6.875 |`, marge de droite comprise). À trancher côté
`tabxplor` — voulu, et l'instantané s'accepte ; non voulu, et c'est une régression de son
`bold_references`. Ni l'un ni l'autre n'appartient à cette phase.

**Pourquoi maintenant.** `tabxplor` vient d'ajouter la valeur `"md"` à `options(tabxplor.print)`
(sa phase 12), pour les carnets d'exploration de `formations_stat` — un `.qmd` knité en `.md`. Sans
cette phase, un `mca_interpret()` posé au milieu d'un carnet retombait **en console**, entre des
`tab()` rendus en markdown, sans un mot. Mesuré avant correctif : le tableau des valeurs propres
sortait en markdown (il passe par `tabxplor`) et celui des axes en tibble (il passe par ici) — deux
médias dans un même appel.

**Le html reste la seule branche, parce qu'il est le seul à avoir des arguments à lui.**
`gda_render()` lit `attr(x, "ggfacto_render")` — `var_names`, `tooltips` — que `tabxplor` ne connaît
pas. La console et le markdown, eux, n'ont rien à ajouter à `gda_plain(x)` : ils délèguent tous deux
au `print()` / `knit_print()` de `tabxplor`, qui sait déjà router les trois. Un médium de plus
n'ajoutera donc pas de branche ici, seulement un bras au `switch()`.

⚠ **Le médium reste ÉNONCÉ dans l'appel délégué, et la raison n'a pas changé** : `library(ggfacto)`
seul laisse le *namespace* de `tabxplor` non chargé, donc l'option non posée. Le `%||% "console"` du
`switch()` remplace l'`isTRUE()` d'avant — sans lui, `switch(NULL, …)` s'arrête. Une valeur inconnue
retombe sur la console, ce que fait aussi le routeur de `tabxplor` : un résumé et le `tab()` deux
lignes au-dessus ne doivent pas être en désaccord sur une faute de frappe.

**Il n'y a toujours aucune option `ggfacto`.** Un résumé et un tableau croisé obéissent à la même,
et c'était déjà la décision qui avait supprimé `options(ggfacto.print)` — cette phase la tient, elle
ne la défait pas : c'est la valeur `"md"` qui revient, du côté où elle a un sens.


#### Phase 1l — le Total de l'éboulis vaut 100 %

**Le `Total` du tableau des valeurs propres est le nuage entier.** `pca_interpret()` et `ca_interpret()` affichaient `98,2 %` / `98,7 %` sur un ajustement `FactoMineR` brut : son `ncp = 5` par défaut tronque `res$eig`, et `gda_eig_tab()` sommait ce qu'il tenait. `mca_interpret()` n'y échappait que parce que `MCA2()` garde tous les axes. Depuis que la ligne d'ellipse énonce le vrai nombre d'axes (`... of 7`), elle peut représenter ceux qui manquent : le `Total` vaut donc 100 %, et sa valeur propre l'**inertie totale**, lue sur un seul axe (`eig[1, 1] * 100 / eig[1, 2]`, que la troncature n'atteint pas ; repli sur la somme pour un nuage dégénéré). Mesuré : `7,000 · 100 %` pour l'ACP de `mtcars[1:7]`. Cela défait la règle « lu, jamais supposé » de la phase 1i, devenue fausse dès que l'ellipse a porté le compte.

Tests : les deux cas tronqués (`ncp = 2`, `ncp = 3`) attendent 100 % et l'inertie de l'ajustement complet, et un `FactoMineR::PCA()` brut s'y ajoute. L'instantané ACP est corrigé **à la main**, gras compris. ⚠ Les deux échecs de `test-interpret.R` préexistent et sont identiques sur `HEAD` : la ligne `Total` d'une *pipe table* qui perd son gras (`tabxplor` 2.0.1, voir 1k), et le test d'export dont l'en-tête `Axe 1` n'est plus trouvé par `>Axe 1</th>`. Ni l'un ni l'autre n'appartient à cette phase.



#### Phase 1m — un seul geste pour les étudiant·es : la base en second, les classes dans `mutate()` (DONE)

**Le cours enseignait un code qu'un·e débutant·e ne peut pas écrire seul·e**, et la phase le remplace par un seul geste, le même pour les trois analyses. Relevé dans le livre du M2S1, ses examens et les carnets : une seconde ACM `ncp = 3` pour nourrir `HCPC()`, `mutate(x = cah_res$data.clust$clust)` — positionnel, donc faux sans un mot dès qu'une ligne a été filtrée ou réordonnée —, `dat =` qui avertissait déjà à chaque appel, `cah = "nom"` en chaîne là où `HCPC_tab(clust = nom)` prenait un nom nu, `excl` en expression régulière (`"NA"` attrapait `"NATIONAL"`, et `"65 ans et +"` ou `"Compliqué? D'accord"` sont des motifs cassés, deux niveaux réels de `FES2017`), `tab() |> as.matrix() |> CA(graph = FALSE)` puis `ca_interpret(vars =)`, et `acm$eig` / `barplot()` / `benzecri_mrv() |> cumsum()` pour choisir les axes alors que le pied de `mca_interpret()` porte déjà tout cela.

**Cinq noms longs, enseignés ; les courts restent, non dépréciés.** `multiple_correspondence_analysis()` (= `MCA2()`), `principal_component_analysis()` (= `PCA2()`), `clust_tab()` (= `HCPC_tab()`), et deux nouvelles sans jumelle courte : `correspondence_analysis(tab)`, qui prend le tableau lui-même — l'étudiant·e comprend qu'une AC est celle d'un tableau — et en lit les **effectifs pondérés quel que soit ce qu'il affiche** (un `tab(pct = "row")` donne la même AC, mesuré), sans ligne ni colonne Total, puis réécrit sur `call$X` les noms des deux variables que `FactoMineR::CA()` efface, ce qui rend `ca_interpret(vars =)` inutile ; et `hierarchical_clust(res, ncp, nb.clust = -1)`, qui **réajuste l'analyse sur ses `ncp` premiers axes depuis son propre appel** (données, poids, exclusions) et y lance `HCPC()` — identique au geste manuel, épinglé par un test — et rend les classes en facteur, invisiblement : un appel nu dessine l'arbre (toujours quand `nb.clust = -1`) sans imprimer 9 234 valeurs. `description = FALSE` : les tests du χ² dont `HCPC()` décrit ses classes ne servent à rien ici, et leurs avertissements tombaient dans le `mutate()` de l'étudiant·e.

**Un sous-ensemble ne se filtre qu'une fois.** `pc_AGD |> filter(AGE >= 18) |> multiple_correspondence_analysis(...)` enregistre dans `res$source` quelles lignes de `pc_AGD` ont été analysées : l'appel est relu (`rlang::enexpr()`), sa racine rejouée avec une colonne d'identifiants cachée, et les lignes ne sont gardées **que si le rejeu redonne exactement les données analysées** — ce qui écarte d'office `select()` (l'identifiant est perdu), `slice_sample()` (un autre tirage) et `%>%` (l'expression n'y est que `.`). Coût mesuré sur `pc_AGD` (9 234 × 41) : 26 ms. Ensuite `pc_AGD |> mutate(cah = hierarchical_clust(acm, ...))` écrit les classes sur les bonnes lignes et `NA` ailleurs, et `ggmca(acm, pc_AGD, ...)` reprend la base entière : les deux passent par `align_to_fit()`, qui **revérifie les réponses actives**, si bien qu'une base réordonnée ou modifiée après l'analyse est refusée avec son explication au lieu d'être mal alignée — le risque que portait déjà `cah_res$data.clust$clust`. ⚠ Le `rlang::caller_env()` doit être capturé avant tout forçage de promesse : passé en argument, il nommait le mauvais cadre et rien n'était jamais enregistré. ⚠ Écarté et mesuré : `data$cah[lignes] <- facteur` sur une colonne neuve donne des **codes entiers** (`NA 1 2`), raison pour laquelle le cours enseigne `mutate()` seul.

**`excl` nomme des niveaux, exactement.** Chaque réponse manquante d'une variable active devient un niveau `<VAR>.NA`, unique d'une variable à l'autre (FactoMineR ne le renomme donc jamais `var_lv`), et `excl = NA` — le défaut, `"NA"` accepté — les exclut tous, ainsi que les niveaux `DIPLOME.NA` que `FES2017` porte déjà : les données du cours n'ont pas eu à changer. `excl = "DIPLOME.NA"` n'exclut que ceux-là, `excl = NULL` garde tout, un nom inconnu avertit. FactoMineR reçoit des **positions**, jamais des noms. `clust_tab()` suit la même règle, et laisse de côté les lignes sans classe (hors de la population analysée). ⚠ Changement silencieux pour un·e utilisateur·rice de `MCA2()` qui avait des valeurs manquantes : son ACM devient spécifique ; le carnet `hdv03_retraite` recalculé redonne pourtant les mêmes classes, individu par individu.

**`clust` remplace `cah` partout** (`ggmca`, `ggmca_data`, `ggmca_3d`, `clust_color_groups`, la case `plot_data$clust`, la bulle « Cluster: »), nom nu, chaîne ou vecteur, lu par un seul `resolve_clust()` ; `cah` et `cah_color_groups` passent par `renamed_arg()`. **`text_repel = TRUE` par défaut** dans `ggmca()` et `ggca()`, que le cours écrivait à chaque appel. **La base est le second argument**, comme dans `tab()`, et une fonction qui en a besoin sans l'avoir le dit dans ces mots-là.

**Fichiers.** `R/ingress.R` (neuf : `na_levels()`, la règle `excl`, `source_rows()`, `align_to_fit()`) et `R/clust.R` (neuf : `hierarchical_clust()`, `clust_tab()` venu de `tables.R`, `resolve_clust()`) ; `tables.R` disparaît, `mean_sd_tab()` rejoint `pca.R` ; `levels_to_na()` (l'expression régulière) disparaît de `utils.R`.

**Les anciens échecs et avertissements.** L'instantané ACP perdait le gras de son `Total` : régression de `tabxplor` phase 11 (une ligne `blank` rendait « discriminante » une colonne de moyennes), corrigée dans `tabxplor` — le gras se décide sur les seules lignes graduées — avec son test et sa ligne de roadmap. L'en-tête `Axe 1` d'un export s'écrit avec une espace fine insécable (`tabxplor` phase 10, voulu) : le test l'accepte. Les 19 avertissements ont disparu : `linewidth` sur les ellipses, un `first_case()` à la place des `case_when()` à condition scalaire des vues 3D, l'échelle manuelle de couleur qui n'est plus posée quand rien ne s'y rapporte (`type = "points"` / `"labels"` sans variable supplémentaire), et `test-tables.R` qui appelait `all_of()` hors sélection. Trouvés au passage : `ggmca_3d()` comparait à `"variables_actives"` (toutes ses étiquettes en italique), `ggmca(type =)` ignorait `"active_vars_only"`. Et `clust_tab()` — déjà `HCPC_tab()` — nettoyait les noms de classes dans ses lignes de modalités et pas dans ses lignes de population : des classes nommées `1-Petit écran`, comme le cours les nomme, donnaient deux jeux de colonnes ; elles sont nettoyées une fois, avant les deux `tab()`, et `cleannames` devient un argument.

**Suite** : 488 assertions (377 avant), 0 échec, 0 avertissement, ~40 s ; `check` 0/0/0. **Le cours** : le livre du M2S1, ses examens et 13 carnets d'exploration réécrits dans ce geste unique, puis rendus un à un.

#### Phase 1n — un profil est un groupe, un tableau croisé est un appel (DONE)

**Deux clés, et plus aucun `nest()` / `map()` / `unnest()` dans le chemin de l'ACM.** Mesuré sur `pc_AGD` (9 234 × 41, 15 variables actives, 5 312 profils) :

| Appel                                         | Avant       | Après       |
|-----------------------------------------------|-------------|-------------|
| `ggmca_data(profiles = TRUE)`                 | 1,1 s       | 0,17 s      |
| `ggmca_data(clust =, profiles = TRUE)`        | 2,5 s       | 0,35 s      |
| `ggmca(ellipses = 0.5)` / `type = "facets"`   | 5,4 / 5,7 s | 0,8 / 0,6 s |
| `ggmca_data(active_tables = "active")`        | 7,7 s       | 1,3 s       |

**Un profil de réponse est un groupe d'individus.** Son appartenance est un vecteur d'entiers (`answer_profiles()`, `vctrs::vec_group_id()` sur les réponses que la bulle affiche), et chaque nombre d'un profil — effectifs, classe, coordonnées — est une agrégation vectorisée sur ce vecteur, là où 5 312 tibbles imbriqués étaient parcourus un à un. Le modèle devient **plat** : `vars_data` porte sa bulle en deux chaînes (`begin_text`, `interactive_text`) et ses contributions en colonnes `contrib<k>`, `ind_data` une chaîne et un `id`, et un cinquième élément, **`individuals`** (une ligne par individu : rang de son profil, poids, coordonnées, variables supplémentaires), nourrit les ellipses et les facettes, que `ggmca_plot()` dépliait jusqu'ici profil par profil (4,2 s). Mesuré : les coordonnées sont identiques au sein d'un tel groupe même sous `excl` (écart 1,6e-15). `data.table` quitte les `Imports` avec `complete_clust()`, et `fct_detect_replace()` disparaît.

**`tabxplor` coûte ~30 ms par paire (variable en ligne × variable en colonne), quelle que soit la taille** — 300 ou 9 234 lignes, mesuré — et la bulle `active_tables = "active"` en faisait 225. Un seul `tab()` sur les variables **empilées** (chaque individu une fois par variable, chaque modalité un code rendu par une table de correspondance) en fait 15, et `tab_vars` rend à chaque bloc son **propre** Total : les 585 colonnes (`pct`, `diff`, `n`, `wn`, couleur, `format()`) sont identiques à un `tab()` par variable, avec des NA en ligne et en colonne. ⚠ Un Total commun avait été mesuré : il décalait `diff` pour une variable à valeurs manquantes. Les variables sans tableau croisé, qui ne servent qu'à l'en-tête, sont comptées directement (`level_counts()`), et `unlv()` disparaît. Rien n'est à exporter de `tabxplor`. `options(tabxplor.parallel =)` traverse ggfacto telle quelle, et le résultat est identique, `clust_tab()` compris ; le `tab()` empilé est une seule unité, que `tabxplor` exécute en série, et un pool (1–2 s au démarrage) n'y gagnerait rien.

**Cinq bogues trouvés et corrigés en chemin.**

- **Les ids de survol reliaient la mauvaise classe.** Ils valaient `as.integer(lvs)`, sur un facteur que `cleannames` retrie par ordre alphabétique : avec 11 classes de `hierarchical_clust()`, 10 étiquettes allumaient les profils d'une autre. Ils sont désormais appariés par le nom, et `clust_id` disparaît au profit du seul `id`.
- **`complete_clust()` supposait contiguës les lignes d'un profil** : 50 classes manquantes injectées déplaçaient 7 profils. Une classe manquante est remplacée par la **pluralité pondérée** des individus du profil, et tout profil ayant un individu classé est coloré.
- **Les réponses exclues s'imprimaient** en `Remove_levels` dans les bulles de profils : 11 sur 46 sur `tea` avec des NA.
- **Les ellipses étaient ignorées sans `profiles = TRUE`**, et ne couvraient que les individus des `max_profiles` profils les plus lourds (8 921 des 9 234 sur `pc_AGD`). Elles couvrent désormais tous les individus, sans `profiles`. Les facettes n'ont plus besoin de `profiles` non plus, s'arrêtent sans variable supplémentaire, et les ellipses sans variable supplémentaire avertissent.
- **`axes_reverse = 1:2`, documenté, échouait** : `if()` sur une condition de longueur 2 (R ≥ 4.2).

⚠ **Un bogue de `tabxplor` 2.0.1, contourné ici, à corriger là-bas** : `tab_vars` à un seul niveau avec `totaltab = "no"` échoue (« Join columns in `x` must be present in the data »). ggfacto ne passe pas de `tab_vars` pour un bloc unique.

**Équivalence.** Un harnais compare `HEAD` et la phase sur 27 appels (`tea` à 18 variables et `pc_AGD` pondéré) : bulles des modalités et des profils, effectifs, classes, et chaque colonne de chaque couche construite. Tout est identique octet pour octet, hors les changements voulus (ids des classes, lignes `Remove_levels`, points des ellipses, et la colonne interne `group` de ggplot, renumérotée par l'ordre des niveaux de classe, couleurs inchangées).

**Tests** : le contrat porte sur le **contenu** et non plus sur la forme imbriquée. L'instantané de la bulle est repris sur le texte final, celui que `ggmca_plot()` assemble : mêmes cellules, désormais séparées par des sauts de ligne, lignes de contribution comprises. Nouveaux tests : ids par le nom (noms non alphabétiques), classes manquantes, pluralité pondérée, `individuals`, réponses exclues, ellipses sans profils, facettes, `axes_reverse = 1:2`, et une cellule empilée égale à la même cellule d'un `tab()` direct. **542 assertions** (488), 0 échec, 0 avertissement, ~34 s ; `check` 0/0/0.

**Ce que la phase n'a pas fait.** `hierarchical_clust()` reste à 7,4 s et en mémoire quadratique (phase 1o). `ggi()` reste à ~1 s, avec un widget de 3,6 Mo pour 5 000 profils. Le suffixe `_lv` de `tabxplor` apparaît encore côté colonnes dans les bulles (`breakfast_lv:`), et ce n'est pas nouveau.

#### Phase 1o — les classes de `HCPC()` en mémoire linéaire (DONE)

**Les mêmes classes, dix-sept fois plus vite, cent fois moins de mémoire.** Mesuré sur `pc_AGD` (9 234 individus pondérés, 15 variables actives, 5 312 profils distincts, `ncp = 3`, 6 classes), chaque variante dans son propre processus :

| Variante                               | Temps  | RAM au-delà de R |
|----------------------------------------|--------|------------------|
| `HCPC()` (avant)                       | 7,4 s  | +3,3 Go          |
| profils distincts + `flashClust`       | 2,2 s  | +0,65 Go         |
| profils distincts + `fastcluster`      | 0,43 s | ~+30 Mo          |

La feuille de route annonçait 1 Go : c'était 3,3 Go, le `dist()` et surtout l'`outer()` n × n des poids de Ward, et une machine de 32 Go tombait vers 30 000 lignes, pas 40 000.

**La clé : l'arbre de Ward sur les points distincts, sans matrice.** Des individus aux mêmes réponses partagent un point, que Ward fusionne d'abord, à coût nul : l'arbre au-dessus est le même sur les points distincts pondérés par la somme de leurs poids. `fastcluster::hclust.vector(members =)` le construit sans matrice de dissimilarités — mémoire linéaire, mesurée plate de 10 000 à 160 000 points (138 → 169 Mo de processus, R compris) —, et seul le temps reste quadratique : 1,5 / 5,8 / 23 / 93 / 379 s à 10 000 / 20 000 / 40 000 / 80 000 / 160 000 points distincts. Plus aucune taille de base ne fait tomber la machine ; une très grosse base est lente, c'est tout. Le reste est celui de `HCPC()`, repris avec crédit à ses auteur·ices : les points triés le long de l'axe 1 (l'ordre départage les ex æquo et fixe le départ des k-means), la règle de coupure automatique, la coupe à mi-hauteur entre deux nœuds, la consolidation par k-means **non pondérée** sur les individus, les classes numérotées le long de l'axe 1. L'analyse n'est plus réajustée : les `ncp` premiers axes de l'ajustement complet donnent les mêmes classes.

**Identique à `HCPC()` partout où on l'a mesuré.** `tea` (6 et 18 variables, `ncp` 2/3/5, `nb_clust` −1 et 2 à 9, avec et sans consolidation), `tea` pondéré, `pc_AGD` pondéré, les ACP de `mtcars` et de 3 000 lignes d'`ee_sal19`, les AC `PPP3 × CSPP` et `relig × partyid` sur leurs deux marges. Puis le cours : les 13 documents de `formations_stat` qui exécutent `hierarchical_clust()` (livre du M2S1, corrections, carnets d'exploration) ont été rejoués jusqu'à leur dernière classification, l'ancien chemin (réajustement + `HCPC()`) à côté du nouveau — **15 appels, 15 identiques**, dont deux ACP (10 272 lignes : 2,1 s contre 10,9 s) et un `consol = FALSE`.

**L'AC rejoint l'ACP et l'ACM.** `hierarchical_clust(ac, ncp, nb_clust, margin = "rows")` classe les modalités d'une marge, pondérées par leurs effectifs, comme `HCPC(cluster.CA =)`. Dans `mutate()`, chaque individu reçoit la classe de sa modalité, appariée par le nom (`NA` hors du tableau) ; hors de `mutate()`, une valeur par modalité, nommée. L'arbre d'une AC porte les noms de ses modalités.

**L'API.** `nb.clust` devient `nb_clust` — la fonction n'a jamais été publiée, donc sans alias —, dans le paquet comme dans tout `formations_stat` (cours, examens, carnets et leurs `.md`, la référence `agd.md` du skill d'exploration). `...` disparaît : il ne nourrissait que `HCPC()`, et `kk` n'a plus d'objet. `consol` et `margin` arrivent. L'arbre est redessiné comme `plot.HCPC(choice = "tree")` — gains d'inertie en haut à droite, un rectangle coloré par classe —, ses feuilles sont les profils, et le trait noir des 9 234 étiquettes superposées disparaît. `06-CAH.qmd` perd sa note sur `kk` et la RAM, et ses quatre `# long`.

**L'arbre par morceaux : mesuré, gardé hors de `R/`, dans `dev/hclust_chunked.R`.** Des tranches de points le long de l'axe 1, un arbre de Ward par tranche coupé en micro-classes, un arbre sur leurs centres pondérés, puis la consolidation — la voie de CURE ou de BIRCH. La qualité de Ward est la même (R² inter-classes égal ; même part d'individus plus proches d'un autre centre que du leur, ~1,5 % après consolidation, ~17 % sans, arbre exact compris : ces « isolés » tiennent à Ward, pas au découpage), et c'est quatre fois plus rapide à 20 000 points. Mais 0 à 26 % des individus changent de classe par rapport à l'arbre exact — autant que l'arbre exact lui-même quand on retire 1 % des individus au hasard (0,7 à 48 %). On ne peut donc le juger que sur la qualité, jamais sur l'égalité à `HCPC()`, et l'arbre exact en mémoire linéaire n'en aurait besoin que bien au-delà de 100 000 points distincts.

**Deux bogues trouvés.** Une ACM ajustée avec `ind.sup` voyait ses individus supplémentaires classés comme actifs — le réajustement perdait `ind.sup` — : elle est refusée, comme l'ACP. Et `HCPC()` rend les **lignes** d'une AC dans son propre ordre, trié le long de l'axe 1 (il teste `cluster.CA == "row"`, jamais vrai), ses colonnes dans le leur : les tests comparent par le nom.

**La consolidation pondérée, en option.** La consolidation de `HCPC()` ignore les poids de sondage : ses k-means comptent chaque individu une fois, même quand l'arbre a été pondéré. `consol = "weighted"` compte chacun selon son poids (poids de sondage, ou effectif d'une modalité d'AC) ; `TRUE` reste le défaut, donc les classes restent celles de FactoMineR. `stats::kmeans()` ne prend pas de poids : c'est un Lloyd à centres pondérés, parti des classes de l'arbre et exécuté sur les points distincts (des individus identiques partagent toujours leur centre le plus proche). Épinglé par deux faits : un poids de 2 vaut deux copies de l'individu, et chaque individu finit dans la classe du centre pondéré le plus proche. Sur `pc_AGD`, pondéré par `POND` : 13 à 15 % des individus changent de classe ; sans poids, 0,9 à 1,6 % seulement — l'écart tient donc aux poids, pas à l'algorithme. ⚠ Lloyd est un optimum local : l'inertie intra pondérée baisse à 6 classes (0,13167 contre 0,13238) mais monte un peu à 9 (0,09588 contre 0,09561), Hartigan-Wong trouvant parfois mieux même au critère pondéré.

**Au passage, R ≥ 4.1 redevient vrai.** `R/interpret.R` utilisait l'opérateur `%||%` de R de base, qui n'existe que depuis R 4.4, alors que `DESCRIPTION` annonce `R (>= 4.1.0)`. Les cinq usages sont réécrits sans lui : un défaut à `getOption()`, `$` sur `NULL`, `max()` sur un vecteur vide, deux `if`.

**Tests** : **560 assertions** (542), 0 échec, 0 avertissement, ~36 s ; `check` 0/0/0. **Dépendances** : `fastcluster` (+1 paquet, +0,3 Mo, aucune dépendance), `graphics` (paquet de base).

#### Phase 1p — un arbre pour toutes les coupes, un tableau qui lit l'analyse (DONE)

**Le geste reste une ligne dans `mutate()`, et ce qu'il faisait redonner disparaît.** Relevé dans le livre du M2S1, ses examens, 13 carnets d'exploration, `agd.md`, `ctall.R` et `pts_analysis.R` : l'arbre construit trois fois dans `06-CAH.qmd` pour une seule classification, les poids et les variables actives redonnés à chaque `clust_tab()` — le seul endroit où « les poids passent par un seul canal » cédait —, un bloc `fct_recode()` + `fct_relevel(sort)` pour nommer, `profiles = TRUE` écrit à chaque `ggmca(clust =)`, des barres de l'arbre qu'il fallait compter. Le document de conception, `dev/hierarchical_clustering.md`, porte le relevé, les mesures, les dix mécanismes pesés, le code de cours proposé et le branchement jamovi.

**L'arbre est construit une fois, coupé autant qu'on veut.** Mesuré sur `pc_AGD` : l'arbre 0,43 s, la coupe et la consolidation 0,05 s. La construction (`ward_tree()`) et la coupe (`cut_ward_tree()`) se séparent, et l'arbre est gardé pour la session sous une clé `rlang::hash()` de ce dont il est fait — coordonnées sur les `ncp` axes, poids, réponses : un arbre gardé ne peut pas être périmé, et une analyse refaite à l'identique le retrouve. 20 arbres par défaut, `options(ggfacto.clust_cache =)` pour en garder plus, `0` pour aucun. Les trois appels de 06-CAH passent d'environ 1,4 s à 0,66 s ; trois partitions dans un seul `mutate()` coûtent 0,67 s. Écartés, avec leurs raisons au document : l'arbre en attribut de la colonne (perdu par `[`, `factor()`, `case_when()`, périmé après un `filter()` — mesuré), une sous-classe vctrs (`if_else()` échoue contre un facteur ordinaire), un verbe qui recoupe une colonne existante, un `nb_clust` vectorisé, un cache disque. L'objet arbre explicite reste en réserve pour les expert·es (`clust_tree(res, ncp)` rendant un vrai `hclust`), et le même découpage construction/coupe est la couture d'un futur module jamovi, l'arbre dans le `$state` d'une Image.

**Nommer dans le même appel.** `hierarchical_clust(acm, ncp = 3, names = c("Petit écran" = 1, ...))`, dans le sens de `fct_recode()` (l'inverse, `"1" = "Petit écran"`, est accepté quand une seule lecture est possible), ou un vecteur sans noms dans l'ordre des classes. L'ordre du vecteur est celui des niveaux — plus de préfixes numérotés ni de `fct_relevel(sort)` — et `nb_clust` vaut le nombre de noms quand il n'est pas donné.

**Un arbre qui se lit.** Chaque barre des gains d'inertie porte le nombre de classes qu'elle fait, et le titre ce que garde la coupe : « 6 classes : la variance inter représente 68,6 % de la variance des axes 1 à 3 », calculée sur les individus, centres pondérés, après consolidation, et traduite avec les mots du cours (`clust_tree_caption()`).

**`clust_tab(res, data, clust)` lit l'analyse.** Même ordre que `ggmca()` : variables actives par défaut (`row_vars =` pour d'autres), poids de l'ajustement sous le nom de la colonne de l'utilisateur·rice (`res$source$wt` : la légende dit toujours « Weighted by POND. »), lignes analysées par `align_to_fit()` — une analyse d'un sous-ensemble se décrit avec la base entière. Une ACP donne des moyennes (cv) colorées en écarts-types (le Δ de Glass de tabxplor), la population passant sous le tableau : liée dedans, ses pourcentages rendaient chaque colonne `mixed`, et aucune moyenne n'était colorée. `shape =` (celui de `tab()`) coupe les nombres en modalités, `"sd_bands"` ou `"quintiles"`. Une AC renvoie au `tab()` à écrire. `gda_summary(footer =)` devient le seul poseur de pied de tableau.

**L'ancienne forme marche toujours.** `HCPC_tab(data, row_vars, clust, wt)` devient sa propre fonction dépréciée, et un `clust_tab()` qui reçoit d'abord un data frame y est ré-aiguillé par `sys.call()`, si bien que toutes les formes d'appel se lient comme avant ; la parité est épinglée. Chaque avis de dépréciation — ceux de `renamed_arg()` compris — tient désormais en une ligne et renvoie au guide, `https://bricenocenti.github.io/ggfacto/articles/ggfacto.html`. ⚠ C'est l'adresse que la vignette de la phase 1r doit publier.

**Sous-populations : le cadre existait, il manquait qu'on s'en serve.** La règle — filtrer dans le pipe de l'analyse, puis toujours donner la base entière — est celle de la phase 1m ; aucun document du cours ne l'employait. `res$source` garde désormais le nom de la base, et le refus le cite (« fitted on the 3 246 rows of `sub` »). Les pièges des carnets (`drop_na()` devant une ACM spécifique, `select()` qui efface l'identifiant, variables créées sur le sous-ensemble) sont au document ; l'extension des classes aux individus hors sous-population, par le centre pondéré le plus proche, y est proposée, pas implémentée.

**`profiles` s'allume avec `clust`.** `ggmca(acm, data, clust = cah)` dessine les profils colorés par classe ; `profiles = FALSE` l'emporte toujours.

**Deux bogues trouvés.** `pct = "row"` ne gardait que la première modalité d'une variable binaire, ce que seule la lecture en colonne permet. Et un `clust_tab()` à une seule variable-facteur échouait : tabxplor nomme alors sa colonne d'après la variable, pas `row_var`.

**Tests** : **609 assertions** (560), 0 échec, 0 avertissement, ~40 s ; `check` 0/0/0. **Dépendances** : `rlang (>= 0.4.10)`, pour `hash()`. Le cours (`formations_stat`) n'est pas touché : ses appels restent valides, avec l'avis de dépréciation.



#### Phase 1q — garder FactoMineR, mais le nourrir de profils de réponses (DONE)

**Recherche seule : rien dans `R/`, les tests, `man/`, `DESCRIPTION` ni `NEWS.md`.** Deux fichiers dans `dev/` : `analysis_engine.md`, la référence, et `analysis_engine.R`, le prototype — moteurs, harnais de parité, mesures —, une section par processus froid sous plafond mémoire, pour que chaque chiffre du document se rejoue d'une commande (son annexe B).

**Le verdict : ne pas vendoriser FactoMineR maintenant.** Passer au profil de réponses comme unité de l'ACM, FactoMineR restant le moteur ; demander d'abord en amont ce qui allégerait la dépendance ; garder prêt dans `dev/` un moteur natif d'environ 130 lignes, seul capable des très grands nuages. Critères GO/NO-GO du moteur natif dans le document (section 11) : deux tenus, un pas encore (à 10 questions, FactoMineR nourri de profils suffit), deux en attente — la réponse de l'amont, et le contact avec son mainteneur.

| Enquête Emploi, actifs occupés, EXTRI    | FactoMineR, individus          | FactoMineR, profils | moteur « lean » |
|------------------------------------------|--------------------------------|---------------------|-----------------|
| 1 million de lignes, 10 questions        | 36 s · 5,5 Go · objet 2,4 Go   | 4,0 s · 0,75 Go     | 0,25 s · 0,2 Go |
| 1,87 million, 15 questions (608 089 profils) | ~106 s · ~18 Go (extrapolé) | 32 s · 6,1 Go      | 2,1 s · 0,8 Go  |

**Ce que coûte la dépendance.** 49 paquets / 67,3 Mo (25 compilés) de l'arbre de ggfacto, et 1,0 s au premier appel d'une session — `library(ggfacto)` ne le charge pas. `car` seul en apporte 27 / 42,4, pour des fonctions que ggfacto n'appelle jamais ; un FactoMineR réduit à son cœur n'en coûterait que 2 / 4,4, mais garderait 0,5 s de chargement par `irlba` → `Matrix`. ⚠ Passer FactoMineR en `Suggests` ne sauve rien : le cours installe avec `dependencies = TRUE`.

**Le profil est exact.** Des individus aux mêmes réponses ont la même ligne du tableau disjonctif : fusionnés, ils laissent X′X inchangé. Mesuré contre `FactoMineR::MCA()` passé par l'ingress de ggfacto, sur `tea`, `pc_AGD` pondéré et l'Enquête Emploi, avec et sans `excl` : 1e-13 au pire, 1,1e-11 par la voie de Burt ; seules divergences, les signes instables de FactoMineR lui-même. Sur l'Enquête Emploi, les profils font 3 % des lignes à 8 questions sur dix ans, 8 % à 10, 32 % à 15 (65 % une fois retirés les passages répétés du panel). Le lien individu → profil coûte 0,1 s à un million de lignes. **La clé manquante à grande échelle est un découplage** : ggfacto demande tous les axes pour le tableau des valeurs propres, et FactoMineR calcule alors trois matrices n × (K − Q) que personne ne lit. Le tableau de Burt (K × K) donne toutes les valeurs propres, et les coordonnées des seuls axes demandés.

**Les bulles se calculent sur le tableau de Burt** (idée du mainteneur, en cours de phase) : les tableaux croisés de `active_tables = "active"` en sont les blocs. Construits depuis les tableaux de Burt pondéré et non pondéré des profils, puis confiés à `tabxplor::fmt()` pour la couleur et le format, ils reproduisent les 1 482 cellules de `pc_AGD` à l'identique — effectifs, pourcentages, écarts, codes couleur et texte — dix fois plus vite (0,81 → 0,08 s), 4,4 fois à un million de lignes. C'est le plus gros gain à portée d'un·e étudiant·e : le moteur, lui, ne pèse que 0,13 s d'une session de cours d'environ 6 s. data.table, même sur 12 fils, n'accélère rien : ces briques sont déjà en C.

**La compatibilité est concrète.** Un objet à la forme de FactoMineR passe factoextra, explor et GDAtools sans FactoMineR chargé, pourvu que `"MCA"` reste la première classe (GDAtools teste `class(x)[1]`). Sans FactoMineR installé, `print()` du même objet déroule 11 767 lignes, et les deux `plot()` du cours échouent. ⚠ ggfacto refuse aujourd'hui un `GDAtools::speMCA()` (`ggmca()`, `mca_interpret()`, `benzecri_mrv()`) : les branches GDAtools de `varsup()` ne servent à rien.

**Neuf bogues de FactoMineR 2.16 reproduits**, rédigés en brouillons d'issues à déposer par le mainteneur (annexe A) : `level.ventil` bouclant sans fin sur un facteur ordonné, l'avertissement des NA jamais émis, `na.method = "Average"` cassé, le repli `eigen()` défectueux, le signe laissé à LAPACK à un seul axe, les `v.test` gonflés par l'échelle des poids, `irlba` dépendant de la graine, `CA()` sur une ligne nulle avec `col.sup`, et un poids nul qui fait planter `MCA()` — cas ordinaire en enquête (EXTRI = 0), donc `MCA2(wt =)` aussi. L'amont répond vite : l'issue #41 a été corrigée le lendemain, et la 2.17 abandonne `ggtext`.

**Trois bogues latents de ggfacto trouvés, non corrigés** : `ggmca_3d(axes = 1:2)` échoue toujours (`select(-"Dim.3")` sur des colonnes `"Dim 3"`) ; une question aux modalités `y`/`n`, que FactoMineR renomme `var.y`, disparaît du modèle de `ggmca_data()` ; les ellipses d'une analyse pondérée ignorent les poids (`stat_ellipse(type = "t")`).

**Un manque d'attribution, quel que soit le verdict.** `varsup()` est copié de GDAtools et `R/clust.R` dérive de `HCPC()`, mais `Authors@R` ne nomme que le mainteneur, et il n'y a pas d'`inst/CITATION`. La politique du CRAN demande des rôles `ctb` (et `cph`) : à régler avant la 0.4.0, avec une citation qui renvoie à FactoMineR (JSS 2008), à Le Roux et Rouanet et à Benzécri.

**Au passage**, les lignes FactoMineR de `dev/dependency-audit.md` (39 paquets / 46,8 Mo, et « laissé tel quel : il est dans le titre ») renvoient désormais au nouveau document, avec les chiffres de l'arbre d'aujourd'hui.

**Ce que la phase n'a pas fait.** Aucune ligne de code du paquet, donc aucune suite relancée (609 assertions, inchangées). La phase suivante naturelle est un lecteur unique de l'analyse, centré sur les profils, avec FactoMineR pour moteur (section 11 du document).



#### Phase 1q-ii — les crédits, et quatre bogues latents (DONE)

**Le premier point du verdict de 1q, appliqué** : les crédits, les bogues latents de ggfacto, les textes pour l'amont. Suite : **632 assertions** (609), 0 échec, 0 avertissement, ~39 s ; `check` 0/0/0. **Le mainteneur a tranché** : FactoMineR reste le moteur, nourri des profils de réponses, et le moteur natif n'est pas poursuivi. La section 11 du document le dit désormais ; ses critères GO/NO-GO ont disparu avec la question.

**Les crédits.** `Authors@R` nomme en `ctb` et `cph` Nicolas Robette, pour `varsup()`, copié de GDAtools, et François Husson, Guillaume Le Ray et Quentin Molto, auteurs du code de `HCPC()` dont `R/clust.R` dérive la règle de coupe et le dessin de l'arbre. Le commentaire de `R/clust.R` nommait à tort les auteur·ices de la méthode. `inst/CITATION` cite ggfacto, puis FactoMineR (JSS 2008, sous son vrai titre : celui du `bibentry` de FactoMineR est fautif), Le Roux et Rouanet (2004, 2010), Benzécri (1979), Husson, Josse et Pagès (2010) et GDAtools. La règle du CRAN est citée dans le document, section 9.

**`mca_levels()` : les modalités d'une ACM lues par leur position** (`R/ingress.R`). FactoMineR renomme une modalité partagée par deux variables en `var_lv` (jusque dans `call$X`) et une modalité `y`/`n`/`Y`/`N` en `var.y` (dans `var` et `marge.col` seulement). Toutes les jointures par nom perdaient donc une question y/n :

- dans `ggmca()`, où elle disparaissait (G2) ;
- dans `mca_interpret()`, où son groupe valait `NA` ;
- dans `ggmca_initial_dims()`, qui échouait ;
- dans `ggmca_with_base_ref()`, qui perdait aussi la fréquence des modalités partagées.

Un seul lecteur positionnel sert désormais les quatre, et `mca_interpret()` affiche le nom de la donnée plutôt que celui de FactoMineR.

**Les poids nuls ou manquants.** FactoMineR plante sur un poids nul en ACM (B9), donne une coordonnée infinie en ACP et plante sur un poids manquant. `usable_weights()` laisse hors de l'ajustement une ligne de poids nul, avec un message, et `res$source` enregistre les lignes restantes : `mutate(hierarchical_clust())` met donc `NA` sur elles, et `ggmca()` reprend la base entière. Un poids manquant ou négatif est refusé en clair. Les individus supplémentaires d'une ACP sont renumérotés.

**`ggmca_3d(axes = 1:2)` échouait toujours** (G1) : `select(-"Dim.3")` portait sur des colonnes nommées `"Dim 3"`. La ligne était morte, puisque le mode 2D n'utilise pas ce tableau, et elle disparaît ; `scene =` n'est plus passé aux traces 2D, qui avertissaient. Le mode 2D n'avait jamais fonctionné au-delà de cette erreur.

**Les ellipses d'une analyse pondérée ignoraient les poids** (G3). Les deux couches portent désormais `weight = row.w` : `stat_ellipse()` pondère `cov.trob()` depuis ggplot2 4.0.0, minimum relevé en conséquence (ggiraph 0.9.6 l'exige déjà). Sans poids, l'ellipse est identique, et c'est épinglé.

**R ≥ 4.3 déclaré**, le plancher de FactoMineR 2.16 : l'ancien `R (>= 4.1.0)` n'était vrai qu'avec un FactoMineR plus ancien.

**L'amont.** Trois textes prêts à déposer par le mainteneur, dans `~/Documents/ggfacto_upstream/` : les neuf bogues de FactoMineR en une issue, deux propositions (`Suggests` ; profils et valeurs propres complètes) à déposer après la réponse, et une note à Nicolas Robette. Rien n'est déposé.

**La recherche pour la phase suivante**, versée au document (sections 5.1 et 7.1) :

- `FactoMineR::svd.triplet()`, exporté, décompose le tableau de Burt de ggfacto à 9e-14 de `MCA()`, en 3,5 s et 0,7 Go à 608 089 profils : c'est la voie légitime pour garder FactoMineR comme moteur à toute échelle.
- FactoMineR nourri des profils égale son ajustement sur les individus à 5e-13.
- Un objet ajusté sur les profils passe tout l'écosystème, sauf les fonctions de GDAtools qui reçoivent une variable par individu. `call$X` et `call$Xtot` restent, puisqu'explor les lit. Le seul amaigrissement simple garde `ind` et `svd$U` sur les premiers axes, comme le fait FactoMineR pour `excl` + `ncp`.
- ⚠ Chargement : sans `car`, `emmeans` ni `multcompView`, les imports de FactoMineR prennent encore 0,96 s (`showtext`, `sysfonts`, `irlba` → `Matrix`). Le tableau de la section 8 du document, qui annonçait 0,6 s de gain, est corrigé.


#### Phase 1q-iii — le profil de réponses comme unité : un seul lecteur, FactoMineR pour moteur (DONE)

**FactoMineR est nourri des profils de réponses, et une ACM n'est plus lue qu'à un seul endroit.** `multiple_correspondence_analysis()` passe à `FactoMineR::MCA()` les combinaisons distinctes de réponses actives, pondérées par la somme de leurs individus, et range dans `res$source` la clé individu → profil (`key`) et les poids individuels (`w`). L'objet reste celui de FactoMineR, classe comprise, avec une ligne de `$ind` par profil. Un seul lecteur, `mca_model()` (`R/model.R`, neuf), sait comment chaque moteur range une ACM — ajustement ggfacto, `FactoMineR::MCA()` sur individus, `GDAtools::speMCA()` et `csMCA()` —, et tous les consommateurs le lisent : modèle du graphique, bulles, classes, tableau d'interprétation, graphiques pédagogiques, alignement. Les 13 lectures de `call$X` et les 7 de `call$quali` n'existent plus qu'en lui, et trois dérivations des variables actives qui divergeaient sur un ajustement FactoMineR brut ont disparu. `varsup()` (95 lignes), `mca_levels()`, `answer_profiles()`, `level_counts()` et `level_clusters()` disparaissent ; `stacked_crosstab()` rejoint `dev/stacked_crosstab.R`, piste pour accélérer tabxplor lui-même.

| pc_AGD (9 234 individus, 5 312 profils)          | avant  | après       |
|--------------------------------------------------|--------|-------------|
| `MCA2()`                                         | 0,13 s | 0,10 s      |
| `ggmca_data(active_tables = "active")`           | 1,05 s | 0,17–0,31 s |
| `ggmca()` (bulles Burt désormais par défaut)     | 1,01 s | 0,22 s      |

| Enquête Emploi, 1 million d'actifs, 10 questions | avant (recherche) | après   |
|--------------------------------------------------|-------------------|---------|
| `MCA2()`                                         | 36 s, 5,5 Go      | 4,7 s, 1,2 Go |
| objet ajusté                                     | 2,4 Go            | 327 Mo  |
| bulles de Burt                                   | 3,8 s (le `tab()` empilé seul) | 0,87 s (`ggmca_data()` entier) |

**Exact.** Sur `tea[1:6]` pondéré, avec valeurs manquantes et `excl` : valeurs propres, coordonnées, contributions, cos2, v.test et η² des modalités, coordonnées individuelles, tous à moins de 1e-10 de FactoMineR sur les individus (3e-16 à 1e-14 mesurés). Le modèle d'un ajustement sur profils égale celui d'un ajustement sur individus, et le modèle du graphique aussi. Les classes restent celles de `HCPC()` — la référence des tests est désormais `HCPC()` sur un ajustement individuel (`mca_ind()`), puisque `HCPC()` sur l'objet classerait les profils.

**Les bulles se calculent sur les profils, cellules `tabxplor::fmt()`** (décision du mainteneur) : un `rowsum()` par variable en colonne sur les « unités » (profils × réponses non actives), les effectifs, pourcentages en ligne et écarts au Total du bloc calculés ici, couleur et texte laissés à tabxplor. `tabxplor::tab_counts()` existe mais, sur les blocs de Burt, ne va pas plus vite qu'un `tab()` empilé (0,5 s sur `tea[1:18]`). La parité est épinglée cellule par cellule contre `tab()` (`expect_cells_equal_tab()`, poids non dyadiques) : effectifs exacts, le reste à 2e-16, couleurs et texte identiques. **Sept bogues des bulles disparaissent** : l'effectif d'en-tête venait de la dernière variable en colonne ; le point central perdait les individus manquants de la dernière variable supplémentaire (« n=274 : 91 % » au lieu de 100 %) et la première modalité de chaque variable d'infobulle ; des lignes « Remove_levels » s'imprimaient ; la coupe des questions à deux modalités ne prenait jamais sur une batterie oui/non ; une modalité nommée `n` faisait planter les bulles ; `n=1e+05`. **Une ligne est étiquetée par sa modalité** : l'artefact `breakfast_lv` (un nom de colonne de tibble) disparaît, une modalité partagée par plusieurs variables se lit `no (lunch)` — seul changement de l'instantané. Un nombre dans `tooltip_vars_1lv` imprime enfin sa moyenne pondérée, comme la documentation le promettait (il échouait).

**Les modalités supplémentaires** sont le barycentre pondéré de leurs individus sur √λ, sommé sur les unités : la formule de `varsup()`, non arrondie (5e-7 d'écart). **`individuals` reste à une ligne par individu** : `calculate_ellipse()` de ggplot2 dimensionne son rayon sur `nrow - 1` degrés de liberté et `MASS::cov.trob()` teste sa convergence sur des poids absolus — l'affirmation contraire de `dev/analysis_engine.md` (4.5) était fausse, corrigée. Les points dessinés sont les profils distincts par leurs réponses **conservées** : identique sur tous les jeux d'essai, et `cleannames` ne fusionne plus deux points distincts.

**L'API.**
- `interpret(res)` : un verbe pour les trois analyses, méthodes d'une ligne vers `mca_interpret()` et `pca_interpret()` (exportées, alias muets, publiques en 0.3.2) et `ca_interpret()` (interne, jamais publiée) ; une seule page `?interpret`.
- `axis_coord(res, axes)` dans `mutate()`, comme `hierarchical_clust()` : ACM (coordonnée du profil de chacun), ACP (individus supplémentaires compris), AC (coordonnée de sa modalité) ; plusieurs axes donnent plusieurs colonnes, nommées par `axes`. Les deux partagent l'écriture sur les lignes, `to_data_rows()`.
- `active_tables = "active"` par défaut : le pari du paquet devient le comportement par défaut (`NULL` pour aucune bulle).
- `sup_vars`, `tooltip_vars`, `tooltip_vars_1lv` prennent des noms nus, comme dans `tab()` ; chaînes et vecteurs de noms restent acceptés sans avis (`select_vars()`).
- L'ingress refuse une seule variable active (FactoMineR échoue sur deux profils) et `ind.sup`, `quali.sup`, `quanti.sup`, `tab.disj` dans `...`.

**GDAtools.** `speMCA()` et `csMCA()` sont acceptés partout où une ACM l'est (GDAtools en `Suggests`, tests seulement). GDAtools oriente autrement certains axes, arrondit ses coordonnées et contributions à six décimales, et complète ses valeurs propres de zéros numériques (1e-32), que le modèle écarte. Un `csMCA()` est lu sur son sous-nuage, ses classes écrites sur ses lignes, `NA` ailleurs. `speMCA()` et `MCA2(excl =)` donnent le même modèle au signe des axes près.

**Crédits.** Plus aucun code copié de GDAtools : l'entrée de Nicolas Robette quitte `Authors@R` (décision du mainteneur), l'en-tête GDAtools d'`inst/CITATION` dit que ggfacto lit ses ajustements, et la note `~/Documents/ggfacto_upstream/03_GDAtools_note.md` est réécrite.

**Trouvés au passage.** `ggmca_with_base_ref(axes =)` titrait toujours les axes 1 et 2. `mca_interpret()` bornait les axes sur `eig` et non sur les colonnes de `$var$coord`.

**Hors du paquet.** Le carnet `pc08_gouts-musicaux-et-cinema.qmd` passe à `axis_coord(acm, axe)[ok]`, rendu à nouveau : η² identiques (33,8 / 10,1 / 26,5 sur l'axe 1). ⚠ Cassent et restent au mainteneur, dans `socio_public_services` : `HCPCprofiles()` et `mca_var_table()` (`Demarrage.R` et leurs copies), qui lisent `call$X`, `row.w` et `ind$coord` par individu, et les `FactoMineR::HCPC(res.mca)` réécrits par position (`ctall.R`), qui échoueront sur la longueur — à passer à `axis_coord()` et à `mutate(hierarchical_clust())`.

**Tests** : **1 787 assertions** (632), surtout les cellules des bulles une à une, 0 échec, 0 avertissement, ~47 s ; `test-model.R` neuf ; `check` 0/0/0. **Ce que la phase n'a pas fait** : le moteur B (`svd.triplet()` sur Burt) reste dans `dev/` ; l'objet n'est pas amaigri (`ind` sur les premiers axes) ; une variable supplémentaire à un million de lignes coûte encore 3 s, l'alignement et le groupement sur les individus.

#### Phase 1q-iv — un verbe graphique et un modèle de graphique pour les trois analyses (DONE)

**La clé manquante était du côté des graphiques.** Seule l'ACM avait un modèle de graphique et un moteur de rendu. `ggca()` était une fonction monolithique de 550 lignes à bulles maison, et une ACP n'avait aucune carte des individus : le cours passait par `plot(acp, choix = "ind")` + `gridExtra`. Désormais les trois analyses bâtissent le même modèle, que dessine un seul moteur. Un seul verbe, `ggfacto()`, s'enseigne à côté d'`interpret()` :

```r
ggfacto(acm, pc_AGD, sup_vars = c(SEXE, AGE), clust = cah, interactive = TRUE)
ggfacto(correspondence_analysis(tab(gss, c(relig, marital), c(partyid, race))) )
ggfacto(acp, ee, sup_vars = c(SEXE, CSTOTR), clust = cah)
```

**`ggfacto()`** est un générique S3, comme `interpret()`, qui aiguille vers `ggmca()`, `ggca()` ou `ggpca()`.
- Sa signature porte les arguments partagés, pour l'autocomplétion : `data`, `sup_vars`, `clust`, `axes`, `axes_reverse`, `type`, `profiles`, `active_tables`, `ellipses`, `title`, `xlim`, `ylim`, `text_size`, `size_scale_max`, `lang` et `interactive`. Le reste passe par `...` vers la fonction de l'analyse, qui le documente.
- Un argument qu'une analyse ne prend pas est refusé en clair, jamais ignoré. Pour une AC, ce sont `data`, `sup_vars`, `profiles`, `active_tables` et `ellipses` ; pour une ACP, `active_tables`.
- `interactive = TRUE` rend le widget. Par défaut, c'est le ggplot, que l'expert complète avec `+` avant `ggi()`.
- Pas de méthode `plot()` : FactoMineR possède `plot.MCA/CA/PCA`, et la redéfinir casserait `plot(acp, choix = "var")`. `autoplot()` a été écarté, au profit d'un verbe au nom du paquet.

**Le modèle partagé** (`R/plot-model.R`) :
- une colonne `role` (`active`, `sup`, `clust`, `central`) dit ce qu'est une ligne, et `color_group` NA vaut encre neutre (`na.value = "black"`) : les sentinelles `"active_vars"` et `"Central point"` disparaissent du code ;
- des aides partagées, dont les barycentres (÷√λ en ACM, non en ACP), les groupes de couleur, les points du nuage (triés du plus lourd au plus léger, à égalité par une suite de Weyl, pour qu'un plafond sur des poids égaux donne un échantillon régulier), les classes à la pluralité pondérée et la table des individus des ellipses ;
- **un moteur**, `ggmca_plot()` (déplacé dans `R/plot-render.R`) ;
- **trois lecteurs** : `mca_model()`, `pca_model()`, `ca_model()`.

Les bulles sont des blocs (`tip_block()`) sur un même constructeur (`R/tooltips.R`).

**L'AC.**
- **Ses variables supplémentaires voyagent dans son tableau** : dans un `tab()` à plusieurs variables en ligne ou en colonne, la première de chaque est active et les autres passent en `row.sup`/`col.sup` par position. Une matrice garde les `row.sup`/`col.sup` de FactoMineR, et un ajustement FactoMineR brut voit ses suppléments dessinés.
- `res$source` note, par position dans `call$Xtot`, la variable et le nom de chaque modalité : FactoMineR `make.unique()` les noms.
- Les bulles montrent le profil de chaque modalité sur chaque variable de l'autre marge, en deux passes. Elles sont épinglées cellule par cellule contre `tab(pct = "row")`. ⚠ Les fréquences viennent des marges, car empiler les blocs compterait deux fois.
- Les classes d'une marge (`clust = hierarchical_clust(ac, …)`) colorent ses modalités. Leur étiquette est au barycentre pondéré par les masses, qui est la projection supplémentaire de la catégorie fusionnée (vérifié contre FactoMineR).
- `CA2()` est un vrai alias.
- Les anciens arguments de `ggca()` gardent leur place :
  - `rowcolor_numbers` et `colcolor_numbers` deviennent `color_groups` ;
  - `filter`, qui n'était jamais lu, devient `discard_levels` ;
  - les sous-titres sont inertes, avec un avis.
- Un appel ancien tourne, mais ne ressemble plus au même graphique : couleurs par variable, suppléments dessinés, nouvelles bulles, plus de formes par marge.

**L'ACP.**
- `ggpca()` dessine le nuage des individus.
- Les modalités supplémentaires sont au barycentre, égales à `quali.sup` à 1e-10.
- Les bulles donnent la moyenne de chaque variable active, colorée par l'écart standardisé (Δ de Glass, comme `clust_tab()`), avec un `fmt` par modalité contre le total de son bloc, et s'accordent avec `tab()`.
- Les individus sont montrés avec leurs valeurs colorées et leur nom si les données en ont un.
- `ggpca_cor_circle()` rend un ggplot ; `interactive = TRUE` rend le widget.
- `wt` et `ind_name` de `PCA2()` passent par tidyselect.

**Le reste.**
- **Chaque graphique 2D porte la classe S3 `ggfacto_plot`**, qui survit à `+`, `ggplot_build()`, `ggsave()` et `girafe()`. `knit_print.ggfacto_plot()` le dessine à la largeur du chunk et à sa propre hauteur, par `include_graphics()` : les légendes et les renvois Quarto fonctionnent, vérifié en rmarkdown et en Quarto. Un `fig.height` ou un `fig.asp` explicite l'emporte, détecté contre le défaut du document ; `results = "hide"` retombe sur le tracé de knitr, qui y garde un graphique mais y jette une image. Les `fig.height = 8*1.141925` du cours peuvent partir.
- **La taille des points est calculée** : `sqrt(max/médiane)` des poids dessinés, bornée entre 4 et 20, 1,5 à poids égaux. Mesuré : tea 4 (inchangé), pc_AGD 14,1, là où le cours avait choisi 12 à la main.
- **Les graphiques parlent la langue de la session** (`lang =`, gettext `R-ggfacto`, 51 messages ; « Point moyen », le mot du cours). Le modèle porte sa langue.
- **Les graphiques se taisent**, sauf les groupes de couleur sous `options(ggfacto.verbose = TRUE)`.
- **`eigenvalues(res)`** donne le tableau des valeurs propres seul, par le même `eig_tab_of()` que les trois `interpret` ; l'instantané d'`interpret` n'a pas bougé d'un octet.
- `ggi()` laisse passer un widget.

**Bogues trouvés et corrigés (tous reproduits).**
- `type = "active_vars_only"` échouait.
- `out_lims_move = TRUE` ne déplaçait rien : il pose désormais les modalités sur les bords.
- `keep_levels` recyclait un vecteur de regex.
- `need_data()` nommait `ggmca` dans `ggmca_data()`.
- `ggmca_with_base_ref(axes = c(1, 3))` échouait.
- Dans `ggca()`, trois bogues : les étiquettes repoussées perdaient leur bulle, `filter` n'était jamais lu, et une faute de frappe dans `type` échouait sans rien dire.
- Le cercle ne lisait pas l'axe 10.
- `ggi(widget)` échouait.
- `ca_interpret()` comptait les suppléments dans son `n`.

**Tests** : 2 354 assertions (1 787), 0 échec, 0 avertissement, environ 60 s. Nouveaux fichiers : `test-ggca.R`, `test-ggpca.R` et `test-ggfacto.R`, plus les tests du knit, de la taille et de la langue. L'instantané des bulles d'ACM ne change que par « Contrib axe 1: » (le deux-points perd son espace) ; ceux de l'AC et de l'ACP sont nouveaux. NEWS.md n'a pas été touché.

**Ce que la phase n'a pas fait.**
- Une échelle de taille unique : `type = "points"` avec des profils les laisse petits.
- Les individus supplémentaires d'une ACP et le `quali.sup` d'une ACP FactoMineR brute ne sont pas dessinés.
- La mise en page de bookdown n'est pas vérifiée.
- **Phase 1r** : `?ggfacto` est la page du générique ; une page `_PACKAGE` ne prendra que `@aliases ggfacto-package`.
- **Phase 1s** : le cours passe à `ggfacto()`, `eigenvalues()`, la hauteur automatique des figures et `clust_tab(res, data, clust)`. Les `ca_interpret()` de `04-AC.qmd` deviennent `interpret()`.

**Après relecture du mainteneur.**
- **L'ACP se lit sur son cercle.** `ggfacto(acp)` seul dessine le cercle des corrélations. Demander des individus, des modalités supplémentaires ou des classes dessine le **biplot** : les mêmes flèches, remises à l'échelle du nuage (le cercle en tient les 90 % les plus proches), avec une légende qui dit de n'en lire que les directions. Les deux cercles sortent du même `variable_vectors()` et du moteur partagé : même encre sobre (`#34515e`) pour le cercle et les flèches, projections au survol. Dans le biplot, chaque nuage garde son échelle : les valeurs des axes, en gris, sont celles des individus, et le cercle porte ses graduations −1 / 1 dans l'encre des flèches. La légende « lire les directions » a disparu, les graduations suffisent. La bulle d'une variable s'ouvre sur sa moyenne (cv), et le point moyen donne n puis la moyenne (cv) de chaque variable. Une flèche s'allume avec son nom (au survol, un texte est coloré par `fill`, en or foncé sur la boîte jaune clair, là où il s'y noyait) ; les projections, tiretées comme les axes, ne portent plus d'id de survol, si bien qu'aucune ne capte le pointeur : dessinées transparentes, elles s'affichent en or par une feuille de style que `ggi()` ajoute (`:has()`), le temps que leur flèche est survolée. Les graduations −1 / 1 sont en gras, à l'intérieur du cercle, avec des tics vers l'intérieur. La bulle d'un individu (ou d'un profil) donne ses coordonnées sur les deux axes dessinés. `ggpca(variables = FALSE)` retire les flèches. `ggpca_cor_circle()` passe par le moteur, et prend désormais `axes_reverse`, `title` et les limites.
- **Les modalités supplémentaires d'une AC** s'écrivent en noir et en italique, sans point. **Et l'italique marque une modalité supplémentaire dans tous les graphiques** (`sup_in_italic = TRUE` par défaut, étiquettes comprises), puisque la couleur ne dit pas la même chose d'une analyse à l'autre ; les classes restent droites.
- **Survoler une modalité allume toutes celles de sa variable**, supplémentaire comme active : un id par variable.
- **Deux bogues de bulles venaient de ggiraph.**
  - Une bulle commençant et finissant par une balise est prise pour du html brut, et ses lignes fusionnent ; c'était le cas des individus d'une ACP dont la dernière valeur était colorée.
  - Près du bord droit, une bulle se tassait et se repliait.
  - Corrigés par une espace finale (`ggiraph_text()`) et par `white-space:nowrap`.
- ggrepel 0.9.8 nomme la bordure d'une étiquette `linewidth` ; `label.size` n'y fait plus rien.

#### Phase 1r — un seul vecteur d'entiers de la base à l'analyse (DONE)

**`res$source` devient `list(key, w, wt)`, et `key` a une entrée par ligne de la base de référence** — celle que l'utilisateur·rice a nommée : le profil de réponses de la ligne (ACM) ou sa ligne de `call$X` (ACP), `NA` pour une ligne laissée de côté. C'est le vecteur unique que demandait la phase : les lignes de la base et celles de l'analyse se répondent par lui, et `which(!is.na(key))` donne les individus ajustés. `n`, `rows` (qui valait `NULL` pour « toutes », d'où une branche chez chaque consommateur) et **`name` disparaissent** : le nom de la base ne servait qu'à un message d'erreur, qui parle désormais en effectifs (« fitted on 3 246 of the 9 234 rows of its data frame, and `data` has 9 300 »).

**Une seule entrée des lignes, `fitted_rows()`** (`R/ingress.R`), remplace `source_rows()`, `usable_weights()` et la renumérotation des `ind.sup` : la base de référence (le pipe rejoué avec un identifiant caché, comme avant, `reference_rows()`), puis `filter =`, puis les poids nuls, tout en positions de la base. **L'ajustement garde l'ordre voulu par l'utilisateur·rice** : `d |> arrange(age) |> mutate(x = ...) |> MCA2(...)` est ajusté dans l'ordre trié (les profils sont numérotés dans cet ordre, le `$ind` d'une ACP le suit), et seule la correspondance avec `d` est enregistrée. Une ACM en lit ses individus dans l'ordre de la base, par leurs profils ; une ACP retrouve l'ordre de `call$X` en triant les lignes analysées par leur `key`. `ggfacto(res, d, ...)` s'aligne donc sans condition sur ce que contenait le pipe ; c'est `d` qu'on rend ensuite, pas sa version triée, refusée (`test-clust.R` l'épingle). Au passage, un poids manquant **hors** du sous-ensemble n'est plus refusé.

**`filter =`**, dans `multiple_correspondence_analysis()` et `principal_component_analysis()`, juste avant `...` pour qu'aucun appel positionnel n'y arrive : une condition évaluée dans `data`, `NA` valant FALSE comme dans `dplyr::filter()`, refusée en clair si elle n'est pas logique ou ne garde aucune ligne. Même `source`, mêmes valeurs propres et même modèle que le pipe équivalent (épinglé), et il se combine au pipe (intersection), aux poids nuls et à `excl`. Les individus supplémentaires d'une ACP y échappent. ⚠ `tabxplor::tab(filter =)` est marqué *superseded* là-bas ; il se justifie ici parce qu'un sous-ensemble déclaré dans l'appel se prouve toujours, là où un pipe `select()`, `slice_sample()` ou `%>%` ne se prouve pas. `%>%` reste non pris en charge : son expression n'est que `.`, et la reconstruire depuis `sys.calls()` serait fragile ; le refus renvoie à `filter =`.

**Un seul contrôle à chaque alignement, `same_individuals()`** : les réponses actives des lignes retenues doivent redonner le profil de chacune (un `match()` d'entiers par variable contre les codes du modèle, au lieu d'une comparaison de chaînes), et leurs poids, quand `data` a la colonne, ceux de l'ajustement — ce qui attrape deux lignes de même profil et de poids différents échangées. Mesuré : 10 ms contre 19 ms sur 9 234 lignes, 0,26 s contre 1,08 s sur un million de lignes à 10 questions, poids compris. ⚠ Deux lignes échangées aux réponses **et** aux poids identiques passent inaperçues : elles sont indiscernables dans tous les nombres que calcule le paquet. L'ordre-indépendance par contenu (réévaluer le filtre, apparier par profil et poids) a été écartée avec le mainteneur : deux mécanismes, et une quosure stockée qui peut se périmer.

**`is_in_analysis(res)`**, nouvelle exportée : TRUE sur les lignes analysées, FALSE ailleurs (filtrées, de poids nul, individus supplémentaires d'une ACP), dans `filter()` / `mutate()` ou seule sur la base de référence — `pc_AGD |> filter(is_in_analysis(acm)) |> tab(...)` décrit la population analysée sans réécrire la condition. Une AC est refusée en clair : sa population est celle de son tableau, filtrée par `tab()`. `to_data_rows()` prend pour cela un `fill`, et rend toujours un vecteur de la taille de la base hors de `mutate()`.

**Partout où c'est pertinent.** Toutes les fonctions qui reprennent la microdonnée passaient déjà par `fit_rows()` : `ggfacto()`, `ggmca()`, `ggmca_3d()`, `ggpca()`, `clust_tab()`, `hierarchical_clust()`, `axis_coord()`, et désormais `is_in_analysis()` ; les tests les exercent sur un ajustement de sous-ensemble à qui l'on rend la base entière, ACM et ACP. `csMCA()` s'y range naturellement (sa clé est `NA` hors du sous-nuage). Les graphiques pédagogiques et `ggpca_3d()` ne lisent pas la microdonnée.

**`profiles = TRUE` par défaut, partout** (décision du mainteneur, par simplification) : `ggfacto()`, `ggmca()` et `ggmca_data()` dessinent le nuage des individus sans qu'on le demande, comme `ggpca()` le faisait déjà. Pour une ACP, `ggfacto(acp)` s'ouvre donc sur le **biplot** ; le cercle des corrélations seul est `ggfacto(acp, profiles = FALSE)` (ou `ggpca_cor_circle()`). Un appel ancien tourne toujours, mais son graphique a désormais des profils ; `profiles = FALSE` rend l'ancien. `max_profiles` passe de 5 000 à 2 000 (ACM et ACP), pour que ce défaut n'alourdisse pas les widgets.

**Un bogue trouvé** : `clust_tab()` d'une ACP pondérée échouait (`rlang::ensym(wt)`), un symbole passé en valeur par `rlang::exec()` ; injecté (`wt = !!wt`) comme dans les deux autres `tab()` de la fonction.

**Tests** : la matrice des sous-ensembles dans `test-ingress.R` — chaque forme de pipe prouvable, `filter =` seul et combiné, les formes non prouvables (sous-ensemble devenu sa propre référence, base entière refusée en effectifs), et chaque façon dont une base rendue peut différer (triée, raccourcie, allongée, recodée dans ou hors du sous-ensemble, échange de poids, colonne de poids retirée, `mutate()` groupé), plus les ajustements FactoMineR bruts et `csMCA()`. **2 439 assertions** (2 354), 0 échec, 0 avertissement, ~60 s ; `check` 0/0/0. Documentation : en-têtes de `R/ingress.R` et `R/model.R`, `?multiple_correspondence_analysis`, `?principal_component_analysis`, `?is_in_analysis`, `dev/hierarchical_clustering.md` §8.

#### Phase 1s — le cours enseigne un seul geste (DONE)

**Chaque analyse s'écrit désormais d'une seule façon dans `formations_stat`, celle que l'examen fera recopier** : l'analyse, `interpret()`, `ggfacto(…, interactive = TRUE)`, puis `mutate(hierarchical_clust())` et `clust_tab(res, data, clust)`. Livre du M2S1 (03 à 08, annexes), examens 2025 (`Examen`, `Correction`, `Substit`), `agd.md` du skill d'exploration et 13 carnets : plus aucun `ggmca`/`ggca`/`ggpca_cor_circle`/`ggi(gg…())`, `*_interpret()`, `get_footer_tabs()`, `clust_tab(data, …, wt =)`, `fct_recode() |> fct_relevel(sort)`, `profiles = TRUE`, ni hauteur de figure à la main ; `eigenvalues()` montre le tableau des valeurs propres là où le texte l'explique. Le code mort de l'ancienne API commenté (≈ 900 lignes à la fin de `03-ACP`) est retiré, les brouillons en prose restent. Le cercle des corrélations est `ggfacto(acp, profiles = FALSE)` ; le biplot remplace `plot(acp, choix =)` + `gridExtra`. Les classes se nomment par `names =`, et `05-ACM` gagne une courte section « ACM sur une sous-population » (`filter()` dans le pipe, puis la base entière). Carnets reknités : chiffres identiques. Livre rendu en entier, sans erreur.

**Trouvés dans le cours et corrigés** : `04-AC` ne tournait plus (`ca_interpret()` n'est pas exporté) ; `03-ACP` interprétait les axes 1 à 4 de l'ACP à trois variables (l'ACP à sept variables n'était jamais évaluée), et sa correction citait des chiffres qui avaient dérivé ; `04-AC` écrivait les noms d'axes des exercices sur la mauvaise AC ; le graphique `axe-specific` de `08` ne s'affichait pas, et ses pourcentages de variance étaient périmés ; les figures pédagogiques de `05` filtraient la sentinelle disparue `"active_vars"` (réécrites sur `ggmca_data()$vars_data` et `role`) ; la prose de `06` annonçait « trois classes » pour une coupe automatique qui en fait neuf ; `04-AC` disait les votes bleus et les CSP vertes.

**Dans le paquet.** Les exemples des trois analyses enseignent le même geste (`interpret()`, `ggfacto()`, `ggfacto(interactive = TRUE)`) ; celui de l'ACP met `cyl` en supplémentaire au lieu de l'activer. L'arbre de `hierarchical_clust()` se lit dans une figure knitr : la grille de `HCPC()` n'est plus carrée (`respect`), qui la centrait en rétrécissant et coupait sa légende ; chaque texte est réduit à sa cellule ; les barres s'arrêtent à 10 classes (ou `nb_clust`). Les descriptions de `ggpca_cor_circle()` et `ggpca()` disent le défaut de la phase 1r, le biplot. `dev/hierarchical_clustering.md` §10 est le code du cours, et ne range plus `filter =` parmi les idées écartées. **Suite** : 2 439 assertions, 0 échec, 0 avertissement ; `check` 0/0/0.

**Après relecture : `name_axes()` et les valeurs manquantes d'une ACP.**
- **`name_axes(res, "…", "…")`**, exportée : les noms des axes dans leur ordre, `""` pour un axe pas encore nommé (le cours écrit `name_axes(acm, "", "", "")` en attente d'être rempli), `"3" = "…"` pour un axe seul (non enseigné). Graphiques et tableaux d'interprétation (ACM, AC : « Axe 1 : 23,4 % de variance (mod. 83 %) — nom ») les impriment ; une ACP garde ses en-têtes nus, qui sont des noms de colonnes. Écarté : un argument de `ggfacto()`, à répéter sur chaque graphique et à indexer dès `axes = c(2, 1)`. Le cours passe de `acm$axes_names[k] <-` à `name_axes()` ; ses corrections d'exercice font grandir une seule ligne d'un axe à l'autre.
- **Une valeur manquante d'une ACP va à la moyenne pondérée de sa variable**, en silence, là où elle n'ajoute rien aux axes : l'équivalent exact d'`excl` en ACM spécifique. FactoMineR imputait la moyenne NON pondérée (mal centrée sous des poids de sondage) et avertissait. Les cellules sont gardées dans `res$source$na`, et `pca_observed()` les restitue : la bulle d'une flèche dit « missing: 3 (9.4%), placed at the mean », celle d'un individu `mpg: NA`, et le bloc d'ouverture d'`interpret()` donne moyenne et écart-type observés et une colonne `NA`. `na = "drop"` écarte plutôt les lignes. Mesuré sur le bonus de `03-ACP` (1 311 lignes sur 22 655) : deux chiffres de la correction bougent d'un point.
- **Deux bogues latents trouvés** : `weighted.var(na.rm = TRUE)` gardait le poids d'une valeur manquante au dénominateur (la variance d'une imputation à la moyenne) ; `pca_interpret()` appariait les lignes des individus supplémentaires de `call$X` aux poids des seuls actifs.
- **Suite** : 2 470 assertions (+31). Deux messages traduits de plus (56).

**Proposé, pas fait.** (1) `ggpca_cor_circle()` n'est plus enseigné : la garder exportée ou la déprécier. (2) `max_profiles = Inf` à enseigner peut-être (commentaire html dans `05-ACM`).

#### Phase 1t — un guide et un site (DONE)

**Un guide court en deux langues, un site pkgdown dans le thème de tabxplor, un README de quelques lignes.** Le guide (`vignettes/articles/ggfacto.Rmd`, « Get started », la page que vise `GGFACTO_GUIDE`, et `ggfacto-fr.Rmd`, écrit d'abord) montre en ~150 lignes le même geste pour les trois analyses, sur les données des exemples : l'ACP de `mtcars` (moyenne, écart-type et coefficient de variation en tête d'`interpret()`, moyennes au survol, `cyl` en supplémentaire), l'AC `relig × partyid` de `gss_cat` sans non-réponses (13 × 8 modalités, 76 % sur l'axe 1 ; le `tab(color = "contrib")` d'abord, puis `interpret()`, `name_axes()` et les profils au survol), l'ACM de `tea` (taux de Benzécri, profils de réponses et tableau de Burt au survol) et sa classification (l'arbre, six classes nommées, `clust_tab()`, le graphique des classes en statique). Le français reprend le vocabulaire du cours ; l'anglais est écrit pour lui-même, dans le vocabulaire courant de l'AGD. La page d'accueil (`pkgdown/index.Rmd`) : deux paragraphes, le crédit à FactoMineR et à ses quatre auteurs, `interpret(axes = 1:2)` de l'ACM de `tea` et son graphique interactif aux classes colorées. La référence est rangée par usage, chaque sujet une fois : le geste commun aux trois analyses, puis ce qui est propre à chacune, l'interactivité et l'export, le retour aux données, les graphiques pédagogiques, les détails, le déprécié. Le README (texte seul) renvoie au site ; `README.Rmd`, `readme_plot.png` et les neuf `man/figures/README-*.png` disparaissent.

**Pourquoi le guide n'est pas sur le CRAN.** Mesuré : la page autonome du guide pesait 10,3 Mo, dont 8,4 Mo de polices. ggiraph 0.9 embarque en base64 les quatre familles Liberation (sans, serif, mono, symbol) dans toute page autonome, alors que les graphiques ne dessinent qu'en sans. `girafe_widget()` n'embarque plus que Liberation Sans (`gdtools::font_set()`, `ggi(font_set =)` pour une autre) : un widget autonome passe de 9,2 à 3,6 Mo, le guide à 4,75 Mo — encore trop pour une vignette, d'où deux articles web, ni `VignetteBuilder` ni vignette à construire au `check`. Sur le site, les polices sont des fichiers partagés et mis en cache.

**Deux bogues de `ggi(savewidget = TRUE)` trouvés en route.** Le fichier gardait la boîte 960 × 500 de htmlwidgets, qui rogne le graphique dans un cadre : il remplit désormais sa fenêtre ou son `<iframe>`, par `fill_page()` (`R/knit.R`), partagé avec les pages que `ggfacto.widget_dir` écrit. Et `htmlwidgets::saveWidget()` laissait son dossier `<nom>_files` à côté (il le supprime relativement au répertoire courant) : l'enregistrement se fait depuis le dossier cible. Deux tests. Et sur le site, toutes les couleurs des bulles disparaissaient : le `strong, b { color: #000 }` de bootstrap l'emportait sur la couleur héritée du `<font>` ; `tooltip_ink()` y répond dans chaque widget (un test). La page d'accueil dépend de `fill_page()` : pkgdown ne lit qu'un `index.md` déjà tricoté, dont il ne peut pas livrer les scripts d'un widget ; le graphique y est donc une page autonome dans `pkgdown/assets/`, montrée dans un cadre à son propre ratio. Ni `index.md` ni ce fichier ne sont suivis par git : la CI (`pkgdown.yaml`, déploiement depuis main seulement) les tricote avant `build_site_github_pages()`. `dev/site_prune.R` retire aussi `docs/CLAUDE.md`, que pkgdown 2.2 copie pour `llms.txt` (sans effet sur main, qui n'a pas de `CLAUDE.md`).

**Dépendances.** `tabxplor (>= 2.0.1)`, la version du CRAN, au lieu d'un numéro de développement ; `gdtools (>= 0.5.0)` en Imports (déjà installé : ggiraph l'importe), `ggiraph (>= 0.9.6)` (le premier à prendre `font_set`), `Config/Needs/website: pkgdown, BriceNocenti/txtheme`, l'URL du site dans `DESCRIPTION` et `inst/CITATION` ; `LazyData` disparaît (il n'y a pas de `data/`).

**Suite** : 2 498 assertions, 0 échec, 0 avertissement ; `check` 0/0/0. Le site se construit sans problème signalé (`dev/build_site.R`).

**Proposé, pas fait.** (1) `clust_tab()` titre ses colonnes `clust`, `lvs` et `Ensemble` — un mot français dans le guide anglais — au lieu du nom de la variable de classes, de rien, et du `Total` traduit ; `HCPC_tab()` partage ces titres par parité. (2) L'ACM de `tea` est haute (l'axe 2 monte à 2,3 pour `tea shop`) et ses étiquettes se chevauchent au centre : c'est le vrai graphique, sans `ylim`. (3) En anglais, les axes s'intitulent `Axe 1` (le msgid lui-même).


#### Phase 1u — le code du cours 2025 tourne sur la 0.4.0 (DONE)

**Le livre donné aux étudiant·es l'an dernier tourne, bloc par bloc, sur la 0.4.0.** `books/M2_CES_Multi` (`formations_stat@84ab22d`, intact avec ses données dans `~/formations_stat_BACKUP_2026-08-30-1414/`) a été exécuté comme knitr l'exécute — les blocs `eval = FALSE` que les étudiant·es tapaient compris, 232 blocs sur dix chapitres —, une fois sous ggfacto 0.3.2 + tabxplor 1.3.1, une fois sous la 0.4.0 + tabxplor 2.0.1, chaque chapitre dans son propre processus. Rapport et harnais : `~/Documents/ggfacto_backcompat/`. Après correctifs, **aucun appel ggfacto du cours n'échoue**, les valeurs propres sont celles de la 0.3.2 et les **20 variables de classes sont identiques, individu par individu**.

**Ce qui cassait : `FactoMineR::HCPC(MCA2(...))$data.clust` dans `mutate()`** — le cœur de la leçon de CAH et des deux examens 2025 (11 blocs, dont 7 par ricochet : les `cah =` et `HCPC_tab()` sur une colonne jamais créée). `MCA2()` était un alias de l'ajustement sur profils ; `$data.clust` avait 5 312 lignes pour 9 234 individus. **`MCA2()` garde désormais l'ajustement de la 0.3.2 sur les individus**, par la même ingestion (`mca_ingress(units =)`), mêmes arguments et mêmes défauts que le nom long ; il sera déprécié dans quelques versions. `source$key` devient « la ligne de `call$X` de chaque ligne de la base » (la convention de l'ACP), et `mca_model()` réduit **tout** ajustement à ses profils — l'identité sur un ajustement sur profils, +0,8 ms sur pc_AGD —, si bien que les deux noms donnent le même modèle (`X`, `key`, poids, modalités identiques, coordonnées à 1e-14), donc les mêmes graphiques, tableaux et classes, sans une branche de plus chez les consommateurs.

**Les noms courts sont les noms de la 0.3.2, gardés pour l'ancien code** (décision du mainteneur) : `PCA2()` reste un vrai alias, son ancien comportement étant le nouveau (03-ACP : 0 régression) ; `CA2()`, ajouté en 0.4.0 et jamais publié, disparaît ; aucune fonction nouvelle n'a de nom court. **`ggi(iframe =, pixel_width =)`**, arguments de la 0.3.2, sont acceptés avec un avis, puis ignorés (ils échouaient dans ggiraph).

**Écarts gardés, voulus** : un `MCA2()` sans `excl` sur des données manquantes exclut les modalités manquantes (défaut `excl = NA`, choisi par le mainteneur ; le bloc de démonstration de 08-Explo bouge de 0,1 à 0,2 point) ; l'imputation pondérée de `PCA2()` (4e décimale) ; les tableaux d'interprétation refondus ; `HCPC_tab()` identique **cellule pour cellule** (252 pourcentages et effectifs pondérés), sa ligne en double `all_col_vars n` en moins et son `n` imprimé dans `Ensemble` ; les avis de dépréciation, une fois par session.

**Hors de ggfacto, et laissés** : les figures d'enseignant·e de 05-ACM qui lisent les internes de la 0.3.2 (sentinelle `"active_vars"`, `kableExtra::remove_column()` sur `mca_interpret()`), hors périmètre par décision du mainteneur ; trois blocs de 04-AC sur des internes de tabxplor (`:::`). ⚠ **Une régression de tabxplor 2.0.1, API exportée, à corriger là-bas** : `tab_plain(..., num = TRUE, df = TRUE)` rendait un `data.frame` à noms de lignes (1.3.1), il rend un tibble dont la première colonne est la variable en ligne, et `FactoMineR::CA()` s'y arrête (« not quantitative ») — toutes les AC de 04-AC et 08-Explo, 36 blocs. Le harnais remodèle cette sortie pour mener le code jusqu'à `ggca()`, qui passe ensuite partout.

**Tests** : les tests qui utilisaient `MCA2()` comme ajustement sur profils passent à `fit_mca`, vrai alias de test du nom long (un wrapper casserait le rejeu du pipe) ; un bloc `MCA2()` dans `test-ingress.R` épingle l'ajustement sur individus, le modèle égal à celui du nom long, `HCPC(MCA2())` égal à `hierarchical_clust()` en `mutate()` (pondéré, avec manquants), l'ordre d'un `arrange()` et les sous-populations ; `ggi(iframe =)` dans `test-knit.R`. **2 496 assertions**, 0 échec, 0 avertissement ; `check` 0/0/1, la note étant le dossier `.claude/` qu'une session Claude Code crée à la racine, désormais dans `.Rbuildignore`.

#### Phase 1v — publication de la 0.4.0 (DONE)

**La procédure est écrite une fois pour toutes** : `dev/release_checklist.md`, celle de tabxplor sans jamovi ni dépendance inverse — `dev` / `main` / `gh-pages`, le contrôle préalable dans l'ordre (suite, `check(manual, remote, incoming)`, le contrôle `_R_CHECK_DEPENDS_ONLY_`, `check_pkgdown()`), la branche `release/x.y.z` sans `dev/` ni `CLAUDE.md` et la preuve que son arbre est celui de `dev`, la PR fusionnée par un **commit de fusion**, puis l'URL, rhub et win-builder **après** le déploiement du site. « Aide-moi à publier la v0.x.y » doit suffire.

**Préparé sur `dev`.** `Version: 0.4.0`, et la description nomme les trois analyses. `NEWS.md` : la section 0.4.0 réécrite en une trentaine de lignes — l'ancienne annonçait `ggi(iframe =)` supprimé, R ≥ 4.1 et ggplot2 ≥ 3.4, trois choses fausses. `cran-comments.md` repris de tabxplor, liens à remplir. `CRAN-RELEASE` (2021) supprimé. `R-CMD-check.yaml` repris de tabxplor (lancé aussi sur `dev`, `workflow_dispatch`, `checkout@v5`), `rhub.yaml` ajouté — rhub ne se déclenche que depuis la branche par défaut, donc après la fusion.

**Deux choses trouvées par les contrôles.** Les exemples de `ggmca_3d()` et `ggpca_3d()` échouaient sans plotly (`Suggests`) : `@examplesIf requireNamespace("plotly")`. Et `tests/testthat/_problems/`, deux reproductions d'échec écrites par testthat le 18 septembre, était suivi par git et serait parti dans l'archive : retiré, et ignoré.

**Résultats** : suite 2 498 assertions, 0 échec ; `check(manual, remote, incoming)` 0/0/1, la note étant les 404 du site, jamais déployé (pas de branche `gh-pages`) ; contrôle `nosuggests` 0/0/0 ; `check_pkgdown()` propre, le site se construit.

**Publié jusqu'à la soumission.** PR #2 fusionnée par commit de fusion, GitHub Pages sur `gh-pages`, `url_check()` propre, R-CMD-check de `main` et rhub (six plateformes) `Status: OK` sans note, win-builder soumis. La CI a demandé deux correctifs : XQuartz sur le runner macOS (le binaire de gdtools, que ggiraph importe, lie `libXrender`), et un instantané ACP rendu indépendant du gras du `Total` (tabxplor 2.0.1 du CRAN le perd, sa version de développement le garde). win-builder `Status: OK`. **Acceptée par le CRAN le 22 septembre 2026**, sans relecture humaine (contrôles automatiques Debian et Windows sans note) ; tag `v0.4.0` sur le commit de fusion `e67bd06`, release GitHub, `dev` en 0.4.0.9000.



### Phase 2 — à venir

#### Phase 2b — l'AC d'un tableau juxtaposé : `active_vars` et `sup_levels` (DONE)

**DONE — `correspondence_analysis(active_vars =, sup_levels =)`** (24 novembre 2026) :
- **La demande** (cours de M2S1, formations_stat) : refaire en classe une AC de Bourdieu (*La Noblesse d'État*) depuis un `tab()` de l'école par plusieurs variables, en choisissant la variable active.
- **Décisions du mainteneur** : `active_vars`, à l'image de l'ACM, plutôt qu'un `sup_vars` (essayé, trop verbeux : on écrivait toutes les supplémentaires) ; le défaut de 0.4.0 gardé, la première variable de chaque marge active, plusieurs variables actives étant l'exception, choisie ; `sup_levels` pour une modalité seule. La règle des exemples et du cours : soit aucune variable active nommée (la première de chaque côté : `tab(d, ECOLE, c(PROF_PERE, DIPLOME_PERE), wt = N, na = "drop") |> correspondence_analysis()`), soit toutes, celle de l'autre côté comprise (`active_vars = c(ECOLE, PROF_PERE, MENTION_BAC)`).
- **Le code** : `ca_sup()` (`R/ca.R`) traduit les deux arguments en positions, marge par marge (une marge que `active_vars` ne nomme pas garde sa première variable) ; `res$source$active` garde les variables actives, que `ca_interpret()` imprime réunies (« partyid + race ») ; `call$X` garde la première variable active de chaque marge, que `axis_coord()` et `hierarchical_clust()` cherchent dans les données ; `ca_model()` lit la fréquence d'une modalité sur un seul bloc de l'autre marge, sans quoi un tableau juxtaposé la comptait une fois par variable.
- **Les tests** : `fx_ca_juxt()` et quatre tests (le tableau juxtaposé égal à `FactoMineR::CA()` sur les tableaux collés, `sup_levels` et ses refus, `active_vars` marge par marge, la fréquence comptée une fois et l'en-tête de `interpret()`).

#### Phase 2c — la 0.5.0 pour le cours d'AGD : `proj`, les infobulles des supplémentaires, trois axes (DONE)

**DONE — `proj =`, `active_tables = c("active", "sup")`, `interpret(axes = 1:3)`** (24 novembre 2026) :
- **La demande** (M2S1, formations_stat) : une démarche d'examen d'AGD plus directe, et une version au CRAN avant la séance du 9 décembre (envoi avant le 28 novembre).
- **Décisions du mainteneur** : les variables supplémentaires d'une ACM restent dans `ggfacto(sup_vars =)` (pas dans l'analyse) ; les projections ne se dessinent que sur demande, jamais au survol ; `clust_tab()` ne change pas (deux tableaux, les supplémentaires en ligne) ; `interpret()` montre trois axes par défaut partout.
- **Le code** :
  - `projection_layers()` (`R/plot-render.R`), lue par le renderer unique, donc par l'ACM et l'AC : deux pointillés par modalité nommée et sa coordonnée sur chaque axe, avec la virgule en français ; un nom que le graphique n'imprime pas est refusé en le disant ; `get_data = TRUE` les rend dans `projections_coord` ;
  - le défaut `active_tables = c("active", "sup")` (`ggfacto.MCA`, `ggmca()`, `ggmca_data()`) : sans variable supplémentaire, rien ne change ; une classe, rangée parmi les supplémentaires, montre elle aussi ses tableaux croisés avec les actives ;
  - `mca_interpret()` et `ca_interpret()` passent de 1:5 et 1:2 à 1:3, coupés au nombre d'axes de l'analyse.
  - un objet qui contient des noms de variables (`variables_sup <- c("SEXE", "AGE")`) se passe tel quel, sans `all_of()` ni la notice de tidyselect, à l'ACM, à l'ACP et à `clust_tab(row_vars =)`, comme il l'était déjà à `ggfacto(sup_vars =)` : tous les sélecteurs passent par `select_vars()` (`R/utils.R`). Le cours écrit ses listes une fois, en tête du script (décision du mainteneur).
- **Les tests** : le défaut des infobulles (`test-ggmca-data.R`), trois tests de `proj` (`test-plots.R`), les axes par défaut (`test-interpret.R`), l'objet de noms partout (`test-ingress.R`). Les quatre instantanés d'`interpret()` passent en variantes (`_snaps/tabxplor-md-cran/`, `_snaps/tabxplor-md-dev/`), choisies par `tabxplor_md_variant()`, qui lit la mise en forme du pied markdown de tabxplor (les deux construisent sous le numéro 2.0.1) ; la variante CRAN est engendrée avec le tabxplor du CRAN installé dans `~/.cache/ggfacto/cran_lib`, où la suite passe aussi. 2 542 assertions, 72 s, avec les deux tabxplor ; `R CMD check` 0/0/0.
- **Documentation** : `NEWS.md`, `cran-comments.md`, les deux guides (une ligne sur les infobulles, une sur `proj`), les pages d'aide.

#### Phase 2d — publication de la 0.5.0 (DONE)

**DONE — la 0.5.0 vérifiée sur le code des séances, puis menée jusqu'à l'envoi** (4 décembre 2026) :
- **Le code des séances** : un harnais hors du dépôt (`~/.cache/ggfacto/backcompat_050/`, rapport dans `~/Documents/ggfacto_0.5.0_verification/`) exécute les 228 blocs R de quatorze documents (le livre d'AGD et l'archive 2025-2026 de formations_stat, `eval: false` compris) sous la 0.4.0 du CRAN et sous la 0.5.0, avec le même tabxplor ; chaque graphique en PNG, chaque widget en SVG, chaque tableau en `tab_md()`. Aucun bloc ne régresse ; les tableaux ne changent que par les axes par défaut ; les données et les calques des graphiques sont identiques.
- **Mesuré** : ggrepel s'arrête au bout d'un temps fixé (`max.time`), si bien qu'un même graphique dessiné deux fois avec la même graine déplace quelques étiquettes (0,3 à 0,5 % des pixels). Une comparaison au pixel près entre deux versions ne prouve donc rien sur les étiquettes : comparer les données et les calques. Les infobulles des supplémentaires font grossir les widgets de 2,6 % en tout, de 8 % au plus.
- **Contrôles** : suite (2 542 assertions) verte avec les deux tabxplor ; `check(manual, remote, incoming)` et `nosuggests` 0/0/0 ; `check_pkgdown()` propre.
- **Publication** : `NEWS.md` en cinq lignes ; PR #3 fusionnée (`d5fb6c0`) ; R-CMD-check de `main`, rhub (six plateformes) et win-builder `Status: OK`, `url_check()` propre ; envoi par `devtools::release()` depuis `dev`.




#### Phase 2e — le patch 0.5.1 : ce que le cours d'AGD attend (DONE)

**DONE — ce que formations_stat attendait pour ses exercices et sa démarche d'AGD** (5 décembre 2026). Jugé sur le pilote `~/github/formations_stat/dev/agd_pilotes.qmd`, qui gagne une section « Ce que change ggfacto 0.5.1 ».
- **Décisions du mainteneur** : le `data_id` reste **par variable** (le survol allume la variable et son trait ordinal ; `click_plan()` a sa couche de cibles) ; l'inversion d'axes est un drapeau rangé sur l'analyse, `reverse_axes(res, 1)`, plus `interpret(axes_reverse =)` ; le titre d'un axe d'ACM devient « Axe 1 (9,9 %) », sans le taux de Benzécri, qui reste dans le pied ; **un seul or au survol**, celui des cibles ; l'écart propre aux étiquettes-cibles reste à `click_plan()` (ggrepel n'a qu'un `box.padding` par couche).
- **`ggsave2()`** : `plot_path()` ne coupait plus le dossier au premier point (`dir = "."`, `C:/Users/jean.dupont`) ; l'extension du nom prime sur `xt`, numérotation comprise ; `open_file()` (`shell.exec()` sous Windows, `utils::browseURL()` ailleurs) remplace `file.show()`, pour `ggsave2()` comme pour `ggi(savewidget = TRUE)` ; l'aide de `height` et `scale` est juste. `tools` et `utils` en Imports.
- **`text_size = 3`** par défaut partout. **Le survol** : `hover_gold()` (`#e6ae02`, le `--webex-plan-or` des exercices) pour points, traits et textes (en gras, l'or sur blanc étant pâle) ; une boîte d'étiquette garde son fond.
- **`interpret()`** : titres « Axe 2 (19,1 %) » (le msgid de l'axe des graphiques), puis le nom de l'axe ; les noms de colonnes ne changent pas (`get_gda()` de formations_stat lit `_levels$`), mais une table s'**affiche** dans la langue de sa construction : `gda_summary(labels =)` → `gda_plain()` renomme la table et son pied (`Côté positif`, `valeur propre`, `taux modifié de Benzécri`). ⚠ Essayé puis abandonné : « Modalités » sur les deux colonnes de modalités — le html n'affiche pas la ligne de `col_var` au-dessus des contributions, si bien que rien n'y disait plus quel côté est positif ; ce sont les colonnes de modalités qui portent le côté. Une AC range chaque modalité sous **sa variable** (lue dans `ca_model()`), les deux ensembles étant les marges : « Lignes : contrib > moy ». `eigenvalues()` devient un `gda_summary()` : 27 infobulles tabxplor (le n répété) en moins.
- **`reverse_axes()`** (`R/model.R`) range `res$axes_reverse` ; `axes_sign()` est lu par `interpret()` (les coordonnées sont négées avant `gda_poles()`), `axis_coord()` et le renderer (`axes_reverse = NULL` cherche les axes retournés parmi ceux dessinés ; `FALSE` pour aucun). Le modèle épuré porte `axes_reverse`. Les classes ne bougent pas : elles sont numérotées le long de l'axe 1 brut.
- **Les classes** : `name_clusters(NULL)` donne `Cluster k` / `Classe k` dans la langue de la session ; la bulle n'écrit plus « Classe : Classe 2 » (`clust_heading()`). `clust_tab(row_tot = NULL)` traduit « % de la population ».
- **Le trait ordinal** : `lv_rank` dans `vars_data` (`level_ranks()`, `R/plot-model.R`) — supplémentaires d'une ACM ou d'une ACP lues dans les unités, actives d'une ACM dans `data` (ou `call$X`), variables en ligne d'une AC lues dans l'attribut `ordered` de la colonne de niveaux de `tab()` et rangées dans `res$source$rows$ordered`. ⚠ tabxplor ne garde rien de la classe d'une variable en colonne : une AC ne relie que ses variables en ligne. `ordered_paths()` (`R/plot-render.R`) trace un `geom_path_interactive()` pointillé (`"22"`, 0,4), couleur et id de la variable, sous les étiquettes ; `ordered_path = "sup"` (défaut), `"all"`, `"none"`, dans `ggfacto()`, `ggmca()`, `ggca()`, `ggpca()` ; `get_data = TRUE` rend `ordered_coord`.
- **formations_stat** : `get_gda(quoi = "benzecri")` lit le pied ; `click_plan()` suppose `text_size = 3` ; la fixture des tests nomme ses classes `1` à `6` ; `05-ACM.qmd` gagne un point sur `as.ordered()` (puce de la variable ordinale, et la ligne `mutate(across(...))` de l'exercice), chapitre rendu ; sa suite `R/setup.R` passe (751).
- **Tests** : 2 602 assertions, 0 échec, avec les deux tabxplor ; `check` 0/0/0. Instantanés d'`interpret()` régénérés dans les deux variantes. ⚠ Une sauvegarde en `.svg` demande `svglite`, absent sous `R CMD check` : le test enregistre en `.pdf`.
- **Pas fait.** La variable en colonne d'une AC ne peut pas être reliée tant que tabxplor ne garde pas sa classe.

**Après relecture du mainteneur, sur le pilote.**
- **Le survol remplissait ce qu'il ne fallait pas** : la règle générique de `girafe_css()` posait un `fill`, qui peignait l'aire sous le trait ordinal (une polyligne ouverte) et la boîte arrondie d'une classe, où le texte disparaissait. Seul un point se remplit désormais ; une ligne prend `fill:none`, une boîte son seul contour.
- **Le texte survolé** prend un or plus foncé (`hover_gold_text()`, `#ce9c03`, choisi par le mainteneur après un `#976c00` trop sombre et terne, puis `#c19101`), les marques gardant `#e6ae02` ; le gras au survol disparaît.
- **Les bulles sont des tableaux** (`tip_table()`, `tip_row()`, `rule_classes()`) : nombres alignés à droite en chiffres tabulaires dans la police de lecture, un filet noir fin au-dessus et au-dessous de chaque variable, même d'une seule ligne (une question binaire), une légende en gras `pct` / `diff` (le pourcentage d'abord, l'écart sans parenthèses) sur la ligne de titre du bloc (`mean` pour une ACP, `value` pour un individu), la police à `0.85em`. ⚠ `ggiraph_text()` fait lui-même chaque `<br/>` : l'espace finale qu'il ajoutait laissait une ligne vide sous le tableau. La 3D n'affiche que des noms et des bulles de profils, qu'aucun tableau ne touche. Vérifié par une capture Chromium sans interface : ACM à 18 questions, ACP (modalité, individu). Les tests relisent une bulle en lignes (`tip_text()`) ; les trois instantanés de bulles ne changent que par les espaces de remplissage disparus.
- **« Pôle positif » / « Pôle négatif »** en français ; `%s (moyenne)`.
- **`tea$age_Q`** : `cleannames` lisait « 15- » comme un préfixe de numérotation ; l'exemple de `ggfacto()` renomme d'abord les tranches (`15 to 24`…), les guides citent `c(AGE, DIPLOMA)`.
- **formations_stat** : la cible d'une flèche d'ACP est la flèche elle-même, sans anneau. Le trait épais invisible posé dessus reçoit le clic (`.tx-cible.tx-aide`), et la flèche, son relais, s'épaissit au survol (bleu) et une fois choisie (or) ; la CSS dans `~/github/webexercises` (`inst/reports/default/webex.css`), synchronisée. Le pilote perd sa ligne `levels(pc$cah)`, qui s'imprimait.
- **`interpret(cleannames = TRUE)`** (ACM, AC) : les modalités s'écrivent comme sur le graphique, sans préfixe « 1- » (`clean_levels()`). ⚠ `options(tabxplor.cleannames)` n'y pouvait rien, mesuré : tabxplor nettoie quand `tab()` construit un tableau, et `interpret()` construit le sien. Le bloc de démarrage de `05-ACM` et de `06-CAH`, et `Démarrage_AGD.R`, posent l'option pour les `tab()` de la classe (`R/setup.R` la posait déjà au rendu). « Contrib > moy » en français, pour la largeur.
- **Tests** : 2 616 assertions, 0 échec ; formations_stat `R/setup.R` 757.
- **Le survol, choisi sur des essais dans le pilote** (halo, pulsation, surligneur, soulignement) : les marques pulsent (opacité du contour 1 → 0,3, en 0,6 s), le texte survolé ne pulse jamais — or, gras, halo blanc qui le détache du trait, soulignement pulsé dessiné par le navigateur. ⚠ Trois pièges : une déclaration `!important` empêche l'animation (le premier « halo pulsé » restait blanc) ; un halo qui pulse vers l'or autour de lettres or ne se voit pas ; ggiraph donnait à toute polyligne `pointer-events: all`, et le trait des ordinales bloquait le survol de toute l'aire entre ses points (désormais `visibleStroke`). Écartés : un cadre derrière chaque étiquette (`geom_label` déplace ggrepel), un soulignement en CSS (`text-decoration` d'un texte SVG n'est pas fiable). formations_stat : au survol, la cible d'un exercice pulse avec ses relais, une cible choisie reste or sans pulser, plus rien ne pulse après « Soumettre » (`webex.css`). htmlwidgets passe en Imports (déjà installé par ggiraph). ⚠ La préférence « réduire les animations » du système (effets d'animation de Windows désactivés, chez le maintainer) coupait d'abord toute pulsation : elle la ralentit désormais (1,2 s), une pulsation d'opacité ne déplaçant rien.
- **Les bulles, puis l'ACP** : une colonne `ratio` (deux décimales : l'en-tête est aussi large qu'une valeur, une seule n'aurait rien fait gagner) ; une colonne vide partout quitte le tableau (le point central). La croix du point central a un id de survol et pulse. Une flèche d'ACP : sa bulle est un tableau (moyenne, coeff variation, coordonnées ; la corrélation, qui la répétait sous `scale.unit`, seulement quand elle diffère), ses projections pulsent — dans la règle qui les révèle seulement, sans quoi l'animation de l'opacité les montrait au repos —, et la boîte d'une coordonnée révélée est claire à bordure or (son fond or cachait le texte). ⚠ La période est une seule variable CSS, `--ggpulse`, que la préférence « réduire les animations » change seule : réglée élément par élément, elle laissait les projections révélées pulser deux fois plus vite que leur flèche. Les boîtes de coordonnées sont dessinées après les flèches (qui les traversaient) et avant les noms de variables.

**Avant l'envoi : les tableaux en markdown, les en-têtes de `clust_tab()`.**
- **Un résumé imprimé en markdown** (`options(tabxplor.print = "md")`) passe désormais par `gda_render()`, comme le html, avec son `var_names = "rows"`. La branche md déléguait à tabxplor sans lui : elle montrait des en-têtes de `col_var` que le html cache (`*Question*`, `*Pôle positif*`, `*Pôle négatif*`). Le second, trop large pour sa seule colonne, était raccourci par `tx_elide_prefix()` de tabxplor, qui garde l'espace de tête : `* négatif*`, une italique cassée. Mesuré : le md est désormais identique au html, sans aucun en-tête de `col_var`.
- **Un `tab_md()` appelé directement** montre toujours les noms de colonnes (`Positive_levels`, `eigenvalue`) : il n'est pas générique dans tabxplor, et ggfacto ne peut pas y mettre de méthode. Décision du mainteneur : rien pour l'instant. Deux pistes sont notées à étudier dans la feuille de route de tabxplor (2.1.0) : des génériques, ou des libellés d'affichage portés par la table. Le bogue de l'élision y est noté aussi. `?ggfacto_summary` conseille désormais l'option plutôt qu'un `tab_md()` direct.
- **`clust_tab()` et `HCPC_tab()` gardent les noms de `tab()`** : `row_var`, `levels`, les classes sous le nom de la colonne de l'utilisateur·rice (`*cah*` au-dessus des classes, plus `clust`), et `Total`, plus `Ensemble`, un nom de colonne écrit en français. L'en-tête des modalités est vide, comme dans un `tab()`. La cause était `tidy()`, qui renommait les colonnes et en faisait des facteurs ordinaires : tabxplor ne reconnaissait plus leur rôle. Elles redeviennent des `new_lvl()`. ⚠ Les classes restent tabulées sous le nom interne `clust`, et ne reprennent le leur que comme `col_var` (`tabxplor::set_col_var()`). La suite l'a montré : tabxplor (2.0.1 et développement) lit une colonne nommée `k` dans un appel data.table (`leaf_wide_pct()`), et ses pourcentages pondérés sont faux, sans erreur. Un test épingle des classes nommées `k`, et le bug est noté dans la feuille de route de tabxplor.
- **formations_stat** : `tx_est_clust()`, `tx_clust_lire()` et `get_clust()` (`R/setup.R`) lisent les nouveaux noms, et la colonne de la population se désigne `"Total"` (les étudiant·es auront la 0.5.1). La suite de `R/setup.R` passe : 779 tests.
- **Tests** : le md imprimé (anglais, et le français sous `skip_if_no_gettext()`) et les en-têtes de `clust_tab()`. Tout passe avec les deux tabxplor, celui de développement et celui du CRAN ; un attendu a été assoupli, car la 2.0.1 écrit `|eigenvalue  |` sans espace après le trait.

#### Phase 2f — un interrupteur pour les bulles : au survol ou au clic (DONE)

**DONE** (5 décembre 2026, après la phase 2g, dont il réutilise la barre).
- **Le clic est le mode par défaut** (décision du maintainer) : un nuage se lit sans qu'une bulle se déploie à chaque mouvement. `ggi(tooltips = "hover")`, ou `options(ggfacto.tooltips = "hover")` une fois pour une session ou un document (que `ggfacto(interactive = TRUE)` suit), rend le survol de ggiraph. Le script tourne sur tout graphique de ggfacto, boutons ou non (`ggi(toggles = FALSE)` retire la barre, pas le mode) ; un ggplot ordinaire garde le survol.
- **L'interrupteur.** Un bouton rond, la seule icône d'une bulle, au bout de la barre des filtres dont un espace plus large le sépare : bulle évidée sur fond blanc au clic, pleine sur fond bleu au survol (des bulles qui viennent seules), contour bleu plein. C'est un mode et non un rôle à montrer, d'où ni or ni pointillés. Sa bulle d'aide dit le mode et ce que fait un clic (« Bulles au clic : cliquer pour les montrer au survol à la souris. »). Une première version, un sélecteur « Survol | Clic » à droite du panneau, a été jugée trop encombrante.
- **Au clic**, le survol allume toujours ce qui va ensemble, sans déployer de bulle ; un clic sur un élément montre la sienne, jusqu'à ce que le pointeur le quitte. Un écran tactile n'y perd rien : toucher vaut cliquer.
- **Aussi fiable que les boutons, et c'est pourquoi il est fait.** ggiraph remplit et place sa bulle au survol, quel que soit le mode ; une classe sur le `body` la cache (`visibility`, que son fondu d'opacité ne touche pas), et le clic la montre. Sa seule prise sur ggiraph est la classe de la bulle, `tooltip_<id du svg>`, déjà stylée par `tooltip_ink()`. Écartés : un bouton dans la barre de ggiraph (ses internes), placer la bulle soi-même.
- ⚠ **ggiraph efface sa bulle au `pointerdown`**, le début de tout clic : la bulle apparaissait puis s'éteignait en un demi-fondu (remarque du maintainer ; reproduit avec de vrais événements de souris, puppeteer-core sur le Chromium installé — les événements simulés par script n'atteignaient pas ggiraph). Au mode clic, un écouteur en capture sur le `document` arrête le `pointerdown` destiné au graphique ; le `click` et l'or du survol n'en dépendent pas. Vérifié : bulle cachée au survol, montrée au clic et gardée, cachée en quittant l'élément, retour au survol.
- `ggi(toggles = FALSE)` retire les boutons et l'interrupteur.

#### Phase 2g — la même taille de texte dans l'image et le widget, un nuage en fond, des boutons pour masquer (DONE)

**DONE** (5 décembre 2026).

**La taille du texte.** La 0.5.1 avait réduit `text_size` de 3,5 à 3 pour les widgets, et les images étaient devenues illisibles (`sven17_styles-simplifies`, `fig-width: 10` ; `ggsave2()` à 21 cm).
- **La cause.** Les deux sorties lisent la même unité, le mm de ggplot sur une page. Une image est sa page réduite à la colonne. Un widget était dessiné à `dev.size()` (7 pouces en knitr, la taille du volet *Plots* en session), puis agrandi à la colonne. À `text_size` égal, son texte sortait 1,4 fois plus gros qu'une image de 10 pouces, et la place des étiquettes changeait avec la taille du volet.
- **La correction.** `ggi()` dessine le widget sur la page de `ggsave2()`, 21 cm (`page_width_cm()`), et le défaut revient à 3,5 partout.
- **Mesuré dans le pilote** (colonne de 763 px) : les étiquettes du widget à 3,5 sont exactement à la taille de celles de l'ancien widget à 3 (15 px), et l'image de 10 pouces retrouve sa taille d'avant la 0.5.1.
- `click_plan()` (formations_stat) dessine le ggplot sans `ggi()`. Il retire le préfixe de rôle des identifiants, et ses anneaux suivent 3,5.

**Le nuage.**
- Les profils hors classes passent de `#bbbbbb` à alpha 0,7 (≈ `#cfcfcf` rendu) à `#c3c3c3` à alpha 0,5 (≈ `#e1e1e1`) : ils ne font que donner la forme du nuage.
- **`alpha_profiles` passe de 0,7 à 0,5**, ce qui éclaircit aussi les points des classes, trop vifs dans l'image comme dans le widget : c'est l'alpha du graphique de l'article de `socio_public_services` (2024, `index.Rmd`), jugé lisible par le maintainer. Ce graphique fixait aussi `size_scale_max = 6`, alors que la taille calculée (`auto_size_max()`) monte à 14 sur pc_AGD : ce n'est pas repris, sur décision du maintainer.
- Les graduations du biplot d'ACP gardent leur `#bbbbbb` (`vector_frame()` ne lit plus le gris des points).
- Un id commun aux points hors classes (10000), pour qu'en survoler un allume tout le nuage, a été fait puis retiré à la demande du maintainer : le bouton « Profils » montre ou cache déjà tout le nuage. Un point garde son id (10000 + son rang), ou celui de sa classe, qui allume la classe.
- ⚠ **Les points d'une classe étaient plus vifs dans le widget que dans l'image** (remarque du maintainer, vérifiée). ggiraph n'écrit pas de `stroke-width` pour un contour nul (`stroke = 0` avec des classes), et la valeur par défaut du SVG est 1 : chaque point prenait un contour d'une unité, à l'opacité du point, plus large et saturé au bord ; svglite écrit `stroke-width: 0.00`. Mesuré : ggiraph omet l'attribut à 0 seulement, et l'écrit à 1. `zero_strokes()` rend son 0 à tout élément qui a un contour sans largeur, et la css de survol d'un point lui donne son propre contour (1px), qui pulse. Le pilote montre la même ACM à classes en widget puis en image, pour comparer.

**Les boutons.**
- Profils (individus d'une ACP), variables actives, supplémentaires, classes : un bouton par rôle dessiné, aucun pour un seul rôle, dans la langue du graphique.
- Masquer un rôle retire aussi le survol et les bulles de ses éléments (`display:none`).
- **Fiable partout où vit un widget** (Viewer de RStudio ou de Positron, navigateur, `saveWidget()`, iframes du cours), parce que rien n'y dépend des internes de ggiraph : notre propre barre HTML (`toggles_js()`), notre propre attribut, une règle CSS par rôle. Sans script, le graphique reste entier.
- **Le rôle est celui de la couche, pas de l'id.** Chaque couche dessine `ggr-<role>-<id>` (`role_id()`), que `role_tags()` sépare en un id nu (le survol de ggiraph inchangé) et `data-ggrole`. Une classe partage son id avec ses points et, dans une AC, avec les modalités qu'elle colore : ni l'id ni le type d'élément ne pouvaient dire le rôle.
- ⚠ **Les segments de ggrepel n'ont pas d'id**, et ggrepel dessine tous les segments d'une couche avant ses étiquettes. Mesuré : un segment violet d'une supplémentaire précédait la première étiquette, noire, des actives. Le script rattache chaque trait plein à l'étiquette de sa couleur dont son extrémité côté étiquette (celle sans pointe de flèche) touche la boîte. ⚠ Il mesure une fois la police du widget chargée (`document.fonts.ready`) : sur l'ACM chargée de `sven17_styles-simplifies` (59 étiquettes), une étiquette mesurée dans la police de secours manquait son segment de quelques pixels. Le soulignement attend aussi. Sur cinq widgets d'essai et les deux plans de sven17, il ne reste sans rôle que les axes pointillés et le cadre du cercle d'ACP.
- **Leur place.** En haut à gauche du panneau, lue en pixels sur le svg tel qu'il est dessiné (`getScreenCTM()`) : en bas, ils coupaient le centre du graphique dans un widget plus haut que sa boîte ; en haut à gauche de la page, ils couvraient le titre de l'axe 2.
- **Leur aspect, celui des plans cliquables du cours** (`toggles_css()`) : dans l'ordre « Variables actives », « Variables supplémentaires », « Profils », « Classes » ; un rôle montré est choisi, en or comme une cible choisie ; un rôle masqué est bleu (`#2c5d8f`), en pointillés ; le contour d'un bouton survolé pulse. Fonds opaques : la barre est posée sur le panneau.
- **Le plein écran de ggiraph** n'est pas celui du navigateur : il DÉPLACE le svg dans une fenêtre ajoutée au `body`, et la barre restait derrière. Un `MutationObserver` sur la boîte d'origine la fait suivre le svg à l'aller et au retour. Vérifié : dans la fenêtre, au coin du panneau, puis revenue, l'état des boutons gardé.
- Les ellipses (hors facettes) portent désormais l'id de leur variable : elles s'allument avec elle, et se masquent avec les supplémentaires.

**Les tests** : la page de 21 cm quel que soit le périphérique, l'id unique du nuage, les rôles d'un widget (ACM avec classes, AC avec classes), les boutons et leurs noms (français compris). **2 667 assertions** (2 616), 0 échec, 0 avertissement ; `check` 0/0/0. La suite de `test-setup.R` de formations_stat passe, `click_plan()` compris. Le pilote `formations_stat/dev/agd_pilotes.qmd` gagne une section (@sec-taille) : quatre tailles de texte, chacune en image de 10 pouces, en image de 7 pouces et en widget, plus l'ancien widget pour comparer.



#### Phase 2i — un plan lisible : la flèche au bord, `suggest_lims()` (DONE)

**DONE** (6 décembre 2026). La demande du maintainer, sur la figure 2a de Brown, Dupuis et Mazuy refaite dans formations_stat (`vir16_espace-des-violences-du-couple`) : une variable supplémentaire à -0,89 écrasait le nuage au centre, et `out_lims_move = TRUE` posait la modalité sur le bord sans rien dire de sa vraie place. Toute AGD qu'on interprète doit d'abord être lisible.
- **La flèche au bord** (`R/plot-render.R`, `moved_arrows()`). Une modalité rabattue garde sa vraie place (`x_true`, `y_true`, `moved` dans les données de la couche) ; une flèche de 4 % du plus petit côté du cadre part du bord vers elle, dans la marge que `coord_fixed()` laisse au-delà des limites, avec l'id de sa variable (elle s'allume et se masque avec elle) ; son étiquette est justifiée vers l'intérieur (`lab_hjust`, `lab_vjust`), et le nom d'un point d'AC qui touche le bord droit part vers la gauche. Sans `out_lims_move`, rien ne change.
- **`suggest_lims()`** (`R/plot-lims.R`, neuf) : avec les arguments du graphique (`ggfacto(get_data = TRUE)`), le cadre qui tient les modalités actives, et ce qui en sort, en trois diagnostics : une active rare ou qui fait seule l'axe (reprendre l'analyse), une active isolée gardée (cadrer), une supplémentaire, une classe ou un profil lointain (cadrer). Une active est isolée au-delà de `gap` (2) fois le 80e centile des distances au centre, les lignes et les colonnes d'une AC jugées à part (`side`, gardé dans le modèle d'une AC), un nuage de moins de huit modalités sur toutes les actives, et une modalité dans l'étendue des autres jamais isolée : comparer une modalité à sa voisine coupait en deux une queue continue, et à 1,5 une modalité un tiers plus loin que les autres passait pour isolée (mesuré sur `tea` et sur Virage). Le cadre garde 95 % du poids du nuage ; un axe sans variance n'a pas de cadre. Imprimé dans la langue du graphique (neuf messages traduits).
- **Les contributions des deux axes tracés** voyagent dans `vars_data` (`ctr_x`, `ctr_y`) : `suggest_lims()` les lit.
- **Formations_stat** : `tx_plan_points()` lit `x_true` (les réponses de `click_plan()` ne dépendent pas du cadre) ; la règle « Un plan lisible avant d'être lu » dans le skill `exploration-donnees`.
- **Tests** (`test-plots.R`) : la vraie place et la flèche vers l'extérieur, la justification, l'id de la couche, rien sans `out_lims_move`, une AC, les règles d'isolement et de cadre, ce que `suggest_lims()` rend. La suite entière passe, sans échec ni avertissement.
- ⚠ **La version reste 0.5.1** : les postes qui ont déjà installé l'archive de la 0.5.1 ne la réinstalleront pas (`SOURCES`, formations_stat). Reconstruire l'archive des projets, ou passer à 0.5.2, est à décider par le maintainer.

#### Phase 2j — les noms d'une AC ne se recouvrent plus : une seule couche ggrepel, une graine (DONE)

**DONE** (6 décembre 2026). La remarque du maintainer, sur l'AC des 24 écoles de `04-AC.qmd` (exercice « lecture : les variables actives du code ») : les noms des supplémentaires (noirs, italiques) recouvraient ceux des actives.
- **La cause.** En `type = "points"`, le défaut d'une AC, `ggmca_plot()` dessinait les supplémentaires dans une couche ggrepel, les noms des actives dans une autre, leurs losanges dans une troisième ; ggrepel ne repousse qu'à l'intérieur d'une couche. Même défaut en `type = "labels"`. `"text"`, le défaut de l'ACM, dessinait déjà tout en une couche.
- **Une couche.** `level_labels()` dessine des lignes hétérogènes : chacune porte sa justification, son décalage (`nudge`), la taille de son point (`point_size`, la valeur de `scale_size_area()` ; 0 sans point), l'opacité de son trait, et en `"labels"` son fond et sa bordure (`I()`, ces deux esthétiques ayant une échelle). Les losanges restent une couche à part : ce sont des obstacles par `point.size`. Les étiquettes des classes aussi (une boîte et son `hover_css`).
- ⚠ **`point.padding = 0`** : avec une marge, même autour d'un point de taille 0, chaque supplémentaire était repoussée de sa propre place, et une flèche noire partait de chacune (mesuré).
- **Une graine, bornée en itérations** (`repel_params()`, décisions du maintainer) : `seed = 1`, `max.iter = 30000` (≈ 2 s sur les écoles, 0,7 s avant), `max.time = 5` en plafond seulement, `max.overlaps = Inf` (le défaut, 10, retirait une modalité sans un mot). Un même graphique se place de la même façon partout ; ggrepel rend l'état aléatoire de la session (`with_seed_null()`). Un argument `seed` dans `ggfacto()`, `ggmca()`, `ggca()`, `ggpca()`, `ggpca_cor_circle()` et `ggmca_plot()`, pour essayer un autre placement.
- **Mesuré sur les écoles** (63 noms, la page de 21 cm) : les chevauchements entre les deux groupes disparaissent ; il en reste au cœur du paquet le plus dense,, que ni les forces ni un temps plus long (30 s) n’effacent — d’où la graine à changer. Le widget rattache chaque trait de rappel à son rôle (`toggles_js()` apparie par couleur, inchangé), vérifié dans Chromium.
- **formations_stat** : un point sur la graine dans « Un plan lisible avant d'être lu » (`exploration-donnees/references/agd.md`). `click_plan()` fusionnait déjà ses couches d'étiquettes (même constat) et fonctionne tel quel.
- **Tests** (`test-plots.R`) : une seule couche de noms en `"points"` et `"labels"`, actives et supplémentaires, AC et ACM ; les positions dessinées identiques sous une même graine, différentes sous une autre ; l'état aléatoire de la session intact.