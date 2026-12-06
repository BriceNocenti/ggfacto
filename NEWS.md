# ggfacto 0.5.1

* `ggfacto()`: the categories of an ordered factor are joined by a dotted line, in their order (`ordered_path`, supplementary variables by default), and a hovered element turns gold.
* `ggi()` lays an interactive graph out on the 21 cm page of `ggsave2()`, whatever the plot device: text has the same size in an image and in an interactive graph. Buttons hide and show again the active and supplementary variables, the points of the cloud or the clusters, with their tooltips, and a button switches the tooltips between click and hover (`toggles`). Tooltips show on click by default: `ggi(tooltips = "hover")` or `options(ggfacto.tooltips = "hover")` brings back the hover. Clustered points have no contour, as in an image.
* The points of the cloud are lighter (`alpha_profiles = 0.5`, a grey `#c3c3c3`).
* Tooltips lay out their crosstabs as tables: numbers aligned, each variable of several categories ruled apart, a smaller font.
* `reverse_axes()` turns axes around on the analysis: graphs, `interpret()` (new `axes_reverse`) and `axis_coord()` follow.
* `interpret()`: short axis headings, `Axe 1 (23.4%)`; columns and the eigenvalue table printed in the session's language; a correspondence analysis lists each category under its own variable, and its summary rows name the margin. `eigenvalues()` carries no tooltips.
* `hierarchical_clust()` names unnamed clusters `"Cluster 1"`, `"Cluster 2"`, ... (`"Classe 1"` in French). `clust_tab()` translates its population row, and its columns are those of `tab()`: `row_var`, `levels`, the clusters under the name of their variable, `Total` (formerly `variables`, `lvs`, `Ensemble`).
* Under `options(tabxplor.print = "md")`, an interpretation table prints as in html: its columns in words, no variable header over them.
* `ggsave2()` keeps a directory whose path holds a dot, takes the extension written in `name`, and opens the file in the system's viewer.
* The names of a graph's categories no longer overlap across roles: a correspondence analysis's supplementary names avoid its active ones. Names are laid out the same at every run; `seed` tries another layout.
* `out_lims_move = TRUE` draws, from the edge of the frame, an arrow pointing to where a moved category really lies; its label stays inside the frame.
* New `suggest_lims()`: the limits that keep a graph readable, and what falls outside them — a rare active category that may make an axis alone, or a far supplementary category, cluster or point of the cloud.

# ggfacto 0.5.0

* `correspondence_analysis()`: new `active_vars` (juxtaposed tables) and `sup_levels`.
* `ggfacto()`: new `proj`, the projections of chosen levels on the axes.
* MCA tooltips show the crosstabs of supplementary levels and clusters by default.
* `interpret()` shows three axes by default.
* Selectors take an object holding variable names, without `all_of()`.

# ggfacto 0.4.0

One workflow for the three analyses: the analysis, `interpret()` for its axes, `ggfacto()` for its graph, `hierarchical_clust()` for its clusters. See the guide: <https://bricenocenti.github.io/ggfacto/articles/ggfacto.html>.

## New functions

* `multiple_correspondence_analysis()`, `principal_component_analysis()`, `correspondence_analysis()` (from a `tabxplor::tab()`): the analyses, weights and variables selected as in `tab()`.
* `interpret()`: the table of an analysis' axes, with its eigenvalues below; `eigenvalues()` alone.
* `ggfacto()`: the graph of any of the three analyses; `ggpca()`, the individuals of a PCA and its biplot.
* `hierarchical_clust()`: `HCPC()`'s clusters, in linear memory, written into the data with `mutate()`; `clust_tab()` describes them.
* `axis_coord()`, `is_in_analysis()`: an analysis' coordinates, and its population, back into the data. `name_axes()` names the axes on graphs and tables.

## New arguments and changes

* `excl =` takes exact level names; missing answers become `<VAR>.NA` levels, excluded by default (specific MCA).
* `filter =` analyses a subset; the whole data frame is then passed to every later function.
* `clust =`, `names =`, `interactive =`, `lang =`; `options(ggfacto.widget_dir)` writes widgets to their own file in documents.
* `profiles = TRUE` and `active_tables = "active"` are the defaults: the crosstables of the Burt table are in the tooltips.
* The MCA is fitted on the distinct answer profiles (same results, much faster); `MCA2()` keeps the 0.3.2 fit on individuals.
* A missing value of a PCA sits at its variable's weighted mean.
* Requires R >= 4.3, ggplot2 >= 4.0 and tabxplor >= 2.0.1.

## Deprecations and removals

* `HCPC_tab()` (use `clust_tab()`), the `cah` and `dat` arguments (use `clust` and `data`), and `%>%` are soft-deprecated.
* `pers_or_plot()` is removed; `ggi(iframe =, pixel_width =)` are ignored.

## Bug corrections

* The `Frequency` line of a tooltip could exceed 100 %.
* A question with levels `y`/`n` disappeared from the graphs and tables.
* The ellipses of a weighted analysis ignored the weights.

# ggfacto 0.3.2

## Bug correction
* Corrected to work with dependency package `tabxplor::` version 1.2.1


# ggfacto 0.3.1

## Bug correction
* `HCPC_tab()` was not working well with numeric variables.


# ggfacto 0.3.0

## Added : 
* New fonction : `HCPC_tab()`           
* New fonction : `ggmca_initial_dims()` 
* New fonction : `ggmca_with_base_ref()`
* New fonction : `ggmca_3d()`           
* New fonction : `PCA2()`      
* New fonction : `pca_interpret()`      
* New fonction : `ggpca_cor_circle()`   
* New fonction : `ggpca_3d()`           
* New fonction : `mean_sd_tab()`

## Bug correction
* `ggmca()` can now properly color profiles of answer with `cah` (HCPC clusters) levels.


# ggfacto 0.2.3

## Added : 
* New argument `reverse_axes` in `ggmca()` to invert left and right or up and down. 

## Bug correction
* `mca_interpret` was not working with `MCA(excl = )`
* in `ggmca`, profiles of answers were plain wrong (because of the unanticipated results of a change in code)


# ggfacto 0.2.2

* First public version of ggfacto. 
