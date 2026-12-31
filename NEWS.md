# EGAnetLab 1.1.2 (released 2026-12-30)

Interface names in the Report Content box and fixes from jamovi's audit of
1.1.1 to the Network Comparison Test texts. No estimated result changes.

* Archived in Zenodo: version DOI
  [10.5281/zenodo.25799472](https://doi.org/10.5281/zenodo.25799472).

**Interface.**

* **Report Content.** The *Output* box of every analysis (EGA, Dynamic
  EGA and Psychological Network Analysis) is now called *Report Content*
  (Spanish: *Contenido del reporte*).
* **Help texts.** *Reading guides* is now *Help texts* (Spanish:
  *Ayudas*). It still shows or hides, in one tick, every fixed text of the
  report (section introductions, how to read each table, "Next step"
  sentences), the texts that do not change with the data and that will
  move to the future help panel. Still off by default. The option keeps
  its internal name, so saved analyses open unchanged.

**jamovi's audit of 1.1.1 (2026-12-24).**

* **Empty edge table of the NCT.** The note "No edge differs between the
  networks" appears only when at least one comparison ran (EGA and
  Psychological Network Analysis). When every comparison failed, nothing
  was tested, so the table no longer reports a null result. When only some
  comparisons ran, the note names the ones it covers.
* **p-value correction None.** The edge-table note and the interpretation
  sentences for edges and centrality now say "without correction for
  multiple tests" when the correction is None, instead of describing a
  correction that was not applied.
* **README.** The citation gives version 1.1.1; a test checks that it and
  `CITATION.cff` follow `DESCRIPTION`.

# EGAnetLab 1.1.1 (released 2026-12-24)

Fixes to the report of the **Network Comparison Test** (EGA and
Psychological Network Analysis) and to Psychological Network Analysis.
No estimated result changes.

* Archived in Zenodo: version DOI
  [10.5281/zenodo.25601522](https://doi.org/10.5281/zenodo.25601522).

**jamovi's audit of 1.1.0 (2026-12-22).**

* **Report paragraph.** The NCT sentence appears only when at least one
  comparison ran (it used to depend on the checkbox alone, so it could
  describe a test that never ran). It now gives the estimator the NCT
  really used (its own correlation, complete cases only), the size of each
  group compared and, when edges or centrality are tested, the p-value
  correction.
* **Reproducibility record.** The NCT lines appear only when a comparison
  ran. They say that the data were restricted to complete cases, that
  `NCT()` is called with `p.adjust.methods = "none"` and that EGAnetLab
  applies `stats::p.adjust()` once to the pooled p values.
* **Failed NCT.** The explanation about a variable with no variation in a
  group is given only when the error or warnings point to it; any other
  failure shows its own error.
* **Node groups.** Variables placed in a node group but not in Variables
  are now named in a notice instead of being dropped silently.
* **Interface.** *Bridge centrality* moved from the Estimation box to the
  top of the panel, under *Centrality of each variable*, next to the Node
  Groups box it enables (saved analyses are not affected). Manual steps
  updated.
* **Binary variables.** The notice mentions tetrachoric correlations only
  when the automatic correlation is chosen.

**Earlier fixes in this version.**

* The notice on groups left out for having fewer than 10 cases now gives
  the size of each one, and flags a group whose label differs from another
  only in capitals or spaces (for example, "MUjer" next to "Mujer"), which
  is usually a typo in the data.
* When no edge differs after the correction, the **Edges that differ**
  table no longer shows a row of empty cells (NaN): it stays empty, with a
  note that says no edge differs.
* The interpretation of global strength now gives the size of the
  difference (S, and S as a percentage of the higher global strength), so
  the result is not read from the p value alone.
* **Network Comparison Test record.** The reproducibility record of
  Psychological Network Analysis now holds runnable code for the test,
  built from the settings it used: its own estimator (Pearson unless "Same
  as the network" is chosen; the record used to show the network's
  correlation), the data of each comparison, the groups left out,
  permutations, seed and correction. The version of EGAnetLab no longer
  shows as "?" in jamovi.
* **Case count.** The cases of a group left out for having fewer than 10
  cases were also counted as cases with no group. Fixed; the group sizes
  table now lists the groups left out, the cases with no group and the
  total, so the rows add up to the cases of the analysis.
* **Key findings.** A CS coefficient below .25 and cases left out of the
  group comparison now appear under Warnings.
* **Wording.** A global strength difference that is not significant now
  reads "No difference in global strength was detected" instead of
  "Global strength is similar"; the explanation of EBIC gamma 0.50 no
  longer says that almost every edge kept is real.
* **Plots.** New option *Label weights from* (default 0.10): with edge
  weights shown, weaker edges keep their line but get no label. The note
  of the group networks says that they share node positions and the scale
  of edge width and color.

# EGAnetLab 1.1.0 (released 2026-12-21)

A new analysis, **Psychological Network Analysis**, in the new
**Network Analysis** submenu of EGAnet Lab, plus the interface fixes
prepared for 1.0.9 (never released on its own). The results of EGA and
Dynamic EGA are the same as in 1.0.8.

* Archived in Zenodo: version DOI
  [10.5281/zenodo.25507080](https://doi.org/10.5281/zenodo.25507080).

## New analysis: Psychological Network Analysis

* **Network.** A regularized partial correlation network (Gaussian graphical
  model: graphical lasso with EBIC selection) for any set of variables, with
  the correlation (automatic, Pearson, Spearman), the handling of missing
  values and the EBIC gamma (0.50, 0.25, 0) as options. The network is the
  same one EGAnet estimates. Density, global strength, the edge table and a
  network plot with the same controls as the EGA plot.
* **Centrality.** Strength, expected influence and two-step expected
  influence, raw or standardized, with a table, a plot and an
  interpretation that names the most central variables only with the
  caution their stability allows.
* **Bridge centrality.** Bridge strength and bridge expected influence for
  node groups you declare (for example, the symptoms of two disorders) or
  that the Walktrap algorithm detects.
* **Accuracy and stability.** Bootstrap intervals for every edge, CS
  coefficients for every centrality measure (bridge measures and two-step
  expected influence included), optional difference tests, and the edge
  interval and case-dropping plots. The resampling runs in blocks of 100
  samples, so jamovi can stop or restart the analysis between blocks; one
  block gives exactly the same numbers as bootnet itself.
* **Network Comparison Test.** Two independent groups or two measurements of
  the same people, with global strength, network structure, optional edge
  and centrality tests (corrected for multiple comparisons) and the two
  networks drawn with a common layout. Permutations also run in blocks.
* **Report.** Summary of findings, guides, a methods paragraph ready to
  adapt, and a record of the versions and the equivalent R code. Everything
  in English and Spanish.
* `networktools` is now imported (expected influence and bridge centrality).
* New example dataset, **Depressive symptoms, CES-D** (`eganetlab_cesd.csv`):
  11 CES-D symptoms of 515 older adults from Fried et al. (2015), via the mgm
  package (GPL ≥ 2), declared in `data/README.md` with suggested symptom
  groups for bridge centrality.
* Manual with a worked example on those data, in English and Spanish:
  `docs/network-analysis-manual.md`.
* The centrality plot colors each group as the network plot does, and its
  panel titles wrap instead of being cut.
* Network Comparison Test: without a grouping variable or a second
  measurement, its tables stay hidden and a notice says what to add. A
  comparison that cannot run (for example, a very small group with rare
  answers) is explained in plain language, without R's own messages, and
  the structure row no longer shows NaN for the group values.
* Fixed texts (those that do not change with the results) follow the
  report options: the introduction of each section, its reading guide, the
  opening line of the summary and the "Next step" sentences appear only with
  *Reading guides* ticked, and the description of the NCT estimator and
  permutations only with *About your choices*. These texts come from one
  source (`.el_net_help()`), ready for a future help panel.
* Empty cells instead of NaN in the NCT tables; the reproducibility record
  and the report paragraph show the real versions of EGAnetLab, bootnet,
  networktools and NetworkComparisonTest (jamovi loads them from the
  module's own library); the texts of the analysis speak of variables, not
  items; the *About your choices* paragraph on bridge centrality no longer
  repeats its heading.
* The release workflow adds the ribbon icon declared under `menuIcons:` to
  the `.jmo`, which the jmvtools compiler leaves out, so a module installed
  from a GitHub release shows its icon too.

## Interface fixes (prepared as 1.0.9)

* **Fixed texts follow Reading guides in every analysis.** In EGA, the
  introduction of every optional section and the "Next step" sentences
  now hide with *Reading guides*, as the reading guides already did.
  *Dynamic EGA* gains the *Reading guides* option for its own fixed texts.
  A section keeps its heading when its text is hidden. *Reading guides* is
  now off by default in the three analyses, so the report starts compact,
  as in the rest of the suite; one tick shows every fixed text.
* Options panel: the groups of the Network Plot (EGA and Dynamic EGA) and of
  the Hierarchical Structure Plot are stacked in one column, so no control is
  clipped on the right in narrow panels or longer translations.
* Options panel: the longest option and choice titles are shorter, so no row
  reaches past the right edge of the panel (NCT correlations, structure to
  test for invariance, coding of negatively worded items, sample split,
  wording effects, NCT centrality and the Dynamic EGA derivative).
* jamovi library: shorter module description, with a link to the full
  manual.
* Results: an analysis with no items chosen (or, in Dynamic EGA, no person ID)
  shows only the introduction, without empty tables, empty plots or their
  reference markers.

# EGAnetLab 1.0.8 (released 2026-11-29)

Packaging housekeeping from jamovi's audit of 1.0.7. The results are the
same as in 1.0.7.

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24648416](https://doi.org/10.5281/zenodo.24648416).

* **One icon declaration.** The `icon:` key is gone from
  `jamovi/0000.yaml`, together with `jamovi/assets/eganetlab-icon.png`.
  jamovi never read that key, so the PNG travelled in every `.jmo` without
  being used. The ribbon icon is the one declared under `menuIcons:`
  (`jamovi/icons/eganetlab.svg`), as since 1.0.6. The duplicate
  `docs/logo/analysis-eganetlab.svg` is also removed: it was the first draft
  of that same artwork, and `jamovi/icons/eganetlab.svg` is now its only
  source.
* **`citation("EGAnetLab")` cites the installed version.** `inst/CITATION`
  takes the version from the package metadata, so it can no longer fall
  behind `DESCRIPTION`. It now names the author as in `DESCRIPTION`, uses
  the same title as the README and `CITATION.cff`, and includes the Zenodo
  DOI for all versions
  ([10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111)).
  Earlier versions cited "Version 1.0.0" without the DOI.
* `ARCHITECTURE.md` and `DEVELOPER_GUIDE.md` point to
  `jamovi/icons/eganetlab.svg` and `menuIcons:` for the ribbon icon.

# EGAnetLab 1.0.7 (released 2026-11-26)

The results are the same as in 1.0.6. This version answers the two points
of jamovi's audit of 1.0.6, both in the centrality stability bootstrap
(bootnet).

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24571092](https://doi.org/10.5281/zenodo.24571092).

* **Random stream restored.** The network estimate, the edge bootstrap
  and the case-dropping bootstrap are each still seeded on their own, but
  through `.el_with_seed()`, like every other seeded step in the module.
  The R session's random generator is left as it was found, so later
  random draws in the session, in EGAnetLab or in another module, do not
  start from a fixed state.
* **The bootstrap yields to jamovi.** The analysis passes jamovi's
  checkpoint to the bootstrap, so a change in the options panel stops a
  long run (above all the case-dropping bootstrap with closeness and
  betweenness) instead of letting it finish for a result that is thrown
  away. The helper that turns errors into report notices lets jamovi's
  stop request through, so the run really stops.

# EGAnetLab 1.0.6 (released 2026-11-23)

The results are the same as in 1.0.5. This version brings to jamovi's
Library the reproducible bootstrap of 1.0.4 (the Library carries 1.0.3).

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24457873](https://doi.org/10.5281/zenodo.24457873).

* **Ribbon icon.** The *EGAnet Lab* menu group declares its icon
  (`jamovi/icons/eganetlab.svg`); jamovi shows it once it supports menu
  icons.

* **EGAnet 2.3.0 or later.** The minimum EGAnet version goes down from
  2.4.0 to 2.3.0, the version that jamovi 2.7 installs with the module.
  Every procedure gives the same values as direct EGAnet calls with it
  (`validation/procedure_equivalence.R`).
* **Validation in CI.** `validation/procedure_equivalence.R` compares
  the bootstrap, UVA, network loadings, riEGA, hierEGA, metric
  invariance, the NCT, the bootnet CS coefficient and dynamic EGA with
  direct calls, and runs with `validation/ega_equivalence.R` on every
  change.
* **Hierarchical structure plot.** The level names on the left are no
  longer clipped when there are many items.

# EGAnetLab 1.0.5 (released 2026-11-21)

* Same code as 1.0.4. The 1.0.4 release was built before its version
  number was updated, so jamovi showed it as 1.0.3; 1.0.5 carries the
  correct version in every file.
* Archived in Zenodo: version DOI
  [10.5281/zenodo.24422987](https://doi.org/10.5281/zenodo.24422987).

# EGAnetLab 1.0.4 (released 2026-11-21)

* **Reproducible bootstrap.** The seed of *Stability (bootstrap)*, of
  *Metric invariance* and of *Dynamic EGA* now also fixes R's own random
  number generator. EGAnet's seed fixes the bootstrap samples, but the
  Louvain steps inside each replicate (the unidimensionality check and the
  Louvain and Leiden algorithms) draw from R's generator, so the same seed
  could give slightly different frequencies from one run to the next (for
  example 64.0% or 63.2% for two dimensions in the WMT-2 items). The same
  seed now always gives the same result.
* Archived in Zenodo: version DOI
  [10.5281/zenodo.24422790](https://doi.org/10.5281/zenodo.24422790).

# EGAnetLab 1.0.3 (released 2026-11-19)

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24378817](https://doi.org/10.5281/zenodo.24378817);
  all versions: [10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111).

Follow-up to jamovi's audit of version 1.0.2 (2026-11-18).

* **Structure of each group.** In Dynamic EGA, whether the table is shown
  is now decided by the analysis definition alone
  (`visible: (levelGroup && length(group) > 0)`): with the option ticked and no grouping
  variable, the table no longer appears and disappears on each run. A
  grouping variable with a single group keeps the table with its notice.

# EGAnetLab 1.0.2 (released 2026-11-18)

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24338257](https://doi.org/10.5281/zenodo.24338257);
  all versions: [10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111).

Third round of jamovi's module audit (2026-11-17).

* **Plots.** EGAnetLab no longer forces a plot to be redrawn when the
  results language changes: plots set their state with `setState()` only,
  and jamovi decides when to draw them again, as for every other analysis.
* **Empty results explained.** In Dynamic EGA, *Structure of each group*
  can be ticked only with a grouping variable, and when that variable has
  a single group in the data the table stays in place with a notice. In
  EGA, *Redundant sets* stays in place with a row that says no set was
  found, like *Redundant pairs*.
* **Numbers in numeric columns.** The *Dimensions* columns of Dynamic EGA
  (each group, across persons, each person) are integers; a dimension count
  that cannot be computed leaves an empty cell explained in a footnote.
  Both *Proportion* columns use the same 0-1 format.
* **Translations.** The default factor name in Theoretical Structure
  ("Factor {0}") goes through the translation catalog.
* **Code.** The metric invariance test is split into estimation, table and
  plot filling, and interpretation.

# EGAnetLab 1.0.1 (released 2026-11-17)

Second round of jamovi's module audit (2026-11-13).

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24307007](https://doi.org/10.5281/zenodo.24307007);
  all versions: [10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111).

* **Numbers in numeric columns.** The bootstrap summary keeps its
  descriptive rows (items, cases used, bootstrap, seed), and a new
  *Number of dimensions* table gives the original number, the median, the
  95% interval (lower, upper) and the SE as numbers. The hierarchical
  summary has one row per level (lower order, higher order, whole
  structure) with dimensions and TEFI; the random-intercept summary has one
  row for EGA and one for riEGA, with dimensions, TEFI and the range of the
  random-intercept loadings (min, max). In Dynamic EGA, the agreement of
  each person with the population and with their own group uses
  percentage and ARI columns, and a new *Data* table gives persons, rows
  and time points per person (min, median, max). Empty cells are explained
  in footnotes.
* **Whole sentences for translators.** Text that was glued together from
  pieces ("541 (pairwise; 532 complete cases)", "100 samples, parametric",
  "Subsample A", the NCT sample sizes, the Dynamic EGA status) is now one
  translatable sentence with named placeholders filled by
  `jmvcore::format()`.
* **Panel.** Variable boxes and subheadings use title case ("Grouping
  Variable", "Same Items, Second Measurement", "Nodes and Labels"), and the
  option that explains the estimation choices is called *About your
  choices* in both analyses, like the result it controls.
* **Code.** The NCT, the random-intercept EGA and the Dynamic EGA run are
  split into smaller methods (comparisons, table filling, interpretation;
  estimation, summary, warnings).

# EGAnetLab 1.0.0 (released 2026-11-10)

* Archived in Zenodo: version DOI
  [10.5281/zenodo.24112120](https://doi.org/10.5281/zenodo.24112120);
  all versions: [10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111).

* Version raised to 1.0.0 in `DESCRIPTION`, `jamovi/0000.yaml` and both
  analyses, as the jamovi library expects for a release-ready module
  (finding of jamovi's module audit, 2026-11-03).

## Report language follows jamovi

* The report (guides, interpretations, key findings, labels and messages)
  now uses jamovi's own translation system, like the menus and result
  titles: it appears in the language set in jamovi's preferences. The
  per-analysis **Report Language** option is removed; saved analyses that
  still carry it open normally.
* All report text is written in English inside jmvcore's `.()` (`R/texts.R`
  and inline labels), and its Spanish translation moved to
  `jamovi/i18n/es.po` (885 entries, compiled to `inst/i18n/es.json`). A new
  language now needs only a new `.po` file.
* Result titles are no longer overwritten on every run, so the translated
  titles in `es.po` are the ones shown. The status titles of the bootstrap
  and the centrality plot now match what the report showed ("Stability
  (bootstrap)", "Centrality of each item").
* The "Isolated" label in the network plot legend is translated when the
  plot is drawn, so it always matches the current language.

## Results follow jamovi's conventions

* An optional section that fails or does not apply (UVA, bootstrap,
  hierarchical and random-intercept EGA, centrality, network stability,
  invariance, NCT, hierarchical CFA) keeps its tables and plots in place and
  explains why with a native jamovi notice, instead of hiding them, so the
  results do not jump while options change.
* The messages from EGAnet and lavaan are native jamovi warnings shown under
  the key findings, instead of a block at the end of the report.
* The CFA tables use numeric columns that follow jamovi's decimal and
  p-value settings and paste into spreadsheets as numbers. *Total sample and
  random subsamples* has one row per sample, with χ², df, p, CFI, TLI,
  RMSEA and its 90% interval, SRMR, AIC and BIC; GFI, AGFI, NFI, IFI and
  χ²/df moved to the new *Additional fit indices* table. Non-converged,
  failed or inadmissible solutions are explained in footnotes. *Models with
  and without hierarchy* has separate χ², df and p columns.
* Every per-item table (membership, network loadings, centrality, item
  stability, hierarchical and random-intercept membership, structure
  comparison, CFA membership and loadings) has one row per selected item
  from the start, and the summary, bootstrap summary and CS tables lay out
  their fixed rows in `.init()`, so jamovi draws the tables before the
  analysis finishes.
* The number of dimensions, the isolated items and the TEFI of the main EGA
  moved from the summary to the new numeric *Solution* table.
* bootEGA, invariance, UVA and hierEGA start with a checkpoint, so jamovi can
  stop a long run that the user has already changed.

## Options panel and plots

* The introduction is shown only while no items are selected; with items
  chosen the report starts with the results. The "how to read this table"
  blocks have their own **Reading guides** checkbox in *Output* (on by
  default).
* The **Dimension Colors** option is removed: every plot, including the
  network plot drawn by EGAnet, takes its colors from the palette chosen in
  jamovi's settings.
* **Negatively worded items**, **Theoretical structure**, **Grouping
  variable** and **Same items, second measurement** moved to the variable
  boxes at the top of the panel, like jmv's own analyses (the variable list
  keeps the items, as in jmv's CFA, so an item can be both in *Items* and in
  these boxes). The options that use them stay in their sections (how the
  negatively worded items are coded is now under *Estimation*), and every
  section's controls have jamovi's standard margins.
* Section headings use title case, option names sentence case, checkboxes
  no longer start with "Show", and the spelling is American throughout
  ("Derivative analyzed").

# EGAnetLab 0.1.0 (released 2026-11-02)

* First public release, archived in Zenodo with DOI
  [10.5281/zenodo.23886111](https://doi.org/10.5281/zenodo.23886111) (all
  versions) and 10.5281/zenodo.23886112 (this version). The README shows the
  DOI badge and `CITATION.cff` lists both DOIs.

## Fixes found in the report of the 1.0.0 build

* Theoretical factors whose names contain spaces (such as "Factor 1") no
  longer make lavaan print raw notices under the key findings: the CFA
  model names its factors F1, F2, ... and maps them back to the names
  given in the panel.
* When another algorithm groups the items exactly as EGA, the structure
  comparison says so again; it was showing the random-intercept sentence
  ("After removing it, EGA still finds ..."). The Spanish of that
  random-intercept sentence is restored as well.
* After switching jamovi's language, the plots are drawn again, so their
  axes, legends and panel names follow the new language like the tables.
  jamovi kept the image already drawn because no option had changed.
* The setup table shows the estimation choices by name ("GLASSO",
  "Walktrap", "Louvain", and "pairwise" in the report language) instead of
  the internal option values.
* The Spanish report names the panel boxes and options in Spanish (for
  example "caja Análisis factorial confirmatorio", "Igual que EGA en
  Correlaciones (NCT)"), as they appear in the translated panel.

## Preparation for jamovi's library review

* The module now has its own icon in jamovi (`jamovi/assets/eganetlab-icon.png`,
  from `docs/logo/eganetlab-icon.svg`), and the module description no longer
  says that features already available will come "in later releases".
  *Correction (added after 1.0.7): jamovi does not read the `icon:` key that
  declared this PNG, so it never showed in jamovi. The ribbon icon that works
  is the `menuIcons:` declaration added in 1.0.6
  (`jamovi/icons/eganetlab.svg`); the PNG and the `icon:` key were removed
  after 1.0.7.*
* New bundled dataset **Big Five personality items** (`eganetlab_bfi.csv`,
  n = 2800, from psychTools): Likert items with real missing data, negatively
  worded items for riEGA and a grouping variable. `data/README.md` now
  declares the source, licence and citation of all three datasets.
* Listwise deletion that leaves fewer than two complete rows now says so,
  instead of reporting every item as having fewer than two observed values.
* New stress tests (`tests/testthat/test-stress.R`): missing values pairwise
  and listwise, small samples (50, 20 and 8 cases), Likert and dichotomous
  items, bootstrap and CFA with missing values, a grouping variable with
  missing values, missing values in Dynamic EGA, and the bundled datasets end
  to end. Each must finish or stop with an EGAnetLab message, never a raw R
  error.
## References review before jamovi submission

* `docs/Bibliography.md` now lists all 23 sources cited by the module in
  APA 7th edition (it listed only 8, several still marked as planned),
  grouped by analysis, and states the rule that every key in
  `jamovi/00refs.yaml` is listed there and every source cited in the
  report text is in `jamovi/00refs.yaml`.
* Every reference now has a working link. Jiménez et al. is cited with
  its print issue (2025, *Psychological Methods, 30*(4), 770–792, with
  DOI); Schermelleh-Engel et al. (2003) gets its PsychArchives DOI; the
  Boker et al. (2010) chapter, which has no DOI, links to the publisher's
  page for the book.

## Key findings summary (phase 8)

* EGA and Dynamic EGA reports open with a **Key findings** summary right
  after the introduction, in three lists: main findings, uncertainties and
  warnings. Each line is one sentence that names the section explaining it.
  It gathers only the sections that ran, says when the stability of the
  structure was not checked, and can be turned off with "Key findings
  summary" in Output.

## Dynamic EGA (phase 7)

* New analysis **EGAnet Lab › Dynamic EGA** for intensive longitudinal data
  in long format (one row per person and time point), with Person ID,
  optional Time (to order the measurements) and optional grouping variable.
  It runs EGAnet's dynEGA: derivatives of each person's series with
  generalized local linear approximation (Boker et al., 2010; embedding
  dimension, tau, delta and derivative analysed are options) and EGA on
  them (Golino et al., 2022).
* Population structure with its network plot; structure of each group;
  optional structure of each person, summarized as the distribution of
  the number of dimensions and the agreement of each person's membership
  with the population (adjusted Rand index; Hubert & Arabie, 1985), with a
  reading of how well the population structure describes individuals.
* The population network plot has the same customization options as the
  EGA network plot (layout, title, nodes, labels, edges and legend).
* The node shape option now changes the drawn nodes in every network plot;
  EGAnet draws fixed circles, so EGAnetLab sets the shape itself.
* Items without a dimension appear in the network plot legend as
  "Isolated" ("Aislado") instead of "NA".
* Persons with too few time points are left out with a note; a note warns
  when individual series have fewer derivative estimates than items.
  Results are cached with a visible seed.
* New example dataset: simulated intensive longitudinal data (EGAnet's
  sim.dynEGA, 100 persons x 50 time points).

## EGA: centrality and network stability (phase 6)

* New **Centrality and network stability** box. **Centrality of each item**
  computes strength and expected influence on the same network as EGA
  (qgraph; Opsahl et al., 2010; Robinaugh et al., 2016), optionally
  closeness and betweenness with a caution about their stability
  (Bringmann et al., 2019), as z values or raw. A plot shows one panel per
  measure, items grouped by dimension.
* **Stability of edges and centrality (bootnet)** re-estimates exactly the
  EGA network (same correlation, model and missing-value handling) in each
  bootstrap sample (Epskamp et al., 2018): 95% percentile intervals and the
  share of samples with each edge, and the CS coefficient of each
  centrality measure from the case-dropping bootstrap, read as stable
  (.50 or more), to interpret with care (.25 to .50) or not interpretable.
  Plots of the edge intervals and of the case-dropping correlations. The
  number of samples of each procedure and the seed are visible; results are
  cached while the estimation options do not change.
* New dependency: bootnet (qgraph is now imported directly).

## EGA: consistency and cautious conclusions (external review)

* CFA: every solution is checked for admissibility (negative variances,
  standardized loadings above 1, factor or residual covariance matrices
  that are not positive definite, estimates whose covariance matrix is not
  positive definite). The main CFA table has a new **Admissible solution**
  row, and the exact problem is named in a note. In the models with and
  without hierarchy, an inadmissible model is named in its footnote and is
  left out when picking the best fit.
* riEGA: a converged random intercept is reported as a component whose
  reading as acquiescence needs justification; non-convergence makes the
  result not interpretable instead of meaning "no wording effect"; without
  negatively worded items marked, the report says nothing supports a
  wording reading. A note explains that riEGA dimension numbers are labels.
* Higher-order CFA: a small CFI loss is read as a limited loss under a
  descriptive criterion, not as support for the hierarchy.
* UVA: the next step no longer suggests comparing TEFI across different
  item sets.
* CFA: when EGA treats items as ordinal (7 or fewer categories) and the CFA
  uses robust maximum likelihood (6 or more), the report explains why
  (Rhemtulla et al., 2012).
* New **Bifactor model loadings** table under the models with and without
  hierarchy: general and specific loading and residual variance of each
  item, flags for Heywood cases, loadings above 1 and weak loadings, the
  explained common variance (ECV; Rodriguez et al., 2016), specific factors
  that collapse or have three items or fewer, and why modification indices
  should not be used to rescue an inadmissible bifactor.
* Report: the NCT M row leaves the group cells blank; a row says when no
  edge differs; internal EGAnet notices are left out or translated.
* NCT: new Correlations (NCT) option (Pearson by default, or the same as
  EGA); invariance and NCT results are cached between updates.
* New **Table of network connections** option: every edge with its weight
  and whether it links items within or between dimensions, strongest
  first, so weights can be read without labels on the plot.

## EGA: comparison between groups (phase 5)

* New **Grouping variable** box and **Group comparison** box in the EGA
  analysis. Groups with fewer than 10 cases are left out with a note; with
  more than two groups every pair is compared.
* **Metric invariance** wraps `EGAnet::invariance()` (Jamison, Christensen
  & Golino, 2024): network loadings of each item in each group, their
  difference, permutation p values with and without the Benjamini-Hochberg
  correction, and the group with the larger loading. The structure tested
  is the EGA solution or, optionally, the structure that is stable after a
  configural bootstrap step. A plot shows each item's loading in each group.
* **Network Comparison Test** wraps `NetworkComparisonTest::NCT()` (van
  Borkulo et al., 2023) for independent groups and for the same people
  measured twice (second measurement given as the same items, in order):
  network structure (M), global strength (S), and optionally every edge
  and the strength and expected influence of every item, with Holm,
  Benjamini-Hochberg, Bonferroni or no correction. Polychoric correlations
  are used when the items have few categories and correlations are
  automatic.
* New dependency: NetworkComparisonTest.

## EGA: plot options in two boxes

* The four plot boxes (Plot Layout, Plot Nodes and Labels, Plot Edges, Plot
  Legend) are now one **Network plot** box, with Layout, Nodes and labels,
  Edges and Legend as headings inside it.
* New **Hierarchical structure plot** box: title, level names, item names
  and their size, item and dimension node sizes, edge width and edge color.
* Fix: the Kamada-Kawai, MDS, circle and eigenvector layouts no longer stop
  with "Negative edge values not currently supported in geodist" when the
  network has negative edges; the layout is computed on absolute weights.

## EGA: hierarchical EGA and wording effects (phase 4)

* New **Hierarchical and wording structure** box in the EGA analysis.
* **Hierarchical EGA** wraps `EGAnet::hierEGA()` (Jiménez et al., 2023):
  lower- and higher-order dimensions, TEFI by level with EGAnet's reading
  (correlated lower-order dimensions vs. hierarchical structure), and each
  item's dimension at both levels next to the EGA solution. Louvain uses
  seed 2026. EGAnet marks the function as experimental, and the report says
  so.
* **Control wording effects** wraps `EGAnet::riEGA()`: it removes a
  random-intercept (acquiescence) factor and re-runs EGA on the residual
  correlations, then compares the dimensions with and without that control
  and shows the random-intercept loadings. The report insists that
  negatively worded items must stay unrecoded.
* **Hierarchical structure plot**: items at the bottom, lower-order
  dimensions in the middle and higher-order dimensions on top, with edge
  width following the network loadings.
* With the hierarchical EGA on, the **Estimated network** colors the items
  by lower-order dimension and its legend groups them under their
  higher-order dimension ("Higher 1 · 2"), as EGAnet's `plot.hierEGA()`.
* With **Confirm with CFA** ticked, a new table compares models with and
  without hierarchy on the total sample and the same items: one factor,
  correlated factors (EGA and, if different, the hierEGA lower order),
  higher-order factors from the hierEGA higher order and bifactor
  (Reise, 2012). The interpretation names the best CFI and BIC, flags when
  the higher-order model is statistically equivalent to the correlated
  factors, and warns about the flexibility of the bifactor model.
* New **Negatively worded items** box: mark the negative items and say
  whether they are already reversed in the data or as answered. As answered,
  every analysis reverses them (observed minimum plus maximum, minus the
  score); riEGA always uses them in their original direction, marks them in
  its table and points out EGA dimensions made only of negative items.

## EGA: compare structures with TEFI (phase 3)

* New **Compare structures (TEFI)** box in the EGA analysis. It scores the
  EGA solution, the solutions of the other community algorithms (Walktrap,
  Louvain, Leiden; seed 2026 for the random ones) and a theoretical
  structure typed by the user with `EGAnet::tefi()` on the same correlation
  matrix, so the values are comparable (Golino et al., 2021).
* The theoretical structure is built as in jamovi's own CFA: drag items into
  factors and add as many factors as needed. Items that are not among the
  analysis items, or that sit in two factors, are explained without stopping
  the analysis.
* The table reports dimensions, TEFI, the difference from the lowest TEFI
  and how many items each structure places as EGA does; a second table
  shows every item's dimension in each structure. One-dimensional
  structures are flagged (their TEFI is always 0) instead of compared.
* Optional CFA fit (CFI, RMSEA, SRMR) for each structure.

## CFA: more fit indices and clearer names

* The CFA table adds χ²/df, GFI, AGFI, NFI, IFI, AIC and BIC (AIC and BIC
  only with ML or MLR), with guidelines from Schermelleh-Engel, Moosbrugger
  and Müller (2003).
* The random parts are now called subsamples: subsample A (exploration) and
  subsample B (confirmation). The saved column is titled SubMuestra in
  Spanish and Subsample in English.

## EGA: confirmatory factor analysis with an optional random split (phase 2)

* New **Confirmatory factor analysis** box in the EGA analysis. It fits the
  EGA structure as a CFA with lavaan (estimator automatic as in EGAnet's
  `CFA()`: WLSMV for items with fewer than 6 categories, MLR otherwise; or
  ML, MLR, WLSMV by choice), and reports χ², CFI, TLI, RMSEA with its 90%
  interval, SRMR and standardized loadings, read against Hu and Bentler's
  (1999) guidelines.
* **Split the sample at random**: EGA in part A (derivation, default 50%),
  CFA of that structure in part B (validation), with a visible seed. A
  side-by-side table shows the total sample, part A and part B (cases,
  dimensions, TEFI and fit), and an item table shows each item's dimension
  in the three samples, with labels aligned to the total sample and items
  that change dimension marked. **Save sample part** adds an A/B column to
  the dataset. The split never alters the global random stream.
* `lavaan` is now a direct dependency (it already came with EGAnet).

## EGA: network scores (phase 2)

* New **Network scores** box in the EGA analysis, wrapping
  `EGAnet::net.scores()` on the estimated network and memberships.
  **Network scores summary** shows, per dimension, the number of items,
  N, mean, SD and the correlation with the unweighted mean of the same items.
  **Save network scores** adds one column per dimension to the jamovi
  dataset, on the right rows even when the data are filtered.
  The guide explains that network scores are loading-weighted sums of
  z-standardized items, centered at 0 (negative values are below the sample
  average), and the table reports their mean as exactly 0.
  **Save item means** adds one column per dimension with the mean of the
  items each person answered, on the original response scale.

## EGA: redundancy by Unique Variable Analysis (phase 2)

* New optional section **Redundancy (UVA)** inside the EGA analysis,
  wrapping `EGAnet::UVA()` with the same estimation options. It lists every
  item pair with weighted topological overlap (wTO) of .20 or more, graded
  as EGAnet does (small-to-moderate, moderate-to-large, large-to-very
  large) and marked by whether both items share a dimension; the redundant
  sets at the cutoff (default .25, Christensen, Garrido & Golino, 2023);
  and EGAnet's automatic keep/remove suggestion, presented as a starting
  point for a content-based decision.
* The interpretation names redundant pairs split across dimensions and,
  when the bootstrap also runs, items that are both redundant and
  unstable.
* "About your choices" explains the wTO cutoff when the section is on.

## EGA: stability by bootstrap (phase 1)

* New optional section **Stability (bootstrap)** inside the EGA analysis,
  wrapping `EGAnet::bootEGA()`. It lives in the same analysis, not in a
  separate menu entry, so the bootstrap always resamples exactly the
  estimation shown above it. It reports the median and 95% interval of the
  number of dimensions, the frequency of each solution, structural
  consistency and mean item stability per dimension, item stability with a
  user-chosen cutoff, a stability interpretation, an item stability plot
  and a dimension frequency plot.
* Nothing runs until **Run bootstrap** is ticked; parametric or resampling
  bootstrap, number of samples and seed are visible options. The bootstrap
  summary is cached, so changing the language, cutoff or plot options does
  not resample again (ARCHITECTURE.md §16).
* "About your choices" explains the bootstrap type, the number of samples
  and the seed as well as the five estimation decisions, now shared by
  every EGA-based analysis (`.el_choices_guide()`).
* A failed bootstrap leaves the EGA results intact and explains the failure
  in the stability section.

## EGA: explained choices and network plot customization

* New "About your choices" block (option **Explain my choices**, on by
  default): one explanatory paragraph per estimation decision (correlation,
  missing values, network model, community detection, unidimensionality
  check) for the option currently selected, with guidance on when an
  alternative fits better. English and Spanish.
* Network plot customization in four new option boxes, with EGAnet's own
  defaults: layout (spring, Kamada-Kawai, circle, MDS, eigenvector) and
  title; node size, shape and fill opacity; label size and color; edge
  width, positive/negative colors and negative line type; hiding edges below
  a weight; edge-weight labels with chosen size and decimals; legend
  visibility, position and title.
* `R/plot-helpers.R` (`.el_ega_plot()`, `.el_add_edge_labels()`) and plot
  tests for every layout, shape, edge style and the two options EGAnetLab
  applies itself.

# EGAnetLab 0.1.0 (2026-10-31)

## Platform (phase 0)

* Module skeleton adopted from AssumptionsLab 1.6.0: four-file analysis
  anatomy, Category A/B error handling, `reportLang` bilingual reports,
  jamovi's native i18n catalog for the interface, native `refs:` citations,
  jamovi plot themes.
* `R/shared-helpers.R` with `.el_*` helpers, including item preparation
  (`.el_prepare_items()`) and EGAnet error/warning capture (`.el_capture()`).
* `R/texts.R` report text repository (English/Spanish).
* First analysis: **Exploratory Graph Analysis** (`ega`): number of
  dimensions, item memberships, TEFI, standardized network loadings, network
  plot and applied interpretation.
* Example dataset: WMT-2 items from EGAnet (`data/eganetlab_wmt2.csv`).
* GitHub Actions: `jmvtools::check()` plus the testthat edge-case suite.
* Documentation: README, ARCHITECTURE, DEVELOPER_GUIDE, CODE_STYLE,
  CONTRIBUTING, Bibliography.

---

## Bootstrap EGA (fase 1)

* Nuevo análisis Bootstrap EGA (estabilidad): distribución del número de
  dimensiones, consistencia estructural, estabilidad de ítems,
  interpretación y dos gráficos, con botón Ejecutar, semilla visible y
  resultados en caché.

## EGA: elecciones explicadas y personalización del gráfico

* Nuevo bloque "Acerca de sus elecciones" con un párrafo explicativo por
  cada decisión de estimación seleccionada, en inglés y español.
* Personalización del gráfico de red: disposición, nodos, etiquetas,
  aristas (colores, tipo de línea, umbral, pesos visibles) y leyenda, con los
  valores por defecto de EGAnet.

## Plataforma (fase 0)

* Esqueleto del módulo adoptado de AssumptionsLab 1.6.0, primer análisis
  (Análisis Exploratorio de Grafos), conjunto de datos de ejemplo, integración
  continua y documentación.
