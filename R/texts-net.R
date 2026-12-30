# -----------------------------------------------------------------------------
# EGAnetLab
# A jamovi module for Exploratory Graph Analysis and evidence-based
# methodological decision support on dimensional structure.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of EGAnetLab.
#
# EGAnetLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# EGAnetLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with EGAnetLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Text repository of the Network Analysis.
# ES: Repositorio de textos del Análisis de redes.
#
# Same design as texts.R: every report string assembled at runtime, keyed by
# (section, key), written in English inside jmvcore's `.()` and translated
# through jamovi/i18n/<code>.po. Strings shared with Exploratory Graph
# Analysis (group checks, parts of the NCT and of bootnet's stability) are
# read from .el_text() in netanalysis.b.R.
# ES: Mismo diseño que texts.R: cada texto del informe armado en tiempo de
# ejecución, indexado por (sección, clave), escrito en inglés dentro de `.()`
# y traducido con jamovi/i18n/<código>.po. Los textos compartidos con el
# Análisis Exploratorio de Grafos se leen de .el_text() en netanalysis.b.R.
# -----------------------------------------------------------------------------

.el_net_text <- function(self, section, key) {
    value <- switch(section,
        common = switch(key,
            no_data = .("No data are available."),
            too_few_items = .("Select at least three variables. A network needs at least three nodes for partial correlations and centrality to be defined."),
            empty_item = .("The following variables have fewer than two observed values and cannot enter a correlation matrix: %s. Remove them from the analysis."),
            constant_item = .("The following variables have zero variance (every respondent gave the same answer), so their correlations are undefined: %s. Remove them from the analysis."),
            too_few_cases = .("Fewer than two complete cases remain after listwise deletion. Switch Missing Values to pairwise, or review the missing-data pattern."),
            estimation_failed = .("EGAnetLab could not estimate the network: %s. This usually means the correlation matrix is not positive definite (too few cases for the number of variables, or variables that are near-duplicates). Check the sample size and remove duplicated variables."),
            NULL),
        net = switch(key,
            intro = c(
                .("Network Analysis estimates how a set of variables (symptoms, items or scale scores) relate to each other once every other variable is held constant. Each variable is a node and each edge is a regularized partial correlation (Epskamp & Fried, 2018; see references)."),
                .("The graphical lasso shrinks weak partial correlations to exactly zero, and the extended Bayesian information criterion (EBIC) chooses how much to shrink, so only the edges supported by the data remain."),
                .("Read the results in this order: the network and its edges, the centrality of each variable, and only then, with Accuracy and stability ticked, whether the edges and the order of centrality can be trusted.")),
            guide = c(
                .("Edge: the association between two variables after controlling for all the others. A positive edge means they rise together; a negative edge, that one rises when the other falls."),
                .("Density: the share of the possible edges that are not zero. Global strength: the sum of the absolute weights of all edges."),
                .("In cross-sectional data an edge does not show which variable influences which, or whether either does: it describes a conditional association.")),
            row_vars = .("Variables"),
            row_cases = .("Cases used"),
            row_corr = .("Correlation"),
            row_estimator = .("Estimator"),
            row_groups = .("Node groups"),
            estimator_value = .("Graphical lasso, EBIC (gamma = {gamma})"),
            cases_value = .("{used} ({method}; {complete} complete cases)"),
            groups_none = .("None"),
            groups_declared = .("{n} declared"),
            groups_detected = .("{n} detected (Walktrap)"),
            binary = .("Variables with only two values (%s): the automatic correlation uses tetrachoric correlations for them. A Gaussian network of binary variables is an approximation; an Ising model is the dedicated model for binary data."),
            ratio = .("There are %d cases for %d variables (%d possible edges). With fewer than about ten cases per variable, weak edges are easily missed and the network is less accurate; tick Accuracy and stability before interpreting it."),
            binary_other = .("Variables with only two values (%s). A Gaussian network of binary variables is an approximation; an Ising model is the dedicated model for binary data."),
            group_unknown = .("These variables are in a node group but not in Variables, so they are not used: %s. Add them to Variables to include them in the network."),
            group_none_vars = .("None of the variables in Variables is in a node group, so bridge centrality is not computed. Bridge centrality needs at least two groups."),
            group_none = .("Declared node groups was chosen, but no variable was placed in a group. Bridge centrality needs at least two groups."),
            group_unassigned = .("Variables not placed in any declared group form their own group (Not assigned): %s."),
            group_repeated = .("Variables placed in more than one group keep the first one: %s."),
            group_one = .("Bridge centrality needs at least two node groups; only one was found, so it is not computed."),
            not_assigned = .("Not assigned"),
            isolated = .("Isolated"),
            group_n = .("Group %s"),
            within = .("Within %s"),
            between = .("Between %s and %s"),
            edges_none = .("The estimated network has no edges: after regularization, no partial correlation is supported by the data."),
            edges_note = .("Weights are regularized partial correlations, from strongest to weakest in absolute value."),
            interp_edges = .("The network has %d of %d possible edges (density %s) and a global strength of %s."),
            interp_strongest = .("Strongest edges: %s."),
            interp_negative = .("Negative edges (%d): the variables they join move in opposite directions once the rest are held constant. Check whether one of them is reverse worded."),
            interp_empty = .("The network has no edges. With a small sample or weakly related variables, regularization removes every edge; a lower EBIC gamma or more cases may recover them."),
            interp_causal = .("These are partial associations in cross-sectional data. They show which variables share unique variance, not which variable causes which."),
            interp_next = .("Next step: tick Accuracy and stability (bootstrap) to see how precise each edge is and whether the order of centrality holds before interpreting differences between variables."),
            NULL),
        choices = switch(key,
            h_gamma = .("EBIC gamma"),
            h_communities = .("Bridge centrality"),
            gamma_g50 = .("Gamma 0.50 is the usual default (Epskamp & Fried, 2018; see references). A higher gamma favors sparser networks; it does not guarantee that the edges kept are true, and some weak edges may be missed. It is the conservative choice for interpretation."),
            gamma_g25 = .("Gamma 0.25 penalizes extra edges less, so the network keeps more weak edges. It finds more true edges with moderate samples, at the cost of a few more false ones. Report it as a deliberate choice, ideally next to the 0.50 network."),
            gamma_g0 = .("Gamma 0 is the ordinary BIC: the densest network of the three, with the most sensitivity and the most false edges. Use it for exploration or as a sensitivity check, not as the main result."),
            communities_none = .("Bridge centrality is not computed."),
            communities_declared = .("Bridge centrality is computed for the groups you declared (for example, the symptoms of two disorders). Bridge strength sums the absolute weights of each variable's edges to other groups; bridge expected influence keeps their sign (Jones et al., 2021; see references)."),
            communities_detect = .("The Walktrap algorithm groups densely connected variables of the estimated network, as in Exploratory Graph Analysis, and bridge centrality is computed for those groups. Detected groups describe this sample; declared groups based on theory are easier to interpret."),
            stability = .("Accuracy and stability use %d samples resampling cases and %d samples dropping cases, with seed %d, run in blocks of %d samples. About 1000 of each is the usual recommendation (Epskamp et al., 2018; see references). The same seed with the same data and options reproduces the same results."),
            NULL),
        cen = switch(key,
            intro = c(
                .("Centrality describes the position of each variable in the network. Strength sums the absolute weights of its edges; expected influence sums them keeping the sign, so negative edges subtract, and its two-step version adds the edges of its neighbors, weighted by the edge that reaches them (Robinaugh et al., 2016; see references)."),
                .("Bridge strength and bridge expected influence count only the edges to variables of other groups, so they point to the variables that connect groups (Jones et al., 2021; see references).")),
            guide = c(
                .("Strength and expected influence are the most stable centrality measures in psychological networks. Closeness and betweenness are not offered because they are unstable and hard to interpret in these networks (Bringmann et al., 2019; see references)."),
                .("Expected influence differs from strength only when a variable has negative edges."),
                .("Centrality describes a variable within this set of variables: a central variable shares much unique variance with the rest. It does not show that the variable causes the others or that intervening on it would change them.")),
            guide_z = .("Values are standardized across variables (mean 0, SD 1)."),
            guide_raw = .("Values are raw sums of partial correlations."),
            empty = .("The estimated network has no edges, so centrality is not defined."),
            failed = .("EGAnetLab could not compute centrality: %s."),
            no_order = .("The order of the variables by centrality is not interpreted yet: without the CS coefficient it is unknown whether it would hold in another sample (Epskamp et al., 2018; see references). Tick Accuracy and stability (bootstrap) to compute it."),
            order_bad = .("The order of the variables by %s is not stable (CS = %s), so no variable is singled out as most central. Read the table as a description of this sample only."),
            order_mid = .("By %s, the most central variables are %s. The order is moderately stable (CS = %s): interpret only large differences between variables."),
            order_good = .("By %s, the most central variables are %s. The order is stable (CS = %s)."),
            ei_diff = .("Variables with negative edges, whose expected influence is lower than their strength (%d): %s."),
            ei_same = .("There are no negative edges, so expected influence orders the variables as strength does."),
            bridge_top = .("Highest bridge strength: %s. These variables have the strongest connections with other groups; read them with the CS of bridge strength in Accuracy and stability."),
            bridge_none = .("Bridge centrality is not shown because there are not two or more node groups."),
            NULL),
        bn = switch(key,
            intro = c(
                .("This section checks how accurate the estimated network is and whether the order of centrality holds, with the bootnet procedures (Epskamp et al., 2018; see references). Each bootstrap sample re-estimates the same network with the same correlation, gamma and missing-value handling."),
                .("Resampling cases with replacement gives an interval for each edge weight and the difference tests; dropping growing proportions of cases gives the CS coefficient of each centrality measure.")),
            done = .("Done: %d samples resampling cases and %d samples dropping cases, seed %d. The results are kept while the estimation options do not change."),
            failed = .("EGAnetLab could not run the accuracy and stability analysis: %s."),
            empty = .("The estimated network has no edges, so its accuracy and stability cannot be assessed."),
            guide = c(
                .("CS coefficient: the largest proportion of cases that can be dropped while the order of centrality still correlates .70 or more with the original in 95% of the samples. Below .25 the order should not be interpreted; .50 or more is preferred (Epskamp et al., 2018)."),
                .("Edge intervals: the range covering 95% of the bootstrap weights of each edge. An interval that includes 0 means the edge may be absent in other samples."),
                .("Difference tests (optional): a variable is counted as higher than another when the 95% bootstrap interval of their difference excludes zero. The tests are not corrected for multiple comparisons, so they are exploratory.")),
            m_strength = .("Strength"),
            m_ei = .("Expected influence"),
            m_ei2 = .("Expected influence (2 steps)"),
            m_bstrength = .("Bridge strength"),
            m_bei = .("Bridge expected influence"),
            diff_note = .("Number of variables each variable is higher or lower than, when the 95% bootstrap interval of the difference excludes zero (exploratory, without correction)."),
            interp_diff = .("By strength, %d of %d pairs of variables differ (bootstrap difference test). Use the differences only for variables whose order is stable (CS of .25 or more)."),
            interp_edge_diff = .("Of %d pairs of edges, %d differ in weight (bootstrap difference test)."),
            interp_next = .("Next step: report the number of samples, the seed and the CS coefficients together with the centrality results. If stability is low, a larger sample is the main remedy."),
            sd_zero = .("In some resamples or permutations a variable had no variation, so its correlations could not be computed in those samples. This happens with small samples and rare answers; read the stability results with more caution."),
            interp_cs_good = .("The order of the variables by %s is stable (CS = %s): it holds when up to %s of the cases are dropped, so differences between variables can be interpreted."),
            interp_cs_mid = .("The order of the variables by %s is moderately stable (CS = %s): interpret only large differences between variables, and with care."),
            interp_cs_bad = .("The order of the variables by %s is not stable (CS = %s): it changes when only a few cases are dropped, so differences between variables should not be interpreted."),
            NULL),
        nct = switch(key,
            estimator_pearson = .("Each network is estimated with the graphical lasso (EBIC, gamma {gamma}) on Pearson correlations, the fast choice. With ordinal variables Pearson slightly underestimates the associations, but both networks are estimated the same way."),
            estimator_same = .("Each network is estimated exactly as the network above (graphical lasso, EBIC gamma {gamma}, same correlation). The correlations are recomputed in every permutation, so the test can be slow."),
            blocks = .("Permutations: %d, seed %d, run in blocks of %d."),
            nothing = .("To run the NCT, add a grouping variable with at least two groups of 10 or more cases, or the variables of a second measurement of the same people."),
            paired_count = .("Variables in the second measurement: %d. However, the analysis uses %d variables. Add one variable for each variable, in the same order, to compare the two measurements."),
            complete_cases = .("The NCT needs complete data, so each comparison uses only the cases with every variable answered."),
            interp_next = .("Next step: report the estimator, the number of permutations, the seed, the correction and the size of each group. A non-significant test does not show that the networks are equal."),
            plot_note = .("Every group is drawn with the same node positions and the same scale of edge width and color, so edges can be compared directly."),
            failed = .("EGAnetLab could not run the NCT for %s. In some permutations a variable had no variation within a group, so its correlations could not be computed. This happens with small groups and rare answers: merge or remove the small group, check that the group labels are spelled consistently, or use fewer variables."),
            failed_other = .("EGAnetLab could not run the NCT for %s: %s."),
            guide = c(
                .("Network structure (M): the largest difference in a single edge between the two networks. A small p means at least one connection differs."),
                .("Global strength (S): the difference in the sum of the absolute edge weights of each network. A small p means one network is, overall, more strongly connected."),
                .("Edges: every connection whose weight differs between the networks (p of .05 or less after the chosen correction)."),
                .("Centrality: the difference in strength and expected influence of each variable between the networks, with the chosen correction.")),
            interp_M_sig = .("The network structure differs: the largest difference in a single connection (M = %s) is larger than expected by chance (%s). At least one relation between variables is not the same in the two networks. The edge test (Test every edge) looks for which ones; after its correction for many tests, a single edge may not reach significance even when M does, so read M as evidence that the networks differ somewhere."),
            interp_M_ns = .("There is no evidence that the network structure differs: the largest difference in a single connection (M = %s) is within what is expected by chance (%s). This does not prove the networks are equal: small differences can go undetected, more so when a group is small."),
            interp_S_sig = .("Global strength differs: %s in %s and %s in %s (%s). In one network the variables are, overall, more strongly connected."),
            interp_S_ns = .("No difference in global strength was detected: %s in %s and %s in %s (%s). Not detecting a difference does not show that the overall level of connection is the same."),
            interp_cen_none = .("No variable differs in centrality between the networks after the correction for multiple tests."),
            interp_cen_none_nocorr = .("No variable differs in centrality between the networks at p of .05 or less, without correction for multiple tests."),
            NULL),
        key = switch(key,
            intro = .("This summary gathers the main results of the sections below, what remains uncertain and what needs attention. Each line points to the section that explains it."),
            none_findings = .("No result to summarize."),
            network = .("The network has %d of %d possible edges (density %s) (Estimated network)."),
            network_empty = .("The network has no edges (Estimated network)."),
            cen_no_cs = .("The order of centrality has not been checked for stability (Centrality)."),
            cen_top = .("Most central by %s: %s (Centrality)."),
            cs_line = .("CS of %s = %s (Accuracy and stability)."),
            cs_bad_line = .("CS of %s = %s, below .25: the order of this measure cannot be interpreted (Accuracy and stability)."),
            groups_left_out = .("Cases left out of the group comparison: %d (Size of each group)."),
            nct_same = .("No evidence that the networks of %s differ (Network Comparison Test)."),
            nct_diff = .("The networks of %s differ in %s (Network Comparison Test)."),
            nct_structure = .("structure"),
            nct_strength = .("global strength"),
            nct_both = .("structure and global strength"),
            binary = .("Some variables are binary; the Gaussian network is an approximation (Data and estimation)."),
            ratio = .("Fewer than ten cases per variable; the network may miss weak edges (Data and estimation)."),
            notes = .("Messages from the estimation: %d (see the notices)."),
            NULL),
        report = switch(key,
            p_network = .("A regularized partial correlation network (Gaussian graphical model) was estimated for {p} variables (n = {n}) with the graphical lasso and EBIC model selection (gamma = {gamma}; Epskamp & Fried, 2018), on {corr} correlations with {na} handling of missing values, using EGAnetLab {version} in jamovi. The network had {edges} of {possible} possible edges (density = {density})."),
            p_stability = .("Accuracy was assessed with {iter} bootstrap samples resampling cases and {caseIter} samples dropping cases (seed {seed}; Epskamp et al., 2018). Centrality stability: {cs}."),
            p_nct = .("Networks were compared with the Network Comparison Test ({iter} permutations, seed {seed}; van Borkulo et al., 2023). Each network was estimated with the graphical lasso (EBIC, gamma = {gamma}) on {corr} correlations, using only the cases with complete data: {groups}."),
            nct_pair = .("{a} (n = {na}) and {b} (n = {nb})"),
            nct_pair_paired = .("{a} and {b} of the same {na} people (paired test)"),
            p_nct_tests = .("Differences in {tests} were tested with the {adjust} correction for multiple tests."),
            p_nct_tests_none = .("Differences in {tests} were tested without correction for multiple tests."),
            nct_t_edges = .("single edges"),
            nct_t_cen = .("the strength and expected influence of each variable"),
            nct_t_both = .("single edges and in the strength and expected influence of each variable"),
            p_causal = .("Edges are partial associations in cross-sectional data and do not indicate causal direction."),
            corr_auto = .("Pearson and polychoric"),
            corr_pearson = .("Pearson"),
            corr_spearman = .("Spearman"),
            na_pairwise = .("pairwise"),
            na_listwise = .("listwise"),
            NULL),
        NULL)
    if (is.null(value))
        value <- paste0("[missing text: ", section, ".", key, "]")
    .el_fixed_text(self, section, key, value)
}

# -----------------------------------------------------------------------------
# .el_net_text_keys()
#
# Output: named list section -> keys of every entry in .el_net_text(), for
# the tests.
# ES: Salida: lista con nombre sección -> claves de cada entrada de
# .el_net_text(), para las pruebas.
# -----------------------------------------------------------------------------
.el_net_text_keys <- function() {
    list(
        common = c("no_data", "too_few_items", "empty_item", "constant_item", "too_few_cases", "estimation_failed"),
        net = c("intro", "guide", "row_vars", "row_cases", "row_corr", "row_estimator", "row_groups", "estimator_value", "cases_value", "groups_none", "groups_declared", "groups_detected", "binary", "binary_other", "ratio", "group_unknown", "group_none_vars", "group_none", "group_unassigned", "group_repeated", "group_one", "not_assigned", "isolated", "group_n", "within", "between", "edges_none", "edges_note", "interp_edges", "interp_strongest", "interp_negative", "interp_empty", "interp_causal", "interp_next"),
        choices = c("h_gamma", "h_communities", "gamma_g50", "gamma_g25", "gamma_g0", "communities_none", "communities_declared", "communities_detect", "stability"),
        cen = c("intro", "guide", "guide_z", "guide_raw", "empty", "failed", "no_order", "order_bad", "order_mid", "order_good", "ei_diff", "ei_same", "bridge_top", "bridge_none"),
        bn = c("intro", "done", "failed", "empty", "guide", "m_strength", "m_ei", "m_ei2", "m_bstrength", "m_bei", "diff_note", "interp_diff", "interp_edge_diff", "interp_next", "sd_zero", "interp_cs_good", "interp_cs_mid", "interp_cs_bad"),
        nct = c("estimator_pearson", "estimator_same", "blocks", "nothing", "paired_count", "complete_cases", "interp_next", "plot_note", "failed", "failed_other", "guide", "interp_M_sig", "interp_M_ns", "interp_S_sig", "interp_S_ns", "interp_cen_none", "interp_cen_none_nocorr"),
        key = c("intro", "none_findings", "network", "network_empty", "cen_no_cs", "cen_top", "cs_line", "cs_bad_line", "groups_left_out", "nct_same", "nct_diff", "nct_structure", "nct_strength", "nct_both", "binary", "ratio", "notes"),
        report = c("p_network", "p_stability", "p_nct", "nct_pair", "nct_pair_paired", "p_nct_tests", "p_nct_tests_none", "nct_t_edges", "nct_t_cen", "nct_t_both", "p_causal", "corr_auto", "corr_pearson", "corr_spearman", "na_pairwise", "na_listwise")
    )
}

# -----------------------------------------------------------------------------
# .el_net_help()
#
# Input: self - the analysis (for `.()`).
# Output: the fixed explanatory texts of the analysis, the ones that do not
#   change with the results, as an ordered list of sections. Each section
#   has a title, the paragraphs that introduce it (text) and its reading
#   guide (items). The report shows them only with Reading guides ticked;
#   the same list is the single source for a future help panel.
# ES: Salida: los textos explicativos fijos del análisis, los que no cambian
#   con los resultados, como una lista ordenada de secciones con título,
#   párrafos de introducción (text) y guía de lectura (items). El informe
#   los muestra solo con Reading guides marcada; la misma lista es la fuente
#   única de un futuro panel de ayuda.
# -----------------------------------------------------------------------------
.el_net_help <- function(self) {
    # The help shows every fixed text, whatever Reading guides says.
    # ES: La ayuda muestra todos los textos fijos, diga lo que diga Reading
    # guides.
    old <- options(eganetlab.all_texts = TRUE)
    on.exit(options(old), add = TRUE)
    list(
        network = list(title = .("Estimated network"), text = character(0),
                       items = .el_net_text(self, "net", "guide")),
        centrality = list(title = .("Centrality"), text = .el_net_text(self, "cen", "intro"),
                          items = .el_net_text(self, "cen", "guide")),
        stability = list(title = .("Accuracy and stability"), text = .el_net_text(self, "bn", "intro"),
                         items = .el_net_text(self, "bn", "guide")),
        nct = list(title = .("Network Comparison Test"), text = .el_text(self, "nct", "intro"),
                   items = .el_net_text(self, "nct", "guide")))
}
