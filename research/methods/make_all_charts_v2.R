# Master chart runner: regenerates EVERY chart from its saved results CSVs
# (no mining -- seconds per script). Run after any benchmark refresh or chart
# convention change so figures never drift from the data or from each other.
# Convention (2026-07-12): state-by-state charts list states alphabetically.
#
#   Rscript research/methods/make_all_charts_v2.R

CHART_SCRIPTS <- c(
  "research/methods/visualize_budget_dotplots_v2.R",           # same-era budget dotplots
  "research/methods/visualize_loo_vs_nb_v2.R",                 # same-era LOO vs NB views
  "research/methods/visualize_deployment_own_vs_national_v2.R",# 2024-test dotplots + own-vs-national
  "research/methods/visualize_deployment_workshop_v2.R",       # 18-state workshop versions
  "research/methods/visualize_frozen_lists_v2.R",              # frozen vs batch panels
  "research/methods/visualize_blend_vs_regimes_v2.R",          # blend vs national vs own
  "research/methods/visualize_state_adaptation_v2.R",          # four adaptation arms per state
  "research/methods/visualize_mtry_frontier_v2.R",             # constrained-RF (mtry) frontier
  "research/methods/visualize_two_regime_choice_v2.R",         # two-regime best-of chart
  "research/methods/visualize_v250_benchmark_v2.R"             # v2.5.0 49-state benchmark dotplots
)
for (f in CHART_SCRIPTS) {
  cat(sprintf("\n== %s ==\n", f))
  local(source(f, local = TRUE))
}
cat("\nall charts regenerated\n")
