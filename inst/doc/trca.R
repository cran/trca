## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>",
                      fig.width = 6, fig.height = 4.5, dpi = 96)
has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)

## ----load---------------------------------------------------------------------
library(trca)

## ----simulate-----------------------------------------------------------------
sim <- sim_triadic_impasse(n_per_faction = 60, items_per_block = 4, seed = 1)
dim(sim$data)

## ----check--------------------------------------------------------------------
check_data(sim$data)

## ----fit----------------------------------------------------------------------
fit <- trca(sim$data, seed = 1, verbose = FALSE)
fit

## ----recovery-----------------------------------------------------------------
table(estimated = fit$clusters, true = sim$truth)
adjusted_rand_index(fit$clusters, sim$truth)

## ----topology-----------------------------------------------------------------
topo <- topology(fit)
topo

## ----name---------------------------------------------------------------------
topo <- name_factions(topo, c("Left", "Centre", "Right"))
round(topo$B, 2)

## ----plot-block, eval = has_ggplot--------------------------------------------
plot_block_matrix(topo)

## ----plot-network, eval = has_ggplot------------------------------------------
plot_faction_network(topo)

## ----plot-profiles, eval = has_ggplot, fig.height = 5-------------------------
plot_faction_profiles(sim$data, fit$clusters, topo = topo)

## ----plot-embedding, eval = has_ggplot----------------------------------------
plot(fit)

## ----items--------------------------------------------------------------------
items <- trca_item_diagnostics(fit, sim$data)
head(items[, c("item", "item_var", "embedding_norm", "eta_sq")])

## ----compare------------------------------------------------------------------
compare_methods(sim$data, seed = 1, verbose = FALSE)

## ----rca-table----------------------------------------------------------------
rca <- rca_baseline(sim$data, seed = 1)
table(rca = rca$clusters, true = sim$truth)

## ----k-diagnostics------------------------------------------------------------
fit$k_method
fit$signal_dims

## ----consensus----------------------------------------------------------------
cons <- sim_consensus(n = 120, seed = 2)
fit_cons <- trca(cons$data, seed = 1, verbose = FALSE)
fit_cons$k
fit_cons$one_faction_test$one_faction
topology(fit_cons)

## ----select-k-----------------------------------------------------------------
ks <- trca_select_k(sim$data, k_range = 2:8, seed = 1, verbose = FALSE)
ks

## ----own-data, eval = FALSE---------------------------------------------------
#  library(haven)
#  survey <- read_dta("survey.dta")
#  items <- survey[, c("q1", "q2", "q3", "q4", "q5", "q6")]
#  items[] <- lapply(items, function(x) replace(x, x < 0, NA))
#  
#  check_data(items)
#  fit <- trca(items, centering = "midpoint", seed = 1)
#  topo <- topology(fit)
#  plot_faction_network(topo)

