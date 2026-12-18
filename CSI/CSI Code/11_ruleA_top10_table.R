# =============================================================================
# Table of the 10 best PCP solutions from the grid search (rule A)
# =============================================================================
# What this script does
#   Reads the grid-search results of 10_grid_search_cv_new_sf.R, takes the final
#   (most zoomed) round, keeps solutions whose S sparsity is <= the cap, orders
#   them by CV relative error (lowest first) and writes the first 10 as a table.
#   Two rows are labelled in the "selection" column:
#     - position 1: the solution chosen by rule A (lowest CV error under the cap)
#     - the best rank-2 solution: the one used to build the CSI / redlining analysis
#   If the best rank-2 solution is not in the first 10, it is appended as an extra row.
#
# Usage:    Rscript 14_ruleA_top10_table.R 0.99      (same cap as used in script 10)
# Input:    output/gridsearch_cv_new_sf_log_sp099.csv   (written by script 10)
# Output:   output/ruleA_top10_solutions.csv
# =============================================================================
# No library() calls: every function is called as package::function so its origin is explicit.

cap <- if (length(commandArgs(TRUE))) as.numeric(commandArgs(TRUE)[1]) else 0.99
log_all <- readr::read_csv(sprintf("output/gridsearch_cv_new_sf_log_sp%03d.csv", round(cap * 100)), show_col_types = FALSE)

# Candidates: final round only, under the sparsity cap, ordered by CV error (position 1 = best).
candidates <- log_all |>
  dplyr::filter(round == max(round), S_sparsity <= cap) |>
  dplyr::arrange(rel_err) |>
  dplyr::mutate(position = dplyr::row_number())

best_rank2 <- candidates |> dplyr::filter(r == 2) |> dplyr::slice(1)   # first rank-2 row = lowest rank-2 error

label_best_rank2 <- "Best rank 2 (used for CSI)"
top <- candidates |>
  dplyr::slice_head(n = 10) |>
  dplyr::mutate(selection = dplyr::case_when(position == 1 ~ "Rule A choice (best overall)",
                               position == best_rank2$position ~ label_best_rank2,
                               TRUE ~ ""))
if (best_rank2$position > 10) top <- dplyr::bind_rows(top, best_rank2 |> dplyr::mutate(selection = label_best_rank2))

out <- top |> dplyr::transmute(position, rank = r, eta, cv_rel_error = round(rel_err, 4),
                         S_sparsity = round(S_sparsity, 4), selection)
readr::write_csv(out, "output/ruleA_top10_solutions.csv")
cat(sprintf("Final round %d, sparsity cap %.2f\n", max(log_all$round), cap))
print(as.data.frame(out), row.names = FALSE)
