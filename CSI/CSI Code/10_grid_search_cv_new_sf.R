# =============================================================================
# PCP grid search (rank x eta) by cross-validation, with iterative zooming on eta
# =============================================================================
# What this script does
#   Finds the PCP solution (pcpr::rrmc) for the San Francisco data that predicts
#   held-out data best, subject to a sparsity limit on the sparse matrix S.
#
# Selection rule ("rule A")
#   Among all (rank, eta) solutions whose S sparsity is <= SP_MAX (default use: 0.99),
#   pick the one with the lowest cross-validated (CV) relative error, over all ranks.
#   S sparsity = share of zero entries in S. The cap is needed because CV error keeps
#   decreasing as eta grows, while S becomes almost empty (nearly all zeros).
#
# Search strategy
#   Round 1: ranks 1-6 x 10 etas from 0.01 to 0.10 (step 0.01).
#   Each next round ("zoom"): new eta window = best eta of the previous round
#     +/- 2 x (previous step), 9 equally spaced etas (so the step halves); ranks 1-6 again.
#   Stop when the best CV error improves by less than 1% relative to the previous
#   round, or after 8 rounds.
#
# CV settings: 30 runs, 15% of the entries held out each run (seeded by pcpr, so
#   re-evaluating the same (rank, eta) gives identical numbers).
#
# Usage:    Rscript 10_grid_search_cv_new_sf.R 0.99
# Input:    analysis/CSI/Data Test/community_severance_sf_081826__input_data.rds
#           (first column = GEOID20, remaining columns = the 19 variables)
# Output:   output/gridsearch_cv_new_sf_log_sp099.csv    every solution of every round
#           output/gridsearch_cv_new_sf_final_sp099.csv  best solution of the last round
# =============================================================================
# No library() calls: every function is called as package::function so its origin is explicit.
setwd("/Users/martasymkowick/CommunitySeverance/code_MS/Finals/")
# ---- Settings ---------------------------------------------------------------
SP_MAX     <- as.numeric(commandArgs(TRUE)[1])   # sparsity cap, e.g. 0.99
RUNS       <- 30                                 # CV repetitions per (rank, eta)
PERC_TEST  <- 0.15                               # share of entries held out per run
RANKS      <- 1:6
N_ETAS_ZOOM <- 9                                 # etas per zoom window
MAX_ROUNDS  <- 8
MIN_IMPROVEMENT <- 0.01                          # stop if best error improves < 1%
tag <- sprintf("sp%03d", round(SP_MAX * 100))    # used in output file names (sp099)

# ---- Data -------------------------------------------------------------------
# Update so that the correct community severance data is downloaded - this is currently downloading the data used for the manuscript.
d   <- readRDS("/Users/martasymkowick/CommunitySeverance/code_MS/Finals/CSI/Data Test/community_severance_sf_081826__input_data.rds")

M   <- as.matrix(d[, -1])                        # observations x variables (drop GEOID20)
LOD <- rep(0, ncol(M))                           # limit of detection per variable (none)

# ---- Search -----------------------------------------------------------------
etas <- seq(0.01, 0.10, length.out = 10)         # round 1 window
step <- diff(etas)[1]                            # spacing between etas in the current window
all_rounds <- list()                             # one data frame of results per round
prev_best_err <- NA                              # best CV error of the previous round
best <- NULL                                     # best solution found so far (last round)

for (round_i in 1:MAX_ROUNDS) {

  # 1) Evaluate every (eta, rank) combination of the current window by CV.
  grid <- expand.grid(eta = etas, r = RANKS)
  cv <- pcpr::grid_search_cv(M, pcp_fn = pcpr::rrmc, grid = grid, LOD = LOD,
                       perc_test = PERC_TEST, num_runs = RUNS,
                       parallel_strategy = "multisession", num_workers = 4, verbose = FALSE)

  # 2) Keep this round's results, flagging solutions that satisfy the sparsity cap.
  results <- cv$summary_stats |> dplyr::mutate(round = round_i, in_window = S_sparsity <= SP_MAX)
  all_rounds[[round_i]] <- results               # store this round (written to the log file at the end)
  allowed <- results |> dplyr::filter(in_window)       # candidates allowed by the cap

  # 3) No candidate under the cap: round 1 -> try a higher eta window; later rounds -> stop.
  if (nrow(allowed) == 0) {
    cat("round", round_i, ": no solution with sparsity <= cap\n")
    if (is.null(best)) { etas <- seq(0.05, 0.15, length.out = 10); step <- diff(etas)[1]; next }
    break
  }

  # 4) Rule A: lowest CV relative error among the allowed candidates (all ranks).
  best <- allowed |> dplyr::slice_min(rel_err, n = 1, with_ties = FALSE)
  cat(sprintf("round %d: eta %.5f-%.5f step %.5f -> best rank %d eta %.5f rel_err %.4f sparsity %.4f (%d candidates)\n",
              round_i, min(etas), max(etas), step, best$r, best$eta, best$rel_err, best$S_sparsity, nrow(allowed)))

  # 5) Stop if the best error improved by less than 1% over the previous round
  #    (the check starts in round 2).
  improvement <- (prev_best_err - best$rel_err) / prev_best_err
  if (round_i > 1 && improvement < MIN_IMPROVEMENT) {
    cat("stop: improvement", round(improvement * 100, 3), "% < 1%\n"); break
  }
  prev_best_err <- best$rel_err

  # 6) Zoom: new window = best eta +/- 2 x current step (lower edge kept > 0),
  #    9 equally spaced etas, so the step becomes half of the previous one.
  half_width <- 2 * step
  etas <- seq(max(best$eta - half_width, 1e-4), best$eta + half_width, length.out = N_ETAS_ZOOM)
  step <- diff(etas)[1]
}

# ---- Save and print ---------------------------------------------------------
log_all <- dplyr::bind_rows(all_rounds)                 # all rounds stacked into one table
readr::write_csv(log_all, paste0("output/gridsearch_cv_new_sf_log_", tag, ".csv"))
readr::write_csv(best,    paste0("output/gridsearch_cv_new_sf_final_", tag, ".csv"))
cat("\nSelected solution (rule A):\n"); print(as.data.frame(best), digits = 4)
cat("\nTop 8 candidates of the last round:\n")
print(as.data.frame(log_all |> dplyr::filter(round == max(round), in_window) |> dplyr::arrange(rel_err) |>
                      dplyr::select(eta, r, rel_err, L_rank, S_sparsity) |> head(8)), digits = 4)
