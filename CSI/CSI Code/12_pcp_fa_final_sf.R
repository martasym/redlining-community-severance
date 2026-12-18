# =============================================================================
# Fit one PCP solution (rank r, eta) and build the CSI from it
# =============================================================================
# HOW TO RUN (from a terminal, once per solution)
#   cd /Users/jaimebenavides/claude_cowork/redlining_csi/code_review
#   Rscript 04_pcp_fa_final_sf.R 3 0.080     # rank 3, eta 0.080: rule A choice (not used for the CSI)
#   Rscript 04_pcp_fa_final_sf.R 2 0.075     # rank 2, eta 0.075: best rank 2 (used for the CSI)
# The two arguments are required: <rank> then <eta>. Results go to output/ and figures/
# (create these folders first if they do not exist). Existing files with the same tag are overwritten.
# Needs the R packages: pcpr, psych, dplyr, readr, tibble, tidyr, ggplot2, GGally.
# =============================================================================
# What this script does (run once per solution)
#   1. Runs rank-based robust matrix completion (PCP) on the San Francisco
#      census-tract data for ONE chosen rank r and regularization parameter eta,
#      giving a low-rank matrix L and a sparse matrix S.
#   2. Saves diagnostics of the solution (rank of L, sparsity of S, fit) and the
#      list of cells flagged as outliers (non-zero entries of S).
#   3. Runs factor analysis (varimax rotation) on L. The number of factors is
#      chosen by the lowest EBIC among 1..rank(L); for the solutions used in the
#      study this equals the rank r.
#   4. Builds the CSI = scores of the first factor (MR1), with the sign set so
#      that higher values mean more severance, and rescaled to 0-1.
#   5. Saves the scores in the same layout used by the redlining pipeline, plus
#      the loadings, variance explained and the loadings figure.
#
# Usage:    Rscript 04_pcp_fa_final_sf.R <rank> <eta>
#           The two solutions of the study (rule A choice and best rank 2):
#             Rscript 04_pcp_fa_final_sf.R 3 0.080     # model's choice (not used for the CSI)
#             Rscript 04_pcp_fa_final_sf.R 2 0.075     # best rank 2 (used for the CSI)
#           The "tag" used in output file names is built from the arguments,
#           e.g. rank 2, eta 0.075 -> "eta075_r2".
#
# Inputs (read only):
#   <sfd>/community_severance_sf_081826__input_data.rds   19 variables x 578 tracts + GEOID20
#
# Outputs (<tag> as above), in output/ unless stated:
#   pcp_rrmc_<tag>_sf.rds                 full rrmc result (L, S, ...)
#   pcp_diagnostics_<tag>.csv             rank of L, sparsity of S, relative error, ...
#   sparse_outliers_<tag>.csv             cells with S != 0, ordered by |S|
#   fa_loadings_<tag>.csv                 factor loadings of the 19 variables
#   fa_variance_explained_<tag>.csv       variance explained by each factor
#   csi_scores_<tag>.csv                  GEOID20, MR1 (raw score), CSI (0-1), other factor scores
#   comm_sev_fa_scores_SF_<tag>.rds       scores in the layout used by the redlining pipeline
#   figures/raw_corr_<tag>.png, figures/L_corr_<tag>.png     correlation of raw data and of L
#   figures/fa_loadings_<tag>.png         factor loadings (diagnostic figure)
# =============================================================================
# No library() calls: every function is called as package::function so its origin is explicit.
# Make sure to update this.
setwd("/Users/martasymkowick/CommunitySeverance/code_MS/Finals/")
sfd <- "/Users/martasymkowick/CommunitySeverance/code_MS/Finals/CSI/Data Test/"   # frozen inputs (read only)

# ---- Settings from the command line -----------------------------------------
args    <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Usage: Rscript 04_pcp_fa_final_sf.R <rank> <eta>")
R_FIX   <- as.integer(args[1])
ETA_FIX <- as.numeric(args[2])
tag     <- sprintf("eta%03d_r%d", round(ETA_FIX * 1000), R_FIX)

# The 19 variables in a fixed order (the input file has a different column order),
# and the family of each one (13 road infrastructure, 3 road traffic activity, 3 pedestrian).
vars <- c("autom_netw_dens", "autom_inters_dens", "barrier_factor_osm", "barrier_factor_fhwa", "motorway_prox", "primary_prox",
          "secondary_prox", "trunk_prox", "interstate_highway_prox", "freeways_expressways_prox", "other_princ_arter_prox",
          "tertiary_prox", "residential_prox", "aadt_esri_point", "aadt_fhwa_segm", "traffic_co2_emis",
          "pedest_netw_dens", "street_no_autom_inters_dens", "NatWalkInd")
fam <- c(rep("Road infrastructure", 13), rep("Road traffic activity", 3), rep("Pedestrian infrastructure", 3))

# ---- 1. Data ----------------------------------------------------------------
d      <- readRDS(paste0(sfd, "community_severance_sf_081826__input_data.rds"))
geoids <- d$GEOID20
M      <- as.matrix(d[, vars])     # tracts x variables, columns reordered explicitly
LOD    <- rep(0, ncol(M))          # limit of detection per variable (0 = none)

# ---- 2. PCP: M = L (low rank) + S (sparse outliers) ---------------------------
pcp <- pcpr::rrmc(M, r = R_FIX, eta = ETA_FIX, LOD = LOD)
L <- pcp$L
S <- pcp$S
colnames(L) <- colnames(S) <- vars

# Diagnostics: rank of L, % of S entries equal to zero, relative reconstruction error, share of negative L values.
diagnostics <- tibble::tibble(
  eta = ETA_FIX, r = R_FIX, L_rank = qr(L, tol = 1e-4)$rank,
  S_sparsity_pct = 100 * mean(S == 0), S_nonzero = sum(S != 0),
  rel_err_full = norm(M - L - S, "F") / norm(M, "F"),
  L_prop_below0 = mean(L < 0), L_prop_below_neghalf = mean(L < -0.5))
print(as.data.frame(diagnostics))
readr::write_csv(diagnostics, paste0("output/pcp_diagnostics_", tag, ".csv"))
saveRDS(pcp, paste0("output/pcp_rrmc_", tag, "_sf.rds"))

# Cells flagged as outliers (S != 0): which tract, which variable, observed value and S value.
flagged <- which(S != 0, arr.ind = TRUE)    # matrix of (row, column) positions
readr::write_csv(
  tibble::tibble(GEOID20 = geoids[flagged[, 1]], variable = vars[flagged[, 2]], value = M[flagged], S = S[flagged]) |>
    dplyr::arrange(dplyr::desc(abs(S))),
  paste0("output/sparse_outliers_", tag, ".csv"))

# ---- 3. Correlation figures: raw data vs L ------------------------------------
plot_corr <- function(m, title) {
  GGally::ggcorr(as.data.frame(m), method = c("pairwise.complete.obs", "pearson"), label = TRUE, label_size = 3,
                 label_alpha = TRUE, hjust = 1, nbreaks = 10, limits = TRUE, size = 4, layout.exp = 5) +
    ggplot2::ggtitle(title)
}
ggplot2::ggsave(paste0("figures/raw_corr_", tag, ".png"), plot_corr(M, "Raw data: Pearson correlation"), width = 9, height = 4.6, dpi = 120)
ggplot2::ggsave(paste0("figures/L_corr_", tag, ".png"),
                plot_corr(L, sprintf("PCP RRMC (r=%d, eta=%.3f): L Pearson correlation", R_FIX, ETA_FIX)), width = 9, height = 4.6, dpi = 120)

# ---- 4. Factor analysis on L (varimax); number of factors by lowest EBIC among 1..rank(L)
n_obs  <- nrow(L)
L_rank <- qr(L, tol = 1e-4)$rank
fa_by_k <- lapply(1:L_rank, function(k) psych::fa(L, nfactors = k, n.obs = n_obs, rotate = "varimax", scores = "regression"))
ebic    <- sapply(fa_by_k, function(x) x$EBIC)
k_best  <- which.min(ebic)
cat("\nEBIC by #factors:", round(ebic, 2), " best =", k_best, "\n")
fa_model <- fa_by_k[[k_best]]
print(fa_model, digits = 2, sort = TRUE)

write.csv(fa_model$Vaccounted, paste0("output/fa_variance_explained_", tag, ".csv"))
loadings <- as.data.frame(unclass(fa_model$loadings))
loadings$Variable <- rownames(loadings)
loadings$family   <- fam[match(loadings$Variable, vars)]
scores <- as.data.frame(fa_model$scores)

# Sign convention: factor signs are arbitrary, so flip MR1 if needed to make it
# positive on the road variables (higher CSI = more severance). The loadings are
# flipped too, so the saved loadings agree with the saved scores.
if (mean(loadings$MR1[loadings$Variable %in% vars[1:16]]) < 0) {
  scores$MR1   <- -scores$MR1
  loadings$MR1 <- -loadings$MR1
  cat("MR1 sign flipped\n")
}
readr::write_csv(dplyr::select(loadings, Variable, family, dplyr::everything()), paste0("output/fa_loadings_", tag, ".csv"))

# ---- 5. CSI = first factor scores rescaled to 0-1 ------------------------------
rescale01 <- function(x) (x - min(x)) / (max(x) - min(x))
csi <- tibble::tibble(GEOID20 = geoids, MR1 = scores$MR1, CSI = rescale01(scores$MR1))
for (m in setdiff(names(scores), "MR1")) csi[[m]] <- scores[[m]]    # keep the other factor scores
readr::write_csv(csi, paste0("output/csi_scores_", tag, ".csv"))
# Layout used by the redlining pipeline: raw variables, factor scores, GEOID20, CSI (0-1) as MR1_norm.
saveRDS(cbind(as.data.frame(M), scores, GEOID20 = geoids, MR1_norm = csi$CSI),
        paste0("output/comm_sev_fa_scores_SF_", tag, ".rds"))

# ---- 6. Loadings figure (diagnostic): one panel per factor, coloured by variable family
loadings_long <- loadings |>
  dplyr::select(Variable, family, dplyr::starts_with("MR")) |>
  tidyr::pivot_longer(dplyr::starts_with("MR"), names_to = "factor", values_to = "loading") |>
  dplyr::mutate(Variable = factor(Variable, levels = rev(vars)))
ggplot2::ggsave(
  paste0("figures/fa_loadings_", tag, ".png"),
  ggplot2::ggplot(loadings_long, ggplot2::aes(loading, Variable, colour = family)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = loading, yend = Variable)) +
    ggplot2::geom_point(size = 2.5) + ggplot2::facet_wrap(~factor) + ggplot2::theme_minimal(base_size = 11) +
    ggplot2::labs(title = sprintf("FA loadings on L (rank %d, eta %.3f)", R_FIX, ETA_FIX)),
  width = 10, height = 5.5, dpi = 120)
