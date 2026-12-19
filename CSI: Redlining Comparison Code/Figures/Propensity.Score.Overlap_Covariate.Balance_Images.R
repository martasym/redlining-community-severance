# ==========================================================================
# HOLC grade and today's Community Severance Index (CSI), San Francisco
# Simple 7-step propensity score matching pipeline.
#   Step 1  propensity scores           Step 5  outcome regression (matched)
#   Step 2  overlap check               Step 6  spatial check + cautious SEs
#   Step 3  matching (with replacement) Step 7  IPTW (ATT) sensitivity analysis
#   Step 4  balance check
# NOTE: written without access to the data, so it is UNTESTED. Run ONE pair
# first (see the bottom of the script) and read every message and plot.
# ==========================================================================

# install.packages(c("MatchIt","cobalt","clubSandwich","sandwich","lmtest",
#                    "spdep","igraph","dplyr","ggplot2","sf","units"))
library(sf); library(units); library(dplyr); library(ggplot2)
library(MatchIt); library(cobalt)
library(clubSandwich); library(sandwich); library(lmtest)
library(spdep); library(igraph); library(splines); library(mgcv)

# ---- 0. SETTINGS (decide these BEFORE looking at any CSI results) --------
setwd("/Users/mkioumou@ad.brown.edu/Library/CloudStorage/Dropbox/makLab/MartaSymkowick/SFHOLCpaper")
data_file <- "HOLC.CSI.1940Census_dta_us_120626.rds"

data_file <- paste0(main_folder, generated.data.folder, "HOLC.CSI.1940Census_dta_us_120626.rds")
outcome     <- "Com_Severance_Index"
covariates  <- c("prop_non_white", "prop_black", "prop_foreign_born_white",
                 "prop_employed", "prop_high_school", "prop_homes_major_repairs",
                 "prop_homes_radios", "people_per_unit", "population_density_1940",
                 "median_home_value")
# polygon_col <- NULL      # <-- SET to the name of the HOLC polygon ID column, e.g. "holc_id"
polygon_col <- NULL      # <-- SET to the name of the HOLC polygon ID column, e.g. "holc_id"
caliper     <- 0.2       # in SD of the LOGIT propensity score
smd_target  <- 0.1       # balance target
smd_limit   <- 0.25      # outer limit
min_treated <- 10        # do not interpret a comparison with fewer matched treated units
plot_dir    <- "output_plots"
dir.create(plot_dir, showWarnings = FALSE)
set.seed(2026)

# ---- Data preparation ----------------------------------------------------
data <- readRDS(data_file)                                  # sf object
data_check <- readRDS( paste0(main_folder, generated.data.folder, "HOLC.CSI.1940Census_dta_us_121226.rds"))
xy   <- suppressWarnings(st_coordinates(st_centroid(st_transform(data, 26910))))  # metres
data$X <- xy[, 1]; data$Y <- xy[, 2]
data <- st_drop_geometry(data)
data[] <- lapply(data, function(x) if (inherits(x, "units")) drop_units(x) else x)
data$id <- as.character(seq_len(nrow(data)))

data$HOLC_grade <- factor(data$HOLC_grade, levels = c("A", "B", "C", "D", "no_lined"))

# "no_lined" = ungraded block groups denser than the median of graded ones.
# (Original code used Tot_Pop for this. Kept in a SEPARATE variable so the
# covariate population_density_1940 is not overwritten. CONFIRM this choice.)
data$dens_nolined <- as.numeric(data$population_density_1940)
median_graded     <- median(data$dens_nolined[!is.na(data$HOLC_grade)], na.rm = TRUE)
idx               <- is.na(data$HOLC_grade) & !is.na(data$dens_nolined) & data$dens_nolined > median_graded
data$HOLC_grade[idx] <- "no_lined"
print(table(data$HOLC_grade, useNA = "ifany"))

# ---- Helpers -------------------------------------------------------------
# Treatment coefficient with CR2 cluster-robust SE (small-sample corrected)
fit_cr2 <- function(fit, cluster) {
  i <- which(names(coef(fit)) == "treatment")
  
  tryCatch({
    ct <- as.data.frame(
      clubSandwich::coef_test(fit, vcov = "CR2", 
                              cluster = cluster,
                              test = "Satterthwaite")
    )
    
    list(est = unname(coef(fit)[i]),
         se = ct["treatment", "SE"],
         df = ct["treatment", "df_Satt"],
         p = ct["treatment", "p_Satt"],
         n_clusters = length(unique(cluster)))
    
  }, error = function(e) {
    message("CR2 ERROR: ", conditionMessage(e))
    
    list(est = unname(coef(fit)[i]),
         se = NA, df = NA, p = NA,
         n_clusters = length(unique(cluster)))
  })
}


# Methods Text:
#   To account for within-cluster correlation and a small number of clusters, we 
# computed bias-reduced linearization (CR2) cluster-robust standard errors and 
# derived p-values using Satterthwaite degrees-of-freedom approximations 
# (Bell & McCaffrey, 2002; Pustejovsky & Tipton, 2018). All cluster-robust 
# variance adjustments were estimated using the clubSandwich package in R 
# (Pustejovsky, 2024).
# 
# References:
#   
#   Bell, R. M., & McCaffrey, D. F. (2002). Bias reduction in standard errors 
# for linear regression with multi-stage samples. Survey Methodology, 28(2), 169–181.
# 
# Pustejovsky, J. E., & Tipton, E. (2018). Small-sample methods for 
# cluster-robust variance estimation and hypothesis testing in fixed effects models. 
# Journal of Business & Economic Statistics, 36(4), 672–683.
# 
# Tipton, E. (2015). Small sample adjustments for robust variance estimation with 
# meta-regression. Psychological Methods, 20(3), 375–393.
# 
# Imbens, G. W., & Kolesár, M. (2016). Robust standard errors in small samples: 
# Some practical advice. Review of Economics and Statistics, 98(4), 701–712.
# 
# Pustejovsky, J. (2024). clubSandwich: Cluster-Robust (Sandwich) Variance 
# Estimators with Small-Sample Corrections [R package version 0.7.1]. 

# Treatment coefficient with HC3 robust SE (no clustering)
## replaced following function

fit_hc3 <- function(fit) {
  ct <- lmtest::coeftest(fit, vcov. = sandwich::vcovHC(fit, type = "HC3"))
  list(est = ct["treatment", 1], se = ct["treatment", 2],
       df = fit$df.residual, p = ct["treatment", 4], n_clusters = NA)
}

mk_row <- function(comp, step, model, inference, r, adj = "", moran = c(NA, NA)) {
  tcrit <- if (is.na(r$df)) NA else qt(0.975, df = max(r$df, 1))
  data.frame(comparison = comp, step = step, model = model, inference = inference,
             estimate = r$est, se = r$se,
             lo = r$est - tcrit * r$se, hi = r$est + tcrit * r$se, p = r$p,
             n_clusters = r$n_clusters, adjusted_for = adj,
             moran_I = moran[1], moran_p = moran[2], stringsAsFactors = FALSE)
}

# Moran's I on residuals (k-nearest-neighbour weights, permutation p-value)
moran_resid <- function(res, xy, k = 4) {
  n <- length(res)
  if (n < 8) return(c(NA, NA))
  nb <- knn2nb(knearneigh(xy, k = min(k, n - 1)))
  mc <- moran.mc(res, nb2listw(nb, style = "W"), nsim = 999)
  c(unname(mc$statistic), mc$p.value)
}

# Clusters = connected groups of units linked by sharing a polygon OR a matched control
combined_clusters <- function(unit, match_cl, poly) {
  edges <- rbind(cbind(unit, paste0("m_", match_cl)), cbind(unit, paste0("p_", poly)))
  comp  <- components(graph_from_edgelist(edges, directed = FALSE))$membership
  unname(comp[unit])
}


# treated <- "D"; control <- "C"

# Initialize lists for combined figures
ps_plot_data <- list()
balance_plot_data <- list()
iptw_plot_data <- list()
iptw_balance_plot_data <- list()

# ---- The pipeline for ONE pair ------------------------------------------
run_pair <- function(treated, control) {
  comp <- paste0(treated, "_vs_", control)
  message("\n=== ", comp, " (treated = ", treated, ") ===")
  keep <- c("id", "treatment", outcome, covariates, "X", "Y", polygon_col)
  
  d <- data %>%
    filter(HOLC_grade %in% c(treated, control)) %>%
    mutate(treatment = as.integer(HOLC_grade == treated)) %>%
    select(all_of(keep)) %>% as.data.frame()
  d <- d[complete.cases(d), ]
  rownames(d) <- d$id
  n_t0 <- sum(d$treatment == 1); n_c0 <- sum(d$treatment == 0)
  if (n_t0 < 5 || n_c0 < 5)
    return(list(status = data.frame(comparison = comp, treated_n = n_t0, control_n = n_c0,
                                    status = "too few block groups"), models = NULL))
  
  # ---- STEP 1. Propensity scores ----
  fml_ps  <- reformulate(covariates, response = "treatment")
  ps_warn <- character()
  ps_fit  <- withCallingHandlers(
    glm(fml_ps, data = d, family = binomial),
    warning = function(w) { ps_warn <<- c(ps_warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  d$ps <- fitted(ps_fit)
  if (length(ps_warn)) message("  PS model warnings: ", paste(unique(ps_warn), collapse = " | "))
  message("  Largest |PS coefficient|: ", round(max(abs(coef(ps_fit)[-1]), na.rm = TRUE), 1),
          "  (very large values = near-separation)")
  
  # ---- STEP 2. Overlap ----
  lo <- max(min(d$ps[d$treatment == 1]), min(d$ps[d$treatment == 0]))
  hi <- min(max(d$ps[d$treatment == 1]), max(d$ps[d$treatment == 0]))
  out_support <- sum(d$treatment == 1 & (d$ps < lo | d$ps > hi))
  message("  Treated units outside common support: ", out_support, " of ", n_t0)
  
  # Store propensity scores before matching
  ps_plot_data[[paste0(comp, "_before")]] <<- data.frame(
    comparison = comp,
    stage = "Before matching",
    ps = d$ps,
    treatment = factor(d$treatment),
    weight = 1
  )
  
  p_ov <- ggplot(d, aes(ps, fill = factor(treatment))) +
    geom_histogram(position = "identity", alpha = 0.5, bins = 20) +
    labs(x = "Propensity score", fill = "Treated", title = paste("Overlap before matching:", comp))
  ggsave(file.path(plot_dir, paste0("overlap_before_", comp, ".png")), p_ov, width = 7, height = 4, dpi = 300)
  
  # ---- STEP 3. Matching: nearest neighbour, WITH replacement, logit caliper ----
  m.out <- tryCatch(
    matchit(fml_ps, data = d, method = "nearest", distance = "glm", link = "linear.logit",
            estimand = "ATT", caliper = caliper, std.caliper = TRUE, replace = TRUE),
    error = function(e) { message("  Matching failed: ", e$message); NULL })
  if (is.null(m.out))
    return(list(status = data.frame(comparison = comp, treated_n = n_t0, control_n = n_c0,
                                    out_of_support = out_support, status = "matching failed"), models = NULL))
  
  md <- match.data(m.out)
  
  # Store propensity scores after matching
  if (nrow(md) > 0) {
    ps_plot_data[[paste0(comp, "_after")]] <<- data.frame(
      comparison = comp,
      stage = "After matching",
      ps = md$ps,
      treatment = factor(md$treatment),
      weight = md$weights
    )
  }
  
  n_t <- sum(md$treatment == 1); n_cu <- sum(md$treatment == 0)
  max_w <- max(md$weights[md$treatment == 0])
  message("  Matched treated: ", n_t, " | unique controls: ", n_cu, " | max control weight: ", round(max_w, 1))
  status <- data.frame(comparison = comp, treated_n = n_t0, control_n = n_c0,
                       out_of_support = out_support, matched_treated = n_t,
                       unique_controls = n_cu, max_control_weight = round(max_w, 2),
                       status = ifelse(n_t >= min_treated, "analysed",
                                       "insufficient overlap (too few matched)"))
  
  # Store covariate balance for combined Love plots
  if (n_t > 0 && n_cu > 0) {
    
    tryCatch({
      
      bt_plot <- cobalt::bal.tab(
        m.out,
        un = TRUE,
        abs = TRUE
      )
      
      bd_plot <- bt_plot$Balance[
        rownames(bt_plot$Balance) %in% covariates,
        , drop = FALSE
      ]
      
      balance_plot_data[[comp]] <<- data.frame(
        comparison = comp,
        variable = rownames(bd_plot),
        Before = abs(bd_plot$Diff.Un),
        After = abs(bd_plot$Diff.Adj)
      )
      
    }, error = function(e) {
      message("Balance plot unavailable: ", comp)
    })
  }
  
  if (n_t < min_treated) return(list(status = status, models = NULL))
  
  # ---- STEP 4. Balance ----
  bt <- tryCatch(
    bal.tab(m.out, un = TRUE, abs = TRUE,
            thresholds = c(m = smd_target), v.threshold = 2),
    error = function(e) {
      message("  Balance assessment failed: ", e$message)
      NULL
    }
  )
  
  if (is.null(bt)) {
    status$status <- "balance assessment failed"
    status$max_SMD_after <- NA_real_
    return(list(status = status, models = NULL))
  }
  bdf <- bt$Balance[rownames(bt$Balance) %in% covariates, , drop = FALSE]
  write.csv(bdf, file.path(plot_dir, paste0("balance_", comp, ".csv")))
  lp <- love.plot(m.out, abs = TRUE, thresholds = c(m = smd_target), var.order = "unadjusted",
                  line = TRUE, title = paste("Balance:", comp)) +
    geom_vline(xintercept = smd_limit, linetype = "dotted")
  ggsave(file.path(plot_dir, paste0("love_", comp, ".png")), lp, width = 7, height = 5, dpi = 300)
  ggsave(file.path(plot_dir, paste0("overlap_after_", comp, ".png")),
         bal.plot(m.out, var.name = "distance", which = "both", type = "histogram"),
         width = 7, height = 4, dpi = 300)
  status$max_SMD_after <- round(max(bdf$Diff.Adj, na.rm = TRUE), 3)
  message("  Largest SMD after matching: ", status$max_SMD_after,
          "  (target ", smd_target, ", limit ", smd_limit, ")")
  
  # ---- STEP 5. Outcome regression on matched data ----
  # Cluster = the matched control (a reused control links all of its treated units).
  mm <- m.out$match.matrix
  ctrl_of <- setNames(as.character(mm[, 1]), rownames(mm))
  md$match_cluster <- ifelse(md$treatment == 1, ctrl_of[rownames(md)], rownames(md))
  
  # Adjust for logit(PS) + the 2 most imbalanced covariates (1 if fewer than 20 matched treated)
  n_adj <- ifelse(n_t < 20, 1, 2)
  bad   <- rownames(bdf)[order(-bdf$Diff.Adj)]
  adj   <- head(bad[bdf[bad, "Diff.Adj"] > smd_target], n_adj)
  # md$distance is the LOGIT propensity score (because link = "linear.logit")
  
  f_un  <- lm(reformulate("treatment", outcome), data = md, weights = weights)
  f_adj <- lm(reformulate(c("treatment", "distance", adj), outcome), data = md, weights = weights)
  
  sm_basis <- smoothCon(s(X, Y, k = 5), data = md, absorb.cons = TRUE)[[1]]$X
  colnames(sm_basis) <- paste0("tps_", seq_len(ncol(sm_basis)))
  md_tps <- cbind(md, sm_basis)
  
  f_spc1 <- lm(reformulate(c("treatment", "distance", adj, colnames(sm_basis)), outcome), data = md_tps, weights = weights)
  
  rows <- list(
    mk_row(comp, 5, "Matched, unadjusted",       "CR2, clustered on matched control", fit_cr2(f_un, md$match_cluster)),
    mk_row(comp, 5, "Matched + logit PS + covs", "CR2, clustered on matched control", fit_cr2(f_adj, md$match_cluster),
           adj = paste(c("logit_ps", adj), collapse = "; ")),
    mk_row(comp, 5, "Matched + logit PS + covs + 5k", "CR2, clustered on matched control", fit_cr2(f_spc1, md$match_cluster),
           adj = paste(c("logit_ps", adj), collapse = "; "))
  )
  
  # ---- STEP 6. Spatial check and cautious standard errors ----
  mor <- moran_resid(residuals(f_adj), md[, c("X", "Y")])
  message("  Moran's I of residuals (f_adj): ", round(mor[1], 3), " (p = ", round(mor[2], 3), ")")
  rows[[2]][, c("moran_I", "moran_p")] <- mor
  
  mor_spc <- moran_resid(residuals(f_spc1), md[, c("X", "Y")])
  message("  Moran's I of residuals (f_spc1): ", round(mor_spc[1], 3), " (p = ", round(mor_spc[2], 3), ")")
  rows[[3]][, c("moran_I", "moran_p")] <- mor_spc
  
  if (!is.null(polygon_col)) {
    poly <- md[[polygon_col]]
    rows[[length(rows) + 1]] <- mk_row(comp, 6, "Matched + logit PS + covs", "CR2, clustered on HOLC polygon",
                                       fit_cr2(f_adj, poly), adj = rows[[2]]$adjusted_for)
    comb <- combined_clusters(rownames(md), md$match_cluster, poly)
    rows[[length(rows) + 1]] <- mk_row(comp, 6, "Matched + logit PS + covs", "CR2, clusters linked by polygon or match",
                                       fit_cr2(f_adj, comb), adj = rows[[2]]$adjusted_for)
    message("  Clusters: matched control = ", length(unique(md$match_cluster)),
            ", polygon = ", length(unique(poly)), ", linked = ", length(unique(comb)))
  } else message("  polygon_col not set: polygon-level SEs skipped (set it in the settings).")
  
  # ---- STEP 7. IPTW for the ATT (same population as the matching) ----
  d$w <- ifelse(d$treatment == 1, 1, d$ps / (1 - d$ps))       # treated = 1, controls = odds
  q   <- quantile(d$w[d$treatment == 0], c(0.02, 0.98))
  d$w_trunc <- ifelse(d$treatment == 1, 1, pmin(pmax(d$w, q[1]), q[2]))
  
  # Calculate covariate balance before and after IPTW
  bt_iptw <- cobalt::bal.tab(
    fml_ps,
    data = d,
    weights = d$w_trunc,
    estimand = "ATT",
    s.d.denom = "treated",
    un = TRUE,
    abs = TRUE,
    thresholds = c(m = 0.10)
  )
  
  # Extract covariate SMDs
  bd_iptw <- bt_iptw$Balance[
    rownames(bt_iptw$Balance) %in% covariates,
    ,
    drop = FALSE
  ]
  
  # Store SMDs for combined IPTW Love plots
  iptw_balance_plot_data[[comp]] <<- data.frame(
    comparison = comp,
    variable = rownames(bd_iptw),
    Before = abs(bd_iptw$Diff.Un),
    After = abs(bd_iptw$Diff.Adj)
  )
  
  # Save individual IPTW balance table
  write.csv(
    bd_iptw,
    file.path(
      plot_dir,
      paste0("IPTW_balance_", comp, ".csv")
    )
  )
  
  # Report maximum SMD after weighting
  message(
    "  Largest SMD after truncated IPTW: ",
    round(max(abs(bd_iptw$Diff.Adj), na.rm = TRUE), 3)
  )
  
  # Store untruncated IPTW weights
  iptw_plot_data[[paste0(comp, "_untruncated")]] <<- data.frame(
    comparison = comp,
    stage = "Untruncated",
    IPTW = d$w,
    treatment = d$treatment
  )
  
  # Store truncated IPTW weights
  iptw_plot_data[[paste0(comp, "_truncated")]] <<- data.frame(
    comparison = comp,
    stage = "Truncated",
    IPTW = d$w_trunc,
    treatment = d$treatment
  )
  
  ess_c <- function(w) sum(w)^2 / sum(w^2)
  message("  IPTW control effective sample size: ", round(ess_c(d$w_trunc[d$treatment == 0]), 1),
          " of ", n_c0, " (truncated weights)")
  for (wv in c("w", "w_trunc")) {
    lab <- ifelse(wv == "w", "IPTW-ATT, untruncated", "IPTW-ATT, truncated 2/98")
    fw  <- lm(reformulate("treatment", outcome), data = d, weights = d[[wv]])
    rows[[length(rows) + 1]] <- mk_row(comp, 7, lab, "HC3 robust", fit_hc3(fw))
    if (!is.null(polygon_col))
      rows[[length(rows) + 1]] <- mk_row(comp, 7, lab, "CR2, clustered on HOLC polygon",
                                         fit_cr2(fw, d[[polygon_col]]))
  }
  list(status = status, models = bind_rows(rows))
}

# ---- Run: all pairs, higher grade = treated ------------------------------
# For "no_lined" confirm which side counts as treated in your paper.
grades <- c("A", "B", "C", "D", "no_lined")
## MGS flipped the order of the grades to make the treated the higher grade.
pairs  <- lapply(combn(grades, 2, simplify = FALSE), rev)     # c(higher, lower)

# TIP: first test a single pair, e.g.  test <- run_pair("C", "D"); test$models
out <- lapply(pairs, function(p) run_pair(treated = p[1], control = p[2]))

status_table <- bind_rows(lapply(out, `[[`, "status"))
results      <- bind_rows(lapply(out, `[[`, "models"))
results      <- results %>% mutate(across(c(estimate, se, lo, hi, p, moran_I, moran_p), ~ round(.x, 3)))

print(as.data.frame(status_table), row.names = FALSE)
print(as.data.frame(results), row.names = FALSE)
write.csv(status_table, "status_table.csv", row.names = FALSE)
write.csv(results, "results_table.csv", row.names = FALSE)

# ==========================================================================
# COMBINED FIGURE 1: PROPENSITY SCORE OVERLAP
# ==========================================================================

# Establish the order of comparisons
comparison_order <- vapply(
  pairs,
  function(p) paste0(p[1], "_vs_", p[2]),
  character(1)
)

# Display comparisons as Control vs Treated
comparison_labels <- vapply(
  pairs,
  function(p) paste0(p[2], " vs ", p[1]),
  character(1)
)

comparison_labels <- gsub(
  "no_lined", "No-Lined", comparison_labels
)

# Combine propensity score data across all comparisons
ps_combined <- bind_rows(ps_plot_data)

# Set comparison order and labels
ps_combined$comparison <- factor(
  ps_combined$comparison,
  levels = comparison_order,
  labels = comparison_labels
)

# Set column order and capitalization
ps_combined$stage <- factor(
  ps_combined$stage,
  levels = c("Before matching", "After matching"),
  labels = c("Before Matching", "After Matching")
)

# Set treatment labels
ps_combined$treatment <- factor(
  ps_combined$treatment,
  levels = c("0", "1"),
  labels = c("Control", "Treated")
)

# Create combined propensity score overlap figure
combined_overlap <- ggplot(
  ps_combined,
  aes(x = ps, fill = treatment, weight = weight)
) +
  
  # Overlapping density curves
  geom_density(
    alpha = 0.4,
    bounds = c(0, 1)
  ) +
  
  # One row per comparison, one column per matching stage
  facet_grid(
    comparison ~ stage,
    scales = "free_y",
    switch = "y",
    drop = FALSE
  ) +
  
  # Consistent propensity score axes from 0 to 1
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.2),
    expand = expansion(mult = 0.03)
  ) +
  
  # Numerical density axis labels
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 4),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  # Control and treatment colors
  scale_fill_manual(
    values = c(
      "Control" = "green",
      "Treated" = "blue"
    ),
    drop = FALSE
  ) +
  
  # Axis and legend titles
  labs(
    x = "Propensity Score",
    y = "Density",
    fill = "Group"
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    # Numerical axis labels
    axis.text.x = element_text(size = 16, colour = "black"),
    axis.text.y = element_text(size = 16, colour = "black"),
    
    # Axis titles
    axis.title = element_text(size = 18, colour = "black"),
    
    # Before Matching and After Matching headings
    strip.text.x = element_text(
      size = 18,
      colour = "black",
      face = "bold"
    ),
    
    # Comparison labels on the left
    strip.text.y.left = element_text(
      angle = 0,
      size = 18,
      colour = "black",
      face = "bold"
    ),
    
    strip.placement = "outside",
    strip.placement.y = "outside",
    
    # Legend
    legend.title = element_text(size = 18, colour = "black"),
    legend.text = element_text(size = 16, colour = "black"),
    legend.position = "bottom",
    
    # Spacing between panels
    panel.spacing.x = grid::unit(2, "lines"),
    panel.spacing.y = grid::unit(1, "lines")
  )

# Move Density axis title inside the comparison labels
combined_overlap_grob <- ggplotGrob(combined_overlap)

# Identify the y-axis title and comparison labels
y_title <- which(combined_overlap_grob$layout$name == "ylab-l")
y_strips <- which(grepl("^strip-l", combined_overlap_grob$layout$name))

# Identify their current columns
title_col <- combined_overlap_grob$layout$l[y_title]
strip_col <- combined_overlap_grob$layout$l[y_strips[1]]

# Swap their positions
combined_overlap_grob$layout[y_title, c("l", "r")] <- strip_col
combined_overlap_grob$layout[y_strips, c("l", "r")] <- title_col

# Swap their column widths
title_width <- combined_overlap_grob$widths[title_col]
combined_overlap_grob$widths[title_col] <- 
  combined_overlap_grob$widths[strip_col]
combined_overlap_grob$widths[strip_col] <- title_width

# Save combined figure
ggsave(
  file.path(plot_dir, "combined_propensity_overlap.png"),
  combined_overlap_grob,
  width = 11,
  height = 15,
  dpi = 300
)

# Display combined figure
grid::grid.newpage()
grid::grid.draw(combined_overlap_grob)

# ==========================================================================
# COMBINED FIGURE 2: LOVE PLOTS
# ==========================================================================

# Combine balance data and exclude two comparisons
balance_combined <- bind_rows(balance_plot_data) %>%
  filter(!comparison %in% c(
    "no_lined_vs_A",
    "no_lined_vs_B"
  ))

# Set comparison order and labels
balance_combined$comparison <- factor(
  balance_combined$comparison,
  levels = comparison_order,
  labels = comparison_labels
)

# Convert to long format
balance_long <- tidyr::pivot_longer(
  balance_combined,
  cols = c(Before, After),
  names_to = "stage",
  values_to = "SMD"
)

# Set matching stage labels
balance_long$stage <- factor(
  balance_long$stage,
  levels = c("Before", "After"),
  labels = c("Before Matching", "After Matching")
)

# Maintain consistent covariate order
balance_long$variable <- factor(
  balance_long$variable,
  levels = rev(covariates)
)

# Create combined Love plots
combined_love <- ggplot(
  balance_long,
  aes(x = SMD, y = variable, colour = stage)
) +
  
  # Reference line at SMD = 0.10
  geom_vline(
    xintercept = 0.10,
    linetype = "dashed",
    colour = "black"
  ) +
  
  # Reference line at SMD = 0.25
  geom_vline(
    xintercept = 0.25,
    linetype = "dotted",
    colour = "black"
  ) +
  
  # Connect covariate balance points
  geom_line(
    aes(group = stage),
    orientation = "y",
    linewidth = 0.4,
    na.rm = TRUE
  ) +
  
  geom_point(
    size = 2.5,
    na.rm = TRUE
  ) +
  
  # Two columns and five rows
  facet_wrap(
    ~comparison,
    ncol = 2,
    scales = "fixed",
    drop = TRUE
  ) +
  
  # Consistent SMD axes
  scale_x_continuous(
    limits = c(0, NA)
  ) +
  
  # Consistent covariate labels
  scale_y_discrete(
    drop = FALSE
  ) +
  
  # Before and after matching colors
  scale_colour_manual(
    values = c(
      "Before Matching" = "grey50",
      "After Matching" = "#0047AB"
    )
  ) +
  
  labs(
    x = "Absolute Standardized Mean Difference",
    y = NULL,
    colour = NULL
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    # Covariate labels
    axis.text.y = element_text(size = 16, colour = "black"),
    
    # Numerical SMD axis labels
    axis.text.x = element_text(size = 16, colour = "black"),
    
    # Axis titles
    axis.title = element_text(size = 18, colour = "black"),
    
    # Comparison headings
    strip.text = element_text(
      size = 18,
      colour = "black",
      face = "bold"
    ),
    
    # Legend
    legend.title = element_text(size = 18, colour = "black"),
    legend.text = element_text(size = 16, colour = "black"),
    legend.position = "bottom",
    
    # Spacing between panels
    panel.spacing = grid::unit(1.5, "lines")
  )

# Save combined Love plots
ggsave(
  file.path(plot_dir, "combined_love_plots.png"),
  combined_love,
  width = 14,
  height = 14.4,
  dpi = 300
)

# Display combined Love plots
print(combined_love)

# ==========================================================================
# COMBINED FIGURE 3: IPTW WEIGHT DISTRIBUTIONS
# ==========================================================================

library(patchwork)

# Combine IPTW data across comparisons
iptw_combined <- bind_rows(iptw_plot_data)

# Set comparison order and labels
iptw_combined$comparison <- factor(
  iptw_combined$comparison,
  levels = comparison_order,
  labels = comparison_labels
)

# Identify comparisons with available IPTW weights
iptw_comparisons <- levels(
  droplevels(iptw_combined$comparison)
)

# Initialize list for individual histograms
iptw_plots <- list()

for (comp in iptw_comparisons) {
  
  # Untruncated IPTW histogram
  p1 <- ggplot(
    subset(
      iptw_combined,
      comparison == comp & stage == "Untruncated"
    ),
    aes(x = IPTW)
  ) +
    geom_histogram(
      bins = 30,
      fill = "salmon",
      colour = "black"
    ) +
    labs(
      x = "IPTW",
      y = "Count"
    ) +
    theme_minimal(base_size = 18) +
    theme(
      axis.text.x = element_text(
        size = 16, colour = "black"
      ),
      axis.text.y = element_text(
        size = 12, colour = "black"
      ),
      axis.title = element_text(
        size = 18, colour = "black"
      )
    )
  
  # Truncated IPTW histogram
  p2 <- ggplot(
    subset(
      iptw_combined,
      comparison == comp & stage == "Truncated"
    ),
    aes(x = IPTW)
  ) +
    geom_histogram(
      bins = 30,
      fill = "lightblue",
      colour = "black"
    ) +
    labs(
      x = "IPTW",
      y = "Count"
    ) +
    theme_minimal(base_size = 18) +
    theme(
      axis.text.x = element_text(
        size = 16, colour = "black"
      ),
      axis.text.y = element_text(
        size = 12, colour = "black"
      ),
      axis.title = element_text(
        size = 18, colour = "black"
      )
    )
  
  # Store both histograms
  iptw_plots <- c(iptw_plots, list(p1, p2))
}

# Create text labels for rows and columns
make_label <- function(label) {
  patchwork::wrap_elements(
    full = grid::textGrob(
      label,
      gp = grid::gpar(
        fontsize = 18,
        fontface = "bold",
        col = "black"
      )
    )
  )
}

# Create column headings
labelled_plots <- list(
  plot_spacer(),
  make_label("Untruncated IPTW"),
  make_label("Truncated IPTW")
)

# Add comparison labels and corresponding histograms
for (i in seq_along(iptw_comparisons)) {
  
  labelled_plots <- c(
    labelled_plots,
    list(
      make_label(iptw_comparisons[i]),
      iptw_plots[[2 * i - 1]],
      iptw_plots[[2 * i]]
    )
  )
}

# Arrange combined figure
combined_iptw <- wrap_plots(
  labelled_plots,
  ncol = 3,
  widths = c(0.65, 1, 1),
  heights = c(
    0.25,
    rep(1, length(iptw_comparisons))
  )
)

# Save combined figure
ggsave(
  file.path(plot_dir, "combined_IPTW_histograms.png"),
  combined_iptw,
  width = 11,
  height = 15,
  dpi = 300
)

# Display combined figure
print(combined_iptw)


# ==========================================================================
# COMBINED FIGURE 4: IPTW COVARIATE BALANCE (LOVE PLOTS)
# ==========================================================================

# Combine IPTW balance data across comparisons
iptw_balance_combined <- bind_rows(iptw_balance_plot_data)

# Set comparison order and labels
iptw_balance_combined$comparison <- factor(
  iptw_balance_combined$comparison,
  levels = comparison_order,
  labels = comparison_labels
)

# Convert data to long format
iptw_balance_long <- tidyr::pivot_longer(
  iptw_balance_combined,
  cols = c(Before, After),
  names_to = "stage",
  values_to = "SMD"
)

# Set stage labels and order
iptw_balance_long$stage <- factor(
  iptw_balance_long$stage,
  levels = c("Before", "After"),
  labels = c("Before Weighting", "After Weighting")
)

# Set covariate order
iptw_balance_long$variable <- factor(
  iptw_balance_long$variable,
  levels = rev(covariates)
)

# Create combined IPTW Love plots
combined_iptw_love <- ggplot(
  iptw_balance_long,
  aes(x = SMD, y = variable, colour = stage)
) +

  # SMD balance target
  geom_vline(
    xintercept = 0.10,
    linetype = "dashed",
    colour = "black"
  ) +

  # SMD balance threshold
  geom_vline(
    xintercept = 0.25,
    linetype = "dotted",
    colour = "black"
  ) +

  # Connect covariate SMDs within each stage
  geom_line(
    aes(group = stage),
    orientation = "y",
    linewidth = 0.6,
    na.rm = TRUE
  ) +

  # Plot covariate SMDs
  geom_point(
    size = 3.5,
    na.rm = TRUE
  ) +

  # Arrange comparisons in two columns
  facet_wrap(
    ~ comparison,
    ncol = 2,
    scales = "fixed",
    drop = TRUE
  ) +

  # Standardize axis scales
  scale_x_continuous(
    limits = c(0, NA)
  ) +

  scale_y_discrete(
    drop = FALSE
  ) +

  # Set colours
  scale_colour_manual(
    values = c(
      "Before Weighting" = "grey50",
      "After Weighting" = "#0047AB"
    )
  ) +

  # Axis and legend labels
  labs(
    x = "Absolute Standardized Mean Difference",
    y = NULL,
    colour = NULL
  ) +

  theme_minimal(base_size = 18) +

  theme(
    axis.text.y = element_text(
      size = 16,
      colour = "black"
    ),
    axis.text.x = element_text(
      size = 16,
      colour = "black"
    ),
    axis.title = element_text(
      size = 18,
      colour = "black"
    ),
    strip.text = element_text(
      size = 18,
      colour = "black",
      face = "bold"
    ),
    legend.text = element_text(
      size = 16,
      colour = "black"
    ),
    legend.position = "bottom",
    panel.spacing = grid::unit(1.5, "lines")
  )

# Save combined IPTW Love plots
ggsave(
  file.path(plot_dir, "combined_IPTW_love_plots.png"),
  combined_iptw_love,
  width = 14,
  height = 14.4,
  dpi = 300
)

# Display combined figure
print(combined_iptw_love)

# Save combined IPTW covariate balance data
write.csv(
  iptw_balance_combined,
  file.path(plot_dir, "combined_IPTW_balance.csv"),
  row.names = FALSE
)

# ==========================================================================
# IPTW DIAGNOSTIC SUMMARY TABLE
# ==========================================================================

# 1. Propensity score overlap diagnostics
iptw_overlap_summary <- status_table %>%
  select(comparison, treated_n, control_n, out_of_support) %>%
  mutate(
    percent_out_of_support = round(
      100 * out_of_support / treated_n, 1
    ),
    comparison = factor(
      comparison,
      levels = comparison_order,
      labels = comparison_labels
    )
  )

# 2. Covariate balance diagnostics after truncated IPTW
iptw_smd_summary <- iptw_balance_combined %>%
  group_by(comparison) %>%
  summarise(
    max_SMD_after = round(max(After, na.rm = TRUE), 3),
    n_SMD_above_010 = sum(After > 0.10, na.rm = TRUE),
    n_SMD_above_025 = sum(After > 0.25, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Control effective sample size and maximum weights
iptw_weight_summary <- bind_rows(iptw_plot_data) %>%
  filter(treatment == 0) %>%
  group_by(comparison, stage) %>%
  summarise(
    ESS = round(sum(IPTW)^2 / sum(IPTW^2), 1),
    max_weight = round(max(IPTW), 3),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = stage,
    values_from = c(ESS, max_weight)
  ) %>%
  mutate(
    comparison = factor(
      comparison,
      levels = comparison_order,
      labels = comparison_labels
    )
  )

# 4. Combine all IPTW diagnostics
IPTW_status_table <- iptw_smd_summary %>%
  left_join(iptw_overlap_summary, by = "comparison") %>%
  left_join(iptw_weight_summary, by = "comparison") %>%
  select(
    comparison,
    treated_n,
    control_n,
    out_of_support,
    percent_out_of_support,
    ESS_Untruncated,
    ESS_Truncated,
    max_weight_Untruncated,
    max_weight_Truncated,
    max_SMD_after,
    n_SMD_above_010,
    n_SMD_above_025
  ) %>%
  arrange(comparison)

# 5. Print and save the diagnostic table
print(as.data.frame(IPTW_status_table), row.names = FALSE)

View(IPTW_status_table)

write.csv(
  IPTW_status_table,
  file.path(plot_dir, "IPTW_status_table.csv"),
  row.names = FALSE
)

unlined_overlap <- data %>%
  filter(
    HOLC_grade == "no_lined",
    percent_HOLC_overlap > 0
  )

nrow(unlined_overlap)


data_unlined_sensitivity <- data %>%
  filter(!GEOID20 %in% unlined_overlap$GEOID20)

# Confirm 24 block groups were removed
nrow(data) - nrow(data_unlined_sensitivity)

# Compare category counts
table(data$HOLC_grade)
table(data_unlined_sensitivity$HOLC_grade)

# Confirm remaining No-Lined block groups have zero overlap
data_unlined_sensitivity %>%
  filter(HOLC_grade == "no_lined") %>%
  summarise(max_overlap = max(percent_HOLC_overlap))


############################
#Summary Statistics

data$population_density_1940 <- data$population_density_1940*1000000
# selects grade to create summary stats
grade1 <- "no_lined"

# Filter dataset to include only the two grades being compared
subset_data <- data %>%
  filter(HOLC_grade %in% c(grade1))

# Calculate summary statistics
summary_stats <- subset_data %>%
  # run this for summary_stats for all of the block groups
  #summary_stats <- data %>%
  
  # Remove spatial geometry
  st_drop_geometry() %>%
  
  # Keep only variables of interest
  select(all_of(variables)) %>%
  
  # Convert from wide to long format
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  
  # Calculate statistics for each variable
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Mean = mean(Value, na.rm = TRUE),
    `Std. Dev.` = sd(Value, na.rm = TRUE),
    Min = min(Value, na.rm = TRUE),
    `Pctl. 25` = quantile(Value, 0.25, na.rm = TRUE),
    `Pctl. 75` = quantile(Value, 0.75, na.rm = TRUE),
    Max = max(Value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  
  # Keep variables in the same order specified above
  mutate(
    Variable = factor(Variable, levels = variables)
  ) %>%
  arrange(Variable)

# View table
summary_stats

# View table without scientific notation
options(scipen = 999)
options(pillar.sigfig = 10)

summary_stats %>%
  mutate(across(
    where(is.numeric),
    ~ format(.x, scientific = FALSE, trim = TRUE, digits = 10)
  )) %>%
  print(n = Inf, width = Inf)

