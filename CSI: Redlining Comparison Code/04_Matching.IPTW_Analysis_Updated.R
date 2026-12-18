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
# Update the directory to match your code.
setwd("/Users/")

# 1.  Downloads and prepares the data set. Adds the additional "Unlined" category.
#A) Downloads the data set for analysis. Stores the data as data as an additional safeguard (if also working with sensitivity analysis data).
main_folder <- "/Users/martasymkowick/Finals/"
generated.data.folder <- "CSI/Generated/"
final_sf_data <- readRDS(
  paste0(main_folder, generated.data.folder, "HOLC.CSI.1940Census_dta_us.rds")
)
data <- final_sf_data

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
xy   <- suppressWarnings(st_coordinates(st_centroid(st_transform(data, 26910))))  # metres
data$X <- xy[, 1]; data$Y <- xy[, 2]
data <- st_drop_geometry(data)
data[] <- lapply(data, function(x) if (inherits(x, "units")) drop_units(x) else x)
data$id <- as.character(seq_len(nrow(data)))

data$HOLC_grade <- factor(data$HOLC_grade, levels = c("A", "B", "C", "D", "no_lined"))

# "no_lined" = ungraded block groups denser than the median of graded ones.
# (Original code used Tot_Pop for this. Kept in a SEPARATE variable so the
# covariate population_density_1940 is not overwritten.)

data$dens_nolined <- as.numeric(data$population_density_1940)

median_graded     <- median(data$dens_nolined[!is.na(data$HOLC_grade)], na.rm = TRUE)

min_graded <- min(data$dens_nolined[!is.na(data$HOLC_grade)], na.rm = TRUE)

mean_graded <- mean(data$dens_nolined[!is.na(data$HOLC_grade)], na.rm = TRUE)

first_quartile_graded <- quantile(data$dens_nolined[!is.na(data$HOLC_grade)], probs = 0.25, na.rm = TRUE, names = FALSE)

# Change the population threshold value to adjust for different analyses. 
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
  
  ct <- lmtest::coeftest(
    fit, 
    vcov. = sandwich::vcovHC(fit, type = "HC3")
  )
  
  if (!"treatment" %in% rownames(ct)) {
    warning("Treatment coefficient could not be estimated.")
    
    # CHANGED: Return NA values instead of NULL
    return(list(
      est = NA_real_,
      se = NA_real_,
      df = NA_real_,
      p = NA_real_,
      n_clusters = NA
    ))
  }
  
  # REMOVED: if (is.na(r$df)) ...
  
  list(
    est = ct["treatment", 1],
    se = ct["treatment", 2],
    df = fit$df.residual,
    p = ct["treatment", 4],
    n_clusters = NA
  )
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
    n_t <- sum(md$treatment == 1); n_cu <- sum(md$treatment == 0)
    max_w <- max(md$weights[md$treatment == 0])
    message("  Matched treated: ", n_t, " | unique controls: ", n_cu, " | max control weight: ", round(max_w, 1))
    status <- data.frame(comparison = comp, treated_n = n_t0, control_n = n_c0,
                         out_of_support = out_support, matched_treated = n_t,
                         unique_controls = n_cu, max_control_weight = round(max_w, 2),
                         status = ifelse(n_t >= min_treated, "analysed",
                                         "insufficient overlap (too few matched)"))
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
    
    # If balance assessment fails, retain matching diagnostics
    # and proceed to the next comparison.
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
results      <- results %>% mutate(across(c(estimate, se, lo, hi, p, moran_I, moran_p), ~ round(.x, 10)))


print(as.data.frame(status_table), row.names = FALSE)
print(as.data.frame(results), row.names = FALSE)
write.csv(status_table, "status_table.csv", row.names = FALSE)
write.csv(results, "results_table.csv", row.names = FALSE)
