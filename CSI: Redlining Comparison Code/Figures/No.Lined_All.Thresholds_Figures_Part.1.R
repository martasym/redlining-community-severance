# Standalone No-Lined sensitivity analysis: matching diagnostics only

library(sf)
library(units)
library(dplyr)
library(ggplot2)
library(MatchIt)
library(cobalt)
library(tidyr)

# Select the RDS for the current analysis. No HOLC-overlap exclusions are performed.
# Alternatively replace file.choose() with your existing data_file path.
data_file <- paste0(main_folder, generated.data.folder, "HOLC.CSI.1940Census_dta_us_120626.rds")
# Alternatively: data_file <- file.choose()
plot_dir <- "output_plots"
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)
set.seed(2026)
min_treated <- 10
caliper <- 0.2
outcome <- 'Com_Severance_Index'
covariates <- c('prop_non_white', 'prop_black', 'prop_foreign_born_white',
 'prop_employed', 'prop_high_school', 'prop_homes_major_repairs',
 'prop_homes_radios', 'people_per_unit', 'population_density_1940', 'median_home_value')
controls <- c('A','B','C','D')
labels <- paste(controls, 'vs No-Lined')
stages <- c('Before Matching','After Matching')

data <- readRDS(data_file)
required <- c('HOLC_grade',outcome,covariates)
stopifnot(all(required %in% names(data)))
if (inherits(data, 'sf')) {
  xy <- suppressWarnings(st_coordinates(st_centroid(st_transform(data, 26910))))
  data$X <- xy[,1]; data$Y <- xy[,2]
  data <- st_drop_geometry(data)
}
stopifnot(all(c('X','Y') %in% names(data)))
data[] <- lapply(data, function(x) if (inherits(x,'units')) drop_units(x) else x)
data$id <- as.character(seq_len(nrow(data)))
data$HOLC_grade <- factor(data$HOLC_grade, levels=c(controls,'no_lined'))
# Reproduce original population-density classification; no overlap-based exclusions.
data$dens_nolined <- as.numeric(data$population_density_1940)
graded_density <- data$dens_nolined[data$HOLC_grade %in% controls]
thresholds <- c(
  minimum = min(graded_density, na.rm = TRUE),
  first_quartile = quantile(graded_density, .25, na.rm = TRUE, names = FALSE),
  median = median(graded_density, na.rm = TRUE),
  mean = mean(graded_density, na.rm = TRUE)
)
stopifnot(all(is.finite(thresholds)))
data_original <- data
print(thresholds)

run_pair <- function(control, data) {
  comp <- paste(control,'vs No-Lined')
  d <- data %>% filter(HOLC_grade %in% c(control,'no_lined')) %>%
    mutate(treatment=as.integer(HOLC_grade=='no_lined')) %>%
    select(all_of(c('id','treatment',outcome,covariates,'X','Y'))) %>% as.data.frame()
  d <- d[complete.cases(d),,drop=FALSE]; rownames(d) <- d$id
  nt <- sum(d$treatment==1); nc <- sum(d$treatment==0)
  status <- data.frame(comparison=comp, treated_n=nt, control_n=nc,
                       out_of_support=NA_integer_, matched_treated=0L, unique_controls=0L,
                       max_control_weight=NA_real_, # NEW
                       max_SMD_after=NA_real_, status='too few block groups')
  ps <- NULL; balance <- NULL
  if (min(nt,nc)<5) return(list(status=status,ps=ps,balance=balance))
  fml <- reformulate(covariates,response='treatment')
  fit <- glm(fml,data=d,family=binomial)
  d$ps <- fitted(fit)
  lo <- max(min(d$ps[d$treatment==1]),min(d$ps[d$treatment==0]))
  hi <- min(max(d$ps[d$treatment==1]),max(d$ps[d$treatment==0]))
  status$out_of_support <- sum(d$treatment==1 & (d$ps<lo | d$ps>hi))
  make_ps <- function(x,stage,w) data.frame(comparison=comp,stage=stage,
    ps=x$ps,treatment=ifelse(x$treatment==1,'Treated','Control'),weight=w)
  ps <- make_ps(d,stages[1],1)
  m <- tryCatch(matchit(fml,data=d,method='nearest',distance='glm',link='linear.logit',
    estimand='ATT',caliper=caliper,std.caliper=TRUE,replace=TRUE),
    error=function(e) {message(comp,': ',conditionMessage(e)); NULL})
  status$status <- 'matching failed'
  if (is.null(m)) return(list(status=status,ps=ps,balance=balance))
  md <- MatchIt::match.data(m)
  status$matched_treated <- sum(md$treatment==1)
  status$unique_controls <- sum(md$treatment==0)
  # NEW: Calculate maximum control weight
  if (status$unique_controls > 0) {
    status$max_control_weight <- max(
      md$weights[md$treatment == 0],
      na.rm = TRUE
    )
  }
  if (min(status$matched_treated,status$unique_controls)==0) return(list(status=status,ps=ps,balance=balance))
  ps <- bind_rows(ps,make_ps(md,stages[2],md$weights))
  status$status <- if (status$matched_treated>=min_treated) 'analysed' else 'insufficient overlap (too few matched)'
  bt <- tryCatch(cobalt::bal.tab(m,un=TRUE,abs=TRUE),error=function(e) {message(conditionMessage(e)); NULL})
  if (!is.null(bt)) {
    bd <- bt$Balance[rownames(bt$Balance) %in% covariates,,drop=FALSE]
    balance <- data.frame(comparison=comp,variable=rownames(bd),Before=abs(bd$Diff.Un),After=abs(bd$Diff.Adj))
    if (any(is.finite(balance$After))) status$max_SMD_after <- max(balance$After[is.finite(balance$After)])
  }
  list(status=status,ps=ps,balance=balance)
}

threshold_results <- list()
for (threshold_name in names(thresholds)) {
  cutoff <- thresholds[[threshold_name]]
  data <- data_original
  # Reset prior No-Lined assignments before applying each threshold.
  data$HOLC_grade[data$HOLC_grade %in% "no_lined"] <- NA
  idx <- is.na(data$HOLC_grade) & !is.na(data$dens_nolined) & data$dens_nolined > cutoff
  data$HOLC_grade[idx] <- "no_lined"
  set.seed(2026)
  message("Threshold: ", threshold_name, " (", cutoff, ")")
  print(table(data$HOLC_grade, useNA = "ifany"))
  out <- lapply(controls, run_pair, data = data)
  status <- bind_rows(lapply(out,`[[`,'status'))
  ps <- bind_rows(lapply(out,`[[`,'ps'))
  balance <- bind_rows(lapply(out,`[[`,'balance'))
  status$threshold <- threshold_name
  status$density_cutoff <- cutoff
  status$classified_no_lined <- sum(data$HOLC_grade == "no_lined", na.rm=TRUE)
  print(status)
  threshold_results[[threshold_name]] <- status
  write.csv(status,file.path(plot_dir,paste0('no_lined_', threshold_name, '_matching_diagnostics.csv')),row.names=FALSE)
  if (nrow(ps) == 0) ps <- data.frame(comparison=character(), stage=character(), ps=numeric(), treatment=character(), weight=numeric())
  if (nrow(balance) == 0) balance <- data.frame(comparison=character(), variable=character(), Before=numeric(), After=numeric())
  write.csv(ps,file.path(plot_dir,paste0('no_lined_', threshold_name, '_propensity_scores.csv')),row.names=FALSE)
  write.csv(balance,file.path(plot_dir,paste0('no_lined_', threshold_name, '_covariate_balance.csv')),row.names=FALSE)
  ps$comparison <- factor(ps$comparison,levels=labels)
  ps$stage <- factor(ps$stage,levels=stages)
  ps$treatment <- factor(ps$treatment,levels=c('Control','Treated'))
  missing_panels <- expand.grid(
    comparison = labels,
    stage = stages,
    stringsAsFactors = FALSE
  ) %>%
    anti_join(
      distinct(ps, comparison, stage),
      by = c("comparison", "stage")
    ) %>%
    mutate(
      comparison = factor(comparison, levels = labels),
      stage = factor(stage, levels = stages),
      label = as.character(ifelse(
        stage == stages[2],
        "Matching unavailable",
        "Propensity scores unavailable"
      ))
    )
  small <- status %>% filter(matched_treated>0,matched_treated<min_treated) %>%
    mutate(comparison=factor(comparison,levels=labels),stage=factor(stages[2],levels=stages),
      label=paste('Only',matched_treated,'matched treated'))
  # Density needs at least two observations per group. Flag singleton groups.
  single <- ps %>% group_by(comparison,stage,treatment) %>% filter(n()<2) %>% ungroup()
  ps_density <- ps %>% group_by(comparison,stage,treatment) %>% filter(n()>=2) %>% ungroup()
  p <- ggplot(ps,aes(ps,fill=treatment,weight=weight)) +
    geom_density(data=ps_density,alpha=.4,bounds=c(0,1)) +
    geom_rug(data=single,aes(colour=treatment),sides='b',inherit.aes=TRUE,show.legend=FALSE) +
    geom_text(data=bind_rows(missing_panels,small),aes(x=.5,y=Inf,label=label),inherit.aes=FALSE,vjust=1.5,size=6) +
    facet_grid(comparison~stage,scales='free_y',switch='y',drop=FALSE) +
    scale_x_continuous(limits=c(0,1),breaks=seq(0,1,.2)) +
    scale_y_continuous(breaks=scales::breaks_pretty(n=4),expand=expansion(mult=c(0,.1))) +
    scale_fill_manual(values=c(Control='green',Treated='blue'),drop=FALSE) +
    scale_colour_manual(values=c(Control='green',Treated='blue')) +
    labs(x='Propensity Score', y='Density', fill='Group') +
    theme_minimal(base_size=36) +
    theme(
      axis.text=element_text(size=30, colour='black'),
      axis.title=element_text(size=36, colour='black'),
      strip.text=element_text(size=36, face='bold', colour='black'),
      strip.text.y.left=element_text(size=32, angle=0),
      strip.placement='outside',
      legend.position='bottom',
      legend.text=element_text(size=30),
      legend.title=element_text(size=36),
      panel.spacing.x=grid::unit(2,'lines')
    )
  g <- ggplotGrob(p)
  y <- which(g$layout$name=='ylab-l'); s <- which(grepl('^strip-l',g$layout$name))
  if(length(y)==1 && length(s)>0) {
    a <- g$layout$l[y]; b <- g$layout$l[s[1]]
    g$layout[y,c('l','r')] <- b; g$layout[s,c('l','r')] <- a
    tmp <- g$widths[a]; g$widths[a] <- g$widths[b]; g$widths[b] <- tmp
  }
  ggsave(
    file.path(plot_dir, paste0('no_lined_', threshold_name, '_sensitivity_overlap.png')),
    g,
    width=14,
    height=11,
    dpi=300
  )
  grid::grid.newpage(); grid::grid.draw(g)

  eligible <- status$comparison[status$matched_treated>=min_treated]
  if (nrow(balance)>0 && any(balance$comparison %in% eligible)) {
    bl <- balance %>% filter(comparison %in% eligible) %>%
      pivot_longer(c(Before,After),names_to='stage',values_to='SMD') %>%
      mutate(comparison=factor(comparison,levels=labels),variable=factor(variable,levels=rev(covariates)),
        stage=factor(stage,levels=c('Before','After'),labels=stages))
    love <- ggplot(bl,aes(SMD,variable,colour=stage)) +
      geom_vline(xintercept=.1,linetype='dashed') + geom_vline(xintercept=.25,linetype='dotted') +
      geom_line(aes(group=stage),orientation='y',linewidth=.4,na.rm=TRUE) + geom_point(size=2.5,na.rm=TRUE) +
      facet_wrap(~comparison,nrow=1) + scale_x_continuous(limits=c(0,NA)) + scale_y_discrete(drop=FALSE) +
      scale_colour_manual(values=setNames(c('grey50','#0047AB'),stages)) +
      labs(x='Absolute Standardized Mean Difference',y=NULL,colour=NULL) + theme_minimal(base_size=18) +
      theme(axis.text=element_text(size=16,colour='black'),
            strip.text=element_text(face='bold',colour='black'),
            legend.position='bottom') +
      theme(axis.text=element_text(size=16,colour='black'),strip.text=element_text(face='bold',colour='black'),legend.position='bottom')
    ggsave(
      file.path(plot_dir, paste0('no_lined_', threshold_name, '_sensitivity_love_plots.png')),
      love,
      width=5 + 5 * dplyr::n_distinct(bl$comparison),
      height=8,
      dpi=300
    )
    print(love)
  } else message('No Love plot: no comparison with available balance met the minimum matching criterion.')
  message('Output folder: ',plot_dir)
}
data <- data_original
all_threshold_diagnostics <- bind_rows(threshold_results)
write.csv(all_threshold_diagnostics, file.path(plot_dir, "no_lined_all_thresholds_diagnostics.csv"), row.names=FALSE)
print(all_threshold_diagnostics)
