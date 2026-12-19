# Run after the standalone threshold sensitivity script.
# Uses saved CSVs only; does not rerun matching.

library(dplyr)
library(tidyr)
library(ggplot2)

plot_dir <- 'output_plots'
thresholds <- c('minimum','first_quartile','median')
threshold_labels <- c('Minimum','First quartile','Median')
comparisons <- paste(c('A','B','C','D'),'vs No-Lined')
stages <- c('Before Matching','After Matching')
covariates <- c('prop_non_white','prop_black','prop_foreign_born_white','prop_employed','prop_high_school','prop_homes_major_repairs','prop_homes_radios','people_per_unit','population_density_1940','median_home_value')
read_threshold <- function(suffix) {
  bind_rows(lapply(thresholds, function(th) {
    x <- read.csv(file.path(plot_dir,paste0('no_lined_',th,'_',suffix,'.csv')))
    x$threshold <- rep(th,nrow(x))
    x
  })) %>% mutate(threshold=factor(threshold,levels=thresholds,labels=threshold_labels),comparison=factor(comparison,levels=comparisons))
}
ps <- read_threshold('propensity_scores') %>% mutate(stage=factor(stage,levels=stages),treatment=factor(treatment,levels=c('Control','Treated')))
status <- read_threshold('matching_diagnostics')
balance <- read_threshold('covariate_balance')
base_theme <- theme_minimal(base_size=22) + theme(axis.text=element_text(size=19,colour='black'),axis.text.x=element_text(size=17),axis.title=element_text(size=24,colour='black'),strip.text=element_text(size=21,face='bold',colour='black'),legend.position='bottom',legend.text=element_text(size=20),legend.title=element_text(size=22),panel.spacing=grid::unit(0.7,'lines'))
# OVERLAP: threshold and stage nested across columns; comparisons down rows.
ps <- ps %>% mutate(stage=factor(stage,levels=stages,labels=c('Before','After')))
panels <- expand_grid(threshold=factor(threshold_labels,levels=threshold_labels),comparison=factor(comparisons,levels=comparisons),stage=factor(c('Before','After'),levels=c('Before','After')))
missing <- panels %>% anti_join(distinct(ps,threshold,comparison,stage),by=c('threshold','comparison','stage')) %>% mutate(label=as.character(ifelse(stage=='After','Matching\nunavailable','Scores\nunavailable')))
small <- status %>% filter(matched_treated>0,matched_treated<10) %>% mutate(stage=factor('After',levels=c('Before','After')),label=paste('Only',matched_treated,'matched'))
dens <- ps %>% group_by(threshold,comparison,stage,treatment) %>% filter(n()>=2) %>% ungroup()
single <- ps %>% group_by(threshold,comparison,stage,treatment) %>% filter(n()==1) %>% ungroup()
p <- ggplot(ps,aes(ps,fill=treatment,weight=weight)) +
  geom_density(data=dens,alpha=.4,bounds=c(0,1)) +
  geom_rug(data=single,aes(colour=treatment),sides='b',show.legend=FALSE) +
  geom_text(data=bind_rows(missing,small),aes(x=.5,y=Inf,label=label),inherit.aes=FALSE,vjust=1.3,size=5) +
  facet_grid(comparison~threshold+stage,scales='free_y',switch='y',drop=FALSE) +
  scale_x_continuous(limits=c(0,1),breaks=c(0,.5,1)) +
  scale_y_continuous(breaks=scales::breaks_pretty(n=3),expand=expansion(mult=c(0,.12))) +
  scale_fill_manual(values=c(Control='green',Treated='blue'),drop=FALSE) +
  scale_colour_manual(values=c(Control='green',Treated='blue')) +
  labs(x='Propensity Score',y='Density',fill='Group') + base_theme +
  theme(strip.text.y.left=element_text(angle=0),strip.placement='outside')
# Move Density between the comparison strips and the y-axis tick labels.
g <- ggplotGrob(p)
y <- which(g$layout$name == 'ylab-l')
st <- which(grepl('^strip-l', g$layout$name))
if (length(y) == 1 && length(st) > 0) {
  a <- g$layout$l[y]; b <- g$layout$l[st[1]]
  g$layout[y, c('l','r')] <- b
  g$layout[st, c('l','r')] <- a
  tmp <- g$widths[a]; g$widths[a] <- g$widths[b]; g$widths[b] <- tmp
}
ggsave(file.path(plot_dir,'no_lined_combined_sensitivity_overlap.png'),g,width=19,height=12,dpi=300,bg='white')
# LOVE: threshold rows, comparison columns; retain empty panels with explanations.
eligible <- status %>% filter(matched_treated>=10) %>% select(threshold,comparison)
bl <- balance %>% semi_join(eligible,by=c('threshold','comparison')) %>% pivot_longer(c(Before,After),names_to='stage',values_to='SMD') %>% filter(is.finite(SMD)) %>% mutate(variable=factor(variable,levels=rev(covariates)),stage=factor(stage,levels=c('Before','After'),labels=stages))
love_panels <- distinct(panels,threshold,comparison)
love_missing <- love_panels %>% anti_join(distinct(bl,threshold,comparison),by=c('threshold','comparison')) %>% mutate(variable=factor(covariates[5],levels=rev(covariates)),label='Balance\nunavailable')
# Use blank layer to preserve all comparison/threshold panels even if no balance exists.
love <- ggplot(bl,aes(SMD,variable,colour=stage)) +
  geom_blank(data=love_panels,aes(x=0,y=factor(covariates[1],levels=rev(covariates))),inherit.aes=FALSE) +
  geom_vline(xintercept=.1,linetype='dashed') + geom_vline(xintercept=.25,linetype='dotted') +
  geom_line(aes(group=stage),orientation='y',linewidth=.4,na.rm=TRUE) + geom_point(size=2.5,na.rm=TRUE) +
  geom_text(data=love_missing,aes(x=Inf,y=variable,label=label),inherit.aes=FALSE,hjust=1.1,size=5) +
  facet_grid(threshold~comparison,switch='y',drop=FALSE) +
  scale_x_continuous(limits=c(0,NA)) + scale_y_discrete(drop=FALSE) +
  scale_colour_manual(values=setNames(c('grey50','#0047AB'),stages),drop=FALSE) +
  labs(x='Absolute Standardized Mean Difference',y=NULL,colour=NULL) + base_theme +
  theme(strip.text.y.left=element_text(angle=0),strip.placement='outside')
ggsave(file.path(plot_dir,'no_lined_combined_sensitivity_love_plots.png'),love,width=19,height=13,dpi=300,bg='white')
grid::grid.newpage()
grid::grid.draw(g)
print(love)
