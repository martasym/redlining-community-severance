# Redlining Analysis: R Software and Package Citations

This document contains a list of the external R packages present in the redlining analysis scripts. Analysis involving these packages included historical census preparation, spatial interpolation, HOLC grade assignment, propensity score matching, outcome regression, sensitivity analyses, and visualization.

For information regarding packages used to create the CSI, see CSI_package_citations.md.  

## R Statistical Software

R version 4.4.1 (2024-06-14)

R Core Team (2024). _R: A Language and Environment for Statistical
Computing_. R Foundation for Statistical Computing, Vienna, Austria.
<https://www.R-project.org/>.

## R Package Citations

### clubSandwich

Installed version: 0.7.0

Pustejovsky JE (2026). _clubSandwich: Cluster-Robust (Sandwich)
Variance Estimators with Small-Sample Corrections_. R package version
0.7.0, <https://CRAN.R-project.org/package=clubSandwich>.

### cobalt

Installed version: 4.6.2

Greifer N (2026). _cobalt: Covariate Balance Tables and Plots_. R
package version 4.6.2, <https://CRAN.R-project.org/package=cobalt>.

### dplyr

Installed version: 1.2.1

Wickham H, François R, Henry L, Müller K, Vaughan D (2026). _dplyr: A
Grammar of Data Manipulation_. R package version 1.2.1,
<https://CRAN.R-project.org/package=dplyr>.

### ggplot2

Installed version: 4.0.3

Wickham H (2016). _ggplot2: Elegant Graphics for Data Analysis_.
Springer-Verlag New York. ISBN 978-3-319-24277-4,
<https://ggplot2.tidyverse.org>.

### igraph

Installed version: 2.3.3

Csárdi G, Nepusz T (2006). “The igraph software package for complex
network research.” _InterJournal_, *Complex Systems*, 1695.
<https://igraph.org>.
Antonov M, Csárdi G, Horvát S, Müller K, Nepusz T, Noom D, Salmon M,
Traag V, Welles BF, Zanini F (2023). “igraph enables fast and robust
network analysis across programming languages.” _arXiv preprint
arXiv:2311.10260_. doi:10.48550/arXiv.2311.10260
<https://doi.org/10.48550/arXiv.2311.10260>.
Csárdi G, Nepusz T, Traag V, Horvát S, Zanini F, Noom D, Müller K,
Schoch D, Salmon M (2026). _igraph: Network Analysis and Visualization
in R_. doi:10.5281/zenodo.7682609
<https://doi.org/10.5281/zenodo.7682609>, R package version 2.3.3,
<https://CRAN.R-project.org/package=igraph>.

### lmtest

Installed version: 0.9.40

Zeileis A, Hothorn T (2002). “Diagnostic Checking in Regression
Relationships.” _R News_, *2*(3), 7-10.
<https://CRAN.R-project.org/doc/Rnews/>.

### MatchIt

Installed version: 4.7.2

Ho D, Imai K, King G, Stuart E (2011). “MatchIt: Nonparametric
Preprocessing for Parametric Causal Inference.” _Journal of
Statistical Software_, *42*(8), 1-28. doi:10.18637/jss.v042.i08
<https://doi.org/10.18637/jss.v042.i08>.

### mgcv

Installed version: 1.9.1

Wood SN (2011). “Fast stable restricted maximum likelihood and
marginal likelihood estimation of semiparametric generalized linear
models.” _Journal of the Royal Statistical Society (B)_, *73*(1),
3-36.
Wood S, N., Pya, S"afken B (2016). “Smoothing parameter and model
selection for general smooth models (with discussion).” _Journal of
the American Statistical Association_, *111*, 1548-1575.
Wood SN (2004). “Stable and efficient multiple smoothing parameter
estimation for generalized additive models.” _Journal of the American
Statistical Association_, *99*(467), 673-686.
Wood S (2017). _Generalized Additive Models: An Introduction with R_,
2 edition. Chapman and Hall/CRC.
Wood SN (2003). “Thin-plate regression splines.” _Journal of the Royal
Statistical Society (B)_, *65*(1), 95-114.

### patchwork

Installed version: 1.3.0

Pedersen T (2024). _patchwork: The Composer of Plots_. R package
version 1.3.0, <https://CRAN.R-project.org/package=patchwork>.

### sandwich

Installed version: 3.1.2

Zeileis A, Köll S, Graham N (2020). “Various Versatile Variances: An
Object-Oriented Implementation of Clustered Covariances in R.”
_Journal of Statistical Software_, *95*(1), 1-36.
doi:10.18637/jss.v095.i01 <https://doi.org/10.18637/jss.v095.i01>.
Zeileis A (2004). “Econometric Computing with HC and HAC Covariance
Matrix Estimators.” _Journal of Statistical Software_, *11*(10), 1-17.
doi:10.18637/jss.v011.i10 <https://doi.org/10.18637/jss.v011.i10>.
Zeileis A (2006). “Object-Oriented Computation of Sandwich
Estimators.” _Journal of Statistical Software_, *16*(9), 1-16.
doi:10.18637/jss.v016.i09 <https://doi.org/10.18637/jss.v016.i09>.

### scales

Installed version: 1.4.0

Wickham H, Pedersen T, Seidel D (2025). _scales: Scale Functions for
Visualization_. R package version 1.4.0,
<https://CRAN.R-project.org/package=scales>.

### sf

Installed version: 1.1.1

Pebesma E, Bivand R (2023). _Spatial Data Science: With applications
in R_. Chapman and Hall/CRC. doi:10.1201/9780429459016
<https://doi.org/10.1201/9780429459016>,
<https://r-spatial.org/book/>.
Pebesma E (2018). “Simple Features for R: Standardized Support for
Spatial Vector Data.” _The R Journal_, *10*(1), 439-446.
doi:10.32614/RJ-2018-009 <https://doi.org/10.32614/RJ-2018-009>,
<https://doi.org/10.32614/RJ-2018-009>.

### spdep

Installed version: 1.4.2

Bivand R, Wong D (2018). “Comparing implementations of global and
local indicators of spatial association.” _TEST_, *27*(3), 716-748.
doi:10.1007/s11749-018-0599-x
<https://doi.org/10.1007/s11749-018-0599-x>.
Roger Bivand (2022). “R Packages for Analyzing Spatial Data: A
Comparative Case Study with Areal Data.” _Geographical Analysis_,
*54*(3), 488-518. doi:10.1111/gean.12319
<https://doi.org/10.1111/gean.12319>.
Bivand R, Pebesma E, Gómez-Rubio V (2013). _Applied spatial data
analysis with R, Second edition_. Springer, NY.
<https://asdar-book.org/>.
Pebesma E, Bivand R (2023). _Spatial Data Science With Applications in
R_. Chapman & Hall. <https://r-spatial.org/book/>.

### tidyr

Installed version: 1.3.2

Wickham H, Vaughan D, Girlich M (2025). _tidyr: Tidy Messy Data_. R
package version 1.3.2, <https://CRAN.R-project.org/package=tidyr>.

### units

Installed version: 0.8.5

Pebesma E, Mailund T, Hiebert J (2016). “Measurement Units in R.” _R
Journal_, *8*(2), 486-494. doi:10.32614/RJ-2016-061
<https://doi.org/10.32614/RJ-2016-061>.

