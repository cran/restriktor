## ----setup, include=FALSE-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(
  warning = FALSE,
  message = FALSE,
  tidy = FALSE,
  fig.width  = 8,
  fig.height = 5,
  dpi        = 96,
  fig.retina = 1,
  fig.align  = "center",
  out.width  = "100%",
  out.extra  = 'style="height:auto;"'
)

options(width = 200) 

## ----packages, include=FALSE--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# The package is loaded here already, since its data sets are used before
# the (visible) code in which the package is loaded.
library(restriktor)
# metafor and metadat (data of Example 2) are suggested packages:
# the code that needs them is only run when they are installed
has_metafor <- requireNamespace("metafor", quietly = TRUE) &&
  requireNamespace("metadat", quietly = TRUE)
# ggplot2 is a suggested package as well (needed for the evSyn plots):
# the plots are only made when it is installed
has_ggplot2 <- requireNamespace("ggplot2", quietly = TRUE)
# the plots of Example 2 (and further) need both the data and ggplot2
has_plots <- has_metafor && has_ggplot2

## ----message=FALSE, warning=FALSE, eval = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
# ## First, install the package, if you have not done this already:
# if (!require("restriktor")) install.packages("restriktor")
# 
# ## Then, load the packages:
# library(restriktor) # for goric and evSyn function

## ----eval = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# # If you want to use the development version of restriktor from GitHub:
# #if (!require("remotes")) install.packages("remotes")
# #remotes::install_github("LeonardV/restriktor")
# #library(restriktor) # for evSyn and goric function
# 
# # print docs in the help-tab to view arguments and explanations for the function
# #?evSyn

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
data(Kuiper2012estimates)
dat_Ex1 <- Kuiper2012estimates
dat_Ex1

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# set estimates as named vectors and store in list.
estimates <- lapply(dat_Ex1$estimate, setNames, "beta_past")

# store variances (i.e., the square of the standard errors) 
# in list of matrices.
covmats <- lapply(dat_Ex1$se^2, as.matrix)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
Hpos <- 'beta_past > 0'

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
evSyn_trust <- evSyn(estimates, VCOV = covmats, 
                     hypotheses = list(Hpos = Hpos) 
                     #comparison = 'complement', # default
                     # type_ev = 'added' # default
                     )

# Show output
evSyn_trust
# Final ratios of GORICA weights:
#round(evSyn_trust$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(evSyn_trust)
# Study-specific GORICA weights:
#evSyn_trust$GORICA_weight_m

## ----eval = has_ggplot2-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(evSyn_trust)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
leave1out <- leave1studyout(evSyn_trust)
#leave1out 
leave1out$OverallGoricaWeights

## ----include=FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# From here on, all code uses the data of Example 2: without metafor and metadat,
# the chunks are not run and the results in the text are replaced by a remark
knitr::opts_chunk$set(eval = has_metafor)
if (!has_metafor) {
  knitr::knit_hooks$set(evaluate.inline = function(code, envir) "(not available)")
}

## ----echo=FALSE, message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------
# To install the packages in R:
#if (!require("restriktor")) install.packages("restriktor")
#
# If you want to use restriktor from github:
#| if (!require("pak")) install.packages("pak")
#| library(pak)
#| pak::pak("LeonardV/restriktor")
#| #pak::pkg_install("LeonardV/restriktor")
#
library(restriktor) # for goric and evSyn function
#
# print docs in the help-tab to view arguments and explanations for the function
#?evSyn

# Data
#if (!require("metafor")) install.packages("metafor")
library(metafor)
dat <- dat.berkey1998
#
# print docs in the help-tab to view explanations for the data set
#?dat.berkey1998

## ----message=FALSE, warning=FALSE, eval=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------
# View(dat)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Store estimates in list of named vectors
estimates <- lapply(seq(1, nrow(dat), 2), function(i)
  setNames(c(dat$yi[i:(i+1)]), c('PD', 'AL')))
# Note that these names will be used in specifying the hypotheses.

# Store (co-)variances in list of variance-covariance matrices,
# with the same row and column names as the estimates.
covmats <- lapply(seq(1, nrow(dat), 2), function(i) {
  covmat <- as.matrix(dat[i:(i+1), c('v1i', 'v2i')])
  dimnames(covmat) <- list(c('PD', 'AL'), c('PD', 'AL'))
  covmat
})
# Note that the row and column names of a covariance matrix should be 
# the same as the names of the estimates (or it should have no names at all, 
# then the order of the estimates is used); otherwise, a warning is given.

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Set 1
H1.1 <- "AL < 0; PD > 0"
H1.2 <- "AL < 0; PD < 0"

# Set 2
H2 <- "abs(AL) > 0.2; abs(PD) > 0.2"

# Set 3
H3 <- "abs(AL) < abs(PD)"

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Study names #
# Instead of using numbers for the studies, one can also attach names to them.
# Here, the author names will be used, listed in the variable author in the data.frame:
study_names <- dat[dat$outcome=="AL",]$author

# GORICA evidence synthesis (the added-evidence approach) #
results_Set1_est <- evSyn(object = estimates, VCOV = covmats,
                      hypotheses = list(H_neg_pos = H1.1, H_neg_neg = H1.2), # here, you can (re-)label hypotheses
                      #comparison = "unconstrained" # default (if multiple hypotheses)
                      #type_ev = "added" # default
                      study_names = study_names
                      )

# Show output
results_Set1_est
# Final ratios of GORICA weights:
#round(results_Set1_est$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_est)
# Study-specific GORICA weights:
#results_Set1_est$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1_est)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# To see the parameter labels/names to be used in the hypotheses:
unique(dat$outcome)

# Evidence-synthesis (the added-evidence approach)
results_Set1 <- evSyn(object = dat, 
                      outcome_col = "outcome", # column with 'AL' & 'PD'; default
                      hypotheses = list(H_neg_pos = H1.1, H_neg_neg = H1.2),
                      #comparison = "unconstrained" # default (if multiple hypotheses)
                      #type_ev = "added" # default
                      study_names = study_names
                      )

# Show output
results_Set1
# Final ratios of GORICA weights:
#round(results_Set1$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1)
# Study-specific GORICA weights:
#results_Set1$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1)

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Highlight a subgroup of studies #
# Next, we shade the background of the studies published before 1983
# (the other studies are published that year or later):
evSynplot <- plot(results_Set1)
year <- dat[dat$outcome=="AL",]$year # one year per study
studies_subgroup <- which(year < 1983) # position of these studies on the x-axis
library(ggplot2)
evSynplot_subgroup <- evSynplot + 
  annotate("rect", xmin = studies_subgroup - 0.5, xmax = studies_subgroup + 0.5, 
           ymin = -Inf, ymax = Inf, fill = "gray", alpha = 0.3)
evSynplot_subgroup

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Change subtitle #
evSynplot_subgroup_subtitle <- evSynplot_subgroup + labs(subtitle = 'Shaded: studies published before 1983')
evSynplot_subgroup_subtitle

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
results_Set1_H1c <- evSyn(#estimates, VCOV = covmats,
                          object = dat, 
                          outcome_col = "outcome", # default
                          hypotheses = list(H_neg_pos = H1.1),
                          #comparison = 'complement', # default
                          #type_ev = "added", # default
                          study_names = study_names
                          )

# Show output
results_Set1_H1c
# Final ratios of GORICA weights:
#round(results_Set1_H1c$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_H1c)
# Study-specific GORICA weights:
#results_Set1_H1c$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1_H1c)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
results_Set2 <- evSyn(object = dat, 
                      outcome_col = "outcome", # default
                      hypotheses = list(H1 = H2),
                      #comparison = 'complement', # default
                      study_names = study_names
                      )

# Show output
results_Set2
# Final ratios of GORICA weights:
#round(results_Set2$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set2)
# Study-specific GORICA weights:
#results_Set2$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set2)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis using the equal-evidence approach (for comparison)
results_Set2_equal <- evSyn(object = dat, 
                            outcome_col = "outcome", # default
                            hypotheses = list(H1 = H2),
                            type_ev = "equal",
                            study_names = study_names
                            )
round(results_Set2_equal$Final_ratio_GORICA_weights, 2)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
# Ordering studies based on ascending support for the overall best central theory
results_Set2_asc <- evSyn(object = dat, 
                          outcome_col = "outcome", # default
                          #hypotheses = list(H2), # default name will be H1 
                          hypotheses = list(H1 = H2), # this way you can label yourself
                          order_studies = "ascending",
                          study_names = study_names)

# Show output
results_Set2_asc
# Final ratios of GORICA weights:
#round(results_Set2_asc$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set2_asc)
# Study-specific GORICA weights:
#results_Set2_asc$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set2_asc)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
# Ordering studies based on (ascending) year of publication
order_ascYear <- order(dat[dat$outcome=="AL",]$year)
results_Set2_ascYear <- evSyn(object = dat, 
                              outcome_col = "outcome", # default
                              hypotheses = list(H1 = H2),
                              study_names = study_names,
                              order_studies = order_ascYear)

# Show output
results_Set2_ascYear
# Final ratios of GORICA weights:
#round(results_Set2_ascYear$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set2_ascYear)
# Study-specific GORICA weights:
#results_Set2_ascYear$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set2_ascYear)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
results_Set2_ascYear_stw <- evSyn(object = dat, 
                         outcome_col = "outcome", # column with 'AL' & 'PD'; default
                         hypotheses = list(H1 = H2),
                         #type_ev = "added", # default
                         #comparison = "complement", # default (if one hypothesis)
                         study_names = study_names, 
                         order_studies = order_ascYear,
                         study_weights = c(1/10, 2/10, 3/10, 2/10, 2/10)
) 
#
# Show output
results_Set2_ascYear_stw
# Final ratios of GORICA weights:
#round(results_Set2_ascYear_stw$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set2_ascYear_stw)

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set2_ascYear_stw)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Sensitivity / Outlier / Leave-one-study-out analysis
leave1out_Set2 <- leave1studyout(results_Set2)

# Show output
#leave1out_Set2 
leave1out_Set2$OverallGoricaWeights

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
results_Set3 <- evSyn(object = dat, 
                      outcome_col = "outcome", # default
                      hypotheses = list(H1 = H3),
                      study_names = study_names)

# Show output
results_Set3
# Final ratios of GORICA weights:
#round(results_Set3$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set3)
# Study-specific GORICA weights:
#results_Set3$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set3)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
leave1out_Set3 <- leave1studyout(results_Set3)
leave1out_Set3 
#leave1out_Set3$OverallGoricaWeights

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
results_Set3_asc <- evSyn(object = dat, 
                          outcome_col = "outcome", # default
                          hypotheses = list(H1 = H3), 
                          order_studies = "ascending",
                          study_names = study_names)

# Show output
results_Set3_asc
# Final ratios of GORICA weights:
#round(results_Set3_asc$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set3_asc)
# Study-specific GORICA weights:
#results_Set3_asc$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set3_asc)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
dat_subset <- dat[dat$trial!=2,]
study_names_subset <- study_names[-2]
results_Set3_asc_subset <- evSyn(object = dat_subset, 
                                 outcome_col = "outcome", # default
                                 hypotheses = list(H1 = H3), 
                                 order_studies = "ascending",
                                 study_names = study_names_subset)

# Show output
results_Set3_asc_subset
# Final ratios of GORICA weights:
#round(results_Set3_asc_subset$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set3_asc_subset)
# Study-specific GORICA weights:
#results_Set3_asc_subset$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set3_asc_subset)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# 1. Meta-analysis 

# Install and load metafor package
#if (!require("metafor")) install.packages("metafor")
library(metafor)

#Construct the full (block-diagonal) variance-covariance for all studies:
V <- vcalc(vi=1, cluster=author, rvars=c(v1i, v2i), data=dat)

# Run a multivariate model to meta-analyze the two outcomes simultaneously: 
res_metaan <- rma.mv(yi, V, mods = ~ 0 + outcome,
                     data = dat, method = "ML")
print(res_metaan, digits=3)

# Note
# When looking at the forest plot, you can also see the mixed results from these studies:
#forest(res_metaan)


# 2. Apply GORICA on meta-analysis estimates 

# Check names of the overall estimates,
# these need to be used in the hypothesis specification:
names(coef(res_metaan))

# Hypotheses
H_neg_pos <- "outcomeAL < 0; outcomePD > 0"
H_neg_neg <- "outcomeAL < 0; outcomePD < 0"

# GORICA on meta-analyzed, overall estimates
results_metaan_GORICA <- goric(res_metaan,
                               hypotheses = list(H_neg_pos = H_neg_pos,
                                                 H_neg_neg = H_neg_neg)
                               #comparison = "unconstrained" # default (if multiple hypotheses)
                               #type = "gorica" # default
                               )

# Show output
results_metaan_GORICA
round(results_metaan_GORICA$ratio.gw, 2)
#sprintf("%.2e", results_metaan_GORICA$ratio.gw)
#summary(results_metaan_GORICA)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# GORICA on meta-analyzed, overall estimates
results_metaan_GORICA_H1c <- goric(res_metaan,
                                   hypotheses = list(H_neg_pos = H_neg_pos)
                                   #comparison = "complement" # default (if one hypothesis)
                                   #type = "gorica" # default
                                   )

# Show output
results_metaan_GORICA_H1c
# summary(results_metaan_GORICA_H1c)

## ----message=FALSE, warning=FALSE---------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
results_Set1 <- evSyn(object = estimates, VCOV = covmats,
                      hypotheses = list(H1.1 = H1.1, H1.2 = H1.2)
                      #comparison = "unconstrained" # default (if multiple hypotheses)
                      #type_ev = "added" # default
                      )

# Show output
results_Set1
# Final ratios of GORICA weights:
#round(results_Set1$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1)
# Study-specific GORICA weights:
#results_Set1$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# goric objects needed to obtain the GORICA values from
gorica_Study1 <- goric(estimates[[1]], VCOV = covmats[[1]], hypotheses = list(H1.1 = H1.1,
    H1.2 = H1.2))
gorica_Study2 <- goric(estimates[[2]], VCOV = covmats[[2]], hypotheses = list(H1.1 = H1.1,
    H1.2 = H1.2))
gorica_Study3 <- goric(estimates[[3]], VCOV = covmats[[3]], hypotheses = list(H1.1 = H1.1,
    H1.2 = H1.2))
gorica_Study4 <- goric(estimates[[4]], VCOV = covmats[[4]], hypotheses = list(H1.1 = H1.1,
    H1.2 = H1.2))
gorica_Study5 <- goric(estimates[[5]], VCOV = covmats[[5]], hypotheses = list(H1.1 = H1.1,
    H1.2 = H1.2))

# Log-likelihood (LL) values: list of LL values for each of the five studies
LL_Set1 <- list(gorica_Study1$result$loglik, gorica_Study2$result$loglik,
                gorica_Study3$result$loglik, gorica_Study4$result$loglik,
                gorica_Study5$result$loglik)
#
# Penalty (PT) values: list of PT values for each of the five studies
PT_Set1  <- list(gorica_Study1$result$penalty, gorica_Study2$result$penalty,
                 gorica_Study3$result$penalty, gorica_Study4$result$penalty,
                 gorica_Study5$result$penalty)

# GORICA evidence synthesis (the added-evidence approach)
results_Set1_LLandPT <- evSyn(LL_Set1, PT = PT_Set1
                              #type_ev = "added" # Default)
                              )

# Show output
results_Set1_LLandPT
# Final ratios of GORICA weights:
#round(results_Set1_LLandPT$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_LLandPT)
# Study-specific GORICA weights:
#results_Set1_LLandPT$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1_LLandPT)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Evidence-synthesis (the added-evidence approach)
# Here, with specifying your own names/labeling for the central theories / hypotheses
results_Set1_LLandPT <- evSyn(LL_Set1, PT = PT_Set1, 
                              hypo_names = c("H1.1", "H1.2", "Hu"))

# Show output
results_Set1_LLandPT
# Final ratios of GORICA weights:
#round(results_Set1_LLandPT$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_LLandPT)
# Study-specific GORICA weights:
#results_Set1_LLandPT$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1_LLandPT)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# goric objects needed to obtain the GORICA values from
gorica_Study1 <- goric(estimates[[1]], VCOV = covmats[[1]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study2 <- goric(estimates[[2]], VCOV = covmats[[2]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study3 <- goric(estimates[[3]], VCOV = covmats[[3]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study4 <- goric(estimates[[4]], VCOV = covmats[[4]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study5 <- goric(estimates[[5]], VCOV = covmats[[5]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))

# list of GORICA values for each of the five studies
GORICA <- list(gorica_Study1$result$gorica, gorica_Study2$result$gorica,
               gorica_Study3$result$gorica, gorica_Study4$result$gorica,
               gorica_Study5$result$gorica)
#GORICA

# GORICA evidence synthesis (the added-evidence approach)
results_Set1_gorica <- evSyn(GORICA,
                            #type_ev = "added", # default. Btw "equal" not possible here.
                            hypo_names = c("H1.1", "H1.2", "Hu"))

# Show output
results_Set1_gorica
# Final ratios of GORICA weights:
#round(results_Set1_gorica$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_gorica)
# Study-specific GORICA weights:
#results_Set1_gorica$GORICA_weight_m

## ----eval = has_plots---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# evSyn plot:
plot(results_Set1_gorica)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# list of GORICA weights for each of the five studies
GORICAweights <- list(gorica_Study1$result$gorica.weights, gorica_Study2$result$gorica.weights,
                      gorica_Study3$result$gorica.weights, gorica_Study4$result$gorica.weights,
                      gorica_Study5$result$gorica.weights)
#GORICAweights

# GORICA evidence synthesis (the added-evidence approach)
results_Set1_gw <- evSyn(GORICAweights,
                            #type_ev = "added", # default. Btw "equal" not possible here.
                            hypo_names = c("H1.1", "H1.2", "Hu"))

# Show output
results_Set1_gw
# Final ratios of GORICA weights:
#round(results_Set1_gw$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_gw)
# Study-specific GORICA weights:
#results_Set1_gw$GORICA_weight_m
# evSyn plot:
#plot(results_Set1_gorica)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# goric objects needed to obtain the GORICA values from
gorica_Study1 <- goric(estimates[[1]], VCOV = covmats[[1]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study2 <- goric(estimates[[2]], VCOV = covmats[[2]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study3 <- goric(estimates[[3]], VCOV = covmats[[3]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study4 <- goric(estimates[[4]], VCOV = covmats[[4]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study5 <- goric(estimates[[5]], VCOV = covmats[[5]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))

# list of ratio of GORICA weights (RGW) for each of the five studies
# for all hypotheses versus H1.1; 
# thus, use the column 'vs. H1.1' of the ratio of GORICA weights output ('ratio.gw'):
RGW <- list(gorica_Study1$ratio.gw[, "vs. H1.1"], gorica_Study2$ratio.gw[, "vs. H1.1"],
            gorica_Study3$ratio.gw[, "vs. H1.1"], gorica_Study4$ratio.gw[, "vs. H1.1"],
            gorica_Study5$ratio.gw[, "vs. H1.1"])
#RGW

# GORICA evidence synthesis (the added-evidence approach)
results_Set1_rgw <- evSyn(RGW, # or: object = RGW
                          #type_ev = "added", # default. Btw "equal" not possible here.
                          hypo_names = c("H1.1", "H1.2", "Hu"))

# Show output
results_Set1_rgw
# Final ratios of GORICA weights:
#round(results_Set1_rgw$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_rgw)
# Study-specific GORICA weights:
#results_Set1_rgw$GORICA_weight_m
# evSyn plot:
#plot(results_Set1_rgw) 

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# goric objects needed to obtain the GORICA values from
gorica_Study1 <- goric(estimates[[1]], VCOV = covmats[[1]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study2 <- goric(estimates[[2]], VCOV = covmats[[2]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study3 <- goric(estimates[[3]], VCOV = covmats[[3]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study4 <- goric(estimates[[4]], VCOV = covmats[[4]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))
gorica_Study5 <- goric(estimates[[5]], VCOV = covmats[[5]],
                       hypotheses = list(H1.1=H1.1, H1.2=H1.2))

# list of goric objects for each of the five studies
goric_obj <- list(gorica_Study1, gorica_Study2,
                  gorica_Study3, gorica_Study4,
                  gorica_Study5)
#goric_obj

# GORICA evidence synthesis (the added-evidence approach)
results_Set1_goric_obj <- evSyn(goric_obj
                                #type_ev = "added" # default
                                )

# Show output
results_Set1_goric_obj
# Final ratios of GORICA weights:
#round(results_Set1_goric_obj$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_Set1_goric_obj)
# Study-specific GORICA weights:
#results_Set1_goric_obj$GORICA_weight_m
# evSyn plot:
#plot(results_Set1_goric_obj)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# data.frame
dat <- dat.berkey1998
#dat

# Hypotheses
H1.1 <- "AL < 0; PD > 0"
H1.2 <- "AL < 0; PD < 0"

# GORICA evidence synthesis (the added-evidence approach)
results_data.frame <- evSyn(dat, # the data.frame
                      outcome_col = "outcome", # column with labels used for the hypotheses; default
                      hypotheses = list(H_neg_pos = H1.1, H_neg_neg = H1.2), # set of hypotheses
                      #comparison = "unconstrained" # default (if multiple hypotheses)
                      #type_ev = "added" # default
                      study_names = study_names # Optional, will be used in the output
                      )

# Show output
results_data.frame
# Final ratios of GORICA weights:
#round(results_data.frame$Final_ratio_GORICA_weights, 2)
# Study-specific and final/overall output:
#summary(results_data.frame)
# Study-specific GORICA weights:
#results_data.frame$GORICA_weight_m
# evSyn plot:
#plot(results_data.frame)

